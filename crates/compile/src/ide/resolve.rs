//! Where a name in a file is declared: the scopes a program is written in, walked down to the
//! name. It goes by syntax alone, so it answers for code the checker says nothing about (a
//! type in an annotation, an import), and goes through every kind of node, so a new kind of
//! expression is looked into without being named here.

use std::path::{Path, PathBuf};
use std::rc::Rc;

use ast::expr::FunctionCall;
use ast::{Expr, Pat, Root, Stmt};
use parser::parse;
use syntax::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxToken, TextRange, TextSize};

/// A file names are declared in.
#[derive(Debug)]
pub(super) struct Source {
  pub origin: Origin,
  pub text: String,
  pub root: Root,
}

#[derive(Debug, Clone, PartialEq)]
pub(super) enum Origin {
  File(PathBuf),
  /// A standard library module, by its name.
  Std(String),
  Prelude,
}

impl Source {
  pub fn new(origin: Origin, text: String) -> Option<Rc<Self>> {
    let parsed = parse(&text);
    if !parsed.errors.is_empty() {
      return None;
    }
    let root = Root::cast(parsed.syntax())?;
    Some(Rc::new(Self { origin, text, root }))
  }

  /// What its top level declares, by the names other files use.
  fn declares(self: &Rc<Self>) -> Vec<(String, Site)> {
    self
      .root
      .stmts()
      .flat_map(|stmt| declared_by(&stmt))
      .map(|(name, span)| (name, Site::item(self, span)))
      .collect()
  }

  pub fn declaration(self: &Rc<Self>, name: &str) -> Option<Site> {
    let mut declared = self.declares().into_iter();
    declared.find(|(n, _)| n == name).map(|(_, site)| site)
  }

  /// The field `field` of `owner`, a struct or an enum's variant (`Shape::Circle`).
  pub fn field(self: &Rc<Self>, owner: &str, field: &str) -> Option<Site> {
    let owner = self.declaration(owner)?.declaration()?;
    let name = owner
      .children()
      .filter(|c| c.kind() == SyntaxKind::StructField)
      .filter_map(|c| first_name(&c))
      .find(|name| name.text() == field)?;
    Some(Site::item(self, name.text_range()))
  }
}

/// Where a name is declared.
#[derive(Debug, Clone)]
pub(super) struct Site {
  pub source: Rc<Source>,
  pub span: TextRange,
  /// Whether it has a declaration of its own, whose comment is about it: not so for a
  /// parameter, or a name a loop or a pattern binds.
  pub is_item: bool,
}

impl Site {
  fn item(source: &Rc<Source>, span: TextRange) -> Self {
    Self {
      source: Rc::clone(source),
      span,
      is_item: true,
    }
  }

  /// The declaration whose name it is: a statement, a field, a variant or a method.
  pub fn declaration(&self) -> Option<SyntaxNode> {
    if !self.is_item {
      return None;
    }
    let name = self.source.root.syntax().covering_element(self.span);
    let node = match name {
      SyntaxElement::Node(n) => n,
      SyntaxElement::Token(t) => t.parent()?,
    };
    node.ancestors().find(|n| {
      matches!(
        n.kind(),
        SyntaxKind::LetStatement
          | SyntaxKind::LetElseStatement
          | SyntaxKind::NamedFunction
          | SyntaxKind::NamedFunctionExpression
          | SyntaxKind::StructStatement
          | SyntaxKind::StructField
          | SyntaxKind::EnumStatement
          | SyntaxKind::EnumVariant
          | SyntaxKind::TraitStatement
          | SyntaxKind::TraitMethodSignature
          | SyntaxKind::ImplMethod
      )
    })
  }
}

/// The names `stmt` declares for the code around it; an enum's variants as `Enum::Variant`.
fn declared_by(stmt: &Stmt) -> Vec<(String, TextRange)> {
  let named = |t: Option<SyntaxToken>| t.map(|t| (t.text().to_string(), t.text_range()));
  let in_pattern = |p: Option<Pat>| {
    let names = p.map(|p| p.names()).unwrap_or_default();
    names.into_iter().map(|n| (n.name, n.span))
  };
  match stmt {
    Stmt::VariableDef(def) => named(def.name())
      .into_iter()
      .chain(in_pattern(def.pattern()))
      .collect(),
    Stmt::LetElse(def) => named(def.binding())
      .into_iter()
      .chain(in_pattern(def.destructure()))
      .collect(),
    Stmt::FunctionDef(def) => named(def.name()).into_iter().collect(),
    Stmt::StructDef(def) => named(def.name()).into_iter().collect(),
    Stmt::TraitDef(def) => named(def.name()).into_iter().collect(),
    Stmt::EnumDef(def) => {
      let Some((name, span)) = named(def.name()) else {
        return Vec::new();
      };
      let variants = def.variants().filter_map(|v| {
        let variant = v.name()?;
        Some((
          format!("{}::{}", name, variant.text()),
          variant.text_range(),
        ))
      });
      let variants: Vec<_> = variants.collect();
      std::iter::once((name, span)).chain(variants).collect()
    }
    Stmt::Extern(block) => {
      let functions = block.functions().filter_map(|f| named(f.function().name()));
      let mut names: Vec<_> = functions.collect();
      if block.is_js() {
        names.extend(block.types().filter_map(|t| named(t.name())));
        names.extend(block.lets().filter_map(|l| named(l.name())));
      }
      names
    }
    Stmt::ImplDef(_)
    | Stmt::Use(_)
    | Stmt::Guard(_)
    | Stmt::Test(_)
    | Stmt::Bench(_)
    | Stmt::ExportType(_)
    | Stmt::Set(_)
    | Stmt::Expr(_) => Vec::new(),
  }
}

/// Whether what `stmt` declares can be used by the code above it.
fn is_hoisted(stmt: &Stmt) -> bool {
  matches!(
    stmt,
    Stmt::FunctionDef(_)
      | Stmt::StructDef(_)
      | Stmt::EnumDef(_)
      | Stmt::TraitDef(_)
      | Stmt::Extern(_)
  )
}

/// Where the name `name`, a token of the file `text` at `path`, is declared: itself, when
/// that's where.
pub(super) fn declaration_of(
  name: &SyntaxToken,
  root: &Root,
  text: &str,
  path: &Path,
  project_root: Option<&Path>,
  backend: duckstruct_std::Backend,
) -> Option<Site> {
  let mut resolver = Resolver {
    name: name.clone(),
    source: Rc::new(Source {
      origin: Origin::File(path.to_path_buf()),
      text: text.to_string(),
      root: root.clone(),
    }),
    path,
    project_root,
    backend,
    scopes: Vec::new(),
    found: None,
    modules: Vec::new(),
  };
  resolver.statements(&root.syntax());
  resolver.found
}

struct Resolver<'a> {
  name: SyntaxToken,
  source: Rc<Source>,
  path: &'a Path,
  project_root: Option<&'a Path>,
  backend: duckstruct_std::Backend,
  /// What's declared around the code being walked, innermost last.
  scopes: Vec<Vec<(String, Site)>>,
  found: Option<Site>,
  /// Each module `use`d whole, by the name it has here (`units` for `use geometry::units`),
  /// and its path.
  modules: Vec<(String, Vec<String>)>,
}

impl Resolver<'_> {
  fn offset(&self) -> TextSize {
    self.name.text_range().start()
  }

  fn declare(&mut self, name: String, site: Site) {
    if Rc::ptr_eq(&site.source, &self.source) && site.span == self.name.text_range() {
      self.found = Some(site.clone());
    }
    if let Some(scope) = self.scopes.last_mut() {
      scope.push((name, site));
    }
  }

  /// Declares a parameter, or a name a loop or a pattern binds.
  fn bind(&mut self, name: &str, span: TextRange) {
    let site = Site {
      is_item: false,
      ..Site::item(&self.source, span)
    };
    self.declare(name.to_string(), site);
  }

  fn bind_token(&mut self, token: Option<SyntaxToken>) {
    if let Some(token) = token {
      self.bind(token.text(), token.text_range());
    }
  }

  fn bind_pattern(&mut self, pattern: Option<Pat>) {
    for name in pattern.map(|p| p.names()).unwrap_or_default() {
      self.bind(&name.name, name.span);
    }
  }

  fn lookup(&self, name: &str) -> Option<Site> {
    let mut scopes = self.scopes.iter().rev().flat_map(|s| s.iter().rev());
    if let Some((_, site)) = scopes.find(|(n, _)| n == name) {
      return Some(site.clone());
    }
    std::iter::once(hir::PRELUDE)
      .chain(hir::MODULE_PRELUDES.iter().map(|(_, source)| *source))
      .find_map(|text| Source::new(Origin::Prelude, text.to_string())?.declaration(name))
  }

  /// The module the path `segments` names, if it's one.
  fn module(&self, segments: &[String]) -> Option<Rc<Source>> {
    let name = segments.join("::");
    if duckstruct_std::is_stdlib_module(&name) {
      let module = duckstruct_std::load_stdlib_module(&name, self.backend).ok()?;
      return Some(Rc::new(Source {
        origin: Origin::Std(name),
        text: module.source.into_owned(),
        root: module.syntax,
      }));
    }
    let graph = self
      .project_root
      .and_then(|root| crate::deps::graph(root).ok());
    let package = graph.as_ref().and_then(|g| g.package_of(self.path));
    if let (Some(graph), Some(package)) = (&graph, package) {
      if graph.artifact(package, &name).is_some() {
        return Source::new(Origin::Std(name), crate::artifact::module(None));
      }
    }
    let path =
      crate::modules::resolve_use(self.path, &name, self.project_root, graph.as_ref()).ok()?;
    let text = std::fs::read_to_string(&path).ok()?;
    Source::new(Origin::File(path), text)
  }

  /// The statements of a block or a file, up to the name's. Functions and types are known
  /// all through; a `let`, only after it.
  fn statements(&mut self, block: &SyntaxNode) {
    self.scopes.push(Vec::new());
    let stmts = || {
      block
        .children()
        .filter_map(|node| Some((node.clone(), Stmt::cast(node)?)))
    };
    for (_, stmt) in stmts().filter(|(_, stmt)| is_hoisted(stmt)) {
      self.declare_all(&stmt);
    }
    for (_, stmt) in stmts() {
      if let Stmt::Use(import) = &stmt {
        self.import(import);
      }
    }
    for (node, stmt) in stmts() {
      if node.text_range().contains(self.offset()) {
        self.walk(&node);
        // Its own names aren't known in it.
        self.declare_all(&stmt);
        break;
      }
      self.declare_all(&stmt);
    }
    self.scopes.pop();
  }

  fn declare_all(&mut self, stmt: &Stmt) {
    for (name, span) in declared_by(stmt) {
      self.declare(name, Site::item(&self.source, span));
    }
  }

  fn import(&mut self, import: &ast::stmt::UseStatement) {
    let segments = import.path().map(|p| p.segments()).unwrap_or_default();
    let Some(module) = self.module(&segments) else {
      return;
    };
    let declared = module.declares();
    if import.is_whole() {
      if let Some(name) = segments.last() {
        self.modules.push((name.clone(), segments.clone()));
      }
    }
    for (item, local) in import.imports() {
      let variants = format!("{}::", item);
      for (name, site) in &declared {
        if *name == item {
          self.declare(local.clone(), site.clone());
        } else if let Some(variant) = name.strip_prefix(&variants) {
          self.declare(format!("{}::{}", local, variant), site.clone());
        }
      }
    }
    if import.span().contains(self.offset()) {
      let parent = self.name.parent();
      self.found = match parent.as_ref().map(|p| p.kind()) {
        Some(SyntaxKind::UseList) => module.declaration(self.name.text()),
        // `name as other`: the item, either way.
        Some(SyntaxKind::UseItem) => parent
          .as_ref()
          .and_then(first_name)
          .and_then(|n| module.declaration(n.text())),
        // The path: the file itself.
        _ => Some(Site {
          source: module,
          span: TextRange::default(),
          is_item: false,
        }),
      };
    }
  }

  /// Looks for the name in `node`, if it's in it.
  fn walk(&mut self, node: &SyntaxNode) {
    if self.found.is_some() || !node.text_range().contains(self.offset()) {
      return;
    }
    match node.kind() {
      SyntaxKind::BlockExpression => self.statements(node),
      SyntaxKind::VariableReference => self.found = self.lookup(self.name.text()),
      SyntaxKind::PathExpression | SyntaxKind::NamedType => {
        self.path(node);
        // A type's arguments.
        self.children(node);
      }
      SyntaxKind::UseStatement => {}
      SyntaxKind::NamedFunction
      | SyntaxKind::NamedFunctionExpression
      | SyntaxKind::AnonymousFunction
      | SyntaxKind::AnonymousFunctionExpression
      | SyntaxKind::ImplMethod
      | SyntaxKind::TraitMethodSignature
      | SyntaxKind::StructStatement
      | SyntaxKind::EnumStatement
      | SyntaxKind::EnumVariant
      | SyntaxKind::StructField => {
        self.scopes.push(Vec::new());
        self.own_name(node);
        for child in node.children() {
          match child.kind() {
            SyntaxKind::TypeParams => {
              for param in child.children() {
                self.bind_token(first_name(&param));
              }
            }
            SyntaxKind::ArgumentList => {
              for param in child.children() {
                if param.kind() == SyntaxKind::VariableReference {
                  self.bind_token(first_name(&param));
                } else {
                  self.bind_pattern(Pat::cast(param));
                }
              }
            }
            _ => {}
          }
        }
        self.children(node);
        self.scopes.pop();
      }
      SyntaxKind::ForExpression => {
        let Some(Expr::ForExpression(each)) = Expr::cast(node.clone()) else {
          return;
        };
        self.scopes.push(Vec::new());
        // What it goes over and starts with are outside it.
        if !self.is_in(
          node,
          &[SyntaxKind::ForInExpression, SyntaxKind::ForPipePattern],
        ) {
          self.bind_pattern(each.binding_pattern());
          if let Some((pattern, _)) = each.fold_pattern() {
            self.bind_pattern(Some(pattern));
            if let Some(index) = each.fold_index() {
              self.bind_token(each.fold_param_ident_token(&index));
            }
          } else if let Some((acc, index)) = each.fold_params() {
            for name in std::iter::once(acc).chain(index) {
              self.bind_token(each.fold_param_ident_token(&name));
            }
          }
        }
        self.children(node);
        self.scopes.pop();
      }
      SyntaxKind::WhileExpression => {
        let Some(Expr::While(repeat)) = Expr::cast(node.clone()) else {
          return;
        };
        self.scopes.push(Vec::new());
        if !self.is_in(node, &[SyntaxKind::WhileInit]) {
          self.bind_token(repeat.state_token());
          self.bind_pattern(repeat.state_pattern().map(|(pattern, _)| pattern));
        }
        self.children(node);
        self.scopes.pop();
      }
      SyntaxKind::WithExpression => {
        let Some(Expr::With(with)) = Expr::cast(node.clone()) else {
          return;
        };
        self.scopes.push(Vec::new());
        if !self.is_in(node, &[SyntaxKind::WithValue]) {
          self.bind_token(with.name_token());
        }
        self.children(node);
        self.scopes.pop();
      }
      SyntaxKind::MatchExpression => {
        let Some(Expr::Match(choice)) = Expr::cast(node.clone()) else {
          return;
        };
        let case = choice.cases().find(|c| c.span().contains(self.offset()));
        self.scopes.push(Vec::new());
        if let Some(case) = case {
          self.bind_token(case.binding());
          self.bind_pattern(case.destructure());
        }
        self.children(node);
        self.scopes.pop();
      }
      // An argument's name is the parameter's.
      SyntaxKind::FunctionCallExpression => {
        self.argument_name(node);
        self.children(node);
      }
      SyntaxKind::ImplStatement => {
        if self.name.parent().as_ref() == Some(node) {
          self.found = self.lookup(self.name.text());
        }
        self.children(node);
      }
      _ => self.children(node),
    }
  }

  fn children(&mut self, node: &SyntaxNode) {
    for child in node.children() {
      self.walk(&child);
    }
  }

  /// Whether the name is in a part of `node` of one of these `kinds`.
  fn is_in(&self, node: &SyntaxNode, kinds: &[SyntaxKind]) -> bool {
    node
      .children()
      .any(|c| kinds.contains(&c.kind()) && c.text_range().contains(self.offset()))
  }

  /// Whether the name is the one `declaration` gives a field, variant or method (a
  /// statement's is declared with the rest around it).
  fn own_name(&mut self, declaration: &SyntaxNode) {
    if first_name(declaration).as_ref() == Some(&self.name) {
      self.found = Some(Site::item(&self.source, self.name.text_range()));
    }
  }

  fn argument_name(&mut self, call: &SyntaxNode) {
    let is_name = self
      .name
      .parent()
      .is_some_and(|p| p.kind() == SyntaxKind::NamedArgument);
    let Some(Expr::FunctionCall(call)) = Expr::cast(call.clone()) else {
      return;
    };
    let is_own = |call: &FunctionCall| {
      let mut arguments = call.arguments().into_iter();
      arguments.any(|a| a.name.as_ref() == Some(&self.name))
    };
    if !is_name || !is_own(&call) {
      return;
    }
    let Some(Expr::VariableRef(callee)) = call.func() else {
      return;
    };
    let Some(function) = self.lookup(&callee.name()) else {
      return;
    };
    let Some(Stmt::FunctionDef(def)) = function.declaration().and_then(Stmt::cast) else {
      return;
    };
    let parameter = def.params().find(|p| p.text() == self.name.text());
    self.found = parameter.map(|p| Site {
      is_item: false,
      ..Site::item(&function.source, p.text_range())
    });
  }

  /// The path at `node` (`Shape::Circle`, `shapes::ring`, `shapes::Shape::Circle`), up to the
  /// part of it that's the name.
  fn path(&mut self, node: &SyntaxNode) {
    let mut parts = Vec::new();
    for token in node
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
    {
      if !matches!(token.kind(), SyntaxKind::Identifier | SyntaxKind::RootPath) {
        continue;
      }
      parts.push(token.text().to_string());
      if token == self.name {
        self.found = self.path_to(&parts);
        return;
      }
    }
  }

  fn path_to(&self, parts: &[String]) -> Option<Site> {
    if let Some(site) = self.lookup(&parts.join("::")) {
      return Some(site);
    }
    // In a module: an item, or an enum's variant.
    (1..parts.len()).rev().find_map(|at| {
      let (module, item) = parts.split_at(at);
      let whole = match module {
        [name] => self
          .modules
          .iter()
          .rev()
          .find(|(n, _)| n == name)
          .map(|(_, path)| path.as_slice()),
        _ => None,
      };
      self
        .module(whole.unwrap_or(module))?
        .declaration(&item.join("::"))
    })
  }
}

/// The first name written right in `node`.
fn first_name(node: &SyntaxNode) -> Option<SyntaxToken> {
  node
    .children_with_tokens()
    .filter_map(SyntaxElement::into_token)
    .find(|t| t.kind() == SyntaxKind::Identifier)
}
