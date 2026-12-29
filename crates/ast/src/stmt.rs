use crate::{
  expr::{Expr, Function},
  pat::Pat,
};
use syntax::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxToken, TextRange};

#[derive(Debug)]
pub enum Stmt {
  VariableDef(VariableDef),
  FunctionDef(FunctionDef),
  StructDef(StructDef),
  EnumDef(EnumDef),
  TraitDef(TraitDef),
  ImplDef(ImplDef),
  Use(UseStatement),
  /// `let <pattern> = <value> else { <block> }`.
  LetElse(LetElse),
  /// `guard <condition> else { <block> }`.
  Guard(Guard),
  /// `test "name" { <block> }`, or `test <call>`.
  Test(TestStatement),
  /// `bench "name" { <block> }`, or `bench <call>` (docs/design/bench.md).
  Bench(TestStatement),
  /// `extern "c" { ... }`: foreign functions (docs/design/ffi.md).
  Extern(ExternBlock),
  /// `object.property = value` (docs/design/browser.md).
  Set(SetStatement),
  /// `export type cname = Type`: a type C holds as a handle (docs/design/ffi.md, phase 4).
  ExportType(ExportType),
  Expr(Expr),
}

impl Stmt {
  pub fn cast(node: SyntaxNode) -> Option<Self> {
    let result = match node.kind() {
      SyntaxKind::LetStatement => Self::VariableDef(VariableDef(node)),
      SyntaxKind::NamedFunction => Self::FunctionDef(FunctionDef(node)),
      SyntaxKind::NamedFunctionExpression => Self::FunctionDef(FunctionDef(node)),
      SyntaxKind::StructStatement => Self::StructDef(StructDef(node)),
      SyntaxKind::EnumStatement => Self::EnumDef(EnumDef(node)),
      SyntaxKind::TraitStatement => Self::TraitDef(TraitDef(node)),
      SyntaxKind::ImplStatement => Self::ImplDef(ImplDef(node)),
      SyntaxKind::UseStatement => Self::Use(UseStatement(node)),
      SyntaxKind::LetElseStatement => Self::LetElse(LetElse(node)),
      SyntaxKind::GuardStatement => Self::Guard(Guard(node)),
      SyntaxKind::TestStatement => Self::Test(TestStatement(node)),
      SyntaxKind::BenchStatement => Self::Bench(TestStatement(node)),
      SyntaxKind::ExternBlock => Self::Extern(ExternBlock(node)),
      SyntaxKind::SetStatement => Self::Set(SetStatement(node)),
      SyntaxKind::ExportType => Self::ExportType(ExportType(node)),
      _ => Self::Expr(Expr::cast(node)?),
    };

    Some(result)
  }

  pub fn expr(&self) -> Option<Expr> {
    match self {
      Stmt::VariableDef(def) => def.value(),
      Stmt::FunctionDef(def) => def.func(),
      Stmt::StructDef(_) | Stmt::EnumDef(_) => None,
      Stmt::TraitDef(_) => None,
      Stmt::ImplDef(_) => None,
      Stmt::Use(_) => None,
      Stmt::LetElse(def) => def.value(),
      Stmt::Guard(guard) => guard.condition(),
      Stmt::Test(test) | Stmt::Bench(test) => {
        test.body().map(Expr::Function).or_else(|| test.call())
      }
      Stmt::Extern(_) | Stmt::ExportType(_) => None,
      Stmt::Set(set) => set.value(),
      Stmt::Expr(expr) => Some(expr.clone()),
    }
  }
}

/// A string literal token's text without its quotes: `"c"` is `c`.
fn unquoted(token: &SyntaxToken) -> String {
  let text = token.text();
  text
    .strip_prefix('"')
    .and_then(|t| t.strip_suffix('"'))
    .unwrap_or(text)
    .to_string()
}

/// `extern "c" { ... }`, or `extern "c" from "library" { ... }`.
#[derive(Debug, Clone)]
pub struct ExternBlock(SyntaxNode);

impl ExternBlock {
  /// The calling convention written after `extern` (`c`), and where.
  pub fn abi(&self) -> Option<(String, TextRange)> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::String)
      .map(|t| (unquoted(&t), t.text_range()))
  }

  /// The library after `from`, and where, if there is one.
  pub fn library(&self) -> Option<(String, TextRange)> {
    let from = self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ExternFrom)?;
    from
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::String)
      .map(|t| (unquoted(&t), t.text_range()))
  }

  /// Whether it's `pub`: others can use what it declares.
  pub fn is_pub(&self) -> bool {
    let first = self.0.first_token();
    first.is_some_and(|t| t.kind() == SyntaxKind::Pub)
  }

  /// Whether it's `extern "js"`.
  pub fn is_js(&self) -> bool {
    self.abi().is_some_and(|(abi, _)| abi == "js")
  }

  /// Each `let name: Type` of an `extern "js"` block.
  pub fn lets(&self) -> impl Iterator<Item = ExternProperty> {
    properties(&self.0)
  }

  pub fn functions(&self) -> impl Iterator<Item = ExternFunction> {
    self
      .0
      .children()
      .filter(|c| c.kind() == SyntaxKind::ExternFunction)
      .map(ExternFunction)
  }

  /// Its `struct`s, which C lays out.
  pub fn structs(&self) -> impl Iterator<Item = StructDef> {
    self
      .0
      .children()
      .filter(|c| c.kind() == SyntaxKind::StructStatement)
      .filter_map(|c| match Stmt::cast(c) {
        Some(Stmt::StructDef(def)) => Some(def),
        _ => None,
      })
  }

  /// Each `type Name` it declares, and each `type Name = f(...)`.
  pub fn types(&self) -> impl Iterator<Item = ExternType> {
    self
      .0
      .children()
      .filter(|c| c.kind() == SyntaxKind::ExternType)
      .map(ExternType)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

fn properties(node: &SyntaxNode) -> impl Iterator<Item = ExternProperty> {
  let children = node.children();
  let found = children.filter(|c| c.kind() == SyntaxKind::ExternProperty);
  found.map(ExternProperty)
}

/// The text after `= `, in an `extern` block's item, and where.
fn symbol_of(node: &SyntaxNode) -> Option<(String, TextRange)> {
  let mut children = node.children();
  let symbol = children.find(|c| c.kind() == SyntaxKind::ExternSymbol)?;
  symbol
    .children_with_tokens()
    .filter_map(SyntaxElement::into_token)
    .find(|t| t.kind() == SyntaxKind::String)
    .map(|t| (unquoted(&t), t.text_range()))
}

/// `name: Type` or `let name: Type` in a type of an `extern "js"` block, or the block itself.
#[derive(Debug, Clone)]
pub struct ExternProperty(SyntaxNode);

impl ExternProperty {
  pub fn name(&self) -> Option<SyntaxToken> {
    let mut tokens = self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token);
    tokens.find(|t| t.kind() == SyntaxKind::Identifier)
  }

  /// Whether it may not be there: `name?: Type`.
  pub fn is_optional(&self) -> bool {
    let mut children = self.0.children();
    children.any(|c| c.kind() == SyntaxKind::ExternOptional)
  }

  /// Whether it's the type's own, `let ::name: Type`, rather than of each of its values.
  pub fn is_of_type(&self) -> bool {
    let mut tokens = self.0.children_with_tokens();
    tokens.any(|t| t.kind() == SyntaxKind::DoubleColon)
  }

  /// Whether it's a `let`, which is only read.
  pub fn is_let(&self) -> bool {
    let first = self.0.first_token();
    first.is_some_and(|t| t.kind() == SyntaxKind::Let)
  }

  pub fn ty(&self) -> Option<crate::ty::TypeExpr> {
    annotated(&self.0)
  }

  /// What JavaScript calls it, when that's another name.
  pub fn symbol(&self) -> Option<(String, TextRange)> {
    symbol_of(&self.0)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// The type after the first `:` right inside `node`.
fn annotated(node: &SyntaxNode) -> Option<crate::ty::TypeExpr> {
  let mut children = node.children();
  let annotation = children.find(|c| c.kind() == SyntaxKind::TypeAnnotation)?;
  annotation.children().find_map(crate::ty::TypeExpr::cast)
}

/// `target = value`.
#[derive(Debug, Clone)]
pub struct SetStatement(SyntaxNode);

impl SetStatement {
  pub fn target(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn value(&self) -> Option<Expr> {
    self.0.children().filter_map(Expr::cast).nth(1)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// Each parameter's mode (`out`, `take`, `keep`) of the function `node`, lined up with its
/// parameters, and where it's written.
pub(crate) fn param_modes(node: &SyntaxNode) -> Vec<Option<(String, TextRange)>> {
  let Some(list) = node
    .children()
    .find(|c| c.kind() == SyntaxKind::ArgumentList)
  else {
    return Vec::new();
  };
  let mut modes = Vec::new();
  for child in list.children() {
    match child.kind() {
      _ if crate::ty::is_parameter(&child) => modes.push(None),
      SyntaxKind::TypeAnnotation => {
        if let Some(last) = modes.last_mut() {
          *last = child
            .children()
            .find(|c| c.kind() == SyntaxKind::ExternMode)
            .and_then(|m| {
              m.children_with_tokens()
                .filter_map(SyntaxElement::into_token)
                .find(|t| t.kind() == SyntaxKind::Identifier)
            })
            .map(|t| (t.text().to_string(), t.text_range()));
        }
      }
      _ => {}
    }
  }
  modes
}

/// `export type cname = Type` (docs/design/ffi.md, phase 4): the Duckstruct type `Type`,
/// which C holds as a `cname *`.
#[derive(Debug, Clone)]
pub struct ExportType(SyntaxNode);

impl ExportType {
  /// The name C knows it by.
  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .filter(|t| t.kind() == SyntaxKind::Identifier)
      .nth(1)
  }

  /// The Duckstruct type it is.
  pub fn ty(&self) -> Option<crate::ty::TypeExpr> {
    self.0.children().find_map(crate::ty::TypeExpr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `type Name` in an `extern` block.
#[derive(Debug, Clone)]
pub struct ExternType(SyntaxNode);

impl ExternType {
  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::Identifier)
  }

  /// What it inherits from, in an `extern "js"` block: `Node` in `type Element: Node { ... }`.
  pub fn parent(&self) -> Option<crate::ty::TypeExpr> {
    annotated(&self.0)
  }

  /// What JavaScript calls it, when that's another name: `type Module = "WebAssembly.Module" { ... }`.
  pub fn symbol(&self) -> Option<(String, TextRange)> {
    symbol_of(&self.0)
  }

  fn after_equals(&self) -> impl Iterator<Item = SyntaxElement> {
    let all = self.0.children_with_tokens();
    all
      .skip_while(|t| t.kind() != SyntaxKind::Equals)
      .skip(1)
      .filter(|t| {
        !matches!(
          t.kind(),
          SyntaxKind::Whitespace | SyntaxKind::Comment | SyntaxKind::CommentEnd
        )
      })
  }

  /// Whether it's options, `type Name = { ... }`: its properties are what they may be.
  pub fn is_options(&self) -> bool {
    let first = self.after_equals().next();
    first.is_some_and(|t| t.kind() == SyntaxKind::LeftBrace)
  }

  /// For `type Name = "one" | "other"`, the strings.
  pub fn words(&self) -> Option<Vec<String>> {
    let strings = self.after_equals().filter_map(SyntaxElement::into_token);
    let strings = strings.filter(|t| t.kind() == SyntaxKind::String);
    let words: Vec<String> = strings.map(|t| unquoted(&t)).collect();
    (!words.is_empty()).then_some(words)
  }

  /// For `type Name = Type`, that type.
  pub fn crosses_as(&self) -> Option<crate::ty::TypeExpr> {
    let first = self.after_equals().next()?;
    crate::ty::TypeExpr::cast(first.into_node()?)
  }

  /// Its properties, in an `extern "js"` block.
  pub fn properties(&self) -> impl Iterator<Item = ExternProperty> {
    properties(&self.0)
  }

  /// Its functions, in one.
  pub fn functions(&self) -> impl Iterator<Item = ExternFunction> {
    let children = self.0.children();
    let found = children.filter(|c| c.kind() == SyntaxKind::ExternFunction);
    found.map(ExternFunction)
  }

  /// For `type Name = match { "name" => Type, _ => Type }`, each string and its type; `None`
  /// stands for any other.
  pub fn cases(&self) -> Option<Vec<(Option<String>, crate::ty::TypeExpr)>> {
    let mut tokens = self.0.children_with_tokens();
    tokens.find(|t| t.kind() == SyntaxKind::Match)?;
    let children = self.0.children();
    let cases = children.filter(|c| c.kind() == SyntaxKind::ExternCase);
    let cases = cases.filter_map(|case| {
      let ty = case.children().find_map(crate::ty::TypeExpr::cast)?;
      let name = case
        .first_token()
        .filter(|t| t.kind() == SyntaxKind::String);
      Some((name.map(|t| unquoted(&t)), ty))
    });
    Some(cases.collect())
  }

  /// For `type Name = f(params): Type`, a C function pointer's type: its signature, a C
  /// function without a name.
  pub fn signature(&self) -> Option<ExternFunction> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ExternFunction)
      .map(ExternFunction)
  }

  /// It as a function's syntax, for the methods it's given (`taken`): its name is the type's.
  pub fn as_function(&self) -> crate::expr::Function {
    crate::expr::Function(self.0.clone())
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `f name(params): Type`, perhaps `= "symbol"`, in an `extern` block.
#[derive(Debug, Clone)]
pub struct ExternFunction(SyntaxNode);

impl ExternFunction {
  /// It as a function without a body, for its name, parameters and types.
  pub fn function(&self) -> crate::expr::Function {
    crate::expr::Function(self.0.clone())
  }

  /// Each parameter's `out` or `take`, lined up with its parameters, and where.
  pub fn modes(&self) -> Vec<Option<(String, TextRange)>> {
    param_modes(&self.0)
  }

  /// For each parameter, whether it can be left out (`name?: Type`) and whether it takes any
  /// number of arguments (`name: ...Type`), in an `extern "js"` block.
  pub fn takes(&self) -> Vec<(bool, bool)> {
    let mut children = self.0.children();
    let list = children.find(|c| c.kind() == SyntaxKind::ArgumentList);
    let mut out: Vec<(bool, bool)> = Vec::new();
    for child in list.into_iter().flat_map(|list| list.children()) {
      match child.kind() {
        _ if crate::ty::is_parameter(&child) => out.push((false, false)),
        SyntaxKind::ExternOptional => {
          if let Some(last) = out.last_mut() {
            last.0 = true;
          }
        }
        SyntaxKind::TypeAnnotation => {
          let any = child
            .children()
            .any(|c| c.kind() == SyntaxKind::ExternVariadic);
          if let Some(last) = out.last_mut() {
            last.1 = any;
          }
        }
        _ => {}
      }
    }
    out
  }

  /// The C symbol it's written to call, when that isn't its name, and where.
  pub fn symbol(&self) -> Option<(String, TextRange)> {
    symbol_of(&self.0)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// A test, which only `ds test` runs; or a benchmark, which is written the same way.
#[derive(Debug, Clone)]
pub struct TestStatement(SyntaxNode);

impl TestStatement {
  /// Everything in it: its name and what it does, or what's called.
  pub fn exprs(&self) -> impl Iterator<Item = Expr> {
    self.0.children().filter_map(Expr::cast)
  }

  /// Its name, if it's written `test "name" { ... }`.
  pub fn name(&self) -> Option<Expr> {
    self.body()?;
    self.exprs().next()
  }

  /// What the test does, if it's written with a block: a function without parameters.
  pub fn body(&self) -> Option<Function> {
    self.exprs().find_map(|e| match e {
      Expr::Function(f) => Some(f),
      _ => None,
    })
  }

  /// What's called to add the test, or tests, if it's written `test describe(...)`.
  pub fn call(&self) -> Option<Expr> {
    match self.body() {
      Some(_) => None,
      None => self.exprs().next(),
    }
  }

  /// `test` itself, or `bench`.
  pub fn keyword_span(&self) -> TextRange {
    let word = self.0.first_token();
    word.map_or(crate::span_of(&self.0), |t| t.text_range())
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct UseStatement(SyntaxNode);

impl UseStatement {
  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }

  /// Module path only (e.g. `helper` or `subdir::helper`).
  pub fn path(&self) -> Option<UsePath> {
    self.0.children().find_map(UsePath::cast)
  }

  /// Names imported from the module (inside the braces), as the module has them:
  /// `use helper::{ONE, double as twice}` => `["ONE", "double"]`.
  pub fn items(&self) -> Vec<String> {
    self.imports().into_iter().map(|(name, _)| name).collect()
  }

  /// Each name imported, and the name it has here: `use helper::{ONE, double as twice}`
  /// => `[("ONE", "ONE"), ("double", "twice")]`.
  pub fn imports(&self) -> Vec<(String, String)> {
    self
      .0
      .children()
      .find_map(UseList::cast)
      .map(|list| list.pairs())
      .unwrap_or_default()
  }

  /// Whether it names the module itself (`use helper`), with no list: its items are then
  /// reached as `helper::item`.
  pub fn is_whole(&self) -> bool {
    !self.0.children().any(|c| c.kind() == SyntaxKind::UseList)
  }

  /// What a whole module is called here (`use geometry::units` => `units`).
  pub fn module_name(&self) -> Option<String> {
    self.path().and_then(|p| p.segments().last().cloned())
  }
}

#[derive(Debug, Clone)]
pub struct UsePath(SyntaxNode);

impl UsePath {
  pub fn cast(node: SyntaxNode) -> Option<Self> {
    if node.kind() == SyntaxKind::UsePath {
      Some(Self(node))
    } else {
      None
    }
  }

  /// Path segments (identifiers, or "root" for RootPath). For `use foo::bar::*`, returns `["foo", "bar"]`; for `use root::src::main`, returns `["root", "src", "main"]`.
  pub fn segments(&self) -> Vec<String> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .filter_map(|t| {
        if t.kind() == SyntaxKind::Identifier {
          Some(t.text().to_string())
        } else if t.kind() == SyntaxKind::RootPath {
          Some("root".to_string())
        } else {
          None
        }
      })
      .collect()
  }

  /// True if the path ends with `::*` (glob import).
  pub fn is_glob(&self) -> bool {
    let tokens: Vec<_> = self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .collect();
    tokens.last().map(|t| t.kind() == SyntaxKind::Asterisk) == Some(true)
  }
}

#[derive(Debug, Clone)]
pub struct UseList(SyntaxNode);

impl UseList {
  pub fn cast(node: SyntaxNode) -> Option<Self> {
    if node.kind() == SyntaxKind::UseList {
      Some(Self(node))
    } else {
      None
    }
  }

  /// The names as the module has them.
  pub fn names(&self) -> Vec<String> {
    self.pairs().into_iter().map(|(name, _)| name).collect()
  }

  /// Each name as the module has it, and as it's called here (`double as twice`).
  pub fn pairs(&self) -> Vec<(String, String)> {
    let idents = |node: &SyntaxNode| -> Vec<String> {
      node
        .children_with_tokens()
        .filter_map(SyntaxElement::into_token)
        .filter(|t| t.kind() == SyntaxKind::Identifier)
        .map(|t| t.text().to_string())
        .collect()
    };
    self
      .0
      .children_with_tokens()
      .filter_map(|part| match part {
        SyntaxElement::Token(t) if t.kind() == SyntaxKind::Identifier => {
          Some((t.text().to_string(), t.text().to_string()))
        }
        SyntaxElement::Node(n) if n.kind() == SyntaxKind::UseItem => {
          let names = idents(&n);
          let name = names.first()?.clone();
          let local = names.get(1).cloned().unwrap_or_else(|| name.clone());
          Some((name, local))
        }
        _ => None,
      })
      .collect()
  }
}

#[derive(Debug)]
pub struct StructDef(SyntaxNode);

impl StructDef {
  /// Its type parameters (`struct Pair<A, B>`), if any.
  pub fn type_params(&self) -> Vec<String> {
    crate::ty::type_params(&self.0)
  }

  /// The declared fields, in order.
  pub fn fields(&self) -> impl Iterator<Item = crate::ty::StructField> {
    self
      .0
      .children()
      .filter(|c| c.kind() == SyntaxKind::StructField)
      .map(crate::ty::StructField)
  }

  /// True if this definition is prefixed with `pub`.
  pub fn is_pub(&self) -> bool {
    self
      .0
      .children_with_tokens()
      .next()
      .and_then(SyntaxElement::into_token)
      .map(|t| t.kind() == SyntaxKind::Pub)
      == Some(true)
  }

  /// `opaque struct`: outside the module that declares it, it can't be built, and its
  /// fields can't be read.
  pub fn opaque(&self) -> Option<SyntaxNode> {
    self.0.children().find(|c| c.kind() == SyntaxKind::Opaque)
  }

  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| token.kind() == SyntaxKind::Identifier)
  }
}

/// `enum Name { Variant { field: Type }, Other }`.
#[derive(Debug)]
pub struct EnumDef(SyntaxNode);

impl EnumDef {
  /// Its type parameters (`enum Option<T>`), shared by its variants.
  pub fn type_params(&self) -> Vec<String> {
    crate::ty::type_params(&self.0)
  }

  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| token.kind() == SyntaxKind::Identifier)
  }

  pub fn is_pub(&self) -> bool {
    self
      .0
      .children_with_tokens()
      .next()
      .and_then(SyntaxElement::into_token)
      .map(|t| t.kind() == SyntaxKind::Pub)
      == Some(true)
  }

  pub fn variants(&self) -> impl Iterator<Item = EnumVariant> {
    self
      .0
      .children()
      .filter(|c| c.kind() == SyntaxKind::EnumVariant)
      .map(EnumVariant)
  }
}

/// One variant of an enum: its name, and its fields if it has any.
#[derive(Debug)]
pub struct EnumVariant(SyntaxNode);

impl EnumVariant {
  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| token.kind() == SyntaxKind::Identifier)
  }

  pub fn fields(&self) -> impl Iterator<Item = crate::ty::StructField> {
    self
      .0
      .children()
      .filter(|c| c.kind() == SyntaxKind::StructField)
      .map(crate::ty::StructField)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug)]
pub struct VariableDef(SyntaxNode);

impl VariableDef {
  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }

  /// True if this definition is prefixed with `pub`.
  pub fn is_pub(&self) -> bool {
    self
      .0
      .children_with_tokens()
      .next()
      .and_then(SyntaxElement::into_token)
      .map(|t| t.kind() == SyntaxKind::Pub)
      == Some(true)
  }

  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| token.kind() == SyntaxKind::Identifier)
  }

  /// The annotated type: `let x: number = ...`, `let { x, y }: Point = ...`.
  pub fn ty(&self) -> Option<crate::ty::TypeExpr> {
    crate::ty::annotation_of(&self.0)
  }

  pub fn pattern(&self) -> Option<Pat> {
    self.0.children().find_map(Pat::cast)
  }

  /// The `let` read as a `let ... else` without its `else`, for its pattern's parts when
  /// it has one only a `let ... else` can (`case_pattern`).
  pub fn as_let_else(&self) -> LetElse {
    LetElse(self.0.clone())
  }

  /// A pattern only a `let ... else` (or a `match`) can have, which a value may not match:
  /// a type (`Option::Some(value)`, `number n`), or a literal (`true` when it is one).
  pub fn case_pattern(&self) -> Option<(TextRange, bool)> {
    self
      .0
      .children()
      .find(|n| {
        matches!(
          n.kind(),
          SyntaxKind::MatchPattern | SyntaxKind::MatchLiteral
        )
      })
      .map(|n| (n.text_range(), n.kind() == SyntaxKind::MatchLiteral))
  }

  pub fn value(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  /// `true` when this `let` is a direct child of the file root (not nested in a block).
  pub fn is_top_level_in_source_file(&self) -> bool {
    matches!(self.0.parent().map(|n| n.kind()), Some(SyntaxKind::Root))
  }
}

#[derive(Debug)]
pub struct TraitDef(SyntaxNode);

impl TraitDef {
  pub fn is_pub(&self) -> bool {
    self
      .0
      .children_with_tokens()
      .next()
      .and_then(SyntaxElement::into_token)
      .map(|t| t.kind() == SyntaxKind::Pub)
      == Some(true)
  }

  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| token.kind() == SyntaxKind::Identifier)
  }

  pub fn methods(&self) -> impl Iterator<Item = TraitMethodSignature> {
    self.0.children().filter_map(TraitMethodSignature::cast)
  }
}

#[derive(Debug)]
pub struct ImplDef(SyntaxNode);

impl ImplDef {
  /// The names in its header: `Trait`, `Type` for `impl Trait for Type`, or just `Type`.
  fn header_names(&self) -> Vec<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .take_while(|token| token.kind() != SyntaxKind::LeftBrace)
      .filter(|token| token.kind() == SyntaxKind::Identifier)
      .collect()
  }

  /// Whether it's `impl Trait for Type`, rather than a type's own functions.
  fn has_trait(&self) -> bool {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .take_while(|token| token.kind() != SyntaxKind::LeftBrace)
      .any(|token| token.kind() == SyntaxKind::For)
  }

  /// `Trait` in `impl Trait for Type`; none for `impl Type`.
  pub fn trait_name(&self) -> Option<SyntaxToken> {
    if self.has_trait() {
      self.header_names().into_iter().next()
    } else {
      None
    }
  }

  /// `Type` in `impl Trait for Type` or `impl Type`.
  pub fn target_type(&self) -> Option<SyntaxToken> {
    let names = self.header_names();
    if self.has_trait() {
      names.into_iter().nth(1)
    } else {
      names.into_iter().next()
    }
  }

  pub fn methods(&self) -> impl Iterator<Item = ImplMethod> {
    self.0.children().filter_map(ImplMethod::cast)
  }
}

#[derive(Debug, Clone)]
pub struct TraitMethodSignature(SyntaxNode);

impl TraitMethodSignature {
  /// Each parameter's default, lined up with `params`.
  pub fn param_defaults(&self) -> Vec<Option<crate::ty::ParameterDefault>> {
    crate::ty::param_defaults(&self.0)
  }

  /// Each parameter's annotated type, lined up with [`TraitMethodSignature::params`].
  pub fn param_types(&self) -> Vec<Option<crate::ty::TypeExpr>> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ArgumentList)
      .map(|list| crate::ty::param_types(&list))
      .unwrap_or_default()
  }

  /// The annotated return type: `f area(s): number;`.
  pub fn return_type(&self) -> Option<crate::ty::TypeExpr> {
    crate::ty::annotation_of(&self.0)
  }

  pub fn cast(node: SyntaxNode) -> Option<Self> {
    if node.kind() == SyntaxKind::TraitMethodSignature {
      Some(Self(node))
    } else {
      None
    }
  }

  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| token.kind() == SyntaxKind::Identifier)
  }

  pub fn params(&self) -> impl Iterator<Item = SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .find(|t| t.kind() == SyntaxKind::ArgumentList)
      .unwrap()
      .into_node()
      .unwrap()
      .children_with_tokens()
      .filter(|token| token.kind() == SyntaxKind::VariableReference)
      .map(|t| t.into_node().unwrap().first_token().unwrap())
  }
}

#[derive(Debug, Clone)]
pub struct ImplMethod(SyntaxNode);

impl ImplMethod {
  pub fn cast(node: SyntaxNode) -> Option<Self> {
    if node.kind() == SyntaxKind::ImplMethod {
      Some(Self(node))
    } else {
      None
    }
  }

  pub fn function_def(&self) -> Option<FunctionDef> {
    self.0.children().find_map(|node| match node.kind() {
      SyntaxKind::NamedFunction | SyntaxKind::NamedFunctionExpression => Some(FunctionDef(node)),
      _ => None,
    })
  }
}

#[derive(Debug, Clone)]
pub struct FunctionDef(pub(crate) SyntaxNode);

impl FunctionDef {
  /// Each parameter's default, lined up with `params`.
  pub fn param_defaults(&self) -> Vec<Option<crate::ty::ParameterDefault>> {
    crate::ty::param_defaults(&self.0)
  }

  /// Each parameter's annotated type, lined up with [`FunctionDef::params`].
  pub fn param_types(&self) -> Vec<Option<crate::ty::TypeExpr>> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ArgumentList)
      .map(|list| crate::ty::param_types(&list))
      .unwrap_or_default()
  }

  /// The annotated return type: `f area(s): number { ... }`.
  pub fn return_type(&self) -> Option<crate::ty::TypeExpr> {
    crate::ty::annotation_of(&self.0)
  }

  /// True if this definition is prefixed with `pub`.
  pub fn is_pub(&self) -> bool {
    self
      .0
      .children_with_tokens()
      .next()
      .and_then(SyntaxElement::into_token)
      .map(|t| t.kind() == SyntaxKind::Pub)
      == Some(true)
  }

  /// Where `export` is written before it (`export f name(...)`): a function C calls.
  pub fn export(&self) -> Option<TextRange> {
    self
      .0
      .children()
      .find(|n| n.kind() == SyntaxKind::Export)
      .map(|n| n.text_range())
  }

  /// Each parameter's `out`, lined up with its parameters, and where (`export f`'s).
  pub fn modes(&self) -> Vec<Option<(String, TextRange)>> {
    param_modes(&self.0)
  }

  /// Whether it's among a file's top-level statements, not in a block.
  pub fn at_top_level(&self) -> bool {
    self
      .0
      .parent()
      .is_some_and(|p| p.kind() == SyntaxKind::Root)
  }

  /// Where its name is, or the whole definition's span when it has none.
  pub fn name_span(&self) -> TextRange {
    self
      .name()
      .map_or(crate::span_of(&self.0), |n| n.text_range())
  }

  /// Whether it has type parameters (`f name<T>(...)`).
  pub fn has_type_params(&self) -> bool {
    self
      .0
      .children()
      .any(|n| n.kind() == SyntaxKind::TypeParams)
  }

  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| token.kind() == SyntaxKind::Identifier)
  }

  /// Where each parameter starts: its name, or its pattern's bracket.
  pub fn params(&self) -> impl Iterator<Item = SyntaxToken> {
    crate::ty::parameters(&self.0).filter_map(|p| p.first_token())
  }

  /// The parameters' names, those of patterns hidden ones.
  pub fn param_names(&self) -> Vec<String> {
    crate::ty::param_names(&self.0)
  }

  pub fn body(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn func(&self) -> Option<Expr> {
    Expr::cast(self.0.clone())
  }
}

impl From<Function> for FunctionDef {
  fn from(f: Function) -> Self {
    Self(f.0)
  }
}

/// The block after a guard's `else`.
fn else_block(node: &SyntaxNode) -> Option<crate::expr::Block> {
  node
    .children_with_tokens()
    .skip_while(|el| el.kind() != SyntaxKind::Else)
    .find_map(|el| match crate::expr::Expr::cast(el.into_node()?)? {
      crate::expr::Expr::Block(block) => Some(block),
      _ => None,
    })
}

/// The span from a guard's start to its `else` (the part saying what's checked).
fn head_span(node: &SyntaxNode) -> TextRange {
  let start = node.text_range().start();
  node
    .children_with_tokens()
    .find(|el| el.kind() == SyntaxKind::Else)
    .map(|el| TextRange::new(start, el.text_range().end()))
    .unwrap_or_else(|| node.text_range())
}

/// `let <pattern> = <value> else { <block> }`: the pattern is a `match` case's, or a plain
/// `let`'s name, `{ ... }` or `[ ... ]`.
#[derive(Debug, Clone)]
pub struct LetElse(SyntaxNode);

impl LetElse {
  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }

  /// From `let` to `else`.
  pub fn head_span(&self) -> TextRange {
    head_span(&self.0)
  }

  fn case_pattern(&self) -> Option<SyntaxNode> {
    self
      .0
      .children()
      .find(|n| n.kind() == SyntaxKind::MatchPattern)
  }

  /// Where the pattern is.
  pub fn pattern_span(&self) -> TextRange {
    self
      .0
      .children_with_tokens()
      .find(|el| !matches!(el.kind(), SyntaxKind::Let | SyntaxKind::Whitespace))
      .map(|el| el.text_range())
      .unwrap_or_else(|| self.span())
  }

  /// The pattern's type, as a `match` case has one (`Option::Some(value)`, `number n`).
  pub fn ty(&self) -> Option<crate::ty::TypeExpr> {
    self
      .case_pattern()?
      .children()
      .find_map(crate::ty::TypeExpr::cast)
  }

  /// The pattern taking the value apart, if any.
  pub fn destructure(&self) -> Option<Pat> {
    match self.case_pattern() {
      Some(pattern) => pattern.children().find_map(Pat::cast),
      None => self.0.children().find_map(Pat::cast),
    }
  }

  /// The name the value is bound to, if any (`let number n`, `let x`).
  pub fn binding(&self) -> Option<SyntaxToken> {
    let node = self.case_pattern().unwrap_or_else(|| self.0.clone());
    node
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::Identifier)
  }

  /// A literal pattern's values (`let 0 | 1 = n else { ... }`); none for any other.
  pub fn literals(&self) -> Vec<Expr> {
    crate::expr::literal_values(&self.0)
  }

  /// A type annotation (`let x: number = ...`), which a `let ... else` can't have.
  pub fn annotation(&self) -> Option<TextRange> {
    self
      .0
      .children()
      .find(|n| n.kind() == SyntaxKind::TypeAnnotation)
      .map(|n| n.text_range())
  }

  pub fn value(&self) -> Option<Expr> {
    self
      .0
      .children_with_tokens()
      .take_while(|el| el.kind() != SyntaxKind::Else)
      .find_map(|el| Expr::cast(el.into_node()?))
  }

  pub fn else_block(&self) -> Option<crate::expr::Block> {
    else_block(&self.0)
  }
}

/// `guard <condition> else { <block> }`.
#[derive(Debug, Clone)]
pub struct Guard(SyntaxNode);

impl Guard {
  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }

  /// From `guard` to `else`.
  pub fn head_span(&self) -> TextRange {
    head_span(&self.0)
  }

  pub fn condition(&self) -> Option<Expr> {
    self
      .0
      .children_with_tokens()
      .take_while(|el| el.kind() != SyntaxKind::Else)
      .find_map(|el| Expr::cast(el.into_node()?))
  }

  pub fn else_block(&self) -> Option<crate::expr::Block> {
    else_block(&self.0)
  }
}
