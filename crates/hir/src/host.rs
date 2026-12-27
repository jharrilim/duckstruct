//! What JavaScript has, as a module declares it in an `extern "js"` block (docs/design/browser.md):
//! types whose values the browser makes, with their members, and functions and values of its own.

use std::collections::HashMap;

use data_structures::FxIndexMap;
use syntax::TextRange;

use crate::db::ForeignProblem;
use crate::stmt::Stmt;
use crate::ty::TypeExpr;
use crate::Database;

/// The one word of the type that the `browser` module has for what a program keeps: see [`HostItem::Kept`].
const KEPT: &str = "!kept";

/// What a program's `extern "js"` blocks declare, by name.
pub type HostTable = FxIndexMap<String, HostItem>;

/// One thing an `extern "js"` block declares.
#[derive(Debug, Clone, PartialEq)]
pub enum HostItem {
  Type(HostType),
  /// A function, or one on a type: `URL::new`, which makes one, or `URL::create_object_url`.
  Function(HostFunction),
  /// A value, by what JavaScript calls it.
  Global {
    js: String,
    ty: TypeExpr,
  },
  /// The type each of some strings stands for, and any other: `EventOf<name>` in a function's
  /// type is that of its parameter `name`.
  Names(Vec<(Option<String>, TypeExpr)>),
  /// One of these strings.
  Words(Vec<String>),
  /// What JavaScript calls `js`, which crosses as a `ty`: a `Float32Array`, as an array of numbers.
  Crosses {
    js: String,
    ty: TypeExpr,
  },
  /// Any value of JavaScript's.
  Any,
  /// What a program keeps where it's given: of whichever type the function that makes it gives. It
  /// doesn't cross at all.
  Kept,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HostType {
  /// What JavaScript calls it.
  pub js: String,
  /// What it inherits from.
  pub parent: Option<TypeExpr>,
  pub members: Vec<HostMember>,
  /// Whether it's options: made by a program as an object with some of these. One that the browser
  /// gives is an object without a class.
  pub options: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HostMember {
  pub name: String,
  /// What JavaScript calls it.
  pub js: String,
  pub is: HostMemberIs,
}

#[derive(Debug, Clone, PartialEq)]
pub enum HostMemberIs {
  Property {
    ty: TypeExpr,
    /// Whether it can be set.
    set: bool,
    /// Whether it may not be there. (Its type is then an `Option`.)
    optional: bool,
  },
  /// By each of the ways it can be called.
  Method(Vec<HostSignature>),
}

#[derive(Debug, Clone, PartialEq)]
pub struct HostFunction {
  /// How JavaScript names it: `fetch`, `URL.createObjectURL`, or the class it makes one of.
  pub js: String,
  /// Whether it's called with `new`.
  pub makes: bool,
  /// Each of the ways it can be called.
  pub signatures: Vec<HostSignature>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HostSignature {
  pub params: Vec<HostParam>,
  /// What it gives; none for nothing.
  pub ret: Option<TypeExpr>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HostParam {
  pub name: String,
  pub ty: TypeExpr,
  /// Whether it can be left out.
  pub optional: bool,
  /// Whether it takes any number of arguments.
  pub variadic: bool,
}

impl HostItem {
  /// Every type it's written with.
  pub fn types_mut(&mut self) -> Vec<&mut TypeExpr> {
    let mut out = Vec::new();
    match self {
      Self::Type(ty) => {
        out.extend(&mut ty.parent);
        for member in &mut ty.members {
          match &mut member.is {
            HostMemberIs::Property { ty, .. } => out.push(ty),
            HostMemberIs::Method(all) => all.iter_mut().for_each(|s| s.types_mut(&mut out)),
          }
        }
      }
      Self::Function(function) => {
        let all = function.signatures.iter_mut();
        all.for_each(|s| s.types_mut(&mut out))
      }
      Self::Global { ty, .. } | Self::Crosses { ty, .. } => out.push(ty),
      Self::Names(cases) => out.extend(cases.iter_mut().map(|(_, ty)| ty)),
      Self::Words(_) | Self::Any | Self::Kept => {}
    }
    out
  }

  /// [`HostItem::types_mut`], to look at.
  pub fn types(&self) -> Vec<&TypeExpr> {
    let mut out = Vec::new();
    match self {
      Self::Type(ty) => {
        out.extend(&ty.parent);
        for member in &ty.members {
          match &member.is {
            HostMemberIs::Property { ty, .. } => out.push(ty),
            HostMemberIs::Method(all) => all.iter().for_each(|s| s.types(&mut out)),
          }
        }
      }
      Self::Function(function) => {
        let all = function.signatures.iter();
        all.for_each(|s| s.types(&mut out))
      }
      Self::Global { ty, .. } | Self::Crosses { ty, .. } => out.push(ty),
      Self::Names(cases) => out.extend(cases.iter().map(|(_, ty)| ty)),
      Self::Words(_) | Self::Any | Self::Kept => {}
    }
    out
  }
}

impl HostSignature {
  /// Whether this and `other` take and give the same, whatever they call what they take.
  pub fn alike(&self, other: &HostSignature) -> bool {
    let takes = |s: &HostSignature| -> Vec<_> {
      let params = s.params.iter();
      params
        .map(|p| (p.ty.unplaced(), p.optional, p.variadic))
        .collect()
    };
    let gives = |s: &HostSignature| s.ret.as_ref().map(TypeExpr::unplaced);
    takes(self) == takes(other) && gives(self) == gives(other)
  }

  fn types_mut<'a>(&'a mut self, out: &mut Vec<&'a mut TypeExpr>) {
    out.extend(self.params.iter_mut().map(|p| &mut p.ty));
    out.extend(&mut self.ret);
  }

  fn types<'a>(&'a self, out: &mut Vec<&'a TypeExpr>) {
    out.extend(self.params.iter().map(|p| &p.ty));
    out.extend(&self.ret);
  }
}

impl Database {
  /// What the `extern "js"` blocks declare, a module's included.
  pub fn hosts(&self) -> HostTable {
    let host = |(name, stmt): (&String, &Stmt)| match stmt {
      Stmt::Host { item, .. } => Some((name.clone(), item.clone())),
      _ => None,
    };
    self.defs_iter().into_iter().filter_map(host).collect()
  }

  /// An `extern "js"` block: each thing it declares, and each function on a type (one without
  /// `self`) by a name of its own.
  pub(crate) fn lower_extern_js(&mut self, block: ast::stmt::ExternBlock) -> Vec<Stmt> {
    let pub_vis = block.is_pub();
    // What a package has is `package/name`, which no name of the page's is.
    let from = block.library().map(|(from, _)| from);
    let named = |js: String| match &from {
      Some(from) => format!("{}/{}", from, js),
      None => js,
    };
    self.host_names_once(&block);
    let mut items: FxIndexMap<String, HostItem> = FxIndexMap::default();
    let mut add = |name: String, item: HostItem| match (items.get_mut(&name), item) {
      // Another way to call it.
      (Some(HostItem::Function(had)), HostItem::Function(more)) => {
        had.signatures.extend(more.signatures)
      }
      (_, item) => {
        items.insert(name, item);
      }
    };
    for ty in block.types() {
      let Some(name) = ty.name().map(|n| n.text().to_string()) else {
        continue;
      };
      if let Some(cases) = ty.cases() {
        let cases = cases
          .into_iter()
          .map(|(text, ty)| (text, TypeExpr::lower(Some(ty))));
        add(name, HostItem::Names(cases.collect()));
        continue;
      }
      let js = named(ty.symbol().map_or(name.clone(), |(js, _)| js));
      if let (false, None, Some(words)) = (ty.is_options(), ty.symbol(), ty.words()) {
        let is_kept = matches!(words.as_slice(), [word] if word == KEPT);
        add(
          name,
          match is_kept {
            true => HostItem::Kept,
            false => HostItem::Words(words),
          },
        );
        continue;
      }
      if let Some(crosses) = ty.crosses_as() {
        let item = match TypeExpr::lower(Some(crosses)) {
          TypeExpr::Named { path, .. } if path == ["_"] => HostItem::Any,
          ty => HostItem::Crosses { js, ty },
        };
        add(name, item);
        continue;
      }
      let mut members: Vec<HostMember> = Vec::new();
      for property in ty.properties() {
        let Some(member) = property.name().map(|n| n.text().to_string()) else {
          continue;
        };
        let its_js = property.symbol().map_or(member.clone(), |(js, _)| js);
        let of_type = |its_js: &str| HostItem::Global {
          js: format!("{}.{}", js, its_js),
          ty: TypeExpr::lower(property.ty()),
        };
        // (A constant, which starts with a capital, is the type's, and each of its values'.)
        let is_constant = property.is_let() && member.starts_with(char::is_uppercase);
        if property.is_of_type() || is_constant {
          add(format!("{}::{}", name, member), of_type(&its_js));
          if property.is_of_type() {
            continue;
          }
        }
        members.push(HostMember {
          js: its_js,
          name: member,
          is: HostMemberIs::Property {
            ty: match property.is_optional() {
              true => maybe(TypeExpr::lower(property.ty())),
              false => TypeExpr::lower(property.ty()),
            },
            set: !property.is_let() && !ty.is_options(),
            optional: property.is_optional(),
          },
        });
      }
      for function in ty.functions() {
        let Some((member, its_js, signature, has_self)) = self.host_function(&function) else {
          continue;
        };
        if has_self {
          let had = members.iter_mut().find(|m| m.name == member);
          if let Some(HostMemberIs::Method(all)) = had.map(|m| &mut m.is) {
            all.push(signature);
            continue;
          }
          members.push(HostMember {
            name: member,
            js: its_js.unwrap_or_else(|| function_name(&function)),
            is: HostMemberIs::Method(vec![signature]),
          });
          continue;
        }
        let makes = member == "new" && its_js.is_none();
        let js = match (makes, its_js) {
          (true, _) => js.clone(),
          (false, its_js) => format!("{}.{}", js, its_js.unwrap_or(member.clone())),
        };
        let function = HostFunction {
          js,
          makes,
          signatures: vec![signature],
        };
        add(
          format!("{}::{}", name, member),
          HostItem::Function(function),
        );
      }
      let item = HostType {
        js,
        parent: ty.parent().map(|t| TypeExpr::lower(Some(t))),
        members,
        options: ty.is_options(),
      };
      add(name, HostItem::Type(item));
    }
    for global in block.lets() {
      let Some(name) = global.name().map(|n| n.text().to_string()) else {
        continue;
      };
      let js = named(global.symbol().map_or(name.clone(), |(js, _)| js));
      let ty = TypeExpr::lower(global.ty());
      add(name, HostItem::Global { js, ty });
    }
    for function in block.functions() {
      let Some((name, js, signature, has_self)) = self.host_function(&function) else {
        continue;
      };
      if has_self {
        self.foreign_problems.push(ForeignProblem {
          span: function.span(),
          message: format!("`{}` takes `self`, but isn't in a type", name),
          label: "a function of no type".to_string(),
        });
        continue;
      }
      let function = HostFunction {
        js: named(js.unwrap_or(name.clone())),
        makes: false,
        signatures: vec![signature],
      };
      add(name, HostItem::Function(function));
    }
    let made = items.into_iter().map(|(name, item)| Stmt::Host {
      name,
      pub_vis,
      item,
    });
    made.collect()
  }

  /// Reports what `block` declares twice, other than a function, which can be called in several
  /// ways, and types that inherit from themselves.
  fn host_names_once(&mut self, block: &ast::stmt::ExternBlock) {
    // (`function`: whether it's one, which another function doesn't clash with.)
    type Seen = HashMap<String, bool>;
    let mut once =
      |name: Option<syntax::SyntaxToken>, of: &str, key: &str, function: bool, seen: &mut Seen| {
        let Some(name) = name else { return };
        let had = seen.insert(format!("{}{}", key, name.text()), function);
        if had.is_some_and(|had| !(had && function)) {
          self.foreign_problems.push(ForeignProblem {
            span: name.text_range(),
            message: format!("`{}{}` is declared twice", of, name.text()),
            label: "declared before this".to_string(),
          });
        }
      };
    // What's the type's own has names of its own: `Response::json` and a response's `json`.
    const OWN: &str = "::";
    let mut seen = Seen::new();
    for ty in block.types() {
      let of = ty.name().map(|n| format!("{}::", n.text()));
      once(ty.name(), "", "", false, &mut seen);
      let (of, mut members) = (of.unwrap_or_default(), Seen::new());
      for property in ty.properties() {
        let key = if property.is_of_type() { OWN } else { "" };
        once(property.name(), &of, key, false, &mut members);
      }
      for function in ty.functions() {
        let function = function.function();
        let first = function.params().next();
        let key = match first.is_some_and(|p| p.text() == "self") {
          true => "",
          false => OWN,
        };
        once(function.name(), &of, key, true, &mut members);
      }
    }
    for global in block.lets() {
      once(global.name(), "", "", false, &mut seen);
    }
    for function in block.functions() {
      once(function.function().name(), "", "", true, &mut seen);
    }
    self.host_shapes(block);
    let parents: HashMap<String, String> = block
      .types()
      .filter_map(|ty| match TypeExpr::lower(ty.parent()) {
        TypeExpr::Named { path, .. } => Some((ty.name()?.text().to_string(), path.join("::"))),
        _ => None,
      })
      .collect();
    for ty in block.types() {
      let Some(name) = ty.name() else { continue };
      let mut above = parents.get(name.text());
      // (One that's under a type that inherits from itself isn't at fault.)
      for _ in 0..parents.len() {
        if above.is_some_and(|a| a == name.text()) {
          self.foreign_problems.push(ForeignProblem {
            span: name.text_range(),
            message: format!("`{}` inherits from itself", name.text()),
            label: "what it inherits from leads back here".to_string(),
          });
          break;
        }
        above = above.and_then(|a| parents.get(a));
      }
    }
  }

  /// Reports what's in a type that only options have, and options that inherit from what isn't any.
  fn host_shapes(&mut self, block: &ast::stmt::ExternBlock) {
    let name = |ty: &ast::stmt::ExternType| ty.name().map(|n| n.text().to_string());
    let options: HashMap<String, bool> = block
      .types()
      .filter_map(|ty| Some((name(&ty)?, ty.is_options())))
      .collect();
    for ty in block.types() {
      let Some(own) = ty.name() else { continue };
      let mut problem = |span: TextRange, message: String, label: &str| {
        self.foreign_problems.push(ForeignProblem {
          span,
          message,
          label: label.to_string(),
        })
      };
      if !ty.is_options() {
        for property in ty.properties().filter(|p| p.is_optional()) {
          let Some(name) = property.name() else {
            continue;
          };
          problem(
            name.text_range(),
            format!("`{}::{}` can't be left out", own.text(), name.text()),
            "only one of some options may be: `type A = { a?: string }`",
          );
        }
      }
      let parent = ty.parent().map(|parent| TypeExpr::lower(Some(parent)));
      if let Some(TypeExpr::Named { path, .. }) = parent {
        let parent = path.join("::");
        if options.get(&parent).is_some_and(|o| *o != ty.is_options()) {
          let (one, other) = match ty.is_options() {
            true => ("is options", "isn't"),
            false => ("isn't options", "is"),
          };
          problem(
            own.text_range(),
            format!("`{}` {}, and `{}` {}", own.text(), one, parent, other),
            "it can't inherit from that",
          );
        }
      }
    }
  }

  /// The name of `function`, what JavaScript calls it if that's written, what it takes and gives,
  /// and whether it has a `self`.
  fn host_function(
    &mut self,
    function: &ast::stmt::ExternFunction,
  ) -> Option<(String, Option<String>, HostSignature, bool)> {
    let ast = function.function();
    let name = ast.name()?.text().to_string();
    let takes = function.takes();
    let mut params = Vec::new();
    let mut has_self = false;
    let last = takes.len().saturating_sub(1);
    let written = ast.params().zip(ast.param_types()).zip(takes).enumerate();
    for (i, ((param, ty), (optional, variadic))) in written {
      let text = param.text().to_string();
      if i == 0 && text == "self" {
        has_self = true;
        continue;
      }
      let problem = |span: TextRange, message: String, label: &str| ForeignProblem {
        span,
        message,
        label: label.to_string(),
      };
      if ty.is_none() {
        let message = format!("parameter `{}` of `{}` has no type", text, name);
        let at = param.text_range();
        let label = "what it takes is for the declaration to say";
        self.foreign_problems.push(problem(at, message, label));
      }
      if variadic && i != last {
        let message = format!("parameter `{}` of `{}` isn't its last", text, name);
        let at = param.text_range();
        let label = "it takes every argument from here on";
        self.foreign_problems.push(problem(at, message, label));
      }
      params.push(HostParam {
        name: text,
        ty: TypeExpr::lower(ty),
        optional,
        variadic,
      });
    }
    if name == LOOP && (!has_self || !params.is_empty()) {
      self.foreign_problems.push(ForeignProblem {
        span: function.span(),
        message: format!("`{}` takes `self`, and nothing else", LOOP),
        label: "what a loop goes over is a list: `f for(self): [string]`".to_string(),
      });
    }
    if let Some(TypeExpr::Named { path, args, span }) =
      ast.return_type().map(|t| TypeExpr::lower(Some(t)))
    {
      let fills = |arg: &TypeExpr| match arg {
        TypeExpr::Named { path, .. } => params.iter().any(|p| [p.name.as_str()] == path[..]),
        _ => false,
      };
      if path == [FILLED] && !(args.len() == 1 && fills(&args[0])) {
        self.foreign_problems.push(ForeignProblem {
          span,
          message: format!(
            "`{}` doesn't say which of its parameters `{}` fills",
            FILLED, name
          ),
          label: "name one: `f go(a: Float32Array): Filled<a>`".to_string(),
        });
      }
    }
    let signature = HostSignature {
      params,
      ret: ast.return_type().map(|t| TypeExpr::lower(Some(t))),
    };
    let js = function.symbol().map(|(js, _)| js);
    Some((name, js, signature, has_self))
  }
}

/// `Filled<array>`: what a function gives that writes to its parameter `array`.
pub const FILLED: &str = "Filled";

/// The method that says what a loop over one goes over: `f for(self): [Node]`.
pub const LOOP: &str = "for";

/// `Option<ty>`, unless it's one already.
fn maybe(ty: TypeExpr) -> TypeExpr {
  match &ty {
    TypeExpr::Named { path, .. } if path == &["Option"] => ty,
    _ => TypeExpr::Named {
      path: vec!["Option".to_string()],
      span: ty.span().unwrap_or_default(),
      args: vec![ty],
    },
  }
}

fn function_name(function: &ast::stmt::ExternFunction) -> String {
  let name = function.function().name();
  name.map(|n| n.text().to_string()).unwrap_or_default()
}
