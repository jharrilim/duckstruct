//! What JavaScript has, as a module declares it in an `extern "js"` block (docs/design/browser.md):
//! types whose values the browser makes, with their members, and functions and values of its own.

use std::collections::{HashMap, HashSet};

use data_structures::FxIndexMap;
use syntax::TextRange;

use crate::db::ForeignProblem;
use crate::stmt::Stmt;
use crate::ty::TypeExpr;
use crate::Database;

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
}

#[derive(Debug, Clone, PartialEq)]
pub struct HostType {
  /// What JavaScript calls it.
  pub js: String,
  /// What it inherits from.
  pub parent: Option<TypeExpr>,
  pub members: Vec<HostMember>,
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
  },
  Method(HostSignature),
}

#[derive(Debug, Clone, PartialEq)]
pub struct HostFunction {
  /// How JavaScript names it: `fetch`, `URL.createObjectURL`, or the class it makes one of.
  pub js: String,
  /// Whether it's called with `new`.
  pub makes: bool,
  pub signature: HostSignature,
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
            HostMemberIs::Method(signature) => signature.types_mut(&mut out),
          }
        }
      }
      Self::Function(function) => function.signature.types_mut(&mut out),
      Self::Global { ty, .. } => out.push(ty),
      Self::Names(cases) => out.extend(cases.iter_mut().map(|(_, ty)| ty)),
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
            HostMemberIs::Method(signature) => signature.types(&mut out),
          }
        }
      }
      Self::Function(function) => function.signature.types(&mut out),
      Self::Global { ty, .. } => out.push(ty),
      Self::Names(cases) => out.extend(cases.iter().map(|(_, ty)| ty)),
    }
    out
  }
}

impl HostSignature {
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
    self.host_names_once(&block);
    let mut out = Vec::new();
    let mut add = |name: String, item: HostItem| {
      out.push(Stmt::Host {
        name,
        pub_vis,
        item,
      })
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
      let mut members = Vec::new();
      for property in ty.properties() {
        let Some(member) = property.name().map(|n| n.text().to_string()) else {
          continue;
        };
        members.push(HostMember {
          js: property.symbol().map_or(member.clone(), |(js, _)| js),
          name: member,
          is: HostMemberIs::Property {
            ty: TypeExpr::lower(property.ty()),
            set: !property.is_let(),
          },
        });
      }
      for function in ty.functions() {
        let Some((member, js, signature, has_self)) = self.host_function(&function) else {
          continue;
        };
        if has_self {
          members.push(HostMember {
            name: member,
            js: js.unwrap_or_else(|| function_name(&function)),
            is: HostMemberIs::Method(signature),
          });
          continue;
        }
        let makes = member == "new" && js.is_none();
        let js = match (makes, js) {
          (true, _) => name.clone(),
          (false, js) => format!("{}.{}", name, js.unwrap_or(member.clone())),
        };
        let function = HostFunction {
          js,
          makes,
          signature,
        };
        add(
          format!("{}::{}", name, member),
          HostItem::Function(function),
        );
      }
      let item = HostType {
        js: name.clone(),
        parent: ty.parent().map(|t| TypeExpr::lower(Some(t))),
        members,
      };
      add(name, HostItem::Type(item));
    }
    for global in block.lets() {
      let Some(name) = global.name().map(|n| n.text().to_string()) else {
        continue;
      };
      let js = global.symbol().map_or(name.clone(), |(js, _)| js);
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
        js: js.unwrap_or(name.clone()),
        makes: false,
        signature,
      };
      add(name, HostItem::Function(function));
    }
    out
  }

  /// Reports what `block` declares twice, and types that inherit from themselves.
  fn host_names_once(&mut self, block: &ast::stmt::ExternBlock) {
    let mut twice = |name: Option<syntax::SyntaxToken>, of: &str, seen: &mut HashSet<String>| {
      let Some(name) = name else { return };
      if !seen.insert(name.text().to_string()) {
        self.foreign_problems.push(ForeignProblem {
          span: name.text_range(),
          message: format!("`{}{}` is declared twice", of, name.text()),
          label: "declared before this".to_string(),
        });
      }
    };
    let mut seen = HashSet::new();
    for ty in block.types() {
      let of = ty.name().map(|n| format!("{}::", n.text()));
      twice(ty.name(), "", &mut seen);
      let (of, mut members) = (of.unwrap_or_default(), HashSet::new());
      for property in ty.properties() {
        twice(property.name(), &of, &mut members);
      }
      for function in ty.functions() {
        twice(function.function().name(), &of, &mut members);
      }
    }
    for global in block.lets() {
      twice(global.name(), "", &mut seen);
    }
    for function in block.functions() {
      twice(function.function().name(), "", &mut seen);
    }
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
    let signature = HostSignature {
      params,
      ret: ast.return_type().map(|t| TypeExpr::lower(Some(t))),
    };
    let js = function.symbol().map(|(js, _)| js);
    Some((name, js, signature, has_self))
  }
}

fn function_name(function: &ast::stmt::ExternFunction) -> String {
  let name = function.function().name();
  name.map(|n| n.text().to_string()).unwrap_or_default()
}
