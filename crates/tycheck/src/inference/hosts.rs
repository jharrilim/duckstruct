//! The browser's objects: what an `extern "js"` block declares of them, and what can be done
//! with one (docs/design/browser.md).
//!
//! A value of one has the type [`Ty::Host`], with the types it inherits from, so that one type
//! fits another without asking what the program declares. Its properties and methods are looked
//! up here, by the names they're declared with, and their types worked out where they're used: a
//! page uses few of the thousands there are.

use hir::host::{HostItem, HostMember, HostMemberIs, HostSignature, HostTable};
use hir::ty::TypeExpr;

use super::*;
use crate::typed_hir::HostOp;

/// The strings known to be given for a call's parameters, by name: what `EventOf<type>` is.
type Known = Vec<(String, Option<Rc<str>>)>;

/// How far a name may be from another for that to be what was meant.
const MISSPELT: usize = 3;

impl TyCheck {
  /// What the program declares of the browser's.
  pub fn hosts(&self) -> &HostTable {
    &self.hosts
  }

  /// The same, for a backend.
  pub fn host_type(&self, name: &str) -> Option<Ty> {
    self.host_named(name)
  }

  /// The members of browser types that the program uses, by the browser's names: `Element.id`, of
  /// the type each is declared in. For telling which have a test.
  pub fn hosts_used(&self) -> std::collections::BTreeSet<String> {
    let mut used = std::collections::BTreeSet::new();
    for expr in self.ty_db.exprs() {
      let TypedExpr::Host { op, args, .. } = expr else {
        continue;
      };
      match op {
        HostOp::Get(js) | HostOp::Set(js) | HostOp::CallMethod(js) => {
          let object = self.ty_db.expr(&args[0]).ty();
          for one in object.each().iter() {
            let Ty::Host(lineage) = one else { continue };
            let of = lineage.iter().find(|name| match self.hosts.get(&***name) {
              Some(HostItem::Type(ty)) => ty.members.iter().any(|m| m.js == *js),
              _ => false,
            });
            used.extend(of.map(|of| format!("{}.{}", hir::own_name(of), js)));
          }
        }
        HostOp::New(js) => {
          used.insert(format!("{}.new", js));
        }
        HostOp::Call(js) => {
          used.insert(js.clone());
        }
        HostOp::Global(_) | HostOp::Function(_) | HostOp::Method { .. } | HostOp::SetAny(_) => {}
      }
    }
    used
  }

  /// The type of a browser object, `name`, with those it inherits from.
  pub(super) fn host_named(&self, name: &str) -> Option<Ty> {
    let mut lineage: Vec<Name> = Vec::new();
    let mut at = name;
    while let Some(HostItem::Type(ty)) = self.hosts.get(at) {
      let name = Name::new(at);
      if lineage.contains(&name) {
        break;
      }
      lineage.push(name);
      at = match &ty.parent {
        Some(TypeExpr::Named { path, .. }) if path.len() == 1 => &path[0],
        _ => break,
      };
    }
    (!lineage.is_empty()).then(|| Ty::Host(lineage.into()))
  }

  /// The member `field` of a browser object with these types: its own, or one it inherits.
  fn host_member(&self, lineage: &[Name], field: &str) -> Option<HostMember> {
    lineage
      .iter()
      .find_map(|name| match self.hosts.get(&**name) {
        Some(HostItem::Type(ty)) => ty.members.iter().find(|m| m.name == field).cloned(),
        _ => None,
      })
  }

  /// `ty`, as a call says it is: `EventOf<type>` is what the string given for `type` picks, or
  /// what any other does.
  fn picked(&self, ty: &TypeExpr, known: &Known) -> TypeExpr {
    let pick = |t: &TypeExpr| self.picked(t, known);
    let boxed = |t: &Option<Box<TypeExpr>>| t.as_ref().map(|t| Box::new(pick(t)));
    match ty {
      TypeExpr::Named { path, args, span } => {
        let cases = match path.as_slice() {
          [name] => match self.hosts.get(name) {
            Some(HostItem::Names(cases)) => Some(cases),
            _ => None,
          },
          _ => None,
        };
        let Some(cases) = cases else {
          return TypeExpr::Named {
            path: path.clone(),
            args: args.iter().map(pick).collect(),
            span: *span,
          };
        };
        let param = match args.as_slice() {
          [TypeExpr::Named { path, .. }] => path.first(),
          _ => None,
        };
        let given = param
          .and_then(|param| known.iter().find(|(name, _)| name == param))
          .and_then(|(_, given)| given.as_deref());
        let of = |case: Option<&str>| cases.iter().find(|(text, _)| text.as_deref() == case);
        let case = given.and_then(|given| of(Some(given))).or_else(|| of(None));
        case.map_or(TypeExpr::Missing, |(_, ty)| pick(ty))
      }
      TypeExpr::Array(of) => TypeExpr::Array(Box::new(pick(of))),
      TypeExpr::Shape(fields) => {
        TypeExpr::Shape(fields.iter().map(|(n, t)| (n.clone(), pick(t))).collect())
      }
      TypeExpr::Function { params, ret } => TypeExpr::Function {
        params: params.iter().map(pick).collect(),
        ret: boxed(ret),
      },
      TypeExpr::Union(of) => TypeExpr::Union(of.iter().map(pick).collect()),
      TypeExpr::Tuple(of) => TypeExpr::Tuple(of.iter().map(pick).collect()),
      TypeExpr::CFunction { .. } | TypeExpr::Missing => ty.clone(),
    }
  }

  fn host_ty(&mut self, ty: &TypeExpr, known: &Known, module_map: Option<&ModuleMap<'_>>) -> Ty {
    let ty = self.picked(ty, known);
    self.resolve_type(&ty, module_map)
  }

  /// What `ty` takes: an `Option`'s value may be given as it is.
  fn host_takes(ty: Ty) -> Ty {
    let some = ty.each().iter().find_map(|m| match m {
      Ty::Instance(name, args, _) if name.ends_with("Option::Some") => args.first().cloned(),
      _ => None,
    });
    match some {
      Some(some) => Ty::union([some, ty]),
      None => ty,
    }
  }

  /// The same for `given`, which when it's an `Option` is to be one itself.
  fn host_takes_of(&self, ty: Ty, given: TypedDatabaseIdx) -> Ty {
    let of_option = |t: &Ty| match t {
      Ty::Instance(name, ..) => hir::own_name(name).starts_with("Option::"),
      _ => false,
    };
    match self.ty_db.expr(&given).ty().each().iter().all(of_option) {
      true => ty,
      false => Self::host_takes(ty),
    }
  }

  /// Defines what the program's `extern "js"` blocks declare, which can be used anywhere.
  pub(super) fn declare_hosts(&mut self, scope: &mut Scope, module_map: Option<&ModuleMap<'_>>) {
    let hosts = Rc::clone(&self.hosts);
    for (name, item) in hosts.iter() {
      let (op, ty) = match item {
        HostItem::Global { js, ty } => {
          let reported = self.diagnostics.bundle.items.len();
          let ty = self.host_ty(ty, &Known::new(), module_map);
          self.diagnostics.bundle.items.truncate(reported);
          (HostOp::Global(js.clone()), ty)
        }
        HostItem::Function(_) => (HostOp::Function(name.clone()), Ty::Generic),
        HostItem::Type(_) | HostItem::Names(_) => continue,
      };
      let args = Vec::new();
      let value = self.ty_db.alloc(TypedExpr::Host { op, args, ty });
      scope.define(name.clone(), value);
    }
  }

  /// Reports what's wrong with a declaration written in the program. (A module's own is for
  /// that module's tests.)
  pub(super) fn check_host(
    &mut self,
    name: &str,
    item: &HostItem,
    module_map: Option<&ModuleMap<'_>>,
  ) {
    if hir::own_name(name) != name {
      return;
    }
    for ty in item.types() {
      self.host_ty(ty, &Known::new(), module_map);
    }
    for ty in item.types() {
      if let Some(span) = option_inside(ty, true) {
        self.diagnostics.push(
          Diagnostic::error(
            "ffi::declaration",
            "an `Option` in another type isn't made from `null`".to_string(),
            span,
          )
          .with_primary_label("only one that's the whole type is".to_string()),
        );
      }
    }
    let HostItem::Type(ty) = item else {
      return;
    };
    let Some(TypeExpr::Named { path, span, .. }) = &ty.parent else {
      return;
    };
    // (One that isn't a type at all is told of above.)
    let reported = self.diagnostics.bundle.items.len();
    let parent = self.resolve_type(ty.parent.as_ref().unwrap_or(&TypeExpr::Missing), module_map);
    self.diagnostics.bundle.items.truncate(reported);
    if !matches!(parent, Ty::Host(_) | Ty::Error) {
      self.diagnostics.push_labeled(
        "ffi::declaration",
        format!("`{}` can't inherit from `{}`", name, path.join("::")),
        *span,
        "not a type of an `extern \"js\"` block".to_string(),
      );
    }
  }

  /// Reading `field` of `object`, a browser object or one of several, or naming a method of it
  /// that's to be called.
  pub(super) fn host_access(
    &mut self,
    object: TypedDatabaseIdx,
    field: &str,
    span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let ty = self.ty_db.expr(&object).ty();
    let mut found: Option<HostMember> = None;
    let mut tys = Vec::new();
    for one in ty.each() {
      let Ty::Host(lineage) = one else {
        continue;
      };
      let Some(member) = self.host_member(lineage, field) else {
        self.push_no_host_member(&ty, lineage, field, span);
        return self.ty_db.alloc(TypedExpr::Error);
      };
      if let HostMemberIs::Property { ty, .. } = &member.is {
        tys.push(self.host_ty(ty, &Known::new(), module_map));
      }
      let alike = match &found {
        None => true,
        Some(found) => match (&found.is, &member.is) {
          (HostMemberIs::Method(a), HostMemberIs::Method(b)) => found.js == member.js && a == b,
          (HostMemberIs::Property { .. }, HostMemberIs::Property { .. }) => found.js == member.js,
          _ => false,
        },
      };
      if !alike {
        self.diagnostics.push(
          Diagnostic::error(
            "type::unknown_field",
            format!("`{}` differs from one `{}` to another", field, ty.written()),
            span,
          )
          .with_primary_label("not the same for each".to_string())
          .with_help("find which it is first, with `is`".to_string()),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
      found.get_or_insert(member);
    }
    let Some(member) = found else {
      return self.ty_db.alloc(TypedExpr::Error);
    };
    let (op, ty) = match member.is {
      HostMemberIs::Property { .. } => (HostOp::Get(member.js), Ty::union(tys)),
      HostMemberIs::Method(_) if self.called_access => (
        HostOp::Method {
          name: field.to_string(),
          js: member.js,
        },
        Ty::Generic,
      ),
      HostMemberIs::Method(_) => {
        let method = format!("`{}` is a method of `{}`", field, ty.written());
        self.push_host_not_called(method, field, span);
        return self.ty_db.alloc(TypedExpr::Error);
      }
    };
    self.ty_db.alloc(TypedExpr::Host {
      op,
      args: vec![object],
      ty,
    })
  }

  /// A browser function that's used as a value: called apart from its object it doesn't work, and
  /// one that takes a function has to be seen called.
  fn push_host_not_called(&mut self, what: String, name: &str, span: TextRange) {
    self.diagnostics.push(
      Diagnostic::error(
        "type::browser_function",
        format!("{}, which can only be called", what),
        span,
      )
      .with_primary_label("isn't called here".to_string())
      .with_help(format!(
        "write a function that calls it: `f(x) = object.{}(x)`",
        name
      )),
    );
  }

  /// Reports `value`, if it's a browser function that isn't being called.
  pub(super) fn check_host_value(&mut self, value: TypedDatabaseIdx, span: TextRange) -> bool {
    let TypedExpr::Host {
      op: HostOp::Function(name),
      ..
    } = self.ty_db.expr(&value)
    else {
      return true;
    };
    let name = hir::own_name(name).to_string();
    self.diagnostics.push(
      Diagnostic::error(
        "type::browser_function",
        format!(
          "`{}` is a function of the browser's, which can only be called",
          name
        ),
        span,
      )
      .with_primary_label("isn't called here".to_string())
      .with_help(format!(
        "write a function that calls it: `f(x) = {}(x)`",
        name
      )),
    );
    false
  }

  fn push_no_host_member(&mut self, ty: &Ty, lineage: &[Name], field: &str, span: TextRange) {
    let members = lineage.iter().filter_map(|n| match self.hosts.get(&**n) {
      Some(HostItem::Type(ty)) => Some(&ty.members),
      _ => None,
    });
    let own = members.flatten().map(|m| (m.name.as_str(), m.js.as_str()));
    // (Those of `browser`'s that the program doesn't name.)
    let others = self.host_names.into_iter().flat_map(|names| {
      let of = lineage.iter().filter_map(|n| n.strip_prefix("browser/"));
      of.flat_map(names).collect::<Vec<_>>()
    });
    let members: Vec<(&str, &str)> = own.chain(others).collect();
    // Written as JavaScript has it, or nearly right.
    let meant = members.iter().find(|(_, js)| *js == field).or_else(|| {
      members
        .iter()
        .map(|m| (distance::levenshtein(m.0, field), m))
        // (Most of it right: `key` isn't `new`, which is the type's anyway.)
        .filter(|(far, m)| *far < MISSPELT && *far * 2 < m.0.len() && m.0 != "new")
        .min_by_key(|(far, _)| *far)
        .map(|(_, m)| m)
    });
    let help = meant.map(|(name, js)| match *js == field {
      true => format!(
        "it's `{}` here: the browser's names are in snake_case",
        name
      ),
      false => format!("did you mean `{}`?", name),
    });
    let one = Ty::Host(lineage.into());
    let label = match ty {
      Ty::Union(_) => format!("this may be {}", crate::english::a(one.written())),
      _ => format!("this is {}", crate::english::a(one.written())),
    };
    let message = format!("`{}` has no field or method `{}`", one.written(), field);
    let mut diagnostic =
      Diagnostic::error("type::unknown_field", message, span).with_primary_label(label);
    diagnostic.help.extend(help);
    self.diagnostics.push(diagnostic);
  }

  /// Whether `callee` is a function of the browser's.
  pub(super) fn is_host_function(&self, callee: &TypedDatabaseIdx) -> bool {
    matches!(
      self.ty_db.expr(callee),
      TypedExpr::Host {
        op: HostOp::Function(_) | HostOp::Method { .. },
        ..
      }
    )
  }

  /// A call of `callee`, a function of the browser's, with `args`.
  pub(super) fn host_call(
    &mut self,
    scope: &mut Scope,
    callee: &TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let (name, op, object, signature) = match self.ty_db.expr(callee).clone() {
      TypedExpr::Host {
        op: HostOp::Function(name),
        ..
      } => {
        let Some(HostItem::Function(function)) = self.hosts.get(&name) else {
          return self.ty_db.alloc(TypedExpr::Error);
        };
        let op = match function.makes {
          true => HostOp::New(function.js.clone()),
          false => HostOp::Call(function.js.clone()),
        };
        let signature = function.signature.clone();
        (hir::own_name(&name).to_string(), op, None, signature)
      }
      TypedExpr::Host {
        op: HostOp::Method { name, js },
        args,
        ..
      } => {
        let object = args[0];
        let ty = self.ty_db.expr(&object).ty();
        let member = match ty.each().first() {
          Some(Ty::Host(lineage)) => self.host_member(lineage, &name),
          _ => None,
        };
        let Some(HostMemberIs::Method(signature)) = member.map(|m| m.is) else {
          return self.ty_db.alloc(TypedExpr::Error);
        };
        (name, HostOp::CallMethod(js), Some(object), signature)
      }
      _ => return self.ty_db.alloc(TypedExpr::Error),
    };
    let arguments = ast.arguments();
    if let Some(named) = arguments.iter().find(|a| a.name.is_some()) {
      self.diagnostics.push(
        Diagnostic::error(
          "type::named_argument",
          "this call can't take arguments by name".to_string(),
          named.span,
        )
        .with_primary_label(format!("`{}` is the browser's", name))
        .with_help("give its arguments in order".to_string()),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let HostSignature { params, ret } = signature;
    let least = params.iter().filter(|p| !p.optional && !p.variadic).count();
    let variadic = params.last().is_some_and(|p| p.variadic);
    if args.len() < least || (args.len() > params.len() && !variadic) {
      self.push_host_arity(&name, least, params.len(), variadic, args.len(), ast.span());
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let known: Known = params
      .iter()
      .enumerate()
      .map(|(i, param)| {
        let given = args.get(i).map(|a| self.ty_db.expr(a).ty());
        let text = match given {
          Some(Ty::String(text)) => text,
          _ => None,
        };
        (param.name.clone(), text)
      })
      .collect();
    let mut formals = Vec::with_capacity(args.len());
    for i in 0..args.len() {
      let param = &params[i.min(params.len() - 1)];
      let ty = match self.host_ty(&param.ty, &known, module_map) {
        // One that doesn't say what it gives may give anything, which nothing is done with.
        Ty::Function { params, ret } => Ty::Function {
          params,
          ret: ret.filter(|ret| !matches!(**ret, Ty::Generic)),
        },
        ty => self.host_takes_of(ty, args[i]),
      };
      formals.push(ty);
    }
    let args: Vec<TypedDatabaseIdx> = args
      .iter()
      .zip(&formals)
      .map(|(arg, formal)| self.convert_to(*arg, formal, ast.span()))
      .collect();
    let mut handled = Vec::new();
    // What the browser calls a function with is known here, not what any other would.
    let mut checked = formals.clone();
    let what = format!("the function given to `{}`", name);
    for (i, formal) in formals.iter().enumerate() {
      let Some((params, ret)) = self.handles(formal, args[i]) else {
        continue;
      };
      checked[i] = Ty::Generic;
      let handler = (args[i], i);
      if let Some(call) = self.check_handler(scope, &what, handler, &params, ret, ast, module_map) {
        handled.push((i, call));
      }
    }
    if !self.check_positional_args(&name, &checked, &args, ast, module_map) {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let ty = match &ret {
      Some(ret) => self.host_ty(ret, &known, module_map),
      None => match &op {
        HostOp::New(js) => self.host_ty_of_class(callee, js),
        _ => Ty::Void,
      },
    };
    let first = object.is_some() as usize;
    let args = object.into_iter().chain(args).collect();
    let call = self.ty_db.alloc(TypedExpr::Host { op, args, ty });
    for (i, handler) in handled {
      self.handler_calls.insert((call, i + first), handler);
    }
    call
  }

  /// What `T::new` gives when it doesn't say: a `T`.
  fn host_ty_of_class(&self, callee: &TypedDatabaseIdx, js: &str) -> Ty {
    let class = match self.ty_db.expr(callee) {
      TypedExpr::Host {
        op: HostOp::Function(name),
        ..
      } => name.rsplit_once("::").map(|(class, _)| class),
      _ => None,
    };
    self.host_named(class.unwrap_or(js)).unwrap_or(Ty::Generic)
  }

  /// What a function given where `formal` is taken is called with, and is to give, if `given`
  /// is one.
  fn handles(&self, formal: &Ty, given: TypedDatabaseIdx) -> Option<(Vec<Ty>, Option<Ty>)> {
    let given = self.ty_db.expr(&given).ty();
    if !matches!(given, Ty::Function { .. } | Ty::Generic) {
      return None;
    }
    // (One that may be left out is taken as it is too: see `host_takes`.)
    let only = !matches!(formal, Ty::Union(_)) || matches!(given, Ty::Function { .. });
    formal.each().iter().find_map(|one| match one {
      Ty::Function { params, ret } if only => {
        // One that doesn't say what it gives may give anything, which nothing is done with.
        let ret = ret.as_deref().filter(|r| !matches!(r, Ty::Generic));
        Some((params.clone(), ret.cloned()))
      }
      _ => None,
    })
  }

  /// Checks a function given to the browser (`what`, for messages, and the `at`th of what's given in
  /// `ast`), which calls it with values of types `params` and is given a `ret`: the call it makes.
  #[allow(clippy::too_many_arguments)]
  fn check_handler(
    &mut self,
    scope: &mut Scope,
    what: &str,
    (function, at): (TypedDatabaseIdx, usize),
    params: &[Ty],
    ret: Option<Ty>,
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<TypedDatabaseIdx> {
    let span = ast.args().nth(at).map_or(ast.span(), |a| a.span());
    let declared = match self.ty_db.expr(&function).ty() {
      Ty::Function { params, .. } => params,
      _ => vec![Ty::Generic; params.len()],
    };
    let takes = declared.len();
    if takes > params.len() {
      self.push_handler_arity(what, params.len(), takes, ast, at);
      return None;
    }
    let wrong = params
      .iter()
      .zip(&declared)
      .find(|(given, takes)| !self.conforms(given, takes, module_map));
    if let Some((given, takes)) = wrong {
      let given = crate::english::a(given.written());
      self.diagnostics.push_labeled(
        "type::argument",
        format!("{} is called with {}", what, given),
        span,
        format!("this takes {}", crate::english::a(takes.written())),
      );
      return None;
    }
    let call = self.handler_call(scope, function, &params[..takes], ast, module_map);
    if let Some(ret) = ret.filter(|r| !matches!(r, Ty::Void)) {
      let gives = self.ty_db.expr(&call).ty();
      if !matches!(gives, Ty::Generic | Ty::Error) && !self.conforms(&gives, &ret, module_map) {
        self.diagnostics.push_labeled(
          "type::argument",
          format!("{} gives the wrong type", what),
          span,
          format!(
            "it's to give `{}`, but gives `{}`",
            ret.written(),
            gives.written()
          ),
        );
      }
    }
    Some(call)
  }

  /// The call that the browser makes of `function`, given to it: with values of types `params`.
  /// The function's body is checked for them, and has a version for them where it's to.
  fn handler_call(
    &mut self,
    scope: &mut Scope,
    function: TypedDatabaseIdx,
    params: &[Ty],
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let given: Vec<TypedDatabaseIdx> = params
      .iter()
      .map(|ty| self.alloc_binding("the browser's", ty.clone()))
      .collect();
    let call = self.infer_function_call_impl(scope, &function, &given, ast, module_map);
    self.note_value_call(scope, function, call);
    call
  }

  fn push_handler_arity(
    &mut self,
    what: &str,
    given: usize,
    takes: usize,
    ast: &ast::expr::FunctionCall,
    at: usize,
  ) {
    let span = ast.args().nth(at).map_or(ast.span(), |a| a.span());
    let n = |k: usize| format!("{} argument{}", k, if k == 1 { "" } else { "s" });
    self.diagnostics.push_labeled(
      "type::arity",
      format!("{} is called with {}", what, n(given)),
      span,
      format!("this takes {}", n(takes)),
    );
  }

  fn push_host_arity(
    &mut self,
    name: &str,
    least: usize,
    most: usize,
    variadic: bool,
    found: usize,
    span: TextRange,
  ) {
    let what = format!("`{}`", name);
    if variadic {
      let s = if least == 1 { "" } else { "s" };
      let were = if found == 1 { "was" } else { "were" };
      self.diagnostics.push_labeled(
        "type::arity",
        format!("{what} takes {least} argument{s} or more but {found} {were} given"),
        span,
        format!("expected {least} or more, found {found}"),
      );
    } else if least == most {
      self.push_arity(&what, most, found, span);
    } else {
      self.push_arity_between(&what, least, most, found, span);
    }
  }

  /// Whether some browser object the program knows of has a property `field` that can be set.
  fn may_be_set(&self, field: &str) -> bool {
    self
      .host_members(field)
      .iter()
      .any(|(_, m)| matches!(m.is, HostMemberIs::Property { set: true, .. }))
  }

  /// The members called `field` of the types the program declares, each with its type.
  pub fn host_members(&self, field: &str) -> Vec<(&str, &HostMember)> {
    let mut found = Vec::new();
    for (name, item) in self.hosts.iter() {
      if let HostItem::Type(ty) = item {
        let members = ty.members.iter().filter(|m| m.name == field);
        found.extend(members.map(|m| (name.as_str(), m)));
      }
    }
    found
  }

  /// `target = value`: a property of a browser object, and nothing else.
  pub(super) fn infer_set(
    &mut self,
    scope: &mut Scope,
    target: &DatabaseIdx,
    value: &DatabaseIdx,
    span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let hir_db = Rc::clone(&self.hir_db);
    let Expr::ObjectFieldAccess { object, field, ast } = hir_db.get_expr(target) else {
      let shown = match hir_db.get_expr(target) {
        Expr::VariableRef { var, .. } => Some(hir::own_name(var).to_string()),
        _ => None,
      };
      self.infer_value(scope, value, module_map);
      self.push_cant_set(shown, None, hir_db.get_expr(target).span());
      return self.ty_db.alloc(TypedExpr::Error);
    };
    let typed = self.infer_value(scope, object, module_map);
    let given = self.infer_value(scope, value, module_map);
    let ty = self.ty_db.expr(&typed).ty();
    if matches!(ty, Ty::Error) {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let at = ast.field_span().unwrap_or(span);
    let unknown = ty
      .each()
      .iter()
      .any(|t| matches!(t, Ty::Generic | Ty::Object(None)))
      || self.is_learned_parameter(&typed);
    if !ty.is_host() && unknown && self.may_be_set(field) {
      // What it is, running tells.
      return self.ty_db.alloc(TypedExpr::Host {
        op: HostOp::SetAny(field.clone()),
        args: vec![typed, given],
        ty: Ty::Void,
      });
    }
    if !ty.is_host() {
      let shown = match hir_db.get_expr(object) {
        Expr::VariableRef { var, .. } => Some(hir::own_name(var).to_string()),
        _ => None,
      };
      self.push_cant_set(shown, Some(field), hir_db.get_expr(target).span());
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let called = std::mem::replace(&mut self.called_access, false);
    let read = self.host_access(typed, field, at, module_map);
    self.called_access = called;
    self.note_name(*object, at, read);
    let TypedExpr::Host {
      op: HostOp::Get(js),
      ty: holds,
      ..
    } = self.ty_db.expr(&read).clone()
    else {
      return self.ty_db.alloc(TypedExpr::Error);
    };
    let read_only = ty.each().iter().any(|one| match one {
      Ty::Host(lineage) => !matches!(
        self.host_member(lineage, field).map(|m| m.is),
        Some(HostMemberIs::Property { set: true, .. })
      ),
      _ => false,
    });
    if read_only {
      self.diagnostics.push_labeled(
        "type::assign",
        format!("`{}` of `{}` can't be set", field, ty.written()),
        at,
        "it can only be read".to_string(),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let takes = self.host_takes_of(holds.clone(), given);
    let value_span = hir_db.get_expr(value).span();
    let given = self.convert_to(given, &takes, value_span);
    let handler = match self.handles(&takes, given) {
      Some((params, ret)) => {
        let what = format!("the function `{}` is set to", field);
        let call = ast.set_as_call();
        Some(self.check_handler(scope, &what, (given, 0), &params, ret, &call, module_map))
      }
      None => None,
    };
    let own = self.ty_db.expr(&given).ty();
    if handler.is_none() && !matches!(own, Ty::Error) && !self.conforms(&own, &takes, module_map) {
      self.diagnostics.push_labeled(
        "type::argument",
        format!(
          "`{}` can't be set to {}",
          field,
          crate::english::a(own.written())
        ),
        value_span,
        format!("expected `{}`, found `{}`", holds.written(), own.written()),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let set = self.ty_db.alloc(TypedExpr::Host {
      op: HostOp::Set(js),
      args: vec![typed, given],
      ty: Ty::Void,
    });
    if let Some(call) = handler.flatten() {
      self.handler_calls.insert((set, 1), call);
    }
    set
  }

  /// `shown = ...`, or `shown.field = ...`, of something that isn't the browser's.
  fn push_cant_set(&mut self, shown: Option<String>, field: Option<&str>, span: TextRange) {
    let (message, help) = match (shown, field) {
      (Some(name), None) => (
        format!("`{}` can't be given another value", name),
        format!("a name keeps its value: `let {} = ...` defines a new one, and a loop's `|{}|` has one for each step", name, name),
      ),
      (name, Some(field)) => {
        let of = name.as_deref().map_or(String::new(), |n| format!(" of `{}`", n));
        let from = name.unwrap_or("value".to_string());
        (
          format!("field `{}`{} can't be set", field, of),
          format!("make another with it changed: `{{ ...{}, {}: ... }}`", from, field),
        )
      }
      (None, None) => (
        "this can't be given another value".to_string(),
        "`=` sets a property of a browser object: `element.text_content = \"hi\"`".to_string(),
      ),
    };
    self.diagnostics.push(
      Diagnostic::error("type::assign", message, span)
        .with_primary_label("only a browser object's properties can be set".to_string())
        .with_help(help),
    );
  }
}

/// Where `ty` has an `Option` in another type: a list of what may be missing, say, or what a
/// function is given. `whole`: whether it's not in another itself.
fn option_inside(ty: &TypeExpr, whole: bool) -> Option<TextRange> {
  let inside = |ty: &TypeExpr| option_inside(ty, false);
  match ty {
    TypeExpr::Named { path, args, span } => {
      let is_option = path.last().is_some_and(|n| hir::own_name(n) == "Option");
      match is_option && !whole {
        true => Some(*span),
        false => args.iter().find_map(inside),
      }
    }
    TypeExpr::Array(of) => inside(of),
    TypeExpr::Shape(fields) => fields.iter().find_map(|(_, ty)| inside(ty)),
    TypeExpr::Function { params, ret } => {
      let ret = ret.iter().map(|ret| &**ret);
      params.iter().chain(ret).find_map(inside)
    }
    TypeExpr::Union(of) | TypeExpr::Tuple(of) => of.iter().find_map(inside),
    TypeExpr::CFunction { .. } | TypeExpr::Missing => None,
  }
}
