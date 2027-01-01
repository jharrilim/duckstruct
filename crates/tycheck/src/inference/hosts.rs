//! The browser's objects: what an `extern "js"` block declares of them, and what can be done
//! with one (docs/design/browser.md).
//!
//! A value of one has the type [`Ty::Host`], with the types it inherits from, so that one type
//! fits another without asking what the program declares. Its properties and methods are looked
//! up here, by the names they're declared with, and their types worked out where they're used: a
//! page uses few of the thousands there are.

use hir::host::{HostItem, HostMember, HostMemberIs, HostSignature, HostTable, FILLED, LOOP};
use hir::ty::TypeExpr;

use super::*;
use crate::typed_hir::{HostOp, HostTypes, UnaryOp};

/// The strings known to be given for a call's parameters, by name: what `EventOf<type>` is.
pub type Known = Vec<(String, Option<Rc<str>>)>;

/// What `attempt` is declared as: it's no function of the browser's.
pub const ATTEMPT: &str = "!attempt";

/// How far a name may be from another for that to be what was meant.
const MISSPELT: usize = 3;

/// How many strings are all told, where another was given.
const MOST_WORDS: usize = 8;

/// `ty`, or the type of what's in it if it's an `Option`.
fn bare_option(ty: &TypeExpr) -> TypeExpr {
  match ty {
    TypeExpr::Named { path, args, .. }
      if args.len() == 1 && hir::own_name(&path[0]) == "Option" =>
    {
      args[0].clone()
    }
    ty => ty.clone(),
  }
}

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
            let of = lineage
              .iter()
              .find_map(|name| match self.hosts.get(&**name) {
                Some(HostItem::Type(ty)) => {
                  ty.members.iter().any(|m| m.js == *js).then_some(&ty.js)
                }
                _ => None,
              });
            used.extend(of.map(|of| format!("{}.{}", of, js.trim_start_matches('!'))));
          }
        }
        HostOp::New(js) => {
          used.insert(format!("{}.new", js));
        }
        HostOp::Call(js) if js.starts_with('!') => {}
        HostOp::Call(js) => {
          used.insert(js.clone());
        }
        // (`document` is the window's.)
        HostOp::Global(js) => {
          used.insert(match js.contains('.') {
            true => js.clone(),
            false => format!("Window.{}", js),
          });
        }
        HostOp::Function(_) | HostOp::Method { .. } | HostOp::Each | HostOp::SetAny(_) => {}
      }
    }
    used
  }

  /// The type of a browser object, `name`, with those it inherits from.
  pub(super) fn host_named(&self, name: &str) -> Option<Ty> {
    if matches!(self.hosts.get(name), Some(HostItem::Any)) {
      return Some(Ty::Host([Name::new(name)].into()));
    }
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
  pub(super) fn host_member(&self, lineage: &[Name], field: &str) -> Option<HostMember> {
    lineage
      .iter()
      .find_map(|name| match self.hosts.get(&**name) {
        Some(HostItem::Type(ty)) => ty.members.iter().find(|m| m.name == field).cloned(),
        _ => None,
      })
  }

  /// `ty`, as a call says it is: `EventOf<type>` is what the string given for `type` picks, or
  /// what any other does.
  pub fn picked(&self, ty: &TypeExpr, known: &Known) -> TypeExpr {
    let pick = |t: &TypeExpr| self.picked(t, known);
    let boxed = |t: &Option<Box<TypeExpr>>| t.as_ref().map(|t| Box::new(pick(t)));
    match ty {
      // (A call says which it is: see `host_formals`.)
      TypeExpr::Named { path, .. } if path == &[FILLED] => TypeExpr::Missing,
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

  /// Whether `ty` is any value of JavaScript's.
  pub(super) fn is_any_js(&self, ty: &Ty) -> bool {
    match ty {
      Ty::Host(lineage) => matches!(self.hosts.get(&*lineage[0]), Some(HostItem::Any)),
      _ => false,
    }
  }

  /// Whether `ty` is a type of the browser's whose values may equal the program's own: any value, or
  /// options, which are objects.
  pub(super) fn host_of_any_kind(&self, ty: &Ty) -> bool {
    matches!(ty, Ty::Host(lineage) if self.is_any_js(ty) || self.is_options(lineage))
  }

  /// What `name` stands for, if it's one of some strings, or what crosses as another type.
  pub(super) fn host_alias(&self, name: &str) -> Option<TypeExpr> {
    match self.hosts.get(name)? {
      HostItem::Crosses { ty, .. } => Some(ty.clone()),
      HostItem::Words(_) => Some(TypeExpr::Named {
        path: vec!["string".to_string()],
        args: Vec::new(),
        span: TextRange::default(),
      }),
      HostItem::Kept => Some(TypeExpr::Named {
        path: vec!["_".to_string()],
        args: Vec::new(),
        span: TextRange::default(),
      }),
      _ => None,
    }
  }

  /// Whether `ty` is what a program keeps where it's given: see [`HostItem::Kept`].
  fn is_kept(&self, ty: &TypeExpr) -> bool {
    matches!(ty, TypeExpr::Named { path, .. } if path.len() == 1
      && matches!(self.hosts.get(&path[0]), Some(HostItem::Kept)))
  }

  /// What a function gives that writes to a `given`, which it takes as a `ty`: the one of the
  /// buffers that `ty` may be which `given` crosses as.
  fn written_to(&self, ty: &TypeExpr, given: &Ty) -> TypeExpr {
    let element = match given {
      Ty::Bytes(_) => None,
      Ty::Array(array) => match array.element().num_ty() {
        Some(number) => Some(crate::typed_hir::settled(number)),
        None => return ty.clone(),
      },
      _ => return ty.clone(),
    };
    let is = |ty: &TypeExpr, name: &str| matches!(ty, TypeExpr::Named { path, .. } if path.last().is_some_and(|n| n == name));
    let fits = |name: &str| match (self.hosts.get(name), element) {
      (Some(HostItem::Crosses { ty, .. }), None) => is(ty, "bytes"),
      (Some(HostItem::Crosses { ty, .. }), Some(number)) => {
        matches!(ty, TypeExpr::Array(of) if is(of, number.name()))
      }
      _ => false,
    };
    let bare = match ty {
      TypeExpr::Named { args, .. } if is(ty, "Option") && args.len() == 1 => &args[0],
      ty => ty,
    };
    // (Any of them: `BufferSource`.)
    let named = match bare {
      TypeExpr::Named { path, .. } => path.last().and_then(|name| self.hosts.get(name)),
      _ => None,
    };
    let any = match named {
      Some(HostItem::Crosses { ty, .. }) => ty,
      _ => bare,
    };
    let one = match any {
      TypeExpr::Union(of) => of.iter().find(|ty| match ty {
        TypeExpr::Named { path, .. } => path.last().is_some_and(|name| fits(name)),
        _ => false,
      }),
      _ => None,
    };
    one.unwrap_or(bare).clone()
  }

  /// What `ty`, declared for what's given to the browser, takes when that's a `given`: an `Option`'s
  /// value may be given as it is, and options as an object with some of them. What's wrong with
  /// what's in it goes in `wrong`.
  fn host_taken(
    &mut self,
    ty: &TypeExpr,
    given: &Ty,
    whole: bool,
    module_map: Option<&ModuleMap<'_>>,
    wrong: &mut Vec<Wrong>,
  ) -> Ty {
    let of_option = |t: &Ty| match t {
      Ty::Instance(name, ..) => hir::own_name(name).starts_with("Option::"),
      _ => false,
    };
    match ty {
      TypeExpr::Named { path, args, .. } if path.len() == 1 => {
        let name = path[0].as_str();
        if let (true, [of]) = (hir::own_name(name) == "Option", args.as_slice()) {
          let some = given.each().iter().find_map(|t| match t {
            Ty::Instance(name, args, _) if name.ends_with("Option::Some") => args.first().cloned(),
            _ => None,
          });
          if given.each().iter().all(of_option) {
            let some = some.unwrap_or(Ty::Generic);
            let of = self.host_taken(of, &some, false, module_map, wrong);
            return self.enum_ty(name, &[of]);
          }
          // (As it is where it can be: a union doesn't keep which string one is.)
          let bare = match given.each().iter().any(of_option) {
            true => {
              let bare = given.each().iter().filter(|t| !of_option(t)).cloned();
              Ty::union(bare.collect::<Vec<_>>())
            }
            false => given.clone(),
          };
          let of = self.host_taken(of, &bare, whole, module_map, wrong);
          return match given
            .each()
            .iter()
            .any(|t| of_option(t) || *t == Ty::Generic)
          {
            true => Ty::union([of.clone(), self.enum_ty(name, &[of])]),
            false => of,
          };
        }
        if let ("Task", [of], Ty::Task(gives)) = (name, args.as_slice(), given) {
          let of = self.host_taken(of, gives, false, module_map, wrong);
          return Ty::Task(Box::new(of));
        }
        match self.hosts.get(name) {
          Some(HostItem::Words(words)) => {
            for one in given.each() {
              if let Ty::String(Some(text)) = one {
                if !words.iter().any(|w| w == &**text) {
                  wrong.push(Wrong::Word {
                    of: hir::own_name(name).to_string(),
                    text: text.to_string(),
                    words: words.clone(),
                  });
                }
              }
            }
            Ty::String(None)
          }
          Some(HostItem::Crosses { ty, .. }) => {
            let ty = ty.clone();
            self.host_taken(&ty, given, whole, module_map, wrong)
          }
          Some(HostItem::Any) => Ty::Generic,
          Some(HostItem::Type(item)) if item.options => {
            let own = self.host_named(name).unwrap_or(Ty::Error);
            let mut takes = Vec::new();
            for one in given.each() {
              takes.push(match self.fields_given(one, module_map) {
                Some(fields) => self.options_taken(&own, &fields, module_map, wrong),
                None => own.clone(),
              });
            }
            Ty::union(takes)
          }
          _ => self.resolve_type(ty, module_map),
        }
      }
      TypeExpr::Array(of) => {
        let mut takes = Vec::new();
        for one in given.each() {
          match one {
            Ty::Array(ArrayTy::Elements(each)) => {
              for each in each.iter() {
                takes.push(self.host_taken(of, each, false, module_map, wrong));
              }
            }
            Ty::Array(a) => {
              takes.push(self.host_taken(of, &a.element(), false, module_map, wrong));
            }
            _ => {}
          }
        }
        match takes.is_empty() {
          true => self.resolve_type(ty, module_map),
          false => Ty::array_of(Ty::union(takes)),
        }
      }
      TypeExpr::Union(of) => {
        let mut takes = Vec::new();
        let mut fits = false;
        let mut least: Option<Vec<Wrong>> = None;
        for ty in of {
          let mut own = Vec::new();
          let ty = self.host_taken(ty, given, whole, module_map, &mut own);
          fits |= own.is_empty() && self.conforms(given, &ty, module_map);
          if !own.is_empty() && least.as_ref().is_none_or(|l| own.len() < l.len()) {
            least = Some(own);
          }
          takes.push(ty);
        }
        if !fits {
          wrong.extend(least.into_iter().flatten());
        }
        Ty::union(takes)
      }
      // One in an object or a list is the browser's to call, with what isn't known here.
      TypeExpr::Function { .. } if !whole && matches!(given, Ty::Function { .. }) => Ty::Generic,
      _ => match self.resolve_type(ty, module_map) {
        // One that doesn't say what it gives may give anything, which nothing is done with.
        Ty::Function { params, ret } => Ty::Function {
          params,
          ret: ret.filter(|ret| !matches!(**ret, Ty::Generic)),
        },
        ty => ty,
      },
    }
  }

  /// The fields of `given`, an object of the program's.
  fn fields_given(
    &self,
    given: &Ty,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Vec<(String, Ty)>> {
    match given {
      Ty::Object(Some(fields)) => {
        Some(fields.iter().map(|(n, t)| (n.clone(), t.clone())).collect())
      }
      Ty::Instance(name, args, _) if !name.contains("::") => {
        self.instance_fields(name, args, module_map)
      }
      _ => None,
    }
  }

  /// What `own`, options, take when an object with these `fields` is given: those fields.
  fn options_taken(
    &mut self,
    own: &Ty,
    fields: &[(String, Ty)],
    module_map: Option<&ModuleMap<'_>>,
    wrong: &mut Vec<Wrong>,
  ) -> Ty {
    let Ty::Host(lineage) = own else {
      return Ty::Error;
    };
    let mut takes = FxIndexMap::default();
    for (name, given) in fields {
      let Some(HostMember {
        is: HostMemberIs::Property { ty, .. },
        ..
      }) = self.host_member(lineage, name)
      else {
        wrong.push(Wrong::Unknown {
          of: lineage.clone(),
          field: name.clone(),
        });
        continue;
      };
      let ty = self.host_taken(&ty, given, false, module_map, wrong);
      takes.insert(name.clone(), ty);
    }
    for at in lineage.iter() {
      let Some(HostItem::Type(item)) = self.hosts.get(&**at) else {
        continue;
      };
      for member in &item.members {
        let HostMemberIs::Property { optional, .. } = member.is else {
          continue;
        };
        if !optional && !fields.iter().any(|(name, _)| *name == member.name) {
          wrong.push(Wrong::Missing {
            of: own.written().to_string(),
            field: member.name.clone(),
          });
        }
      }
    }
    Ty::Object(Some(takes))
  }

  /// Reports what's wrong with what's in something given to the browser, at `span`.
  fn push_wrong(&mut self, wrong: Vec<Wrong>, span: TextRange) {
    for wrong in wrong {
      let (code, message, label, help) = match wrong {
        Wrong::Unknown { of, field } => {
          let help = self.host_member_meant(&of, &field);
          let of = Ty::Host(of).written().to_string();
          (
            "type::unknown_field",
            format!("`{}` has no `{}`", of, field),
            "this has one it doesn't take".to_string(),
            help,
          )
        }
        Wrong::Missing { of, field } => (
          "type::missing_field",
          format!("`{}` needs `{}`", of, field),
          format!("this has no `{}`", field),
          None,
        ),
        Wrong::Word { of, text, words } => {
          let near = words
            .iter()
            .map(|w| (distance::levenshtein(w, &text), w))
            .filter(|(far, w)| *far < MISSPELT && *far * 2 < w.len())
            .min_by_key(|(far, _)| *far)
            .map(|(_, w)| w);
          let quoted: Vec<String> = words.iter().map(|w| format!("\"{}\"", w)).collect();
          let help = match near {
            Some(near) => Some(format!("did you mean \"{}\"?", near)),
            None if words.len() <= MOST_WORDS => {
              let (last, rest) = quoted.split_last().expect("one of some strings");
              Some(match rest {
                [] => format!("it can only be {}", last),
                _ => format!("it can be {} or {}", rest.join(", "), last),
              })
            }
            None => None,
          };
          (
            "type::argument",
            format!("\"{}\" isn't one of `{}`'s", text, of),
            "the browser doesn't know this".to_string(),
            help,
          )
        }
      };
      let mut diagnostic = Diagnostic::error(code, message, span).with_primary_label(label);
      diagnostic.help.extend(help);
      self.diagnostics.push(diagnostic);
    }
  }

  /// Defines what the program's `extern "js"` blocks declare, which can be used anywhere.
  pub(super) fn declare_hosts(&mut self, scope: &mut Scope, module_map: Option<&ModuleMap<'_>>) {
    let hosts = Rc::clone(&self.hosts);
    for (name, item) in hosts.iter() {
      let mut types = HostTypes::default();
      let (op, ty) = match item {
        HostItem::Global { js, ty } => {
          types.gives = Some(ty.clone());
          let reported = self.diagnostics.bundle.items.len();
          let ty = self.host_ty(ty, &Known::new(), module_map);
          self.diagnostics.bundle.items.truncate(reported);
          (HostOp::Global(js.clone()), ty)
        }
        HostItem::Function(_) => (HostOp::Function(name.clone()), Ty::Generic),
        HostItem::Type(_)
        | HostItem::Names(_)
        | HostItem::Words(_)
        | HostItem::Crosses { .. }
        | HostItem::Any
        | HostItem::Kept => continue,
      };
      let value = self.host_expr(op, Vec::new(), types, ty);
      scope.define(name.clone(), value);
    }
  }

  fn host_expr(
    &mut self,
    op: HostOp,
    args: Vec<TypedDatabaseIdx>,
    types: HostTypes,
    ty: Ty,
  ) -> TypedDatabaseIdx {
    let types = Rc::new(types);
    self.ty_db.alloc(TypedExpr::Host {
      op,
      args,
      types,
      ty,
    })
  }

  /// Reports what's wrong with a declaration written in the program. (A module's own is for
  /// that module's tests.)
  pub(super) fn check_host(
    &mut self,
    name: &str,
    item: &HostItem,
    module_map: Option<&ModuleMap<'_>>,
  ) {
    if hir::own_name(name) != name && self.owner.is_none() {
      return;
    }
    for ty in item.types() {
      self.host_ty(ty, &Known::new(), module_map);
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
    let mut written = Vec::new();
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
        written.push(ty.clone());
      }
      let alike = match &found {
        None => true,
        Some(found) => match (&found.is, &member.is) {
          (HostMemberIs::Method(a), HostMemberIs::Method(b)) => {
            let alike = a.len() == b.len() && a.iter().zip(b).all(|(a, b)| a.alike(b));
            found.js == member.js && alike
          }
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
    let types = HostTypes {
      gives: union_of(written),
      ..HostTypes::default()
    };
    self.host_expr(op, vec![object], types, ty)
  }

  /// `iterable`, or where it's a list of the browser's, an array of what's in it now.
  pub(super) fn each_of_host(
    &mut self,
    iterable: TypedDatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let ty = self.ty_db.expr(&iterable).ty();
    if !ty.is_host() {
      return iterable;
    }
    let mut gives = Vec::new();
    for one in ty.each() {
      let Ty::Host(lineage) = one else { continue };
      match self.host_member(lineage, LOOP).map(|m| m.is) {
        Some(HostMemberIs::Method(all)) => gives.extend(all[0].ret.clone()),
        _ => return iterable,
      }
    }
    let gives = union_of(gives);
    let ty = match &gives {
      Some(gives) => self.host_ty(gives, &Known::new(), module_map),
      None => return iterable,
    };
    let types = HostTypes {
      gives,
      ..HostTypes::default()
    };
    self.host_expr(HostOp::Each, vec![iterable], types, ty)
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

  /// Whether a browser type is options: an object a program makes, with no class.
  pub(super) fn is_options(&self, lineage: &[Name]) -> bool {
    let item = lineage.first().and_then(|name| self.hosts.get(&**name));
    matches!(item, Some(HostItem::Type(ty)) if ty.options)
  }

  /// For help: the member that `field` was to be, written as JavaScript has it or nearly right.
  fn host_member_meant(&self, lineage: &[Name], field: &str) -> Option<String> {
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
    meant.map(|(name, js)| match *js == field {
      true => format!(
        "it's `{}` here: the browser's names are in snake_case",
        name
      ),
      false => format!("did you mean `{}`?", name),
    })
  }

  fn push_no_host_member(&mut self, ty: &Ty, lineage: &[Name], field: &str, span: TextRange) {
    let help = self.host_member_meant(lineage, field);
    let help = match self.is_any_js(&Ty::Host(lineage.into())) {
      true => Some("find what it is first, with `is`".to_string()),
      false => help,
    };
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

  /// The array of `arg`, when it's `...array`.
  pub(super) fn spread(&self, arg: &TypedDatabaseIdx) -> Option<TypedDatabaseIdx> {
    match self.ty_db.expr(arg) {
      TypedExpr::Unary {
        op: UnaryOp::Spread,
        expr,
        ..
      } => Some(*expr),
      _ => None,
    }
  }

  /// Reports a `...xs`, at `span`, given to `callee`, which has nothing that takes it.
  pub(super) fn push_not_spread(&mut self, callee: &TypedDatabaseIdx, span: TextRange) {
    if matches!(self.ty_db.expr(callee), TypedExpr::Error) {
      return;
    }
    let help = match self.ty_db.expr(callee) {
      TypedExpr::ObjectFieldAccess { object, .. }
        if matches!(self.ty_db.expr(object).ty(), Ty::Generic | Ty::Object(_)) =>
      {
        "where it's a browser object's method, say which that is: `f add(el: Element)`"
      }
      _ => "give the array itself, or go over it with a `for` loop",
    };
    self.diagnostics.push(
      Diagnostic::error(
        "type::spread",
        "this call doesn't take any number of arguments".to_string(),
        span,
      )
      .with_primary_label("each element would be an argument of its own".to_string())
      .with_help(help.to_string()),
    );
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
    let (name, op, object, signatures) = match self.ty_db.expr(callee).clone() {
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
        let signatures = function.signatures.clone();
        (hir::own_name(&name).to_string(), op, None, signatures)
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
        let Some(HostMemberIs::Method(signatures)) = member.map(|m| m.is) else {
          return self.ty_db.alloc(TypedExpr::Error);
        };
        (name, HostOp::CallMethod(js), Some(object), signatures)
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
    // `...xs`: the array, for the parameter that takes any number, as a list of what that takes.
    let spread: Vec<usize> = (0..args.len())
      .filter(|i| self.spread(&args[*i]).is_some())
      .collect();
    let args: Vec<TypedDatabaseIdx> = args.iter().map(|a| self.spread(a).unwrap_or(*a)).collect();
    let args = args.as_slice();
    let takes = |s: &HostSignature| {
      let least = s.params.iter().filter(|p| !p.optional && !p.variadic);
      let variadic = s.params.last().is_some_and(|p| p.variadic);
      (least.count(), s.params.len(), variadic)
    };
    let mut can: Vec<&HostSignature> = signatures.iter().collect();
    can.retain(|s| {
      let (least, most, variadic) = takes(s);
      args.len() >= least && (args.len() <= most || variadic)
    });
    if let Some(first) = spread.first() {
      can.retain(|s| s.params.last().is_some_and(|p| p.variadic) && *first + 1 >= s.params.len());
      if can.is_empty() {
        self.push_not_spread(callee, arguments[*first].span);
        return self.ty_db.alloc(TypedExpr::Error);
      }
    }
    if can.is_empty() {
      let all: Vec<_> = signatures.iter().map(takes).collect();
      let least = all.iter().map(|t| t.0).min().unwrap_or(0);
      let most = all.iter().map(|t| t.1).max().unwrap_or(0);
      let variadic = all.iter().any(|t| t.2);
      self.push_host_arity(&name, least, most, variadic, args.len(), ast.span());
      return self.ty_db.alloc(TypedExpr::Error);
    }
    // The first that what's given fits, or else the one it comes furthest with.
    let mut chosen: Option<(usize, HostFormals)> = None;
    for signature in &can {
      let formals = self.host_formals(signature, args, &spread, module_map);
      let fit = self.host_fit(&formals, args, module_map);
      if chosen.as_ref().is_none_or(|(best, _)| fit > *best) {
        chosen = Some((fit, formals));
      }
      if fit == args.len() {
        break;
      }
    }
    let Some((_, formals)) = chosen else {
      return self.ty_db.alloc(TypedExpr::Error);
    };
    let HostFormals {
      types,
      formals,
      wrong,
      known,
    } = formals;
    if wrong.iter().any(|w| !w.is_empty()) {
      let spans: Vec<TextRange> = ast.args().map(|a| a.span()).collect();
      for (i, wrong) in wrong.into_iter().enumerate() {
        self.push_wrong(wrong, spans.get(i).copied().unwrap_or(ast.span()));
      }
      return self.ty_db.alloc(TypedExpr::Error);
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
    for (i, ty) in types.takes.iter().enumerate() {
      self.check_option_handlers(scope, (args[i], i), ty, ast, module_map);
    }
    if !self.check_positional_args(scope, &name, &checked, &args, ast, module_map) {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let ty = match &types.gives {
      Some(ret) => self.host_ty(ret, &known, module_map),
      None => match &op {
        HostOp::New(js) => self.host_ty_of_class(callee, js),
        _ => Ty::Void,
      },
    };
    let ty = match (&op, handled.first(), ty) {
      // The result of what the function gives.
      (HostOp::Call(js), Some((_, work)), Ty::Union(members)) if js == ATTEMPT => {
        let gives = self.ty_db.expr(work).ty().deconst();
        let members = members.iter().map(|m| match m {
          Ty::Instance(name, args, _) => {
            let args = [std::slice::from_ref(&gives), &args[1..]].concat();
            Ty::Instance(*name, args, None)
          }
          m => m.clone(),
        });
        Ty::union(members.collect::<Vec<_>>())
      }
      (_, _, ty) => ty,
    };
    let first = object.is_some() as usize;
    let args = object.into_iter().chain(args).collect();
    let call = self.host_expr(op, args, types, ty);
    for (i, handler) in handled {
      self.handler_calls.insert((call, i + first), handler);
    }
    call
  }

  /// What `signature` takes when it's given `args`.
  fn host_formals(
    &mut self,
    signature: &HostSignature,
    args: &[TypedDatabaseIdx],
    spread: &[usize],
    module_map: Option<&ModuleMap<'_>>,
  ) -> HostFormals {
    let HostSignature { params, ret } = signature;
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
    // One of the things it's given, which it writes to.
    let fills = ret.as_ref().and_then(|ret| match ret {
      TypeExpr::Named { path, args, .. } if path == &[FILLED] => match args.as_slice() {
        [TypeExpr::Named { path, .. }] => params.iter().position(|p| p.name == path[0]),
        _ => None,
      },
      _ => None,
    });
    let gives = match fills {
      Some(at) => {
        let given = args
          .get(at)
          .map_or(Ty::Generic, |a| self.ty_db.expr(a).ty());
        Some(self.written_to(&params[at].ty, &given))
      }
      None => ret.as_ref().map(|ret| self.picked(ret, &known)),
    };
    let mut out = HostFormals {
      types: HostTypes {
        takes: Vec::new(),
        gives,
        fills,
        spread: spread.to_vec(),
      },
      formals: Vec::with_capacity(args.len()),
      wrong: Vec::with_capacity(args.len()),
      known,
    };
    for (i, arg) in args.iter().enumerate() {
      let param = &params[i.min(params.len() - 1)];
      let ty = self.picked(&param.ty, &out.known);
      let ty = match spread.contains(&i) {
        true => TypeExpr::Array(Box::new(ty)),
        false => ty,
      };
      let given = self.ty_db.expr(arg).ty();
      let mut wrong = Vec::new();
      let formal = self.host_taken(&ty, &given, true, module_map, &mut wrong);
      out.types.takes.push(ty);
      out.formals.push(formal);
      out.wrong.push(wrong);
    }
    out
  }

  /// How many of `args` fit, before one that doesn't.
  fn host_fit(
    &self,
    HostFormals { formals, wrong, .. }: &HostFormals,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> usize {
    let fits = |i: usize| {
      let given = self.ty_db.expr(&args[i]).ty();
      wrong[i].is_empty()
        && (self.conforms(&given, &formals[i], module_map)
          || self.may_be_given(&args[i], &formals[i])
          || self.handles(&formals[i], args[i]).is_some())
    };
    (0..args.len()).take_while(|i| fits(*i)).count()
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
      let ret = self.options_given(ret, &gives, span, module_map);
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

  /// `ret`, which a function is to give, when it gives a `gives`: options are given as an object with
  /// some of them.
  fn options_given(
    &mut self,
    ret: Ty,
    gives: &Ty,
    span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Ty {
    let is_options = |ty: &Ty| matches!(ty, Ty::Host(of) if self.is_options(of));
    if !ret.each().iter().any(is_options) {
      return ret;
    }
    let mut takes = Vec::new();
    for one in ret.each() {
      let Ty::Host(of) = one else {
        takes.push(one.clone());
        continue;
      };
      let ty = TypeExpr::Named {
        path: vec![of[0].to_string()],
        args: Vec::new(),
        span,
      };
      let mut wrong = Vec::new();
      takes.push(self.host_taken(&ty, gives, true, module_map, &mut wrong));
      self.push_wrong(wrong, span);
    }
    Ty::union(takes)
  }

  /// Checks the functions in `given`, an object written where the browser takes a `ty` (the `at`th of
  /// what's given in `ast`), as [`check_handler`](Self::check_handler) does: what its options say each
  /// is called with.
  fn check_option_handlers(
    &mut self,
    scope: &mut Scope,
    (given, at): (TypedDatabaseIdx, usize),
    ty: &TypeExpr,
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let TypedExpr::Object { fields, .. } = self.ty_db.expr(&given).clone() else {
      return;
    };
    // The options it's one of: those with all that it has.
    let Ty::Host(lineage) = (match self.resolve_type(ty, module_map) {
      Ty::Union(members) => {
        let has_all = |ty: &&Ty| match ty {
          Ty::Host(of) if self.is_options(of) => fields
            .keys()
            .all(|name| self.host_member(of, name).is_some()),
          _ => false,
        };
        let own = members.iter().find(has_all).cloned();
        own.unwrap_or(Ty::Generic)
      }
      ty => ty,
    }) else {
      return;
    };
    if !self.is_options(&lineage) {
      return;
    }
    let members =
      fields
        .iter()
        .filter_map(|(name, value)| match self.host_member(&lineage, name)?.is {
          HostMemberIs::Property { ty, .. } => Some((name.clone(), *value, ty)),
          HostMemberIs::Method(_) => None,
        });
    let mut members: Vec<_> = members.collect();
    // What makes something for the others to be given goes first.
    let makes = |ty: &TypeExpr| matches!(bare_option(ty), TypeExpr::Function { ret: Some(ret), .. } if self.is_kept(&ret));
    members.sort_by_key(|(_, _, ty)| !makes(ty));
    let mut kept: Option<Ty> = None;
    for (name, value, ty) in members {
      if !matches!(self.ty_db.expr(&value), TypedExpr::FunctionDef(_)) {
        self.check_option_handlers(scope, (value, at), &ty, ast, module_map);
        continue;
      }
      let declared = bare_option(&ty);
      let takes = self.resolve_type(&declared, module_map);
      if let Some((mut params, ret)) = self.handles(&takes, value) {
        let what = format!("the function `{}`", name);
        // (It's last, so without anything to make one there's one less.)
        if let TypeExpr::Function { params: of, .. } = &declared {
          let at = of.iter().position(|ty| self.is_kept(ty));
          match (at, &kept) {
            (Some(at), Some(kept)) => params[at] = kept.clone(),
            (Some(at), None) => params.truncate(at),
            (None, _) => {}
          }
        }
        let call = self.check_handler(scope, &what, (value, at), &params, ret, ast, module_map);
        if let (Some(call), TypeExpr::Function { ret: Some(ret), .. }) = (call, &declared) {
          let gives = self.ty_db.expr(&call).ty().deconst();
          match (self.is_kept(ret), &kept) {
            (true, _) => kept = Some(gives),
            (false, Some(kept)) => {
              let kept = kept.clone();
              let span = ast.args().nth(at).map_or(ast.span(), |a| a.span());
              self.check_kept(&what, ret, &gives, &kept, span, module_map);
            }
            (false, None) => {}
          }
        }
        if let Some(call) = call {
          self.option_handlers.insert(value, call);
        }
      }
    }
  }

  /// Checks that where `gives`, what a function gives for a `ty` (options), has another of what's
  /// kept, it's a `kept` as the first was.
  fn check_kept(
    &mut self,
    what: &str,
    ty: &TypeExpr,
    gives: &Ty,
    kept: &Ty,
    span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let TypeExpr::Named { path, .. } = ty else {
      return;
    };
    let Some(HostItem::Type(of)) = self.hosts.get(&path[0]) else {
      return;
    };
    let names: Vec<String> = of
      .members
      .iter()
      .filter(
        |m| matches!(&m.is, HostMemberIs::Property { ty, .. } if self.is_kept(&bare_option(ty))),
      )
      .map(|m| m.name.clone())
      .collect();
    for one in gives.each() {
      let Some(fields) = self.fields_given(one, module_map) else {
        continue;
      };
      for name in &names {
        let Some(next) = fields
          .iter()
          .find(|(n, _)| *n == *name)
          .map(|(_, ty)| ty.deconst())
        else {
          continue;
        };
        if !self.conforms(&next, kept, module_map) {
          self.diagnostics.push_labeled(
            "type::argument",
            format!("{} gives a `{}` of another type", what, name),
            span,
            format!(
              "the first is `{}`, and this is `{}`",
              kept.written(),
              next.written()
            ),
          );
          return;
        }
      }
    }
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
      let op = HostOp::SetAny(field.clone());
      return self.host_expr(op, vec![typed, given], HostTypes::default(), Ty::Void);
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
      types,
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
    let value_span = hir_db.get_expr(value).span();
    let written = types.gives.clone().unwrap_or(TypeExpr::Missing);
    let mut wrong = Vec::new();
    let own = self.ty_db.expr(&given).ty();
    let takes = self.host_taken(&written, &own, true, module_map, &mut wrong);
    if !wrong.is_empty() {
      self.push_wrong(wrong, value_span);
      return self.ty_db.alloc(TypedExpr::Error);
    }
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
    let fits = self.conforms(&own, &takes, module_map) || self.may_be_given(&given, &takes);
    if handler.is_none() && !matches!(own, Ty::Error) && !fits {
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
    let types = HostTypes {
      takes: vec![written],
      ..HostTypes::default()
    };
    let set = self.host_expr(HostOp::Set(js), vec![typed, given], types, Ty::Void);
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

/// What a call of the browser's takes, by one of its signatures, for what it's given.
struct HostFormals {
  types: HostTypes,
  formals: Vec<Ty>,
  /// What's wrong in each of what's given.
  wrong: Vec<Vec<Wrong>>,
  known: Known,
}

/// What's wrong with something in what's given to the browser.
enum Wrong {
  /// Options that aren't ones of this type.
  Unknown { of: Rc<[Name]>, field: String },
  /// One that has to be there.
  Missing { of: String, field: String },
  /// A string that isn't one of these.
  Word {
    of: String,
    text: String,
    words: Vec<String>,
  },
}

/// The union of `all`, each once.
fn union_of(mut all: Vec<TypeExpr>) -> Option<TypeExpr> {
  let mut each: Vec<TypeExpr> = Vec::new();
  for ty in all.drain(..) {
    if !each.contains(&ty) {
      each.push(ty);
    }
  }
  match each.len() {
    0 | 1 => each.pop(),
    _ => Some(TypeExpr::Union(each)),
  }
}
