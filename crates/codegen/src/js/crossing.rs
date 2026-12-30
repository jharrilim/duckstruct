//! How values cross between a program and the browser (docs/design/browser.md, decision 5), by
//! what the declaration says each is there. Most are the same on both sides, and nothing is
//! written for those. The others are changed by a function of the runtime (`Duckstruct.Lib.Host`),
//! with one for what's in it where that changes too: `null` and an `Option`, a promise and a task,
//! options and an object whose keys are in snake_case.

use hir::host::{HostItem, HostMemberIs};
use hir::ty::TypeExpr;
use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{ArrayTy, Name, Ty, TypedExpr},
};

use super::hosts::{CROSS, HOST};
use super::*;

/// What `Option<T>` holds, and the enum's name.
fn option_in(ty: &TypeExpr) -> Option<(&str, &TypeExpr)> {
  match ty {
    TypeExpr::Named { path, args, .. } => match (path.as_slice(), args.as_slice()) {
      ([name], [of]) if hir::own_name(name) == "Option" => Some((name, of)),
      _ => None,
    },
    _ => None,
  }
}

/// `name<args>`, as `name` and its arguments.
fn named(ty: &TypeExpr) -> Option<(&str, &[TypeExpr])> {
  match ty {
    TypeExpr::Named { path, args, .. } => match path.as_slice() {
      [name] => Some((name, args)),
      _ => None,
    },
    _ => None,
  }
}

fn is_map(name: &str) -> bool {
  matches!(hir::own_name(name), "Map" | hir::MAP)
}

/// `function` of what's in something, as an argument after others: nothing where there's none.
fn then(function: Option<String>) -> String {
  function.map_or(String::new(), |f| format!(", {}", f))
}

impl JsGenerator<'_> {
  fn host_item(&self, name: &str) -> Option<&HostItem> {
    self.tycheck.hosts().get(name)
  }

  /// The function that makes what the browser gives as a `ty` the program's. `None` where it's the
  /// same.
  pub(super) fn came_as(&self, ty: &TypeExpr) -> Option<String> {
    let host = || self.host_runtime();
    let cross = || self.cross_runtime();
    if let Some((name, of)) = option_in(ty) {
      let name = js_string(name, '"');
      let of = then(self.came_as(of));
      return Some(format!("(v) => {}.option(v, {}{})", host(), name, of));
    }
    match ty {
      TypeExpr::Named { .. } => {
        let (name, args) = named(ty)?;
        match (hir::own_name(name), args) {
          ("Task", [of]) => {
            let (result, args) = match named(of) {
              Some((name, args)) if hir::own_name(name) == "Result" => (name, args),
              _ => {
                let of = self.came_as(of)?;
                return Some(format!("(v) => v.then({})", of));
              }
            };
            // Why it failed is a struct with a `name` and a `message`.
            let error = args.get(1).and_then(named).map_or("", |(name, _)| name);
            let gives = then(args.first().and_then(|of| self.came_as(of)));
            return Some(format!(
              "(v) => {}.task(v, {}, {}{})",
              cross(),
              js_string(result, '"'),
              js_string(error, '"'),
              gives
            ));
          }
          ("Map" | hir::MAP, [_, of]) => {
            self
              .used_runtime_ids
              .borrow_mut()
              .insert(builtins::MAP_RUNTIME_ID);
            let of = then(self.came_as(of));
            return Some(format!("(v) => {}.map(v{})", cross(), of));
          }
          _ => {}
        }
        match self.host_item(name)? {
          HostItem::Crosses { ty, .. } => match ty {
            TypeExpr::Array(_) => Some("(v) => Array.from(v)".to_string()),
            _ if named(ty).is_some_and(|(name, _)| name == "bytes") => {
              Some(format!("(v) => {}.bytes(v)", cross()))
            }
            ty => self.came_as(ty),
          },
          HostItem::Any => Some(format!("(v) => {}.any(v)", cross())),
          _ => None,
        }
      }
      TypeExpr::Array(of) => {
        let of = self.came_as(of)?;
        Some(format!("(v) => {}.each(v, {})", cross(), of))
      }
      TypeExpr::Tuple(of) => self.parts(of, |ty| self.came_as(ty)),
      TypeExpr::Union(of) => {
        let mut cases = String::new();
        for ty in of {
          if let Some(change) = self.came_as(ty) {
            cases.push_str(&format!("{} ? ({})(v) : ", self.is_what_came(ty)?, change));
          }
        }
        (!cases.is_empty()).then(|| format!("(v) => {}v", cases))
      }
      TypeExpr::Shape(_)
      | TypeExpr::Function { .. }
      | TypeExpr::CFunction { .. }
      | TypeExpr::Missing => None,
    }
  }

  /// A tuple's parts, each changed by what `change` gives for it.
  fn parts(&self, of: &[TypeExpr], change: impl Fn(&TypeExpr) -> Option<String>) -> Option<String> {
    let changes: Vec<Option<String>> = of.iter().map(change).collect();
    if changes.iter().all(Option::is_none) {
      return None;
    }
    let names: Vec<String> = (0..of.len()).map(|i| format!("v{}", i)).collect();
    let made: Vec<String> = names
      .iter()
      .zip(&changes)
      .map(|(name, change)| match change {
        Some(change) => format!("({})({})", change, name),
        None => name.clone(),
      })
      .collect();
    Some(format!("([{}]) => [{}]", names.join(", "), made.join(", ")))
  }

  /// Whether `v`, one of several types that the browser gives, is a `ty`.
  fn is_what_came(&self, ty: &TypeExpr) -> Option<String> {
    Some(match ty {
      TypeExpr::Array(_) | TypeExpr::Tuple(_) => "Array.isArray(v)".to_string(),
      _ => match self.host_item(named(ty)?.0) {
        Some(HostItem::Crosses { js, .. }) => {
          format!("{}.is(v, {})", self.host_runtime(), js_string(js, '"'))
        }
        _ if hir::own_name(named(ty)?.0) == "Task" => "v instanceof Promise".to_string(),
        _ => "typeof v === \"object\"".to_string(),
      },
    })
  }

  /// The function that makes a value of the program's (a `given`, where that's known) what the browser
  /// takes as a `ty`. `None` where it's the same.
  pub(super) fn to_host(&self, ty: &TypeExpr, given: Option<&Ty>) -> Option<String> {
    let host = || self.host_runtime();
    let cross = || self.cross_runtime();
    if let Some((_, of)) = option_in(ty) {
      let own: Option<Ty> = given.map(|given| {
        let bare = |t: &Ty| match t {
          Ty::Instance(name, args, _) if hir::own_name(name).starts_with("Option::") => {
            args.first().cloned().filter(|_| name.ends_with("::Some"))
          }
          t => Some(t.clone()),
        };
        Ty::union(given.each().iter().filter_map(bare).collect::<Vec<_>>())
      });
      let of = self.to_host(of, own.as_ref());
      return match given.is_none_or(may_be_option) {
        true => Some(format!("(v) => {}.give(v{})", cross(), then(of))),
        false => of,
      };
    }
    match ty {
      TypeExpr::Named { .. } => {
        let (name, args) = named(ty)?;
        match (hir::own_name(name), args) {
          ("Task", [of]) => {
            // (What a promise can't keep as it is: see `kept` in `js/values.js`.)
            let is_kept = named(of).is_some_and(|(name, _)| {
              hir::own_name(name) == "Task" || matches!(self.host_item(name), Some(HostItem::Any))
            });
            return match (self.to_host(of, None), is_kept) {
              (None, false) => None,
              (Some(of), false) => Some(format!("(v) => v.then({})", of)),
              (of, true) => Some(format!(
                "(v) => v.then((v) => ({})({}.given(v)))",
                of.unwrap_or_else(|| "(v) => v".to_string()),
                self.values_runtime()
              )),
            };
          }
          ("Map" | hir::MAP, [_, of]) => {
            let of = then(self.to_host(of, None));
            return Some(format!("(v) => {}.record(v{})", cross(), of));
          }
          _ => {}
        }
        match self.host_item(name)? {
          HostItem::Crosses { js, ty } => match self.to_host(ty, given) {
            Some(change) => Some(change),
            None => {
              let is_view = matches!(ty, TypeExpr::Array(_))
                || named(ty).is_some_and(|(name, _)| name == "bytes");
              is_view.then(|| format!("(v) => {}.view(v, {})", cross(), js_string(js, '"')))
            }
          },
          HostItem::Any => given
            .is_none_or(may_be_option)
            .then(|| format!("(v) => {}.give(v)", cross())),
          HostItem::Type(item) if item.options => match given {
            Some(given) if given.each().iter().all(|t| matches!(t, Ty::Host(_))) => None,
            _ => Some(format!(
              "(v) => {}.options(v, {})",
              cross(),
              self.option_names(name)
            )),
          },
          _ => None,
        }
      }
      TypeExpr::Array(of) => {
        let element = given.and_then(|given| {
          given.each().iter().find_map(|t| match t {
            Ty::Array(ArrayTy::Elements(each)) => Some(Ty::union(each.to_vec())),
            Ty::Array(of) => Some(of.element()),
            _ => None,
          })
        });
        let of = self.to_host(of, element.as_ref())?;
        Some(format!("(v) => {}.each(v, {})", cross(), of))
      }
      TypeExpr::Tuple(of) => self.parts(of, |ty| self.to_host(ty, None)),
      TypeExpr::Function { params, ret } => {
        let given: Vec<Option<String>> = params.iter().map(|p| self.came_as(p)).collect();
        let gives = ret.as_ref().and_then(|ret| self.to_host(ret, None));
        if given.iter().all(Option::is_none) && gives.is_none() {
          return None;
        }
        let names: Vec<String> = (0..params.len()).map(|i| format!("a{}", i)).collect();
        let given: Vec<String> = names
          .iter()
          .zip(given)
          .map(|(name, change)| match change {
            Some(change) => format!("({})({})", change, name),
            None => name.clone(),
          })
          .collect();
        let call = format!("f({})", given.join(", "));
        let call = match gives {
          Some(gives) => format!("({})({})", gives, call),
          None => call,
        };
        Some(format!(
          "(v) => {}.handler(v, {}, (f) => ({}) => {})",
          cross(),
          js_string(&call, '"'),
          names.join(", "),
          call
        ))
      }
      TypeExpr::Union(of) => {
        let same = |t: &Ty| {
          matches!(
            t,
            Ty::String(_) | Ty::Number(..) | Ty::Boolean(_) | Ty::Host(_)
          )
        };
        if given.is_some_and(|given| given.each().iter().all(same)) {
          return None;
        }
        let of = self.each_of(of);
        if let Some(one) = given.and_then(|given| self.meant_by(&of, given)) {
          return self.to_host(one, given);
        }
        let mut cases = String::new();
        for ty in &of {
          if let Some(change) = self.to_host(ty, None) {
            let Some(is) = self.is_given(ty) else {
              continue;
            };
            cases.push_str(&format!("{} ? ({})(v) : ", is, change));
          }
        }
        (!cases.is_empty()).then(|| format!("(v) => {}v", cases))
      }
      TypeExpr::Shape(_) | TypeExpr::CFunction { .. } | TypeExpr::Missing => None,
    }
  }

  /// The types that one of `of` may be, with those of one that's several itself (`BufferSource`) in its
  /// place, and numbers as JavaScript has them before other arrays of numbers: an array that says
  /// nothing of its numbers' type is one of those.
  fn each_of(&self, of: &[TypeExpr]) -> Vec<TypeExpr> {
    let mut each = Vec::new();
    for ty in of {
      let crosses = named(ty).and_then(|(name, _)| match self.host_item(name) {
        Some(HostItem::Crosses { ty, .. }) => Some(ty),
        _ => None,
      });
      match (crosses, ty) {
        (Some(TypeExpr::Union(of)), _) | (_, TypeExpr::Union(of)) => each.extend(self.each_of(of)),
        _ => each.push(ty.clone()),
      }
    }
    let is_f64s = |ty: &TypeExpr| {
      let name = named(ty).map(|(name, _)| self.host_item(name));
      matches!(name, Some(Some(HostItem::Crosses { ty: TypeExpr::Array(of), .. }))
        if named(of).is_some_and(|(name, _)| name == "f64"))
    };
    if let Some(at) = each.iter().position(is_f64s) {
      let f64s = each.remove(at);
      each.insert(0, f64s);
    }
    each
  }

  /// Which of several types a value of type `given` is taken as, where that decides it.
  fn meant_by<'a>(&self, of: &'a [TypeExpr], given: &Ty) -> Option<&'a TypeExpr> {
    let crosses = |ty: &'a TypeExpr| match self.host_item(named(ty)?.0) {
      Some(HostItem::Crosses { ty, .. }) => Some(ty.clone()),
      _ => None,
    };
    let is = |ty: &TypeExpr, name: &str| named(ty).is_some_and(|(n, _)| n == name);
    match given {
      Ty::Bytes(_) => of
        .iter()
        .find(|ty| crosses(ty).is_some_and(|as_| is(&as_, "bytes"))),
      Ty::Array(array) => {
        let element = array.element();
        let number = element.num_ty().map(tycheck::typed_hir::settled);
        let same = number.and_then(|number| {
          of.iter().find(|ty| match crosses(ty) {
            Some(TypeExpr::Array(of)) => is(&of, number.name()),
            _ => false,
          })
        });
        same
          .or_else(|| {
            of.iter().find(|ty| match (ty, &element) {
              (TypeExpr::Array(of), Ty::Tuple(_)) => matches!(**of, TypeExpr::Tuple(_)),
              (TypeExpr::Array(_), _) => true,
              _ => false,
            })
          })
          .or_else(|| {
            let array = |ty: &&'a TypeExpr| matches!(crosses(ty), Some(TypeExpr::Array(_)));
            of.iter().find(array)
          })
      }
      Ty::Map(..) => of
        .iter()
        .find(|ty| named(ty).is_some_and(|(name, _)| is_map(name))),
      Ty::Object(Some(fields)) => {
        let options = |ty: &&'a TypeExpr| {
          let name = named(ty).map(|(name, _)| name);
          let item = name.and_then(|name| self.host_item(name));
          matches!(item, Some(HostItem::Type(item)) if item.options)
        };
        let has_all = |ty: &&'a TypeExpr| {
          let name = named(ty).map_or("", |(name, _)| name);
          fields
            .keys()
            .all(|key| self.options_of(name).iter().any(|(n, ..)| n == key))
        };
        let all = || of.iter().filter(options);
        all().find(has_all).or_else(|| all().next())
      }
      _ => None,
    }
  }

  /// Whether `v`, a value of the program's given for one of several types, is for `ty`.
  fn is_given(&self, ty: &TypeExpr) -> Option<String> {
    if named(ty).is_some_and(|(name, _)| is_map(name)) {
      return Some("v !== null && v[Symbol.for(\"duckstruct.map\")]".to_string());
    }
    Some(match ty {
      TypeExpr::Array(_) | TypeExpr::Tuple(_) => "Array.isArray(v)".to_string(),
      TypeExpr::Function { .. } => "typeof v === \"function\"".to_string(),
      _ => match self.host_item(named(ty)?.0) {
        Some(HostItem::Crosses { ty, .. }) => match ty {
          TypeExpr::Array(_) => "Array.isArray(v)".to_string(),
          _ => "v instanceof Uint8Array".to_string(),
        },
        Some(HostItem::Type(_)) => format!("{}.plain(v)", self.host_runtime()),
        Some(HostItem::Any | HostItem::Kept) => "true".to_string(),
        _ if hir::own_name(named(ty)?.0) == "Task" => "v instanceof Promise".to_string(),
        _ => return None,
      },
    })
  }

  /// The options that `name` and what it inherits from have: each one's name, what JavaScript calls
  /// it, its type, and whether it may be left out.
  fn options_of(&self, name: &str) -> Vec<(&str, &str, &TypeExpr, bool)> {
    let lineage: Vec<Name> = match self.tycheck.host_type(name) {
      Some(Ty::Host(lineage)) => lineage.to_vec(),
      _ => Vec::new(),
    };
    let mut all = Vec::new();
    for name in lineage {
      let Some(HostItem::Type(item)) = self.host_item(&name) else {
        continue;
      };
      for member in &item.members {
        if let HostMemberIs::Property { ty, optional, .. } = &member.is {
          let ty = match option_in(ty) {
            Some((_, of)) if *optional => of,
            _ => ty,
          };
          all.push((member.name.as_str(), member.js.as_str(), ty, *optional));
        }
      }
    }
    all
  }

  /// Those, for the runtime.
  fn option_names(&self, name: &str) -> String {
    // (Options may hold options of the same type.)
    if self.within_options.borrow().iter().any(|n| n == name) {
      return "{}".to_string();
    }
    self.within_options.borrow_mut().push(name.to_string());
    let all: Vec<String> = self
      .options_of(name)
      .into_iter()
      .map(|(name, js, ty, _)| {
        let is_kept = matches!(ty, TypeExpr::Named { path, .. }
          if matches!(self.host_item(&path[0]), Some(HostItem::Kept)));
        let change = match is_kept {
          true => ", null".to_string(),
          false => then(self.to_host(ty, None)),
        };
        format!("{}: [{}{}]", js_field(name), js_string(js, '"'), change)
      })
      .collect();
    self.within_options.borrow_mut().pop();
    format!("{{ {} }}", all.join(", "))
  }

  /// `arg`, given to the browser as a `ty`.
  pub(super) fn given_as(&self, arg: &TypedDatabaseIdx, ty: &TypeExpr) -> String {
    if let Some(handler) = self.tycheck.option_handlers.get(arg) {
      return self.handler(handler, arg, Some(ty));
    }
    let given = self.tycheck.ty_db.expr(arg).ty();
    let bare = option_in(ty).map_or(ty, |(_, of)| of);
    let each = match bare {
      TypeExpr::Union(of) => self.each_of(of),
      _ => Vec::new(),
    };
    let one = match bare {
      TypeExpr::Union(_) => self.meant_by(&each, &given).unwrap_or(bare),
      _ => bare,
    };
    match self.tycheck.ty_db.expr(arg) {
      // Options written there have their names there, too.
      TypedExpr::Object { fields, .. } => {
        let name = named(one).map_or("", |(name, _)| name);
        let options = self.options_of(name);
        if !options.is_empty()
          || fields.is_empty() && matches!(self.host_item(name), Some(HostItem::Type(_)))
        {
          let fields = fields.iter().map(|(key, value)| {
            let Some((_, js, ty, optional)) = options.iter().find(|(name, ..)| name == key) else {
              return format!("{}: {}", js_field(key), self.generate_expr(value));
            };
            if *optional && may_be_option(&self.tycheck.ty_db.expr(value).ty()) {
              // One that's `None` isn't there.
              let value = self.generate_expr(value);
              let change = then(self.to_host(ty, None));
              let host = self.cross_runtime();
              return format!(
                "{}: {}.give({}{}) ?? undefined",
                js_field(js),
                host,
                value,
                change
              );
            }
            format!("{}: {}", js_field(js), self.given_as(value, ty))
          });
          return format!("{{ {} }}", fields.collect::<Vec<_>>().join(", "));
        }
      }
      TypedExpr::Array {
        vals: Some(vals), ..
      } => {
        if let TypeExpr::Array(of) = one {
          let vals: Vec<String> = vals.iter().map(|v| self.given_as(v, of)).collect();
          return format!("[{}]", vals.join(", "));
        }
      }
      _ => {}
    }
    let js = self.generate_expr(arg);
    self.changed(js, self.to_host(ty, Some(&given)))
  }

  /// `js`, changed by `change`.
  pub(super) fn changed(&self, js: String, change: Option<String>) -> String {
    let Some(change) = change else {
      return js;
    };
    // `(v) => f(v, ...)` of something is `f(something, ...)`.
    if let Some(call) = change.strip_prefix("(v) => ") {
      let simple = (call.starts_with(HOST) || call.starts_with(CROSS)) && !call.contains(" ? ");
      if let (true, Some((before, after))) = (simple, call.split_once("(v")) {
        if !before.contains(['(', ' ']) {
          return format!("{}({}{}", before, js, after);
        }
      }
      return format!("({})({})", change, js);
    }
    match change.starts_with('(') {
      true => format!("({})({})", change, js),
      false => format!("{}({})", change, js),
    }
  }
}

/// Whether a value of type `ty` may be an `Option`.
fn may_be_option(ty: &Ty) -> bool {
  ty.each().iter().any(|t| match t {
    Ty::Instance(name, ..) => hir::own_name(name).starts_with("Option::"),
    Ty::Generic | Ty::Object(None) => true,
    _ => false,
  })
}
