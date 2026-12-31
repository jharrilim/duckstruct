//! Versions of functions that are values: given as arguments, kept in a `let` or a field, or
//! made by another function.
//!
//! A function that's called by its name has a version for the types of each call's arguments
//! (see [`TyCheck::number_version`]). A call through a value can't name one: `by(n)`, in a
//! function given `by`, may come to any. So a backend that emits a function once for every
//! call (JavaScript) gives the value its versions to carry, and has the call ask for the one
//! for its arguments. This works out which each needs:
//!
//! - Every such call whose arguments hold a number that isn't an `f64` is noted with their
//!   types ([`TyCheck::note_value_call`]), and asks for a version for them: of the functions
//!   it can come to, where the checker sees them, by where they're written, or else of any
//!   that takes as many arguments.
//! - Once the program is checked, each function that's a value, wherever it's made, has its body
//!   checked for the types it's asked for ([`TyCheck::version_function_values`]). That can
//!   make more functions, and more calls.
//!
//! A trait's method called on a value whose type is only known when the program runs is the
//! same: the implementations are what the call can come to. Each has a version for its own
//! type too, where that holds such a number, as the method's body is otherwise checked for a
//! `self` of any type ([`TyCheck::version_methods`]).
//!
//! Only what's in the output counts: the definitions, the top level and versions, and not the
//! bodies that calls are followed into (see [`TyCheck::in_output`]).

use super::numbers::holds_exact_number;
use super::traits::TraitLookup;
use super::*;

/// The most versions a function value has, of all that's made where it's written: past it, a
/// call goes to the function as it's written. A function in a function in a function has as
/// many as the types each is called with make together, and one that's made for each it's
/// given would have no end.
const MAX_VALUE_VERSIONS: usize = 256;

/// The types of the arguments of a call, and what those that hold others may (see `held.rs`).
#[derive(Debug, Clone)]
struct Signature {
  tys: Vec<Ty>,
  held: Vec<Option<Ty>>,
}

#[derive(Debug, Default)]
pub struct FunctionValues {
  /// Those of the calls noted, each once: calls and versions go by their numbers.
  signatures: FxIndexMap<String, Signature>,
  /// Which each call through a value has.
  pub calls: FxHashMap<TypedDatabaseIdx, usize>,
  /// Those that the functions with these bodies are called with.
  asked: FxHashMap<DatabaseIdx, FxIndexMap<usize, ()>>,
  /// Those that a function the checker can't see is, by how many arguments it takes.
  asked_of_any: FxHashMap<usize, FxIndexMap<usize, ()>>,
  /// Those that the methods of this name are, called on values whose type isn't known. There's
  /// an entry for each method called so.
  asked_of_methods: FxHashMap<String, FxIndexMap<usize, ()>>,
  /// The versions of a trait's method, for each implementation.
  pub methods: FxHashMap<ImplMethod, MethodVersions>,
  /// The types the program implements each trait for, of those looked at.
  /// Each with the place of the file it does that in.
  implemented: FxHashMap<String, Vec<(String, usize)>>,
  /// The functions that are values.
  functions: FxIndexMap<TypedDatabaseIdx, ()>,
  /// The versions of each of those: by signature, its body checked for it.
  pub versions: FxHashMap<TypedDatabaseIdx, Vec<(usize, TypedDatabaseIdx)>>,
}

/// An implementation of a trait's method: the type's key, the method and the trait, as
/// [`TyCheck::trait_impls`] gives them.
pub type ImplMethod = (String, String, String);

#[derive(Debug, Default)]
pub struct MethodVersions {
  /// Its body checked for a `self` of the type, where that's another than the method's own.
  pub own: Option<TypedDatabaseIdx>,
  /// And for the arguments of each signature.
  pub asked: Vec<(usize, TypedDatabaseIdx)>,
}

impl FunctionValues {
  /// How many functions are known to be values.
  pub(super) fn count(&self) -> usize {
    self.functions.len()
  }

  /// Forgets all but the first `count` of them.
  pub(super) fn truncate(&mut self, count: usize) {
    self.functions.truncate(count);
  }
}

impl TyCheck {
  /// Whether what's being checked is in the output, rather than a body followed for one call.
  pub(super) fn in_output(&self) -> bool {
    !self.follows_call
  }

  /// Whether `def` is a function of the program's top level, or a trait's method, which calls
  /// have by name.
  fn has_name(&self, def: &TypedDatabaseIdx, body: &DatabaseIdx) -> bool {
    self.top_level_functions.contains(body) || self.impl_method_sources.contains_key(def)
  }

  /// Notes that `def` is a function in the output, that isn't called by its name alone.
  pub(super) fn note_function_value(&mut self, def: TypedDatabaseIdx) {
    if self.in_output() {
      self.function_values.functions.insert(def, ());
    }
  }

  /// The same of the function that `reference`, a use of a name, is of the top level's.
  pub(super) fn note_named_value(&mut self, scope: &Scope, reference: TypedDatabaseIdx) {
    if !self.in_output()
      || !matches!(
        self.ty_db.expr(&reference).ty_ref().as_ref(),
        Ty::Function { .. }
      )
    {
      return;
    }
    if let Some(def) = self.function_given(scope, reference) {
      self.note_function_value(def);
    }
  }

  /// The expression that gives the function `arg` is, where that's known: not that it's what
  /// some parameter was given.
  pub(super) fn function_given(
    &self,
    scope: &Scope,
    arg: TypedDatabaseIdx,
  ) -> Option<TypedDatabaseIdx> {
    if !matches!(self.ty_db.expr(&arg).ty_ref().as_ref(), Ty::Function { .. }) {
      return None;
    }
    let mut at = arg;
    // Each step goes to an expression made earlier; the limit is for safety's sake.
    for _ in 0..16 {
      at = match self.ty_db.expr(&at) {
        TypedExpr::VariableRef { .. } => match self.referent_of(scope, at) {
          Some(def) if def != at => def,
          _ => return None,
        },
        TypedExpr::FunctionParameter { .. } | TypedExpr::Error => return None,
        _ => return Some(at),
      };
    }
    None
  }

  /// Notes `call`, of `callee`, if that's a function value given something its body, checked
  /// for any type, wouldn't work on right.
  pub(super) fn note_value_call(
    &mut self,
    scope: &Scope,
    callee: TypedDatabaseIdx,
    call: TypedDatabaseIdx,
  ) {
    if !self.in_output() || !self.versions_values {
      return;
    }
    self.note_dispatch(scope, call);
    let (def, args) = match self.ty_db.expr(&call) {
      TypedExpr::FunctionCall { def, args, .. } => (*def, args.clone()),
      // A function in a field.
      TypedExpr::DynamicMethodCall {
        receiver,
        method,
        args,
        ..
      } if self.has_function(receiver, method) => (callee, args.clone()),
      _ => return,
    };
    let of = match self.ty_db.expr(&def) {
      // By its name, or one that means it.
      TypedExpr::FunctionDef(f)
        if self.has_name(&def, &f.body_hir)
          && (def == callee
            || matches!(self.ty_db.expr(&callee), TypedExpr::VariableRef { .. })) =>
      {
        return
      }
      TypedExpr::FunctionDef(_) if self.impl_method_sources.contains_key(&def) => return,
      TypedExpr::FunctionDef(f) => Some(vec![f.body_hir]),
      // (Which couldn't be checked.)
      TypedExpr::Error => return,
      // An array's method, say.
      TypedExpr::ObjectFieldAccess { object, field, .. } if !self.has_function(object, field) => {
        return
      }
      _ if self.is_built_in(scope, callee) => return,
      _ => self.function_defs_of(scope, callee, 0).map(|defs| {
        let bodies = defs.iter().filter_map(|d| match self.ty_db.expr(d) {
          TypedExpr::FunctionDef(f) => Some(f.body_hir),
          _ => None,
        });
        bodies.collect()
      }),
    };
    // What it's declared to take, where it is: all the calls of one like it ask for the same.
    let declared = match self.ty_db.expr(&callee).ty() {
      Ty::Function { params, .. } if params.len() == args.len() => params,
      _ => vec![Ty::Generic; args.len()],
    };
    let tys: Vec<Ty> = args
      .iter()
      .zip(declared)
      .map(|(arg, declared)| {
        match declared.has_unknown() || Self::mentions_trait_anywhere(&declared) {
          true => self.ty_db.expr(arg).ty().deconst(),
          false => declared,
        }
      })
      .collect();
    let arity = tys.len();
    let Some(signature) = self.note_signature(scope, call, tys, &args) else {
      return;
    };
    match of {
      Some(bodies) => {
        for body in bodies {
          let asked = self.function_values.asked.entry(body).or_default();
          asked.insert(signature, ());
        }
      }
      None => {
        let asked = self.function_values.asked_of_any.entry(arity).or_default();
        asked.insert(signature, ());
      }
    }
  }

  /// Notes that `call` gives `args`, of types `tys`: the number of its signature. `None` if
  /// they hold no number that isn't an `f64`.
  fn note_signature(
    &mut self,
    scope: &Scope,
    call: TypedDatabaseIdx,
    tys: Vec<Ty>,
    args: &[TypedDatabaseIdx],
  ) -> Option<usize> {
    if !tys.iter().any(|t| self.has_exact_number(t)) {
      return None;
    }
    let held: Vec<Option<Ty>> = args.iter().map(|a| self.may_hold(scope, *a)).collect();
    let key = format!("{:?} {:?}", tys, held);
    let entry = self.function_values.signatures.entry(key);
    let signature = entry.index();
    entry.or_insert(Signature { tys, held });
    self.function_values.calls.insert(call, signature);
    Some(signature)
  }

  /// Notes `call`, if it's of a trait's method on a value whose type isn't known.
  fn note_dispatch(&mut self, scope: &Scope, call: TypedDatabaseIdx) {
    let (method, args) = match self.ty_db.expr(&call) {
      TypedExpr::DynamicMethodCall { method, args, .. } => (method.clone(), args.clone()),
      TypedExpr::FunctionCall { def, args, .. } => match self.ty_db.expr(def) {
        TypedExpr::ObjectFieldAccess { field, .. } => (field.clone(), args.clone()),
        _ => return,
      },
      _ => return,
    };
    if !self.is_trait_method(&method) {
      return;
    }
    let tys = args.iter().map(|a| self.ty_db.expr(a).ty().deconst());
    let tys = tys.collect();
    let signature = self.note_signature(scope, call, tys, &args);
    let asked = self.function_values.asked_of_methods.entry(method);
    let asked = asked.or_default();
    if let Some(signature) = signature {
      asked.insert(signature, ());
    }
  }

  /// What `call`, of a method of the trait `trait_name` on a value of any type that has it,
  /// gives: what every implementation does for its arguments, if that's one type.
  pub(super) fn dispatch_gives(
    &mut self,
    scope: &Scope,
    trait_name: &str,
    method: &str,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    if !self.versions_values {
      return None;
    }
    let impls = self.trait_impls();
    let impls = impls
      .into_iter()
      .filter(|(_, m, _, _, of)| m == method && of == trait_name);
    let impls: Vec<_> = impls.collect();
    if impls.is_empty() || !self.has_every_impl(trait_name, method) {
      return None;
    }
    let tys = args.iter().map(|a| self.ty_db.expr(a).ty().deconst());
    let tys: Vec<Ty> = tys.collect();
    let held: Vec<Option<Ty>> = args.iter().map(|a| self.may_hold(scope, *a)).collect();
    let mut gives: Option<Ty> = None;
    for (for_type, _, def, takes_receiver, _) in impls {
      let own = self.own_type(&for_type);
      let body = self.method_version(scope, def, own, takes_receiver, &tys, &held, module_map)?;
      let ty = self.ty_db.expr(&body).ty().deconst();
      let ty = match self.is_async(&def) {
        true => Ty::Task(Box::new(ty)),
        false => ty,
      };
      if ty.has_unknown() || gives.as_ref().is_some_and(|gives| *gives != ty) {
        return None;
      }
      gives = Some(ty);
    }
    gives
  }

  /// What `object.method(args)` gives, where `object` is one of several types that each implement
  /// it: what each one's does (`first().expect("...")`, an element), if that's known.
  pub(super) fn members_give(
    &mut self,
    scope: &Scope,
    object: TypedDatabaseIdx,
    method: &str,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    if !self.versions_values {
      return None;
    }
    let tys: Vec<Ty> = args
      .iter()
      .map(|a| self.ty_db.expr(a).ty().deconst())
      .collect();
    let held: Vec<Option<Ty>> = args.iter().map(|a| self.may_hold(scope, *a)).collect();
    let mut gives = Vec::new();
    for own in self.ty_db.expr(&object).ty().members() {
      let TraitLookup::Found(def, takes_receiver, _) =
        self.lookup_trait_method(&own, method, args.len())
      else {
        return None;
      };
      if own.has_unknown() {
        return None;
      }
      let body = self.method_version(scope, def, own, takes_receiver, &tys, &held, module_map)?;
      let ty = self.ty_db.expr(&body).ty().deconst();
      if ty.has_unknown() || matches!(ty, Ty::Error) {
        return None;
      }
      gives.push(match self.is_async(&def) {
        true => Ty::Task(Box::new(ty)),
        false => ty,
      });
    }
    Some(Ty::union(gives))
  }

  /// Whether each implementation of `method`, of the trait `trait_name`, that the program has
  /// is checked: one further down isn't yet.
  fn has_every_impl(&mut self, trait_name: &str, method: &str) -> bool {
    if !self.function_values.implemented.contains_key(trait_name) {
      let types = self.hir_db.implemented_for(trait_name);
      let types = types.map(|(ty, place)| (ty.to_string(), place)).collect();
      let implemented = &mut self.function_values.implemented;
      implemented.insert(trait_name.to_string(), types);
    }
    let has = |for_type: &String| {
      let key = (trait_name.into(), for_type.clone(), method.into());
      self.trait_impl_methods.contains_key(&key)
    };
    let types = &self.function_values.implemented[trait_name];
    // (One for an enum is for each of its variants. A map's or a channel's has another name,
    // so isn't found.)
    let not_yet = types
      .iter()
      .filter(|(ty, _)| match self.enum_variants.get(ty) {
        Some(variants) => !variants.iter().all(has),
        None => !has(ty),
      });
    // (Without those in files after this, it might.)
    let last = not_yet.map(|(_, place)| *place).max();
    self.note_first_place(last.into_iter());
    last.is_none()
  }

  /// The type of a `self` whose implementations are registered as `key`'s: any, for a number,
  /// as JavaScript can't tell which it is.
  fn own_type(&self, key: &str) -> Ty {
    if !self.struct_fields.contains_key(key) {
      return Ty::Generic;
    }
    let params = self.struct_params.get(key).map_or(0, Vec::len);
    Ty::Instance(key.into(), vec![Ty::Generic; params], None)
  }

  /// The body of `def`, an implementation of a trait's method, for a `self` of type `own` and
  /// arguments of types `tys` (any, for those not given).
  #[allow(clippy::too_many_arguments)]
  fn method_version(
    &mut self,
    scope: &Scope,
    def: TypedDatabaseIdx,
    own: Ty,
    takes_receiver: bool,
    tys: &[Ty],
    held: &[Option<Ty>],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<TypedDatabaseIdx> {
    let TypedExpr::FunctionDef(f) = self.ty_db.expr(&def) else {
      return None;
    };
    let params: Vec<TypedDatabaseIdx> = f.params.values().copied().collect();
    let receiver = takes_receiver.then_some((own, None));
    let given = tys.iter().cloned().zip(held.iter().cloned());
    let mut all: Vec<(Ty, Option<Ty>)> = receiver.into_iter().chain(given).collect();
    if all.len() > params.len() {
      return None;
    }
    all.resize(params.len(), (Ty::Generic, None));
    for (param, (ty, held)) in params.iter().zip(&mut all).skip(takes_receiver as usize) {
      let declared = self.ty_db.expr(param).ty();
      // What it says it takes is what it's given.
      if self.annotated_params.contains(param)
        && !declared.has_unknown()
        && !Self::mentions_trait_anywhere(&declared)
      {
        (*ty, *held) = (Ty::Generic, None);
      }
    }
    let (tys, held): (Vec<Ty>, Vec<Option<Ty>>) = all.into_iter().unzip();
    let functions = vec![None; tys.len()];
    self.version_body(scope, def, tys, &held, &functions, module_map)
  }

  /// Checks each implementation of a trait's method that a call may come to for its own type
  /// and for what it's asked for. Whether that's more than before.
  fn version_methods(
    &mut self,
    scope: &Scope,
    module_map: Option<&ModuleMap<'_>>,
    done: &mut FxHashSet<(ImplMethod, usize)>,
  ) -> bool {
    let before = done.len();
    for (for_type, method, def, takes_receiver, trait_name) in self.trait_impls() {
      let asked = self.function_values.asked_of_methods.get(&method);
      // (`message` is what a `?` at the top level calls.)
      // (An operator's isn't noted: see `may_be_own_operator`.)
      if asked.is_none() && method != "message" && !self.is_operator_trait(&trait_name) {
        continue;
      }
      let asked: Vec<usize> = asked.into_iter().flat_map(|a| a.keys().copied()).collect();
      let own = self.own_type(&for_type);
      let key: ImplMethod = (for_type, method, trait_name);
      // (Its own has the number after all signatures'.)
      let exact = self.has_exact_number(&own) || self.has_own_operator(&own);
      if exact && done.insert((key.clone(), usize::MAX)) {
        self.inlined_bodies = 0;
        let body = self.method_version(
          scope,
          def,
          own.clone(),
          takes_receiver,
          &[],
          &[],
          module_map,
        );
        let versions = self.function_values.methods.entry(key.clone());
        versions.or_default().own = body;
      }
      for signature in asked {
        let had = self.function_values.methods.get(&key);
        if had.is_some_and(|had| had.asked.len() >= MAX_VALUE_VERSIONS)
          || !done.insert((key.clone(), signature))
        {
          continue;
        }
        let Some((_, Signature { tys, held })) =
          self.function_values.signatures.get_index(signature)
        else {
          continue;
        };
        let (tys, held) = (tys.clone(), held.clone());
        self.inlined_bodies = 0;
        if let Some(body) = self.method_version(
          scope,
          def,
          own.clone(),
          takes_receiver,
          &tys,
          &held,
          module_map,
        ) {
          let versions = self.function_values.methods.entry(key.clone());
          versions.or_default().asked.push((signature, body));
        }
      }
    }
    done.len() > before
  }

  /// Whether `object` is known to have a field `name` that's a function: a parameter may be
  /// given something with a method of that name, whatever's done with it.
  fn has_function(&self, object: &TypedDatabaseIdx, name: &str) -> bool {
    let object = self.ty_db.expr(object);
    match object.ty_ref().as_ref() {
      Ty::Object(Some(fields)) if !matches!(object, TypedExpr::FunctionParameter { .. }) => {
        matches!(fields.get(name), Some(Ty::Function { .. }))
      }
      Ty::Instance(of, ..) => {
        let fields = self.struct_fields.get(of.as_str());
        fields.is_some_and(|fields| fields.iter().any(|(field, _)| field == name))
      }
      _ => false,
    }
  }

  /// Whether `callee` is something JavaScript or a runtime supplies, called by its name.
  fn is_built_in(&self, scope: &Scope, callee: TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(&callee) {
      TypedExpr::VariableRef { var, .. } => {
        self.imported_refs.contains(&callee)
          || matches!(self.refers.get(&callee), Some(Refers::Later(_)))
          || matches!(
            self.ty_db.definition(var),
            Some(TypedStmt::VariableDef { value, .. })
              if self.referent_of(scope, callee) == Some(*value)
                && matches!(self.ty_db.expr(value), TypedExpr::VariableRef { var: own, .. } if own == var)
          )
      }
      _ => false,
    }
  }

  /// Checks the body of each function that's a value for the types it's asked for.
  pub(super) fn version_function_values(
    &mut self,
    scope: &Scope,
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let mut done: FxHashSet<(TypedDatabaseIdx, usize)> = FxHashSet::default();
    let mut made: FxHashMap<DatabaseIdx, usize> = FxHashMap::default();
    let mut methods: FxHashSet<(ImplMethod, usize)> = FxHashSet::default();
    let inlined = self.inlined_bodies;
    if !self.versions_values {
      return;
    }
    loop {
      let before = done.len();
      let mut at = 0;
      while let Some((def, ())) = self.function_values.functions.get_index(at) {
        let def = *def;
        at += 1;
        let TypedExpr::FunctionDef(f) = self.ty_db.expr(&def) else {
          continue;
        };
        let (body, params) = (f.body_hir, f.params.values().copied().collect::<Vec<_>>());
        let of_it = self.function_values.asked.get(&body);
        let of_any = self.function_values.asked_of_any.get(&params.len());
        let asked: Vec<usize> = of_it
          .into_iter()
          .chain(of_any)
          .flat_map(|asked| asked.keys().copied())
          .collect();
        for signature in asked {
          let made = made.entry(body).or_default();
          if *made >= MAX_VALUE_VERSIONS || !done.insert((def, signature)) {
            continue;
          }
          *made += 1;
          if let Some(body) = self.value_version(scope, def, &params, signature, module_map) {
            let versions = self.function_values.versions.entry(def).or_default();
            versions.push((signature, body));
          }
        }
      }
      if !self.version_methods(scope, module_map, &mut methods) && done.len() == before {
        break;
      }
    }
    self.inlined_bodies = inlined;
  }

  /// The body of `def`, a function with these `params`, checked for the types of `signature`:
  /// `None` where it can't take them, or says itself what it takes.
  fn value_version(
    &mut self,
    scope: &Scope,
    def: TypedDatabaseIdx,
    params: &[TypedDatabaseIdx],
    signature: usize,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<TypedDatabaseIdx> {
    let (_, Signature { tys, held }) = self.function_values.signatures.get_index(signature)?;
    let (tys, held) = (tys.clone(), held.clone());
    let mut unsaid = false;
    for (param, ty) in params.iter().zip(&tys) {
      if !self.annotated_params.contains(param) {
        unsaid = true;
        continue;
      }
      let declared = self.ty_db.expr(param).ty();
      if declared.has_unknown() || matches!(declared, Ty::Number(NumTy::Any, _)) {
        unsaid = true;
      } else if !Ty::assignable_from(ty, &declared) && !Self::mentions_trait_anywhere(&declared) {
        return None;
      }
    }
    if !unsaid {
      return None;
    }
    self.inlined_bodies = 0;
    let functions = vec![None; tys.len()];
    self.version_body(scope, def, tys, &held, &functions, module_map)
  }

  /// Whether a value of type `ty` may hold a number that isn't an `f64`, itself or in a
  /// struct's field.
  fn has_exact_number(&self, ty: &Ty) -> bool {
    holds_exact_number(ty) || self.declares_exact_number(ty, &mut FxHashSet::default())
  }
}
