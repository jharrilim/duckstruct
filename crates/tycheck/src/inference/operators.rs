//! Operators on a program's own types (docs/design/operators.md): `a + b`, where `a`'s type
//! implements the prelude's `Add`, is a call of its `add`, checked as `a.add(b)` is.
//!
//! Where it's known which type `a` has, the operator becomes that call here, and code generators
//! see nothing new. Where it isn't (a parameter that's checked for any argument, a value that may
//! be a number or a struct), it stays a [`TypedExpr::Binary`], and what to do is decided by the
//! value: LLVM's when it makes a version of the function, and JavaScript's when the program runs.

use super::*;
use crate::typed_hir::{BinaryOp, Num, NumTy, Operator, NEGATE, OPERATORS};

/// Which implementation of an operator's trait a left side has.
enum Implementation {
  /// This one.
  Found(TypedDatabaseIdx),
  /// One that's being checked: the operator is used in it.
  Making,
  /// One of several, each for one of the types it may have, all of them with one.
  Each(Vec<(Ty, TypedDatabaseIdx)>),
  /// Its type isn't known here, so it may have one.
  Unknown,
  /// Some of the types it may have have one, and others don't.
  Some,
  /// None: a number, or a type without one.
  None,
}

impl TyCheck {
  /// The trait that gives a program's types `operator`, as it's called in this program, and its
  /// method. `None` where none of the program's types has it, so that nothing but the built-in
  /// types can be given to it.
  pub fn own_operator(&self, operator: Option<Operator>) -> Option<(&str, &'static str)> {
    let (trait_name, method) = operator?;
    let trait_name = self.hir_db.prelude_name(trait_name);
    let mut implemented = self.operator_impls.keys();
    implemented
      .any(|(implemented, _)| implemented == trait_name)
      .then_some((trait_name, method))
  }

  /// Whether `operator`, with `lhs` on its left, may be one that a program's type has: what it does
  /// is then decided by the value (docs/design/operators.md).
  pub fn may_be_own_operator(&self, operator: Option<Operator>, lhs: &TypedDatabaseIdx) -> bool {
    let may_be = |ty: &Ty| {
      matches!(
        ty,
        Ty::Instance(..) | Ty::Object(_) | Ty::Generic | Ty::Trait(_) | Ty::Param(_)
      )
    };
    self.own_operator(operator).is_some() && self.ty_db.expr(lhs).ty_ref().each().iter().any(may_be)
  }

  /// Notes that what an operator does was up to some type having it, by the trait `trait_name`.
  fn note_operator(&self, trait_name: &str) {
    let of_it = self
      .operator_impls
      .iter()
      .filter(|((of, _), _)| of == trait_name);
    self.note_first_place(of_it.map(|(_, place)| *place));
  }

  /// Whether `trait_name` is one of the operators', as they're called in this program.
  pub(super) fn is_operator_trait(&self, trait_name: &str) -> bool {
    OPERATORS
      .iter()
      .any(|(t, _)| self.hir_db.prelude_name(t) == trait_name)
  }

  /// The built-in types that have the operator `trait_name` gives a program's types: what implements it
  /// without an impl. (A `u8` counts as a `number` does, though it can't be negated.)
  pub fn built_in_with(&self, trait_name: &str) -> &'static [&'static str] {
    let is = |name: &str| self.hir_db.prelude_name(name) == trait_name;
    if !self.is_operator_trait(trait_name) {
      &[]
    } else if is("Add") {
      &["number", "string", "bytes", "array"]
    } else if is("Compare") {
      &["number", "string", "bytes"]
    } else {
      &["number"]
    }
  }

  /// Whether `trait_name` gives an operator that `simd`'s vectors have built in.
  pub(super) fn is_vector_operator(&self, trait_name: &str) -> bool {
    ["Add", "Sub", "Mul", "Div", "Neg"]
      .iter()
      .any(|name| self.hir_db.prelude_name(name) == trait_name)
  }

  /// Whether a value of type `ty` is, or holds, one of a type that has an operator of its own.
  pub(super) fn has_own_operator(&self, ty: &Ty) -> bool {
    match ty {
      Ty::Array(ArrayTy::Elements(of)) => of.iter().any(|t| self.has_own_operator(t)),
      Ty::Tuple(of) => of.iter().any(|t| self.has_own_operator(t)),
      Ty::Union(of) => of.iter().any(|t| self.has_own_operator(t)),
      Ty::Array(ArrayTy::Of(t)) => self.has_own_operator(t),
      Ty::Map(k, v) => self.has_own_operator(k) || self.has_own_operator(v),
      Ty::Instance(name, ..) => {
        let name = name.split("::").next().unwrap_or(name.as_str());
        let its = self.operator_impls.iter().filter(|((_, ty), _)| ty == name);
        let first = its.map(|(_, place)| *place).min();
        self.note_first_place(first.into_iter());
        first.is_some()
      }
      _ => false,
    }
  }

  /// Whether the program has an impl of the operator's trait for the type, wherever it is.
  fn has_operator_impl(&self, trait_name: &str, ty: &str) -> bool {
    let ty = ty.split("::").next().unwrap_or(ty);
    let place = self
      .operator_impls
      .get(&(trait_name.to_string(), ty.to_string()));
    self.note_first_place(place.copied().into_iter());
    place.is_some()
  }

  fn implementation(
    &self,
    scope: &Scope,
    side: TypedDatabaseIdx,
    trait_name: &str,
    method: &str,
  ) -> Implementation {
    let ty = self.ty_db.expr(&side).ty();
    let of = |ty: &Ty| match ty {
      Ty::Instance(name, ..) => {
        self.note_type(name);
        let key = (trait_name.to_string(), name.to_string(), method.to_string());
        match self.trait_impl_methods.get(&key) {
          Some(def) => Implementation::Found(*def),
          None if self.is_making(trait_name, name) => Implementation::Making,
          // A function that's checked ahead can be below the impl, which isn't reached yet.
          None if !self.checking_ahead.is_empty() && self.has_operator_impl(trait_name, name) => {
            self.missed_operator.set(true);
            Implementation::Unknown
          }
          None => Implementation::None,
        }
      }
      Ty::Generic | Ty::Trait(_) | Ty::Param(_) => Implementation::Unknown,
      _ => Implementation::None,
    };
    let members = match &ty {
      Ty::Union(members) => members,
      // What's known is only what's read of it so far: `self`, in an impl's method.
      Ty::Object(_) if self.is_learned_object(scope, &side) => return Implementation::Unknown,
      one => return of(one),
    };
    let each: Vec<(Ty, Implementation)> = members.iter().map(|m| (m.clone(), of(m))).collect();
    if each
      .iter()
      .any(|(_, i)| matches!(i, Implementation::Unknown))
    {
      return Implementation::Unknown;
    }
    if each.iter().all(|(_, i)| matches!(i, Implementation::None)) {
      return Implementation::None;
    }
    if each
      .iter()
      .all(|(_, i)| matches!(i, Implementation::Making))
    {
      return Implementation::Making;
    }
    let found: Vec<(Ty, TypedDatabaseIdx)> = each
      .iter()
      .filter_map(|(ty, i)| match i {
        Implementation::Found(def) => Some((ty.clone(), *def)),
        _ => None,
      })
      .collect();
    if found.len() < each.len() {
      return Implementation::Some;
    }
    // An enum's variants all have the enum's.
    if found.windows(2).all(|w| w[0].1 == w[1].1) {
      return Implementation::Found(found[0].1);
    }
    Implementation::Each(found)
  }

  /// `lhs <op> rhs`, where the left side's type may be one that has the operator from its trait.
  /// `None` where it can't be, so the operator is the built-in types'.
  pub(super) fn infer_own_binary(
    &mut self,
    scope: &mut Scope,
    op: &hir::BinaryOp,
    lhs: TypedDatabaseIdx,
    rhs: TypedDatabaseIdx,
    ast: &ast::expr::BinaryExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<TypedDatabaseIdx> {
    let typed_op = BinaryOp::from(op);
    let compares = typed_op.compares_order();
    let (trait_name, method) = self.own_operator(typed_op.operator())?;
    let trait_name = trait_name.to_string();
    let found = self.implementation(scope, lhs, &trait_name, method);
    if !matches!(found, Implementation::None) {
      self.note_operator(&trait_name);
    }
    let call = match found {
      Implementation::None => return None,
      Implementation::Found(def) => {
        self.call_operator(scope, def, vec![lhs, rhs], &ast.as_call(), module_map)
      }
      Implementation::Making => {
        self.make_operator_call(lhs, method, &[rhs], &trait_name, module_map)
      }
      Implementation::Each(impls) => {
        let rhs_ty = self.ty_db.expr(&rhs).ty();
        let Some(ty) = self.each_gives(scope, &impls, &[rhs_ty], module_map) else {
          let (lhs_ty, rhs_ty) = (self.ty_db.expr(&lhs).ty(), self.ty_db.expr(&rhs).ty());
          self.push_operand_error(op, &lhs_ty, &rhs_ty, ast);
          return Some(self.ty_db.alloc(TypedExpr::Error));
        };
        let call = self.make_operator_call(lhs, method, &[rhs], &trait_name, module_map);
        self.has_type(&call, ty);
        call
      }
      Implementation::Unknown | Implementation::Some => {
        let ty = match found {
          Implementation::Unknown if compares => Ty::Boolean(None),
          Implementation::Unknown => Ty::Generic,
          _ => match self.some_give(scope, op, lhs, rhs, (&trait_name, method), ast, module_map) {
            Some(_) if compares => Ty::Boolean(None),
            Some(ty) => ty,
            None => {
              let (lhs_ty, rhs_ty) = (self.ty_db.expr(&lhs).ty(), self.ty_db.expr(&rhs).ty());
              self.push_operand_error(op, &lhs_ty, &rhs_ty, ast);
              return Some(self.ty_db.alloc(TypedExpr::Error));
            }
          },
        };
        let op = typed_op;
        return Some(self.ty_db.alloc(TypedExpr::Binary { op, lhs, rhs, ty }));
      }
    };
    if !compares || matches!(self.ty_db.expr(&call), TypedExpr::Error) {
      return Some(call);
    }
    // `a < b` is `a.compare(b) < 0`.
    let zero = Ty::Number(NumTy::I32, Some(Num::Int(0)));
    let ty = self.binary_ty(op, self.ty_db.expr(&call).ty(), zero, ast);
    let rhs = self.ty_db.alloc(TypedExpr::Number {
      ty: NumTy::I32,
      val: Some(Num::Int(0)),
    });
    Some(self.ty_db.alloc(TypedExpr::Binary {
      op: typed_op,
      lhs: call,
      rhs,
      ty,
    }))
  }

  /// `-value`, where the value's type may be one that implements `Neg`: as
  /// [`TyCheck::infer_own_binary`].
  pub(super) fn infer_own_negation(
    &mut self,
    scope: &mut Scope,
    value: TypedDatabaseIdx,
    ast: &ast::expr::UnaryExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<TypedDatabaseIdx> {
    let (trait_name, method) = self.own_operator(Some(NEGATE))?;
    let trait_name = trait_name.to_string();
    let found = self.implementation(scope, value, &trait_name, method);
    if !matches!(found, Implementation::None) {
      self.note_operator(&trait_name);
    }
    let ty = match found {
      Implementation::None => return None,
      Implementation::Found(def) => {
        return Some(self.call_operator(scope, def, vec![value], &ast.as_call(), module_map))
      }
      Implementation::Making => {
        return Some(self.make_operator_call(value, method, &[], &trait_name, module_map))
      }
      Implementation::Each(impls) => {
        let ty = self.each_gives(scope, &impls, &[], module_map);
        let call = self.make_operator_call(value, method, &[], &trait_name, module_map);
        self.has_type(&call, ty.unwrap_or(Ty::Generic));
        return Some(call);
      }
      Implementation::Unknown => Ty::Generic,
      Implementation::Some => {
        let mut results = Vec::new();
        for member in self.ty_db.expr(&value).ty().members() {
          results.push(match self.own_method(&member, &trait_name, method) {
            Some(def) => self.result_for(scope, def, &[member], module_map),
            None => Some(self.unary_ty(&hir::UnaryOp::Neg, member, ast)),
          });
        }
        all_of(results).unwrap_or(Ty::Error)
      }
    };
    Some(self.ty_db.alloc(TypedExpr::Unary {
      op: crate::typed_hir::UnaryOp::Neg,
      expr: value,
      ty,
    }))
  }

  /// A call of `def`, the method that gives the first of `args` an operator.
  fn call_operator(
    &mut self,
    scope: &mut Scope,
    def: TypedDatabaseIdx,
    args: Vec<TypedDatabaseIdx>,
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let holds = args.iter().enumerate();
    let holds = holds.filter_map(|(i, arg)| Some((i, self.own_held(scope, *arg)?)));
    self.held.given = holds.collect();
    let call = self.infer_function_call_impl(scope, &def, &args, ast, module_map);
    self.held.given.clear();
    call
  }

  /// A call of an operator's method whose implementation is picked by the value's type, of the
  /// type that the one being checked, or else the trait, declares it gives, if either does.
  fn make_operator_call(
    &mut self,
    value: TypedDatabaseIdx,
    method: &str,
    args: &[TypedDatabaseIdx],
    trait_name: &str,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let call = self.make_dynamic_method_call(value, method, args, Some(trait_name.to_string()));
    let gives = self.being_made_gives(trait_name, method, module_map);
    let gives = gives.or_else(|| {
      let declared = self.trait_methods(trait_name, module_map).into_iter();
      declared
        .filter(|(m, _)| m == method)
        .find_map(|(_, ty)| match ty {
          Ty::Function { ret, .. } => ret.map(|ret| *ret),
          _ => None,
        })
    });
    self.has_type(&call, gives.unwrap_or(Ty::Generic));
    self.note_own_call(call);
    call
  }

  fn has_type(&mut self, call: &TypedDatabaseIdx, gives: Ty) {
    if let TypedExpr::DynamicMethodCall { ty, .. } = self.ty_db.expr_mut(call) {
      *ty = gives;
    }
  }

  /// What the operator gives for one of several types that each implement it, with the right
  /// side `args`. `None` if one can't take it.
  fn each_gives(
    &mut self,
    scope: &Scope,
    impls: &[(Ty, TypedDatabaseIdx)],
    args: &[Ty],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let mut results = Vec::with_capacity(impls.len());
    for (ty, def) in impls {
      let given: Vec<Ty> = [ty].into_iter().chain(args).cloned().collect();
      results.push(self.result_for(scope, *def, &given, module_map));
    }
    all_of(results)
  }

  /// What `lhs <op> rhs` gives where only some of the types the left side may have implement the
  /// operator, the others having it built in. `None` if one of them can't take the right side.
  #[allow(clippy::too_many_arguments)]
  fn some_give(
    &mut self,
    scope: &Scope,
    op: &hir::BinaryOp,
    lhs: TypedDatabaseIdx,
    rhs: TypedDatabaseIdx,
    (trait_name, method): (&str, &str),
    ast: &ast::expr::BinaryExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let (lhs_ty, rhs_ty) = (self.ty_db.expr(&lhs).ty(), self.ty_db.expr(&rhs).ty());
    let mut results = Vec::new();
    for member in lhs_ty.members() {
      if let Some(def) = self.own_method(&member, trait_name, method) {
        results.push(self.result_for(scope, def, &[member, rhs_ty.clone()], module_map));
      } else if Self::operands_fit(op, &member, &rhs_ty) {
        results.push(Some(self.binary_ty(op, member, rhs_ty.clone(), ast)));
      } else {
        return None;
      }
    }
    all_of(results)
  }

  /// The method of `trait_name`'s that `ty` has, if it's a type of the program's that does.
  fn own_method(&self, ty: &Ty, trait_name: &str, method: &str) -> Option<TypedDatabaseIdx> {
    let Ty::Instance(name, ..) = ty else {
      return None;
    };
    let key = (trait_name.to_string(), name.to_string(), method.to_string());
    self.trait_impl_methods.get(&key).copied()
  }

  /// Help for `method`, in an impl that's being checked, that doesn't give what its trait says, where
  /// that's `Compare`'s.
  pub(super) fn comparison_help(&self, method: Option<&str>) -> Option<String> {
    let (trait_name, ..) = self.impls_making.last()?;
    let compares = trait_name == self.hir_db.prelude_name("Compare") && method == Some("compare");
    compares.then(|| {
      "`compare` returns a number below 0 when `self` comes before the other, 0 when neither does, and above 0 when it comes after"
        .to_string()
    })
  }

  /// What would let `op` take a left side of type `lhs`, for the error that it doesn't take it (with
  /// `rhs`, if there's a right side): implementing its trait, moving the implementation before this,
  /// or swapping the sides.
  pub(super) fn operator_help(
    &self,
    op: Option<Operator>,
    lhs: &Ty,
    rhs: Option<&Ty>,
  ) -> Option<String> {
    let (own, method) = op?;
    let trait_name = self.hir_db.prelude_name(own);
    let implements = |ty: &Ty| self.own_method(ty, trait_name, method).is_some();
    if let Ty::Union(members) = lhs {
      let is_own = |ty: &&Ty| matches!(ty, Ty::Instance(..)) && !implements(ty);
      let without = members.iter().find(is_own)?;
      if members.iter().any(implements) {
        return Some(format!(
          "the value may be {}, which doesn't implement `{own}`",
          crate::english::a(without.written())
        ));
      }
      return self.operator_help(op, without, rhs);
    }
    let Ty::Instance(name, ..) = lhs else {
      let rhs = rhs.filter(|rhs| implements(rhs))?;
      return Some(format!(
        "the left side's type decides what an operator does: put the `{}` there",
        rhs.written()
      ));
    };
    if implements(lhs)
      || crate::vectors::vector_of(lhs).is_some()
      || crate::vectors::mask_of(lhs).is_some()
    {
      return None;
    }
    // The impl for an enum is for each of its variants.
    let name = name.split("::").next().unwrap_or(name.as_str());
    let shown = hir::own_name(name);
    if trait_name != own {
      return Some(format!(
        "the prelude's `{own}` gives a type this operator, but this file has an `{own}` of its own: give it another name"
      ));
    }
    let implemented = |ty: &str| {
      self
        .operator_impls
        .contains_key(&(trait_name.to_string(), ty.to_string()))
    };
    if implemented(name) {
      return Some(format!(
        "`{shown}` implements `{own}` further down: move that before this"
      ));
    }
    let params = if rhs.is_some() { "self, other" } else { "self" };
    Some(format!(
      "to use this operator on `{shown}`, implement `{own}`: `impl {own} for {shown} {{ f {method}({params}) = ... }}`"
    ))
  }
}

/// The type of a value that's one of `results`, or `None` if one of them is a mistake. One that
/// isn't known makes it unknown.
fn all_of(results: Vec<Option<Ty>>) -> Option<Ty> {
  if results.iter().any(|t| matches!(t, Some(Ty::Error))) {
    return None;
  }
  let known: Option<Vec<Ty>> = results.into_iter().collect();
  Some(match known {
    Some(tys) if !tys.iter().any(|t| matches!(t, Ty::Generic)) => Ty::union(tys),
    _ => Ty::Generic,
  })
}
