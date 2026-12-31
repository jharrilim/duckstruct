//! Declarative descriptions of built-in methods on primitive types (e.g. array `length`).
//! `duckstruct-std` supplies a `&'static [PrimitiveMethodDescriptor]` slice; the compiler
//! passes it into `TyCheck::infer_with_modules`. Each descriptor carries:
//!
//! * `signature`: maps a receiver `Ty` to the method's `Ty::Function { params, ret }`. Used
//!   for arity / parameter-constraint checks regardless of constness.
//! * `evaluate`: optional partial evaluator. When the receiver / arg `Ty`s carry concrete
//!   values, the evaluator returns the constant result `Ty` so callers like `let a = xs.length()`
//!   resolve to `Ty::number_value(3.0)`. Returning `None` falls back to `signature`'s `ret`.
//!
//! What each method *is* lives in `duckstruct-std`; each backend implements them by name
//! (`codegen::js::builtins`, and the LLVM lowering), and a test checks every method in the
//! table has both. This crate only defines the contract.

use crate::typed_hir::{NumTy, Ty};

/// Which surface type exposes the method (extend as new primitives gain methods).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PrimitiveReceiverKind {
  Array,
  String,
  Bytes,
  Map,
  Channel,
}

/// What a built-in of bytes named `method` reads many of, and whether the most significant byte of
/// each is first: `f32`s and `false` for `__f32s_le`, `u8`s for `__u8s`. `None` for the other
/// built-ins.
pub fn numbers_read_by(method: &str) -> Option<(NumTy, bool)> {
  let (name, big) = ordered(method)?;
  Some((NumTy::from_name(name.strip_suffix('s')?)?, big))
}

/// The same for one that reads a single number: `u32` and `true` for `__u32_be`.
pub fn number_read_by(method: &str) -> Option<(NumTy, bool)> {
  let (name, big) = ordered(method)?;
  Some((NumTy::from_name(name)?, big))
}

/// `u32s` and `true` for `__u32s_be`.
fn ordered(method: &str) -> Option<(&str, bool)> {
  let name = method.strip_prefix("__")?;
  Some(match name.strip_suffix("_be") {
    Some(name) => (name, true),
    None => (name.strip_suffix("_le").unwrap_or(name), false),
  })
}

/// A primitive method's partial evaluator: the receiver's and arguments' types in, a
/// concrete result type out (see [`PrimitiveMethodDescriptor::evaluate`]).
pub type EvaluateFn = fn(&Ty, &[Ty]) -> Option<Ty>;

/// One built-in method on a primitive receiver. `name` and `arity` mirror the surface call
/// (`arity` is how many arguments are required: a signature's parameters after those are
/// optional).
/// (`receiver.name(arg1, ..., argN)`); the receiver is not counted as a parameter.
#[derive(Debug, Clone, Copy)]
pub struct PrimitiveMethodDescriptor {
  pub receiver: PrimitiveReceiverKind,
  pub name: &'static str,
  pub arity: usize,
  /// Function type for this method given the receiver `Ty`. Returns `None` when the
  /// receiver kind doesn't match (defensive: lookups already filter by `receiver`).
  pub signature: fn(&Ty) -> Option<Ty>,
  /// Partial evaluator; `Some(fn)` runs at type-check time when receiver/args may be
  /// constant. Returns `Some(ty)` to override the call's result with a concrete `Ty`,
  /// `None` to keep the schematic return type from `signature`.
  pub evaluate: Option<EvaluateFn>,
}
