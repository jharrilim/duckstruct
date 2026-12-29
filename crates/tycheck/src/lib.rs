pub mod diagnostics;
mod english;
pub mod inference;
pub mod primitive_methods;
mod purity;
pub mod scope;
pub mod typed_db;
pub mod typed_hir;
pub mod vectors;

pub use data_structures::FxIndexMap;
pub use hir::{asserts, own_name};
pub mod places;
pub use inference::function_values::ImplMethod;
pub use inference::hosts::ATTEMPT;
pub use inference::maps::IMPL_KEY as MAP_IMPL_KEY;
pub use inference::{ComparedStructs, TyCheck};
pub use primitive_methods::{PrimitiveMethodDescriptor, PrimitiveReceiverKind};

/// The `bench` module's leaf, which gives what it's given with nothing known about it.
pub const BENCH_HIDDEN: &str = "__bench_hidden";

/// What adds a benchmark whose body is written there: `bench "name" { ... }`, and `bench::case`.
const BENCH_CASES: [&str; 2] = ["bench/__case", "bench/case"];

#[cfg(test)]
mod tests {
  use crate::typed_hir::{Num, NumTy, Ty};
  use crate::TyCheck;

  /// Type-checks `source` and returns the type of the top-level `let` named `name`.
  fn let_ty(source: &str, name: &str) -> Ty {
    let parse = parser::parse(source);
    assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
    let root = ast::Root::cast(parse.syntax()).expect("root");
    let mut tycheck = TyCheck::new(hir::lower(root));
    tycheck.infer();
    tycheck
      .ty_db
      .definition_expr(name)
      .unwrap_or_else(|| panic!("no definition named {}", name))
      .ty()
  }

  #[test]
  fn decimal_literal_folds_to_its_value() {
    assert_eq!(let_ty("let a = 0.5", "a"), Ty::float(0.5));
    assert_eq!(let_ty("let a = 12.75", "a"), Ty::float(12.75));
    assert_eq!(let_ty("let a = 3.0", "a"), Ty::float(3.0));
    assert_eq!(let_ty("let a = 3", "a"), Ty::int(3));
    assert_eq!(let_ty("let a = 7 / 2", "a"), Ty::int(3));
    assert_eq!(let_ty("let a = 7 / 2.0", "a"), Ty::float(3.5));
    assert_eq!(
      let_ty("let a = 255u8", "a"),
      Ty::num_value(NumTy::U8, Num::Int(255))
    );
    assert_eq!(
      let_ty("let a = 2.5f32 * 2", "a"),
      Ty::num_value(NumTy::F32, Num::Float(5.0))
    );
    assert_eq!(
      let_ty("let a = 300 as u8", "a"),
      Ty::num_value(NumTy::U8, Num::Int(44))
    );
    assert_eq!(
      let_ty("let a = -128i8", "a"),
      Ty::num_value(NumTy::I8, Num::Int(-128))
    );
    assert_eq!(let_ty("let a: f64 = 1", "a"), Ty::f64_value(1.0));
  }

  #[test]
  fn decimal_addition_uses_f64_arithmetic() {
    assert_eq!(
      let_ty("let a = 0.1 + 0.2", "a"),
      Ty::float(0.30000000000000004)
    );
  }

  #[test]
  fn top_level_redefinition_sees_what_is_defined_before_it() {
    let source = "let a = 1\nlet n = 2\nlet a = n + a";
    assert_eq!(let_ty(source, "a"), Ty::int(3));
  }

  #[test]
  fn top_level_redefinition_of_a_struct_value_sees_what_is_defined_before_it() {
    let source = "struct S { n: number }\nlet a = 1\nlet n = 2\nlet a = S { n: n }";
    assert!(matches!(let_ty(source, "a"), Ty::Instance(name, _, _) if name == "S"));
  }
}
