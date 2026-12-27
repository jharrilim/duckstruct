//! Standard library `simd` module (`use simd::{ f32x8 }`): a few numbers that a processor works with at once
//! (see docs/design/simd.md). Native only.
//!
//! Each type is an `opaque struct` that the compiler knows by its name (`tycheck::vectors`): the checker lets
//! operators take two of one, and the LLVM backend keeps it as one of LLVM's vectors (`llvm/vectors.rs`). What's
//! in it here, an array, is what it is to whoever reads this, and is never made.
//!
//! What one has besides operators are leaves, named after the type and what they do: `__f32x8_load`. A signature here
//! can't say `f32x8`, as that's only known by its name where the module's linked in: the checker says it for the
//! leaves that give one (`TyCheck::call_by_signature`).
//!
//! All of it is written once, by `vectors!` below, for each type.

use tycheck::typed_hir::{NumTy, Ty};

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

/// `simd`'s source and leaves, for these types: each with what its numbers are and how many. (The first two in
/// quotes, as `concat!` joins what is.)
macro_rules! vectors {
  ($($name:literal of $num:literal ($ty:ident) $count:literal;)*) => {
    const SOURCE: &str = concat!($(
      "// ", $count, " `", $num, "`s that are worked on at once.\n",
      "pub opaque struct ", $name, " { numbers: [", $num, "] }\n\n",
      "impl ", $name, " {\n",
      "  // `x`, ", $count, " times.\n",
      "  f splat(x: ", $num, "): ", $name, " = __", $name, "_splat(x)\n\n",
      "  // The ", $count, " numbers of `xs` from index `at`. Stops the program if it doesn't have them all.\n",
      "  f load(xs: [", $num, "], at: i32): ", $name, " = __", $name, "_load(xs, at)\n\n",
      "  // `xs` with these in place of its ", $count, " numbers from index `at`. Stops the program if it doesn't have them all.\n",
      "  f store(self, xs: [", $num, "], at: i32): [", $num, "] = __", $name, "_store(self, xs, at)\n\n",
      "  // Each times the one in its place in `by`, plus the one in `plus`: rounded once by a processor that can.\n",
      "  f mul_add(self, by: ", $name, ", plus: ", $name, "): ", $name, " = __", $name, "_mul_add(self, by, plus)\n\n",
      "  // The number at index `i`, from 0. Stops the program if there's none.\n",
      "  f at(self, i: i32): ", $num, " = __", $name, "_at(self, i)\n\n",
      "  // All of them added up: each of the first half and the one as far into the second, and so on with those sums.\n",
      "  f sum(self): ", $num, " = __", $name, "_sum(self)\n",
      "}\n\n",
    )*);

    const EXTERNALS: &[ExternalDescriptor] = &[$(
      leaf(concat!("__", $name, "_splat"), || function([Ty::num(NumTy::$ty)], Ty::Generic)),
      leaf(concat!("__", $name, "_load"), || function([array(NumTy::$ty), Ty::i32()], Ty::Generic)),
      leaf(concat!("__", $name, "_store"), || {
        function([Ty::Generic, array(NumTy::$ty), Ty::i32()], array(NumTy::$ty))
      }),
      leaf(concat!("__", $name, "_mul_add"), || {
        function([Ty::Generic, Ty::Generic, Ty::Generic], Ty::Generic)
      }),
      leaf(concat!("__", $name, "_at"), || function([Ty::Generic, Ty::i32()], Ty::num(NumTy::$ty))),
      leaf(concat!("__", $name, "_sum"), || function([Ty::Generic], Ty::num(NumTy::$ty))),
    )*];
  };
}

vectors! {
  "f32x4" of "f32" (F32) 4;
  "f32x8" of "f32" (F32) 8;
  "f32x16" of "f32" (F32) 16;
  "f64x2" of "f64" (F64) 2;
  "f64x4" of "f64" (F64) 4;
  "f64x8" of "f64" (F64) 8;
}

const fn leaf(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::LLVM,
    signature,
  }
}

fn function<const N: usize>(params: [Ty; N], ret: Ty) -> Ty {
  Ty::Function {
    params: params.into(),
    ret: Some(Box::new(ret)),
  }
}

fn array(of: NumTy) -> Ty {
  Ty::array_of(Ty::num(of))
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "simd",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: EXTERNALS,
};

#[cfg(test)]
mod tests {
  use super::*;
  use tycheck::vectors::{is_vector_method, vector_leaf, vector_name, vector_type};

  /// What a type's name says is what `vectors!` was told of it, and what the leaves are of.
  #[test]
  fn each_type_is_what_its_name_says() {
    let declared: Vec<&str> = SOURCE
      .lines()
      .filter_map(|l| l.strip_prefix("pub opaque struct "))
      .collect();
    assert_eq!(declared.len(), 6);
    for line in declared {
      let (name, rest) = line.split_once(' ').expect("a name");
      let (num, count) = vector_type(&format!("simd/{name}")).unwrap_or_else(|| panic!("{name}"));
      assert_eq!(vector_name((num, count)), name);
      assert_eq!(rest, format!("{{ numbers: [{}] }}", num.name()));
      assert!(SOURCE.contains(&format!("// {count} `{}`s that are", num.name())));
      let leaves = EXTERNALS.iter().filter_map(|e| vector_leaf(e.name));
      let ops: Vec<&str> = leaves.filter(|(of, _)| *of == (num, count)).map(|(_, op)| op).collect();
      assert_eq!(ops, ["splat", "load", "store", "mul_add", "at", "sum"], "{name}");
    }
    assert_eq!(EXTERNALS.len(), 36);
    // Those that the checker takes to be a vector's methods are.
    for line in SOURCE.lines().filter_map(|l| l.strip_prefix("  f ")) {
      let (name, params) = line.split_once('(').expect("a function");
      assert_eq!(is_vector_method(name), params.starts_with("self"), "{name}");
    }
  }
}
