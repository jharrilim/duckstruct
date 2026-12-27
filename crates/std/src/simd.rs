//! Standard library `simd` module (`use simd::{ f32x8 }`): a few numbers that a processor works with at once
//! (see docs/design/simd.md). Native only.
//!
//! Each type is an `opaque struct` that the compiler knows by its name (`tycheck::vectors`): the checker lets
//! operators take two of one, and the LLVM backend keeps it as one of LLVM's vectors (`llvm/vectors.rs`). What's
//! in it here, an array, is what it is to whoever reads this, and is never made.
//!
//! What one has besides operators are leaves (`tycheck::vectors::LEAVES`). Those that make one are named after its type,
//! `__f32x8_load`, and the rest are for all of them: `__simd_sum`. What each gives depends on what it's given, which a
//! signature here can't say, so the checker does (`TyCheck::vector_leaf_ty`).
//!
//! All of it is written once, by `vectors!` below, for each type. A mask, which is what comparing gives, is one answer
//! for each number, whatever type those are: so there's one for each count.

use tycheck::typed_hir::{NumTy, Ty};

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

/// What only some types have, by what their numbers are.
macro_rules! only {
  (float $v:literal) => {
    concat!(
      "  // Each times the one in its place in `by`, plus the one in `plus`: rounded once by a processor that can.\n",
      "  f mul_add(self, by: ", $v, ", plus: ", $v, "): ", $v, " = __simd_mul_add(self, by, plus)\n\n",
      "  // Each without its sign.\n",
      "  f abs(self): ", $v, " = __simd_abs(self)\n\n",
      "  // The square root of each.\n",
      "  f sqrt(self): ", $v, " = __simd_sqrt(self)\n\n",
    )
  };
  (signed $v:literal) => {
    concat!(
      "  // Each without its sign. Stops the program where one doesn't fit.\n",
      "  f abs(self): ", $v, " = __simd_abs(self)\n\n",
      only!(unsigned $v),
    )
  };
  (unsigned $v:literal) => {
    concat!(
      "  // What `+` gives, but goes round to the type's other end where that doesn't fit.\n",
      "  f wrapping_add(self, other: ", $v, "): ", $v, " = __simd_wrapping_add(self, other)\n\n",
      "  // What `-` gives, but goes round where that doesn't fit.\n",
      "  f wrapping_sub(self, other: ", $v, "): ", $v, " = __simd_wrapping_sub(self, other)\n\n",
      "  // What `*` gives, but goes round where that doesn't fit.\n",
      "  f wrapping_mul(self, other: ", $v, "): ", $v, " = __simd_wrapping_mul(self, other)\n\n",
    )
  };
  (small_signed $v:literal) => { concat!(only!(signed $v), only!(small $v)) };
  (small_unsigned $v:literal) => { concat!(only!(unsigned $v), only!(small $v)) };
  (small $v:literal) => {
    concat!(
      "  // What `+` gives, or the end of the type that it goes past.\n",
      "  f saturating_add(self, other: ", $v, "): ", $v, " = __simd_saturating_add(self, other)\n\n",
      "  // What `-` gives, or the end of the type that it goes past.\n",
      "  f saturating_sub(self, other: ", $v, "): ", $v, " = __simd_saturating_sub(self, other)\n\n",
    )
  };
}

/// What only some lengths of some types have: the products of `u8`s with `i8`s, or of `i16`s, added up as `i32`s, and looking
/// numbers up in a table of 16.
macro_rules! products {
  (_) => {
    ""
  };
  (dot4 $other:literal $sums:literal) => {
    concat!(
      "  // The products of each four numbers with the four in their place in `other`, added up. They always fit.\n",
      "  f dot4(self, other: ", $other, "): ", $sums, " = __simd_dot4(self, other)\n\n",
    )
  };
  (dot2 $other:literal $sums:literal) => {
    concat!(
      "  // The products of each two numbers with the two in their place in `other`, added up. Stops the program where that\n",
      "  // doesn't fit, which is only where all four are -32768.\n",
      "  f dot2(self, other: ", $other, "): ", $sums, " = __simd_dot2(self, other)\n\n",
    )
  };
  (lookup) => {
    concat!(
      "  // The number at each of `places`, a vector of 16, 32 or 64 `u8`s, and as many of them. Stops the program where a\n",
      "  // place is over 15.\n",
      "  f lookup(self, places) = __simd_lookup(self, places)\n\n",
    )
  };
}

/// `load` and `store`, which for `u8`s take `bytes` too. A parameter of either type would be given as a value that's one
/// or the other, so it has none, and the checker says what goes there (`TyCheck::vector_param`).
macro_rules! memory {
  ($v:literal "u8" $count:literal) => {
    concat!(
      "  // The ",
      $count,
      " numbers of `xs` from index `at`. Stops the program if it doesn't have them all.\n",
      "  f load(xs, at: i32): ",
      $v,
      " = __",
      $v,
      "_load(xs, at)\n\n",
      "  // `xs` with these in place of its ",
      $count,
      " numbers from index `at`. Stops the program if it doesn't have them all.\n",
      "  f store(self, xs, at: i32) = __simd_store(self, xs, at)\n\n",
    )
  };
  ($v:literal $num:literal $count:literal) => {
    concat!(
      "  // The ",
      $count,
      " numbers of `xs` from index `at`. Stops the program if it doesn't have them all.\n",
      "  f load(xs: [",
      $num,
      "], at: i32): ",
      $v,
      " = __",
      $v,
      "_load(xs, at)\n\n",
      "  // `xs` with these in place of its ",
      $count,
      " numbers from index `at`. Stops the program if it doesn't have them all.\n",
      "  f store(self, xs: [",
      $num,
      "], at: i32): [",
      $num,
      "] = __simd_store(self, xs, at)\n\n",
    )
  };
}

/// What takes one to the type with half as many, if there is one.
macro_rules! halved {
  (_) => {
    ""
  };
  ($half:literal) => {
    concat!(
      "  // The first half of them.\n",
      "  f low(self): ",
      $half,
      " = __simd_low(self)\n\n",
      "  // The second half of them.\n",
      "  f high(self): ",
      $half,
      " = __simd_high(self)\n\n",
    )
  };
}

/// What takes two to the type with twice as many, if there is one.
macro_rules! doubled {
  (_ $v:literal) => {
    ""
  };
  ($double:literal $v:literal) => {
    concat!(
      "  // These, and then those of `high`.\n",
      "  f join(self, high: ",
      $v,
      "): ",
      $double,
      " = __simd_join(self, high)\n\n",
      "  // The first of these, the first of `other`, the second of these, and so on.\n",
      "  f interleave(self, other: ",
      $v,
      "): ",
      $double,
      " = __simd_interleave(self, other)\n\n",
    )
  };
}

/// `simd`'s source and leaves, for these types: each with what its numbers are, how many, which kind of number
/// (`only!`), the type of what comparing two gives, and those with half and twice as many numbers, or `_`. And for these
/// masks. After those may be what only that one has (`products!`). (What's in quotes is what `concat!` joins.)
macro_rules! vectors {
  (
    $($v:literal of $num:tt ($ty:ident) $count:literal, $kind:ident, $mask:literal, $half:tt, $double:tt $(, $products:tt)*;)*
    masks: $($m:literal of $answers:literal;)*
  ) => {
    const SOURCE: &str = concat!($(
      "// ", $count, " `", $num, "`s that are worked on at once.\n",
      "pub opaque struct ", $v, " { numbers: [", $num, "] }\n\n",
      "impl ", $v, " {\n",
      "  // `x`, ", $count, " times.\n",
      "  f splat(x: ", $num, "): ", $v, " = __", $v, "_splat(x)\n\n",
      "  // The ", $count, " numbers of `xs`. Stops the program if it has fewer or more.\n",
      "  f of(xs: [", $num, "]): ", $v, " = __", $v, "_of(xs)\n\n",
      memory!($v $num $count),
      "  // An array of them.\n",
      "  f to_array(self): [", $num, "] = __simd_to_array(self)\n\n",
      "  // The number at index `i`, from 0. Stops the program if there's none.\n",
      "  f at(self, i: i32): ", $num, " = __simd_at(self, i)\n\n",
      "  // The smaller of each two, or `nan` if one is.\n",
      "  f min(self, other: ", $v, "): ", $v, " = __simd_min(self, other)\n\n",
      "  // The larger of each two, or `nan` if one is.\n",
      "  f max(self, other: ", $v, "): ", $v, " = __simd_max(self, other)\n\n",
      only!($kind $v),
      "  // Whether each is less than the one in its place in `other`.\n",
      "  f less(self, other: ", $v, "): ", $mask, " = __simd_less(self, other)\n\n",
      "  // Whether each is less than the one in its place in `other`, or the same.\n",
      "  f at_most(self, other: ", $v, "): ", $mask, " = __simd_at_most(self, other)\n\n",
      "  // Whether each is the same as the one in its place in `other`.\n",
      "  f same(self, other: ", $v, "): ", $mask, " = __simd_same(self, other)\n\n",
      halved!($half),
      doubled!($double $v),
      $(products! $products,)*
      "  // The numbers at these places, `", $count, "` of them, which have to be known when the program's compiled.\n",
      "  f swizzle(self, places: [i32]): ", $v, " = __simd_swizzle(self, places)\n\n",
      "  // The smallest of them, or `nan` if one is.\n",
      "  f min_lane(self): ", $num, " = __simd_min_lane(self)\n\n",
      "  // The largest of them, or `nan` if one is.\n",
      "  f max_lane(self): ", $num, " = __simd_max_lane(self)\n\n",
      "  // All of them added up. Floats are each of the first half and the one as far into the second, and so on with those\n",
      "  // sums. Integers stop the program where the sum doesn't fit.\n",
      "  f sum(self): ", $num, " = __simd_sum(self)\n",
      "}\n\n",
    )* $(
      "// ", $answers, " answers, `true` or `false`: what comparing the numbers of two vectors gives.\n",
      "pub opaque struct ", $m, " { answers: [boolean] }\n\n",
      "impl ", $m, " {\n",
      "  // The answer at index `i`, from 0. Stops the program if there's none.\n",
      "  f at(self, i: i32): boolean = __simd_at(self, i)\n\n",
      "  // Whether any is `true`.\n",
      "  f any(self): boolean = __simd_any(self)\n\n",
      "  // Whether all are.\n",
      "  f all(self): boolean = __simd_all(self)\n\n",
      "  // How many are.\n",
      "  f count(self): i32 = __simd_count(self)\n\n",
      "  // The number of `a` where the answer is `true`, and that of `b` where it isn't. They're vectors of one type, with\n",
      "  // as many numbers as this has answers.\n",
      "  f choose(self, a, b) = __simd_choose(self, a, b)\n",
      "}\n\n",
    )*);

    const EXTERNALS: &[ExternalDescriptor] = &[
      $(
        leaf(concat!("__", $v, "_splat"), || function([Ty::num(NumTy::$ty)])),
        leaf(concat!("__", $v, "_load"), || function([Ty::Generic, Ty::i32()])),
        leaf(concat!("__", $v, "_of"), || function([array(NumTy::$ty)])),
      )*
      leaf("__simd_store", || function([Ty::Generic, Ty::Generic, Ty::i32()])),
      leaf("__simd_at", || function([Ty::Generic, Ty::i32()])),
      leaf("__simd_to_array", || function([Ty::Generic])),
      leaf("__simd_mul_add", || function([Ty::Generic, Ty::Generic, Ty::Generic])),
      leaf("__simd_sum", || function([Ty::Generic])),
      leaf("__simd_min", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_max", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_abs", || function([Ty::Generic])),
      leaf("__simd_sqrt", || function([Ty::Generic])),
      leaf("__simd_min_lane", || function([Ty::Generic])),
      leaf("__simd_max_lane", || function([Ty::Generic])),
      leaf("__simd_wrapping_add", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_wrapping_sub", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_wrapping_mul", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_saturating_add", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_saturating_sub", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_less", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_at_most", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_same", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_low", || function([Ty::Generic])),
      leaf("__simd_high", || function([Ty::Generic])),
      leaf("__simd_join", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_interleave", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_swizzle", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_dot4", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_dot2", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_lookup", || function([Ty::Generic, Ty::Generic])),
      leaf("__simd_any", || function([Ty::Generic])),
      leaf("__simd_all", || function([Ty::Generic])),
      leaf("__simd_count", || function([Ty::Generic])),
      leaf("__simd_choose", || function([Ty::Generic, Ty::Generic, Ty::Generic])),
    ];
  };
}

vectors! {
  "i8x16" of "i8" (I8) 16, small_signed, "mask16", _, "i8x32", (lookup);
  "i8x32" of "i8" (I8) 32, small_signed, "mask32", "i8x16", "i8x64";
  "i8x64" of "i8" (I8) 64, small_signed, "mask64", "i8x32", _;
  "i16x8" of "i16" (I16) 8, small_signed, "mask8", _, "i16x16", (dot2 "i16x8" "i32x4");
  "i16x16" of "i16" (I16) 16, small_signed, "mask16", "i16x8", "i16x32", (dot2 "i16x16" "i32x8");
  "i16x32" of "i16" (I16) 32, small_signed, "mask32", "i16x16", _, (dot2 "i16x32" "i32x16");
  "i32x4" of "i32" (I32) 4, signed, "mask4", _, "i32x8";
  "i32x8" of "i32" (I32) 8, signed, "mask8", "i32x4", "i32x16";
  "i32x16" of "i32" (I32) 16, signed, "mask16", "i32x8", _;
  "i64x2" of "i64" (I64) 2, signed, "mask2", _, "i64x4";
  "i64x4" of "i64" (I64) 4, signed, "mask4", "i64x2", "i64x8";
  "i64x8" of "i64" (I64) 8, signed, "mask8", "i64x4", _;
  "u8x16" of "u8" (U8) 16, small_unsigned, "mask16", _, "u8x32", (dot4 "i8x16" "i32x4"), (lookup);
  "u8x32" of "u8" (U8) 32, small_unsigned, "mask32", "u8x16", "u8x64", (dot4 "i8x32" "i32x8");
  "u8x64" of "u8" (U8) 64, small_unsigned, "mask64", "u8x32", _, (dot4 "i8x64" "i32x16");
  "u16x8" of "u16" (U16) 8, small_unsigned, "mask8", _, "u16x16";
  "u16x16" of "u16" (U16) 16, small_unsigned, "mask16", "u16x8", "u16x32";
  "u16x32" of "u16" (U16) 32, small_unsigned, "mask32", "u16x16", _;
  "u32x4" of "u32" (U32) 4, unsigned, "mask4", _, "u32x8";
  "u32x8" of "u32" (U32) 8, unsigned, "mask8", "u32x4", "u32x16";
  "u32x16" of "u32" (U32) 16, unsigned, "mask16", "u32x8", _;
  "u64x2" of "u64" (U64) 2, unsigned, "mask2", _, "u64x4";
  "u64x4" of "u64" (U64) 4, unsigned, "mask4", "u64x2", "u64x8";
  "u64x8" of "u64" (U64) 8, unsigned, "mask8", "u64x4", _;
  "f32x4" of "f32" (F32) 4, float, "mask4", _, "f32x8";
  "f32x8" of "f32" (F32) 8, float, "mask8", "f32x4", "f32x16";
  "f32x16" of "f32" (F32) 16, float, "mask16", "f32x8", _;
  "f64x2" of "f64" (F64) 2, float, "mask2", _, "f64x4";
  "f64x4" of "f64" (F64) 4, float, "mask4", "f64x2", "f64x8";
  "f64x8" of "f64" (F64) 8, float, "mask8", "f64x4", _;

  masks:
  "mask2" of 2;
  "mask4" of 4;
  "mask8" of 8;
  "mask16" of 16;
  "mask32" of 32;
  "mask64" of 64;
}

const fn leaf(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::LLVM,
    signature,
  }
}

/// A leaf's type. What it gives isn't said here (`TyCheck::vector_leaf_ty`).
fn function<const N: usize>(params: [Ty; N]) -> Ty {
  Ty::Function {
    params: params.into(),
    ret: Some(Box::new(Ty::Generic)),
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
  use tycheck::vectors::{
    is_vector_method, mask_type, vector_leaf, vector_name, vector_type, LEAVES,
  };

  /// What a type's name says is what `vectors!` was told of it, and it has the methods for what its numbers are.
  #[test]
  fn each_type_is_what_its_name_says() {
    let (mut vectors, mut masks) = (0, 0);
    for item in SOURCE.split("pub opaque struct ").skip(1) {
      let (name, rest) = item.split_once(' ').expect("a name");
      let has = |f: &str| rest.contains(&format!("\n  f {f}("));
      let linked = format!("simd/{name}");
      if let Some(count) = mask_type(&linked) {
        masks += 1;
        assert!(rest.starts_with("{ answers: [boolean] }"));
        assert!(SOURCE.contains(&format!("// {count} answers, ")));
        assert!(!has("sum") && has("choose"));
        continue;
      }
      vectors += 1;
      let (num, count) = vector_type(&linked).unwrap_or_else(|| panic!("{name}"));
      let bits = num.bits() * count;
      assert_eq!(vector_name((num, count)), name);
      assert!([128, 256, 512].contains(&bits), "{name}");
      assert!(rest.starts_with(&format!("{{ numbers: [{}] }}", num.name())));
      assert!(SOURCE.contains(&format!("// {count} `{}`s that are", num.name())));
      let leaves = EXTERNALS.iter().filter_map(|e| vector_leaf(e.name));
      let own = leaves.filter(|(of, _)| *of == Some((num, count)));
      let ops: Vec<&str> = own.map(|(_, op)| op).collect();
      assert_eq!(ops, ["splat", "load", "of"], "{name}");
      assert!(rest.contains(&format!(" less(self, other: {name}): mask{count} = ")));
      assert_eq!(has("low"), bits > 128, "{name}");
      assert_eq!(has("join"), bits < 512, "{name}");
      assert_eq!(has("interleave"), bits < 512, "{name}");
      assert_eq!(has("dot4"), num == NumTy::U8, "{name}");
      assert_eq!(has("dot2"), num == NumTy::I16, "{name}");
      let bytes = num.is_int() && num.bits() == 8;
      assert_eq!(has("lookup"), bytes && count == 16, "{name}");
      if let Some(line) = rest.lines().find(|l| l.contains(" f dot")) {
        let other = if bytes { "i8" } else { "i16" };
        let sums = vector_name((NumTy::I32, bits / 32));
        assert!(line.contains(&format!("(self, other: {other}x{count}): {sums} = ")), "{line}");
      }
      if bits < 512 {
        let double = vector_name((num, count * 2));
        assert!(rest.contains(&format!(" join(self, high: {name}): {double} = ")));
        assert!(SOURCE.contains(&format!(" low(self): {name} = ")));
      }
      assert_eq!(has("sqrt"), num.is_float(), "{name}");
      assert_eq!(has("mul_add"), num.is_float(), "{name}");
      assert_eq!(has("abs"), num.is_signed() || num.is_float(), "{name}");
      assert_eq!(has("wrapping_mul"), num.is_int(), "{name}");
      let small = num.is_int() && num.bits() < 32;
      assert_eq!(has("saturating_add"), small, "{name}");
      // (`bytes` too, for `u8`s: the checker says so, as `memory!` has it.)
      let typed = rest.contains(&format!(" load(xs: [{}], at: i32)", num.name()));
      assert_eq!(typed, num != NumTy::U8, "{name}");
      assert_eq!(rest.contains(" load(xs, at: i32)"), !typed, "{name}");
    }
    assert_eq!((vectors, masks), (30, 6));
    assert_eq!(EXTERNALS.len(), 30 * 3 + LEAVES.len());
  }

  /// Those that the checker takes to be a vector's methods are, and each is a leaf that takes as many.
  #[test]
  fn each_method_is_a_leaf() {
    for line in SOURCE.lines().filter_map(|l| l.strip_prefix("  f ")) {
      let (name, params) = line.split_once('(').expect("a function");
      assert_eq!(is_vector_method(name), params.starts_with("self"), "{name}");
    }
    for (name, takes) in LEAVES {
      let leaf = EXTERNALS
        .iter()
        .find(|e| e.name == format!("__simd_{name}"));
      let Ty::Function { params, .. } = (leaf.expect(name).signature)() else {
        panic!("{name}");
      };
      assert_eq!(params.len(), takes, "{name}");
      assert!(SOURCE.contains(&format!(" = __simd_{name}(self")), "{name}");
    }
  }
}
