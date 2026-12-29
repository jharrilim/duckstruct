//! `__order`, the positions of an array's elements in order (floats, integers, strings or bytes), and
//! `__sorted` of numbers, themselves in order. The sorts are in C, `sort.c`, which a program that
//! uses one is linked with.

use inkwell::builder::Builder;
use inkwell::types::BasicMetadataTypeEnum;
use inkwell::values::{
  BasicMetadataValueEnum, BasicValueEnum, FunctionValue, IntValue, PointerValue, ValueKind,
};

use super::rc::Rc;
use super::string_methods::e;
use super::Kind;

/// The C source, compiled and linked into each program that sorts.
pub const RUNTIME_C: &str = include_str!("sort.c");

const NUMBERS: &str = "ds_sort_numbers";
const INTEGERS: &str = "ds_sort_integers";
const TEXTS: &str = "ds_sort_texts";
const SORTED_INTEGERS: &str = "ds_sorted_integers";
const SORTED_FLOATS: &str = "ds_sorted_floats";

/// Its functions: a program that uses one needs it.
pub(crate) const FUNCTIONS: [&str; 5] = [NUMBERS, INTEGERS, TEXTS, SORTED_INTEGERS, SORTED_FLOATS];

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_order_<kind>(xs, descending)`: a new array of the positions of the elements of
  /// `xs`, which are all of kind `elem` (an `f64`, an integer, a string or bytes), in order.
  pub(crate) fn array_order(&self, elem: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (name, sort, which) = match elem {
      Kind::Number => ("ds_order_numbers".to_string(), NUMBERS, vec![]),
      Kind::Num(t) if t.is_int() => (
        format!("ds_order_{}", t),
        INTEGERS,
        vec![t.bits(), t.is_signed() as u32],
      ),
      // Bytes are laid out as strings are, and in the same order.
      Kind::Str | Kind::Bytes => ("ds_order_texts".to_string(), TEXTS, vec![]),
      other => return Err(format!("MIR: an order for {}", other)),
    };
    // Positions are numbers, as wide as the pointers `new_array` makes room for.
    self.sort_fn(&name, sort, &which, |rc, b, n| rc.new_array(b, n))
  }

  /// `ds_sorted_<kind>(xs, descending)`: a new array of the elements of `xs`, which are all
  /// numbers of kind `elem`, in order.
  pub(crate) fn array_sorted(&self, elem: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (name, sort, which) = match elem {
      Kind::Number => ("ds_sorted_numbers".to_string(), SORTED_FLOATS, vec![64]),
      Kind::Num(t) if t.is_int() => (
        format!("ds_sorted_{}", t),
        SORTED_INTEGERS,
        vec![t.bits(), t.is_signed() as u32],
      ),
      Kind::Num(t) => (format!("ds_sorted_{}", t), SORTED_FLOATS, vec![t.bits()]),
      other => return Err(format!("MIR: sorting {}", other)),
    };
    let reserve = self.reserve(Kind::Array(self.generator.intern_array(Some(elem))))?;
    self.sort_fn(&name, sort, &which, |_, b, n| {
      let made = match e(b.build_call(reserve, &[n.into()], "made"))?.try_as_basic_value() {
        ValueKind::Basic(v) => v.into_struct_value(),
        _ => return Err("reserve returned no value".to_string()),
      };
      Ok(super::array::array_parts(b, made)?.0)
    })
  }

  /// `name(xs, descending)`: a new array, which `make` gives the room for, as long as `xs`,
  /// written by the C function `sort`, told `which` elements they are.
  fn sort_fn(
    &self,
    name: &str,
    sort: &'static str,
    which: &[u32],
    make: impl Fn(&Self, &Builder<'ctx>, IntValue<'ctx>) -> Result<PointerValue<'ctx>, String>,
  ) -> Result<FunctionValue<'ctx>, String> {
    let array_t = super::array::array_type(self.context);
    let (ptr, i32_t, i64_t, bool_t) = (
      self.ptr_t(),
      self.context.i32_type(),
      self.context.i64_type(),
      self.context.bool_type(),
    );
    self.str_fn(
      name,
      array_t.into(),
      &[array_t.into(), bool_t.into()],
      |rc, b, f| {
        let xs = f.get_nth_param(0).expect("an array").into_struct_value();
        let descending: BasicValueEnum<'ctx> = f.get_nth_param(1).expect("which way");
        let (data, n) = super::array::array_parts(b, xs)?;
        let out = make(rc, b, n)?;
        let (mut params, mut args) = (vec![ptr.into()], vec![data.into()]);
        for n in which {
          params.push(i32_t.into());
          args.push(i32_t.const_int(*n as u64, false).into());
        }
        let rest: [BasicMetadataTypeEnum; 3] = [i64_t.into(), bool_t.into(), ptr.into()];
        params.extend(rest);
        let rest: [BasicMetadataValueEnum; 3] = [n.into(), descending.into(), out.into()];
        args.extend(rest);
        let sort = rc.libc(sort, rc.context.void_type().fn_type(&params, false));
        e(b.build_call(sort, &args, ""))?;
        let sorted = rc.array_value(b, out, n)?;
        e(b.build_return(Some(&sorted))).map(|_| ())
      },
    )
  }
}
