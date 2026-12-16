//! `__order`, the positions of an array's elements in order: numbers, or strings. The sort
//! is in C, `sort.c`, which a program that uses it is linked with.

use inkwell::values::{BasicValueEnum, FunctionValue};

use super::rc::Rc;
use super::string_methods::e;
use super::Kind;

/// The C source, compiled and linked into each program that sorts.
pub const RUNTIME_C: &str = include_str!("sort.c");

const NUMBERS: &str = "ds_sort_numbers";
const TEXTS: &str = "ds_sort_texts";

/// Its functions: a program that uses one needs it.
pub(crate) const FUNCTIONS: [&str; 2] = [NUMBERS, TEXTS];

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_order_<kind>(xs, descending)`: a new array of the positions of the elements of
  /// `xs`, which are all of kind `elem`, in order.
  pub(crate) fn array_order(&self, elem: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (name, sort) = match elem {
      Kind::Number => ("ds_order_numbers", NUMBERS),
      Kind::Str => ("ds_order_texts", TEXTS),
      other => return Err(format!("MIR: an order for {}", other)),
    };
    let array_t = super::array::array_type(self.context);
    let (ptr, i64_t, bool_t) = (
      self.ptr_t(),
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
        // Positions are numbers, as wide as the pointers it makes room for.
        let out = rc.new_array(b, n)?;
        let sort = rc.libc(
          sort,
          rc.context.void_type().fn_type(
            &[ptr.into(), i64_t.into(), bool_t.into(), ptr.into()],
            false,
          ),
        );
        e(b.build_call(
          sort,
          &[data.into(), n.into(), descending.into(), out.into()],
          "",
        ))?;
        let order = rc.array_value(b, out, n)?;
        e(b.build_return(Some(&order))).map(|_| ())
      },
    )
  }
}
