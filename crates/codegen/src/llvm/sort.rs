//! `__order`, the positions of an array's elements in order: floats, integers, or strings. The sort
//! is in C, `sort.c`, which a program that uses it is linked with.

use inkwell::types::BasicMetadataTypeEnum;
use inkwell::values::{BasicMetadataValueEnum, BasicValueEnum, FunctionValue};

use super::rc::Rc;
use super::string_methods::e;
use super::Kind;

/// The C source, compiled and linked into each program that sorts.
pub const RUNTIME_C: &str = include_str!("sort.c");

const NUMBERS: &str = "ds_sort_numbers";
const INTEGERS: &str = "ds_sort_integers";
const TEXTS: &str = "ds_sort_texts";

/// Its functions: a program that uses one needs it.
pub(crate) const FUNCTIONS: [&str; 3] = [NUMBERS, INTEGERS, TEXTS];

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_order_<kind>(xs, descending)`: a new array of the positions of the elements of
  /// `xs`, which are all of kind `elem` (an `f64`, an integer or a string), in order.
  pub(crate) fn array_order(&self, elem: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (name, sort) = match elem {
      Kind::Number => ("ds_order_numbers".to_string(), NUMBERS),
      Kind::Num(t) if t.is_int() => (format!("ds_order_{}", t), INTEGERS),
      Kind::Str => ("ds_order_texts".to_string(), TEXTS),
      other => return Err(format!("MIR: an order for {}", other)),
    };
    let array_t = super::array::array_type(self.context);
    let (ptr, i32_t, i64_t, bool_t) = (
      self.ptr_t(),
      self.context.i32_type(),
      self.context.i64_type(),
      self.context.bool_type(),
    );
    self.str_fn(
      &name,
      array_t.into(),
      &[array_t.into(), bool_t.into()],
      |rc, b, f| {
        let xs = f.get_nth_param(0).expect("an array").into_struct_value();
        let descending: BasicValueEnum<'ctx> = f.get_nth_param(1).expect("which way");
        let (data, n) = super::array::array_parts(b, xs)?;
        // Positions are numbers, as wide as the pointers it makes room for.
        let out = rc.new_array(b, n)?;
        let (mut params, mut args) = (vec![ptr.into()], vec![data.into()]);
        // Which integers they are.
        if let Kind::Num(t) = elem {
          for n in [t.bits(), t.is_signed() as u32] {
            params.push(i32_t.into());
            args.push(i32_t.const_int(n as u64, false).into());
          }
        }
        let rest: [BasicMetadataTypeEnum; 3] = [i64_t.into(), bool_t.into(), ptr.into()];
        params.extend(rest);
        let rest: [BasicMetadataValueEnum; 3] = [n.into(), descending.into(), out.into()];
        args.extend(rest);
        let sort = rc.libc(sort, rc.context.void_type().fn_type(&params, false));
        e(b.build_call(sort, &args, ""))?;
        let order = rc.array_value(b, out, n)?;
        e(b.build_return(Some(&order))).map(|_| ())
      },
    )
  }
}
