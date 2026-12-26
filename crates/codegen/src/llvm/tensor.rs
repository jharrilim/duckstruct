//! What the `tensor` module is made of (docs/design/tensors.md): `__matmul`, products of matrices, and
//! `__laid`, a copy in another shape. The work is in C, `tensor.c`, which a program that uses one is
//! linked with.

use inkwell::builder::Builder;
use inkwell::types::BasicMetadataTypeEnum;
use inkwell::values::{BasicMetadataValueEnum, FunctionValue, IntValue, PointerValue, ValueKind};

use tycheck::typed_hir::NumTy;

use super::cpu;
use super::mir::Wide;
use super::rc::Rc;
use super::string_methods::e;
use super::Kind;

/// The C source, compiled and linked into each program that uses it.
pub const RUNTIME_C: &str = include_str!("tensor.c");

const MATMUL_F32: &str = "ds_matmul_f32";
const MATMUL_F64: &str = "ds_matmul_f64";
const LAID: &str = "ds_laid";

/// Its functions: a program that uses one needs it.
pub(crate) const FUNCTIONS: [&str; 3] = [MATMUL_F32, MATMUL_F64, LAID];

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_array_matmul_<kind>(a, b, at, from, count, step, rows, mid, cols)`: a new array of
  /// `count * rows * cols` numbers of kind `elem`, the products of what's at `at` in `a` with what's at
  /// `from` in `b`. None of it is checked.
  pub(crate) fn array_matmul(&self, elem: Kind) -> Result<FunctionValue<'ctx>, String> {
    let matmul = match elem.num_ty() {
      Some(NumTy::F32) => MATMUL_F32,
      Some(NumTy::F64 | NumTy::Float) => MATMUL_F64,
      _ => return Err(format!("LLVM backend: a product of matrices of {}", elem)),
    };
    let array_t = super::array::array_type(self.context);
    let (ptr, i32_t, i64_t) = (
      self.ptr_t(),
      self.context.i32_type(),
      self.context.i64_type(),
    );
    let mut params: Vec<BasicMetadataTypeEnum> = vec![array_t.into(); 2];
    params.extend(vec![BasicMetadataTypeEnum::from(i64_t); 7]);
    let name = format!("ds_array_matmul_{}", self.generator.code(elem));
    self.str_fn(&name, array_t.into(), &params, |rc, b, f| {
      let array = |i| f.get_nth_param(i).expect("an array").into_struct_value();
      let int = |i| f.get_nth_param(i).expect("an int").into_int_value();
      let (count, rows, cols) = (int(4), int(6), int(8));
      let n = e(b.build_int_mul(count, rows, ""))?;
      let n = e(b.build_int_mul(n, cols, "n"))?;
      let out = rc.room_for(b, elem, n)?;
      let mut wide = i32_t.const_zero();
      if cpu::MAY_HAVE_WIDE {
        for w in [Wide::W256, Wide::W512] {
          let has = cpu::has_wide(rc.context, rc.module, b, w)?;
          let has = e(b.build_int_z_extend(has, i32_t, ""))?;
          wide = e(b.build_int_add(wide, has, "wide"))?;
        }
      }
      let mut args: Vec<BasicMetadataValueEnum> = vec![
        wide.into(),
        rc.part(b, elem, array(0), int(2))?.into(),
        rc.part(b, elem, array(1), int(3))?.into(),
        out.into(),
      ];
      args.extend((4..9).map(|i| BasicMetadataValueEnum::from(int(i))));
      let mut params: Vec<BasicMetadataTypeEnum> =
        vec![i32_t.into(), ptr.into(), ptr.into(), ptr.into()];
      params.extend(vec![BasicMetadataTypeEnum::from(i64_t); 5]);
      let matmul = rc.libc(matmul, rc.context.void_type().fn_type(&params, false));
      e(b.build_call(matmul, &args, ""))?;
      let product = rc.array_value(b, out, n)?;
      e(b.build_return(Some(&product))).map(|_| ())
    })
  }

  /// `ds_array_laid_<kind>(xs, at, count, sizes, steps)`: a new array of `count` of the numbers of `xs`,
  /// of kind `elem`: those from `at`, in a tensor of `sizes` (`i32`s, whose product `count` is), that are
  /// `steps` apart in each dimension. None of it is checked.
  pub(crate) fn array_laid(&self, elem: Kind) -> Result<FunctionValue<'ctx>, String> {
    let size = match elem.num_ty().map(|t| t.bits()) {
      Some(bits @ (8 | 16 | 32 | 64)) => bits / 8,
      _ => return Err(format!("LLVM backend: a tensor of {}", elem)),
    };
    let array_t = super::array::array_type(self.context);
    let (ptr, i32_t, i64_t) = (
      self.ptr_t(),
      self.context.i32_type(),
      self.context.i64_type(),
    );
    let params = [
      array_t.into(),
      i64_t.into(),
      i64_t.into(),
      array_t.into(),
      array_t.into(),
    ];
    let name = format!("ds_array_laid_{}", self.generator.code(elem));
    self.str_fn(&name, array_t.into(), &params, |rc, b, f| {
      let array = |i| f.get_nth_param(i).expect("an array").into_struct_value();
      let int = |i| f.get_nth_param(i).expect("an int").into_int_value();
      let n = int(2);
      let out = rc.room_for(b, elem, n)?;
      let (copy, done) = (
        rc.context.append_basic_block(f, "copy"),
        rc.context.append_basic_block(f, "done"),
      );
      let some = e(b.build_int_compare(inkwell::IntPredicate::NE, n, i64_t.const_zero(), "some"))?;
      e(b.build_conditional_branch(some, copy, done))?;
      b.position_at_end(copy);
      let (sizes, dims) = super::array::array_parts(b, array(3))?;
      let (steps, _) = super::array::array_parts(b, array(4))?;
      let args = [
        i32_t.const_int(size as u64, false).into(),
        rc.part(b, elem, array(0), int(1))?.into(),
        out.into(),
        sizes.into(),
        steps.into(),
        dims.into(),
      ];
      let params = [
        i32_t.into(),
        ptr.into(),
        ptr.into(),
        ptr.into(),
        ptr.into(),
        i64_t.into(),
      ];
      let laid = rc.libc(LAID, rc.context.void_type().fn_type(&params, false));
      e(b.build_call(laid, &args, ""))?;
      e(b.build_unconditional_branch(done))?;
      b.position_at_end(done);
      let laid = rc.array_value(b, out, n)?;
      e(b.build_return(Some(&laid))).map(|_| ())
    })
  }

  /// The numbers of a new array of `n` of kind `elem`, which aren't set.
  fn room_for(
    &self,
    b: &Builder<'ctx>,
    elem: Kind,
    n: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let reserve = self.reserve(Kind::Array(self.generator.intern_array(Some(elem))))?;
    match e(b.build_call(reserve, &[n.into()], "made"))?.try_as_basic_value() {
      ValueKind::Basic(v) => Ok(super::array::array_parts(b, v.into_struct_value())?.0),
      _ => Err("reserve returned no value".to_string()),
    }
  }

  /// Where the element at `at` of an array of `elem`s is.
  fn part(
    &self,
    b: &Builder<'ctx>,
    elem: Kind,
    xs: inkwell::values::StructValue<'ctx>,
    at: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let (data, _) = super::array::array_parts(b, xs)?;
    let ty = self.generator.kind_type(elem, self.context);
    unsafe { e(b.build_gep(ty, data, &[at], "part")) }
  }
}
