//! Lowering `simd`'s vectors (docs/design/simd.md): its leaves, and the operators on them.
//!
//! What a leaf reads or writes of an array is checked here, so the operations themselves check nothing.

use tycheck::typed_db::TypedDatabaseIdx;
use tycheck::typed_hir::{BinaryOp, NumTy};

use super::super::{FunctionBuilder, Kind, Op, Var, VectorOp};
use super::{Lowerer, Piece, Scope};

impl Lowerer<'_, '_> {
  /// `simd`'s leaf `op` of the type of `count` `num`s (`tycheck::vectors::vector_leaf`).
  pub(super) fn vector_leaf(
    &mut self,
    b: &mut FunctionBuilder,
    (num, count): (NumTy, u32),
    op: &str,
    args: &[TypedDatabaseIdx],
    scope: &Scope,
  ) -> Result<Var, String> {
    let (vector, number) = (Kind::Vector(num, count), Kind::number(num));
    let mut given = Vec::new();
    for a in args {
      let v = self.expr(b, a, scope)?;
      // (`xs[0]` of `[]`, say: the program has stopped.)
      if self.nevers.contains(&v) {
        return Ok(v);
      }
      given.push(v);
    }
    match (op, given.as_slice()) {
      ("splat", [x]) => {
        let x = self.convert_number(b, *x, number)?;
        Ok(b.emit(vector, Op::Vector(VectorOp::Splat, vec![x])))
      }
      ("load", [xs, at]) => {
        let xs = self.numbers(b, *xs, number)?;
        let i = self.room_checked(b, xs, *at, count, "read")?;
        Ok(b.emit(vector, Op::Vector(VectorOp::Load, vec![xs, i])))
      }
      ("store", [v, xs, at]) if b.kind(*v) == vector => {
        let xs = self.numbers(b, *xs, number)?;
        let i = self.room_checked(b, xs, *at, count, "write")?;
        Ok(b.emit(b.kind(xs), Op::ArraySet(xs, i, *v)))
      }
      ("at", [v, i]) if b.kind(*v) == vector => {
        let i = self.as_int(b, *i)?;
        let len = b.emit(Kind::Int, Op::Int(count.into()));
        let within = b.emit(Kind::Bool, Op::IntWithin(i, len));
        let (ok, out_of_range) = (b.block(), b.block());
        b.branch(within, (ok, vec![]), (out_of_range, vec![]));
        b.switch_to(out_of_range);
        let (n, len) = (Self::as_number(b, i), Self::as_number(b, len));
        self.fail(
          b,
          &[
            Piece::Text("index "),
            Piece::Number(n),
            Piece::Text(" is out of range: the vector's length is "),
            Piece::Number(len),
          ],
        );
        b.switch_to(ok);
        Ok(b.emit(number, Op::Vector(VectorOp::At, vec![*v, i])))
      }
      ("mul_add", [v, by, plus]) if [v, by, plus].iter().all(|v| b.kind(**v) == vector) => {
        Ok(b.emit(vector, Op::Vector(VectorOp::MulAdd, vec![*v, *by, *plus])))
      }
      ("sum", [v]) if b.kind(*v) == vector => {
        Ok(b.emit(number, Op::Vector(VectorOp::Sum, vec![*v])))
      }
      _ => Err(format!(
        "LLVM backend: no `{}` of {} takes these {} arguments",
        op,
        vector,
        args.len()
      )),
    }
  }

  /// `l <op> r`, of two vectors of one type: `None` if there's no such operation.
  pub(super) fn vector_binary(
    b: &mut FunctionBuilder,
    op: &BinaryOp,
    l: Var,
    r: Var,
  ) -> Option<Var> {
    let op = match op {
      BinaryOp::Add => VectorOp::Add,
      BinaryOp::Sub => VectorOp::Sub,
      BinaryOp::Mul => VectorOp::Mul,
      BinaryOp::Div => VectorOp::Div,
      _ => return None,
    };
    Some(b.emit(b.kind(l), Op::Vector(op, vec![l, r])))
  }

  /// `xs` as an array of `number`s, which `[]` isn't yet.
  fn numbers(&mut self, b: &mut FunctionBuilder, xs: Var, number: Kind) -> Result<Var, String> {
    let of = self.generator.intern_array(Some(number));
    self.coerce(b, xs, Kind::Array(of))
  }

  /// `at` as an integer, where `xs` has `count` numbers from there. The program stops where it doesn't, with
  /// what it `can't` do.
  fn room_checked(
    &mut self,
    b: &mut FunctionBuilder,
    xs: Var,
    at: Var,
    count: u32,
    cant: &str,
  ) -> Result<Var, String> {
    let i = self.as_int(b, at)?;
    let len = Self::length_of(b, xs);
    let (next, ok, no_room) = (b.block(), b.block(), b.block());
    let first = b.emit(Kind::Bool, Op::IntWithin(i, len));
    b.branch(first, (next, vec![]), (no_room, vec![]));
    b.switch_to(next);
    // (No more than an array can have, so this fits.)
    let more = b.emit(Kind::Int, Op::Int(i64::from(count) - 1));
    let last = b.emit(Kind::Int, Op::IntAdd(i, more));
    let last = b.emit(Kind::Bool, Op::IntWithin(last, len));
    b.branch(last, (ok, vec![]), (no_room, vec![]));
    b.switch_to(no_room);
    let (n, len) = (Self::as_number(b, i), Self::as_number(b, len));
    self.fail(
      b,
      &[
        Piece::Text(&format!("can't {cant} {count} numbers at ")),
        Piece::Number(n),
        Piece::Text(": the array's length is "),
        Piece::Number(len),
      ],
    );
    b.switch_to(ok);
    Ok(i)
  }

  fn as_number(b: &mut FunctionBuilder, i: Var) -> Var {
    b.emit(Kind::Number, Op::IntToNumber(i))
  }
}
