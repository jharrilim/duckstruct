//! MIR built by hand: printed (snapshots) and verified. Lowering will produce these
//! shapes from real programs.

use insta::assert_snapshot;

use super::{ArithOp, CmpOp, FunctionBuilder, Kind, Op, Terminator};

/// `f area(s) { s.w * s.h }` for an object `{ h, w }` (fields sorted by name).
fn area() -> super::Function {
  let mut b = FunctionBuilder::new("f_area__o0", Kind::Number);
  let s = b.param(Kind::Object(0), Some("s"));
  let h = b.emit(Kind::Number, Op::Field(s, 0));
  let w = b.emit(Kind::Number, Op::Field(s, 1));
  let area = b.emit(Kind::Number, Op::Arith(ArithOp::Mul, w, h));
  b.ret(area);
  b.finish()
}

/// `f abs(x) { if x < 0 { 0 - x } else { x } }`: the branches pass their result to a
/// join block's parameter.
fn abs() -> super::Function {
  let mut b = FunctionBuilder::new("f_abs", Kind::Number);
  let x = b.param(Kind::Number, Some("x"));
  let zero = b.emit(Kind::Number, Op::Number(0.0));
  let negative = b.emit(Kind::Bool, Op::Compare(CmpOp::Lt, x, zero));
  let then_bb = b.block();
  let else_bb = b.block();
  let join = b.block();
  let result = b.block_param(join, Kind::Number, None);
  b.branch(negative, (then_bb, vec![]), (else_bb, vec![]));
  b.switch_to(then_bb);
  let flipped = b.emit(Kind::Number, Op::Arith(ArithOp::Sub, zero, x));
  b.jump(join, vec![flipped]);
  b.switch_to(else_bb);
  b.jump(join, vec![x]);
  b.switch_to(join);
  b.ret(result);
  b.finish()
}

/// `f sum(xs) { for x in xs |0| |acc, i| acc + x }`: the loop header takes the index and
/// the accumulator as block parameters.
fn sum() -> super::Function {
  let mut b = FunctionBuilder::new("f_sum__a0", Kind::Number);
  let xs = b.param(Kind::Array(0), Some("xs"));
  let len = b.emit(Kind::Int, Op::ArrayLen(xs));
  let start = b.emit(Kind::Int, Op::Int(0));
  let init = b.emit(Kind::Number, Op::Number(0.0));
  let header = b.block();
  let body = b.block();
  let exit = b.block();
  let i = b.block_param(header, Kind::Int, Some("i"));
  let acc = b.block_param(header, Kind::Number, Some("acc"));
  let result = b.block_param(exit, Kind::Number, None);
  b.jump(header, vec![start, init]);

  b.switch_to(header);
  let more = b.emit(Kind::Bool, Op::IntLt(i, len));
  b.branch(more, (body, vec![]), (exit, vec![acc]));

  b.switch_to(body);
  let x = b.emit(Kind::Number, Op::ArrayGet(xs, i));
  b.name(x, "x");
  let next_acc = b.emit(Kind::Number, Op::Arith(ArithOp::Add, acc, x));
  let one = b.emit(Kind::Int, Op::Int(1));
  let next_i = b.emit(Kind::Int, Op::IntAdd(i, one));
  b.jump(header, vec![next_i, next_acc]);

  b.switch_to(exit);
  b.ret(result);
  b.finish()
}

#[test]
fn print_field_reads() {
  let f = area();
  assert_eq!(super::verify(&f), Ok(()));
  assert_snapshot!(f.to_string());
}

#[test]
fn print_branches_joining_through_a_block_parameter() {
  let f = abs();
  assert_eq!(super::verify(&f), Ok(()));
  assert_snapshot!(f.to_string());
}

#[test]
fn print_a_loop() {
  let f = sum();
  assert_eq!(super::verify(&f), Ok(()));
  assert_snapshot!(f.to_string());
}

fn errors_of(f: &super::Function) -> Vec<String> {
  super::verify(f).expect_err("expected verification errors")
}

fn assert_error(f: &super::Function, expected: &str) {
  let errs = errors_of(f);
  assert!(
    errs.iter().any(|e| e.contains(expected)),
    "expected an error containing {:?}, got {:?}\n{}",
    expected,
    errs,
    f
  );
}

#[test]
fn verify_catches_an_unterminated_block() {
  let mut b = FunctionBuilder::new("f", Kind::Number);
  b.emit(Kind::Number, Op::Number(1.0));
  assert_error(&b.finish(), "bb0 has no terminator");
}

#[test]
fn verify_catches_a_use_its_definition_does_not_dominate() {
  // `y` is defined only on the `then` side but used after the join.
  let mut b = FunctionBuilder::new("f", Kind::Number);
  let c = b.param(Kind::Bool, Some("c"));
  let then_bb = b.block();
  let join = b.block();
  b.branch(c, (then_bb, vec![]), (join, vec![]));
  b.switch_to(then_bb);
  let y = b.emit(Kind::Number, Op::Number(1.0));
  b.jump(join, vec![]);
  b.switch_to(join);
  b.ret(y);
  assert_error(&b.finish(), "doesn't dominate");
}

#[test]
fn verify_catches_wrong_block_arguments() {
  let mut b = FunctionBuilder::new("f", Kind::Number);
  let s = b.emit(Kind::Str, Op::Str("x".to_string()));
  let join = b.block();
  let result = b.block_param(join, Kind::Number, None);
  b.jump(join, vec![s]);
  b.switch_to(join);
  b.ret(result);
  let f = b.finish();
  assert_error(&f, "passes v0 (string) to bb1's v1 (number)");

  let mut b = FunctionBuilder::new("f", Kind::Number);
  let join = b.block();
  let result = b.block_param(join, Kind::Number, None);
  b.jump(join, vec![]);
  b.switch_to(join);
  b.ret(result);
  assert_error(&b.finish(), "passes 0 values to bb1, which takes 1");
}

#[test]
fn verify_catches_operand_kinds() {
  let mut b = FunctionBuilder::new("f", Kind::Number);
  let s = b.emit(Kind::Str, Op::Str("x".to_string()));
  let n = b.emit(Kind::Number, Op::Arith(ArithOp::Add, s, s));
  b.ret(n);
  assert_error(&b.finish(), "needs a number");

  let mut b = FunctionBuilder::new("f", Kind::Number);
  let n = b.emit(Kind::Number, Op::Number(1.0));
  b.terminate(Terminator::Branch {
    cond: n,
    then: super::Target {
      block: super::BlockId(0),
      args: vec![],
    },
    otherwise: super::Target {
      block: super::BlockId(0),
      args: vec![],
    },
  });
  let errs = errors_of(&b.finish());
  assert!(
    errs.iter().any(|e| e.contains("isn't a bool")),
    "{:?}",
    errs
  );
  assert!(
    errs.iter().any(|e| e.contains("jumps to the entry block")),
    "{:?}",
    errs
  );
}
