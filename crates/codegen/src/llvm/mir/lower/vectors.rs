//! Lowering `simd`'s vectors (docs/design/simd.md): its leaves, and the operators on them.
//!
//! What a leaf reads or writes of an array is checked here, so the operations themselves check nothing.

use tycheck::typed_db::TypedDatabaseIdx;
use tycheck::typed_hir::{BinaryOp, Num, NumTy, Ty, TypedExpr};
use tycheck::vectors::{known_places, vector_leaf, vector_name, vector_of, vector_type};

use super::super::{ArithOp, FunctionBuilder, Kind, Op, Var, VectorOp};
use super::{Lowerer, Piece, Scope};

impl Lowerer<'_, '_> {
  /// `simd`'s leaf `op` (`tycheck::vectors::vector_leaf`): one that makes a vector of the type `makes`, or one that's
  /// given a vector or a mask.
  pub(super) fn vector_leaf(
    &mut self,
    b: &mut FunctionBuilder,
    makes: Option<(NumTy, u32)>,
    op: &str,
    args: &[TypedDatabaseIdx],
    scope: &Scope,
  ) -> Result<Var, String> {
    let mut given = Vec::new();
    for a in args {
      let v = self.expr(b, a, scope)?;
      // (`xs[0]` of `[]`, say: the program has stopped.)
      if self.nevers.contains(&v) {
        return Ok(v);
      }
      given.push(v);
    }
    let made = match (makes, given.first().map(|v| b.kind(*v))) {
      (Some(of), _) => self.vector_made(b, of, op, &given)?,
      (None, Some(Kind::Mask(count))) => self.of_mask(b, count, op, &given)?,
      (None, Some(Kind::Vector(num, count))) => self.of_vector(b, (num, count), op, &given)?,
      _ => None,
    };
    made.ok_or_else(|| {
      let kinds: Vec<String> = given.iter().map(|v| b.kind(*v).to_string()).collect();
      format!("LLVM backend: no `{}` takes {}", op, kinds.join(", "))
    })
  }

  /// A vector of `count` `num`s made by `op`: `None` if that's not what makes one.
  fn vector_made(
    &mut self,
    b: &mut FunctionBuilder,
    (num, count): (NumTy, u32),
    op: &str,
    given: &[Var],
  ) -> Result<Option<Var>, String> {
    let (vector, number) = (Kind::Vector(num, count), Kind::number(num));
    let made = match (op, given) {
      ("splat", [x]) => (VectorOp::Splat, vec![self.convert_number(b, *x, number)?]),
      ("load", [xs, at]) => {
        let xs = self.numbers(b, *xs, number)?;
        let i = self.room_checked(b, xs, *at, count, "read")?;
        (VectorOp::Load, vec![xs, i])
      }
      ("of", [xs]) => {
        let xs = self.numbers(b, *xs, number)?;
        let len = Self::length_of(b, xs);
        let wanted = b.emit(Kind::Int, Op::Int(count.into()));
        let all = b.emit(Kind::Bool, Op::IntEq(len, wanted));
        let (ok, other) = (b.block(), b.block());
        b.branch(all, (ok, vec![]), (other, vec![]));
        b.switch_to(other);
        let len = Self::as_number(b, len);
        let name = vector_name((num, count));
        self.fail(
          b,
          &[
            Piece::Text(&format!("`{name}::of` takes {count} numbers, not ")),
            Piece::Number(len),
          ],
        );
        b.switch_to(ok);
        let first = b.emit(Kind::Int, Op::Int(0));
        (VectorOp::Load, vec![xs, first])
      }
      _ => return Ok(None),
    };
    Ok(Some(b.emit(vector, Op::Vector(made.0, made.1))))
  }

  /// `f32x4::of([a, b, c, d])`, where the numbers are written out: a vector of them, without the array. `None` if that's
  /// not what `def`, called with `args`, is.
  pub(super) fn vector_of_literal(
    &mut self,
    b: &mut FunctionBuilder,
    def: &TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
    scope: &Scope,
  ) -> Result<Option<Var>, String> {
    let exprs = &self.generator.tycheck().ty_db;
    let (TypedExpr::FunctionDef(f), [array]) = (exprs.expr(def), args) else {
      return Ok(None);
    };
    let name = f.name.as_deref().and_then(|n| n.strip_suffix("::of"));
    let (
      Some((num, count)),
      TypedExpr::Array {
        vals: Some(vals), ..
      },
    ) = (name.and_then(vector_type), exprs.expr(array))
    else {
      return Ok(None);
    };
    if vals.len() != count as usize {
      return Ok(None);
    }
    let mut numbers = Vec::new();
    for v in vals.clone() {
      let x = self.expr(b, &v, scope)?;
      if self.nevers.contains(&x) {
        return Ok(Some(x));
      }
      numbers.push(self.convert_number(b, x, Kind::number(num))?);
    }
    let made = Op::Vector(VectorOp::Of, numbers);
    Ok(Some(b.emit(Kind::Vector(num, count), made)))
  }

  /// What `op` does with a vector of `count` `num`s, the first of `given`: `None` if there's no such operation.
  fn of_vector(
    &mut self,
    b: &mut FunctionBuilder,
    (num, count): (NumTy, u32),
    op: &str,
    given: &[Var],
  ) -> Result<Option<Var>, String> {
    let (vector, number) = (Kind::Vector(num, count), Kind::number(num));
    let is_int = num.is_int();
    let v = given[0];
    let alike = given.iter().all(|v| b.kind(*v) == vector);
    // Of vectors of this type alone, giving something without anything to check.
    let simple = match (op, given.len()) {
      ("mul_add", 3) if !is_int => Some((vector, VectorOp::MulAdd)),
      ("sqrt", 1) if !is_int => Some((vector, VectorOp::Sqrt)),
      ("abs", 1) if !is_int => Some((vector, VectorOp::Abs)),
      ("sum", 1) if !is_int => Some((number, VectorOp::Sum)),
      ("min", 2) => Some((vector, VectorOp::Min)),
      ("max", 2) => Some((vector, VectorOp::Max)),
      ("min_lane", 1) => Some((number, VectorOp::MinLane)),
      ("max_lane", 1) => Some((number, VectorOp::MaxLane)),
      ("less", 2) => Some((Kind::Mask(count), VectorOp::Less)),
      ("at_most", 2) => Some((Kind::Mask(count), VectorOp::AtMost)),
      ("same", 2) => Some((Kind::Mask(count), VectorOp::Same)),
      ("wrapping_add", 2) if is_int => Some((vector, VectorOp::Arith(ArithOp::Add))),
      ("wrapping_sub", 2) if is_int => Some((vector, VectorOp::Arith(ArithOp::Sub))),
      ("wrapping_mul", 2) if is_int => Some((vector, VectorOp::Arith(ArithOp::Mul))),
      ("saturating_add", 2) if is_int => Some((vector, VectorOp::Saturating(ArithOp::Add))),
      ("saturating_sub", 2) if is_int => Some((vector, VectorOp::Saturating(ArithOp::Sub))),
      ("low", 1) => Some((Kind::Vector(num, count / 2), VectorOp::Low)),
      ("high", 1) => Some((Kind::Vector(num, count / 2), VectorOp::High)),
      ("join", 2) => Some((Kind::Vector(num, count * 2), VectorOp::Join)),
      ("interleave", 2) => Some((Kind::Vector(num, count * 2), VectorOp::Interleave)),
      _ => None,
    };
    if let (true, Some((gives, what))) = (alike, simple) {
      return Ok(Some(b.emit(gives, Op::Vector(what, given.to_vec()))));
    }
    Ok(Some(match (op, given) {
      ("store", [_, xs, at]) => {
        let xs = self.numbers(b, *xs, number)?;
        let i = self.room_checked(b, xs, *at, count, "write")?;
        b.emit(b.kind(xs), Op::ArraySet(xs, i, v))
      }
      ("to_array", [_]) => {
        let array = Kind::Array(self.generator.intern_array(Some(number)));
        let len = b.emit(Kind::Int, Op::Int(count.into()));
        let made = b.emit(array, Op::ArrayReserve(len));
        let first = b.emit(Kind::Int, Op::Int(0));
        b.emit(array, Op::ArraySet(made, first, v))
      }
      ("at", [_, i]) => {
        let i = self.within_vector(b, count, *i, "vector")?;
        b.emit(number, Op::Vector(VectorOp::At, vec![v, i]))
      }
      ("sum", [_]) => {
        let fits = b.emit(Kind::Bool, Op::Vector(VectorOp::SumFits, vec![v]));
        Self::stop_unless_fits(b, fits, number);
        b.emit(number, Op::Vector(VectorOp::Sum, vec![v]))
      }
      ("dot4", [_, other]) if b.kind(*other) == Kind::Vector(NumTy::I8, count) => {
        let sums = Kind::Vector(NumTy::I32, count / 4);
        b.emit(sums, Op::Vector(VectorOp::Dot4, vec![v, *other]))
      }
      ("dot2", [_, other]) if alike => {
        let sums = Kind::Vector(NumTy::I32, count / 2);
        let made = b.emit(sums, Op::Vector(VectorOp::Dot2, vec![v, *other]));
        let least = Self::vector_of_one(b, sums, i32::MIN.into());
        let over = Kind::Mask(count / 2);
        let over = b.emit(over, Op::Vector(VectorOp::Same, vec![made, least]));
        let over = b.emit(Kind::Bool, Op::Vector(VectorOp::Any, vec![over]));
        let fits = b.emit(Kind::Bool, Op::Not(over));
        Self::stop_unless_fits(b, fits, Kind::Num(NumTy::I32));
        made
      }
      ("lookup", [_, places]) => {
        let Kind::Vector(NumTy::U8, many) = b.kind(*places) else {
          return Ok(None);
        };
        self.places_checked(b, *places, many, count);
        let found = Op::Vector(VectorOp::Lookup, vec![v, *places]);
        b.emit(Kind::Vector(num, many), found)
      }
      // The smallest has no other.
      ("abs", [_]) => {
        let zero = Self::vector_of_one(b, vector, 0);
        let fits = VectorOp::Fits(ArithOp::Sub);
        let fits = b.emit(Kind::Bool, Op::Vector(fits, vec![zero, v]));
        if num.is_signed() {
          Self::stop_unless_fits(b, fits, number);
        }
        b.emit(vector, Op::Vector(VectorOp::Abs, vec![v]))
      }
      _ => return Ok(None),
    }))
  }

  /// Goes on only if each of `places`, `many` `u8`s, is one that a table of `count` numbers has.
  fn places_checked(&mut self, b: &mut FunctionBuilder, places: Var, many: u32, count: u32) {
    let end = Self::vector_of_one(b, b.kind(places), count.into());
    let within = Op::Vector(VectorOp::Less, vec![places, end]);
    let within = b.emit(Kind::Mask(many), within);
    let within = b.emit(Kind::Bool, Op::Vector(VectorOp::All, vec![within]));
    let (ok, out_of_range) = (b.block(), b.block());
    b.branch(within, (ok, vec![]), (out_of_range, vec![]));
    b.switch_to(out_of_range);
    let largest = Op::Vector(VectorOp::MaxLane, vec![places]);
    let largest = b.emit(Kind::Num(NumTy::U8), largest);
    let largest = b.emit(Kind::Number, Op::Convert(largest));
    self.fail(
      b,
      &[
        Piece::Text("index "),
        Piece::Number(largest),
        Piece::Text(&format!(" is out of range: the table's length is {count}")),
      ],
    );
    b.switch_to(ok);
  }

  /// What `def` called with `args` gives, where that's a function of `simd` that does one thing and can't stop the program:
  /// without a call, so that the passes that look at loops see what's done. `None` if it isn't one. (One that can is
  /// called, as it's named in the backtrace.)
  pub(super) fn vector_call(
    &mut self,
    b: &mut FunctionBuilder,
    def: &TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Option<Var>, String> {
    let exprs = &self.generator.tycheck().ty_db;
    let TypedExpr::FunctionDef(f) = exprs.expr(def) else {
      return Ok(None);
    };
    let TypedExpr::FunctionCall { def: leaf, .. } = exprs.expr(&f.body) else {
      return Ok(None);
    };
    let TypedExpr::VariableRef { var, .. } = exprs.expr(leaf) else {
      return Ok(None);
    };
    let Some((of, op)) = vector_leaf(var) else {
      return Ok(None);
    };
    let of_floats = args.first().and_then(|v| vector_of(&exprs.expr(v).ty()));
    let of_floats = of_floats.is_some_and(|(num, _)| num.is_float());
    let known = match (op, args) {
      ("swizzle", [_, places]) => known_places(&exprs.expr(places).ty()),
      _ => None,
    };
    let stops = match op {
      "load" | "of" | "store" | "at" | "dot2" => true,
      "sum" | "abs" => !of_floats,
      "swizzle" => known.is_none(),
      _ => false,
    };
    if stops {
      return Ok(None);
    }
    if !matches!(op, "swizzle" | "lookup") {
      return self.vector_leaf(b, of, op, args, scope).map(Some);
    }
    let mut given = Vec::new();
    for a in args {
      let v = self.expr(b, a, scope)?;
      if self.nevers.contains(&v) {
        return Ok(Some(v));
      }
      given.push(v);
    }
    let v = given[0];
    if let Some(known) = known {
      let known: Result<Box<[u8]>, _> = known.into_iter().map(u8::try_from).collect();
      let known = known.map_err(|_| "LLVM backend: `swizzle` of a place that isn't there")?;
      let moved = Op::Vector(VectorOp::Swizzle(known), vec![v]);
      return Ok(Some(b.emit(b.kind(v), moved)));
    }
    let (Kind::Vector(num, count), Kind::Vector(NumTy::U8, many)) = (b.kind(v), b.kind(given[1]))
    else {
      return Err("LLVM backend: `lookup` takes two vectors".to_string());
    };
    let found = Kind::Vector(num, many);
    if most_of(b, given[1], 0) < count.into() {
      return Ok(Some(b.emit(found, Op::Vector(VectorOp::Lookup, given))));
    }
    let called = self.call_trait_method(b, op, def, given, ty)?;
    Ok(Some(called))
  }

  /// What `op` does with a mask of `count` answers, the first of `given`: `None` if there's no such operation.
  fn of_mask(
    &mut self,
    b: &mut FunctionBuilder,
    count: u32,
    op: &str,
    given: &[Var],
  ) -> Result<Option<Var>, String> {
    let (gives, what) = match (op, given) {
      ("at", [mask, i]) => {
        let i = self.within_vector(b, count, *i, "mask")?;
        let answer = Op::Vector(VectorOp::At, vec![*mask, i]);
        return Ok(Some(b.emit(Kind::Bool, answer)));
      }
      ("any", [_]) => (Kind::Bool, VectorOp::Any),
      ("all", [_]) => (Kind::Bool, VectorOp::All),
      ("count", [_]) => (Kind::Num(NumTy::I32), VectorOp::Count),
      ("choose", [_, x, y])
        if b.kind(*x) == b.kind(*y) && matches!(b.kind(*x), Kind::Vector(_, n) if n == count) =>
      {
        (b.kind(*x), VectorOp::Choose)
      }
      _ => return Ok(None),
    };
    Ok(Some(b.emit(gives, Op::Vector(what, given.to_vec()))))
  }

  /// `i` as an integer that's a place in a `what` of `count`. The program stops where it isn't.
  fn within_vector(
    &mut self,
    b: &mut FunctionBuilder,
    count: u32,
    i: Var,
    what: &str,
  ) -> Result<Var, String> {
    let i = self.as_int(b, i)?;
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
        Piece::Text(&format!(" is out of range: the {what}'s length is ")),
        Piece::Number(len),
      ],
    );
    b.switch_to(ok);
    Ok(i)
  }

  /// `l <op> r`, of two vectors or masks of one type: `None` if there's no such operation.
  pub(super) fn vector_binary(
    b: &mut FunctionBuilder,
    op: &BinaryOp,
    l: Var,
    r: Var,
  ) -> Option<Var> {
    let kind = b.kind(l);
    let is_mask = matches!(kind, Kind::Mask(_));
    let is_float = matches!(kind, Kind::Vector(num, _) if num.is_float());
    let op = match op {
      BinaryOp::Add if !is_mask => ArithOp::Add,
      BinaryOp::Sub if !is_mask => ArithOp::Sub,
      BinaryOp::Mul if !is_mask => ArithOp::Mul,
      BinaryOp::Div if is_float => ArithOp::Div,
      BinaryOp::BitAnd if !is_float => ArithOp::And,
      BinaryOp::BitOr if !is_float => ArithOp::Or,
      BinaryOp::BitXor if !is_float => ArithOp::Xor,
      _ => return None,
    };
    let is_checked = matches!(op, ArithOp::Add | ArithOp::Sub | ArithOp::Mul) && !is_float;
    Some(match is_checked {
      true => Self::vector_checked(b, op, l, r),
      false => b.emit(kind, Op::Vector(VectorOp::Arith(op), vec![l, r])),
    })
  }

  /// `l <op> r` of two vectors of integers: the program stops where one of the results doesn't fit, as it does for two
  /// numbers.
  pub(super) fn vector_checked(b: &mut FunctionBuilder, op: ArithOp, l: Var, r: Var) -> Var {
    let kind = b.kind(l);
    let fits = b.emit(Kind::Bool, Op::Vector(VectorOp::Fits(op), vec![l, r]));
    let number = match kind {
      Kind::Vector(num, _) => Kind::number(num),
      other => other,
    };
    Self::stop_unless_fits(b, fits, number);
    b.emit(kind, Op::Vector(VectorOp::Arith(op), vec![l, r]))
  }

  /// Goes on only if `fits`, which is whether a result does in `number`.
  fn stop_unless_fits(b: &mut FunctionBuilder, fits: Var, number: Kind) {
    let (fine, stop) = (b.block(), b.block());
    b.branch(fits, (fine, vec![]), (stop, vec![]));
    b.switch_to(stop);
    let message = Self::overflow_message(b, number);
    b.fail(message);
    b.switch_to(fine);
  }

  /// `l << r` or `l >> r`: each of the integers of `l` by the one amount `r`.
  pub(super) fn vector_shift(
    &mut self,
    b: &mut FunctionBuilder,
    op: &BinaryOp,
    l: Var,
    r: Var,
  ) -> Result<Var, String> {
    let kind = b.kind(l);
    let Kind::Vector(num, _) = kind else {
      return Err(format!("LLVM backend: `{}` does not work on {}", op, kind));
    };
    let op = match op {
      BinaryOp::Shl => ArithOp::Shl,
      _ => ArithOp::Shr,
    };
    // (Most are written out. A check of one is one less thing for a loop to be asked about ahead.)
    let by = match constant(b, r) {
      Some(n) if (0..num.bits().into()).contains(&n) => {
        b.emit(Kind::number(num), Op::NumConst(Num::Int(n)))
      }
      _ => self.shift_amount(b, Kind::number(num), r)?,
    };
    let by = b.emit(kind, Op::Vector(VectorOp::Splat, vec![by]));
    Ok(b.emit(kind, Op::Vector(VectorOp::Arith(op), vec![l, by])))
  }

  /// `v as to`, a vector of as many numbers.
  pub(super) fn vector_as(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    to: Kind,
  ) -> Result<Var, String> {
    match (b.kind(v), to) {
      (from, to) if from == to => Ok(v),
      (Kind::Vector(_, a), Kind::Vector(_, c)) if a == c => {
        Ok(b.emit(to, Op::Vector(VectorOp::Convert, vec![v])))
      }
      (from, to) => Err(format!("LLVM backend: converting {} to {}", from, to)),
    }
  }

  /// A vector of integers of `kind` that are all `n`.
  pub(super) fn vector_of_one(b: &mut FunctionBuilder, kind: Kind, n: i128) -> Var {
    let number = match kind {
      Kind::Vector(num, _) => Kind::number(num),
      other => other,
    };
    let n = b.emit(number, Op::NumConst(Num::Int(n)));
    b.emit(kind, Op::Vector(VectorOp::Splat, vec![n]))
  }

  /// `xs` as an array of `number`s, which `[]` isn't yet. Or as it is, if it's bytes and they're `u8`s.
  fn numbers(&mut self, b: &mut FunctionBuilder, xs: Var, number: Kind) -> Result<Var, String> {
    if b.kind(xs) == Kind::Bytes && number == Kind::Num(NumTy::U8) {
      return Ok(xs);
    }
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
    let whose = match b.kind(xs) {
      Kind::Bytes => ": the bytes' length is ",
      _ => ": the array's length is ",
    };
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
        Piece::Text(whose),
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

/// The integer that `v` always is, if that's written out.
fn constant(b: &FunctionBuilder, mut v: Var) -> Option<i128> {
  loop {
    match b.made(v)? {
      Op::NumConst(Num::Int(n)) => return Some(*n),
      Op::Convert(from) => v = *from,
      _ => return None,
    }
  }
}

/// The most that any of `v`'s `u8`s can be, from how it's made: those of `v & u8x16::splat(15)` are at most 15.
fn most_of(b: &FunctionBuilder, v: Var, depth: usize) -> i128 {
  let any = u8::MAX.into();
  let Some(Op::Vector(op, args)) = b.made(v).filter(|_| depth < 16) else {
    return any;
  };
  let of = |i: usize| most_of(b, args[i], depth + 1);
  match op {
    // (Converting one that isn't a `u8` gives another.)
    VectorOp::Splat => constant(b, args[0])
      .filter(|n| (0..=any).contains(n))
      .unwrap_or(any),
    VectorOp::Arith(ArithOp::And) | VectorOp::Min => of(0).min(of(1)),
    VectorOp::Arith(ArithOp::Shr) => {
      let by = match b.made(args[1]) {
        Some(Op::Vector(VectorOp::Splat, by)) => constant(b, by[0]),
        _ => None,
      };
      of(0) >> by.unwrap_or(0).clamp(0, 7)
    }
    VectorOp::Interleave | VectorOp::Join => of(0).max(of(1)),
    VectorOp::Swizzle(_) | VectorOp::Low | VectorOp::High => of(0),
    _ => any,
  }
}
