//! What integers can be: for each, the least and the most it's found to be, from the constants
//! it's worked out from and the conditions its block is only run under (see
//! docs/design/range-analysis.md). `n - 1` can't overflow where `n < 2` was false.
//!
//! It's worked out one function at a time, given what its parameters can be. An object is
//! followed by its fields, as a loop's state often is one.
//!
//! The values found first grow, from nothing, until going round the blocks again changes
//! none. A loop would grow its counter one at a time, so a value still changing after a few
//! rounds is taken to reach as far as its type does (widening). Going round twice more then
//! finds what conditions keep it to.

use std::collections::HashMap;

use tycheck::typed_hir::Num;

use super::{ArithOp, BlockId, CmpOp, Function, Kind, MapOp, Op, Terminator, Var, VectorOp};

/// From `lo` to `hi`, both included. Every integer type's values fit, and the sum, difference
/// or product of two.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Range {
  pub(crate) lo: i128,
  pub(crate) hi: i128,
}

impl Range {
  fn new(lo: i128, hi: i128) -> Range {
    Range { lo, hi }
  }

  /// Every value of an integer kind.
  pub(crate) fn of_kind(kind: Kind) -> Option<Range> {
    let (bits, signed) = match kind {
      Kind::Int => (64, true),
      Kind::Num(t) if t.is_int() => (t.bits(), t.is_signed()),
      _ => return None,
    };
    Some(if signed {
      Range::new(-(1 << (bits - 1)), (1 << (bits - 1)) - 1)
    } else {
      Range::new(0, (1 << bits) - 1)
    })
  }

  pub(super) fn within(self, other: Range) -> bool {
    other.lo <= self.lo && self.hi <= other.hi
  }

  fn join(self, other: Range) -> Range {
    Range::new(self.lo.min(other.lo), self.hi.max(other.hi))
  }

  /// What's in both, if anything is.
  fn meet(self, other: Range) -> Option<Range> {
    let both = Range::new(self.lo.max(other.lo), self.hi.min(other.hi));
    (both.lo <= both.hi).then_some(both)
  }

  /// From the least to the most of `f` of each two ends.
  fn corners(self, other: Range, f: impl Fn(i128, i128) -> i128) -> Range {
    let all = [
      f(self.lo, other.lo),
      f(self.lo, other.hi),
      f(self.hi, other.lo),
      f(self.hi, other.hi),
    ];
    let least = all.iter().copied().fold(i128::MAX, i128::min);
    let most = all.iter().copied().fold(i128::MIN, i128::max);
    Range::new(least, most)
  }
}

/// What's known of a value.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum Value {
  /// Nothing gives one, as far as is found yet.
  Never,
  /// An integer.
  Int(Range),
  /// An object, by its fields.
  Object(Vec<Value>),
  /// Anything of its kind.
  Any,
}

impl Value {
  pub(crate) fn any(kind: Kind) -> Value {
    Range::of_kind(kind).map_or(Value::Any, Value::Int)
  }

  pub(crate) fn join(&self, other: &Value) -> Value {
    match (self, other) {
      (Value::Never, v) | (v, Value::Never) => v.clone(),
      (Value::Int(a), Value::Int(b)) => Value::Int(a.join(*b)),
      (Value::Object(a), Value::Object(b)) if a.len() == b.len() => {
        Value::Object(a.iter().zip(b).map(|(a, b)| a.join(b)).collect())
      }
      _ => Value::Any,
    }
  }

  /// `new`, which `self` grew to, with each end that moved taken as far as it can go: to 0 if
  /// that's on the way down, otherwise past what any type holds (cut to its own where it's
  /// read).
  pub(crate) fn widen(&self, new: &Value) -> Value {
    match (self, new) {
      (Value::Int(old), Value::Int(new)) => {
        let lo = match new.lo {
          lo if lo >= old.lo => old.lo,
          lo if lo >= 0 => 0,
          _ => i128::from(i64::MIN),
        };
        let hi = if new.hi <= old.hi {
          old.hi
        } else {
          i128::from(u64::MAX)
        };
        Value::Int(Range::new(lo, hi))
      }
      (Value::Object(old), Value::Object(new)) if old.len() == new.len() => {
        Value::Object(old.iter().zip(new).map(|(o, n)| o.widen(n)).collect())
      }
      _ => new.clone(),
    }
  }

  /// The integer it is, if that's what it is.
  pub(crate) fn range(&self) -> Option<Range> {
    match self {
      Value::Int(r) => Some(*r),
      _ => None,
    }
  }
}

/// What's known of a function's values.
pub(crate) struct Ranges<'f> {
  func: &'f Function,
  values: Vec<Value>,
  /// What gives each variable.
  ops: HashMap<Var, &'f Op>,
  /// The first variable worked out as each is, where that isn't itself: a field read twice.
  first: HashMap<Var, Var>,
  /// What the condition a block is only run under says of variables (by their `first`).
  facts: Vec<Vec<(Var, Range)>>,
  /// For each block, the nearest that dominates it and may have facts.
  above: Vec<Option<usize>>,
  /// The operation a block is only run if there's no overflow in.
  fits: Vec<Option<(ArithOp, Var, Var)>>,
  order: Vec<BlockId>,
  /// What the function gives.
  pub(crate) ret: Value,
}

/// How often blocks are gone round before what still changes is widened.
const ROUNDS: usize = 3;
/// How often at most.
const MOST_ROUNDS: usize = 40;

impl<'f> Ranges<'f> {
  /// `func`'s values, its parameters being `params`, and what calls of itself give `calls`.
  /// `None` if that isn't found.
  pub(crate) fn new(func: &'f Function, params: &[Value], calls: &Value) -> Option<Ranges<'f>> {
    let order = func.reverse_postorder();
    let n = func.blocks.len();
    let mut place = vec![usize::MAX; n];
    for (i, b) in order.iter().enumerate() {
      place[b.0 as usize] = i;
    }
    // The blocks that go to each, and which way of a branch.
    let mut before: Vec<Vec<(usize, usize)>> = vec![Vec::new(); n];
    for b in &order {
      for (way, t) in func.block(*b).term.targets().iter().enumerate() {
        before[t.block.0 as usize].push((b.0 as usize, way));
      }
    }
    let mut ranges = Ranges {
      func,
      values: vec![Value::Never; func.vars.len()],
      ops: HashMap::new(),
      first: HashMap::new(),
      facts: vec![Vec::new(); n],
      above: vec![None; n],
      fits: vec![None; n],
      order,
      ret: Value::Never,
    };
    ranges.find_firsts();
    for (p, v) in func.params.iter().zip(params) {
      ranges.values[p.0 as usize] = v.clone();
    }
    let above = func.immediate_dominators(&ranges.order);
    let mut says = vec![false; n];
    for b in ranges.order.clone() {
      let b = b.0 as usize;
      if let [(from, way)] = before[b][..] {
        ranges.fits[b] = ranges.fits_after(from, way);
        let condition = ranges.condition(from, way);
        says[b] = condition.is_some_and(|(op, _)| !matches!(op, Op::ArithOk(..)));
      }
      // (Which come before it in this order.)
      ranges.above[b] = above[b].and_then(|a| if says[a] { Some(a) } else { ranges.above[a] });
    }
    let settles = |round| !ranges.round(&before, &place, calls, Some(round));
    if !(0..MOST_ROUNDS).any(settles) {
      return None;
    }
    for _ in 0..2 {
      ranges.round(&before, &place, calls, None);
    }
    let rets = ranges.order.clone().into_iter();
    ranges.ret = rets.fold(Value::Never, |ret, b| match &func.block(b).term {
      Terminator::Ret(v) => ret.join(&ranges.at(b.0 as usize, *v)),
      _ => ret,
    });
    Some(ranges)
  }

  fn find_firsts(&mut self) {
    // By what they read, which is itself by its `first`, as blocks come after what gives it.
    let mut seen: HashMap<(Kind, u8, Var, usize), Var> = HashMap::new();
    for b in &self.order {
      for inst in &self.func.block(*b).insts {
        let Some(dest) = inst.dest else { continue };
        self.ops.insert(dest, &inst.op);
        let first = |v: &Var| self.first.get(v).copied().unwrap_or(*v);
        let key = match &inst.op {
          Op::Field(v, i) => (0, first(v), *i),
          Op::Convert(v) => (1, first(v), 0),
          Op::ArrayLen(v) => (2, first(v), 0),
          Op::UnionMember(v, i) => (3, first(v), *i),
          Op::SameBits(v) => {
            let v = first(v);
            self.first.insert(dest, v);
            continue;
          }
          _ => continue,
        };
        let kind = self.func.kind(dest);
        let earlier = *seen.entry((kind, key.0, key.1, key.2)).or_insert(dest);
        if earlier != dest {
          self.first.insert(dest, earlier);
        }
      }
    }
  }

  fn first(&self, v: Var) -> Var {
    self.first.get(&v).copied().unwrap_or(v)
  }

  /// What `v` can be in `block`.
  pub(crate) fn at(&self, block: usize, v: Var) -> Value {
    let kind = self.func.kind(v);
    let mut value = self.values[v.0 as usize].clone();
    let (Value::Int(range), Some(all)) = (&mut value, Range::of_kind(kind)) else {
      return value;
    };
    // (Cut to its kind's: widening goes past it.)
    let Some(mut known) = range.meet(all) else {
      return Value::Int(all);
    };
    let first = self.first(v);
    let mut above = Some(block);
    while let Some(b) = above {
      for (of, fact) in &self.facts[b] {
        if *of == first {
          // (Neither: it's never run.)
          known = known.meet(*fact).unwrap_or(known);
        }
      }
      above = self.above[b];
    }
    Value::Int(known)
  }

  fn range_at(&self, block: usize, v: Var) -> Option<Range> {
    self.at(block, v).range()
  }

  /// Works each block's values out again from those found so far. `round`: how many times
  /// that's been done while they grow, `None` once they have. Whether any changed.
  fn round(
    &mut self,
    before: &[Vec<(usize, usize)>],
    place: &[usize],
    calls: &Value,
    round: Option<usize>,
  ) -> bool {
    let func = self.func;
    let mut changed = false;
    for b in self.order.clone() {
      let b = b.0 as usize;
      let mut set = |ranges: &mut Self, v: Var, new: Value, widens: bool| {
        let old = &ranges.values[v.0 as usize];
        let new = match round {
          None => new,
          Some(round) => {
            let grown = old.join(&new);
            if widens && round >= ROUNDS {
              old.widen(&grown)
            } else {
              grown
            }
          }
        };
        if new != *old {
          changed = true;
          ranges.values[v.0 as usize] = new;
        }
      };
      let loops = before[b].iter().any(|(from, _)| place[*from] >= place[b]);
      for (i, param) in func.blocks[b].params.iter().enumerate() {
        let mut value = Value::Never;
        for (from, way) in &before[b] {
          let arg = func.blocks[*from].term.targets()[*way].args[i];
          let mut given = self.at(*from, arg);
          if let Value::Int(range) = &mut given {
            for (of, fact) in self.facts_after(*from, *way) {
              if of == self.first(arg) {
                *range = range.meet(fact).unwrap_or(*range);
              }
            }
          }
          value = value.join(&given);
        }
        set(self, *param, value, loops);
      }
      if let [(from, way)] = before[b][..] {
        self.facts[b] = self.facts_after(from, way);
      }
      for inst in &func.blocks[b].insts {
        if let Some(dest) = inst.dest {
          let value = self.result(b, dest, &inst.op, calls);
          set(self, dest, value, false);
        }
      }
    }
    changed
  }

  /// The condition block `from` branches on, without any `!`, and whether it's true going
  /// `way`.
  fn condition(&self, from: usize, way: usize) -> Option<(&'f Op, bool)> {
    let Terminator::Branch { cond, .. } = &self.func.blocks[from].term else {
      return None;
    };
    let (mut op, mut holds) = (*self.ops.get(cond)?, way == 0);
    while let Op::Not(v) = op {
      (op, holds) = (self.ops.get(v)?, !holds);
    }
    Some((op, holds))
  }

  fn fits_after(&self, from: usize, way: usize) -> Option<(ArithOp, Var, Var)> {
    match self.condition(from, way)? {
      (Op::ArithOk(op, a, b), true) => Some((*op, *a, *b)),
      _ => None,
    }
  }

  /// What's known of variables having gone from block `from` this `way`.
  fn facts_after(&self, from: usize, way: usize) -> Vec<(Var, Range)> {
    let Some((op, holds)) = self.condition(from, way) else {
      return Vec::new();
    };
    let (op, a, b) = match op {
      Op::Compare(op, a, b) => (*op, *a, *b),
      Op::IntLt(a, b) => (CmpOp::Lt, *a, *b),
      Op::IntEq(a, b) => (CmpOp::Eq, *a, *b),
      Op::IntWithin(a, b) if holds => {
        let Some(len) = self.range_at(from, *b) else {
          return Vec::new();
        };
        return vec![(self.first(*a), Range::new(0, (len.hi - 1).max(0)))];
      }
      _ => return Vec::new(),
    };
    let (Some(x), Some(y)) = (self.range_at(from, a), self.range_at(from, b)) else {
      return Vec::new();
    };
    let op = if holds { op } else { opposite(op) };
    let (min, max) = (i128::from(i64::MIN), i128::from(u64::MAX));
    // Without `not`, if that's an end.
    let but = |of: Range, not: Range| match not {
      Range { lo, hi } if lo != hi => of,
      Range { lo, .. } if lo == of.lo => Range::new(lo + 1, of.hi),
      Range { lo, .. } if lo == of.hi => Range::new(of.lo, lo - 1),
      _ => of,
    };
    let (of_a, of_b) = match op {
      CmpOp::Eq => (y, x),
      CmpOp::Ne => (but(x, y), but(y, x)),
      CmpOp::Lt => (Range::new(min, y.hi - 1), Range::new(x.lo + 1, max)),
      CmpOp::Le => (Range::new(min, y.hi), Range::new(x.lo, max)),
      CmpOp::Gt => (Range::new(y.lo + 1, max), Range::new(min, x.hi - 1)),
      CmpOp::Ge => (Range::new(y.lo, max), Range::new(min, x.hi)),
    };
    vec![(self.first(a), of_a), (self.first(b), of_b)]
  }

  /// What `op`, in `block`, gives `dest`.
  fn result(&self, block: usize, dest: Var, op: &Op, calls: &Value) -> Value {
    let kind = self.func.kind(dest);
    let int = |lo, hi| Value::Int(Range::new(lo, hi));
    match op {
      Op::NumConst(Num::Int(n)) if Range::of_kind(kind).is_some() => int(*n, *n),
      Op::Int(n) => int(i128::from(*n), i128::from(*n)),
      Op::ArrayLen(_) | Op::BytesLen(_) | Op::Map(MapOp::Len, _) => int(0, i128::from(i64::MAX)),
      Op::Map(MapOp::Find | MapOp::FindHashed, _) => int(-1, i128::from(u32::MAX)),
      Op::UnionTag(_) => int(0, i128::from(u32::MAX)),
      Op::Vector(VectorOp::Count, args) => match self.func.kind(args[0]) {
        Kind::Mask(count) => int(0, count.into()),
        _ => Value::any(kind),
      },
      Op::SameBits(v) => self.at(block, *v),
      Op::MakeObject { fields, .. } => {
        Value::Object(fields.iter().map(|v| self.at(block, *v)).collect())
      }
      Op::Field(v, i) => match &self.values[v.0 as usize] {
        Value::Never => Value::Never,
        // (A field that's any of its kind is an integer of any size, if it's one.)
        Value::Object(fields) => match fields.get(*i) {
          Some(Value::Any) | None => Value::any(kind),
          Some(field) => field.clone(),
        },
        _ => Value::any(kind),
      },
      Op::Call { func, .. } if *func == self.func.name && !self.func.coroutine => calls.clone(),
      Op::Convert(v) => {
        // (A number made of an integer is it exactly, unless it's huge.)
        let from = match self.ops.get(v) {
          Some(Op::IntToNumber(i)) => match self.at(block, *i) {
            Value::Int(r) if r.lo.abs().max(r.hi.abs()) > 1 << 53 => Value::Any,
            value => value,
          },
          _ => self.at(block, *v),
        };
        match (from, Range::of_kind(kind)) {
          (Value::Never, _) => Value::Never,
          (Value::Int(r), Some(all)) if r.within(all) => Value::Int(r),
          _ => Value::any(kind),
        }
      }
      // `~x`, which is as far from one end as `x` is from the other.
      Op::Arith(ArithOp::Xor, a, b) if self.is_all_ones(kind, *b) => {
        match (self.at(block, *a), Range::of_kind(kind)) {
          (Value::Never, _) => Value::Never,
          (Value::Int(x), Some(all)) => int(all.lo + all.hi - x.hi, all.lo + all.hi - x.lo),
          _ => Value::any(kind),
        }
      }
      Op::IntAdd(a, b) | Op::IntSub(a, b) | Op::Arith(_, a, b) => {
        let (x, y) = (self.at(block, *a), self.at(block, *b));
        let (Value::Int(x), Value::Int(y), Some(all)) = (&x, &y, Range::of_kind(kind)) else {
          return match (x, y) {
            (Value::Never, _) | (_, Value::Never) => Value::Never,
            _ => Value::any(kind),
          };
        };
        let arith = match op {
          Op::IntAdd(..) => ArithOp::Add,
          Op::IntSub(..) => ArithOp::Sub,
          Op::Arith(arith, ..) => *arith,
          _ => unreachable!("matched above"),
        };
        let exact = arithmetic(arith, *x, *y, all);
        if exact.within(all) {
          Value::Int(exact)
        } else if self.fits[block] == Some((arith, *a, *b)) {
          Value::Int(exact.meet(all).unwrap_or(all))
        } else {
          Value::Int(all)
        }
      }
      _ => Value::any(kind),
    }
  }

  /// Whether every bit of `v` is 1.
  fn is_all_ones(&self, kind: Kind, v: Var) -> bool {
    let most = Range::of_kind(kind)
      .filter(|all| all.lo == 0)
      .map(|all| all.hi);
    match self.ops.get(&v) {
      Some(Op::NumConst(Num::Int(n))) => *n == -1 || Some(*n) == most,
      _ => false,
    }
  }

  /// Whether block `from` can go this `way`, as far as is known.
  pub(crate) fn may_go(&self, from: usize, way: usize) -> bool {
    let Some((op, holds)) = self.condition(from, way) else {
      return true;
    };
    match op {
      Op::ArithOk(op @ (ArithOp::Add | ArithOp::Sub | ArithOp::Mul), a, b) if !holds => {
        let all = Range::of_kind(self.func.kind(*a));
        match (self.range_at(from, *a), self.range_at(from, *b), all) {
          (Some(x), Some(y), Some(all)) => !arithmetic(*op, x, y, all).within(all),
          _ => true,
        }
      }
      Op::Compare(op, a, b) => {
        let (Some(x), Some(y)) = (self.range_at(from, *a), self.range_at(from, *b)) else {
          return true;
        };
        match if holds { *op } else { opposite(*op) } {
          CmpOp::Eq => x.meet(y).is_some(),
          CmpOp::Ne => !(x.lo == x.hi && x == y),
          CmpOp::Lt => x.lo < y.hi,
          CmpOp::Le => x.lo <= y.hi,
          CmpOp::Gt => x.hi > y.lo,
          CmpOp::Ge => x.hi >= y.lo,
        }
      }
      _ => true,
    }
  }

  /// The arguments `func` calls itself with, joined.
  pub(crate) fn calls_itself_with(&self) -> Vec<Value> {
    let mut all = vec![Value::Never; self.func.params.len()];
    for b in &self.order {
      for inst in &self.func.block(*b).insts {
        match &inst.op {
          Op::Call { func, args } if *func == self.func.name => {
            for (all, arg) in all.iter_mut().zip(args) {
              *all = all.join(&self.at(b.0 as usize, *arg));
            }
          }
          _ => {}
        }
      }
    }
    all
  }
}

fn opposite(op: CmpOp) -> CmpOp {
  match op {
    CmpOp::Eq => CmpOp::Ne,
    CmpOp::Ne => CmpOp::Eq,
    CmpOp::Lt => CmpOp::Ge,
    CmpOp::Le => CmpOp::Gt,
    CmpOp::Gt => CmpOp::Le,
    CmpOp::Ge => CmpOp::Lt,
  }
}

/// What `x <op> y` can be, worked out exactly: a sum, difference or product may be outside
/// `all`, every value of the type. (A shift drops bits instead.)
fn arithmetic(op: ArithOp, x: Range, y: Range, all: Range) -> Range {
  let positive = x.lo >= 0 && y.lo >= 0;
  match op {
    ArithOp::Add => Range::new(x.lo + y.lo, x.hi + y.hi),
    ArithOp::Sub => Range::new(x.lo - y.hi, x.hi - y.lo),
    ArithOp::Mul => x.corners(y, i128::saturating_mul),
    ArithOp::Div if y.lo > 0 => x.corners(y, |x, y| x / y),
    // Nearer 0 than what's divided by, on the side of what's divided.
    ArithOp::Rem if y.lo > 0 => {
      let most = y.hi - 1;
      Range::new((-most).max(x.lo).min(0), most.min(x.hi).max(0))
    }
    ArithOp::And if positive => Range::new(0, x.hi.min(y.hi)),
    ArithOp::And if x.lo >= 0 => Range::new(0, x.hi),
    ArithOp::And if y.lo >= 0 => Range::new(0, y.hi),
    ArithOp::Or | ArithOp::Xor if positive => {
      let bits = 128 - x.hi.max(y.hi).leading_zeros();
      Range::new(0, (1 << bits) - 1)
    }
    ArithOp::Shl if positive && y.hi < 64 && x.hi << y.hi <= all.hi => {
      Range::new(x.lo << y.lo, x.hi << y.hi)
    }
    ArithOp::Shr if positive && y.hi < 64 => Range::new(x.lo >> y.hi, x.hi >> y.lo),
    _ => all,
  }
}
