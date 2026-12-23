//! One question after a block of rounds, in place of an overflow check each time round:
//!
//! ```text
//! for x in xs |0| |sum| if x > limit { sum + x } else { sum }
//! ```
//!
//! Whether this overflows depends on what's in `xs`, so it can't be asked ahead (see `ahead`). In
//! place of that, the loop goes round 1,024 times with nothing stopping it, noting how big the
//! numbers were. From that, the most that anything could have come to is worked out. If it fits,
//! so did everything. If it may not have, the loop as it was goes on from where those rounds
//! started, and stops just as it would have, if it does. LLVM can do several rounds at a time of
//! one that nothing stops (see docs/design/cheaper-checks.md).
//!
//! It may make a new array, too: going over rounds again writes the same places. Not one that
//! grows as it goes, as that of a loop with a `where` does.
//!
//! A *size* is at least as much as a number is from 0, either way. They're worked out in `i64`s,
//! with a question of whether each fits.
//!
//! Run after `check_ahead`, which asks once and not once a block, and before the ownership pass.

use std::collections::{HashMap, HashSet};

use tycheck::typed_hir::{Num, NumTy};

use super::ahead::{add, field_kinds, is_light};
use super::effects::Loops;
use super::merge::{rename, var};
use super::ranges::Range;
use super::{ArithOp, Block, BlockId, CmpOp, Function, Inst, Kind, Op, Program};
use super::{Target, Terminator, Var};

/// The most instructions of a loop that's made twice.
const MOST_COPIED: usize = 60;
/// How many rounds there are between questions.
const ROUNDS: i64 = 1024;
/// The fewest rounds of a loop that it's worth it for, and of one with 64-bit numbers.
const FEWEST: i64 = 32;
const FEWEST_WIDE: i64 = 128;

const SIZE: Kind = Kind::Num(NumTy::I64);

pub(crate) fn check_after(program: &mut Program) {
  for f in &mut program.functions {
    check_loops(f);
  }
  check_loops(&mut program.main);
}

fn check_loops(func: &mut Function) {
  let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
  if !insts.any(|i| matches!(i.op, Op::ArithOk(..))) {
    return;
  }
  // (Each adds blocks, but changes none of another loop's, as only innermost ones are found.)
  let loops = Loops::of(func);
  let counted = loops.innermost_counted();
  let found: Vec<Found> = counted.filter_map(|(h, i)| find(func, h, i)).collect();
  for found in found {
    rewrite(func, found);
  }
}

/// A size, by what it's worked out from. The others are by their place, and come before it.
#[derive(Clone, PartialEq)]
enum Size {
  Known(i64),
  /// Of a number from before the loop, or a running value that's never changed.
  Own(Var),
  /// Of the loop's index, in any round of the block.
  Index,
  /// Of all that a number in the loop was, by its place in `Found::seen`.
  Seen(usize),
  Sum(usize, usize),
  Product(usize, usize),
  /// The bigger.
  Most(usize, usize),
}

struct Found {
  head: usize,
  /// The block it's come to from.
  before: usize,
  blocks: Vec<usize>,
  /// The one that goes round again.
  last: usize,
  /// Its overflow checks, and those of its index.
  checks: HashSet<Var>,
  /// Where its index is among what it's given, and what that stays below.
  at: usize,
  limit: Var,
  /// What's as long as its index has to be within: a length, or what gives one.
  lengths: Vec<Result<Var, Op>>,
  fewest: i64,
  /// The numbers to note the size of, each in a block that every round goes through.
  seen: Vec<(Var, usize)>,
  sizes: Vec<Size>,
  /// The most that each of these sizes may be.
  fits: Vec<(usize, i64)>,
  sums: Vec<Total>,
}

/// A running value that's only added to: which of what the loop is given, the way to it through
/// objects with the kind of each on the way, and the size of the most that a round adds.
struct Total {
  param: usize,
  path: Vec<(usize, Kind)>,
  added: usize,
  most: i64,
}

fn find(func: &Function, head: usize, inside: &HashSet<usize>) -> Option<Found> {
  let mut into: HashMap<usize, Vec<usize>> = HashMap::new();
  let order = func.reverse_postorder();
  for b in &order {
    for t in func.block(*b).term.targets() {
      let from = into.entry(t.block.0 as usize).or_default();
      from.push(b.0 as usize);
    }
  }
  // (One that was made twice already is come to from the questions ahead of it.)
  let (within, outside): (Vec<usize>, Vec<usize>) =
    into[&head].iter().partition(|b| inside.contains(b));
  let (&[last], &[before]) = (&within[..], &outside[..]) else {
    return None;
  };
  if !matches!(func.blocks[before].term, Terminator::Jump(_)) {
    return None;
  }
  let Terminator::Jump(again) = &func.blocks[last].term else {
    return None;
  };
  let Terminator::Branch {
    cond, otherwise, ..
  } = &func.blocks[head].term
  else {
    return None;
  };

  let insts = || inside.iter().flat_map(|b| &func.blocks[*b].insts);
  if insts().count() > MOST_COPIED || !insts().all(|i| is_light(func, &i.op)) {
    return None;
  }
  let made: HashMap<Var, (usize, &Op)> = inside
    .iter()
    .flat_map(|b| func.blocks[*b].insts.iter().map(move |i| (*b, i)))
    .filter_map(|(b, i)| Some((i.dest?, (b, &i.op))))
    .collect();
  let mut params: HashMap<Var, (usize, usize)> = HashMap::new();
  for b in inside {
    for (i, v) in func.blocks[*b].params.iter().enumerate() {
      params.insert(*v, (*b, i));
    }
  }
  // Nothing after the loop may read what's in it, but what it's given.
  let own = |v: &Var| made.contains_key(v) || params.contains_key(v);
  let given = &func.blocks[head].params;
  if otherwise.args.iter().any(|v| own(v) && !given.contains(v)) {
    return None;
  }
  let (_, Op::IntLt(count, limit)) = made.get(cond)? else {
    return None;
  };
  let at = given.iter().position(|p| p == count)?;

  // Its checks, which are the only ways out but its end.
  let mut index_checks = HashSet::new();
  let mut lengths = Vec::new();
  let mut stops = HashSet::new();
  let mut checks = HashMap::new();
  for b in inside {
    match &func.blocks[*b].term {
      Terminator::Jump(_) => {}
      Terminator::Branch {
        then, otherwise, ..
      } if *b == head => {
        let goes_in = |t: &Target| inside.contains(&(t.block.0 as usize));
        if !goes_in(then) || goes_in(otherwise) {
          return None;
        }
      }
      Terminator::Branch {
        cond,
        then,
        otherwise,
      } => {
        let goes_in = |t: &Target| inside.contains(&(t.block.0 as usize));
        match made.get(cond) {
          Some((_, Op::ArithOk(op, x, y))) if goes_in(then) && !goes_in(otherwise) => {
            checks.insert(*cond, (*op, *x, *y));
            stops.insert(otherwise.block.0 as usize);
          }
          Some((_, Op::IntWithin(i, length)))
            if i == count && goes_in(then) && !goes_in(otherwise) =>
          {
            let length = match made.get(length) {
              Some((_, op @ (Op::ArrayLen(of) | Op::BytesLen(of)))) if !own(of) => {
                Err((*op).clone())
              }
              None if !own(length) => Ok(*length),
              _ => return None,
            };
            index_checks.insert(*cond);
            stops.insert(otherwise.block.0 as usize);
            lengths.push(length);
          }
          _ if goes_in(then) && goes_in(otherwise) => {}
          _ => return None,
        }
      }
      _ => return None,
    }
  }
  // (A message says what the index was. That's from the loop as it was, which still has it.)
  let others = func.blocks.iter().enumerate();
  for (_, block) in others.filter(|(b, _)| !inside.contains(b) && !stops.contains(b)) {
    let reads = block.insts.iter().flat_map(|i| match &i.op {
      Op::DebugBind(_, v) => vec![*v],
      op => op.operands(),
    });
    if reads.chain(block.term.operands()).any(|v| own(&v)) {
      return None;
    }
  }
  let mut oks = insts().filter(|i| matches!(i.op, Op::ArithOk(..)));
  let mut reads = inside.iter().flat_map(|b| {
    let block = &func.blocks[*b];
    let insts = block.insts.iter().flat_map(|i| i.op.operands());
    let targets = block.term.targets().into_iter();
    insts.chain(targets.flat_map(|t| t.args.clone()))
  });
  if checks.is_empty()
    || !oks.all(|i| i.dest.is_some_and(|d| checks.contains_key(&d)))
    || reads.any(|v| checks.contains_key(&v) || index_checks.contains(&v))
  {
    return None;
  }

  // The blocks that every round goes through.
  let above = func.immediate_dominators(&order);
  let mut always = HashSet::from([last]);
  let mut b = last;
  while b != head {
    b = above[b]?;
    always.insert(b);
  }

  let kinds = field_kinds(func);
  let mut sizing = Sizing {
    func,
    head,
    given,
    again: &again.args,
    index: *count,
    into: &into,
    kinds: &kinds,
    made: &made,
    params: &params,
    always: &always,
    running: HashSet::new(),
    seen: Vec::new(),
    sizes: Vec::new(),
    known: HashMap::new(),
    fits: Vec::new(),
    added_in: HashSet::new(),
  };
  let order = order.iter().map(|b| b.0 as usize);
  sizing.find_running(order.filter(|b| inside.contains(b)))?;
  let mut left = Vec::new();
  for (op, x, y) in checks.values() {
    if sizing.running.contains(x) || sizing.running.contains(y) {
      left.push((*op, *x, *y));
    } else {
      sizing.sized(*op, *x, *y)?;
    }
  }
  let mut sums = Vec::new();
  for (param, p) in given.iter().enumerate() {
    if sizing.running.contains(p) {
      sizing.find_totals(param, &mut Vec::new(), func.kind(*p), &mut sums)?;
    }
  }
  // (Each is of one that's found, or it's of something that isn't kept.)
  if !left.iter().all(|c| sizing.added_in.contains(c)) {
    return None;
  }

  let is_wide = |v: &Var| matches!(func.kind(*v), Kind::Num(t) if t.bits() == 64);
  let wide = checks.values().any(|(_, x, _)| is_wide(x));
  // (Taking two of those apart to do them at a time isn't quicker.)
  let makes_objects = |op: &Op| match op {
    Op::ArrayInit(_, _, v) => !func.kind(*v).is_number() && func.kind(*v) != Kind::Bool,
    _ => false,
  };
  if wide && insts().any(|i| makes_objects(&i.op)) {
    return None;
  }
  let (seen, sizes, fits) = (sizing.seen, sizing.sizes, sizing.fits);
  let mut blocks: Vec<usize> = inside.iter().copied().collect();
  blocks.sort_unstable();
  Some(Found {
    head,
    before,
    blocks,
    last,
    checks: checks.into_keys().chain(index_checks).collect(),
    at,
    limit: *limit,
    lengths,
    fewest: if wide { FEWEST_WIDE } else { FEWEST },
    seen,
    sizes,
    fits,
    sums,
  })
}

/// Works out what the sizes of a loop's numbers are from.
struct Sizing<'f> {
  func: &'f Function,
  head: usize,
  /// What the loop is given, and what it's given to go round again.
  given: &'f [Var],
  again: &'f [Var],
  index: Var,
  into: &'f HashMap<usize, Vec<usize>>,
  /// What's in the objects of each kind, by its place.
  kinds: &'f HashMap<(Kind, usize), Kind>,
  made: &'f HashMap<Var, (usize, &'f Op)>,
  params: &'f HashMap<Var, (usize, usize)>,
  always: &'f HashSet<usize>,
  /// The values that depend on what another round did, but for the index.
  running: HashSet<Var>,
  seen: Vec<(Var, usize)>,
  sizes: Vec<Size>,
  known: HashMap<Var, usize>,
  fits: Vec<(usize, i64)>,
  /// The sums that were found to be of a total.
  added_in: HashSet<(ArithOp, Var, Var)>,
}

impl Sizing<'_> {
  /// Finds the running values. `None` if one is for anything but what it's next, as then rounds
  /// can't be done together.
  fn find_running(&mut self, order: impl Iterator<Item = usize>) -> Option<()> {
    for (p, next) in self.given.iter().zip(self.again) {
      if p != next && *p != self.index {
        self.running.insert(*p);
      }
    }
    for b in order {
      let func = self.func;
      let block = &func.blocks[b];
      if b != self.head {
        for (i, p) in block.params.iter().enumerate() {
          if self.given_to(b, i).iter().any(|v| self.running.contains(v)) {
            self.running.insert(*p);
          }
        }
      }
      for inst in &block.insts {
        let is = |v: &Var| self.running.contains(v);
        if let Op::ArrayInit(_, i, v) = &inst.op {
          // The same each time it's done: in the same place, with nothing that's counted.
          if *i != self.index || is(v) || !self.is_plain(func.kind(*v)) {
            return None;
          }
          continue;
        }
        if matches!(inst.op, Op::DebugBind(..)) || !inst.op.operands().iter().any(is) {
          continue;
        }
        let one = |x: &Var, y: &Var| func.kind(*x).is_integer() && is(x) != is(y);
        let fine = match &inst.op {
          Op::Field(..) | Op::MakeObject { .. } => true,
          Op::Arith(ArithOp::Sub, x, y) | Op::ArithOk(ArithOp::Sub, x, y) => one(x, y) && is(x),
          Op::Arith(ArithOp::Add | ArithOp::And | ArithOp::Or | ArithOp::Xor, x, y)
          | Op::ArithOk(ArithOp::Add, x, y) => one(x, y),
          _ => false,
        };
        if !fine {
          return None;
        }
        self.running.extend(inst.dest);
      }
      if let Terminator::Branch { cond, .. } = &block.term {
        if self.running.contains(cond) && !self.is_check(*cond) {
          return None;
        }
      }
    }
    Some(())
  }

  /// Whether it's a number or a boolean, or an object that's known to have nothing else in it. All
  /// that an object has is known only from where one is made: `kinds` may lack what isn't read.
  fn is_plain(&self, kind: Kind) -> bool {
    let func = self.func;
    if kind.is_number() || kind == Kind::Bool {
      return true;
    }
    let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
    let made = insts.find_map(|i| match &i.op {
      Op::MakeObject { fields, .. } if func.kind(i.dest?) == kind => Some(fields),
      _ => None,
    });
    made.is_some_and(|fields| fields.iter().all(|f| self.is_plain(func.kind(*f))))
  }

  fn fields(&self, kind: Kind) -> Vec<(usize, Kind)> {
    let field = |i| Some((i, *self.kinds.get(&(kind, i))?));
    (0..).map_while(field).collect()
  }

  fn is_check(&self, v: Var) -> bool {
    matches!(self.made.get(&v), Some((_, Op::ArithOk(..))))
  }

  /// What the `i`th that `block` is given can be.
  fn given_to(&self, block: usize, i: usize) -> Vec<Var> {
    let from = self.into[&block].iter().collect::<HashSet<_>>().into_iter();
    let targets = from.flat_map(|b| self.func.blocks[*b].term.targets());
    let to = targets.filter(|t| t.block.0 as usize == block);
    to.map(|t| t.args[i]).collect()
  }

  fn size(&mut self, size: Size) -> usize {
    let at = self.sizes.iter().position(|s| *s == size);
    at.unwrap_or_else(|| {
      self.sizes.push(size);
      self.sizes.len() - 1
    })
  }

  /// The size of what `x <op> y` makes, which is to fit.
  fn sized(&mut self, op: ArithOp, x: Var, y: Var) -> Option<usize> {
    let kind = self.func.kind(x);
    let Kind::Num(t) = kind else { return None };
    // (For which of the two is bigger, sizes say nothing.)
    if !t.is_int() || (op == ArithOp::Sub && !t.is_signed()) {
      return None;
    }
    let (a, b) = (self.of(x)?, self.of(y)?);
    let size = match op {
      ArithOp::Add | ArithOp::Sub => Size::Sum(a, b),
      ArithOp::Mul => {
        // (There's no doing several of these at a time.)
        let known = |s: usize| matches!(self.sizes[s], Size::Known(_));
        if t.bits() == 64 && !known(a) && !known(b) {
          return None;
        }
        Size::Product(a, b)
      }
      _ => return None,
    };
    let size = self.size(size);
    self.fit(size, most_of(kind)?);
    Some(size)
  }

  fn fit(&mut self, size: usize, most: i64) {
    if most < i64::MAX && !self.fits.contains(&(size, most)) {
      self.fits.push((size, most));
    }
  }

  /// The size of a value that isn't a running one.
  fn of(&mut self, v: Var) -> Option<usize> {
    if let Some(size) = self.known.get(&v) {
      return Some(*size);
    }
    if self.running.contains(&v) {
      return None;
    }
    let kind = self.func.kind(v);
    let whole = Range::of_kind(kind)?;
    let size = match (self.made.get(&v), self.params.get(&v)) {
      _ if v == self.index => self.size(Size::Index),
      (None, None) => match self.constant(v) {
        Some(n) => self.size(Size::Known(n)),
        None => self.size(Size::Own(v)),
      },
      // (One that's never changed.)
      (_, Some((block, _))) if *block == self.head => self.size(Size::Own(v)),
      (Some((_, op)), _) => match op {
        Op::NumConst(_) | Op::Int(_) => {
          let n = self.constant(v)?;
          self.size(Size::Known(n))
        }
        Op::Arith(op @ (ArithOp::Add | ArithOp::Mul), x, y) => self.sized(*op, *x, *y)?,
        Op::Arith(ArithOp::Sub, x, y) if whole.lo < 0 => self.sized(ArithOp::Sub, *x, *y)?,
        Op::Arith(ArithOp::Div, x, by) if self.constant(*by).is_some_and(|n| n > 0) => {
          self.of(*x)?
        }
        Op::Arith(ArithOp::Rem, _, by) if self.constant(*by).is_some_and(|n| n > 0) => {
          let by = self.constant(*by)?;
          self.size(Size::Known(by))
        }
        Op::Convert(x) if Range::of_kind(self.func.kind(*x)).is_some() => {
          let from = Range::of_kind(self.func.kind(*x))?;
          // One below 0 is another number if it's made unsigned.
          if from.lo < whole.lo && whole.lo == 0 {
            return None;
          }
          let size = self.of(*x)?;
          if from.hi > whole.hi {
            self.fit(size, i64::try_from(whole.hi).ok()?);
          }
          size
        }
        _ => self.look_at(v)?,
      },
      (_, Some(_)) => self.look_at(v)?,
    };
    self.known.insert(v, size);
    Some(size)
  }

  /// The size of what's added to a running value. One that was made an `i64` from less has room for
  /// a block of rounds however big it is, so there's no need to look at it.
  fn of_added(&mut self, v: Var) -> Option<usize> {
    let bits = |v: Var| match self.func.kind(v) {
      Kind::Num(t) if t.is_int() => Some(t.bits()),
      _ => None,
    };
    if let (Some((_, Op::Convert(x))), Some(64)) = (self.made.get(&v), bits(v)) {
      let signed = Range::of_kind(self.func.kind(v)).is_some_and(|r| r.lo < 0);
      if let Some(from @ (8 | 16 | 32)) = bits(*x).filter(|_| signed) {
        return Some(self.size(Size::Known(1 << from)));
      }
    }
    self.of(v)
  }

  /// The size of what's only known by looking at it, each time round.
  fn look_at(&mut self, v: Var) -> Option<usize> {
    let Kind::Num(t) = self.func.kind(v) else {
      return None;
    };
    if !t.is_int() {
      return None;
    }
    // (One that's never far from 0, such as a byte. In a sum of its own kind it'd be too far.)
    let widened = |i: &Inst| matches!(i.op, Op::Convert(x) if x == v);
    let mut insts = self.func.blocks.iter().flat_map(|b| &b.insts);
    if t.bits() == 8 && insts.any(widened) {
      return Some(self.size(Size::Known(1 << 8)));
    }
    let block = match (self.made.get(&v), self.params.get(&v)) {
      (Some((b, _)), _) | (_, Some((b, _))) => *b,
      _ => return None,
    };
    if !self.always.contains(&block) {
      return None;
    }
    self.seen.push((v, block));
    Some(self.size(Size::Seen(self.seen.len() - 1)))
  }

  /// The size of the integer `v` always is.
  fn constant(&self, v: Var) -> Option<i64> {
    let mut insts = self.func.blocks.iter().flat_map(|b| &b.insts);
    let n = match insts.find(|i| i.dest == Some(v)).map(|i| &i.op) {
      Some(Op::NumConst(Num::Int(n))) => *n,
      Some(Op::Int(n)) => i128::from(*n),
      _ => return None,
    };
    i64::try_from(n.abs()).ok()
  }

  /// Finds how each number of the running value `param` changes, along `path` if it's an object.
  fn find_totals(
    &mut self,
    param: usize,
    path: &mut Vec<(usize, Kind)>,
    kind: Kind,
    totals: &mut Vec<Total>,
  ) -> Option<()> {
    if !kind.is_number() && kind != Kind::Bool {
      let fields = self.fields(kind);
      if fields.is_empty() {
        // Such as an array that's written to, which has to be the same one.
        let steps: Vec<usize> = path.iter().map(|(i, _)| *i).collect();
        let from = (self.given[param], &steps[..]);
        let added = self.added(self.again[param], &steps, from)?;
        return added.is_none().then_some(());
      }
      for (i, kind) in fields {
        path.push((i, kind));
        self.find_totals(param, path, kind, totals)?;
        path.pop();
      }
      return Some(());
    }
    let steps: Vec<usize> = path.iter().map(|(i, _)| *i).collect();
    let from = (self.given[param], &steps[..]);
    match self.added(self.again[param], &steps, from) {
      Some(None) => {}
      Some(Some(added)) => totals.push(Total {
        param,
        path: path.clone(),
        added,
        most: most_of(kind)?,
      }),
      None if self.is_bitwise(self.again[param], &steps, from) => {}
      None => return None,
    }
    Some(())
  }

  /// The most that a round adds to `from`, if `v` is what comes of it: `Some(None)` if nothing.
  /// `None` if it's something else.
  fn added(&mut self, v: Var, path: &[usize], from: (Var, &[usize])) -> Option<Option<usize>> {
    if (v, path) == from {
      return Some(None);
    }
    match (self.made.get(&v), self.params.get(&v)) {
      (Some((_, op)), _) => match (op, path) {
        (Op::Field(of, i), _) => {
          let path: Vec<usize> = std::iter::once(*i).chain(path.iter().copied()).collect();
          self.added(*of, &path, from)
        }
        (Op::MakeObject { fields, .. }, [i, rest @ ..]) => self.added(*fields.get(*i)?, rest, from),
        (Op::Arith(op @ (ArithOp::Add | ArithOp::Sub), x, y), []) => {
          let (running, other) = match self.running.contains(x) {
            true => (*x, *y),
            false => (*y, *x),
          };
          let before = self.added(running, &[], from)?;
          let more = self.of_added(other)?;
          self.added_in.insert((*op, *x, *y));
          Some(Some(match before {
            None => more,
            Some(before) => self.size(Size::Sum(before, more)),
          }))
        }
        _ => None,
      },
      (_, Some((block, i))) if *block != self.head => {
        let mut most: Option<usize> = None;
        for given in self.given_to(*block, *i) {
          let added = self.added(given, path, from)?;
          most = match (most, added) {
            (Some(a), Some(b)) if a != b => Some(self.size(Size::Most(a, b))),
            (a, b) => a.or(b),
          };
        }
        Some(most)
      }
      _ => None,
    }
  }

  /// Whether `v` is `from` with nothing done to it but bitwise operators, none of which can
  /// overflow.
  fn is_bitwise(&self, v: Var, path: &[usize], from: (Var, &[usize])) -> bool {
    if (v, path) == from {
      return true;
    }
    match (self.made.get(&v), self.params.get(&v)) {
      (Some((_, op)), _) => match (op, path) {
        (Op::Field(of, i), _) => {
          let path: Vec<usize> = std::iter::once(*i).chain(path.iter().copied()).collect();
          self.is_bitwise(*of, &path, from)
        }
        (Op::MakeObject { fields, .. }, [i, rest @ ..]) => fields
          .get(*i)
          .is_some_and(|f| self.is_bitwise(*f, rest, from)),
        (Op::Arith(ArithOp::And | ArithOp::Or | ArithOp::Xor, x, y), []) => {
          let running = if self.running.contains(x) { x } else { y };
          self.is_bitwise(*running, &[], from)
        }
        _ => false,
      },
      (_, Some((block, i))) if *block != self.head => {
        let given = self.given_to(*block, *i);
        given.iter().all(|v| self.is_bitwise(*v, path, from))
      }
      _ => false,
    }
  }
}

/// The most that an integer of `kind` is, or that an `i64` is if that's less.
fn most_of(kind: Kind) -> Option<i64> {
  let most = Range::of_kind(kind)?.hi;
  Some(i64::try_from(most).unwrap_or(i64::MAX))
}

/// Questions, each in a block of its own, that go somewhere else at the first that's false.
struct Questions {
  /// The block that what's next goes in.
  at: usize,
  insts: Vec<Inst>,
  no: Target,
}

impl Questions {
  fn add(&mut self, func: &mut Function, kind: Kind, op: Op) -> Var {
    add(func, &mut self.insts, kind, op)
  }

  fn number(&mut self, func: &mut Function, kind: Kind, n: i64) -> Var {
    self.add(func, kind, Op::NumConst(Num::Int(n.into())))
  }

  fn ask(&mut self, func: &mut Function, op: Op) {
    let cond = self.add(func, Kind::Bool, op);
    let next = func.blocks.len();
    func.blocks.push(Block::empty());
    let block = &mut func.blocks[self.at];
    block.insts.append(&mut self.insts);
    block.term = Terminator::Branch {
      cond,
      then: to(next, Vec::new()),
      otherwise: self.no.clone(),
    };
    self.at = next;
  }

  /// Ends with where to go if all were true.
  fn end(mut self, func: &mut Function, yes: Target) {
    let block = &mut func.blocks[self.at];
    block.insts.append(&mut self.insts);
    block.term = Terminator::Jump(yes);
  }

  /// `a <op> b` of two sizes, which is to fit.
  fn both(&mut self, func: &mut Function, op: ArithOp, a: Var, b: Var) -> Var {
    self.ask(func, Op::ArithOk(op, a, b));
    self.add(func, SIZE, Op::Arith(op, a, b))
  }

  fn bigger(&mut self, func: &mut Function, a: Var, b: Var) -> Var {
    let is = self.add(func, Kind::Bool, Op::Compare(CmpOp::Gt, a, b));
    self.add(func, SIZE, Op::Choose(is, a, b))
  }

  /// Any integer as an `i64`, if it is one.
  fn widened(&mut self, func: &mut Function, v: Var) -> Var {
    let kind = func.kind(v);
    if kind == Kind::Num(NumTy::U64) {
      let most = self.number(func, kind, i64::MAX);
      self.ask(func, Op::Compare(CmpOp::Le, v, most));
    }
    match kind == SIZE {
      true => v,
      false => self.add(func, SIZE, Op::Convert(v)),
    }
  }

  fn size_of(&mut self, func: &mut Function, v: Var) -> Var {
    let wide = self.widened(func, v);
    let zero = self.number(func, SIZE, 0);
    let other = self.both(func, ArithOp::Sub, zero, wide);
    self.bigger(func, wide, other)
  }

  fn at_most(&mut self, func: &mut Function, size: Var, most: i64) {
    if most < i64::MAX {
      let most = self.number(func, SIZE, most);
      self.ask(func, Op::Compare(CmpOp::Le, size, most));
    }
  }
}

fn to(block: usize, args: Vec<Var>) -> Target {
  Target {
    block: BlockId(block as u32),
    args,
  }
}

fn empty(func: &mut Function) -> usize {
  func.blocks.push(Block::empty());
  func.blocks.len() - 1
}

fn rewrite(func: &mut Function, found: Found) {
  let Terminator::Jump(entry) = func.blocks[found.before].term.clone() else {
    unreachable!("found by its jump to the loop");
  };
  let start = entry.args[found.at];

  // Ahead of it all: whether there are enough rounds. (A range longer than an `Int` holds gives
  // less than 0.)
  let mut insts = Vec::new();
  let length = Op::IntSub(found.limit, start);
  let length = add(func, &mut insts, Kind::Int, length);
  let few = add(func, &mut insts, Kind::Int, Op::Int(found.fewest - 1));
  let mut enough = add(func, &mut insts, Kind::Bool, Op::IntLt(few, length));
  // And that its index is within what it's to be, in every round.
  let mut also = |func: &mut Function, insts: &mut Vec<Inst>, is: Var| {
    enough = add(func, insts, Kind::Bool, Op::Choose(enough, is, enough));
  };
  for (i, length) in found.lengths.iter().enumerate() {
    if i == 0 {
      let below = add(func, &mut insts, Kind::Int, Op::Int(-1));
      let is = add(func, &mut insts, Kind::Bool, Op::IntLt(below, start));
      also(func, &mut insts, is);
    }
    let length = match length {
      Ok(v) => *v,
      Err(op) => add(func, &mut insts, Kind::Int, op.clone()),
    };
    let over = add(func, &mut insts, Kind::Bool, Op::IntLt(length, found.limit));
    let is = add(func, &mut insts, Kind::Bool, Op::Not(over));
    also(func, &mut insts, is);
  }
  let outer = empty(func);
  func.blocks[found.before].insts.extend(insts);
  func.blocks[found.before].term = Terminator::Branch {
    cond: enough,
    then: to(outer, entry.args.clone()),
    otherwise: entry,
  };

  // Where each block of rounds starts, or it ends.
  let given = func.blocks[found.head].params.clone();
  let was: Vec<Var> = given.iter().map(|p| var(func, func.kind(*p))).collect();
  let from = was[found.at];
  let Terminator::Branch { otherwise: end, .. } = &func.blocks[found.head].term else {
    unreachable!("found by its condition");
  };
  let mut end = end.clone();
  for v in &mut end.args {
    if let Some(i) = given.iter().position(|p| p == v) {
      *v = was[i];
    }
  }
  let mut insts = Vec::new();
  let more = Op::IntLt(from, found.limit);
  let more = add(func, &mut insts, Kind::Bool, more);
  let begin = empty(func);
  func.blocks[outer] = Block {
    params: was.clone(),
    insts,
    term: Terminator::Branch {
      cond: more,
      then: to(begin, Vec::new()),
      otherwise: end,
    },
  };

  let mut insts = Vec::new();
  let left = Op::IntSub(found.limit, from);
  let left = add(func, &mut insts, Kind::Int, left);
  let rounds = add(func, &mut insts, Kind::Int, Op::Int(ROUNDS));
  let short = add(func, &mut insts, Kind::Bool, Op::IntLt(left, rounds));
  let full = add(func, &mut insts, Kind::Int, Op::IntAdd(from, rounds));
  let stop = Op::Choose(short, found.limit, full);
  let stop = add(func, &mut insts, Kind::Int, stop);
  let mut args = was.clone();
  for (v, _) in &found.seen {
    let kind = func.kind(*v);
    let none = Op::NumConst(Num::Int(0));
    args.push(add(func, &mut insts, kind, none));
  }

  let after = empty(func);
  let (inner, now, seen) = copy_noting(func, &found, stop, after);
  func.blocks[begin].insts = insts;
  func.blocks[begin].term = Terminator::Jump(to(inner, args));

  // Whether all of it fitted.
  let mut asks = Questions {
    at: after,
    insts: Vec::new(),
    no: to(found.head, was.clone()),
  };
  let mut sizes: Vec<Var> = Vec::new();
  for size in &found.sizes {
    let size = match size {
      Size::Known(n) => asks.number(func, SIZE, *n),
      Size::Own(v) => {
        let at = given.iter().position(|p| p == v);
        asks.size_of(func, at.map_or(*v, |i| was[i]))
      }
      Size::Index => {
        let (a, b) = (asks.size_of(func, from), asks.size_of(func, stop));
        asks.bigger(func, a, b)
      }
      Size::Seen(i) => {
        // (The bits are at least as much as what they were noted from, read as a number.)
        let size = asks.widened(func, seen[*i]);
        let zero = asks.number(func, SIZE, 0);
        asks.ask(func, Op::Compare(CmpOp::Ge, size, zero));
        size
      }
      Size::Sum(a, b) => asks.both(func, ArithOp::Add, sizes[*a], sizes[*b]),
      Size::Product(a, b) => asks.both(func, ArithOp::Mul, sizes[*a], sizes[*b]),
      Size::Most(a, b) => asks.bigger(func, sizes[*a], sizes[*b]),
    };
    sizes.push(size);
  }
  for (size, most) in &found.fits {
    asks.at_most(func, sizes[*size], *most);
  }
  for total in &found.sums {
    let mut v = was[total.param];
    for (i, kind) in &total.path {
      v = asks.add(func, *kind, Op::Field(v, *i));
    }
    let start = asks.size_of(func, v);
    let rounds = asks.add(func, Kind::Int, Op::IntSub(stop, from));
    let rounds = asks.widened(func, rounds);
    let added = asks.both(func, ArithOp::Mul, sizes[total.added], rounds);
    let whole = asks.both(func, ArithOp::Add, start, added);
    asks.at_most(func, whole, total.most);
  }
  let mut args = now;
  args[found.at] = stop;
  asks.end(func, to(outer, args));
}

/// The loop again, going on from each check as if it held, up to `stop`, and then to `after`. It
/// notes how big numbers are as it goes. Gives where it starts, and its names for what it's given
/// and what it noted.
fn copy_noting(
  func: &mut Function,
  found: &Found,
  stop: Var,
  after: usize,
) -> (usize, Vec<Var>, Vec<Var>) {
  let first = func.blocks.len();
  let places = found.blocks.iter().enumerate();
  let place: HashMap<usize, usize> = places.map(|(i, b)| (*b, first + i)).collect();
  let seen: Vec<Var> = found
    .seen
    .iter()
    .map(|(v, _)| var(func, func.kind(*v)))
    .collect();
  let mut noted = seen.clone();
  let mut new: HashMap<Var, Var> = HashMap::new();
  for b in &found.blocks {
    let mut block = func.blocks[*b].clone();
    if let Terminator::Branch {
      cond,
      then,
      otherwise,
    } = &mut block.term
    {
      if *b == found.head {
        *otherwise = to(after, Vec::new());
        let ends = block.insts.iter_mut().find(|i| i.dest == Some(*cond));
        if let Some(Op::IntLt(_, limit)) = ends.map(|i| &mut i.op) {
          *limit = stop;
        }
      } else if found.checks.contains(cond) {
        block.term = Terminator::Jump(then.clone());
      }
    }
    let is_check = |i: &Inst| i.dest.is_some_and(|d| found.checks.contains(&d));
    block.insts.retain(|i| !is_check(i));
    for (i, (v, _)) in found.seen.iter().enumerate().filter(|(_, s)| s.1 == *b) {
      noted[i] = note(func, &mut block.insts, *v, seen[i]);
    }
    let dests = block.insts.iter_mut().filter_map(|i| i.dest.as_mut());
    for v in block.params.iter_mut().chain(dests) {
      let now = var(func, func.kind(*v));
      new.insert(*v, now);
      *v = now;
    }
    for t in block.term.targets_mut() {
      if let Some(b) = place.get(&(t.block.0 as usize)) {
        t.block = BlockId(*b as u32);
      }
    }
    func.blocks.push(block);
  }
  let Terminator::Jump(again) = &mut func.blocks[place[&found.last]].term else {
    unreachable!("found by its jump back");
  };
  again.args.extend(&noted);
  rename(func, first, |v| *v = new.get(v).copied().unwrap_or(*v));
  let head = place[&found.head];
  let now = func.blocks[head].params.clone();
  func.blocks[head].params.extend(&seen);
  (head, now, seen)
}

/// Adds how big `v` is to `seen`, at the end of a block that has it. For one that may be below 0,
/// it's the bits that aren't the same as the next: `x ^ (x << 1)`. The first of those from the
/// top is worth at least as much as `x` is from 0.
fn note(func: &mut Function, insts: &mut Vec<Inst>, v: Var, seen: Var) -> Var {
  let kind = func.kind(v);
  let mut bits = v;
  if Range::of_kind(kind).is_some_and(|r| r.lo < 0) {
    let one = add(func, insts, kind, Op::NumConst(Num::Int(1)));
    let twice = add(func, insts, kind, Op::Arith(ArithOp::Shl, v, one));
    bits = add(func, insts, kind, Op::Arith(ArithOp::Xor, v, twice));
  }
  add(func, insts, kind, Op::Arith(ArithOp::Or, seen, bits))
}
