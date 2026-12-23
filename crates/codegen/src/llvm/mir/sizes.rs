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
//! Mostly, how big the numbers may be is picked ahead of the rounds, so that noting whether they
//! were takes less (see `Room`). If two of them are multiplied, they're tried as small ones first,
//! which a processor multiplies quicker (see `Way::Small`).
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
  /// Whether room is made for the numbers ahead (see `Room`), and not asked for after.
  has_room: bool,
  /// Where the running value is added to in every round: what each makes, and which number that
  /// was seen it adds, or takes away. Empty if it isn't that alone.
  added_to: Vec<(Var, usize, bool)>,
  /// The products of two numbers that are seen, and what each number in one is to be below for
  /// `Way::Small`. None if there's no such product.
  products: HashSet<Var>,
  below: Vec<Option<i64>>,
  /// Whether numbers too big for that are worth doing with `Way::Bits`.
  has_bits: bool,
}

/// How big the numbers of a block of rounds were is noted in one of these ways.
#[derive(Clone, Copy, PartialEq)]
enum Way {
  /// By which of their bits aren't the same as the next.
  Bits,
  /// By whether they were within the room there was, which is made ahead (see `Room`).
  Room,
  /// Only for numbers that aren't below 0, by which of their bits are set. Those that are
  /// multiplied have to be small enough for a processor to do it in one instruction, several at a
  /// time: from 0 to 2^15 for numbers of 32 bits, and to 2^32 for those of 64.
  Small,
}

/// The most bits that both numbers may have for that, in a product of this many.
fn small_bits(bits: u32) -> Option<u32> {
  match bits {
    32 => Some(15),
    64 => Some(32),
    _ => None,
  }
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
  let found = Found {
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
    has_room: false,
    added_to: Vec::new(),
    products: HashSet::new(),
    below: Vec::new(),
    has_bits: true,
  };
  let (products, below, has_bits) = small_products(func, insts(), &sizing.known, &found);
  let signed = |(v, _): &(Var, usize)| Range::of_kind(func.kind(*v)).is_some_and(|r| r.lo < 0);
  let needs = found.needs_seen();
  // (How to share it between two that are multiplied isn't known.)
  let shared = |s: &Size| matches!(s, Size::Product(a, b) if needs[*a] && needs[*b]);
  let has_room =
    !found.seen.is_empty() && found.seen.iter().all(signed) && !found.sizes.iter().any(shared);
  let added_to = match &found.sums[..] {
    [total] if has_room && total.path.is_empty() => {
      let ends = (again.args[total.param], given[total.param]);
      added_to(
        ends,
        &sizing.running,
        &found.seen,
        &made,
        &params,
        &into,
        func,
      )
      .unwrap_or_default()
    }
    _ => Vec::new(),
  };
  Some(Found {
    has_room,
    added_to,
    products,
    below,
    has_bits,
    ..found
  })
}

/// `Found::products`, `Found::below` and `Found::has_bits`.
fn small_products<'f>(
  func: &Function,
  insts: impl Iterator<Item = &'f Inst>,
  known: &HashMap<Var, usize>,
  found: &Found,
) -> (HashSet<Var>, Vec<Option<i64>>, bool) {
  let mut products = HashSet::new();
  let mut below: Vec<Option<i64>> = vec![None; found.seen.len()];
  let mut has_bits = true;
  for inst in insts {
    let (Some(dest), Op::Arith(ArithOp::Mul, x, y)) = (inst.dest, &inst.op) else {
      continue;
    };
    let Kind::Num(t) = func.kind(dest) else {
      continue;
    };
    let seen = |v: &Var| match found.sizes[*known.get(v)?] {
      Size::Seen(i) => Some(i),
      _ => None,
    };
    let (Some(a), Some(b), Some(bits)) = (seen(x), seen(y), small_bits(t.bits())) else {
      continue;
    };
    products.insert(dest);
    for i in [a, b] {
      let most = 1 << bits;
      below[i] = Some(below[i].map_or(most, |now| now.min(most)));
    }
    has_bits &= t.bits() < 64;
  }
  (products, below, has_bits)
}

/// Goes back from what a round makes of a running value to what it was, through what's the same in
/// every round: `Found::added_to`. `None` if it's not the same in every round.
fn added_to(
  (mut v, start): (Var, Var),
  running: &HashSet<Var>,
  seen: &[(Var, usize)],
  made: &HashMap<Var, (usize, &Op)>,
  params: &HashMap<Var, (usize, usize)>,
  into: &HashMap<usize, Vec<usize>>,
  func: &Function,
) -> Option<Vec<(Var, usize, bool)>> {
  let is_seen = |v: Var| seen.iter().position(|(s, _)| *s == v);
  let mut found = Vec::new();
  while v != start {
    if let Some((block, i)) = params.get(&v) {
      let from = into[block]
        .iter()
        .flat_map(|b| func.blocks[*b].term.targets());
      let mut given = from
        .filter(|t| t.block.0 as usize == *block)
        .map(|t| t.args[*i]);
      v = given.next()?;
      if given.any(|other| other != v) {
        return None;
      }
      continue;
    }
    let (_, Op::Arith(op @ (ArithOp::Add | ArithOp::Sub), x, y)) = made.get(&v)? else {
      return None;
    };
    let (of, other) = match running.contains(x) {
      true => (*x, *y),
      false => (*y, *x),
    };
    if let Some(i) = is_seen(other) {
      found.push((v, i, *op == ArithOp::Sub));
    }
    v = of;
  }
  Some(found)
}

impl Found {
  /// Which sizes are worked out from what's seen in the loop.
  fn needs_seen(&self) -> Vec<bool> {
    let mut needs: Vec<bool> = Vec::new();
    for size in &self.sizes {
      needs.push(match size {
        Size::Known(_) | Size::Own(_) | Size::Index => false,
        Size::Seen(_) => true,
        Size::Sum(a, b) | Size::Product(a, b) | Size::Most(a, b) => needs[*a] || needs[*b],
      });
    }
    needs
  }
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
        // (There's no doing several of these at a time.
        // But of small ones there is, if they're looked at.)
        let known = |s: usize| matches!(self.sizes[s], Size::Known(_));
        let seen = |s: usize| matches!(self.sizes[s], Size::Seen(_));
        if t.bits() == 64 && !known(a) && !known(b) && !(seen(a) && seen(b)) {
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
  let outer = if found.products.is_empty() {
    let way = if found.has_room { Way::Room } else { Way::Bits };
    rounds_of(func, &found, way, found.head)
  } else {
    // Once one is too big or below 0, others are likely to be, so there's no going back.
    let otherwise = match found.has_bits {
      true => rounds_of(func, &found, Way::Bits, found.head),
      false => found.head,
    };
    rounds_of(func, &found, Way::Small, otherwise)
  };
  func.blocks[found.before].insts.extend(insts);
  func.blocks[found.before].term = Terminator::Branch {
    cond: enough,
    then: to(outer, entry.args.clone()),
    otherwise: entry,
  };
}

/// The loop in blocks of rounds, noting how big numbers are in one `way`. Gives where it starts,
/// which is given what the loop is. It goes on at `if_big`, given the same, from the start of a
/// block with a number that's too big for that, and at the loop as it was if something else may
/// not have fitted.
fn rounds_of(func: &mut Function, found: &Found, way: Way, if_big: usize) -> usize {
  // Where each block of rounds starts, or it ends.
  let outer = empty(func);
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
  let no = to(found.head, was.clone());
  let rounds = Rounds {
    was: &was,
    from,
    stop,
  };
  if way != Way::Room {
    let (inner, now, seen) = copy_noting(func, found, stop, after, way, &[]);
    func.blocks[begin].insts = insts;
    func.blocks[begin].term = Terminator::Jump(to(inner, args));

    let mut asks = Questions::new(after, Vec::new(), to(if_big, was.clone()));
    let mut seen_sizes = Vec::new();
    for (i, seen) in seen.into_iter().enumerate() {
      // (The bits are at least as much as what they were noted from, read as a number.)
      let size = asks.widened(func, seen);
      let zero = asks.number(func, SIZE, 0);
      asks.ask(func, Op::Compare(CmpOp::Ge, size, zero));
      if let (Way::Small, Some(below)) = (way, found.below[i]) {
        let below = asks.number(func, SIZE, below);
        asks.ask(func, Op::Compare(CmpOp::Lt, size, below));
      }
      seen_sizes.push(size);
    }
    asks.no = no;
    asks.all_fits(func, found, &given, &rounds, &seen_sizes);
    let mut args = now;
    args[found.at] = stop;
    asks.end(func, to(outer, args));
    return outer;
  }

  // Everything's asked ahead, but whether the numbers were within the room there was.
  let mut asks = Questions::new(begin, insts, no.clone());
  let rooms = asks.rooms(func, found, &given, &rounds);
  let sizes: Vec<Var> = rooms.iter().map(|r| r.size).collect();
  asks.all_fits(func, found, &given, &rounds, &sizes);
  // What's added with each number that's seen is taken off the running value ahead.
  for (_, i, takes) in &found.added_to {
    let param = found.sums[0].param;
    let kind = func.kind(given[param]);
    let count = asks.add(func, Kind::Int, Op::IntSub(stop, from));
    let count = asks.add(func, kind, Op::Convert(count));
    let more = Op::Arith(ArithOp::Mul, count, rooms[*i].narrow);
    let more = asks.add(func, kind, more);
    let op = if *takes { ArithOp::Add } else { ArithOp::Sub };
    args[param] = asks.add(func, kind, Op::Arith(op, args[param], more));
  }
  let narrow: Vec<Var> = rooms.iter().map(|r| r.narrow).collect();
  let (inner, now, seen) = copy_noting(func, found, stop, after, way, &narrow);
  asks.end(func, to(inner, args));

  let mut asks = Questions::new(after, Vec::new(), no);
  for (seen, room) in seen.into_iter().zip(&rooms) {
    // From 0 up to twice the room, which is one bit more.
    let seen = asks.widened(func, seen);
    let zero = asks.number(func, SIZE, 0);
    asks.ask(func, Op::Compare(CmpOp::Ge, seen, zero));
    let over = asks.add(func, SIZE, Op::Arith(ArithOp::Sub, seen, room.size));
    asks.ask(func, Op::Compare(CmpOp::Lt, over, room.size));
  }
  let mut args = now;
  args[found.at] = stop;
  asks.end(func, to(outer, args));
  outer
}

/// A block of rounds: what the loop's given for it, and its index at the start and the end.
struct Rounds<'f> {
  was: &'f [Var],
  from: Var,
  stop: Var,
}

/// How far from 0 a number that's seen may be, picked ahead: a power of two. That much is added to
/// each before its bits are noted. If it's within that, what comes of it is from 0 to just under
/// twice as much, so only the bits below that are set. If not, one above is: it's more, or it's
/// below 0. (Going round past the most there is gives one below 0, too.)
struct Room {
  size: Var,
  /// The same, as a number of the kind that's seen.
  narrow: Var,
}

impl Questions {
  fn new(at: usize, insts: Vec<Inst>, no: Target) -> Questions {
    Questions { at, insts, no }
  }

  /// Works out all sizes, and asks whether all that's to fit does.
  fn all_fits(
    &mut self,
    func: &mut Function,
    found: &Found,
    given: &[Var],
    rounds: &Rounds,
    seen: &[Var],
  ) {
    let mut sizes: Vec<Var> = Vec::new();
    for size in &found.sizes {
      let size = match size {
        Size::Seen(i) => seen[*i],
        Size::Sum(a, b) => self.both(func, ArithOp::Add, sizes[*a], sizes[*b]),
        Size::Product(a, b) => self.both(func, ArithOp::Mul, sizes[*a], sizes[*b]),
        Size::Most(a, b) => self.bigger(func, sizes[*a], sizes[*b]),
        size => self.known_ahead(func, size, given, rounds),
      };
      sizes.push(size);
    }
    for (size, most) in &found.fits {
      self.at_most(func, sizes[*size], *most);
    }
    for total in &found.sums {
      let start = self.start_of(func, total, rounds);
      let count = self.add(func, Kind::Int, Op::IntSub(rounds.stop, rounds.from));
      let count = self.widened(func, count);
      let added = self.both(func, ArithOp::Mul, sizes[total.added], count);
      let whole = self.both(func, ArithOp::Add, start, added);
      self.at_most(func, whole, total.most);
    }
  }

  /// A size that nothing in the loop has to be seen for.
  fn known_ahead(
    &mut self,
    func: &mut Function,
    size: &Size,
    given: &[Var],
    rounds: &Rounds,
  ) -> Var {
    match size {
      Size::Known(n) => self.number(func, SIZE, *n),
      Size::Own(v) => {
        let at = given.iter().position(|p| p == v);
        self.size_of(func, at.map_or(*v, |i| rounds.was[i]))
      }
      Size::Index => {
        let a = self.size_of(func, rounds.from);
        let b = self.size_of(func, rounds.stop);
        self.bigger(func, a, b)
      }
      _ => unreachable!("it's worked out from others"),
    }
  }

  /// The size of a running value where the rounds start.
  fn start_of(&mut self, func: &mut Function, total: &Total, rounds: &Rounds) -> Var {
    let mut v = rounds.was[total.param];
    for (i, kind) in &total.path {
      v = self.add(func, *kind, Op::Field(v, *i));
    }
    self.size_of(func, v)
  }

  fn arith(&mut self, func: &mut Function, op: ArithOp, a: Var, b: Var) -> Var {
    self.add(func, SIZE, Op::Arith(op, a, b))
  }

  /// The place of the highest bit of `v`, or 0 if it's 0. (It's 63 for one below 0.)
  fn top_bit(&mut self, func: &mut Function, v: Var) -> Var {
    let one = self.number(func, SIZE, 1);
    let v = self.arith(func, ArithOp::Or, v, one);
    self.add(func, SIZE, Op::TopBit(v))
  }

  /// Picks how much room each number that's seen has: about the most that everything fits with.
  /// That it does is asked by `all_fits`, so this needn't be exact, only quick.
  fn rooms(
    &mut self,
    func: &mut Function,
    found: &Found,
    given: &[Var],
    rounds: &Rounds,
  ) -> Vec<Room> {
    let needs = found.needs_seen();
    // The most that each size may be, from what's worked out from it.
    let mut most: Vec<Option<Var>> = vec![None; found.sizes.len()];
    let lower = |asks: &mut Self, func: &mut Function, now: &mut Option<Var>, to: Var| {
      *now = Some(match *now {
        Some(v) if v != to => {
          let is = asks.add(func, Kind::Bool, Op::Compare(CmpOp::Lt, v, to));
          asks.add(func, SIZE, Op::Choose(is, v, to))
        }
        _ => to,
      });
    };
    for (size, limit) in found.fits.iter().filter(|(s, _)| needs[*s]) {
      let limit = self.number(func, SIZE, *limit);
      lower(self, func, &mut most[*size], limit);
    }
    for total in found.sums.iter().filter(|t| needs[t.added]) {
      let start = self.start_of(func, total, rounds);
      let limit = self.number(func, SIZE, total.most);
      let left = self.arith(func, ArithOp::Sub, limit, start);
      // By the next power of two from how many rounds there are.
      let count = self.add(func, Kind::Int, Op::IntSub(rounds.stop, rounds.from));
      let count = self.widened(func, count);
      let one = self.number(func, SIZE, 1);
      let below = self.arith(func, ArithOp::Sub, count, one);
      let twice = self.arith(func, ArithOp::Add, below, below);
      let by = self.top_bit(func, twice);
      let each = self.arith(func, ArithOp::Shr, left, by);
      lower(self, func, &mut most[total.added], each);
    }
    for (i, size) in found.sizes.iter().enumerate().rev() {
      let (Size::Sum(a, b) | Size::Product(a, b) | Size::Most(a, b)) = size else {
        continue;
      };
      if !needs[i] {
        continue;
      }
      // (All sizes are to fit in 64 bits.)
      let whole = match most[i] {
        Some(whole) => whole,
        None => self.number(func, SIZE, i64::MAX),
      };
      match (needs[*a], needs[*b]) {
        (true, true) => {
          let each = match size {
            Size::Most(..) => whole,
            _ => {
              let one = self.number(func, SIZE, 1);
              self.arith(func, ArithOp::Shr, whole, one)
            }
          };
          lower(self, func, &mut most[*a], each);
          lower(self, func, &mut most[*b], each);
        }
        (needs_a, _) => {
          let (of, other) = if needs_a { (*a, *b) } else { (*b, *a) };
          let each = match (size, &found.sizes[other]) {
            (Size::Most(..), _) => whole,
            (Size::Product(..), Size::Known(n)) => {
              let by = self.number(func, SIZE, (*n).max(1));
              self.arith(func, ArithOp::Div, whole, by)
            }
            _ => {
              let other = self.ahead(func, found, other, given, rounds);
              if matches!(size, Size::Sum(..)) {
                self.arith(func, ArithOp::Sub, whole, other)
              } else {
                let one = self.number(func, SIZE, 1);
                let by = self.top_bit(func, other);
                let half = self.arith(func, ArithOp::Shr, whole, one);
                self.arith(func, ArithOp::Shr, half, by)
              }
            }
          };
          lower(self, func, &mut most[of], each);
        }
      }
    }

    let mut rooms = Vec::new();
    for (i, (v, _)) in found.seen.iter().enumerate() {
      let at = found.sizes.iter().position(|s| *s == Size::Seen(i));
      let kind = func.kind(*v);
      let Kind::Num(t) = kind else {
        unreachable!("only integers are seen");
      };
      let most = match at.and_then(|at| most[at]) {
        Some(most) => most,
        None => self.number(func, SIZE, i64::MAX),
      };
      let top = self.top_bit(func, most);
      // Twice that is to be no more than its kind has bits for.
      let last = self.number(func, SIZE, i64::from(t.bits()) - 2);
      let is = self.add(func, Kind::Bool, Op::Compare(CmpOp::Lt, top, last));
      let top = self.add(func, SIZE, Op::Choose(is, top, last));
      let one = self.number(func, SIZE, 1);
      let size = self.arith(func, ArithOp::Shl, one, top);
      let narrow = match kind == SIZE {
        true => size,
        false => self.add(func, kind, Op::Convert(size)),
      };
      rooms.push(Room { size, narrow });
    }
    rooms
  }

  /// The size at `i`, which needs nothing that's seen, wrapping if it's too big.
  fn ahead(
    &mut self,
    func: &mut Function,
    found: &Found,
    i: usize,
    given: &[Var],
    rounds: &Rounds,
  ) -> Var {
    let (op, a, b) = match &found.sizes[i] {
      Size::Sum(a, b) => (Some(ArithOp::Add), *a, *b),
      Size::Product(a, b) => (Some(ArithOp::Mul), *a, *b),
      Size::Most(a, b) => (None, *a, *b),
      size => return self.known_ahead(func, size, given, rounds),
    };
    let a = self.ahead(func, found, a, given, rounds);
    let b = self.ahead(func, found, b, given, rounds);
    match op {
      Some(op) => self.arith(func, op, a, b),
      None => self.bigger(func, a, b),
    }
  }
}

/// The loop again, going on from each check as if it held, up to `stop`, and then to `after`. It
/// notes how big numbers are as it goes. Gives where it starts, and its names for what it's given
/// and what it noted.
fn copy_noting(
  func: &mut Function,
  found: &Found,
  stop: Var,
  after: usize,
  way: Way,
  rooms: &[Var],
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
  // Each with its room added.
  let mut more_than: Vec<Option<Var>> = vec![None; seen.len()];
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
      let Some(room) = rooms.get(i) else {
        noted[i] = note(func, &mut block.insts, *v, seen[i], way);
        continue;
      };
      // Right after it, for what it's added to.
      let made = block.insts.iter().position(|i| i.dest == Some(*v));
      let kind = func.kind(*v);
      let mut insts = Vec::new();
      let more = Op::Arith(ArithOp::Add, *v, *room);
      more_than[i] = Some(add(func, &mut insts, kind, more));
      let bits = Op::Arith(ArithOp::Or, seen[i], more_than[i].expect("just made"));
      noted[i] = add(func, &mut insts, kind, bits);
      let at = made.map_or(0, |at| at + 1);
      block.insts.splice(at..at, insts);
    }
    if way == Way::Small {
      cut_to_small(func, found, &mut block.insts);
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
  for (dest, i, _) in &found.added_to {
    let (v, _) = found.seen[*i];
    let mut insts = func.blocks[first..].iter_mut().flat_map(|b| &mut b.insts);
    let sum = insts.find(|i| i.dest == Some(new[dest]));
    if let Some(Op::Arith(_, x, y)) = sum.map(|i| &mut i.op) {
      let more = more_than[*i].expect("every one is noted");
      *(if *y == v { y } else { x }) = more;
    }
  }
  let Terminator::Jump(again) = &mut func.blocks[place[&found.last]].term else {
    unreachable!("found by its jump back");
  };
  again.args.extend(&noted);
  rename(func, first, |v| *v = new.get(v).copied().unwrap_or(*v));
  let head = place[&found.head];
  let now = func.blocks[head].params.clone();
  func.blocks[head].params.extend(&seen);
  func.unchecked.push(BlockId(head as u32));
  (head, now, seen)
}

/// Keeps only the bits of what's multiplied that it has if it's as small as it's to be, so that
/// LLVM knows it is. If it isn't, what comes of it is wrong, and isn't used.
fn cut_to_small(func: &mut Function, found: &Found, insts: &mut Vec<Inst>) {
  let mut cut = Vec::new();
  for mut inst in std::mem::take(insts) {
    let is_product = inst.dest.is_some_and(|d| found.products.contains(&d));
    if let (true, Op::Arith(ArithOp::Mul, x, y)) = (is_product, &mut inst.op) {
      let kind = func.kind(*x);
      let bits = match kind {
        Kind::Num(t) => small_bits(t.bits()).expect("found by it"),
        _ => unreachable!("only integers are products"),
      };
      let mask = Op::NumConst(Num::Int((1 << bits) - 1));
      let mask = add(func, &mut cut, kind, mask);
      for v in [x, y] {
        *v = add(func, &mut cut, kind, Op::Arith(ArithOp::And, *v, mask));
      }
    }
    cut.push(inst);
  }
  *insts = cut;
}

/// Adds how big `v` is to `seen`, at the end of a block that has it. For one that may be below 0,
/// it's the bits that aren't the same as the next: `x ^ (x << 1)`. The first of those from the
/// top is worth at least as much as `x` is from 0. (`Way::Small` has no use for any below 0.)
fn note(func: &mut Function, insts: &mut Vec<Inst>, v: Var, seen: Var, way: Way) -> Var {
  let kind = func.kind(v);
  let mut bits = v;
  if way == Way::Bits && Range::of_kind(kind).is_some_and(|r| r.lo < 0) {
    let one = add(func, insts, kind, Op::NumConst(Num::Int(1)));
    let twice = add(func, insts, kind, Op::Arith(ArithOp::Shl, v, one));
    bits = add(func, insts, kind, Op::Arith(ArithOp::Xor, v, twice));
  }
  add(func, insts, kind, Op::Arith(ArithOp::Or, seen, bits))
}
