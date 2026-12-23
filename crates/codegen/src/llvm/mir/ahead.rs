//! One question ahead of a loop, in place of an overflow check each time round:
//!
//! ```text
//! for x in xs |0| |n| if x > limit { n + 1 } else { n }
//! ```
//!
//! A `for` knows how many rounds it has before it starts. `n` can't overflow if it starts low
//! enough for that many, so the loop is made twice: with no overflow checks, for when that's so,
//! and as it was, for when it isn't. The second then stops just as it would have. The first is
//! one LLVM can do several rounds of at a time, or with no branch, as nothing in it stops the
//! program (see docs/design/cheaper-checks.md).
//!
//! Run after the passes that look for loops, as it makes two of one, and before the ownership
//! pass.

use std::collections::{HashMap, HashSet};

use tycheck::typed_hir::Num;

use super::effects::Loops;
use super::merge::{rename, var};
use super::ranges::Range;
use super::{ArithOp, Block, BlockId, CmpOp, Function, Inst, Kind, Op, Program};
use super::{Target, Terminator, Var};

/// The most instructions of a loop that's made twice.
const MOST_COPIED: usize = 60;

pub(crate) fn check_ahead(program: &mut Program) {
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
  // (One at a time, as each adds blocks that another loop may be gone to from.)
  let mut done = HashSet::new();
  while let Some(found) = next(func, &done) {
    done.insert(found.head);
    rewrite(func, found);
  }
  if !done.is_empty() {
    func.drop_unreachable();
  }
}

fn next(func: &Function, done: &HashSet<usize>) -> Option<Found> {
  let loops = Loops::of(func);
  let mut counted = loops.innermost_counted().filter(|(h, _)| !done.contains(h));
  counted.find_map(|(head, inside)| find(func, head, inside))
}

/// A loop that can be asked about ahead.
struct Found {
  head: usize,
  /// The block it's come to from.
  before: usize,
  /// Its blocks, and those that only it goes to on a way out that isn't its end.
  blocks: Vec<usize>,
  /// Its overflow checks.
  checks: HashSet<Var>,
  /// What its index starts at, and what it stays below.
  start: Var,
  limit: Var,
  /// The most rounds that nothing overflows in, if each of `lows` is as low as it says.
  rounds: i64,
  lows: Vec<Low>,
}

/// A value from before the loop, and the most it may be.
struct Low {
  leaf: Leaf,
  /// The kind of each field on the way to it, and its own last.
  kinds: Vec<Kind>,
  most: i128,
}

/// A variable, or a field of one that's an object (or of an object that's its field).
type Leaf = (Var, Vec<usize>);

fn find(func: &Function, head: usize, inside: &HashSet<usize>) -> Option<Found> {
  let mut into: HashMap<usize, Vec<usize>> = HashMap::new();
  for b in func.reverse_postorder() {
    for t in func.block(b).term.targets() {
      let from = into.entry(t.block.0 as usize).or_default();
      from.push(b.0 as usize);
    }
  }
  let mut outside = into[&head].iter().filter(|b| !inside.contains(b));
  let (Some(&before), None) = (outside.next(), outside.next()) else {
    return None;
  };
  let Terminator::Jump(entry) = &func.blocks[before].term else {
    return None;
  };
  let Terminator::Branch {
    cond,
    otherwise: end,
    ..
  } = &func.blocks[head].term
  else {
    return None;
  };

  // With the blocks that stop the program, or that a `break` goes through.
  let end = end.block.0 as usize;
  let mut blocks = inside.clone();
  loop {
    let more: Vec<usize> = blocks
      .iter()
      .flat_map(|b| func.blocks[*b].term.targets())
      .map(|t| t.block.0 as usize)
      .filter(|b| *b != end && !blocks.contains(b))
      .filter(|b| into[b].iter().all(|from| blocks.contains(from)))
      .collect();
    if more.is_empty() {
      break;
    }
    blocks.extend(more);
  }
  let size = |b: &usize| func.blocks[*b].insts.len();
  if blocks.iter().map(size).sum::<usize>() > MOST_COPIED {
    return None;
  }

  let mut made: HashMap<Var, (usize, &Op)> = HashMap::new();
  let mut params: HashMap<Var, (usize, usize)> = HashMap::new();
  for b in &blocks {
    let block = &func.blocks[*b];
    for (i, v) in block.params.iter().enumerate() {
      params.insert(*v, (*b, i));
    }
    for inst in &block.insts {
      if let Some(d) = inst.dest {
        made.insert(d, (*b, &inst.op));
      }
    }
  }
  // Nothing after the loop may read what's in it, which could then come from either.
  let own = |v: &Var| made.contains_key(v) || params.contains_key(v);
  let others = func.blocks.iter().enumerate();
  for (_, block) in others.filter(|(b, _)| !blocks.contains(b)) {
    let reads = block.insts.iter().flat_map(|i| match &i.op {
      Op::DebugBind(_, v) => vec![*v],
      op => op.operands(),
    });
    if reads.chain(block.term.operands()).any(|v| own(&v)) {
      return None;
    }
  }

  let insts = || inside.iter().flat_map(|b| &func.blocks[*b].insts);
  if !insts().all(|i| is_light(func, &i.op)) {
    return None;
  }
  let oks: Vec<(Var, ArithOp, Var, Var)> = insts()
    .filter_map(|i| match (&i.op, i.dest) {
      (Op::ArithOk(op, a, b), Some(d)) => Some((d, *op, *a, *b)),
      _ => None,
    })
    .collect();
  // (Those are only branched on, and so aren't needed without the branch.)
  let branched = |ok: Var| {
    let mut reads = blocks.iter().flat_map(|b| {
      let block = &func.blocks[*b];
      let insts = block.insts.iter().flat_map(|i| i.op.operands());
      insts.chain(
        block
          .term
          .targets()
          .into_iter()
          .flat_map(|t| t.args.clone()),
      )
    });
    !reads.any(|v| v == ok)
  };
  if oks.is_empty() || !oks.iter().all(|ok| branched(ok.0)) {
    return None;
  }

  let mut counters = Vec::new();
  for (_, op, a, b) in &oks {
    if *op != ArithOp::Add {
      return None;
    }
    let mut growth = Growth {
      func,
      inside,
      head,
      entry,
      into: &into,
      made: &made,
      params: &params,
      added: HashMap::new(),
      starts: Vec::new(),
      next: Vec::new(),
    };
    let most = growth.most(*a, *b)?;
    counters.push((Range::of_kind(func.kind(*a))?.hi, most, growth.starts));
  }
  // Each may use half of what its kind holds in the loop, and start as high as the other half.
  let rounds = counters.iter().map(|(all, most, _)| all / 2 / most);
  let rounds = rounds.min()?.min(1 << 62);
  if rounds == 0 {
    return None;
  }
  let fields = field_kinds(func);
  let mut lows: Vec<Low> = Vec::new();
  for (all, most, starts) in counters {
    let low = all - most * rounds;
    for start in starts {
      match start {
        Start::Known(n) if n <= low => {}
        Start::Known(_) => return None,
        Start::Leaf(leaf) => match lows.iter_mut().find(|l| l.leaf == leaf) {
          Some(other) => other.most = low.min(other.most),
          None => {
            let mut kinds = vec![func.kind(leaf.0)];
            for i in &leaf.1 {
              kinds.push(*fields.get(&(*kinds.last()?, *i))?);
            }
            lows.push(Low {
              leaf,
              kinds,
              most: low,
            });
          }
        },
      }
    }
  }

  let (_, Op::IntLt(count, limit)) = made.get(cond)? else {
    return None;
  };
  let at = func.blocks[head].params.iter().position(|p| p == count)?;
  let mut blocks: Vec<usize> = blocks.into_iter().collect();
  blocks.sort_unstable();
  Some(Found {
    head,
    before,
    blocks,
    checks: oks.iter().map(|ok| ok.0).collect(),
    start: entry.args[at],
    limit: *limit,
    rounds: rounds as i64,
    lows,
  })
}

/// The kind of each object's fields, for those `func` makes or reads.
fn field_kinds(func: &Function) -> HashMap<(Kind, usize), Kind> {
  let mut kinds = HashMap::new();
  for inst in func.blocks.iter().flat_map(|b| &b.insts) {
    let Some(dest) = inst.dest else { continue };
    match &inst.op {
      Op::Field(of, i) => {
        kinds.insert((func.kind(*of), *i), func.kind(dest));
      }
      Op::MakeObject { fields, .. } => {
        for (i, field) in fields.iter().enumerate() {
          kinds.insert((func.kind(dest), i), func.kind(*field));
        }
      }
      _ => {}
    }
  }
  kinds
}

/// Whether it's one that a loop LLVM makes quicker can have: no call, and nothing that takes
/// memory or prints. With one of those, a check saved isn't worth a second loop.
fn is_light(func: &Function, op: &Op) -> bool {
  match op {
    Op::Compare(_, a, _) => matches!(
      func.kind(*a),
      Kind::Number | Kind::Num(_) | Kind::Bool | Kind::Int
    ),
    _ => matches!(
      op,
      Op::DebugBind(..)
        | Op::Number(_)
        | Op::NumConst(_)
        | Op::Bool(_)
        | Op::Int(_)
        | Op::Zero
        | Op::Arith(..)
        | Op::ArithOk(..)
        | Op::Convert(_)
        | Op::BitCast(_)
        | Op::Neg(_)
        | Op::NumberIntrinsic(..)
        | Op::Not(_)
        | Op::BytesLen(_)
        | Op::ByteAt(..)
        | Op::MakeObject { .. }
        | Op::Field(..)
        | Op::IntAdd(..)
        | Op::IntSub(..)
        | Op::IntLt(..)
        | Op::IntEq(..)
        | Op::IntWithin(..)
        | Op::IntToNumber(_)
        | Op::NumberToInt(_)
        | Op::ArrayLen(_)
        | Op::ArrayGet(..)
        | Op::ArrayInit(..)
        | Op::UnionTag(_)
        | Op::UnionMember(..)
        | Op::LoadGlobal(_)
    ),
  }
}

/// What a running value starts from.
enum Start {
  Known(i128),
  Leaf(Leaf),
}

/// How a running value grows: what's added to it in a round, if that's only ever constants.
struct Growth<'f> {
  func: &'f Function,
  inside: &'f HashSet<usize>,
  head: usize,
  /// How the loop's come to.
  entry: &'f Target,
  /// The blocks that go to each.
  into: &'f HashMap<usize, Vec<usize>>,
  made: &'f HashMap<Var, (usize, &'f Op)>,
  params: &'f HashMap<Var, (usize, usize)>,
  /// The most that's been added to each since the round began, or since it was set to
  /// something else.
  added: HashMap<Leaf, i128>,
  starts: Vec<Start>,
  /// The loop's own running values it may be, to be looked at.
  next: Vec<(usize, Vec<usize>)>,
}

impl Growth<'_> {
  /// The most added in a round, with `a + b` as one of the sums. At least 1.
  fn most(&mut self, a: Var, b: Var) -> Option<i128> {
    let mut most = self.sum(a, b, &[])?.max(1);
    let mut seen = HashSet::new();
    while let Some((i, path)) = self.next.pop() {
      if !seen.insert((i, path.clone())) {
        continue;
      }
      self.starts_from(self.entry.args[i], path.clone());
      for given in self.given(self.head, i) {
        most = most.max(self.of(given, &path)?);
      }
    }
    Some(most)
  }

  /// What blocks in the loop give parameter `i` of `block`.
  fn given(&self, block: usize, i: usize) -> Vec<Var> {
    let from = self.into[&block].iter().filter(|b| self.inside.contains(b));
    let targets = from.flat_map(|b| self.func.blocks[*b].term.targets());
    let to = targets.filter(|t| t.block.0 as usize == block);
    to.map(|t| t.args[i]).collect()
  }

  fn starts_from(&mut self, v: Var, path: Vec<usize>) {
    self.starts.push(match self.constant(v) {
      Some(n) if path.is_empty() => Start::Known(n),
      _ => Start::Leaf((v, path)),
    });
  }

  fn constant(&self, v: Var) -> Option<i128> {
    let mut insts = self.func.blocks.iter().flat_map(|b| &b.insts);
    match insts.find(|i| i.dest == Some(v)).map(|i| &i.op) {
      Some(Op::NumConst(Num::Int(n))) => Some(*n),
      _ => None,
    }
  }

  fn sum(&mut self, a: Var, b: Var, path: &[usize]) -> Option<i128> {
    let (to, n) = match (self.constant(a), self.constant(b)) {
      (_, Some(n)) => (a, n),
      (Some(n), None) => (b, n),
      _ => return None,
    };
    match n >= 0 {
      true => self.of(to, path)?.checked_add(n),
      false => None,
    }
  }

  /// The most that's been added to `v`'s field at `path` in a round, by where it's made.
  fn of(&mut self, v: Var, path: &[usize]) -> Option<i128> {
    let leaf = (v, path.to_vec());
    if let Some(added) = self.added.get(&leaf) {
      return Some(*added);
    }
    let added = match (self.made.get(&v), self.params.get(&v)) {
      (Some((_, op)), _) => match op {
        Op::NumConst(Num::Int(n)) => {
          self.starts.push(Start::Known(*n));
          0
        }
        Op::Arith(ArithOp::Add, a, b) => self.sum(*a, *b, path)?,
        Op::Field(of, i) => {
          let path: Vec<usize> = std::iter::once(*i).chain(path.iter().copied()).collect();
          self.of(*of, &path)?
        }
        Op::MakeObject { fields, .. } => {
          let (i, rest) = path.split_first()?;
          self.of(*fields.get(*i)?, rest)?
        }
        _ => return None,
      },
      (_, Some((block, i))) if *block == self.head => {
        self.next.push((*i, path.to_vec()));
        0
      }
      // (There's no loop in this one, so this comes to an end.)
      (_, Some((block, i))) => {
        let mut most = 0;
        for given in self.given(*block, *i) {
          most = most.max(self.of(given, path)?);
        }
        most
      }
      (None, None) => {
        self.starts_from(v, path.to_vec());
        0
      }
    };
    self.added.insert(leaf, added);
    Some(added)
  }
}

/// Makes the loop again without its checks, and asks which to go to.
fn rewrite(func: &mut Function, found: Found) {
  let Terminator::Jump(entry) = func.blocks[found.before].term.clone() else {
    unreachable!("found by its jump to the loop");
  };
  let quick = Target {
    block: copy_unchecked(func, &found),
    ..entry.clone()
  };

  // From 0 to as many rounds as that. (A range longer than an `Int` holds gives less than 0.)
  let mut insts = Vec::new();
  let rounds = add(
    func,
    &mut insts,
    Kind::Int,
    Op::IntSub(found.limit, found.start),
  );
  let most = add(func, &mut insts, Kind::Int, Op::Int(found.rounds + 1));
  let few = Op::IntWithin(rounds, most);
  let mut questions = vec![(add(func, &mut insts, Kind::Bool, few), insts)];
  for low in found.lows {
    let mut insts = Vec::new();
    let (mut v, path) = low.leaf;
    for (i, kind) in path.iter().zip(&low.kinds[1..]) {
      v = add(func, &mut insts, *kind, Op::Field(v, *i));
    }
    let most = Op::NumConst(Num::Int(low.most));
    let most = add(func, &mut insts, func.kind(v), most);
    let fits = Op::Compare(CmpOp::Le, v, most);
    questions.push((add(func, &mut insts, Kind::Bool, fits), insts));
  }

  let mut at = found.before;
  let last = questions.len() - 1;
  for (i, (cond, insts)) in questions.into_iter().enumerate() {
    let next = func.blocks.len();
    let then = match i == last {
      true => quick.clone(),
      false => Target {
        block: BlockId(next as u32),
        args: Vec::new(),
      },
    };
    func.blocks[at].insts.extend(insts);
    func.blocks[at].term = Terminator::Branch {
      cond,
      then,
      otherwise: entry.clone(),
    };
    if i != last {
      func.blocks.push(Block::empty());
      at = next;
    }
  }
}

fn add(func: &mut Function, insts: &mut Vec<Inst>, kind: Kind, op: Op) -> Var {
  let dest = var(func, kind);
  insts.push(Inst {
    dest: Some(dest),
    op,
    at: None,
  });
  dest
}

/// The loop again, going on from each check as if it held. Gives where it starts.
fn copy_unchecked(func: &mut Function, found: &Found) -> BlockId {
  let first = func.blocks.len();
  let places = found.blocks.iter().enumerate();
  let place: HashMap<usize, u32> = places.map(|(i, b)| (*b, (first + i) as u32)).collect();
  let mut new: HashMap<Var, Var> = HashMap::new();
  for b in &found.blocks {
    let mut block = func.blocks[*b].clone();
    if let Terminator::Branch { cond, then, .. } = &block.term {
      if found.checks.contains(cond) {
        block.term = Terminator::Jump(then.clone());
      }
    }
    let checks = &found.checks;
    block
      .insts
      .retain(|i| !i.dest.is_some_and(|d| checks.contains(&d)));
    for v in &mut block.params {
      let now = var(func, func.kind(*v));
      new.insert(*v, now);
      *v = now;
    }
    for d in block.insts.iter_mut().filter_map(|i| i.dest.as_mut()) {
      let now = var(func, func.kind(*d));
      new.insert(*d, now);
      *d = now;
    }
    for t in block.term.targets_mut() {
      if let Some(b) = place.get(&(t.block.0 as usize)) {
        t.block = BlockId(*b);
      }
    }
    func.blocks.push(block);
  }
  rename(func, first, |v| *v = new.get(v).copied().unwrap_or(*v));
  BlockId(place[&found.head])
}
