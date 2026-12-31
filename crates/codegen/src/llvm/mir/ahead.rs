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
//! The same goes for sums of the loop's index: `i * width + x` only grows with `x`, so if it fits
//! for the first and the last, it does for all between. Where the arithmetic is in a small
//! function the loop calls, the loop with no checks has what that does in place of the call.
//!
//! And for whether an array has an element at the loop's index, if it isn't the one the loop goes
//! over:
//!
//! ```text
//! for i in 0..xs.length() |0.0| |sum| sum + xs[i] * ys[i]
//! ```
//!
//! It's asked ahead whether `ys` is as long as that. This is only for loops with a running float:
//! those are added to in order, one at a time, so a check is a good part of each round. LLVM does
//! several rounds at a time of the others, check or no check. The loop as it was then only goes
//! round to stop, so LLVM leaves out all of it but that.
//!
//! And for an index that's worked out from the loop's, and so only goes up, or only down:
//!
//! ```text
//! for x in 0..width |0.0| |sum| sum + grid[y * width + x]
//! ```
//!
//! If the array has the first round's and the last's, it has those between.
//!
//! Run after the passes that look for loops, as it makes two of one, and before the ownership
//! pass.

use std::collections::{BTreeSet, HashMap, HashSet};

use tycheck::typed_hir::{Num, NumTy};

use super::effects::Loops;
use super::in_place::{self, Table};
use super::merge::{rename, var};
use super::ranges::Range;
use super::{ArithOp, Block, BlockId, CmpOp, Function, Inst, Kind, Op, Program};
use super::{Target, Terminator, Var, VectorOp};

/// The most instructions of a loop that's made twice.
const MOST_COPIED: usize = 60;
/// How many more for each check of an index worked out from the loop's that it has: a round that
/// reads 8 elements of two arrays is longer, and has the more to gain.
const MORE_FOR_EACH: usize = 10;
/// The most however many it has.
const MOST_WITHIN: usize = 240;
/// The most instructions of a function that's put in place of a call.
const MOST_CALLED: usize = 30;
/// The same of one with `simd`'s vectors, where an instruction does the work of several. (A loop with them may have
/// [`MOST_WITHIN`], as that's made twice so that it can be written with a few running sums.)
const MOST_CALLED_WITH_VECTORS: usize = 80;
/// How many calls within calls are looked into.
const DEEPEST: usize = 4;
/// The fewest rounds that sums of the index are worked out ahead for, which takes about as long as
/// a few rounds.
const FEWEST: i64 = 8;
/// The same of a loop with vectors, each round of which has more to check, and there are fewer of.
const FEWEST_WITH_VECTORS: i64 = 4;
/// The most rounds a loop is made for that doesn't say how many are too many.
const MOST_ROUNDS: i64 = 1 << 62;

pub(crate) fn check_ahead(program: &mut Program) {
  let small = small_functions(program);
  for f in &mut program.functions {
    check_loops(f, &small);
  }
  check_loops(&mut program.main, &small);
}

/// The functions to put in place of calls, by name. One that calls others of them has what those do
/// in place of its own calls: `f(x) = x.exp()` calls a method, which calls what works it out.
fn small_functions(program: &Program) -> HashMap<String, Function> {
  let (small, mut others): (Vec<_>, Vec<_>) = program.functions.iter().partition(|f| is_small(f));
  let named = |f: &Function| (f.name.clone(), f.clone());
  let mut small: HashMap<String, Function> = small.into_iter().map(named).collect();
  for _ in 0..DEEPEST {
    let mut found = Vec::new();
    others.retain(|f| {
      let size: usize = f.blocks.iter().map(|b| b.insts.len()).sum();
      if f.coroutine || size > most_called(f) {
        return true;
      }
      let whole = with_calls(f, &(0..f.blocks.len()).collect(), &small);
      let whole = whole.filter(is_small);
      let is_other = whole.is_none();
      found.extend(whole.map(|whole| (f.name.clone(), whole)));
      is_other
    });
    if found.is_empty() {
      break;
    }
    small.extend(found);
  }
  small
}

fn has_vectors(func: &Function) -> bool {
  let is_vector = |k: Kind| matches!(k, Kind::Vector(..));
  func.vars.iter().any(|v| is_vector(v.kind))
}

/// The most instructions of `func` for it to be put in place of a call.
fn most_called(func: &Function) -> usize {
  match has_vectors(func) {
    true => MOST_CALLED_WITH_VECTORS,
    false => MOST_CALLED,
  }
}

fn check_loops(func: &mut Function, small: &HashMap<String, Function>) {
  let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
  let asked = |op: &Op| matches!(op, Op::ArithOk(..) | Op::IntWithin(..));
  if !insts.any(|i| asked(&i.op) || called(&i.op, small).is_some()) {
    return;
  }
  // (One at a time, as each adds blocks that another loop may be gone to from.)
  let mut done = HashSet::new();
  while let Some((found, with_calls)) = next(func, &done, small) {
    done.insert(found.head);
    match with_calls {
      None => rewrite(func, found),
      Some(mut whole) => {
        // The loop there was keeps its calls.
        let before = func.blocks[found.before].insts.len();
        let from = found.before;
        rewrite(&mut whole, found);
        for (b, block) in std::mem::take(&mut func.blocks).into_iter().enumerate() {
          if b != from {
            whole.blocks[b] = block;
          }
        }
        debug_assert!(whole.blocks[from].insts.len() > before);
        *func = whole;
      }
    }
  }
  if !done.is_empty() {
    func.drop_unreachable();
  }
}

/// A loop that can be asked about, and the function with what the loop calls in place of the
/// calls, if it's found in that.
fn next(
  func: &Function,
  done: &HashSet<usize>,
  small: &HashMap<String, Function>,
) -> Option<(Found, Option<Function>)> {
  let loops = Loops::of(func);
  let mut counted = loops.innermost_counted().filter(|(h, _)| !done.contains(h));
  counted.find_map(|(head, inside)| {
    if let Some(found) = find(func, &loops, head, inside) {
      return Some((found, None));
    }
    let whole = with_calls(func, inside, small)?;
    let loops = Loops::of(&whole);
    let inside = loops.from(head)?;
    let found = find(&whole, &loops, head, inside)?;
    // (What still stops the program would say it was here, and not in what's called.)
    let is_called_ones = |v: &Var| v.0 as usize >= func.vars.len() && !found.checks.contains(v);
    let mut checks = inside.iter().flat_map(|b| &whole.blocks[*b].insts);
    if checks
      .any(|i| matches!(i.op, Op::IntWithin(..)) && i.dest.as_ref().is_some_and(is_called_ones))
    {
      return None;
    }
    let first = func.vars.len();
    let is_in_called = |v: Var| v.0 as usize >= first;
    if found
      .table
      .as_ref()
      .is_some_and(|t| t.notes_any(is_in_called))
    {
      return None;
    }
    Some((found, Some(whole)))
  })
}

fn called<'f>(op: &Op, small: &'f HashMap<String, Function>) -> Option<&'f Function> {
  match op {
    Op::Call { func, .. } => small.get(func),
    _ => None,
  }
}

/// Whether it's a function to put in place of a call: a few light instructions with no loop,
/// that only stops where it overflows. (Any other stop says which function it was in.) One with
/// `simd`'s vectors may also where an array doesn't have what it reads, as `load` does: `next`
/// sees to it that it's asked ahead.
fn is_small(func: &Function) -> bool {
  let order = func.reverse_postorder();
  let most = most_called(func);
  if func.coroutine || order.len() > most {
    return false;
  }
  let mut place = vec![0; func.blocks.len()];
  for (i, b) in order.iter().enumerate() {
    place[b.0 as usize] = i;
  }
  let has_vectors = has_vectors(func);
  let mut stops: HashSet<usize> = HashSet::new();
  let mut size = 0;
  for (i, b) in order.iter().enumerate() {
    let block = func.block(*b);
    if stops.contains(&(b.0 as usize)) {
      continue;
    }
    size += block.insts.len();
    let light = |i: &Inst| is_light(func, &i.op) || is_store(func, &i.op);
    if size > most || !block.insts.iter().all(light) {
      return false;
    }
    if block
      .term
      .targets()
      .iter()
      .any(|t| place[t.block.0 as usize] <= i)
    {
      return false;
    }
    match &block.term {
      Terminator::Ret(_) | Terminator::Jump(_) => {}
      Terminator::Branch {
        cond, otherwise, ..
      } => {
        let is_check = |op: &Op| match op {
          Op::ArithOk(..) => true,
          Op::IntWithin(..) => has_vectors,
          _ => false,
        };
        let checks = |i: &Inst| i.dest == Some(*cond) && is_check(&i.op);
        let to = func.block(otherwise.block);
        let is_stop = |term: &Terminator| match term {
          Terminator::Fail(..) => true,
          Terminator::FailWith { .. } => has_vectors,
          _ => false,
        };
        if block.insts.iter().any(checks) && is_stop(&to.term) {
          stops.insert(otherwise.block.0 as usize);
        }
      }
      _ => return false,
    }
  }
  size > 0
}

/// `func` with what the loop of the blocks `inside` calls in place of the calls: the blocks that
/// have one are cut there, and the rest go after those there are. `None` if it calls anything
/// that isn't small, or nothing.
fn with_calls(
  func: &Function,
  inside: &BTreeSet<usize>,
  small: &HashMap<String, Function>,
) -> Option<Function> {
  let insts = inside.iter().flat_map(|b| &func.blocks[*b].insts);
  let mut calls = 0;
  for inst in insts {
    match called(&inst.op, small) {
      Some(_) => calls += 1,
      None if is_light(func, &inst.op) || is_store(func, &inst.op) => {}
      None => return None,
    }
  }
  if calls == 0 || calls > MOST_COPIED {
    return None;
  }
  let mut func = func.clone();
  let mut left: Vec<usize> = inside.iter().copied().collect();
  left.sort_unstable();
  while let Some(b) = left.pop() {
    let insts = &func.blocks[b].insts;
    let Some(i) = insts.iter().position(|i| called(&i.op, small).is_some()) else {
      continue;
    };
    let after = func.blocks[b].insts.split_off(i + 1);
    let call = func.blocks[b].insts.pop().expect("a call");
    let Op::Call { args, .. } = &call.op else {
      unreachable!("found as a call");
    };
    let callee = called(&call.op, small).expect("found as small");
    let first = func.blocks.len();
    let rest = BlockId((first + callee.blocks.len()) as u32);
    let mut new: HashMap<Var, Var> = callee
      .params
      .iter()
      .copied()
      .zip(args.iter().copied())
      .collect();
    for block in &callee.blocks {
      let mut block = block.clone();
      block.insts.retain(|i| !matches!(i.op, Op::DebugBind(..)));
      let dests = block.insts.iter_mut().filter_map(|i| i.dest.as_mut());
      for v in block.params.iter_mut().chain(dests) {
        let now = var(&mut func, callee.kind(*v));
        new.insert(*v, now);
        *v = now;
      }
      for inst in &mut block.insts {
        inst.at = call.at;
      }
      for t in block.term.targets_mut() {
        t.block.0 += first as u32;
      }
      if let Terminator::Ret(v) = block.term {
        let args = call.dest.iter().map(|_| v).collect();
        block.term = Terminator::Jump(Target { block: rest, args });
      }
      func.blocks.push(block);
    }
    rename(&mut func, first, |v| *v = new.get(v).copied().unwrap_or(*v));
    let start = Terminator::Jump(Target {
      block: BlockId(first as u32),
      args: Vec::new(),
    });
    let term = std::mem::replace(&mut func.blocks[b].term, start);
    left.push(func.blocks.len());
    func.blocks.push(Block {
      params: call.dest.into_iter().collect(),
      insts: after,
      term,
    });
  }
  Some(func)
}

/// A loop that can be asked about ahead.
struct Found {
  head: usize,
  /// The block it's come to from.
  before: usize,
  /// Its blocks, and those that only it goes to on a way out that isn't its end.
  blocks: Vec<usize>,
  /// Its blocks alone.
  inside: BTreeSet<usize>,
  /// Its checks that aren't needed once it's been asked about.
  checks: HashSet<Var>,
  /// What its index starts at, and what it stays below.
  start: Var,
  limit: Var,
  /// The fewest rounds it's worth asking for.
  fewest: i64,
  /// The most rounds that nothing overflows in, if each of `lows` is as low as it says.
  rounds: i64,
  lows: Vec<Low>,
  ends: Ends,
  lengths: Vec<Length>,
  /// The array that it sets elements of, for the loop with no checks to do in place.
  table: Option<Table>,
}

/// A length to be asked about.
#[derive(PartialEq)]
struct Length {
  /// From before the loop, or what gives it.
  of: Result<Var, Op>,
  /// What's added to the loop's own index, for a range that doesn't start at 0.
  from: Option<Var>,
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

fn find(func: &Function, loops: &Loops, head: usize, inside: &BTreeSet<usize>) -> Option<Found> {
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
  let copied = inside.iter().flat_map(|b| &func.blocks[*b].insts);
  let (mut most, fewest) = match copied.clone().any(|i| matches!(i.op, Op::Vector(..))) {
    true => (MOST_WITHIN, FEWEST_WITH_VECTORS),
    false => (MOST_COPIED, FEWEST),
  };
  let size = copied.filter(|i| !matches!(i.op, Op::ArithOk(..))).count();
  if size > MOST_WITHIN {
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
  let is_set = |i: &Inst| in_place::is_set(func, &i.op);
  if !insts().all(|i| is_light(func, &i.op) || is_store(func, &i.op) || is_set(i)) {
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
  if !oks.iter().all(|ok| branched(ok.0)) {
    return None;
  }

  let (_, Op::IntLt(count, limit)) = made.get(cond)? else {
    return None;
  };
  let at = func.blocks[head].params.iter().position(|p| p == count)?;

  // The checks of an index: the block, the condition, the index, and the length.
  let mut within: Vec<(usize, Var, Var, Var)> = Vec::new();
  for b in inside {
    let Terminator::Branch {
      cond,
      then,
      otherwise,
    } = &func.blocks[*b].term
    else {
      continue;
    };
    let goes_in = |t: &Target| inside.contains(&(t.block.0 as usize));
    match made.get(cond) {
      Some((_, Op::IntWithin(i, length)))
        if goes_in(then) && !goes_in(otherwise) && branched(*cond) =>
      {
        within.push((*b, *cond, *i, *length));
      }
      _ => {}
    }
  }
  // (That of the array the loop goes over is one LLVM knows to hold.)
  let limit_is = func.blocks.iter().flat_map(|b| &b.insts);
  let limit_is = limit_is.clone().find(|i| i.dest == Some(*limit));
  let is_limit = |length: &Var| {
    length == limit || limit_is.is_some_and(|i| made.get(length).map(|m| m.1) == Some(&i.op))
  };
  let mut trends = Trends {
    func,
    inside,
    head,
    into: &into,
    made: &made,
    params: &params,
    known: HashMap::from([(*count, Trend::Up)]),
    ends: Ends {
      index: *count,
      ..Ends::default()
    },
    set: Vec::new(),
  };
  // One that sets elements is only worth it if nothing's left in it that stops the program, or asks.
  let mut table = None;
  if insts().any(is_set) {
    let mut found = in_place::find(&mut trends, loops)?;
    found.low.retain(|v| {
      let kind = Kind::Num(NumTy::U32);
      let mut with = trends.clone();
      let is_known = func.kind(*v) != Kind::Int && with.of(*v) == Some(Trend::Same);
      if is_known {
        with.ask(Ask::In(*v, kind), true);
        trends = with;
      }
      is_known
    });
    table = Some(found);
  }
  // Those of an index worked out from the loop's own (`xs[i * 8 + 3]`): it only goes up, or only
  // down, so it's one that the array has in every round if it is in the first and the last. Only
  // where it's checked in every round: `if i > 0 { xs[i - 1] }` isn't in the first.
  let ends_of: Vec<usize> = into[&head]
    .iter()
    .copied()
    .filter(|b| inside.contains(b))
    .collect();
  // (One that sets elements is to have none left, so those are asked whether they're in every round or not.)
  let in_place = table.is_some();
  // Gives whether the loop is short enough to be made twice.
  let mut ask_within = |trends: &mut Trends, checks: &mut HashSet<Var>| {
    for (b, cond, i, length) in &within {
      let every = ends_of.iter().all(|end| loops.dominates(*b, *end));
      if !(every || in_place) || checks.contains(cond) || i == count && is_limit(length) {
        continue;
      }
      let mut with = trends.clone();
      if with.within(*i, *length, in_place).is_some() {
        *trends = with;
        checks.insert(*cond);
        most += MORE_FOR_EACH;
      }
    }
    size <= most
  };

  let growth = || Growth {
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
  // Running sums of vectors, where what's added is known to be small. (Others are checked in each round, as they were.)
  let mut sums: Vec<(Var, i128, i128)> = Vec::new();
  for inst in insts() {
    let (Op::Vector(VectorOp::Fits(ArithOp::Add), of), Some(ok)) = (&inst.op, inst.dest) else {
      continue;
    };
    let Kind::Vector(num, _) = func.kind(of[0]) else {
      continue;
    };
    let mut growth = growth();
    let (Some(all), Some(most)) = (Range::of_kind(Kind::Num(num)), growth.most(of[0], of[1]))
    else {
      continue;
    };
    let is_low = |s: &Start| matches!(s, Start::Known(n) if *n <= all.hi / 2);
    if branched(ok) && growth.starts.iter().all(is_low) && all.hi / 2 / most >= fewest.into() {
      sums.push((ok, all.hi, most));
    }
  }

  if oks.is_empty() && sums.is_empty() && !in_place {
    if !func.blocks[head].params.iter().any(|p| has_float(func, *p)) {
      return None;
    }
    let mut checks = HashSet::new();
    let mut lengths: Vec<Length> = Vec::new();
    for (_, cond, i, length) in &within {
      let from = match made.get(i) {
        None if i == count => None,
        Some((_, Op::IntAdd(a, b))) if a == count && !own(b) => Some(*b),
        Some((_, Op::IntAdd(a, b))) if b == count && !own(a) => Some(*a),
        _ => continue,
      };
      let of = match made.get(length) {
        Some((_, op @ (Op::ArrayLen(of) | Op::BytesLen(of)))) if !own(of) => Err((*op).clone()),
        None if !own(length) => Ok(*length),
        _ => continue,
      };
      if from.is_none() && is_limit(length) {
        continue;
      }
      checks.insert(*cond);
      let length = Length { of, from };
      if !lengths.contains(&length) {
        lengths.push(length);
      }
    }
    if !ask_within(&mut trends, &mut checks) || checks.is_empty() {
      return None;
    }
    let mut blocks: Vec<usize> = blocks.into_iter().collect();
    blocks.sort_unstable();
    return Some(Found {
      head,
      before,
      blocks,
      inside: inside.clone(),
      checks,
      start: entry.args[at],
      limit: *limit,
      fewest,
      rounds: MOST_ROUNDS,
      lows: Vec::new(),
      ends: trends.ends,
      lengths,
      table: None,
    });
  }

  let mut counters = Vec::new();
  for (ok, op, a, b) in &oks {
    let mut with = trends.clone();
    if with.fits(*op, *a, *b).is_some() {
      trends = with;
      continue;
    }
    let mut growth = growth();
    let most = match op {
      ArithOp::Add => growth.most(*a, *b),
      _ => None,
    };
    let Some(most) = most else {
      // (What's in an array, say.)
      let (block, _) = made[ok];
      table.as_mut()?.note(func, block, (*ok, *op, *a, *b))?;
      continue;
    };
    counters.push((Range::of_kind(func.kind(*a))?.hi, most, growth.starts));
  }
  counters.extend(sums.iter().map(|(_, all, most)| (*all, *most, Vec::new())));
  // Each may use half of what its kind holds in the loop, and start as high as the other half.
  let rounds = counters.iter().map(|(all, most, _)| all / 2 / most);
  let rounds = rounds.min().unwrap_or(i128::MAX).min(MOST_ROUNDS.into());
  if rounds == 0 || (rounds < fewest.into() && !trends.ends.asks.is_empty()) {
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

  let mut checks = oks.iter().map(|ok| ok.0).collect::<HashSet<Var>>();
  checks.extend(sums.iter().map(|sum| sum.0));
  let is_short = match rounds >= fewest.into() {
    true => ask_within(&mut trends, &mut checks),
    false => size <= most,
  };
  if !is_short {
    return None;
  }
  if in_place {
    let goes_out = |b: &&usize| {
      let targets = func.blocks[**b].term.targets();
      targets
        .iter()
        .any(|t| !inside.contains(&(t.block.0 as usize)))
    };
    let mut stops = inside.iter().filter(|b| **b != head).filter(goes_out);
    let is_asked = |b: &usize| match &func.blocks[*b].term {
      Terminator::Branch { cond, .. } => checks.contains(cond),
      _ => false,
    };
    if !stops.all(is_asked) {
      return None;
    }
  }
  let mut blocks: Vec<usize> = blocks.into_iter().collect();
  blocks.sort_unstable();
  Some(Found {
    head,
    before,
    blocks,
    inside: inside.clone(),
    checks,
    start: entry.args[at],
    limit: *limit,
    fewest,
    rounds: rounds as i64,
    lows,
    ends: trends.ends,
    lengths: Vec::new(),
    table,
  })
}

/// Whether it's a float, or an object with one.
fn has_float(func: &Function, v: Var) -> bool {
  let is_float = |k: Kind| match k {
    Kind::Number => true,
    Kind::Num(n) | Kind::Vector(n, _) => n.is_float(),
    _ => false,
  };
  let of = func.kind(v);
  is_float(of)
    || field_kinds(func)
      .iter()
      .any(|((object, _), k)| *object == of && is_float(*k))
}

/// The kind of each object's fields, for those `func` makes or reads.
pub(super) fn field_kinds(func: &Function) -> HashMap<(Kind, usize), Kind> {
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
pub(super) fn is_light(func: &Function, op: &Op) -> bool {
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
        | Op::WordAt { .. }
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
        | Op::Vector(..)
    ),
  }
}

/// Whether it's `store` of a vector, which changes the array it's given: that's the loop's alone from the first round
/// on, unless something else holds it, and then the first makes a copy.
fn is_store(func: &Function, op: &Op) -> bool {
  matches!(op, Op::ArraySet(_, _, v) if matches!(func.kind(*v), Kind::Vector(..)))
}

/// What a running value starts from.
enum Start {
  Known(i128),
  Leaf(Leaf),
}

/// How a running value grows: what's added to it in a round, if that's only ever constants.
struct Growth<'f> {
  func: &'f Function,
  inside: &'f BTreeSet<usize>,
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

  fn starts_from(&mut self, mut v: Var, mut path: Vec<usize>) {
    // (Of an object made before the loop, that field is what it was made with.)
    while let (Some(i), Some(Op::MakeObject { fields, .. })) = (path.first(), self.op_of(v)) {
      let Some(field) = fields.get(*i) else { break };
      v = *field;
      path.remove(0);
    }
    self.starts.push(match self.constant(v) {
      Some(n) if path.is_empty() => Start::Known(n),
      _ => Start::Leaf((v, path)),
    });
  }

  /// What gives `v`, in the loop or before it.
  fn op_of(&self, v: Var) -> Option<&Op> {
    let mut insts = self.func.blocks.iter().flat_map(|b| &b.insts);
    insts.find(|i| i.dest == Some(v)).map(|i| &i.op)
  }

  /// What `v` is in every round, if that's known. For a vector it's how far each of its numbers is from 0, as a sum of
  /// those can go past either end.
  fn constant(&self, v: Var) -> Option<i128> {
    match self.op_of(v) {
      Some(Op::NumConst(Num::Int(n))) => Some(*n),
      Some(Op::Vector(VectorOp::Splat, x)) => self.constant(x[0]).map(i128::abs),
      _ => None,
    }
  }

  /// The most that `v` ever is, where it's known never to be below 0: a constant, or how many of a mask's answers are so.
  /// For a vector it's the furthest that any of its numbers can be from 0.
  fn at_most(&self, v: Var) -> Option<i128> {
    // (What a call gave is what's jumped on with, where its body is in place of it.)
    if let Some((block, i)) = self.params.get(&v).filter(|(b, _)| *b != self.head) {
      let given = self.given(*block, *i);
      let each: Option<Vec<i128>> = given.iter().map(|v| self.at_most(*v)).collect();
      return each?.into_iter().max();
    }
    match self.made.get(&v).map(|(_, op)| *op) {
      Some(Op::Vector(VectorOp::Count, args)) => match self.func.kind(args[0]) {
        Kind::Mask(count) => Some(count.into()),
        _ => None,
      },
      // Four products of a `u8` and an `i8`.
      Some(Op::Vector(VectorOp::Dot4, _)) => Some(4 * 255 * 128),
      // (One below 0 is a large number of a type that has none.)
      Some(Op::Vector(VectorOp::Convert, from)) => {
        match (self.func.kind(from[0]), self.func.kind(v)) {
          (Kind::Vector(from, _), Kind::Vector(to, _))
            if from.is_int()
              && to.bits() > from.bits()
              && (to.is_signed() || !from.is_signed()) =>
          {
            let all = Range::of_kind(Kind::Num(from))?;
            Some(all.hi.max(-all.lo))
          }
          _ => None,
        }
      }
      // (Every type of integer holds as many as there can be.)
      Some(Op::Convert(from)) if self.func.kind(v).is_integer() => {
        let is_count = matches!(
          self.made.get(from),
          Some((_, Op::Vector(VectorOp::Count, _)))
        );
        is_count.then(|| self.at_most(*from)).flatten()
      }
      _ => self.constant(v),
    }
  }

  fn sum(&mut self, a: Var, b: Var, path: &[usize]) -> Option<i128> {
    let (to, n) = match (self.at_most(a), self.at_most(b)) {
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
        Op::Vector(VectorOp::Arith(ArithOp::Add), of) => self.sum(of[0], of[1], path)?,
        Op::Vector(VectorOp::Splat, _) => {
          let n = self.constant(v)?;
          self.starts.push(Start::Known(n));
          0
        }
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

/// How a value changes as the index goes up.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Trend {
  Same,
  /// Never less than it was.
  Up,
  /// Never more.
  Down,
}

impl Trend {
  fn opposite(self) -> Trend {
    match self {
      Trend::Same => Trend::Same,
      Trend::Up => Trend::Down,
      Trend::Down => Trend::Up,
    }
  }

  /// That of a sum. `None` if it could go either way.
  fn and(self, other: Trend) -> Option<Trend> {
    match (self, other) {
      (Trend::Same, t) | (t, Trend::Same) => Some(t),
      (a, b) => (a == b).then_some(a),
    }
  }
}

/// What's to be so, for both the first index and the last, for all that's worked out from it to
/// be what it means.
#[derive(Clone, Copy, PartialEq)]
enum Ask {
  /// (Of the operation's operands.)
  Fits(ArithOp, Var, Var),
  /// An integer is in this kind.
  In(Var, Kind),
  /// It isn't below 0.
  Positive(Var),
  /// An index is one that an array of this length has.
  Within(Var, Var),
  /// An `Int` is far enough from either end of what it holds for a sum of two to fit.
  Small(Var),
}

/// What to work out ahead for the first index and for the last.
///
/// A sum of values that each only go up, or are the same in every round, only goes up. So it's
/// between what it is in the first round and the last, and if those fit, so do the others.
#[derive(Clone)]
pub(super) struct Ends {
  pub(super) index: Var,
  /// What's worked out, in order: what gives each, and whether it's the same in every round.
  steps: Vec<(Var, Op, bool)>,
  /// Each, and whether it's the same in every round.
  asks: Vec<(Ask, bool)>,
  /// Other names for values, by which they come to a block.
  names: HashMap<Var, Var>,
}

impl Default for Ends {
  fn default() -> Ends {
    Ends {
      index: Var(0),
      steps: Vec::new(),
      asks: Vec::new(),
      names: HashMap::new(),
    }
  }
}

#[derive(Clone)]
pub(super) struct Trends<'f> {
  pub(super) func: &'f Function,
  pub(super) inside: &'f BTreeSet<usize>,
  pub(super) head: usize,
  pub(super) into: &'f HashMap<usize, Vec<usize>>,
  pub(super) made: &'f HashMap<Var, (usize, &'f Op)>,
  pub(super) params: &'f HashMap<Var, (usize, usize)>,
  known: HashMap<Var, Trend>,
  pub(super) ends: Ends,
  /// The names of the array that the loop sets elements of, if that's what it does.
  pub(super) set: Vec<Var>,
}

impl Trends<'_> {
  /// Asks for `a <op> b` to fit, and gives how it changes. `None` if that isn't known.
  fn fits(&mut self, op: ArithOp, a: Var, b: Var) -> Option<Trend> {
    let (x, y) = (self.of(a)?, self.of(b)?);
    if (x, y) == (Trend::Same, Trend::Same) {
      self.ask(Ask::Fits(op, a, b), true);
      return Some(Trend::Same);
    }
    let trend = match op {
      ArithOp::Add => x.and(y)?,
      ArithOp::Sub => x.and(y.opposite())?,
      ArithOp::Mul => {
        let trend = x.and(y)?;
        self.ask(Ask::Positive(a), x == Trend::Same);
        self.ask(Ask::Positive(b), y == Trend::Same);
        trend
      }
      _ => return None,
    };
    self.ask(Ask::Fits(op, a, b), false);
    Some(trend)
  }

  /// Asks for the index `i` to be within `length`, which is the same in every round. (Not for an
  /// index that is too, unless `all` are to be: LLVM asks that once by itself.)
  fn within(&mut self, i: Var, length: Var, all: bool) -> Option<()> {
    self.same(length)?;
    let is_same = self.of(i)? == Trend::Same;
    if is_same && !all {
      return None;
    }
    self.ask(Ask::Within(i, length), is_same);
    Some(())
  }

  fn ask(&mut self, ask: Ask, same: bool) {
    let unsigned = |v| Range::of_kind(self.func.kind(v)).is_some_and(|r| r.lo == 0);
    let known = match ask {
      Ask::Positive(v) => unsigned(v) || self.constant(v).is_some_and(|n| n >= 0),
      Ask::Small(v) => self.constant(v).is_some_and(|n| n.abs() < 1 << 62),
      _ => false,
    };
    if !known && !self.ends.asks.contains(&(ask, same)) {
      self.ends.asks.push((ask, same));
    }
  }

  /// The integer `v` always is.
  pub(super) fn constant(&self, v: Var) -> Option<i128> {
    let mut insts = self.func.blocks.iter().flat_map(|b| &b.insts);
    match insts.find(|i| i.dest == Some(v)).map(|i| &i.op) {
      Some(Op::NumConst(Num::Int(n))) => Some(*n),
      Some(Op::Int(n)) => Some(i128::from(*n)),
      _ => None,
    }
  }

  /// How `v` changes, with what it's worked out from added to the steps.
  pub(super) fn of(&mut self, v: Var) -> Option<Trend> {
    if let Some(trend) = self.known.get(&v) {
      return Some(*trend);
    }
    let trend = match (self.made.get(&v), self.params.get(&v)) {
      (Some((_, op)), _) => {
        let op = (*op).clone();
        let trend = self.of_op(v, &op)?;
        self.ends.steps.push((v, op, trend == Trend::Same));
        trend
      }
      (_, Some((block, _))) if *block == self.head => return None,
      // The same however it's come to.
      (_, Some((block, i))) => {
        let from = self.into[block].iter();
        if !from.clone().all(|b| self.inside.contains(b)) {
          return None;
        }
        let targets = from.flat_map(|b| self.func.blocks[*b].term.targets());
        let to = targets.filter(|t| t.block.0 as usize == *block);
        let mut given = to.map(|t| t.args[*i]);
        let one = given.next()?;
        if !given.all(|v| v == one) {
          return None;
        }
        let trend = self.of(one)?;
        self.ends.names.insert(v, one);
        trend
      }
      (None, None) => Trend::Same,
    };
    self.known.insert(v, trend);
    Some(trend)
  }

  fn of_op(&mut self, v: Var, op: &Op) -> Option<Trend> {
    match op {
      Op::Number(_) | Op::NumConst(_) | Op::Int(_) => Some(Trend::Same),
      // (A loop that's light sets none.)
      Op::LoadGlobal(_) if Range::of_kind(self.func.kind(v)).is_some() => Some(Trend::Same),
      Op::ArrayLen(of) | Op::BytesLen(of) if self.as_long_as(*of).is_some() => Some(Trend::Same),
      Op::Field(of, _) | Op::ArrayLen(of) | Op::BytesLen(of) | Op::IntToNumber(of) => {
        self.same(*of)
      }
      // (There are no checks on these, which are the index of a range that starts anywhere.)
      Op::IntAdd(a, b) | Op::IntSub(a, b) => {
        let (x, y) = (self.of(*a)?, self.of(*b)?);
        let trend = match op {
          Op::IntAdd(..) => x.and(y)?,
          _ => x.and(y.opposite())?,
        };
        if trend != Trend::Same {
          self.ask(Ask::Small(*a), x == Trend::Same);
          self.ask(Ask::Small(*b), y == Trend::Same);
        }
        Some(trend)
      }
      Op::Convert(of) => {
        let trend = self.of(*of)?;
        let kind = self.func.kind(v);
        if trend != Trend::Same {
          let (from, to) = (Range::of_kind(self.func.kind(*of))?, Range::of_kind(kind)?);
          if from.lo < to.lo || from.hi > to.hi {
            self.ask(Ask::In(*of, kind), false);
          }
        }
        Some(trend)
      }
      Op::Arith(ArithOp::Div, a, b) if self.constant(*b).is_some_and(|n| n > 0) => {
        self.of(*b)?;
        self.of(*a)
      }
      Op::Arith(ArithOp::Rem, a, b) if self.constant(*b).is_some_and(|n| n > 0) => {
        self.of(*b)?;
        self.same(*a)
      }
      Op::Arith(op @ (ArithOp::Add | ArithOp::Sub | ArithOp::Mul), a, b) => {
        Range::of_kind(self.func.kind(v))?;
        self.fits(*op, *a, *b)
      }
      _ => None,
    }
  }

  /// The array from before the loop that `v` is as long as: `v`, or one the loop is given and then only sets elements
  /// of. That's a name for it as far as its length goes, and nothing else is worked out from an array that changes.
  fn as_long_as(&mut self, v: Var) -> Option<Var> {
    let mut set = v;
    // (With an element set or not, by which way the round went.)
    if self.set.contains(&v) {
      let is_first = |p: &&Var| self.set.contains(p);
      set = *self.func.blocks[self.head].params.iter().find(is_first)?;
    }
    while let Some(before) = self.set_from(set) {
      set = before;
    }
    let (block, i) = match self.params.get(&set) {
      Some((block, i)) if *block == self.head => (*block, *i),
      _ => return None,
    };
    let mut first = None;
    for from in &self.into[&block] {
      for t in self.func.blocks[*from].term.targets() {
        if t.block.0 as usize != block {
          continue;
        }
        let mut given = t.args[i];
        if !self.inside.contains(from) {
          first = Some(given);
          continue;
        }
        while let Some(before) = self.set_from(given) {
          given = before;
        }
        if given != set && !(self.set.contains(&given) && self.set.contains(&set)) {
          return None;
        }
      }
    }
    let first = first?;
    self.ends.names.insert(v, first);
    Some(first)
  }

  /// The array that `v` is with an element set, or that it's another name for.
  fn set_from(&self, v: Var) -> Option<Var> {
    if let Some((_, op)) = self.made.get(&v) {
      return match op {
        Op::ArraySet(xs, ..) => Some(*xs),
        _ => None,
      };
    }
    let (block, i) = self.params.get(&v).filter(|(b, _)| *b != self.head)?;
    let from = self.into[block].iter();
    let targets = from.flat_map(|b| self.func.blocks[*b].term.targets());
    let mut given = targets
      .filter(|t| t.block.0 as usize == *block)
      .map(|t| t.args[*i]);
    let one = given.next()?;
    given.all(|v| v == one).then_some(one)
  }

  fn same(&mut self, v: Var) -> Option<Trend> {
    self.of(v).filter(|t| *t == Trend::Same)
  }
}

/// A question: whether a variable is true, once what comes before it is worked out.
type Question = (Var, Vec<Inst>);

/// The questions of whether all that's worked out from the index fits, with `first` and `last`
/// as what it is in those rounds.
fn ask_ends(func: &mut Function, ends: &Ends, first: Var, last: Var) -> Vec<Question> {
  let mut questions = Vec::new();
  let mut insts = Vec::new();
  let mut same: HashMap<Var, Var> = HashMap::new();
  for (index, is_first) in [(first, true), (last, false)] {
    let mut now = same.clone();
    now.insert(ends.index, index);
    let named = |now: &HashMap<Var, Var>, v: Var| {
      let mut v = v;
      while let Some(of) = ends.names.get(&v) {
        v = *of;
      }
      now.get(&v).copied().unwrap_or(v)
    };
    for (v, op, once) in &ends.steps {
      if *once && !is_first {
        continue;
      }
      let mut op = op.clone();
      for v in op.operands_mut() {
        *v = named(&now, *v);
      }
      let kind = func.kind(*v);
      let made = add(func, &mut insts, kind, op);
      now.insert(*v, made);
      if *once {
        same.insert(*v, made);
      }
    }
    for (ask, once) in &ends.asks {
      if *once && !is_first {
        continue;
      }
      let mut is = |func: &mut Function, op: Op| {
        let cond = add(func, &mut insts, Kind::Bool, op);
        questions.push((cond, std::mem::take(&mut insts)));
      };
      match *ask {
        Ask::Fits(op, a, b) => is(func, Op::ArithOk(op, named(&now, a), named(&now, b))),
        Ask::Within(i, length) => is(func, Op::IntWithin(named(&now, i), named(&now, length))),
        Ask::Positive(v) => {
          let v = named(&now, v);
          within(func, &mut questions, &mut insts, v, Some(0), None);
        }
        Ask::Small(v) => {
          let v = named(&now, v);
          let (least, most) = (Some(-(1 << 62)), Some((1 << 62) - 1));
          within(func, &mut questions, &mut insts, v, least, most);
        }
        Ask::In(v, kind) => {
          let v = named(&now, v);
          let from = Range::of_kind(func.kind(v)).expect("an integer");
          let to = Range::of_kind(kind).expect("an integer");
          let least = (from.lo < to.lo).then_some(to.lo);
          let most = (from.hi > to.hi).then_some(to.hi);
          within(func, &mut questions, &mut insts, v, least, most);
        }
      }
    }
  }
  questions
}

/// Asks whether an integer is no less than `least`, and no more than `most`.
fn within(
  func: &mut Function,
  questions: &mut Vec<Question>,
  insts: &mut Vec<Inst>,
  v: Var,
  least: Option<i128>,
  most: Option<i128>,
) {
  let kind = func.kind(v);
  for (end, is_least) in [(least, true), (most, false)] {
    let Some(end) = end else { continue };
    let op = match kind {
      // (There's only "less than" for these, and one past either end is one too.)
      Kind::Int => {
        let past = if is_least { end - 1 } else { end + 1 };
        let past = add(func, insts, kind, Op::Int(past as i64));
        match is_least {
          true => Op::IntLt(past, v),
          false => Op::IntLt(v, past),
        }
      }
      _ => {
        let end = add(func, insts, kind, Op::NumConst(Num::Int(end)));
        Op::Compare(if is_least { CmpOp::Ge } else { CmpOp::Le }, v, end)
      }
    };
    let cond = add(func, insts, Kind::Bool, op);
    questions.push((cond, std::mem::take(insts)));
  }
}

/// Makes the loop again without its checks, and asks which to go to.
fn rewrite(func: &mut Function, found: Found) {
  let Terminator::Jump(entry) = func.blocks[found.before].term.clone() else {
    unreachable!("found by its jump to the loop");
  };
  let mut quick = copy_unchecked(func, &found);
  if let Some(table) = &found.table {
    quick = table.ask(func, quick, &entry);
  }
  let quick = Target {
    block: quick,
    ..entry.clone()
  };

  let lengths = ask_lengths(func, &found);
  if found.ends.asks.is_empty() && !lengths.is_empty() {
    return go_by(func, found.before, lengths, quick, entry);
  }

  // From 0 to as many rounds as that. (A range longer than an `Int` holds gives less than 0.)
  let mut insts = Vec::new();
  let length = Op::IntSub(found.limit, found.start);
  let mut rounds = add(func, &mut insts, Kind::Int, length);
  let mut most = found.rounds + 1;
  if !found.ends.asks.is_empty() {
    // Or from the fewest it's worth it for, so that there's a first and a last.
    let fewest = add(func, &mut insts, Kind::Int, Op::Int(found.fewest));
    rounds = add(func, &mut insts, Kind::Int, Op::IntSub(rounds, fewest));
    most -= found.fewest;
  }
  let most = add(func, &mut insts, Kind::Int, Op::Int(most));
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

  if !found.ends.asks.is_empty() {
    let mut insts = Vec::new();
    let one = add(func, &mut insts, Kind::Int, Op::Int(1));
    let last = add(func, &mut insts, Kind::Int, Op::IntSub(found.limit, one));
    let mut asked = ask_ends(func, &found.ends, found.start, last);
    asked[0].1.splice(0..0, insts);
    questions.extend(asked);
  }
  questions.extend(lengths);

  go_by(func, found.before, questions, quick, entry);
}

/// The questions of whether its index is always one that each array has.
///
/// What's added to the index is at least 0, so adding it to the limit gives the end of the range
/// that the limit was worked out from, and not more than an `Int` holds.
fn ask_lengths(func: &mut Function, found: &Found) -> Vec<Question> {
  let mut questions = Vec::new();
  if found.lengths.is_empty() {
    return questions;
  }
  let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
  let start = insts.find(|i| i.dest == Some(found.start)).map(|i| &i.op);
  if !matches!(start, Some(Op::Int(n)) if *n >= 0) {
    within(
      func,
      &mut questions,
      &mut Vec::new(),
      found.start,
      Some(0),
      None,
    );
  }
  let mut froms = Vec::new();
  for Length { of, from } in &found.lengths {
    let mut insts = Vec::new();
    let mut end = found.limit;
    if let Some(from) = from {
      if !froms.contains(from) {
        froms.push(*from);
        within(func, &mut questions, &mut insts, *from, Some(0), None);
      }
      end = add(func, &mut insts, Kind::Int, Op::IntAdd(*from, end));
    }
    let length = match of {
      Ok(v) => *v,
      Err(op) => add(func, &mut insts, Kind::Int, op.clone()),
    };
    let short = add(func, &mut insts, Kind::Bool, Op::IntLt(length, end));
    let fits = add(func, &mut insts, Kind::Bool, Op::Not(short));
    questions.push((fits, insts));
  }
  questions
}

/// Ends block `at` by asking each question, to go to `quick` if all of them hold, and to `entry` if
/// one doesn't.
fn go_by(
  func: &mut Function,
  mut at: usize,
  questions: Vec<Question>,
  quick: Target,
  entry: Target,
) {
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

pub(super) fn add(func: &mut Function, insts: &mut Vec<Inst>, kind: Kind, op: Op) -> Var {
  let dest = var(func, kind);
  insts.push(Inst {
    dest: Some(dest),
    op,
    at: None,
  });
  dest
}
/// Works out the places that the loop with no checks reads and writes in 64 bits all along.
///
/// `i * 32 + from` in 32 bits, made a place in an array, is one LLVM works out from the start in each round: it can't
/// say that it goes up by 32, as it doesn't know that it fits. All that's worked out from the index does here, or the
/// loop wouldn't have been come to, and so it's the same in 64.
struct Wider<'f> {
  /// What's worked out from the index and changes with it. All of it was asked about.
  steps: HashMap<Var, &'f Op>,
  names: &'f HashMap<Var, Var>,
}

impl Wider<'_> {
  fn widen(&self, func: &mut Function, insts: &mut Vec<Inst>) {
    let mut now = Vec::new();
    for mut inst in std::mem::take(insts) {
      let is_place = inst.dest.is_some_and(|d| func.kind(d) == Kind::Int);
      if let (true, Op::Convert(v)) = (is_place, &mut inst.op) {
        let narrow = matches!(func.kind(*v), Kind::Num(t) if t.is_int() && t.bits() < 64);
        if narrow && self.steps.contains_key(&self.named(*v)) {
          *v = self.of(func, &mut now, *v);
        }
      }
      now.push(inst);
    }
    *insts = now;
  }

  fn named(&self, mut v: Var) -> Var {
    while let Some(of) = self.names.get(&v) {
      v = *of;
    }
    v
  }

  /// `v` as an `i64`.
  fn of(&self, func: &mut Function, insts: &mut Vec<Inst>, v: Var) -> Var {
    let v = self.named(v);
    let wide = Kind::Num(NumTy::I64);
    // (A `u64` can be more than an `i64` holds, on the way to a place that isn't.)
    let steps = self.steps.get(&v);
    let op = match steps.filter(|_| func.kind(v) != Kind::Num(NumTy::U64)) {
      Some(Op::Convert(from)) if func.kind(*from).is_integer() || func.kind(*from) == Kind::Int => {
        return self.of(func, insts, *from);
      }
      Some(Op::Arith(op, a, b)) => {
        let (a, b) = (self.of(func, insts, *a), self.of(func, insts, *b));
        Op::Arith(*op, a, b)
      }
      _ if func.kind(v) == wide => return v,
      _ => Op::Convert(v),
    };
    add(func, insts, wide, op)
  }
}

/// The loop again, going on from each check as if it held. Gives where it starts.
fn copy_unchecked(func: &mut Function, found: &Found) -> BlockId {
  let first = func.blocks.len();
  let places = found.blocks.iter().enumerate();
  let place: HashMap<usize, u32> = places.map(|(i, b)| (*b, (first + i) as u32)).collect();
  let mut new: HashMap<Var, Var> = HashMap::new();
  let steps = found.ends.steps.iter().filter(|(_, _, same)| !same);
  let wider = Wider {
    steps: steps.map(|(v, op, _)| (*v, op)).collect(),
    names: &found.ends.names,
  };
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
    wider.widen(func, &mut block.insts);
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
  if let Some(table) = &found.table {
    let inside: Vec<usize> = found
      .blocks
      .iter()
      .copied()
      .filter(|b| found.inside.contains(b))
      .collect();
    table.rewrite(func, found.head, &inside, &place, &mut new);
  }
  rename(func, first, |v| *v = new.get(v).copied().unwrap_or(*v));
  BlockId(place[&found.head])
}
