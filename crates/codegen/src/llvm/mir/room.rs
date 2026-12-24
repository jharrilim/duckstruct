//! An array that a loop pushes one element to in each round, made with room for all of them:
//!
//! ```text
//! for x in xs |[0]| |sums, i| sums.push(sums[i] + x)
//! ```
//!
//! Each `push` asks whether anything else holds the array, and whether it has room. A `for` knows
//! how many rounds it has before it starts, so how long the array gets is known too. Then it's
//! made that long, and a round only writes its element (see docs/design/room-ahead.md).
//!
//! Until the loop's done, how long the array is comes from the loop's count: it's as many more than
//! it started with as there have been rounds. So nothing in the loop may do anything with the
//! array but read its length and elements, and the loop may only be left at its end, or by what
//! stops the program.
//!
//! A range may be any length, though, and the program may be going to stop long before its end. So
//! room is only made at once for as many as something in memory has, or for up to `MOST`, which is
//! asked ahead of the loop. That then goes to the loop as it was if there are more.
//!
//! Run after `keep_last`, which looks for `push`es, and before the passes on loops that do little
//! enough to be done several rounds at a time, as this may be one now.

use std::collections::{BTreeSet, HashMap, HashSet};

use tycheck::typed_hir::Num;

use super::ahead::add;
use super::effects::Loops;
use super::merge::{rename, var};
use super::ranges::Range;
use super::{ArithOp, Block, BlockId, Function, Inst, Kind, Op, Program, Target, Terminator, Var};

/// The most rounds of a range that room is made for at once.
const MOST: i64 = 1 << 24;
/// The most instructions of a loop that's made twice.
const MOST_COPIED: usize = 60;

pub(crate) fn make_room(program: &mut Program) {
  for f in program.functions.iter_mut().chain([&mut program.main]) {
    let mut insts = f.blocks.iter().flat_map(|b| &b.insts);
    // (One that waits for something in each round isn't held up by this.)
    if f.coroutine || !insts.any(|i| matches!(i.op, Op::ArrayPush(..))) {
      continue;
    }
    f.drop_unreachable();
    let mut left = HashSet::new();
    while let Some(found) = find(f, &left) {
      match found.is_bounded {
        true => rewrite(f, found),
        false => {
          left.insert(found.array);
          let copied = copy(f, found);
          rewrite(f, copied);
        }
      }
    }
  }
}

struct Found {
  /// The block the loop is come to from, and where in it the array it starts with is made.
  before: usize,
  made: usize,
  /// What that has.
  elems: Vec<Var>,
  /// The array, as the loop's first block is given it.
  array: Var,
  /// The loop's count, what it starts at, and what it stays below.
  count: Var,
  start: i64,
  limit: Var,
  /// The array in a round, by whether the round's element has been pushed.
  pushed: HashMap<Var, bool>,
  blocks: BTreeSet<usize>,
  /// The loop's first block, and the one it goes to at its end.
  head: usize,
  end: usize,
  /// The blocks that are only come to from the loop, to stop.
  stops: Vec<usize>,
  /// Whether there are only as many rounds as something in memory has elements, or few.
  is_bounded: bool,
}

fn find(func: &Function, left: &HashSet<Var>) -> Option<Found> {
  let loops = Loops::of(func);
  let order = func.reverse_postorder();
  let mut before: Vec<Vec<usize>> = vec![Vec::new(); func.blocks.len()];
  for b in &order {
    for t in func.block(*b).term.targets() {
      before[t.block.0 as usize].push(b.0 as usize);
    }
  }
  let mut counted = loops.counted();
  counted.find_map(|(head, inside)| {
    let kinds = func.blocks[head].params.iter().enumerate();
    let mut arrays = kinds.filter(|(_, p)| matches!(func.kind(**p), Kind::Array(_)));
    arrays.find_map(|(at, array)| {
      let found = find_in(func, &loops, &before, head, inside, at);
      found.filter(|_| !left.contains(array))
    })
  })
}

/// The array that's the loop's parameter `at`, if it's one that each round pushes one element to.
fn find_in(
  func: &Function,
  loops: &Loops,
  before: &[Vec<usize>],
  head: usize,
  inside: &BTreeSet<usize>,
  at: usize,
) -> Option<Found> {
  let array = func.blocks[head].params[at];
  let kind = func.kind(array);
  let mut ways_in = before[head].iter().filter(|b| !inside.contains(b));
  let (Some(&way_in), None) = (ways_in.next(), ways_in.next()) else {
    return None;
  };
  let Terminator::Jump(entry) = &func.blocks[way_in].term else {
    return None;
  };

  // What it starts with: an array that's made for it.
  let insts = &func.blocks[way_in].insts;
  let made = insts.iter().position(|i| i.dest == Some(entry.args[at]))?;
  let Op::MakeArray { elems, .. } = &insts[made].op else {
    return None;
  };
  let uses: usize = func
    .blocks
    .iter()
    .map(|b| {
      let insts = b.insts.iter().flat_map(|i| i.op.operands());
      let all = insts.chain(b.term.operands());
      all.filter(|v| *v == entry.args[at]).count()
    })
    .sum();
  if uses != 1 || func.kind(entry.args[at]) != kind {
    return None;
  }

  let Terminator::Branch {
    cond, otherwise, ..
  } = &func.blocks[head].term
  else {
    return None;
  };
  let op = |v: Var| {
    let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
    insts.find(|i| i.dest == Some(v)).map(|i| &i.op)
  };
  let Some(Op::IntLt(count, limit)) = op(*cond) else {
    return None;
  };
  let counts = func.blocks[head].params.iter().position(|p| p == count)?;
  // (From there to the limit is then always a number an `Int` holds.)
  let start = match op(entry.args[counts]) {
    Some(Op::Int(n)) if (0..1 << 32).contains(n) => *n,
    _ => return None,
  };

  // Which of what's given in a round is the array, and whether that's been pushed to.
  let order = func.reverse_postorder();
  let order = || {
    let blocks = order.iter().map(|b| b.0 as usize);
    blocks.filter(|b| inside.contains(b))
  };
  let mut pushed: HashMap<Var, bool> = HashMap::from([(array, false)]);
  let mut pushes: Vec<usize> = Vec::new();
  for b in order() {
    let block = &func.blocks[b];
    if b != head {
      for (i, p) in block.params.iter().enumerate() {
        let ways = before[b].iter().flat_map(|from| {
          let targets = func.blocks[*from].term.targets().into_iter();
          targets.filter(|t| t.block.0 as usize == b)
        });
        let given: Vec<Var> = ways.map(|t| t.args[i]).collect();
        let is: Vec<bool> = given
          .iter()
          .filter_map(|v| pushed.get(v).copied())
          .collect();
        let Some(first) = is.first() else { continue };
        let first = *first;
        if is.len() != given.len() || is.iter().any(|p| *p != first) || func.kind(*p) != kind {
          return None;
        }
        pushed.insert(*p, first);
      }
    }
    for inst in &block.insts {
      match &inst.op {
        Op::ArrayPush(xs, x) if pushed.contains_key(xs) => {
          let dest = inst.dest?;
          if pushed[xs] || pushed.contains_key(x) || func.kind(dest) != kind {
            return None;
          }
          pushed.insert(dest, true);
          pushes.push(b);
        }
        Op::ArrayLen(_) | Op::ArrayGet(..) | Op::DebugBind(..) => {}
        op if op.operands().iter().any(|v| pushed.contains_key(v)) => return None,
        _ => {}
      }
    }
  }

  // Each round gives the next the array with its element, which is the only one it pushes.
  for b in &before[head] {
    if !inside.contains(b) {
      continue;
    }
    let targets = func.blocks[*b].term.targets().into_iter();
    let mut back = targets.filter(|t| t.block.0 as usize == head);
    if !back.all(|t| pushed.get(&t.args[at]) == Some(&true)) {
      return None;
    }
  }
  for (i, b) in pushes.iter().enumerate() {
    let after = reached(func, *b, |to| to == head || !inside.contains(&to));
    if pushes[i + 1..].contains(b) || pushes.iter().any(|p| after.contains(p)) {
      return None;
    }
  }

  // It's only left at its end, or to stop, and the array isn't used on the way to that. (It's not
  // as long yet as it'd be taken to be.)
  let end = otherwise.block.0 as usize;
  let mut stops: HashSet<usize> = HashSet::new();
  for b in order() {
    for t in func.blocks[b].term.targets() {
      let to = t.block.0 as usize;
      if inside.contains(&to) || (b == head && to == end) {
        continue;
      }
      if t.args.iter().any(|v| pushed.contains_key(v)) {
        return None;
      }
      stops.insert(to);
      stops.extend(reached(func, to, |_| false));
    }
  }
  if stops.contains(&end) || inside.contains(&end) || !matches!(before[end][..], [_]) {
    return None;
  }
  for b in func.reverse_postorder().iter().map(|b| b.0 as usize) {
    let block = &func.blocks[b];
    let insts = block.insts.iter().flat_map(|i| i.op.operands());
    let reads = |v: &Var| pushed.contains_key(v);
    if stops.contains(&b) {
      let mut all = insts.chain(block.term.operands());
      if matches!(block.term, Terminator::Ret(_)) || all.any(|v| reads(&v)) {
        return None;
      }
    } else if !inside.contains(&b) {
      // After it, there's only the array as it was given to the last look at whether to go on.
      let mut all = insts.chain(block.term.operands());
      if all.any(|v| reads(&v) && (v != array || !loops.dominates(end, b))) {
        return None;
      }
    } else if let Terminator::Ret(_) = block.term {
      return None;
    }
  }
  if otherwise.args.iter().any(|v| pushed.get(v) == Some(&true)) {
    return None;
  }
  if inside.iter().any(|b| match &func.blocks[*b].term {
    Terminator::Branch { cond, .. } => pushed.contains_key(cond),
    _ => false,
  }) {
    return None;
  }

  // Another copy of the loop is only worth it where there's little else in it.
  let is_bounded = is_bounded(func, *limit);
  if !is_bounded {
    let heads = loops.counted().map(|(h, _)| h);
    let size: usize = inside.iter().map(|b| func.blocks[*b].insts.len()).sum();
    let mut goes_back = inside
      .iter()
      .filter(|b| **b != head)
      .map(|b| (b, &before[*b]));
    let place: HashMap<usize, usize> = order().enumerate().map(|(i, b)| (b, i)).collect();
    let has_loop = goes_back.any(|(b, ways)| ways.iter().any(|w| place.get(w) >= place.get(b)));
    if size > MOST_COPIED || has_loop || heads.filter(|h| inside.contains(h)).count() != 1 {
      return None;
    }
  }
  let mut stops: Vec<usize> = stops.into_iter().collect();
  stops.sort_unstable();
  // (One that others go to as well can't be only this loop's, and then has nothing from it.)
  loop {
    let len = stops.len();
    let own = stops.clone();
    let from = |b: &usize| inside.contains(b) || own.contains(b);
    stops.retain(|b| before[*b].iter().all(from));
    if stops.len() == len {
      break;
    }
  }

  Some(Found {
    before: way_in,
    made,
    elems: elems.clone(),
    array,
    count: *count,
    start,
    limit: *limit,
    pushed,
    blocks: inside.clone(),
    head,
    end,
    stops,
    is_bounded,
  })
}

/// Whether an integer is no more than the length of something in memory, or than `MOST`.
fn is_bounded(func: &Function, v: Var) -> bool {
  let op = |v: Var| {
    let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
    insts.find(|i| i.dest == Some(v)).map(|i| &i.op)
  };
  let constant = |v: Var| match op(v) {
    Some(Op::Int(n)) => Some(i128::from(*n)),
    Some(Op::NumConst(Num::Int(n))) => Some(*n),
    _ => None,
  };
  let mut v = v;
  loop {
    if let Some(n) = constant(v) {
      return n <= MOST.into();
    }
    v = match op(v) {
      Some(Op::ArrayLen(_) | Op::BytesLen(_)) => return true,
      // (What's less than 0 would be a large one as an integer that can't be.)
      Some(Op::Convert(from))
        if Range::of_kind(func.kind(v)).is_some_and(|r| r.lo < 0)
          && Range::of_kind(func.kind(*from)).is_some() =>
      {
        *from
      }
      Some(Op::IntSub(from, less) | Op::Arith(ArithOp::Sub, from, less))
        if constant(*less).is_some_and(|n| n >= 0) =>
      {
        *from
      }
      _ => return false,
    };
  }
}

/// Makes the loop again, to go to if it has no more than `MOST` rounds. Gives what `rewrite` is to
/// know of that one.
fn copy(func: &mut Function, found: Found) -> Found {
  // What's read after the loop is given to that, as it's now one of two.
  let copied: Vec<usize> = found.blocks.iter().chain(&found.stops).copied().collect();
  let mut own: Vec<Var> = Vec::new();
  for b in &copied {
    own.extend(&func.blocks[*b].params);
    own.extend(func.blocks[*b].insts.iter().filter_map(|i| i.dest));
  }
  let own: HashSet<Var> = own.into_iter().collect();
  let mut after: Vec<Var> = Vec::new();
  for (b, block) in func.blocks.iter().enumerate() {
    if !copied.contains(&b) {
      let insts = block.insts.iter().flat_map(|i| i.op.operands());
      after.extend(
        insts
          .chain(block.term.operands())
          .filter(|v| own.contains(v)),
      );
    }
  }
  after.sort_unstable();
  after.dedup();
  let mut given: HashMap<Var, Var> = HashMap::new();
  for v in &after {
    let now = var(func, func.kind(*v));
    given.insert(*v, now);
    func.blocks[found.end].params.push(now);
  }
  for (b, block) in func.blocks.iter_mut().enumerate() {
    if !copied.contains(&b) {
      let insts = block.insts.iter_mut().flat_map(|i| i.op.operands_mut());
      for v in insts.chain(block.term.operands_mut()) {
        *v = given.get(v).copied().unwrap_or(*v);
      }
    }
  }
  for t in func.blocks[found.head].term.targets_mut() {
    if t.block.0 as usize == found.end {
      t.args.extend(&after);
    }
  }

  // The loop's blocks again, with names of their own.
  let first = func.blocks.len();
  let places = copied.iter().enumerate();
  let place: HashMap<usize, usize> = places.map(|(i, b)| (*b, first + i)).collect();
  let mut new: HashMap<Var, Var> = HashMap::new();
  for b in &copied {
    let mut block = func.blocks[*b].clone();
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
  let name = |v: Var| new.get(&v).copied().unwrap_or(v);
  rename(func, first, |v| *v = name(*v));

  // Each has the array it starts with made only on the way to it.
  let made = func.blocks[found.before].insts.remove(found.made);
  let Terminator::Jump(entry) = func.blocks[found.before].term.clone() else {
    unreachable!("found by its jump to the loop");
  };
  let old = made.dest.expect("an array");
  let quick = var(func, func.kind(old));
  let mut start = |dest: Var, head: usize| {
    let given = |v: &Var| if *v == old { dest } else { *v };
    func.blocks.push(Block {
      params: Vec::new(),
      insts: vec![Inst {
        dest: Some(dest),
        ..made.clone()
      }],
      term: Terminator::Jump(Target {
        block: BlockId(head as u32),
        args: entry.args.iter().map(given).collect(),
      }),
    });
    func.blocks.len() - 1
  };
  let as_it_was = start(old, found.head);
  let before = start(quick, place[&found.head]);
  let mut insts = Vec::new();
  let from = add(func, &mut insts, Kind::Int, Op::Int(found.start));
  let rounds = add(func, &mut insts, Kind::Int, Op::IntSub(found.limit, from));
  let most = add(func, &mut insts, Kind::Int, Op::Int(MOST + 1));
  let cond = add(func, &mut insts, Kind::Bool, Op::IntWithin(rounds, most));
  let to = |b: usize| Target {
    block: BlockId(b as u32),
    args: Vec::new(),
  };
  func.blocks[found.before].insts.extend(insts);
  func.blocks[found.before].term = Terminator::Branch {
    cond,
    then: to(before),
    otherwise: to(as_it_was),
  };

  Found {
    before,
    made: 0,
    array: name(found.array),
    count: name(found.count),
    pushed: found.pushed.iter().map(|(v, is)| (name(*v), *is)).collect(),
    blocks: found.blocks.iter().map(|b| place[b]).collect(),
    head: place[&found.head],
    stops: found.stops.iter().map(|b| place[b]).collect(),
    ..found
  }
}

/// The blocks that can be come to from `from`, without going through those that it `ends` at.
fn reached(func: &Function, from: usize, ends: impl Fn(usize) -> bool) -> HashSet<usize> {
  let mut found = HashSet::new();
  let mut left = vec![from];
  while let Some(b) = left.pop() {
    for t in func.blocks[b].term.targets() {
      let to = t.block.0 as usize;
      if !ends(to) && found.insert(to) {
        left.push(to);
      }
    }
  }
  found
}

fn rewrite(func: &mut Function, found: Found) {
  let kind = func.kind(found.array);
  let elems = found.elems.len() as i64;

  // As many as it starts with, and one for each round.
  let mut insts: Vec<Inst> = Vec::new();
  let more = add(func, &mut insts, Kind::Int, Op::Int(elems - found.start));
  let least = add(func, &mut insts, Kind::Int, Op::Int(elems));
  let all = add(func, &mut insts, Kind::Int, Op::IntAdd(found.limit, more));
  let none = add(func, &mut insts, Kind::Bool, Op::IntLt(all, least));
  let length = add(func, &mut insts, Kind::Int, Op::Choose(none, least, all));
  let array = add(func, &mut insts, kind, Op::ArrayReserve(length));
  for (i, elem) in found.elems.iter().enumerate() {
    let at = add(func, &mut insts, Kind::Int, Op::Int(i as i64));
    insts.push(Inst {
      dest: None,
      op: Op::ArrayInit(array, at, *elem),
      at: None,
    });
  }
  let block = &mut func.blocks[found.before].insts;
  let place = block[found.made].at;
  block.remove(found.made);
  // (Last, as the limit may be worked out after what it starts with.)
  for inst in &mut insts {
    inst.at = place;
  }
  block.extend(insts);

  // The blocks aren't given it, as it's the same one all along.
  let is_array = |v: &Var| found.pushed.contains_key(v);
  for b in 0..func.blocks.len() {
    let given: Vec<usize> = {
      let params = func.blocks[b].params.iter().enumerate();
      params
        .filter(|(_, p)| is_array(p))
        .map(|(i, _)| i)
        .collect()
    };
    if given.is_empty() {
      continue;
    }
    for i in given.iter().rev() {
      func.blocks[b].params.remove(*i);
    }
    for block in &mut func.blocks {
      for t in block.term.targets_mut() {
        if t.block.0 as usize == b {
          for i in given.iter().rev() {
            t.args.remove(*i);
          }
        }
      }
    }
  }

  for b in 0..func.blocks.len() {
    let inside = found.blocks.contains(&b);
    let mut insts = Vec::new();
    for mut inst in std::mem::take(&mut func.blocks[b].insts) {
      let first = insts.len();
      match inst.op {
        Op::ArrayLen(xs) if inside && is_array(&xs) => {
          let more = elems - found.start + i64::from(found.pushed[&xs]);
          let more = add(func, &mut insts, Kind::Int, Op::Int(more));
          inst.op = Op::IntAdd(found.count, more);
        }
        Op::ArrayPush(xs, x) if is_array(&xs) => {
          let mut at = found.count;
          if elems != found.start {
            let more = add(func, &mut insts, Kind::Int, Op::Int(elems - found.start));
            at = add(func, &mut insts, Kind::Int, Op::IntAdd(at, more));
          }
          inst.dest = None;
          inst.op = Op::ArrayInit(array, at, x);
        }
        _ => {
          for v in inst.op.operands_mut() {
            if is_array(v) {
              *v = array;
            }
          }
        }
      }
      for new in &mut insts[first..] {
        new.at = inst.at;
      }
      insts.push(inst);
    }
    func.blocks[b].insts = insts;
    for v in func.blocks[b].term.operands_mut() {
      if is_array(v) {
        *v = array;
      }
    }
  }
}
