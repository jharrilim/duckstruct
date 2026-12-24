//! A loop that makes an array for another to read, and that loop, as one:
//!
//! ```text
//! let doubled = for x in xs { x * 2 }
//! for y in doubled |0| |acc| acc + y
//! ```
//!
//! Each element is made as it's come to, and the array never is. The first loop may choose which
//! it makes one for (`for x in xs where x > 0 { x * 2 }`): the second's running values then pass
//! through the times it doesn't.
//!
//! What the second loop does for the first elements comes before the first loop has made the
//! last, so it's only done where that can't be told: `effects` says what each may do (see
//! docs/design/effects.md). Where the second can stop the program, or is left early, and the
//! first would have done something by then, the rest of the first is run on the way out.
//!
//! Run before the ownership pass, which then keeps what the first loop reads for as long as
//! the second runs, and before `stream_splits`, as the first may be all that reads the pieces
//! of a string.

use std::collections::{BTreeSet, HashMap, HashSet};

use super::effects::{Effects, Facts, Loops};
use super::split::names_of_main;
use super::{Block, BlockId, Function, Inst, Kind, Op, Program, Target, Terminator, Var, VarInfo};

/// `shown` is whether a debugger is to show the program's top-level names, which have to be
/// there for it.
pub(crate) fn merge_loops(program: &mut Program, shown: bool) {
  let makes = |f: &Function| {
    let mut insts = f.blocks.iter().flat_map(|b| &b.insts);
    insts.any(|i| starts_array(&i.op))
  };
  if !makes(&program.main) && !program.functions.iter().any(makes) {
    return;
  }
  let effects = Effects::of(program);
  let own = match shown {
    true => HashSet::new(),
    false => names_of_main(program),
  };
  for f in program.functions.iter_mut().filter(|f| makes(f)) {
    merge_all(f, &HashSet::new(), &effects);
  }
  merge_all(&mut program.main, &own, &effects);
}

fn merge_all(func: &mut Function, own: &HashSet<String>, effects: &Effects) {
  thread_joins(func);
  // (One at a time, as each moves the instructions the others are found by.)
  while let Some(found) = find(func, own, effects) {
    rewrite(func, found);
  }
}

/// Where an instruction is: its block, and which of the block's it is.
type At = (usize, usize);

/// Whether it's an array that a loop fills: with room for one of each, or nothing in it yet.
fn starts_array(op: &Op) -> bool {
  match op {
    Op::ArrayReserve(_) => true,
    Op::MakeArray { elems, .. } => elems.is_empty(),
    _ => false,
  }
}

/// An array that one loop puts elements in, one at most each time round, and another reads in
/// order.
struct Found {
  /// The variables that are the array.
  array: HashSet<Var>,
  /// The instructions there's no need for without it.
  gone: HashSet<At>,
  maker: Maker,
  user: User,
  /// The array that `user` makes, to be pushed to, as how many it'll hold isn't known.
  pushed: Option<Pushed>,
  /// The ways out of `user` that the rest of `maker` is run on, each from a block to another.
  drains: Vec<(usize, usize)>,
  /// What to call each variable that's another now.
  same: HashMap<Var, Var>,
}

struct Maker {
  /// The block that goes to it.
  before: usize,
  /// Its first block, and its last, which counts.
  head: usize,
  end: usize,
  /// Where the element is put in the array.
  put: At,
  /// Its blocks, and those that stop the program from it.
  blocks: BTreeSet<usize>,
}

struct User {
  /// Its first block, and those that go to it from outside, and from its own end.
  head: usize,
  before: Vec<usize>,
  again: Vec<usize>,
  read: At,
  /// Which of its first block's parameters is its count, if there's no need for that.
  uncounted: Option<usize>,
}

struct Pushed {
  reserved: At,
  put: At,
}

fn find(func: &Function, own: &HashSet<String>, effects: &Effects) -> Option<Found> {
  let mut defined: HashMap<Var, At> = HashMap::new();
  let mut made: Vec<At> = Vec::new();
  let order = func.reverse_postorder();
  for b in order.iter().map(|b| b.0 as usize) {
    for (i, inst) in func.blocks[b].insts.iter().enumerate() {
      defined.extend(inst.dest.map(|d| (d, (b, i))));
      if starts_array(&inst.op) {
        made.push((b, i));
      }
    }
  }
  if made.is_empty() {
    return None;
  }
  let search = Search {
    func,
    own,
    effects,
    defined,
    loops: Loops::of(func),
    order,
  };
  made.into_iter().find_map(|at| search.array(at))
}

struct Search<'f> {
  func: &'f Function,
  /// The top-level names that are only other names for what they're set to.
  own: &'f HashSet<String>,
  effects: &'f Effects,
  defined: HashMap<Var, At>,
  loops: Loops,
  order: Vec<BlockId>,
}

/// A loop that counts from 0, by one, up to a limit.
struct Counted {
  head: usize,
  /// Which of its first block's parameters is the count.
  count: Var,
  limit: Var,
  /// The blocks that go to it from outside, and from its own end.
  before: Vec<usize>,
  again: Vec<usize>,
}

/// Everything that can be come to from inside a loop but where it goes when it's done.
struct Inside {
  blocks: BTreeSet<usize>,
  /// Whether it can be left before it's done, other than by stopping the program.
  leaves: bool,
}

/// How many times a loop's drains may repeat it: this many instructions in all.
const MOST_REPEATED: usize = 200;

impl Search<'_> {
  fn made(&self, v: Var) -> Option<&Op> {
    let (b, i) = *self.defined.get(&v)?;
    Some(&self.func.blocks[b].insts[i].op)
  }

  /// The array made at `started`, if it can go.
  fn array(&self, started: At) -> Option<Found> {
    let func = self.func;
    let start = &func.blocks[started.0].insts[started.1];
    let mut gone = HashSet::from([started]);
    let array = self.names_of(start.dest?, &mut gone)?;

    // Its length, one element put in it and one read are all it's for.
    let (mut lengths, mut puts, mut reads) = (Vec::new(), Vec::new(), Vec::new());
    for b in self.order.iter().map(|b| b.0 as usize) {
      match &func.blocks[b].term {
        Terminator::Jump(_) => {}
        Terminator::Branch { cond, .. } if !array.contains(cond) => {}
        term if term.operands().iter().any(|v| array.contains(v)) => return None,
        _ => {}
      }
      for (i, inst) in func.blocks[b].insts.iter().enumerate() {
        match &inst.op {
          _ if gone.contains(&(b, i)) => {}
          Op::ArrayLen(v) if array.contains(v) => lengths.push(((b, i), inst.dest?)),
          Op::ArrayGet(v, at) if array.contains(v) => reads.push(((b, i), *at, inst.dest?)),
          Op::ArrayInit(v, at, element) if array.contains(v) && !array.contains(element) => {
            puts.push(((b, i), Some(*at), *element))
          }
          Op::ArrayPush(v, element) if array.contains(v) && !array.contains(element) => {
            puts.push(((b, i), None, *element))
          }
          // (A debugger is to show it.)
          Op::DebugBind(_, v) if array.contains(v) => return None,
          op if op.operands().iter().any(|v| array.contains(v)) => return None,
          _ => {}
        }
      }
    }
    let ([(put, put_at, element)], [(read, read_at, piece)]) = (&puts[..], &reads[..]) else {
      return None;
    };
    if func.kind(*element) != func.kind(*piece) {
      return None;
    }
    let (making, maker) = self.maker(started.0, *put, &array)?;
    if let Some(at) = put_at {
      // (One each time round, and as many as it's made for.)
      let Op::ArrayReserve(size) = start.op else {
        return None;
      };
      let same_size = match (self.made(size), self.made(making.limit)) {
        (Some(Op::ArrayLen(a)), Some(Op::ArrayLen(b))) => a == b,
        _ => size == making.limit,
      };
      if *at != making.count || !same_size || self.come_from(maker.end) != [put.0] {
        return None;
      }
    }

    // The one that reads it does so for each there is.
    let using = self.counted(*read_at)?;
    let head = &func.blocks[using.head];
    let Terminator::Branch {
      cond,
      then,
      otherwise: done,
    } = &head.term
    else {
      return None;
    };
    let is_length = |v: Var| lengths.iter().any(|(_, n)| *n == v);
    let kept = |i: &usize| !gone.contains(&(using.head, *i));
    if using.head == maker.head
      || using.before.contains(&maker.head)
      || then.block.0 as usize != read.0
      || !then.args.is_empty()
      || self.come_from(read.0) != [using.head]
      || !is_length(using.limit)
      || (0..head.insts.len()).filter(kept).count() != 1
      || !self.loops.dominates(maker.head, using.head)
      || self.runs_again(&using, maker.head)
    {
      return None;
    }

    // Where it's known how many there were: once the second loop's done.
    let after = done.block.0 as usize;
    let after = (self.come_from(after) == [using.head]).then_some(after);
    let is_after = |b: usize| after.is_some_and(|a| self.loops.dominates(a, b));
    // (What the first loop also counts mustn't be asked for before then either.)
    let also = func.blocks[maker.head].params.iter();
    let also: HashSet<Var> = also
      .copied()
      .filter(|p| *p != making.count && !array.contains(p))
      .collect();
    let mut pushed = None;
    let mut same = HashMap::from([(*piece, *element)]);
    let each = put_at.is_some();
    if each {
      // (Below 0, a limit isn't how long the array would be.)
      let known = matches!(self.made(making.limit), Some(Op::ArrayLen(_)));
      let asked = |n: Var| {
        self
          .reads_of(n)
          .any(|(b, i)| self.dest(b, i) != Some(*cond))
      };
      if !known && lengths.iter().any(|(_, n)| asked(*n)) {
        return None;
      }
      same.insert(using.count, making.count);
      same.extend(lengths.iter().map(|(_, n)| (*n, making.limit)));
    } else {
      for (b, i) in lengths.iter().flat_map(|(_, n)| self.reads_of(*n)) {
        if self.dest(b, i) == Some(*cond) || is_after(b) {
          continue;
        }
        let at = (b, i?);
        if pushed.is_some() || !matches!(self.op(at), Op::ArrayReserve(_)) {
          return None;
        }
        pushed = Some(self.pushed(at, &using)?);
      }
      same.extend(lengths.iter().map(|(_, n)| (*n, using.count)));
    }
    let outside = |v: &Var| {
      let mut reads = self.reads_of(*v);
      reads.any(|(b, _)| !maker.blocks.contains(&b) && !is_after(b))
    };
    if also.iter().any(outside) {
      return None;
    }

    // Its count, if anything but the loop itself reads that.
    let slot = head.params.iter().position(|p| *p == using.count)?;
    let counts_up = |b: usize, i: Option<usize>| {
      let next = i.and_then(|i| func.blocks[b].insts[i].dest);
      let counts = matches!(i.map(|i| self.op((b, i))), Some(Op::IntAdd(..)));
      let mut reads = next.into_iter().flat_map(|n| self.reads_of(n));
      counts && reads.all(|(b, i)| i.is_none() && using.again.contains(&b))
    };
    let counted = self.reads_of(using.count).any(|(b, i)| {
      let own = i.is_some_and(|i| {
        (b, i) == *read || pushed.as_ref().is_some_and(|p: &Pushed| p.put == (b, i))
      });
      !own && self.dest(b, i) != Some(*cond) && !counts_up(b, i)
    });
    let asked = lengths.iter().any(|(_, n)| {
      let mut reads = self.reads_of(*n);
      reads.any(|(b, _)| is_after(b))
    });
    let uncounted = (each || !counted && !asked).then_some(slot);
    if !each && uncounted.is_some() {
      let ups = using.again.iter().flat_map(|b| {
        let targets = func.blocks[*b].term.targets();
        let to = targets
          .into_iter()
          .filter(|t| t.block.0 as usize == using.head);
        to.map(|t| t.args[slot]).collect::<Vec<_>>()
      });
      gone.extend(ups.filter_map(|v| self.defined.get(&v)));
    }

    let drains = self.may_mix(&maker, &using, &gone)?;
    gone.extend(self.defined.get(cond));
    gone.extend(lengths.iter().map(|(at, _)| *at));
    gone.extend([*put, *read]);
    Some(Found {
      array,
      gone,
      maker,
      user: User {
        head: using.head,
        before: using.before,
        again: using.again,
        read: *read,
        uncounted,
      },
      pushed,
      drains,
      same,
    })
  }

  /// The loop that puts elements in the array, at `put`, if it does nothing but that.
  fn maker(&self, started: usize, put: At, array: &HashSet<Var>) -> Option<(Counted, Maker)> {
    let func = self.func;
    let end = self.goes_to(put.0)?.block.0 as usize;
    let again = self.goes_to(end)?;
    let head = again.block.0 as usize;
    let Terminator::Branch {
      cond,
      then,
      otherwise,
    } = &func.blocks[head].term
    else {
      return None;
    };
    let Some(Op::IntLt(count, _)) = self.made(*cond) else {
      return None;
    };
    let counted = self.counted(*count)?;
    let [before] = counted.before[..] else {
      return None;
    };
    let body = then.block.0 as usize;
    let one = |vars: &[Var]| vars.iter().filter(|v| array.contains(v)).count() == 1;
    let to_end = |b: usize| {
      let targets = func.blocks[b].term.targets().into_iter();
      targets.filter(|t| t.block.0 as usize == end)
    };
    let mut ends = self.come_from(end).into_iter().flat_map(to_end);
    let mut rest = func.blocks[put.0].insts[put.1 + 1..].iter();
    if counted.head != head
      || before != started
      || self.goes_to(before)?.block.0 as usize != head
      || counted.again != [end]
      || func.blocks[head].insts.len() != 1
      || !one(&func.blocks[head].params)
      || !one(&func.blocks[end].params)
      || !ends.all(|t| one(&t.args))
      || !then.args.is_empty()
      || self.come_from(body) != [head]
      || !otherwise.args.iter().all(|v| array.contains(v))
      || !rest.all(only_counts)
      || !func.blocks[end].insts.iter().all(only_counts)
    {
      return None;
    }
    let inside = self.inside(&counted)?;
    if inside.leaves {
      return None;
    }
    let maker = Maker {
      before,
      head,
      end,
      put,
      blocks: inside.blocks,
    };
    Some((counted, maker))
  }

  /// The array that has room for one of each that `using` reads, made at `reserved`, if that's
  /// all that how many there are is for.
  fn pushed(&self, reserved: At, using: &Counted) -> Option<Pushed> {
    let func = self.func;
    let array = func.blocks[reserved.0].insts[reserved.1].dest?;
    let around = self.loops.from(using.head)?;
    let mut puts = Vec::new();
    for b in around {
      for (i, inst) in func.blocks[*b].insts.iter().enumerate() {
        match &inst.op {
          Op::ArrayInit(to, at, _) if *at == using.count => puts.push(((*b, i), *to)),
          _ => {}
        }
      }
    }
    let ([(put, to)], [end]) = (&puts[..], &using.again[..]) else {
      return None;
    };
    let slot = func.blocks[using.head]
      .params
      .iter()
      .position(|p| p == to)?;
    let first = |b: &usize| {
      let targets = func.blocks[*b].term.targets().into_iter();
      let mut to = targets.filter(|t| t.block.0 as usize == using.head);
      to.all(|t| t.args[slot] == array)
    };
    let last = func.blocks[put.0].insts[put.1 + 1..]
      .iter()
      .all(only_counts);
    let given = self.goes_to(put.0)?;
    let passed = self.goes_to(*end)?.args[slot];
    let passed = func.blocks[*end].params.iter().position(|p| *p == passed)?;
    let fine = using.before.iter().all(first)
      && last
      && given.block.0 as usize == *end
      && given.args[passed] == *to
      && self.come_from(*end) == [put.0]
      && matches!(func.kind(array), Kind::Array(_));
    fine.then_some(Pushed {
      reserved,
      put: *put,
    })
  }

  fn op(&self, (b, i): At) -> &Op {
    &self.func.blocks[b].insts[i].op
  }

  fn dest(&self, b: usize, i: Option<usize>) -> Option<Var> {
    self.func.blocks[b].insts[i?].dest
  }

  /// Where `v` is read: each block, and which of its instructions, if it isn't what it ends
  /// with.
  fn reads_of(&self, v: Var) -> impl Iterator<Item = (usize, Option<usize>)> + '_ {
    self.order.iter().flat_map(move |b| {
      let b = b.0 as usize;
      let block = &self.func.blocks[b];
      let insts = block.insts.iter().enumerate();
      let insts = insts.filter(move |(_, i)| match &i.op {
        Op::DebugBind(_, shown) => *shown == v,
        op => op.operands().contains(&v),
      });
      let last = block.term.operands().contains(&v).then_some((b, None));
      insts.map(move |(i, _)| (b, Some(i))).chain(last)
    })
  }

  /// The variables that are the array `made`: what blocks are given it as, and at the top level
  /// what's read by a name it's given (which adds to `gone`). None if one might be another.
  fn names_of(&self, made: Var, gone: &mut HashSet<At>) -> Option<HashSet<Var>> {
    let func = self.func;
    let blocks = || self.order.iter().map(|b| &func.blocks[b.0 as usize]);
    let targets = || blocks().flat_map(|b| b.term.targets());
    let given = |t: &Target| {
      let params = func.block(t.block).params.iter().copied();
      params.zip(t.args.clone()).collect::<Vec<_>>()
    };
    // (One with room for them all isn't pushed to.)
    let reserved = matches!(self.made(made), Some(Op::ArrayReserve(_)));
    let mut array = HashSet::from([made]);
    let mut named: Option<(At, &String)> = None;
    loop {
      let before = array.len();
      for (param, arg) in targets().flat_map(given) {
        if array.contains(&arg) {
          array.insert(param);
        }
      }
      let insts = blocks().flat_map(|b| &b.insts);
      for inst in insts.filter(|_| !reserved) {
        if matches!(&inst.op, Op::ArrayPush(v, _) if array.contains(v)) {
          array.extend(inst.dest);
        }
      }
      for b in self.order.iter().map(|b| b.0 as usize) {
        for (i, inst) in func.blocks[b].insts.iter().enumerate() {
          match &inst.op {
            Op::StoreGlobal(name, v) if array.contains(v) && self.own.contains(name) => {
              if named.is_some_and(|(at, _)| at != (b, i)) {
                return None;
              }
              named = Some(((b, i), name));
              gone.insert((b, i));
            }
            Op::LoadGlobal(name) if named.is_some_and(|(_, n)| n == name) => {
              // (Read before it's set, it'd be nothing yet.)
              let stored = named?.0;
              let after = match b == stored.0 {
                true => i > stored.1,
                false => self.loops.dominates(stored.0, b),
              };
              if !after {
                return None;
              }
              array.extend(inst.dest);
              gone.insert((b, i));
            }
            _ => {}
          }
        }
      }
      if array.len() == before {
        break;
      }
    }
    let mixed = |(param, arg): &(Var, Var)| array.contains(param) != array.contains(arg);
    let mixed = targets().flat_map(given).any(|given| mixed(&given));
    (!mixed).then_some(array)
  }

  /// The loop `count` counts the times round of.
  fn counted(&self, count: Var) -> Option<Counted> {
    let func = self.func;
    let made = |v: Var| {
      let (b, i) = *self.defined.get(&v)?;
      Some(&func.blocks[b].insts[i].op)
    };
    let heads = self.order.iter().map(|b| b.0 as usize);
    let mut heads = heads.filter_map(|b| {
      let at = func.blocks[b].params.iter().position(|p| *p == count)?;
      Some((b, at))
    });
    let (head, at) = heads.next()?;
    let Terminator::Branch { cond, .. } = &func.blocks[head].term else {
      return None;
    };
    let limit = match made(*cond)? {
      Op::IntLt(i, n) if *i == count && self.defined[cond].0 == head => *n,
      _ => return None,
    };
    let around = self.loops.from(head)?;
    if around.contains(&self.defined.get(&limit)?.0) {
      return None;
    }
    let (mut before, mut again) = (Vec::new(), Vec::new());
    for b in self.come_from(head) {
      let targets = func.blocks[b].term.targets();
      for to in targets.iter().filter(|t| t.block.0 as usize == head) {
        match (made(to.args[at]), around.contains(&b)) {
          (Some(Op::Int(0)), false) => before.push(b),
          (Some(Op::IntAdd(i, by)), true)
            if *i == count && matches!(made(*by), Some(Op::Int(1))) =>
          {
            again.push(b)
          }
          _ => return None,
        }
      }
    }
    Some(Counted {
      head,
      count,
      limit,
      before,
      again,
    })
  }

  /// The blocks that go to `b`.
  fn come_from(&self, b: usize) -> Vec<usize> {
    let blocks = self.order.iter().map(|b| b.0 as usize);
    let goes = |from: &usize| {
      let targets = self.func.blocks[*from].term.targets();
      targets.iter().any(|t| t.block.0 as usize == b)
    };
    blocks.filter(goes).collect()
  }

  /// Where block `b` goes, if that's always the same.
  fn goes_to(&self, b: usize) -> Option<&Target> {
    match &self.func.blocks[b].term {
      Terminator::Jump(to) => Some(to),
      _ => None,
    }
  }

  /// Whether `user` can run a second time without the loop at `maker` having.
  fn runs_again(&self, user: &Counted, maker: usize) -> bool {
    let reached = self.reached(user.head, |b| b == maker);
    user.before.iter().any(|b| reached.contains(b))
  }

  /// The blocks that can be come to from `from`, itself among them, without going on from
  /// those that `end`.
  fn reached(&self, from: usize, end: impl Fn(usize) -> bool) -> HashSet<usize> {
    let mut reached = HashSet::new();
    let mut next = vec![from];
    while let Some(b) = next.pop() {
      if reached.insert(b) && !end(b) {
        let targets = self.func.blocks[b].term.targets();
        next.extend(targets.iter().map(|t| t.block.0 as usize));
      }
    }
    reached
  }

  fn inside(&self, of: &Counted) -> Option<Inside> {
    let mut inside = Inside {
      blocks: self.loops.from(of.head)?.clone(),
      leaves: false,
    };
    let ends = |b: &usize| {
      let term = &self.func.blocks[*b].term;
      matches!(term, Terminator::Ret(_) | Terminator::Cancelled)
    };
    let out = inside.blocks.iter().filter(|b| **b != of.head);
    let out = out.flat_map(|b| self.func.blocks[*b].term.targets());
    let out: HashSet<usize> = out.map(|t| t.block.0 as usize).collect();
    for b in out {
      if inside.blocks.contains(&b) {
        continue;
      }
      // (All that can come of it is that the program stops.)
      let reached = self.reached(b, |_| false);
      if reached.contains(&of.head) || reached.iter().any(ends) {
        inside.leaves = true;
      } else {
        inside.blocks.extend(reached);
      }
    }
    Some(inside)
  }

  /// Whether nobody could tell if what `maker` does came as `user` needs it, rather than all of
  /// it first, and then the ways out of `user` that the rest of `maker` has to be run on. `gone`
  /// is what won't be there.
  fn may_mix(
    &self,
    maker: &Maker,
    user: &Counted,
    gone: &HashSet<At>,
  ) -> Option<Vec<(usize, usize)>> {
    let func = self.func;
    let facts = |blocks| self.effects.of_blocks(func, &self.loops, blocks);
    let makes = facts(&maker.blocks);
    if makes.is_quiet() {
      return Some(Vec::new());
    }
    // What's between them comes first too, and always goes on to `user`.
    let mut between = Facts::default();
    let Terminator::Branch { otherwise, .. } = &func.blocks[maker.head].term else {
      return None;
    };
    let mut b = otherwise.block.0 as usize;
    while b != user.head {
      for (i, inst) in func.blocks[b].insts.iter().enumerate() {
        if !gone.contains(&(b, i)) {
          between = between.and(self.effects.of_op(&inst.op));
        }
      }
      b = self.goes_to(b)?.block.0 as usize;
    }
    let around = self.loops.from(user.head)?;
    let uses = facts(around).and(between);
    let shows = makes.acts || makes.stops || makes.endless;
    // Things happen in another order, or something else is read.
    let mixes = (makes.acts || makes.reads) && (uses.acts || uses.reads);
    // It's come to a stop, or never does, later than it did.
    let late = (makes.stops || makes.endless) && uses.acts;
    // It's never come to at all. (`user`'s own checks go out of the loop to stop, so it's a
    // function that `user` calls that stops here.)
    let never = (makes.acts || makes.stops) && uses.endless || shows && uses.stops;
    if mixes || late || never {
      return None;
    }
    let mut drains = Vec::new();
    for b in self.order.iter().map(|b| b.0 as usize) {
      if !shows || b == user.head || !around.contains(&b) {
        continue;
      }
      let out = func.blocks[b].term.targets().into_iter();
      let out = out.map(|t| t.block.0 as usize);
      drains.extend(out.filter(|t| !around.contains(t)).map(|t| (b, t)));
    }
    let insts = maker.blocks.iter().map(|b| func.blocks[*b].insts.len() + 1);
    let repeated = drains.len() * insts.sum::<usize>();
    (repeated <= MOST_REPEATED).then_some(drains)
  }
}

/// Whether it only counts a loop's times round.
fn only_counts(inst: &Inst) -> bool {
  matches!(inst.op, Op::Int(_) | Op::IntAdd(..))
}

/// The first loop goes round for both. It has the second's running values as well as its own, and
/// does what the second did with an element where it put it in the array.
fn rewrite(func: &mut Function, found: Found) {
  let Found {
    mut array,
    gone,
    maker,
    user,
    pushed,
    drains,
    same,
  } = found;
  if let Some(pushed) = pushed {
    push(func, pushed);
  }
  // The rest of the first loop for each way out, and the block that goes to it.
  let mut drained = Vec::new();
  for (from, to) in drains {
    let first = drain(func, &maker, &gone, &mut array, from, to);
    drained.push((from, to, first));
  }

  // What's done with an element.
  let mut using = std::mem::replace(&mut func.blocks[user.read.0], stopped());
  keep(&mut using, user.read.0, &gone);
  for (b, block) in func.blocks.iter_mut().enumerate() {
    if b != user.read.0 {
      keep(block, b, &gone);
    }
  }

  // The second's running values are the first's too.
  let head = std::mem::replace(&mut func.blocks[user.head], stopped());
  let without = |mut vars: Vec<Var>| {
    if let Some(at) = user.uncounted {
      vars.remove(at);
    }
    vars
  };
  let running = without(head.params);
  let Terminator::Jump(start) = func.blocks[maker.before].term.clone() else {
    unreachable!("a block that goes to a loop and elsewhere");
  };
  let Terminator::Jump(made) = func.blocks[maker.put.0].term.clone() else {
    unreachable!("an element put in an array, and then a choice");
  };
  let Terminator::Branch {
    otherwise: done, ..
  } = head.term
  else {
    unreachable!("a loop that isn't left");
  };
  let first = &mut func.blocks[maker.head];
  first.params.extend(&running);
  let Terminator::Branch { otherwise, .. } = &mut first.term else {
    unreachable!("a loop that isn't left");
  };
  let after = std::mem::replace(otherwise, done);
  func.blocks[maker.before].term = Terminator::Jump(after);
  // (An element that isn't made leaves them as they were.)
  for (b, block) in func.blocks.iter_mut().enumerate() {
    if b == maker.put.0 || !maker.blocks.contains(&b) {
      continue;
    }
    for t in block.term.targets_mut() {
      if t.block.0 as usize == maker.end {
        t.args.extend(&running);
      }
    }
  }
  let passed: Vec<Var> = running.iter().map(|v| var(func, func.kind(*v))).collect();
  let end = &mut func.blocks[maker.end];
  end.params.extend(&passed);
  if let Terminator::Jump(again) = &mut end.term {
    again.args.extend(&passed);
  }
  // The block that read the element is where it was put now.
  let put = &mut func.blocks[maker.put.0];
  put.insts.extend(using.insts);
  put.term = using.term;
  let moved = |b: usize| match b == user.read.0 {
    true => maker.put.0,
    false => b,
  };
  for (blocks, to) in [(&user.before, start), (&user.again, made)] {
    for b in blocks {
      for t in func.blocks[moved(*b)].term.targets_mut() {
        if t.block.0 as usize == user.head {
          let running = without(std::mem::take(&mut t.args));
          *t = to.clone();
          t.args.extend(running);
        }
      }
    }
  }
  for (from, to, first) in drained {
    let from = moved(from);
    for t in func.blocks[from].term.targets_mut() {
      if t.block.0 as usize == to {
        t.block = first;
        t.args.clear();
      }
    }
  }

  // Nothing's given the array.
  let given: Vec<Vec<bool>> = func
    .blocks
    .iter()
    .map(|b| b.params.iter().map(|p| !array.contains(p)).collect())
    .collect();
  for block in &mut func.blocks {
    block.params.retain(|p| !array.contains(p));
    for t in block.term.targets_mut() {
      let mut kept = given[t.block.0 as usize].iter();
      t.args.retain(|_| kept.next().copied().unwrap_or(true));
    }
  }

  let name = |v: &mut Var| {
    while let Some(now) = same.get(v) {
      *v = *now;
    }
  };
  rename(func, 0, name);
  func.drop_unreachable();
  drop_counts(func);
  thread_joins(func);
}

/// Takes out what's `gone` of `block`, which was the `b`th.
fn keep(block: &mut Block, b: usize, gone: &HashSet<At>) {
  let mut i = 0..;
  let kept = |_: &Inst| !gone.contains(&(b, i.next().unwrap_or_default()));
  block.insts.retain(kept);
}

/// Pushes to the array made at `reserved`, rather than making it with room for them all.
fn push(func: &mut Function, Pushed { reserved, put }: Pushed) {
  let start = &mut func.blocks[reserved.0].insts[reserved.1];
  let Some(Kind::Array(arr)) = start.dest.map(|d| func.vars[d.0 as usize].kind) else {
    unreachable!("an array that isn't one");
  };
  start.op = Op::MakeArray {
    arr,
    elems: Vec::new(),
  };
  let grown = var(func, Kind::Array(arr));
  let block = &mut func.blocks[put.0];
  let inst = &mut block.insts[put.1];
  let Op::ArrayInit(to, _, element) = inst.op else {
    unreachable!("an element put somewhere else");
  };
  inst.op = Op::ArrayPush(to, element);
  inst.dest = Some(grown);
  for v in block.term.operands_mut() {
    if *v == to {
      *v = grown;
    }
  }
}

/// Another of `maker`'s loop, with nothing made of the elements, for the times after the one it's
/// come to from, and then on to where `from` goes to `to`. Gives the block it starts with. Its
/// variables that are the array are added to `array`.
fn drain(
  func: &mut Function,
  maker: &Maker,
  gone: &HashSet<At>,
  array: &mut HashSet<Var>,
  from: usize,
  to: usize,
) -> BlockId {
  let targets = func.blocks[from].term.targets();
  let on = targets.into_iter().find(|t| t.block.0 as usize == to);
  let on = on.expect("a way out").clone();
  let mut blocks: Vec<usize> = maker.blocks.iter().copied().collect();
  blocks.sort_unstable();
  let first = func.blocks.len();
  let place: HashMap<usize, usize> = blocks
    .iter()
    .enumerate()
    .map(|(i, b)| (*b, first + i))
    .collect();
  let mut new: HashMap<Var, Var> = HashMap::new();
  for b in &blocks {
    let block = func.blocks[*b].clone();
    let dests = block.insts.iter().filter_map(|i| i.dest);
    for v in block.params.iter().copied().chain(dests) {
      let now = var(func, func.kind(v));
      new.insert(v, now);
      if array.contains(&v) {
        array.insert(now);
      }
    }
  }
  for b in &blocks {
    let mut block = func.blocks[*b].clone();
    keep(&mut block, *b, gone);
    for t in block.term.targets_mut() {
      if let Some(b) = place.get(&(t.block.0 as usize)) {
        t.block = BlockId(*b as u32);
      }
    }
    for v in &mut block.params {
      *v = new[v];
    }
    for inst in &mut block.insts {
      inst.dest = inst.dest.map(|d| new[&d]);
    }
    func.blocks.push(block);
  }
  let name = |v: &mut Var| *v = new.get(v).copied().unwrap_or(*v);
  rename(func, first, name);
  // (Where it goes when it's done isn't its own.)
  if let Terminator::Branch { otherwise, .. } = &mut func.blocks[place[&maker.head]].term {
    *otherwise = on;
  }

  // It goes on from where the first loop would have.
  let Terminator::Jump(made) = func.blocks[maker.put.0].term.clone() else {
    unreachable!("an element put in an array, and then a choice");
  };
  let end = func.blocks[maker.end].clone();
  let mut given: HashMap<Var, Var> = end.params.iter().copied().zip(made.args).collect();
  let mut next = Block {
    params: Vec::new(),
    ..end
  };
  for inst in &mut next.insts {
    if let Some(d) = inst.dest {
      let now = var(func, func.kind(d));
      given.insert(d, now);
      inst.dest = Some(now);
    }
  }
  for t in next.term.targets_mut() {
    t.block = BlockId(place[&maker.head] as u32);
  }
  func.blocks.push(next);
  let name = |v: &mut Var| *v = given.get(v).copied().unwrap_or(*v);
  let next = func.blocks.len() - 1;
  rename(func, next, name);
  BlockId(next as u32)
}

/// Changes what each block from the one at `first` on reads, as `name` does.
pub(super) fn rename(func: &mut Function, first: usize, name: impl Fn(&mut Var)) {
  for block in &mut func.blocks[first..] {
    for inst in &mut block.insts {
      if let Op::DebugBind(_, v) = &mut inst.op {
        name(v);
      }
      inst.op.operands_mut().into_iter().for_each(&name);
    }
    block.term.operands_mut().into_iter().for_each(&name);
  }
}

pub(super) fn var(func: &mut Function, kind: Kind) -> Var {
  func.vars.push(VarInfo { kind, name: None });
  Var(func.vars.len() as u32 - 1)
}

/// A block that nothing goes to.
fn stopped() -> Block {
  Block {
    term: Terminator::Abort,
    ..Block::empty()
  }
}

/// Takes out counting that nothing reads.
fn drop_counts(func: &mut Function) {
  loop {
    let blocks = func.blocks.iter();
    let read: HashSet<Var> = blocks
      .flat_map(|b| {
        let insts = b.insts.iter().flat_map(|i| match &i.op {
          Op::DebugBind(_, v) => vec![*v],
          op => op.operands(),
        });
        insts.chain(b.term.operands())
      })
      .collect();
    let mut changed = false;
    for block in &mut func.blocks {
      let before = block.insts.len();
      block
        .insts
        .retain(|i| !only_counts(i) || i.dest.is_some_and(|d| read.contains(&d)));
      changed |= block.insts.len() != before;
    }
    if !changed {
      break;
    }
  }
}

/// Goes straight to a loop's last block where there's another on the way that only counts, so
/// that what's done with an element is next to it: a loop is found by that.
fn thread_joins(func: &mut Function) {
  let goes_to = |func: &Function, b: usize| match &func.blocks[b].term {
    Terminator::Jump(t) if func.blocks[b].insts.iter().all(only_counts) => Some(t.block.0 as usize),
    _ => None,
  };
  for join in 1..func.blocks.len() {
    let Some(end) = goes_to(func, join) else {
      continue;
    };
    // (A last block goes to one that chooses whether to go round again.)
    let last = goes_to(func, end).is_some_and(|head| {
      let term = &func.blocks[head].term;
      head != join && matches!(term, Terminator::Branch { .. })
    });
    if !last || end == join || func.blocks[end].params.is_empty() {
      continue;
    }
    let block = func.blocks[join].clone();
    let own: HashSet<Var> = block.params.iter().copied().collect();
    let own: HashSet<Var> = own
      .into_iter()
      .chain(block.insts.iter().filter_map(|i| i.dest))
      .collect();
    let read_elsewhere = func.blocks.iter().enumerate().any(|(b, other)| {
      let insts = other.insts.iter().flat_map(|i| match &i.op {
        Op::DebugBind(_, v) => vec![*v],
        op => op.operands(),
      });
      let mut read = insts.chain(other.term.operands());
      b != join && read.any(|v| own.contains(&v))
    });
    if read_elsewhere {
      continue;
    }
    for from in 0..func.blocks.len() {
      let targets = func.blocks[from].term.targets().len();
      for t in 0..targets {
        let to = func.blocks[from].term.targets()[t].clone();
        if to.block.0 as usize != join {
          continue;
        }
        let mut now: HashMap<Var, Var> = block.params.iter().copied().zip(to.args).collect();
        for inst in &block.insts {
          let mut inst = inst.clone();
          for v in inst.op.operands_mut() {
            *v = now.get(v).copied().unwrap_or(*v);
          }
          if let Some(d) = inst.dest {
            let new = var(func, func.kind(d));
            now.insert(d, new);
            inst.dest = Some(new);
          }
          func.blocks[from].insts.push(inst);
        }
        let Terminator::Jump(on) = &block.term else {
          unreachable!("a join that goes two ways");
        };
        let mut on = on.clone();
        for v in &mut on.args {
          *v = now.get(v).copied().unwrap_or(*v);
        }
        *func.blocks[from].term.targets_mut()[t] = on;
      }
    }
  }
  func.drop_unreachable();
}
