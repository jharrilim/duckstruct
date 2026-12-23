//! A loop that makes an array for another to read, and that loop, as one:
//!
//! ```text
//! let doubled = for x in xs { x * 2 }
//! for y in doubled |0| |acc| acc + y
//! ```
//!
//! Each element is made as it's come to, and the array never is. What the second loop does for
//! the first elements then comes before the first loop has made the last, so it's only done
//! where that can't be told: `effects` says what each may do (see docs/design/effects.md).
//!
//! Run before the ownership pass, which then keeps what the first loop reads for as long as
//! the second runs, and before `stream_splits`, as the first may be all that reads the pieces
//! of a string.

use std::collections::{HashMap, HashSet};

use super::effects::{Effects, Facts, Loops};
use super::split::names_of_main;
use super::{Block, BlockId, Function, Inst, Op, Program, Target, Terminator, Var};

/// `shown` is whether a debugger is to show the program's top-level names, which have to be
/// there for it.
pub(crate) fn merge_loops(program: &mut Program, shown: bool) {
  let makes = |f: &Function| {
    let mut insts = f.blocks.iter().flat_map(|b| &b.insts);
    insts.any(|i| matches!(i.op, Op::ArrayReserve(_)))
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
  // (One at a time, as each moves the instructions the others are found by.)
  while let Some(found) = find(func, own, effects) {
    rewrite(func, found);
  }
}

/// Where an instruction is: its block, and which of the block's it is.
type At = (usize, usize);

/// An array that one loop makes an element of each time round, and another reads in order.
struct Found {
  /// The variables that are the array.
  array: HashSet<Var>,
  /// The instructions there's no need for without it.
  gone: HashSet<At>,
  /// The block that goes to the loop that makes it, and where that goes when it's done.
  before: usize,
  after: Target,
  /// The first block of that loop's body, and where the element is put in the array.
  body: usize,
  put: At,
  /// Where the element is read.
  read: At,
  /// What to call each variable that's another now.
  same: HashMap<Var, Var>,
}

fn find(func: &Function, own: &HashSet<String>, effects: &Effects) -> Option<Found> {
  let mut defined: HashMap<Var, At> = HashMap::new();
  let mut made: Vec<At> = Vec::new();
  for b in func.reverse_postorder() {
    let b = b.0 as usize;
    for (i, inst) in func.blocks[b].insts.iter().enumerate() {
      defined.extend(inst.dest.map(|d| (d, (b, i))));
      if matches!(inst.op, Op::ArrayReserve(_)) {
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
    order: func.reverse_postorder(),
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
  blocks: HashSet<usize>,
  /// Whether it can be left before it's done, other than by stopping the program.
  leaves: bool,
}

impl Search<'_> {
  /// The array made at `reserved`, if it can go.
  fn array(&self, reserved: At) -> Option<Found> {
    let func = self.func;
    let inst = |at: At| &func.blocks[at.0].insts[at.1];
    let made = |v: Var| self.defined.get(&v).map(|at| &inst(*at).op);
    let Op::ArrayReserve(size) = inst(reserved).op else {
      return None;
    };
    let mut gone = HashSet::from([reserved]);
    let array = self.names_of(inst(reserved).dest?, &mut gone)?;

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
            puts.push(((b, i), *at, *element))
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
    let (put, read) = (*put, *read);
    if func.kind(*element) != func.kind(*piece) {
      return None;
    }

    // The loop that makes it does nothing else, and puts one in each time round.
    let maker = self.counted(*put_at)?;
    let ([before], [end]) = (&maker.before[..], &maker.again[..]) else {
      return None;
    };
    let head = &func.blocks[maker.head];
    let Terminator::Branch {
      then, otherwise, ..
    } = &head.term
    else {
      return None;
    };
    let (body, goes_on) = (then.block.0 as usize, self.goes_to(put.0)?);
    let only_array = |vars: &[Var]| vars.iter().all(|v| array.contains(v));
    let counts = |i: &Inst| matches!(i.op, Op::Int(1) | Op::IntAdd(..));
    let kept = |p: &Var| *p != maker.count && !array.contains(p);
    if *before != reserved.0
      || self.goes_to(*before)?.block.0 as usize != maker.head
      || head.params.iter().any(kept)
      || head.insts.len() != 1
      || !then.args.is_empty()
      || !only_array(&otherwise.args)
      || put.1 + 1 != func.blocks[put.0].insts.len()
      || goes_on.block.0 as usize != *end
      || !only_array(&goes_on.args)
      || self.come_from(*end) != [put.0]
      || !func.blocks[*end].insts.iter().all(counts)
      || self.come_from(body) != [maker.head]
    {
      return None;
    }
    // (As many as it's made for.)
    let same_size = match (made(size), made(maker.limit)) {
      (Some(Op::ArrayLen(a)), Some(Op::ArrayLen(b))) => a == b,
      _ => false,
    };
    if size != maker.limit && !same_size {
      return None;
    }

    // The one that reads it does so first thing, for each there is.
    let user = self.counted(*read_at)?;
    let Terminator::Branch { cond, then, .. } = &func.blocks[user.head].term else {
      return None;
    };
    let is_length = |v: Var| lengths.iter().any(|(_, n)| *n == v);
    if user.head == maker.head
      || then.block.0 as usize != read.0
      || self.come_from(read.0) != [user.head]
      || !is_length(user.limit)
      || !self.loops.dominates(maker.head, user.head)
      || self.runs_again(&user, maker.head)
    {
      return None;
    }
    // (Below 0, a limit isn't how long the array would be.)
    let is_check = |i: &Inst| i.dest == Some(*cond);
    let used = |v: Var| {
      let in_block = |b: &Block| {
        let mut insts = b.insts.iter().filter(|i| !is_check(i));
        insts.any(|i| i.op.operands().contains(&v)) || b.term.operands().contains(&v)
      };
      func.blocks.iter().any(in_block)
    };
    if !matches!(made(maker.limit), Some(Op::ArrayLen(_))) && lengths.iter().any(|(_, n)| used(*n))
    {
      return None;
    }

    self.may_mix(&maker, &user, otherwise, &gone)?;
    let mut same = HashMap::from([(maker.count, user.count), (*piece, *element)]);
    same.extend(lengths.iter().map(|(_, n)| (*n, maker.limit)));
    gone.extend(lengths.iter().map(|(at, _)| *at));
    gone.extend([put, read]);
    Some(Found {
      array,
      gone,
      before: *before,
      after: otherwise.clone(),
      body,
      put,
      read,
      same,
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
    let mut array = HashSet::from([made]);
    let mut named: Option<(At, &String)> = None;
    loop {
      let before = array.len();
      for (param, arg) in targets().flat_map(given) {
        if array.contains(&arg) {
          array.insert(param);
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
  /// it first. `after` is where `maker` goes when it's done, and `gone` what won't be there.
  fn may_mix(
    &self,
    maker: &Counted,
    user: &Counted,
    after: &Target,
    gone: &HashSet<At>,
  ) -> Option<()> {
    let making = self.inside(maker)?;
    if making.leaves {
      return None;
    }
    let facts = |blocks| self.effects.of_blocks(self.func, &self.loops, blocks);
    let makes = facts(&making.blocks);
    if makes.is_quiet() {
      return Some(());
    }
    // What's between them comes first too, and always goes on to `user`.
    let mut between = Facts::default();
    let mut b = after.block.0 as usize;
    while b != user.head {
      for (i, inst) in self.func.blocks[b].insts.iter().enumerate() {
        if !gone.contains(&(b, i)) {
          between = between.and(self.effects.of_op(&inst.op));
        }
      }
      b = self.goes_to(b)?.block.0 as usize;
    }
    let using = self.inside(user)?;
    let uses = facts(&using.blocks).and(between);
    // Things happen in another order, or something else is read.
    let mixes = (makes.acts || makes.reads) && (uses.acts || uses.reads);
    // It's come to a stop, or never does, later than it did.
    let late = (makes.stops || makes.endless) && uses.acts;
    // It's never come to at all.
    let ends = uses.stops || using.leaves;
    let never = (makes.acts || makes.stops) && uses.endless
      || (makes.acts || makes.stops || makes.endless) && ends;
    (!mixes && !late && !never).then_some(())
  }
}

fn rewrite(func: &mut Function, found: Found) {
  let Found {
    array,
    gone,
    body,
    put,
    read,
    ..
  } = found;
  // What's done with the element comes after it's made.
  let mut rest = Vec::new();
  for (b, block) in func.blocks.iter_mut().enumerate() {
    for (i, inst) in std::mem::take(&mut block.insts).into_iter().enumerate() {
      if gone.contains(&(b, i)) {
        continue;
      }
      match b == read.0 && i > read.1 {
        true => rest.push(inst),
        false => block.insts.push(inst),
      }
    }
  }
  func.blocks[found.before].term = Terminator::Jump(found.after);

  // The element is made where it was read.
  let making = std::mem::replace(&mut func.blocks[body], Block::empty());
  func.blocks[body].term = Terminator::Abort;
  let using = &mut func.blocks[read.0];
  using.insts.extend(making.insts);
  let then = std::mem::replace(&mut using.term, making.term);
  if put.0 == body {
    using.insts.extend(rest);
    using.term = then;
  } else {
    func.blocks.push(Block {
      params: Vec::new(),
      insts: rest,
      term: then,
    });
    func.blocks[put.0].term = Terminator::Jump(Target {
      block: BlockId(func.blocks.len() as u32 - 1),
      args: Vec::new(),
    });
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
    while let Some(now) = found.same.get(v) {
      *v = *now;
    }
  };
  for block in &mut func.blocks {
    for inst in &mut block.insts {
      if let Op::DebugBind(_, v) = &mut inst.op {
        name(v);
      }
      inst.op.operands_mut().into_iter().for_each(name);
    }
    block.term.operands_mut().into_iter().for_each(name);
  }
  func.drop_unreachable();
}
