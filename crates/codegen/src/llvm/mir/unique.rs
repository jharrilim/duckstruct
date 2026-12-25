//! Asks once whether anything else holds an array that a loop sets elements of (see
//! docs/design/array-set.md).
//!
//! `ArraySet` changes the array in place when nothing else holds it, which it asks each time by
//! reading the count. LLVM can't leave that out: for all it knows, writing an element changes the
//! count. But an array that `set`, `push` or a loop has just made is held by the variable it's in
//! and nothing else, until that variable is `dup`ed. This runs once the `dup`s are written
//! (`ownership`), so where there are none, every `ArraySet` of it is an `ArrayPut`, which doesn't
//! ask.
//!
//! A loop's running array is one of those from its second round. For the first, it's made one
//! ahead of the loop (`ArrayOwnIf`, a copy where something does hold it), but only if each round
//! that's finished sets an element of it, and only where there'll be a round: so there's never a
//! copy that there wouldn't have been.

use std::collections::{HashMap, HashSet};

use super::{Block, Function, Inst, Kind, Op, Program, Terminator, Var, VarInfo};

/// Rewrites the `ArraySet`s of every function of `program`, which has its `dup`s and `drop`s.
pub(crate) fn ask_once(program: &mut Program) {
  for f in program.functions.iter_mut().chain([&mut program.main]) {
    let sets = |b: &Block| b.insts.iter().any(|i| matches!(i.op, Op::ArraySet(..)));
    if f.blocks.iter().any(sets) {
      ask_once_in(f);
    }
  }
}

fn ask_once_in(func: &mut Function) {
  let mut lone = Lone::of(func);
  lone.settle(func, None);
  put(func, &lone.vars, 0..func.blocks.len());
  for looped in loops(func) {
    for p in 0..func.blocks[looped.head].params.len() {
      own_ahead(func, &looped, p);
    }
  }
}

/// A loop: a block that's come back to from others, and what's between.
pub(super) struct Loop {
  pub(super) head: usize,
  /// The one way in: a block that jumps to `head`.
  pub(super) before: usize,
  /// Those that go back to `head`.
  pub(super) last: Vec<usize>,
  pub(super) blocks: HashSet<usize>,
}

/// The loops of `func` with one way in, the outer ones first.
pub(super) fn loops(func: &Function) -> Vec<Loop> {
  let order = func.reverse_postorder();
  let above = func.immediate_dominators(&order);
  let before = ways_to(func, &order);
  let mut found = Vec::new();
  for head in order.iter().map(|b| b.0 as usize) {
    let (last, ways_in): (Vec<usize>, Vec<usize>) = before[head]
      .iter()
      .partition(|b| dominates(&above, head, **b));
    let [way_in] = ways_in[..] else { continue };
    if last.is_empty() || !matches!(func.blocks[way_in].term, Terminator::Jump(_)) {
      continue;
    }
    let mut blocks = HashSet::from([head]);
    let mut left = last.clone();
    while let Some(b) = left.pop() {
      if blocks.insert(b) {
        left.extend(&before[b]);
      }
    }
    found.push(Loop {
      head,
      before: way_in,
      last,
      blocks,
    });
  }
  found
}

/// The blocks that go to each block, of those that can be reached.
fn ways_to(func: &Function, order: &[super::BlockId]) -> Vec<Vec<usize>> {
  let mut before = vec![Vec::new(); func.blocks.len()];
  for b in order {
    for t in func.block(*b).term.targets() {
      before[t.block.0 as usize].push(b.0 as usize);
    }
  }
  before
}

/// Whether every way to `b` is through `a`.
fn dominates(above: &[Option<usize>], a: usize, mut b: usize) -> bool {
  while a != b {
    match above[b] {
      Some(up) => b = up,
      None => return false,
    }
  }
  true
}

/// Arrays that only the variable they're in holds.
#[derive(Clone)]
struct Lone {
  vars: HashSet<Var>,
}

impl Lone {
  /// Those that may be: ones just made, and those given to a block, but for any that's `dup`ed.
  /// (Which is how anything else would come to hold it.)
  fn of(func: &Function) -> Lone {
    let mut vars = HashSet::new();
    for (b, block) in func.blocks.iter().enumerate() {
      if b != 0 {
        vars.extend(&block.params);
      }
      for inst in &block.insts {
        if let Op::ArrayReserve(_) | Op::ArrayPush(..) | Op::ArraySet(..) | Op::ArrayPut(..) =
          inst.op
        {
          vars.extend(inst.dest);
        }
      }
    }
    vars.retain(|v| matches!(func.kind(*v), Kind::Array(_)));
    for inst in func.blocks.iter().flat_map(|b| &b.insts) {
      if let Op::Dup(v) = &inst.op {
        vars.remove(v);
      }
    }
    Lone { vars }
  }

  /// Leaves out those given to a block that may be given one that isn't. `Some` of a loop is for
  /// what holds within its rounds, given that it does of the array it's started with.
  fn settle(&mut self, func: &Function, within: Option<&Loop>) {
    loop {
      let mut out = Vec::new();
      for (b, block) in func.blocks.iter().enumerate() {
        for t in block.term.targets() {
          let to = t.block.0 as usize;
          if within.is_some_and(|l| b == l.before && to == l.head) {
            continue;
          }
          let given = func.blocks[to].params.iter().zip(&t.args);
          out.extend(given.filter_map(|(p, v)| (!self.vars.contains(v)).then_some(*p)));
        }
      }
      let had = self.vars.len();
      for p in out {
        self.vars.remove(&p);
      }
      if self.vars.len() == had {
        return;
      }
    }
  }
}

/// Has each `ArraySet` in `blocks` of one of `lone` not ask.
fn put(func: &mut Function, lone: &HashSet<Var>, blocks: impl IntoIterator<Item = usize>) {
  for b in blocks {
    for inst in &mut func.blocks[b].insts {
      if let Op::ArraySet(xs, i, v) = inst.op {
        if lone.contains(&xs) {
          inst.op = Op::ArrayPut(xs, i, v);
        }
      }
    }
  }
}

/// Has the array that's the parameter `param` of the loop's first block held by nothing else ahead
/// of it, if each round sets an element of it.
fn own_ahead(func: &mut Function, looped: &Loop, param: usize) -> Option<()> {
  let head = &func.blocks[looped.head];
  let array = head.params[param];
  if !matches!(func.kind(array), Kind::Array(_)) {
    return None;
  }
  // Whether there's a round is the last thing the first block asks.
  let Terminator::Branch {
    cond,
    then,
    otherwise,
  } = &head.term
  else {
    return None;
  };
  let inside = |b: super::BlockId| looped.blocks.contains(&(b.0 as usize));
  let goes_on = match (inside(then.block), inside(otherwise.block)) {
    (true, false) => true,
    (false, true) => false,
    _ => return None,
  };
  if !head.insts.iter().all(|i| only_asks(&i.op)) {
    return None;
  }
  let order = func.reverse_postorder();
  let above = func.immediate_dominators(&order);
  let sets = |b: &usize| {
    let of_it = |i: &Inst| matches!(i.op, Op::ArraySet(xs, ..) if xs == array);
    func.blocks[*b].insts.iter().any(of_it)
  };
  // Going on to another round, or leaving but for stopping the program, is after a `set`.
  let leaving = looped.blocks.iter().filter(|b| {
    **b != looped.head
      && func.blocks[**b]
        .term
        .targets()
        .iter()
        .any(|t| !inside(t.block) && !stops(func, t.block.0 as usize))
  });
  let set_in = looped.blocks.iter().find(|b| {
    sets(b)
      && looped.last.iter().all(|l| dominates(&above, **b, *l))
      && leaving.clone().all(|l| dominates(&above, **b, *l))
  });
  set_in?;
  // It's then alone in every round, if what a round gives the next is. (After the loop it may not
  // be, where there wasn't a round. So those given to a block that isn't in it are what they are
  // without this.)
  let mut always = Lone::of(func);
  let mut lone = always.clone();
  always.settle(func, None);
  for (b, block) in func.blocks.iter().enumerate() {
    if b == looped.head || !looped.blocks.contains(&b) {
      let given = block.params.iter().filter(|p| **p != array);
      for p in given.filter(|p| !always.vars.contains(p)) {
        lone.vars.remove(p);
      }
    }
  }
  lone.settle(func, Some(looped));
  if !lone.vars.contains(&array) {
    return None;
  }

  let (cond, head) = (*cond, head.clone());
  let Terminator::Jump(start) = func.blocks[looped.before].term.clone() else {
    return None;
  };
  let mut is: HashMap<Var, Var> = head
    .params
    .iter()
    .copied()
    .zip(start.args.clone())
    .collect();
  for inst in &head.insts {
    let mut inst = inst.clone();
    for v in inst.op.operands_mut() {
      *v = *is.get(v).unwrap_or(v);
    }
    if let Some(d) = inst.dest {
      let copy = var_like(func, d);
      is.insert(d, copy);
      inst.dest = Some(copy);
    }
    func.blocks[looped.before].insts.push(inst);
  }
  let owned = var_like(func, array);
  let cond = *is.get(&cond).unwrap_or(&cond);
  let before = &mut func.blocks[looped.before];
  before.insts.push(Inst {
    dest: Some(owned),
    op: Op::ArrayOwnIf(start.args[param], cond, goes_on),
    at: None,
  });
  for t in before.term.targets_mut() {
    t.args[param] = owned;
  }
  put(func, &lone.vars, looped.blocks.iter().copied());
  Some(())
}

/// Another variable of the kind of `v`.
fn var_like(func: &mut Function, v: Var) -> Var {
  let kind = func.kind(v);
  func.vars.push(VarInfo { kind, name: None });
  Var(func.vars.len() as u32 - 1)
}

/// Whether the program stops at block `b`, or soon after.
fn stops(func: &Function, b: usize) -> bool {
  match &func.blocks[b].term {
    Terminator::Abort | Terminator::Fail(..) | Terminator::FailWith { .. } => true,
    Terminator::Jump(t) if t.block.0 as usize > b => stops(func, t.block.0 as usize),
    _ => false,
  }
}

/// Whether doing it once more ahead of a loop makes no difference.
fn only_asks(op: &Op) -> bool {
  matches!(
    op,
    Op::Int(_)
      | Op::Number(_)
      | Op::NumConst(_)
      | Op::Bool(_)
      | Op::IntAdd(..)
      | Op::IntSub(..)
      | Op::IntLt(..)
      | Op::IntEq(..)
      | Op::IntWithin(..)
      | Op::IntToNumber(_)
      | Op::NumberToInt(_)
      | Op::Compare(..)
      | Op::ArrayLen(_)
  )
}
