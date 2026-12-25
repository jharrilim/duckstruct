//! Has a loop take each element out of the array it goes through, when nothing else holds that (see
//! docs/design/taken-elements.md).
//!
//! In `for x in xs { x.push(1) }`, `xs` holds each `x` until the loop is done with all of them, so `x` is
//! held twice and the push would copy it. But if nothing else holds `xs`, and it's only dropped
//! after, nobody can tell if an element that's been read is still in it. So it's taken: the loop has
//! what was the array's reference, and leaves a zero value there, which there's nothing to drop of.
//!
//! Whether anything else holds the array is asked once, ahead of the loop (`ArrayLone`). It can't come to
//! be held in the loop, where it's only read. If something does, each element is `dup`ed as before.
//!
//! Only done for elements that something consumes, themselves or a part of them. For those only read there's
//! no counting to save.
//!
//! Runs once the `dup`s and `drop`s are written, and before any are moved: an element's `dup` is right after
//! it's read.

use std::collections::HashSet;

use super::unique::{loops, Loop};
use super::{Function, Inst, Kind, Op, Var, VarInfo};

/// `consumed` are the variables that are consumed, or that something consumed was read out of. `held`
/// are those something else holds for as long as the function runs, which it doesn't count.
pub(super) fn take_elements(func: &mut Function, consumed: &HashSet<Var>, held: &HashSet<Var>) {
  let read = |b: &super::Block| {
    let mut insts = b.insts.iter();
    insts.any(|i| matches!(i.op, Op::ArrayGet(..)) && i.dest.is_some_and(|d| consumed.contains(&d)))
  };
  if !func.blocks.iter().any(read) {
    return;
  }
  for looped in loops(func) {
    for param in 0..func.blocks[looped.head].params.len() {
      while let Some(at) = element(func, &looped, param, consumed, held) {
        take(func, &looped, at);
      }
    }
  }
}

/// Where a loop reads an element: the block, and which instruction there.
type At = (usize, usize);

/// Where `looped` reads an element that it can take, at its counter `param`.
fn element(
  func: &Function,
  looped: &Loop,
  param: usize,
  consumed: &HashSet<Var>,
  held: &HashSet<Var>,
) -> Option<At> {
  let counter = func.blocks[looped.head].params[param];
  if func.kind(counter) != Kind::Int || !goes_up(func, looped, param) {
    return None;
  }
  let mut blocks: Vec<usize> = looped.blocks.iter().copied().collect();
  blocks.sort();
  for b in blocks {
    for (n, i) in func.blocks[b].insts.iter().enumerate() {
      let (Op::ArrayGet(xs, at), Some(x)) = (&i.op, i.dest) else {
        continue;
      };
      let counted = func.blocks[b].insts.get(n + 1);
      if *at == counter
        && consumed.contains(&x)
        && !held.contains(xs)
        && counted.is_some_and(|i| i.op == Op::Dup(x))
        && once_a_round(func, looped, b)
        && only_read_there(func, looped, *xs, x)
      {
        return Some((b, n));
      }
    }
  }
  None
}

/// Whether a loop's counter is higher in each round than in the one before.
fn goes_up(func: &Function, looped: &Loop, param: usize) -> bool {
  let counter = func.blocks[looped.head].params[param];
  let insts = || func.blocks.iter().flat_map(|b| &b.insts);
  let gives = |v: Var| insts().find(|i| i.dest == Some(v)).map(|i| &i.op);
  let is_more = |v: Var| match gives(v) {
    Some(Op::IntAdd(a, by)) if *a == counter => matches!(gives(*by), Some(Op::Int(n)) if *n > 0),
    _ => false,
  };
  looped.last.iter().all(|b| {
    let targets = func.blocks[*b].term.targets().into_iter();
    let mut again = targets.filter(|t| t.block.0 as usize == looped.head);
    again.all(|t| is_more(t.args[param]))
  })
}

/// The blocks that can be come to from `start`, but for what's only come to through `end`.
fn come_to(func: &Function, start: usize, end: Option<usize>) -> HashSet<usize> {
  let mut seen = HashSet::new();
  let mut next = vec![start];
  while let Some(b) = next.pop() {
    for t in func.blocks[b].term.targets() {
      let to = t.block.0 as usize;
      if Some(to) != end && seen.insert(to) {
        next.push(to);
      }
    }
  }
  seen
}

/// Whether block `b` isn't in a loop within this one.
fn once_a_round(func: &Function, looped: &Loop, b: usize) -> bool {
  !come_to(func, b, Some(looped.head)).contains(&b)
}

/// Whether nothing reads an element of `xs` from when the loop starts, but for the loop reading `x`, and
/// nothing comes to hold it.
fn only_read_there(func: &Function, looped: &Loop, xs: Var, x: Var) -> bool {
  let made = func.blocks.iter().position(|b| {
    let mut insts = b.insts.iter();
    b.params.contains(&xs) || insts.any(|i| i.dest == Some(xs))
  });
  if made.is_some_and(|b| looped.blocks.contains(&b)) {
    return false;
  }
  // A function value that only borrows the array reads it wherever that's used.
  let captured =
    |i: &Inst| matches!(&i.op, Op::MakeFunc { captures, .. } if captures.contains(&xs));
  if func.blocks.iter().flat_map(|b| &b.insts).any(captured) {
    return false;
  }
  // (Where it's made again, it's another array.)
  let mut after = come_to(func, looped.head, made);
  // It's gone through again, by a loop around this one.
  if after.contains(&looped.before) {
    return false;
  }
  after.insert(looped.head);
  after.iter().all(|b| {
    let block = &func.blocks[*b];
    let fine = |i: &Inst| match &i.op {
      Op::ArrayLen(_) => true,
      Op::ArrayGet(from, _) => *from == xs && i.dest == Some(x),
      Op::Drop(_) => !looped.blocks.contains(b),
      _ => false,
    };
    let mut uses = block.insts.iter();
    uses.all(|i| !i.op.operands().contains(&xs) || fine(i)) && !block.term.operands().contains(&xs)
  })
}

/// Takes the element read at `at`, in place of its `dup`.
fn take(func: &mut Function, looped: &Loop, (b, n): At) {
  let inst = &func.blocks[b].insts[n];
  let (Op::ArrayGet(xs, i), Some(x)) = (inst.op.clone(), inst.dest) else {
    return;
  };
  let ahead = &func.blocks[looped.before].insts;
  let mut asked = ahead.iter().filter(|i| i.op == Op::ArrayLone(xs));
  let lone = asked.next().and_then(|i| i.dest).unwrap_or_else(|| {
    func.vars.push(VarInfo {
      kind: Kind::Bool,
      name: None,
    });
    let lone = Var(func.vars.len() as u32 - 1);
    func.blocks[looped.before].insts.push(Inst {
      dest: Some(lone),
      op: Op::ArrayLone(xs),
      at: None,
    });
    lone
  });
  func.blocks[b].insts[n + 1].op = Op::ArrayTake { xs, i, x, lone };
}
