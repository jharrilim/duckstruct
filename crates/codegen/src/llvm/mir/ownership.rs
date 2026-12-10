//! The ownership pass: inserts `dup` and `drop` so every counted value (a string, an array,
//! or an object or function value holding one) is released exactly when its last owner is
//! done with it (Perceus-style; see docs/design/memory-management.md).
//!
//! Every variable owns one reference. Each operation either *consumes* an operand (takes
//! over the reference: a call's arguments, the values put into a literal, the array
//! pushed onto and the pushed element, the left side of `+`, a stored global, a block
//! argument, the returned value) or *borrows* it (only reads it: `print`, comparisons, the
//! right side of `+`, `.length()`, a field or element read). `.push` and `+` update their
//! receiver in place when it's the only reference, so the reuse falls out of this: a
//! receiver still used afterwards is `dup`ed first, and the update copies instead. Then,
//! with liveness:
//!
//! - a consumed use that isn't the variable's last needs a `dup` before it;
//! - a variable whose last use borrows it is `drop`ped right after;
//! - a value never used is dropped where it's defined;
//! - a value live into one branch but not the other is dropped at the start of the other;
//! - a field, element or global read only borrows the container, so its result is
//!   `dup`ed to make it owned.
//!
//! Branches are first made simple: no branch passes block arguments, and every branch
//! target has a single predecessor (a new block takes over the jump when needed), so each
//! branch edge has a block of its own to put drops in.

use std::collections::{HashMap, HashSet};

use super::{Block, BlockId, Function, Inst, Kind, Op, Target, Terminator, Var};

/// Insert `dup`/`drop` into `func`. `is_counted` says which kinds of value are counted
/// (need `dup` and `drop`).
pub(crate) fn insert_rc(func: &mut Function, is_counted: impl Fn(Kind) -> bool) {
  split_branch_edges(func);
  let counted: Counted = (0..func.vars.len() as u32)
    .map(Var)
    .filter(|v| is_counted(func.kind(*v)))
    .collect();
  let live_in = liveness(func, &counted);
  let n = func.blocks.len();

  // Drops at the start of each branch target: what the branch had live but this side
  // doesn't need.
  let mut start_drops: Vec<Vec<Var>> = vec![Vec::new(); n];
  for block in &func.blocks {
    if let Terminator::Branch {
      then, otherwise, ..
    } = &block.term
    {
      let live: HashSet<Var> = live_in[then.block.0 as usize]
        .union(&live_in[otherwise.block.0 as usize])
        .copied()
        .collect();
      for target in [then.block, otherwise.block] {
        let mut dead: Vec<Var> = live
          .difference(&live_in[target.0 as usize])
          .copied()
          .collect();
        dead.sort();
        start_drops[target.0 as usize] = dead;
      }
    }
  }

  for b in 0..n {
    let live_out: HashSet<Var> = func.blocks[b]
      .term
      .targets()
      .iter()
      .flat_map(|t| live_in[t.block.0 as usize].iter().copied())
      .collect();
    let params: Vec<Var> = if b == 0 {
      func.params.clone()
    } else {
      func.blocks[b].params.clone()
    };
    let block = rewrite_block(func, &counted, b, live_out, &params, &start_drops[b]);
    func.blocks[b] = block;
  }
}

/// The variables holding counted values.
type Counted = HashSet<Var>;

/// What an operation does with its operands: those it consumes, and those it borrows.
fn roles(op: &Op) -> (Vec<Var>, Vec<Var>) {
  match op {
    Op::Call { args, .. } => (args.clone(), Vec::new()),
    Op::MakeObject { fields: vs, .. }
    | Op::MakeFunc { captures: vs, .. }
    | Op::MakeArray { elems: vs, .. } => (vs.clone(), Vec::new()),
    // `.push` and `+` update their receiver in place when they hold its only reference.
    Op::ArrayPush(xs, v) => (vec![*xs, *v], Vec::new()),
    Op::Concat(left, right) => (vec![*left], vec![*right]),
    Op::StoreGlobal(_, v) | Op::MakeUnion { value: v, .. } => (vec![*v], Vec::new()),
    other => (Vec::new(), other.operands()),
  }
}

/// Operations whose result is read out of something that keeps it (a field, an element, a
/// global): the result has to be `dup`ed to be owned.
fn result_is_borrowed(op: &Op) -> bool {
  matches!(
    op,
    Op::Field(..) | Op::ArrayGet(..) | Op::LoadGlobal(_) | Op::UnionMember(..)
  )
}

fn rewrite_block(
  func: &Function,
  counted: &Counted,
  b: usize,
  live_out: HashSet<Var>,
  params: &[Var],
  start_drops: &[Var],
) -> Block {
  let block = &func.blocks[b];
  let mut live: HashSet<Var> = live_out;
  // Built back to front, then reversed.
  let mut rev: Vec<Inst> = Vec::new();
  let inst = |op: Op| Inst { dest: None, op };

  // The terminator consumes what it returns or passes along.
  let consumed: Vec<Var> = match &block.term {
    Terminator::Ret(v) => vec![*v],
    Terminator::Jump(t) => t.args.clone(),
    _ => Vec::new(),
  };
  for v in consumed {
    if !counted.contains(&v) {
      continue;
    }
    if live.contains(&v) {
      rev.push(inst(Op::Dup(v)));
    } else {
      live.insert(v);
    }
  }
  for v in block.term.operands() {
    if counted.contains(&v) {
      live.insert(v);
    }
  }

  for i in block.insts.iter().rev() {
    let mut before: Vec<Inst> = Vec::new();
    let mut after: Vec<Inst> = Vec::new();
    if let Some(d) = i.dest.filter(|d| counted.contains(d)) {
      let borrowed_result = result_is_borrowed(&i.op);
      if live.remove(&d) {
        if borrowed_result {
          after.push(inst(Op::Dup(d)));
        }
      } else if !borrowed_result {
        after.push(inst(Op::Drop(d)));
      }
    }
    // Each consumed occurrence takes a reference. The variable keeps one of its own if it's
    // used later, or if the operation also borrows it: a consumed operand may be updated in
    // place or freed during the operation, so a borrowed one must not be that same
    // reference (`s + s` takes a copy of `s` to append to). One it keeps but doesn't need
    // afterwards is dropped after.
    let (consumed, borrowed) = roles(&i.op);
    let borrowed: Vec<Var> = borrowed
      .into_iter()
      .filter(|v| counted.contains(v))
      .collect();
    let mut seen: Vec<Var> = Vec::new();
    for v in consumed.into_iter().filter(|v| counted.contains(v)) {
      if live.contains(&v) || borrowed.contains(&v) || seen.contains(&v) {
        before.push(inst(Op::Dup(v)));
      }
      seen.push(v);
    }
    for v in borrowed.iter().chain(seen.iter()) {
      if borrowed.contains(v) && !live.contains(v) && !after.contains(&inst(Op::Drop(*v))) {
        after.push(inst(Op::Drop(*v)));
      }
    }
    live.extend(seen);
    live.extend(borrowed);
    rev.extend(after.into_iter().rev());
    rev.push(i.clone());
    rev.extend(before.into_iter().rev());
  }

  // At the start: parameters never used, and what the branch here didn't need.
  for p in params.iter().rev() {
    if counted.contains(p) && !live.contains(p) {
      rev.push(inst(Op::Drop(*p)));
    }
  }
  for v in start_drops.iter().rev() {
    rev.push(inst(Op::Drop(*v)));
  }
  rev.reverse();
  Block {
    params: block.params.clone(),
    insts: rev,
    term: block.term.clone(),
  }
}

/// For each block, the counted variables live at its start.
fn liveness(func: &Function, counted: &Counted) -> Vec<HashSet<Var>> {
  let n = func.blocks.len();
  let mut uses: Vec<HashSet<Var>> = vec![HashSet::new(); n];
  let mut defs: Vec<HashSet<Var>> = vec![HashSet::new(); n];
  for (b, block) in func.blocks.iter().enumerate() {
    let (u, d) = (&mut uses[b], &mut defs[b]);
    d.extend(block.params.iter().copied());
    if b == 0 {
      d.extend(func.params.iter().copied());
    }
    for i in &block.insts {
      for v in i.op.operands() {
        if counted.contains(&v) && !d.contains(&v) {
          u.insert(v);
        }
      }
      d.extend(i.dest);
    }
    for v in block.term.operands() {
      if counted.contains(&v) && !d.contains(&v) {
        u.insert(v);
      }
    }
  }
  let mut live_in: Vec<HashSet<Var>> = uses.clone();
  let mut changed = true;
  while changed {
    changed = false;
    for b in (0..n).rev() {
      let mut next = uses[b].clone();
      for t in func.blocks[b].term.targets() {
        for v in &live_in[t.block.0 as usize] {
          if !defs[b].contains(v) {
            next.insert(*v);
          }
        }
      }
      if next != live_in[b] {
        live_in[b] = next;
        changed = true;
      }
    }
  }
  live_in
}

/// Give every branch edge that passes arguments, or leads to a block with other
/// predecessors, a block of its own that takes over the jump.
fn split_branch_edges(func: &mut Function) {
  let mut preds: HashMap<BlockId, usize> = HashMap::new();
  for block in &func.blocks {
    for t in block.term.targets() {
      *preds.entry(t.block).or_default() += 1;
    }
  }
  for b in 0..func.blocks.len() {
    let Terminator::Branch {
      cond,
      then,
      otherwise,
    } = func.blocks[b].term.clone()
    else {
      continue;
    };
    let split = |t: Target, func: &mut Function| {
      if t.args.is_empty() && preds[&t.block] == 1 {
        return t;
      }
      func.blocks.push(Block {
        params: Vec::new(),
        insts: Vec::new(),
        term: Terminator::Jump(t),
      });
      Target {
        block: BlockId(func.blocks.len() as u32 - 1),
        args: Vec::new(),
      }
    };
    let then = split(then, func);
    let otherwise = split(otherwise, func);
    func.blocks[b].term = Terminator::Branch {
      cond,
      then,
      otherwise,
    };
  }
}
