//! Pieces of a string made as a loop comes to them: `for word in text.split(" ")` makes an array
//! of every word first, and a string for each, only to read each once. Where a loop is all that
//! reads the array, it isn't made. The loop keeps where the next piece starts instead, and
//! finds where it ends and makes it each time round (see docs/design/split-loops.md).
//!
//! Nothing a program can see changes: strings don't, so cutting one later gives the same
//! pieces, and cutting neither prints nor fails. Run before the ownership pass, which then
//! keeps the string being cut for as long as the loop runs.

use std::collections::{HashMap, HashSet};

use super::{Function, Inst, Kind, Op, Program, SplitOp, Target, Terminator, Var, VarInfo};
use crate::llvm::string_methods::StrMethod;

/// `shown` is whether a debugger is to show the program's top-level names, which have to be
/// there for it.
pub(crate) fn stream_splits(program: &mut Program, shown: bool) {
  for f in &mut program.functions {
    stream(f, &HashSet::new());
  }
  let own = match shown {
    true => HashSet::new(),
    false => names_of_main(program),
  };
  stream(&mut program.main, &own);
}

fn stream(func: &mut Function, own: &HashSet<String>) {
  // (One at a time, as each moves the instructions the others are found by.)
  while let Some(found) = find(func, own) {
    rewrite(func, found);
  }
}

/// The top-level names that are set once and that no function reads: other names for what
/// they're set to, as a function's own are.
pub(super) fn names_of_main(program: &Program) -> HashSet<String> {
  let mut set: HashMap<&str, usize> = HashMap::new();
  for inst in program.main.blocks.iter().flat_map(|b| &b.insts) {
    match &inst.op {
      Op::StoreGlobal(name, _) => *set.entry(name).or_default() += 1,
      Op::ReplaceGlobal(name, _) => *set.entry(name).or_default() += 2,
      _ => {}
    }
  }
  let blocks = program.functions.iter().flat_map(|f| &f.blocks);
  for inst in blocks.flat_map(|b| &b.insts) {
    if let Op::LoadGlobal(name) | Op::StoreGlobal(name, _) | Op::ReplaceGlobal(name, _) = &inst.op {
      set.remove(name.as_str());
    }
  }
  let once = set.into_iter().filter(|(_, times)| *times == 1);
  once.map(|(name, _)| name.to_string()).collect()
}

/// Where an instruction is: its block, and which of the block's it is.
type At = (usize, usize);

/// A `split` that one loop reads the pieces of, in order.
struct Found {
  split: At,
  text: Var,
  by: Var,
  /// What it's cut at, if that's one byte.
  byte: Option<u8>,
  /// Where the array is given a top-level name, and read by it.
  names: Vec<At>,
  /// Where the array's length is read.
  lengths: Vec<At>,
  /// The loop's first block, and its check that there's another piece.
  head: usize,
  check: At,
  /// Where a piece is read.
  read: At,
  /// The blocks that go to the loop's first from outside it, and from its end.
  before: Vec<usize>,
  again: Vec<usize>,
}

fn find(func: &Function, own: &HashSet<String>) -> Option<Found> {
  let is_split = |i: &Inst| {
    let split = StrMethod::Split;
    matches!(&i.op, Op::StrMethod { method, .. } if *method == split)
  };
  if !func.blocks.iter().any(|b| b.insts.iter().any(is_split)) {
    return None;
  }
  let mut defined: HashMap<Var, At> = HashMap::new();
  for (b, block) in func.blocks.iter().enumerate() {
    for (i, inst) in block.insts.iter().enumerate() {
      defined.extend(inst.dest.map(|d| (d, (b, i))));
    }
  }
  let dominators = func.dominators();
  let mut splits: Vec<At> = defined.values().copied().collect();
  splits.retain(|(b, i)| is_split(&func.blocks[*b].insts[*i]));
  splits.sort();
  let mut found = splits.into_iter();
  found.find_map(|at| loop_over(func, own, &defined, &dominators, at))
}

fn loop_over(
  func: &Function,
  own: &HashSet<String>,
  defined: &HashMap<Var, At>,
  dominators: &[HashSet<usize>],
  split: At,
) -> Option<Found> {
  let op = |at: At| &func.blocks[at.0].insts[at.1].op;
  let made = |v: Var| defined.get(&v).map(|at| op(*at));
  let pieces = func.blocks[split.0].insts[split.1].dest?;
  let Op::StrMethod { args, .. } = op(split) else {
    return None;
  };
  let [text, by] = args[..] else { return None };
  // (Cutting at "" gives the characters, which is another way of finding pieces.)
  let byte = match made(by)? {
    Op::Str(s) if !s.is_empty() => match s.as_bytes() {
      [byte] => Some(*byte),
      _ => None,
    },
    _ => return None,
  };

  // At the top level, what's read by a name it's given is the array too.
  let mut pieces = HashSet::from([pieces]);
  let mut names = Vec::new();
  let insts = func.blocks.iter().enumerate();
  let insts = insts.flat_map(|(b, block)| {
    let insts = block.insts.iter().enumerate();
    insts.map(move |(i, inst)| ((b, i), inst))
  });
  let named = insts.clone().find_map(|(at, inst)| match &inst.op {
    Op::StoreGlobal(name, v) if pieces.contains(v) && own.contains(name) => Some((at, name)),
    _ => None,
  });
  if let Some((stored, name)) = named {
    names.push(stored);
    for (at, inst) in insts {
      if !matches!(&inst.op, Op::LoadGlobal(n) if n == name) {
        continue;
      }
      // (Read before it's set, it'd be nothing yet.)
      let after = match at.0 == stored.0 {
        true => at.1 > stored.1,
        false => dominators[at.0].contains(&stored.0),
      };
      if !after {
        return None;
      }
      names.push(at);
      pieces.extend(inst.dest);
    }
  }

  // Nothing but its length and one piece of it is ever read.
  let (mut lengths, mut reads) = (Vec::new(), Vec::new());
  for (b, block) in func.blocks.iter().enumerate() {
    if block.term.operands().iter().any(|v| pieces.contains(v)) {
      return None;
    }
    for (i, inst) in block.insts.iter().enumerate() {
      match &inst.op {
        _ if names.contains(&(b, i)) => {}
        Op::ArrayLen(v) if pieces.contains(v) => lengths.push((b, i)),
        Op::ArrayGet(v, at) if pieces.contains(v) => reads.push(((b, i), *at)),
        // (A debugger is to show it.)
        Op::DebugBind(_, v) if pieces.contains(v) => return None,
        op if op.operands().iter().any(|v| pieces.contains(v)) => return None,
        _ => {}
      }
    }
  }
  let [(read, index)] = reads[..] else {
    return None;
  };

  // The piece is read first thing after a check that there's one, at an index the loop counts.
  let (head, counter) = func.blocks.iter().enumerate().find_map(|(b, block)| {
    let counter = block.params.iter().position(|p| *p == index)?;
    Some((b, counter))
  })?;
  let Terminator::Branch { cond, then, .. } = &func.blocks[head].term else {
    return None;
  };
  let check = *defined.get(cond)?;
  let under_length = match op(check) {
    Op::IntLt(i, n) => {
      *i == index
        && matches!(made(*n), Some(Op::ArrayLen(v)) if pieces.contains(v))
        && check.0 == head
    }
    _ => false,
  };
  if !under_length || then.block.0 as usize != read.0 {
    return None;
  }

  // It counts from 0, by one, and only its own first block goes to where the piece is read.
  let (mut before, mut again) = (Vec::new(), Vec::new());
  for b in func.reverse_postorder() {
    let b = b.0 as usize;
    for to in func.blocks[b].term.targets() {
      if to.block.0 as usize == read.0 && b != head {
        return None;
      }
      if to.block.0 as usize != head {
        continue;
      }
      let given = made(*to.args.get(counter)?);
      if dominators[b].contains(&read.0) {
        let one = |v: &Var| matches!(made(*v), Some(Op::Int(1)));
        match given {
          Some(Op::IntAdd(i, by)) if *i == index && one(by) => again.push(b),
          _ => return None,
        }
      } else {
        match given {
          Some(Op::Int(0)) => before.push(b),
          _ => return None,
        }
      }
    }
  }

  // The loop isn't run again for the same array, which would cut the string again.
  let mut seen = vec![false; func.blocks.len()];
  let mut next = vec![head];
  while let Some(b) = next.pop() {
    if b == split.0 || std::mem::replace(&mut seen[b], true) {
      continue;
    }
    if before.contains(&b) {
      return None;
    }
    let targets = func.blocks[b].term.targets();
    next.extend(targets.iter().map(|t| t.block.0 as usize));
  }
  Some(Found {
    split,
    text,
    by,
    byte,
    names,
    lengths,
    head,
    check,
    read,
    before,
    again,
  })
}

fn rewrite(func: &mut Function, found: Found) {
  let Found {
    text,
    by,
    byte,
    read,
    ..
  } = found;
  // Where the next piece starts, below 0 once there's none.
  let from = int(func);
  let (none, end, next) = (int(func), int(func), int(func));
  for b in found.before {
    let start = int(func);
    let block = &mut func.blocks[b];
    block.insts.push(Inst {
      dest: Some(start),
      op: Op::Int(0),
      at: None,
    });
    give(&mut block.term, found.head, start);
  }
  for b in found.again {
    give(&mut func.blocks[b].term, found.head, next);
  }
  func.blocks[found.head].params.push(from);

  // Each instruction's replacements, last first so that those before stay where they were.
  let at_of = |func: &Function, (b, i): At| func.blocks[b].insts[i].at;
  let mut edits: Vec<(At, Vec<Inst>)> = Vec::new();
  let inst = |dest, op, at| Inst {
    dest: Some(dest),
    op,
    at,
  };
  let check = func.blocks[found.check.0].insts[found.check.1].dest;
  let piece = func.blocks[read.0].insts[read.1].dest;
  let (Some(check), Some(piece)) = (check, piece) else {
    unreachable!("a check and a read that give nothing");
  };
  let at = at_of(func, found.check);
  edits.push((
    found.check,
    vec![
      inst(none, Op::Int(-1), at),
      inst(check, Op::IntLt(none, from), at),
    ],
  ));
  let at = at_of(func, read);
  edits.push((
    read,
    vec![
      inst(end, Op::Split(SplitOp::End(byte), vec![text, by, from]), at),
      inst(piece, Op::Split(SplitOp::Piece, vec![text, from, end]), at),
      inst(next, Op::Split(SplitOp::Next, vec![text, by, end]), at),
    ],
  ));
  edits.push((found.split, Vec::new()));
  edits.extend(found.names.into_iter().map(|at| (at, Vec::new())));
  for length in found.lengths {
    let Some(n) = func.blocks[length.0].insts[length.1].dest else {
      continue;
    };
    let uses = |block: &super::Block| {
      let insts = block.insts.iter().enumerate();
      let read = insts.filter(|(_, i)| i.dest != Some(check) && i.op.operands().contains(&n));
      read.count() > 0 || block.term.operands().contains(&n)
    };
    // (How many there are takes going through the string, as making the array did.)
    let counted = func.blocks.iter().any(uses).then(|| {
      let op = Op::Split(SplitOp::Count, vec![text, by]);
      inst(n, op, at_of(func, length))
    });
    edits.push((length, counted.into_iter().collect()));
  }
  edits.sort_by_key(|(at, _)| std::cmp::Reverse(*at));
  for ((b, i), new) in edits {
    func.blocks[b].insts.splice(i..=i, new);
  }
}

fn int(func: &mut Function) -> Var {
  func.vars.push(VarInfo {
    kind: Kind::Int,
    name: None,
  });
  Var(func.vars.len() as u32 - 1)
}

/// Passes `v` too wherever `term` goes to `block`.
fn give(term: &mut Terminator, block: usize, v: Var) {
  let targets = term.targets_mut().into_iter();
  let to = targets.filter(|t: &&mut Target| t.block.0 as usize == block);
  to.for_each(|t| t.args.push(v));
}
