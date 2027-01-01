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
//! An object holds its fields until its own last use, so ones that are updated are all read
//! out of it first (`fields`).
//!
//! A parameter its function never consumes is *borrowed* (`infer_borrowed`, Lean 4
//! style): its caller keeps ownership, so the call only borrows the argument and the
//! function never drops the parameter. Which parameters are borrowed is settled for the
//! whole program at once, since a parameter passed on to another function is consumed
//! only when that function's parameter is owned.
//!
//! What's read out of a borrowed parameter needs no counting either, where it's only read itself: the
//! caller has the whole of it for as long as the function runs. It's *lent* (`lent`), as is what a loop
//! goes on with if that's always lent (`count(right)` as a last call, which `recursion.rs` made a
//! loop). So is a top-level value that's only set once, as the program has it from then on.
//!
//! A function value is only what it captured, with no block of its own. One that's made to be only borrowed, as the
//! one given to `names.all` is, needn't own that: it's a *view* (`Views`). What it captured counts as used wherever
//! it is, so that it's held for as long. (Objects and unions could be views too. That left as many programs with
//! more counting as with less, as a part can be taken from one that owns it.)
//!
//! What's `dup`ed out of an object that's dropped right after is taken from it instead (`fields`).
//!
//! Branches are first made simple: no branch passes block arguments, and every branch
//! target has a single predecessor (a new block takes over the jump when needed), so each
//! branch edge has a block of its own to put drops in.

use std::collections::{HashMap, HashSet};

use super::effects::set_again;
use super::{
  Block, BlockId, ChannelOp, Function, Inst, Kind, MapOp, Op, Program, Target, Terminator,
  ThreadOp, Var,
};
use crate::llvm::LlvmGenerator;

/// For each function (by LLVM name), which of its parameters are borrowed.
pub(crate) type Borrowed = HashMap<String, Vec<bool>>;

/// Insert `dup`/`drop` into every function of `program`. `generator` says which kinds of
/// value are counted (need `dup` and `drop`).
pub(crate) fn insert_rc_program(program: &mut Program, generator: &LlvmGenerator) {
  let is_counted = |k| generator.is_counted(k);
  let set_again = set_again(program);
  let borrowed = infer_borrowed(&program.functions, is_counted, &set_again);
  for f in program.functions.iter_mut().chain([&mut program.main]) {
    // (Not with variables described: the array would show without the elements that are taken.)
    let consumed = match generator.debug_variables() {
      true => HashSet::new(),
      false => consumed_vars(f, &is_counted, &borrowed, &set_again),
    };
    let views = Views::of(f, &is_counted, &borrowed);
    super::fields::read_fields_first(f, &borrowed, &views);
    let lent = insert_rc(f, is_counted, &borrowed, &set_again);
    let mut held = lent.clone();
    if let Some(flags) = borrowed.get(&f.name) {
      let params = f.params.iter().zip(flags);
      held.extend(params.filter(|(_, b)| **b).map(|(p, _)| *p));
    }
    super::taken::take_elements(f, &consumed, &held);
    super::fields::dup_late(f);
    super::fields::take_whole(f);
    super::fields::take_fields(f, |k| generator.counted_parts(k));
    if !lent.is_empty() {
      program.lent.insert(f.name.clone(), lent);
    }
  }
}

/// Which parameters of `functions` are borrowed: counted ones that no use consumes. Starts
/// from every counted parameter borrowed and marks one owned when a use consumes it,
/// until nothing changes (a parameter passed to another function's, or its own,
/// borrowed parameter stays borrowed).
///
/// `set_again` are the top-level names that aren't set just once.
fn infer_borrowed(
  functions: &[Function],
  is_counted: impl Fn(Kind) -> bool,
  set_again: &HashSet<String>,
) -> Borrowed {
  let mut borrowed: Borrowed = functions
    .iter()
    .map(|f| {
      // A coroutine owns its parameters: its caller carries on (and may release what it
      // passed) once it first suspends.
      let flags = f
        .params
        .iter()
        .map(|p| !f.coroutine && is_counted(f.kind(*p)))
        .collect();
      (f.name.clone(), flags)
    })
    .collect();
  let mut changed = true;
  while changed {
    changed = false;
    for f in functions {
      let consumed = consumed_vars(f, &is_counted, &borrowed, set_again);
      let flags = borrowed.get_mut(&f.name).expect("every function has flags");
      for (flag, p) in flags.iter_mut().zip(&f.params) {
        if *flag && consumed.contains(p) {
          *flag = false;
          changed = true;
        }
      }
    }
  }
  borrowed
}

/// The variables some use in `func` consumes.
///
/// A variable something read out of it is consumed counts too (`s.items.push(x)`,
/// `l.text + c`, `Lex { tokens: l.tokens, ... }`, at any depth): borrowed, it would keep
/// what was read shared, so an update of it copies every time, here or wherever it's
/// passed on. Owned, it's dropped once read, so what was read is unique. (A number read out of it
/// isn't shared with it.)
fn consumed_vars(
  func: &Function,
  is_counted: &impl Fn(Kind) -> bool,
  borrowed: &Borrowed,
  set_again: &HashSet<String>,
) -> HashSet<Var> {
  let sources = sources(func, is_counted);
  let views = Views::of(func, is_counted, borrowed);
  let lent = lent(func, is_counted, borrowed, set_again, &views);
  let mut out = consumed_by(func, borrowed, &lent, &views);
  let read_from: Vec<Var> = out.iter().flat_map(|v| read_from(&sources, *v)).collect();
  out.extend(read_from);
  out
}

/// What each counted value that's read out of another is read out of.
fn sources(func: &Function, is_counted: &impl Fn(Kind) -> bool) -> HashMap<Var, Var> {
  let insts = func.blocks.iter().flat_map(|b| &b.insts);
  let read = insts.filter_map(|i| Some((i.dest?, i.op.read_out_of()?)));
  // Not a closure's captures: it's called again, so they stay shared anyway.
  let ours = read.filter(|(dest, from)| {
    !matches!(func.kind(*from), Kind::Func(_)) && is_counted(func.kind(*dest))
  });
  ours.collect()
}

/// All that `v` was read out of, inside out.
fn read_from(sources: &HashMap<Var, Var>, v: Var) -> impl Iterator<Item = Var> + '_ {
  std::iter::successors(sources.get(&v).copied(), |v| sources.get(v).copied())
}

/// The counted values that something else keeps for as long as `func` runs, so that they aren't counted
/// in it: its borrowed parameters, the top-level values that are only set once, what's read out of those
/// and only read itself, and the parameters of blocks that are only given such values and only read them.
///
/// Something taken out to be consumed isn't one, nor is what it was taken out of, as in `consumed_vars`. (But
/// a top-level value still is: the program goes on holding it whatever's done here, so owning it
/// wouldn't let anything taken out of it be updated in place.)
fn lent(
  func: &Function,
  is_counted: &impl Fn(Kind) -> bool,
  borrowed: &Borrowed,
  set_again: &HashSet<String>,
  views: &Views,
) -> HashSet<Var> {
  let mut lent: HashSet<Var> = HashSet::new();
  if let Some(flags) = borrowed.get(&func.name) {
    let params = func.params.iter().zip(flags);
    lent.extend(params.filter(|(_, b)| **b).map(|(p, _)| *p));
  }
  let insts = func.blocks.iter().flat_map(|b| &b.insts);
  let globals = insts.filter_map(|i| match &i.op {
    Op::LoadGlobal(name) if !set_again.contains(name) => i.dest,
    _ => None,
  });
  let globals: HashSet<Var> = globals.filter(|v| is_counted(func.kind(*v))).collect();
  lent.extend(&globals);
  if lent.is_empty() {
    return lent;
  }
  // All that might be, and then without those that turn out not to be, until none do.
  let mut read: Vec<(Var, Var)> = Vec::new();
  for block in &func.blocks {
    let counted = |v: &Var| is_counted(func.kind(*v));
    lent.extend(block.params.iter().copied().filter(counted));
    for i in block.insts.iter().filter(|i| result_is_borrowed(&i.op)) {
      if let (Some(dest), Some(from)) = (i.dest.filter(counted), i.op.read_out_of()) {
        read.push((dest, from));
        lent.insert(dest);
      }
    }
  }
  let sources = sources(func, is_counted);
  let of_global =
    |v: &Var| globals.contains(v) || read_from(&sources, *v).any(|from| globals.contains(&from));
  loop {
    let mut not = consumed_by(func, borrowed, &lent, views);
    let taken_from = not.iter().flat_map(|v| read_from(&sources, *v));
    let taken_from: Vec<Var> = taken_from.filter(|v| !of_global(v)).collect();
    not.extend(taken_from);
    let ends = read.iter().filter(|(_, from)| !lent.contains(from));
    not.extend(ends.map(|(dest, _)| *dest));
    for t in func.blocks.iter().flat_map(|b| b.term.targets()) {
      let given = t.args.iter().zip(&func.block(t.block).params);
      not.extend(given.filter(|(a, _)| !lent.contains(a)).map(|(_, p)| *p));
    }
    let before = lent.len();
    lent.retain(|v| !not.contains(v));
    if lent.len() == before {
      return lent;
    }
  }
}

/// The variables some use in `func` consumes, themselves. A block consumes what it's given for its
/// parameters, but for those that are `lent`.
pub(super) fn consumed_by(
  func: &Function,
  borrowed: &Borrowed,
  lent: &HashSet<Var>,
  views: &Views,
) -> HashSet<Var> {
  let mut out = HashSet::new();
  for block in &func.blocks {
    // (A view only borrows what it captured.)
    let consuming = |i: &&Inst| !i.dest.is_some_and(|d| views.0.contains_key(&d));
    for i in block.insts.iter().filter(consuming) {
      out.extend(roles(&i.op, borrowed).0);
    }
    match &block.term {
      Terminator::Ret(v) => {
        out.insert(*v);
      }
      term => {
        for t in term.targets() {
          let given = t.args.iter().zip(&func.block(t.block).params);
          out.extend(given.filter(|(_, p)| !lent.contains(p)).map(|(a, _)| *a));
        }
      }
    }
  }
  out
}

/// The function values made in a function that own nothing, as they're only borrowed after: each with what it
/// captured that's counted. That's used wherever the view is, so it isn't dropped before.
///
/// One that something counted is read out of isn't a view, nor is one that's given to a block, which may be given
/// others.
#[derive(Default)]
pub(super) struct Views(HashMap<Var, Vec<Var>>);

impl Views {
  pub(super) fn of(
    func: &Function,
    is_counted: &impl Fn(Kind) -> bool,
    borrowed: &Borrowed,
  ) -> Views {
    let mut views = Views::default();
    let mut not: HashSet<Var> = HashSet::new();
    for i in func.blocks.iter().flat_map(|b| &b.insts) {
      let Some(dest) = i.dest.filter(|d| is_counted(func.kind(*d))) else {
        continue;
      };
      if let Op::MakeFunc { captures, .. } = &i.op {
        let counted = captures.iter().filter(|v| is_counted(func.kind(**v)));
        views.0.insert(dest, counted.copied().collect());
      }
      not.extend(i.op.read_out_of());
    }
    not.extend(func.blocks.iter().flat_map(|b| b.term.operands()));
    // Without those that turn out to be consumed, which may be by one that isn't a view itself.
    while !views.0.is_empty() {
      not.extend(consumed_by(func, borrowed, &HashSet::new(), &views));
      let before = views.0.len();
      views.0.retain(|v, _| !not.contains(v));
      if views.0.len() == before {
        break;
      }
    }
    views
  }

  /// `used`, and what those that are views captured, to any depth.
  fn with_parts(&self, used: Vec<Var>) -> Vec<Var> {
    if self.0.is_empty() {
      return used;
    }
    let mut all = used;
    let mut at = 0;
    while at < all.len() {
      for part in self.0.get(&all[at]).into_iter().flatten() {
        if !all.contains(part) {
          all.push(*part);
        }
      }
      at += 1;
    }
    all
  }
}

/// Insert `dup`/`drop` into `func`, given which parameters of every function are
/// borrowed. Gives the variables that are `lent`.
fn insert_rc(
  func: &mut Function,
  is_counted: impl Fn(Kind) -> bool,
  borrowed: &Borrowed,
  set_again: &HashSet<String>,
) -> HashSet<Var> {
  split_branch_edges(func);
  let mut counted: Counted = (0..func.vars.len() as u32)
    .map(Var)
    .filter(|v| is_counted(func.kind(*v)))
    .collect();
  let views = Views::of(func, &is_counted, borrowed);
  // (But for the parameters, which are `dup`ed for what consumes them.)
  let lent = lent(func, &is_counted, borrowed, set_again, &views);
  counted.retain(|v| !lent.contains(v) || func.params.contains(v));
  counted.retain(|v| !views.0.contains_key(v));
  // This function's borrowed parameters: its caller owns them, so they count as live
  // throughout. Never dropped here, and `dup`ed for any use that would consume them.
  let kept: HashSet<Var> = borrowed
    .get(&func.name)
    .map(|flags| {
      func
        .params
        .iter()
        .zip(flags)
        .filter(|(_, b)| **b)
        .map(|(p, _)| *p)
        .collect()
    })
    .unwrap_or_default();
  let mut live_in = liveness(func, &counted, &views);
  for live in live_in.iter_mut() {
    live.extend(kept.iter().copied());
  }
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
    let live_out: HashSet<Var> = live_out.union(&kept).copied().collect();
    let block = rewrite_block(
      func,
      &counted,
      borrowed,
      &views,
      b,
      live_out,
      &params,
      &start_drops[b],
    );
    func.blocks[b] = block;
  }
  lent
}

/// The variables holding counted values.
type Counted = HashSet<Var>;

/// What an operation does with its operands: those it consumes, and those it borrows. A
/// call borrows the arguments its callee's borrowed parameters take.
fn roles(op: &Op, borrowed: &Borrowed) -> (Vec<Var>, Vec<Var>) {
  match op {
    Op::Call { func, args } => match borrowed.get(func) {
      Some(flags) => {
        let mut consumed = Vec::new();
        let mut lent = Vec::new();
        for (v, is_borrowed) in args.iter().zip(flags) {
          if *is_borrowed {
            lent.push(*v);
          } else {
            consumed.push(*v);
          }
        }
        (consumed, lent)
      }
      None => (args.clone(), Vec::new()),
    },
    Op::MakeObject { fields: vs, .. }
    | Op::MakeFunc { captures: vs, .. }
    | Op::MakeArray { elems: vs, .. } => (vs.clone(), Vec::new()),
    // `.push`, `.set` and `+` update their receiver in place when they hold its only reference.
    Op::ArrayPush(xs, v) => (vec![*xs, *v], Vec::new()),
    // The array isn't shared yet: it's written in place, and takes the element over.
    Op::ArraySet(xs, i, v) | Op::ArrayPut(xs, i, v) => (vec![*xs, *v], vec![*i]),
    Op::ArrayOwnIf(xs, cond, _) => (vec![*xs], vec![*cond]),
    // The same reference, handed on.
    Op::Hidden(v) => (vec![*v], Vec::new()),
    Op::ArrayInit(xs, i, v) => (vec![*v], vec![*xs, *i]),
    Op::Concat(left, right) => (vec![*left], vec![*right]),
    Op::Map(MapOp::Set, args) => (args.clone(), Vec::new()),
    Op::Map(MapOp::SetAt, args) => (args[..3].to_vec(), args[3..].to_vec()),
    Op::Map(MapOp::Remove | MapOp::Emptied | MapOp::EmptiedAt, args) => {
      (args[..1].to_vec(), args[1..].to_vec())
    }
    // Its keys and values move to the array, if nothing else holds it.
    Op::Map(MapOp::Values | MapOp::Entries, args) => (args.clone(), Vec::new()),
    // A value sent is the channel's: it's kept there, or dropped if the channel is closed.
    Op::Channel(ChannelOp::Send, args) => (args[1..].to_vec(), args[..1].to_vec()),
    // The same channel, as another kind.
    Op::Channel(ChannelOp::As, args) => (args.clone(), Vec::new()),
    // What a thread's function captured goes to the thread.
    Op::Thread(ThreadOp::Start(..), args) => (args.clone(), Vec::new()),
    // What it returned goes in its task, or is dropped.
    Op::Thread(ThreadOp::Done, args) => (args[1..].to_vec(), args[..1].to_vec()),
    Op::StoreGlobal(_, v)
    | Op::ReplaceGlobal(_, v)
    | Op::MakeUnion { value: v, .. }
    | Op::MakeBox { value: v, .. } => (vec![*v], Vec::new()),
    other => (Vec::new(), other.operands()),
  }
}

/// Operations whose result is read out of something that keeps it (a field, an element, a
/// global): the result has to be `dup`ed to be owned.
fn result_is_borrowed(op: &Op) -> bool {
  matches!(
    op,
    Op::Field(..)
      | Op::ArrayGet(..)
      | Op::Map(MapOp::ValueAt, _)
      | Op::Channel(ChannelOp::Peek, _)
      | Op::LoadGlobal(_)
      | Op::UnionMember(..)
      | Op::Unbox(_)
      | Op::CallbackContext(..)
      | Op::Await(_)
      | Op::TaskResult(_)
      | Op::AwaitBlocking(_)
  )
}

#[allow(clippy::too_many_arguments)]
fn rewrite_block(
  func: &Function,
  counted: &Counted,
  borrowed_params: &Borrowed,
  views: &Views,
  b: usize,
  live_out: HashSet<Var>,
  params: &[Var],
  start_drops: &[Var],
) -> Block {
  let block = &func.blocks[b];
  let mut live: HashSet<Var> = live_out;
  // Built back to front, then reversed.
  let mut rev: Vec<Inst> = Vec::new();
  let inst = |op: Op| Inst {
    dest: None,
    op,
    at: None,
  };

  // The terminator consumes what it returns or passes along.
  let consumed: Vec<Var> = match &block.term {
    Terminator::Ret(v) => vec![*v],
    Terminator::Jump(t) => {
      // (One that's lent to the block isn't the block's to drop.)
      let given = t.args.iter().zip(&func.block(t.block).params);
      let owned = given.filter(|(_, p)| counted.contains(p));
      owned.map(|(a, _)| *a).collect()
    }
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
    let (consumed, borrowed) = match i.dest {
      Some(d) if views.0.contains_key(&d) => (Vec::new(), i.op.operands()),
      _ => roles(&i.op, borrowed_params),
    };
    let borrowed: Vec<Var> = views
      .with_parts(borrowed)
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
pub(super) fn liveness(func: &Function, counted: &Counted, views: &Views) -> Vec<HashSet<Var>> {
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
      for v in views.with_parts(i.op.operands()) {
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
