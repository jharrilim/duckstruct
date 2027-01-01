//! An object's fields read once each, all in one place, so that each is let go of
//! after its own last use (see docs/design/memory-management.md).
//!
//! In `Made { a: m.a.push(i), b: m.b.push(i) }`, `m` is still to be read for `b` when `a` is
//! pushed to. `m` holds its array too, so the push would copy it, each time round a loop.
//! With both fields read first, `m` is done with before either push, and each array is held
//! once.
//!
//! They're read just before the first of them was, or where the ways to them part if they're
//! read on several. An object is a struct passed by value, never changed, so that's as good a
//! time as any, also when the program might not come to read them all: that costs a count up
//! and down at most. Nothing is held for longer than before, as the object held all of its
//! fields up to its last use.
//!
//! Run just before `dup`s and `drop`s are put in. Only objects that something read out of is
//! consumed (which an update in place is) are changed: for others there's nothing to gain.
//!
//! Once those are in, an object is often dropped as soon as its fields have been read, each `dup`ed as the
//! object holds it too. Then the fields are taken from it instead (`take_fields`): a `dup` and the `drop` are
//! left out for each, and only the fields that weren't read are dropped.
//!
//! A field read ahead of an `if` that only one side of needs would be counted for both. So each `dup` first goes
//! on to where it's needed (`dup_late`): on a side that only drops the field it's left out with that
//! `drop`, and on one that drops the object it can be taken.

use std::collections::{HashMap, HashSet};

use super::merge::rename;
use super::ownership::{consumed_by, Borrowed, Views};
use super::{Function, Inst, Kind, Op, Var, VarInfo};

pub(super) fn read_fields_first(func: &mut Function, borrowed: &Borrowed, views: &Views) {
  let reads = Reads::of(func);
  if reads.fields.is_empty() {
    return;
  }
  let consumed = reads.consumed_from(func, borrowed, views);
  // A borrowed parameter is its caller's, which holds it throughout.
  let kept: HashSet<Var> = match borrowed.get(&func.name) {
    Some(flags) => {
      let params = func.params.iter().zip(flags);
      params.filter(|(_, b)| **b).map(|(p, _)| *p).collect()
    }
    None => HashSet::new(),
  };
  let mut plan = Plan::default();
  let mut dominators: Option<Dominators> = None;
  // From each object that isn't itself a field of another, inwards.
  let mut objects: Vec<Vec<Var>> = (0..func.vars.len() as u32)
    .map(Var)
    .filter(|v| reads.fields.contains_key(v) && !reads.is_field.contains(v))
    .map(|v| vec![v])
    .collect();
  // Each a list of variables that are all the same field, read in several places.
  while let Some(same) = objects.pop() {
    let of_it = || same.iter().filter_map(|v| reads.fields.get(v)).flatten();
    let uses: usize = same.iter().filter_map(|v| reads.uses.get(v)).sum();
    let gains = uses > 1
      && same
        .iter()
        .any(|v| consumed.contains(v) && !kept.contains(v));
    if !gains {
      objects.extend(of_it().map(|(read, _)| vec![*read]));
      continue;
    }
    let mut by_index: Vec<(usize, Vec<Var>)> = Vec::new();
    for (read, index) in of_it() {
      match by_index.iter_mut().find(|(i, _)| i == index) {
        Some((_, there)) => there.push(*read),
        None => by_index.push((*index, vec![*read])),
      }
    }
    let dominators = dominators.get_or_insert_with(|| Dominators::of(func));
    let at = dominators.before_all(func, of_it().map(|(read, _)| reads.at[read]));
    for (index, there) in by_index {
      let first = there[0];
      plan.first.extend(there.iter().map(|v| (*v, first)));
      // (An object is come to before its fields are, so it's read before they are.)
      plan.at.entry(at).or_default().push(Inst {
        dest: Some(first),
        op: Op::Field(same[0], index),
        at: None,
      });
      objects.push(there);
    }
  }
  plan.carry_out(func);
}

/// Moves each `dup` on, into both sides of a branch if need be, as far as what comes next only reads. That's done
/// where it comes to a `drop` of the same value, which are then both left out, or of the object it was read out of
/// (see `take_fields`).
///
/// What it passes can't tell: nothing there changes anything in place, or lets go of anything, so the value
/// is still held by whatever held it before.
pub(super) fn dup_late(func: &mut Function) {
  let mut before = vec![0; func.blocks.len()];
  for t in func.blocks.iter().flat_map(|b| b.term.targets()) {
    before[t.block.0 as usize] += 1;
  }
  let read = fields_read(func);
  for b in func.reverse_postorder() {
    let b = b.0 as usize;
    // From the last, so that those passed over are already where they belong.
    for at in (0..func.blocks[b].insts.len()).rev() {
      let Op::Dup(v) = func.blocks[b].insts[at].op else {
        continue;
      };
      let late = Late {
        v,
        object: read.get(&v).map(|(from, _)| *from),
        before: &before,
      };
      if late.gains(func, b, at + 1, 0) {
        let dup = func.blocks[b].insts.remove(at);
        late.put(func, b, at, dup, 0);
      }
    }
  }
  for block in &mut func.blocks {
    leave_out_pairs(&mut block.insts);
  }
}

/// What each variable that a field's read into was read out of, and which field.
fn fields_read(func: &Function) -> HashMap<Var, (Var, usize)> {
  let insts = func.blocks.iter().flat_map(|b| &b.insts);
  let read = insts.filter_map(|i| match i.op {
    Op::Field(from, index) => Some((i.dest?, (from, index))),
    _ => None,
  });
  read.collect()
}

/// How many branches a `dup` goes past.
const FARTHEST: usize = 6;

/// A `dup` of `v`, read out of `object`, being moved on.
struct Late<'a> {
  v: Var,
  object: Option<Var>,
  /// How many ways there are to each block.
  before: &'a [usize],
}

impl Late<'_> {
  /// Whether there's a `drop` of it or its object ahead of anything but reads (and other `drop`s), on some way
  /// from this place.
  fn gains(&self, func: &Function, b: usize, at: usize, past: usize) -> bool {
    for i in &func.blocks[b].insts[at..] {
      match i.op {
        Op::Drop(d) if d == self.v || Some(d) == self.object => return true,
        Op::Drop(_) => {}
        ref op if only_reads(op) => {}
        _ => return false,
      }
    }
    let sides = self.sides(func, b, past);
    sides.iter().any(|s| self.gains(func, *s, 0, past + 1))
  }

  /// The blocks it can go on into from the end of this one: a branch's, each come to only from there.
  fn sides(&self, func: &Function, b: usize, past: usize) -> Vec<usize> {
    let targets = func.blocks[b].term.targets();
    let sides: Vec<usize> = targets.iter().map(|t| t.block.0 as usize).collect();
    let alone = sides.iter().all(|s| self.before[*s] == 1);
    if past < FARTHEST && sides.len() == 2 && alone {
      sides
    } else {
      Vec::new()
    }
  }

  fn put(&self, func: &mut Function, b: usize, at: usize, dup: Inst, past: usize) {
    let insts = &mut func.blocks[b].insts;
    let stop = insts[at..].iter().position(|i| !only_reads(&i.op));
    if let Some(n) = stop {
      insts.insert(at + n, dup);
      return;
    }
    let sides = self.sides(func, b, past);
    if !sides.iter().any(|s| self.gains(func, *s, 0, past + 1)) {
      func.blocks[b].insts.push(dup);
      return;
    }
    for s in sides {
      if self.gains(func, s, 0, past + 1) {
        self.put(func, s, 0, dup.clone(), past + 1);
      } else {
        func.blocks[s].insts.insert(0, dup.clone());
      }
    }
  }
}

/// Whether an operation only reads what it's given, and can't stop the program: it's the same whatever the
/// counts are.
fn only_reads(op: &Op) -> bool {
  matches!(
    op,
    Op::Field(..)
      | Op::Dup(_)
      | Op::Number(_)
      | Op::NumConst(_)
      | Op::Int(_)
      | Op::Bool(_)
      | Op::Str(_)
      | Op::Arith(..)
      | Op::ArithOk(..)
      | Op::Convert(_)
      | Op::BitCast(_)
      | Op::Neg(_)
      | Op::Not(_)
      | Op::Compare(..)
      | Op::IntAdd(..)
      | Op::IntSub(..)
      | Op::IntLt(..)
      | Op::IntEq(..)
      | Op::IntWithin(..)
      | Op::IntToNumber(_)
      | Op::NumberToInt(_)
      | Op::ArrayLen(_)
      | Op::ArrayGet(..)
      | Op::BytesLen(_)
      | Op::ByteAt(..)
      | Op::WordAt { .. }
      | Op::UnionTag(_)
  )
}

/// Leaves out each `dup` with a `drop` of the same value after it, where there's nothing between them but reads and
/// then other `drop`s.
fn leave_out_pairs(insts: &mut Vec<Inst>) {
  let mut at = 0;
  while at < insts.len() {
    let Op::Dup(v) = insts[at].op else {
      at += 1;
      continue;
    };
    let rest = &insts[at + 1..];
    let reads = rest.iter().take_while(|i| only_reads(&i.op)).count();
    let drops = rest[reads..]
      .iter()
      .take_while(|i| matches!(i.op, Op::Drop(_)));
    let pair = drops.enumerate().find(|(_, i)| i.op == Op::Drop(v));
    match pair.map(|(n, _)| at + 1 + reads + n) {
      Some(drop) => {
        insts.remove(drop);
        insts.remove(at);
      }
      None => at += 1,
    }
  }
}

/// Has what a variant holds taken from it where it's `dup`ed just before that is dropped, with neither: dropping the
/// variant is dropping what it holds. (It's known to be that one by then, or it couldn't be read.) So is a task's
/// result, if nothing else holds the task when it comes to that ([`Op::TakeResult`]).
///
/// What a `match` takes apart is counted at each layer otherwise: in `Result::Ok(Option::Some(place))`, all that the
/// place holds, twice.
pub(super) fn take_whole(func: &mut Function) {
  let insts = func.blocks.iter().flat_map(|b| &b.insts);
  let held_by: HashMap<Var, Var> = insts
    .filter_map(|i| match i.op {
      Op::UnionMember(from, _)
      | Op::Await(from)
      | Op::TaskResult(from)
      | Op::AwaitBlocking(from) => Some((i.dest?, from)),
      _ => None,
    })
    .collect();
  for b in 0..func.blocks.len() {
    let insts = &mut func.blocks[b].insts;
    let mut at = 0;
    while at < insts.len() {
      let Op::Drop(whole) = insts[at].op else {
        at += 1;
        continue;
      };
      let before = insts[..at].iter().enumerate().rev();
      let mut near = before.take_while(|(_, i)| only_reads(&i.op) || is_part(&i.op));
      let dup = near.find_map(|(n, i)| match i.op {
        Op::Dup(v) if held_by.get(&v) == Some(&whole) => Some((n, v)),
        _ => None,
      });
      let Some((n, result)) = dup else {
        at += 1;
        continue;
      };
      if matches!(func.vars[whole.0 as usize].kind, Kind::Task(_)) {
        insts[at].op = Op::TakeResult {
          task: whole,
          result,
        };
      } else {
        insts.remove(at);
      }
      insts.remove(n);
      at = n;
    }
  }
}

fn is_part(op: &Op) -> bool {
  matches!(op, Op::UnionMember(..))
}

/// Has the fields that are `dup`ed just before the object they're in is dropped taken from it, with neither.
/// `counted_parts` gives an object's counted fields: which they are, and their kinds.
///
/// Just before, so that nothing in between can find that a field is held once while the object
/// still has it, and change it in place.
pub(super) fn take_fields(func: &mut Function, counted_parts: impl Fn(Kind) -> Vec<(u32, Kind)>) {
  let read = fields_read(func);
  for b in 0..func.blocks.len() {
    let mut at = 0;
    while at < func.blocks[b].insts.len() {
      let dropped = match func.blocks[b].insts[at].op {
        Op::Drop(v) if matches!(func.kind(v), Kind::Object(_)) => v,
        _ => {
          at += 1;
          continue;
        }
      };
      let insts = &func.blocks[b].insts;
      let only_reads = |i: &&Inst| {
        matches!(
          i.op,
          Op::Field(..) | Op::Dup(_) | Op::Number(_) | Op::Int(_) | Op::Bool(_)
        )
      };
      let start = at - insts[..at].iter().rev().take_while(only_reads).count();
      // Each field's `dup`: one, as the object holds it once.
      let mut taken: Vec<(usize, usize)> = Vec::new();
      for (n, i) in insts[start..at].iter().enumerate() {
        let Op::Dup(v) = i.op else { continue };
        let index = read.get(&v).filter(|(from, _)| *from == dropped);
        let Some((_, index)) = index else { continue };
        if !taken.iter().any(|(there, _)| there == index) {
          taken.push((*index, start + n));
        }
      }
      if taken.is_empty() {
        at += 1;
        continue;
      }
      let mut rest: Vec<Inst> = Vec::new();
      for (index, kind) in counted_parts(func.kind(dropped)) {
        let index = index as usize;
        if taken.iter().any(|(there, _)| *there == index) {
          continue;
        }
        let field = Var(func.vars.len() as u32);
        func.vars.push(VarInfo { kind, name: None });
        rest.push(Inst {
          dest: Some(field),
          op: Op::Field(dropped, index),
          at: None,
        });
        rest.push(Inst {
          dest: None,
          op: Op::Drop(field),
          at: None,
        });
      }
      let next = at + rest.len() - taken.len();
      let insts = &mut func.blocks[b].insts;
      insts.splice(at..=at, rest);
      // (In order, so from the last.)
      for (_, dup) in taken.iter().rev() {
        insts.remove(*dup);
      }
      at = next;
    }
  }
}

/// A place in a function: a block, and the instruction in it that comes next (or how many
/// there are, for its end).
type At = (usize, usize);

/// The fields a function reads out of its objects.
#[derive(Default)]
struct Reads {
  /// For each object, the variables its fields are read into, and which field each is.
  fields: HashMap<Var, Vec<(Var, usize)>>,
  is_field: HashSet<Var>,
  /// Where each field is read.
  at: HashMap<Var, At>,
  /// What each value was read out of, whatever that is.
  source: HashMap<Var, Var>,
  /// How many times each object is used.
  uses: HashMap<Var, usize>,
}

impl Reads {
  fn of(func: &Function) -> Reads {
    let mut reads = Reads::default();
    let is_object = |v: &Var| matches!(func.kind(*v), Kind::Object(_));
    // (What can't be reached has no dominators, and is never run.)
    for id in func.reverse_postorder() {
      let block = func.block(id);
      for (i, inst) in block.insts.iter().enumerate() {
        for v in inst.op.operands().iter().filter(|v| is_object(v)) {
          *reads.uses.entry(*v).or_default() += 1;
        }
        let Some(dest) = inst.dest else { continue };
        if let Some(from) = inst.op.read_out_of() {
          reads.source.insert(dest, from);
        }
        if let Op::Field(from, index) = &inst.op {
          if is_object(from) {
            reads.fields.entry(*from).or_default().push((dest, *index));
            reads.is_field.insert(dest);
            reads.at.insert(dest, (id.0 as usize, i));
          }
        }
      }
      for v in block.term.operands().iter().filter(|v| is_object(v)) {
        *reads.uses.entry(*v).or_default() += 1;
      }
    }
    reads
  }

  /// What something read out of, at any depth, is consumed.
  fn consumed_from(&self, func: &Function, borrowed: &Borrowed, views: &Views) -> HashSet<Var> {
    let mut out = HashSet::new();
    // (Where a loop goes on with one that's only read, there's no harm in taking it for consumed.)
    for v in consumed_by(func, borrowed, &HashSet::new(), views) {
      let mut from = self.source.get(&v);
      while let Some(v) = from.filter(|v| out.insert(**v)) {
        from = self.source.get(v);
      }
    }
    out
  }
}

/// Which block each is only come to through.
struct Dominators {
  /// Each block's place in reverse postorder.
  place: HashMap<usize, usize>,
  /// The closest block that's on every way to each.
  closest: Vec<Option<usize>>,
}

impl Dominators {
  fn of(func: &Function) -> Dominators {
    let order = func.reverse_postorder();
    let places = order.iter().enumerate();
    Dominators {
      place: places.map(|(i, b)| (b.0 as usize, i)).collect(),
      closest: func.immediate_dominators(&order),
    }
  }

  /// The last place that's come to before any of `places`, whichever way is taken.
  fn before_all(&self, func: &Function, places: impl Iterator<Item = At> + Clone) -> At {
    let blocks = places.clone().map(|(b, _)| b);
    let common = blocks.reduce(|mut a, mut b| {
      while a != b {
        // The later of the two isn't on every way to the other.
        let later = if self.place[&a] > self.place[&b] {
          &mut a
        } else {
          &mut b
        };
        *later = self.closest[*later].expect("only the entry has none before it");
      }
      a
    });
    let block = common.expect("a place");
    let there = places.filter(|(b, _)| *b == block).map(|(_, i)| i);
    (block, there.min().unwrap_or(func.blocks[block].insts.len()))
  }
}

/// What to read where.
#[derive(Default)]
struct Plan {
  /// For each variable a field was read into, the one it's read into now.
  first: HashMap<Var, Var>,
  /// What to read at each place.
  at: HashMap<At, Vec<Inst>>,
}

impl Plan {
  fn carry_out(mut self, func: &mut Function) {
    let mut changed: Vec<usize> = self.at.keys().map(|(b, _)| *b).collect();
    // Where those read elsewhere now were.
    changed.extend((0..func.blocks.len()).filter(|b| {
      let insts = &func.blocks[*b].insts;
      let mut reads = insts.iter().filter_map(|i| i.dest);
      reads.any(|d| self.first.contains_key(&d))
    }));
    changed.sort();
    changed.dedup();
    for b in changed {
      let before = std::mem::take(&mut func.blocks[b].insts);
      let end = before.len();
      let mut insts = Vec::with_capacity(end);
      for (i, inst) in before.into_iter().enumerate() {
        insts.extend(self.at.remove(&(b, i)).into_iter().flatten());
        if !inst.dest.is_some_and(|d| self.first.contains_key(&d)) {
          insts.push(inst);
        }
      }
      insts.extend(self.at.remove(&(b, end)).into_iter().flatten());
      func.blocks[b].insts = insts;
    }
    if !self.first.is_empty() {
      rename(func, 0, |v| *v = self.first.get(v).copied().unwrap_or(*v));
    }
  }
}
