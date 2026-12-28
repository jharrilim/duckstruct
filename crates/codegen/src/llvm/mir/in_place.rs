//! A loop that sets elements of an array it's given, one after another, with nothing in it that stops the program or
//! asks whether anything else holds the array (see docs/design/tables.md):
//!
//! ```text
//! for k in 0..=room - weight |best| |best| {
//!   let r = room - k
//!   let with = best[r - weight] + worth
//!   if with > best[r] { best.set(r, with) } else { best }
//! }
//! ```
//!
//! `ahead` makes that loop again without its checks. This is the rest of what the second one needs:
//!
//! - Nothing else holds the array, which is asked once ahead. So an element is written where it is.
//! - One is written in every round: what was there, where the loop leaves it as it was. LLVM then has a value to choose,
//!   and no branch.
//! - Whether a sum of elements overflowed can't be asked ahead, and the loop can't be gone over again from where it was,
//!   as it has changed the array. But if there's one place where it can stop, it doesn't matter when it does: nobody
//!   sees the array after that. So it's noted, and asked at the end.
//! - Which way what's read is from what's written, where that's known by one number not being below 0. LLVM does
//!   several rounds at a time only if none of them reads what one before it wrote.

use std::collections::{BTreeSet, HashMap};

use tycheck::typed_hir::{Num, NumTy};

use super::ahead::{add, Trend, Trends};
use super::effects::Loops;
use super::merge::var;
use super::Var;
use super::{ArithOp, Block, BlockId, CmpOp, Function, Inst, Kind, Op, Place, Target, Terminator};

/// What a loop does with an array that it sets elements of.
pub(super) struct Table {
  /// Where the array is among what the loop's given.
  param: usize,
  /// What it goes by in the loop, with an element set or not.
  names: Vec<Var>,
  reads: Vec<(Var, At)>,
  set: Set,
  /// Where the element is written.
  store: Store,
  /// What isn't below 0 if none of the rounds reads what one before it wrote.
  pub(super) low: Vec<Var>,
  /// The checks of sums of what's in arrays, and the block that each stops at.
  noted: Vec<Noted>,
}

struct Set {
  block: usize,
  dest: Var,
  value: Var,
  at: At,
}

/// The names the array goes by, and whether that's once an element is set.
type Names = HashMap<Var, bool>;

enum Store {
  /// Where it's set, as that's in every round.
  There,
  /// Where the ways through the round meet.
  Met {
    /// The blocks that are given an array that may be the one with the element set, each with where that is among what
    /// it's given. The last is the one that every round goes through.
    given: Vec<(usize, usize)>,
    was: Was,
  },
}

/// The element that was there.
enum Was {
  Read(Var),
  /// It's to be read at the end of this block.
  At(usize),
}

struct Noted {
  ok: Var,
  block: usize,
  op: ArithOp,
  a: Var,
  b: Var,
  stop: usize,
}

/// A place in an array: the loop's index, or 0 less that, with these added or taken away.
#[derive(Clone)]
struct At {
  up: bool,
  sum: Sum,
}

#[derive(Clone, Default)]
struct Sum {
  /// How many times the loop's index is in it.
  index: i64,
  /// What's the same in every round, and whether it's taken away.
  terms: Vec<(Var, bool)>,
  constant: i64,
}

impl Sum {
  fn and(mut self, other: Sum, less: bool) -> Option<Sum> {
    let sign = if less { -1 } else { 1 };
    self.index += sign * other.index;
    self.constant = self
      .constant
      .checked_add(other.constant.checked_mul(sign)?)?;
    let terms = other.terms.into_iter().map(|(v, minus)| (v, minus != less));
    self.terms.extend(terms);
    Some(self)
  }
}

/// Whether it's an element of an array of numbers being set.
pub(super) fn is_set(func: &Function, op: &Op) -> bool {
  matches!(op, Op::ArraySet(xs, _, v) if is_number(func.kind(*v)) && matches!(func.kind(*xs), Kind::Array(_)))
}

fn is_number(kind: Kind) -> bool {
  matches!(kind, Kind::Number | Kind::Num(_))
}

/// Whether every way round the loop from `head` goes through `b`.
fn in_every_round(
  func: &Function,
  loops: &Loops,
  inside: &BTreeSet<usize>,
  head: usize,
  b: usize,
) -> bool {
  let goes_back = |b: &&usize| {
    let targets = func.blocks[**b].term.targets();
    targets.iter().any(|t| t.block.0 as usize == head)
  };
  inside
    .iter()
    .filter(goes_back)
    .all(|end| loops.dominates(b, *end))
}

/// What the loop that `trends` is of does with the one array that it sets elements of, if it can be done in place.
pub(super) fn find(trends: &mut Trends, loops: &Loops) -> Option<Table> {
  let (func, inside, head) = (trends.func, trends.inside, trends.head);
  let order: Vec<usize> = func
    .reverse_postorder()
    .into_iter()
    .map(|b| b.0 as usize)
    .collect();
  let order: Vec<usize> = order.into_iter().filter(|b| inside.contains(b)).collect();
  let insts = || {
    order
      .iter()
      .flat_map(|b| func.blocks[*b].insts.iter().map(move |i| (*b, i)))
  };
  // The only thing it writes.
  let mut writes = insts().filter(|(_, i)| matches!(i.op, Op::ArraySet(..) | Op::ArrayInit(..)));
  let (Some((block, set)), None) = (writes.next(), writes.next()) else {
    return None;
  };
  let Op::ArraySet(xs, i, value) = set.op else {
    return None;
  };
  let dest = set.dest?;

  // The names the array goes by, and whether that's after an element is set.
  let versions = |param: usize| -> Option<(Names, Vec<(usize, usize)>)> {
    let mut names = Names::from([(func.blocks[head].params[param], false)]);
    let mut given = Vec::new();
    for b in &order {
      let params = func.blocks[*b].params.iter().enumerate();
      for (i, p) in params.filter(|_| *b != head) {
        let from = trends.given(*b, i);
        let known: Vec<Option<bool>> = from.iter().map(|v| names.get(v).copied()).collect();
        if known.iter().all(Option::is_none) {
          continue;
        }
        let known: Vec<bool> = known.into_iter().collect::<Option<_>>()?;
        let is_new = known.contains(&true);
        names.insert(*p, is_new);
        if is_new {
          given.push((*b, i));
        }
      }
      if *b == block && names.contains_key(&xs) {
        names.insert(dest, true);
      }
    }
    Some((names, given))
  };
  let params = 0..func.blocks[head].params.len();
  let mut found = params.filter_map(|p| Some((p, versions(p)?)));
  let (param, (names, given)) = found.find(|(_, (names, _))| names.contains_key(&xs))?;
  if names[&xs] {
    return None;
  }
  // It goes round as the same one, and nowhere else.
  for i in 0..func.blocks[head].params.len() {
    let mut round = trends.given(head, i).into_iter();
    if !round.all(|v| names.contains_key(&v) == (i == param)) {
      return None;
    }
  }

  trends.set = names.keys().copied().collect();
  let trends = &*trends;

  // Nothing reads it once it's set.
  let mut after = BTreeSet::new();
  let mut left = vec![block];
  while let Some(b) = left.pop() {
    for t in func.blocks[b].term.targets() {
      let to = t.block.0 as usize;
      if to != head && inside.contains(&to) && after.insert(to) {
        left.push(to);
      }
    }
  }
  let mut reads = Vec::new();
  for b in &order {
    let mut is_after = after.contains(b);
    for inst in &func.blocks[*b].insts {
      if inst.dest == Some(dest) {
        is_after = true;
        continue;
      }
      if !inst.op.operands().iter().any(|v| names.contains_key(v)) {
        continue;
      }
      match inst.op {
        Op::ArrayLen(_) => {}
        Op::ArrayGet(_, at) if !is_after => reads.push((*b, inst.dest?, trends.place(at)?)),
        _ => return None,
      }
    }
    if let Terminator::Branch { cond, .. } = &func.blocks[*b].term {
      if names.contains_key(cond) {
        return None;
      }
    }
  }

  let mut at = trends.place(i)?;
  let mut low = Vec::new();
  for (_, _, read) in &reads {
    if read.up != at.up {
      return None;
    }
    let sign = if at.up { 1 } else { -1 };
    let apart = trends.apart(read, &at)?;
    match apart.terms[..] {
      // One a few rounds before wrote it, so they're done one by one.
      [] if apart.constant * sign < 0 => return None,
      [(v, minus)] if minus != at.up && apart.constant * sign >= 0 && !low.contains(&v) => {
        low.push(v);
      }
      // (Otherwise LLVM asks how far apart they are, as the loop starts.)
      _ => {}
    }
  }

  let every = |b: usize| in_every_round(func, loops, inside, head, b);
  let store = if every(block) {
    Store::There
  } else {
    let met = given.iter().position(|(b, _)| every(*b))?;
    let given = given[..=met].to_vec();
    let met = given[met].0;
    let made_before = |at: &At, b: usize| {
      at.sum.terms.iter().all(|(v, _)| match trends.made.get(v) {
        Some((made, _)) => loops.dominates(*made, b),
        None => true,
      })
    };
    // The last block that all the ways there have been through.
    let mut above = order
      .iter()
      .filter(|b| **b != met && loops.dominates(**b, met));
    let above = *above.next_back()?;
    let same = |read: &&(usize, Var, At)| {
      let apart = trends.apart(&read.2, &at);
      let is_same = apart.is_some_and(|a| a.terms.is_empty() && a.constant == 0);
      is_same && loops.dominates(read.0, above)
    };
    let was = match reads.iter().find(same) {
      // (By what it was read with, as what it's set with may only be worked out on the way that sets it.)
      Some((_, v, place)) => {
        at = place.clone();
        Was::Read(*v)
      }
      None if made_before(&at, above) => Was::At(above),
      None => return None,
    };
    Store::Met { given, was }
  };
  Some(Table {
    param,
    names: names.into_keys().collect(),
    reads: reads.into_iter().map(|(_, v, at)| (v, at)).collect(),
    set: Set {
      block,
      dest,
      value,
      at,
    },
    store,
    low,
    noted: Vec::new(),
  })
}

impl Trends<'_> {
  /// What `v` is another name for.
  fn named(&self, mut v: Var) -> Var {
    while let Some((block, i)) = self.params.get(&v).filter(|(b, _)| *b != self.head) {
      let given = self.given(*block, *i);
      match given.split_first() {
        Some((one, others)) if others.iter().all(|v| v == one) => v = *one,
        _ => break,
      }
    }
    v
  }

  /// What blocks in the loop give parameter `i` of `block`.
  fn given(&self, block: usize, i: usize) -> Vec<Var> {
    let from = self.into[&block].iter().filter(|b| self.inside.contains(b));
    let mut from: Vec<usize> = from.copied().collect();
    from.dedup();
    let targets = from
      .into_iter()
      .flat_map(|b| self.func.blocks[b].term.targets());
    let to = targets.filter(|t| t.block.0 as usize == block);
    to.map(|t| t.args[i]).collect()
  }

  /// The place that `v` is, if it goes up by one in each round, or down by one.
  fn place(&self, v: Var) -> Option<At> {
    let sum = self.sum(v)?;
    match sum.index {
      1 | -1 => Some(At {
        up: sum.index == 1,
        sum,
      }),
      _ => None,
    }
  }

  fn sum(&self, v: Var) -> Option<Sum> {
    let v = self.named(v);
    if v == self.ends.index {
      return Some(Sum {
        index: 1,
        ..Sum::default()
      });
    }
    if let Some(n) = self.constant(v) {
      return Some(Sum {
        constant: i64::try_from(n).ok()?,
        ..Sum::default()
      });
    }
    let kind = self.func.kind(v);
    let is_whole = |k: Kind| k.is_integer() || k == Kind::Int;
    if !is_whole(kind) {
      return None;
    }
    // (What each of these is of fits, as is asked ahead.)
    let sum = match self.made.get(&v).map(|(_, op)| *op) {
      Some(Op::Convert(of)) if is_whole(self.func.kind(*of)) => {
        let sum = self.sum(*of)?;
        // (One that's the same in every round may be cut to fit.)
        (sum.index != 0).then_some(sum)
      }
      Some(Op::IntAdd(a, b) | Op::Arith(ArithOp::Add, a, b)) => {
        self.sum(*a)?.and(self.sum(*b)?, false)
      }
      Some(Op::IntSub(a, b) | Op::Arith(ArithOp::Sub, a, b)) => {
        self.sum(*a)?.and(self.sum(*b)?, true)
      }
      _ => None,
    };
    if sum.is_some() {
      return sum;
    }
    (self.clone().of(v)? == Trend::Same).then(|| Sum {
      terms: vec![(v, false)],
      ..Sum::default()
    })
  }

  /// How far the place `a` is from `b`, which changes the same way: the terms that aren't in both.
  fn apart(&self, a: &At, b: &At) -> Option<Sum> {
    let apart = a.sum.clone().and(b.sum.clone(), true)?;
    let mut terms: Vec<(Var, bool)> = Vec::new();
    for (v, minus) in apart.terms {
      let other = |(o, less): &(Var, bool)| *less != minus && self.is_same(*o, v);
      match terms.iter().position(other) {
        Some(i) => {
          terms.remove(i);
        }
        None => terms.push((v, minus)),
      }
    }
    Some(Sum { terms, ..apart })
  }

  /// Whether they're worked out the same way from the same.
  fn is_same(&self, a: Var, b: Var) -> bool {
    let (a, b) = (self.named(a), self.named(b));
    if a == b {
      return true;
    }
    let constants = (self.constant(a), self.constant(b));
    if let (Some(x), Some(y)) = constants {
      return x == y && self.func.kind(a) == self.func.kind(b);
    }
    let (Some((_, x)), Some((_, y))) = (self.made.get(&a), self.made.get(&b)) else {
      return false;
    };
    match (x, y) {
      (Op::Arith(op, a, b), Op::Arith(other, c, d)) => {
        op == other && self.is_same(*a, *c) && self.is_same(*b, *d)
      }
      (Op::Convert(x), Op::Convert(y)) => {
        self.func.kind(a) == self.func.kind(b) && self.is_same(*x, *y)
      }
      (Op::Field(x, i), Op::Field(y, j)) => i == j && self.is_same(*x, *y),
      _ => false,
    }
  }
}

impl Table {
  /// Has the check of whether `a <op> b` fits, which block `block` ends with, noted and asked at the end. `None` if it
  /// can't be: a program that stops says where, so there's to be only one place that it could be.
  pub(super) fn note(
    &mut self,
    func: &Function,
    block: usize,
    (ok, op, a, b): (Var, ArithOp, Var, Var),
  ) -> Option<()> {
    let Terminator::Branch {
      cond, otherwise, ..
    } = &func.blocks[block].term
    else {
      return None;
    };
    let stop = otherwise.block.0 as usize;
    let is_whole = matches!(func.kind(a), Kind::Num(t) if t.is_int());
    if *cond != ok || !is_whole || !matches!(op, ArithOp::Add | ArithOp::Sub) {
      return None;
    }
    let says = says(&func.blocks[stop])?;
    let is_other =
      |n: &Noted| self::says(&func.blocks[n.stop]) != Some(says) || func.kind(n.a) != func.kind(a);
    if self.noted.iter().any(is_other) {
      return None;
    }
    self.noted.push(Noted {
      ok,
      block,
      op,
      a,
      b,
      stop,
    });
    Some(())
  }

  /// Whether any of the checks that are noted is one of these.
  pub(super) fn notes_any(&self, is: impl Fn(Var) -> bool) -> bool {
    self.noted.iter().any(|n| is(n.ok))
  }

  /// Has the loop come to by way of asking whether anything else holds the array. Gives the block that does, which goes
  /// to `quick` if nothing does, and to `entry` otherwise, with what it's given.
  pub(super) fn ask(&self, func: &mut Function, quick: BlockId, entry: &Target) -> BlockId {
    // (What a block is given is its own, so an array that's read again later is counted once more by then.)
    let params = func.block(entry.block).params.clone();
    let params: Vec<Var> = params
      .into_iter()
      .map(|p| var(func, func.kind(p)))
      .collect();
    let mut insts = Vec::new();
    let lone = add(
      func,
      &mut insts,
      Kind::Bool,
      Op::ArrayLone(params[self.param]),
    );
    let mut args = params.clone();
    if let Some(n) = self.noted.first() {
      let none = Op::NumConst(Num::Int(0));
      args.push(add(func, &mut insts, func.kind(n.a), none));
    }
    let term = Terminator::Branch {
      cond: lone,
      then: Target { block: quick, args },
      otherwise: Target {
        args: params.clone(),
        ..entry.clone()
      },
    };
    func.blocks.push(Block {
      params,
      insts,
      term,
    });
    BlockId(func.blocks.len() as u32 - 1)
  }

  /// Has the copy of the loop write in place. Each block is at `place`, without its checks. What it makes has the names in
  /// `new`, and what it reads still has those from before.
  pub(super) fn rewrite(
    &self,
    func: &mut Function,
    head: usize,
    inside: &[usize],
    place: &HashMap<usize, u32>,
    new: &mut HashMap<Var, Var>,
  ) {
    let to = |b: usize| place[&b] as usize;
    let array = func.blocks[head].params[self.param];
    let index = self.index_of(func, head);
    for (read, at) in &self.reads {
      let dest = Some(new[read]);
      let block = inside.iter().map(|b| to(*b));
      let mut block = block.filter(|b| func.blocks[*b].insts.iter().any(|i| i.dest == dest));
      let block = block.next().expect("it's in the loop");
      let mut insts = Vec::new();
      let i = self.place(func, &mut insts, at, index);
      let all = &mut func.blocks[block].insts;
      let here = all
        .iter()
        .position(|i| i.dest == dest)
        .expect("found in it");
      all[here].op = Op::ArrayGet(array, i);
      all.splice(here..here, insts);
    }

    // The element.
    let block = to(self.set.block);
    let all = &func.blocks[block].insts;
    let dest = Some(new[&self.set.dest]);
    let here = all
      .iter()
      .position(|i| i.dest == dest)
      .expect("it's set there");
    func.blocks[block].insts.remove(here);
    let write = |func: &mut Function, v: Var| {
      let mut insts = Vec::new();
      let i = self.place(func, &mut insts, &self.set.at, index);
      insts.push(Inst {
        dest: None,
        op: Op::ArrayInit(array, i, v),
        at: None,
      });
      insts
    };
    match &self.store {
      Store::There => {
        let insts = write(func, self.set.value);
        func.blocks[block].insts.splice(here..here, insts);
      }
      Store::Met { given, was } => {
        let kind = func.kind(self.set.value);
        let was = match was {
          Was::Read(v) => *v,
          Was::At(b) => {
            let mut insts = Vec::new();
            let i = self.place(func, &mut insts, &self.set.at, index);
            let was = add(func, &mut insts, kind, Op::ArrayGet(array, i));
            func.blocks[to(*b)].insts.extend(insts);
            was
          }
        };
        // The value goes the way the array did.
        let mut value = HashMap::from([(self.set.dest, self.set.value)]);
        for (b, i) in given {
          let v = var(func, kind);
          value.insert(func.blocks[*b].params[*i], v);
        }
        for (b, i) in given {
          let is = value[&func.blocks[*b].params[*i]];
          func.blocks[to(*b)].params.push(is);
          for from in inside {
            for t in func.blocks[to(*from)].term.targets_mut() {
              if t.block.0 == place[b] {
                let v = value.get(&t.args[*i]).copied().unwrap_or(was);
                t.args.push(v);
              }
            }
          }
        }
        let (met, i) = given.last().expect("there's one");
        let insts = write(func, value[&func.blocks[*met].params[*i]]);
        func.blocks[to(*met)].insts.splice(0..0, insts);
      }
    }
    self.note_all(func, head, inside, place);

    // It's the one array all along, by one name: by another, it would be counted as that's given to a block.
    let now = new[&array];
    new.extend(self.names.iter().map(|v| (*v, now)));
    for b in inside.iter().filter(|b| **b != head) {
      let params = func.blocks[*b].params.iter().enumerate();
      let of_it = params.filter(|(_, p)| self.names.contains(p));
      let of_it: Vec<usize> = of_it.map(|(i, _)| i).collect();
      for i in of_it.into_iter().rev() {
        func.blocks[to(*b)].params.remove(i);
        for from in inside {
          for t in func.blocks[to(*from)].term.targets_mut() {
            if t.block.0 == place[b] {
              t.args.remove(i);
            }
          }
        }
      }
    }
  }

  /// The loop's index.
  fn index_of(&self, func: &Function, head: usize) -> Var {
    let block = &func.blocks[head];
    let Terminator::Branch { cond, .. } = &block.term else {
      unreachable!("it's counted");
    };
    let limit = block.insts.iter().find(|i| i.dest == Some(*cond));
    match limit.map(|i| &i.op) {
      Some(Op::IntLt(count, _)) => *count,
      _ => unreachable!("it's counted"),
    }
  }

  /// Works out a place in 64 bits. What isn't below 0 is said not to be, by going through a number that can't.
  fn place(&self, func: &mut Function, insts: &mut Vec<Inst>, at: &At, index: Var) -> Var {
    let mut terms = at.sum.terms.clone();
    terms.push((index, !at.up));
    // (With one that's added first, if there's any.)
    terms.sort_by_key(|(_, minus)| *minus);
    let mut now = None;
    if at.sum.constant != 0 || terms[0].1 {
      now = Some(add(func, insts, Kind::Int, Op::Int(at.sum.constant)));
    }
    for (mut v, minus) in terms {
      if self.low.contains(&v) {
        v = add(func, insts, Kind::Num(NumTy::U32), Op::Convert(v));
      }
      if func.kind(v) != Kind::Int {
        v = add(func, insts, Kind::Int, Op::Convert(v));
      }
      now = Some(match now {
        None => v,
        Some(n) if minus => add(func, insts, Kind::Int, Op::IntSub(n, v)),
        Some(n) => add(func, insts, Kind::Int, Op::IntAdd(n, v)),
      });
    }
    now.expect("the index is in it")
  }

  /// Has each round note what's overflowed, and the loop's end ask.
  fn note_all(
    &self,
    func: &mut Function,
    head: usize,
    inside: &[usize],
    place: &HashMap<usize, u32>,
  ) {
    let Some(first) = self.noted.first() else {
      return;
    };
    let to = |b: usize| place[&b] as usize;
    let kind = func.kind(first.a);
    // What's been noted as each block starts, and as it ends.
    let start: HashMap<usize, Var> = inside.iter().map(|b| (*b, var(func, kind))).collect();
    for b in inside {
      let mut noted = start[b];
      for n in self.noted.iter().filter(|n| n.block == *b) {
        let mut insts = Vec::new();
        let past = overflowed(func, &mut insts, n);
        noted = add(func, &mut insts, kind, Op::Arith(ArithOp::Or, noted, past));
        func.blocks[to(*b)].insts.extend(insts);
      }
      func.blocks[to(*b)].params.push(start[b]);
      for t in func.blocks[to(*b)].term.targets_mut() {
        if inside.iter().any(|b| t.block.0 == place[b]) {
          t.args.push(noted);
        }
      }
    }

    // The highest bit is set in what one that overflowed noted.
    let mut insts = Vec::new();
    let (op, than) = match kind {
      Kind::Num(t) if !t.is_signed() => (CmpOp::Ge, 1i128 << (t.bits() - 1)),
      _ => (CmpOp::Lt, 0),
    };
    let than = add(func, &mut insts, kind, Op::NumConst(Num::Int(than)));
    // (Where LLVM finds that none can overflow, it would no longer read this. It then doesn't take what's noted for a
    // sum that several rounds can each have a part of, and does the loop one by one.)
    let all = add(func, &mut insts, kind, Op::Opaque(start[&head]));
    let cond = add(func, &mut insts, Kind::Bool, Op::Compare(op, all, than));
    let asks = func.blocks.len() as u32;
    let is_in = |t: &Target| inside.iter().any(|b| t.block.0 == place[b]);
    let mut ways = func.blocks[to(head)].term.targets_mut().into_iter();
    let end = ways.find(|t| !is_in(t)).expect("it ends");
    let ask = Target {
      block: BlockId(asks),
      args: Vec::new(),
    };
    let end = std::mem::replace(end, ask);
    func.blocks.push(Block {
      params: Vec::new(),
      insts,
      term: Terminator::Branch {
        cond,
        then: Target {
          block: BlockId(place[&first.stop]),
          args: Vec::new(),
        },
        otherwise: end,
      },
    });
  }
}

/// What a block that stops the program says, and where that's from, if it needs nothing for it.
fn says(block: &Block) -> Option<(&Op, Option<Place>)> {
  match (&block.insts[..], &block.term) {
    ([inst], Terminator::Fail(v, at)) if inst.dest == Some(*v) && block.params.is_empty() => {
      matches!(inst.op, Op::Str(_)).then_some((&inst.op, *at))
    }
    _ => None,
  }
}

/// A number with its highest bit set if `n` overflows.
fn overflowed(func: &mut Function, insts: &mut Vec<Inst>, n: &Noted) -> Var {
  let kind = func.kind(n.a);
  let Kind::Num(num) = kind else {
    unreachable!("it's of integers");
  };
  let mut op = |op: ArithOp, a: Var, b: Var| add(func, insts, kind, Op::Arith(op, a, b));
  let (a, b) = (n.a, n.b);
  let x = op(n.op, a, b);
  if num.is_signed() {
    // Its sign is neither's, or for a difference, not that of the first, where those two aren't the same.
    let from_a = op(ArithOp::Xor, x, a);
    let other = match n.op {
      ArithOp::Add => op(ArithOp::Xor, x, b),
      _ => op(ArithOp::Xor, a, b),
    };
    return op(ArithOp::And, from_a, other);
  }
  // What's carried out of the highest bit, or borrowed for it.
  let all = Op::NumConst(Num::Int((1i128 << num.bits()) - 1));
  let all = add(func, insts, kind, all);
  let mut op = |op: ArithOp, a: Var, b: Var| add(func, insts, kind, Op::Arith(op, a, b));
  let (a, x) = match n.op {
    ArithOp::Add => (a, op(ArithOp::Xor, x, all)),
    _ => (op(ArithOp::Xor, a, all), x),
  };
  let both = op(ArithOp::And, a, b);
  let either = op(ArithOp::Or, a, b);
  let either = op(ArithOp::And, either, x);
  op(ArithOp::Or, both, either)
}
