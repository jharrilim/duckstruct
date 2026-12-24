//! A loop that adds up what calls of its own function give, with the total passed along:
//!
//! ```text
//! f place(..) = for .. |0| |n|         f place(..) = place.total(.., 0)
//!   n + place(..)                 ->   f place.total(.., t) = for .. |t| |n|
//!                                        place.total(.., n)
//! ```
//!
//! The total isn't kept across the call then, which leaves a register for something else, and there's
//! nothing to add or check after it (see docs/design/range-analysis.md).
//!
//! An overflow is seen earlier: during a call, where it was once that was done. So that no one can tell,
//!
//! - nothing that's added is below 0, as in `recursion.rs`, so a total that's too much stays that;
//! - what's added is never thrown away: it would have been too much for nothing;
//! - there's nothing else in the function that acts, or stops the program; and
//! - all the additions are at one place in the program, which is where it says it was.
//!
//! What can be told is that a call which would never have ended doesn't start, if the total was
//! already sure to be too much.
//!
//! Run ahead of `loop_recursion`, whose loops keep their total: that was quicker for `fib`.

use std::collections::{HashMap, HashSet};

use tycheck::typed_hir::Num;

use super::effects::{Effects, Loops};
use super::merge::var;
use super::ranges::Ranges;
use super::recursion::{after, says_the_same, when_called};
use super::{ArithOp, Block, BlockId, Function, Inst, Kind, Op, Program, Target, Terminator, Var};

/// The most parameters it's done with: there are six registers for them, and one's for the total.
const MOST_PARAMS: usize = 5;

pub(crate) fn pass_totals(program: &mut Program) {
  let may = |f: &Function| {
    let whole = matches!(f.ret, Kind::Num(t) if t.is_int());
    whole && !f.coroutine && f.params.len() <= MOST_PARAMS && calls_itself_in_a_loop(f)
  };
  // (Few programs have one, and the rest is only worked out for those.)
  if !program.functions.iter().any(may) {
    return;
  }
  let effects = Effects::of(program);
  let mut made = Vec::new();
  for f in program.functions.iter_mut().filter(|f| may(f)) {
    if let Some(found) = find(f, &effects) {
      made.push((f.name.clone(), rewrite(f, found)));
    }
  }
  for (name, with_total) in made {
    if let Some(source) = program.source_names.get(&name).cloned() {
      program.source_names.insert(with_total.name.clone(), source);
    }
    program.functions.push(with_total);
  }
}

fn is_call_of(op: &Op, func: &Function) -> bool {
  matches!(op, Op::Call { func: f, .. } if *f == func.name)
}

fn calls_itself_in_a_loop(func: &Function) -> bool {
  let calls = |b: &Block| b.insts.iter().any(|i| is_call_of(&i.op, func));
  if !func.blocks.iter().any(calls) {
    return false;
  }
  let loops = Loops::of(func);
  let mut blocks = func.blocks.iter().enumerate();
  blocks.any(|(b, block)| calls(block) && loops.around(b).is_some())
}

/// A variable, or a field of one: a loop's state is often an object with the total in it.
type Place = (Var, Option<usize>);

/// Where a value is read that should have the total in it.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Use {
  Ret(usize),
  /// An argument, by the block it's given from, which of its targets it's for, and which it is.
  Edge(usize, usize, usize),
  /// What an instruction reads, by its block and place there: a field of the object it makes.
  Field(usize, usize, usize),
  /// The total before a call.
  Call(usize, usize),
}

impl Use {
  fn block(self) -> usize {
    match self {
      Use::Ret(b) | Use::Edge(b, ..) | Use::Field(b, ..) | Use::Call(b, _) => b,
    }
  }
}

/// An addition to the total.
struct Sum {
  /// Where `x + y` is worked out, and where it's asked whether that fits.
  at: (usize, usize),
  asked: (usize, usize),
  /// The operand that has the total.
  total: Var,
  /// The call that gives the other, if it's one that can be given the total.
  call: Option<(usize, usize)>,
}

struct Found {
  sums: Vec<Sum>,
  /// What doesn't have a total in it yet where one is wanted: the total's added to it there.
  starts: Vec<(Use, Var)>,
  /// A block that stops the program for a sum that overflows.
  stop: usize,
}

/// What gives a variable its value.
#[derive(Clone, Copy)]
enum Given {
  /// The parameter of a block.
  Param(usize, usize),
  Inst(usize, usize),
}

struct Finder<'f> {
  func: &'f Function,
  ranges: Ranges<'f>,
  given: HashMap<Var, Given>,
  /// Where each variable is given its value, if that's by an instruction.
  defined: HashMap<Var, (usize, usize)>,
  /// Which blocks come before each, and which way they go to it.
  before: Vec<Vec<(usize, usize)>>,
  /// What has the total in it.
  carries: HashSet<Place>,
  sums: Vec<Sum>,
  starts: Vec<(Use, Var)>,
}

fn find(func: &Function, effects: &Effects) -> Option<Found> {
  let ranges = when_called(func)?;
  let runs = blocks_run(func, &ranges);
  let mut given = HashMap::new();
  let mut defined = HashMap::new();
  let mut before = vec![Vec::new(); func.blocks.len()];
  for (b, block) in func.blocks.iter().enumerate() {
    for (i, p) in block.params.iter().enumerate() {
      given.insert(*p, Given::Param(b, i));
    }
    for (i, inst) in block.insts.iter().enumerate() {
      if let Some(dest) = inst.dest {
        given.insert(dest, Given::Inst(b, i));
        defined.insert(dest, (b, i));
      }
    }
    for (way, t) in block.term.targets().into_iter().enumerate() {
      before[t.block.0 as usize].push((b, way));
    }
  }
  let mut finder = Finder {
    func,
    ranges,
    given,
    defined,
    before,
    carries: HashSet::new(),
    sums: Vec::new(),
    starts: Vec::new(),
  };
  for (b, block) in func.blocks.iter().enumerate() {
    if let Terminator::Ret(v) = block.term {
      finder.want(Use::Ret(b), v)?;
    }
  }
  let loops = Loops::of(func);
  let in_a_loop = |s: &Sum| s.call.is_some_and(|(b, _)| loops.around(b).is_some());
  if !finder.sums.iter().any(in_a_loop) {
    return None;
  }
  let stop = finder.only_stop()?;
  let ok = finder.nothing_else(&runs, stop, effects)
    && finder.only_added_to()
    && finder.never_thrown_away()
    && finder.starts_can_be_added();
  ok.then_some(Found {
    sums: finder.sums,
    starts: finder.starts,
    stop,
  })
}

/// The blocks that can be run, as far as `ranges` can tell.
fn blocks_run(func: &Function, ranges: &Ranges) -> HashSet<usize> {
  let mut seen = HashSet::from([0]);
  let mut left = vec![0];
  while let Some(b) = left.pop() {
    for (way, t) in func.blocks[b].term.targets().into_iter().enumerate() {
      let to = t.block.0 as usize;
      if ranges.may_go(b, way) && seen.insert(to) {
        left.push(to);
      }
    }
  }
  seen
}

impl Finder<'_> {
  fn inst(&self, (b, i): (usize, usize)) -> &Inst {
    &self.func.blocks[b].insts[i]
  }

  fn at_least_0(&self, block: usize, v: Var) -> bool {
    let range = self.ranges.at(block, v).range();
    range.is_some_and(|r| r.lo >= 0)
  }

  /// `v` is read by `by`, and is to have the total in it there. `None` if that can't be done.
  fn want(&mut self, by: Use, v: Var) -> Option<()> {
    match self.given.get(&v).copied() {
      Some(Given::Param(b, i)) => {
        if !self.carries.insert((v, None)) {
          return Some(());
        }
        for (from, way) in self.before[b].clone() {
          let arg = self.func.blocks[from].term.targets()[way].args[i];
          self.want(Use::Edge(from, way, i), arg)?;
        }
        Some(())
      }
      Some(Given::Inst(b, i)) => match &self.func.blocks[b].insts[i].op {
        Op::Field(object, field) => {
          let (object, field) = (*object, *field);
          if !self.carries.insert((v, None)) {
            return Some(());
          }
          self.want_field(object, field)
        }
        Op::Arith(ArithOp::Add, x, y) => {
          if self.carries.contains(&(v, None)) {
            return Some(());
          }
          match self.sum((b, i), *x, *y) {
            Some(sum) => {
              self.carries.insert((v, None));
              let (total, call) = (sum.total, sum.call);
              self.sums.push(sum);
              // (Without a call, it's where the sum is that it starts to have the total.)
              let by = call.map(|(b, i)| Use::Call(b, i));
              self.want(by.unwrap_or(Use::Call(b, i)), total)
            }
            None => {
              self.starts.push((by, v));
              Some(())
            }
          }
        }
        _ => {
          self.starts.push((by, v));
          Some(())
        }
      },
      None => {
        self.starts.push((by, v));
        Some(())
      }
    }
  }

  fn want_field(&mut self, object: Var, field: usize) -> Option<()> {
    if !self.carries.insert((object, Some(field))) {
      return Some(());
    }
    match self.given.get(&object).copied()? {
      Given::Param(b, i) => {
        for (from, way) in self.before[b].clone() {
          let arg = self.func.blocks[from].term.targets()[way].args[i];
          self.want_field(arg, field)?;
        }
        Some(())
      }
      Given::Inst(b, i) => match &self.func.blocks[b].insts[i].op {
        Op::MakeObject { fields, .. } => {
          let v = *fields.get(field)?;
          self.want(Use::Field(b, i, field), v)
        }
        _ => None,
      },
    }
  }

  /// `x + y`, at `at`, as an addition to a total that one of them has: one with a call, or one that
  /// might come from a loop.
  fn sum(&self, at: (usize, usize), x: Var, y: Var) -> Option<Sum> {
    let [(from, 0)] = self.before[at.0][..] else {
      return None;
    };
    let block = &self.func.blocks[from];
    let Terminator::Branch { cond, .. } = &block.term else {
      return None;
    };
    let asks = |i: &Inst| {
      i.dest == Some(*cond) && matches!(i.op, Op::ArithOk(ArithOp::Add, a, b) if (a, b) == (x, y))
    };
    let asked = (from, block.insts.iter().position(asks)?);
    let sum = |total, call| Sum {
      at,
      asked,
      total,
      call,
    };
    for (call, total) in [(y, x), (x, y)] {
      let Some((b, i)) = self.defined.get(&call).copied() else {
        continue;
      };
      let its_own = is_call_of(&self.inst((b, i)).op, self.func);
      if its_own
        && call != total
        && self.at_least_0(b, call)
        && !after(self.func, &self.defined, total, b, i)
        && self.reads(call) == 2
      {
        return Some(sum(total, Some((b, i))));
      }
    }
    let from_a_loop = |v: Var| match self.given.get(&v) {
      Some(Given::Param(..)) => true,
      Some(Given::Inst(b, i)) => matches!(self.inst((*b, *i)).op, Op::Field(..)),
      None => false,
    };
    let sums = [(x, y), (y, x)].into_iter();
    let mut sums = sums.filter(|(total, other)| {
      total != other && from_a_loop(*total) && self.at_least_0(asked.0, *other)
    });
    sums.next().map(|(total, _)| sum(total, None))
  }

  /// How many times `v` is read.
  fn reads(&self, v: Var) -> usize {
    let blocks = self.func.blocks.iter();
    let read = blocks.map(|b| {
      let insts = b.insts.iter().flat_map(|i| i.op.operands());
      insts.chain(b.term.operands()).filter(|r| *r == v).count()
    });
    read.sum()
  }

  /// The block that's gone to where a sum doesn't fit, if they all say the same.
  fn only_stop(&self) -> Option<usize> {
    let stops = self.sums.iter().map(|s| {
      let targets = self.func.blocks[s.asked.0].term.targets();
      targets[1].block.0 as usize
    });
    let stops: Vec<usize> = stops.collect();
    let first = *stops.first()?;
    let blocks = &self.func.blocks;
    let same = |s: &usize| says_the_same(&blocks[*s], &blocks[first]);
    stops.iter().all(same).then_some(first)
  }

  /// Whether nothing else that's run acts or stops the program. It may have before a total that's
  /// too much was seen, and now that's seen first.
  fn nothing_else(&self, runs: &HashSet<usize>, stop: usize, effects: &Effects) -> bool {
    runs.iter().all(|b| {
      let block = &self.func.blocks[*b];
      if says_the_same(block, &self.func.blocks[stop]) {
        return true;
      }
      let goes_on = matches!(
        block.term,
        Terminator::Jump(_) | Terminator::Branch { .. } | Terminator::Ret(_)
      );
      let quiet = |i: &Inst| {
        let facts = effects.of_op(&i.op);
        is_call_of(&i.op, self.func) || !(facts.acts || facts.stops)
      };
      goes_on && block.insts.iter().all(quiet)
    })
  }

  /// Whether what has the total is only passed on or added to: anything else would read a number
  /// that's more than it was.
  fn only_added_to(&self) -> bool {
    let carries = |v: Var, field| self.carries.contains(&(v, field));
    let fields_of = |v: Var| {
      let of = self.carries.iter().filter(move |(o, _)| *o == v);
      of.filter_map(|(_, field)| *field)
    };
    let sums: HashMap<(usize, usize), Var> = self
      .sums
      .iter()
      .flat_map(|s| [(s.at, s.total), (s.asked, s.total)])
      .collect();
    let blocks = self.func.blocks.iter().enumerate();
    let mut all = blocks.flat_map(|(b, block)| (0..block.insts.len()).map(move |i| (b, i)));
    let insts = all.all(|at| {
      let inst = self.inst(at);
      let ok = |(n, v): (usize, Var)| {
        let scalar = !carries(v, None)
          || match &inst.op {
            Op::MakeObject { .. } => inst.dest.is_some_and(|d| carries(d, Some(n))),
            _ => sums.get(&at) == Some(&v),
          };
        let object = fields_of(v).all(|f| match &inst.op {
          Op::Field(_, read) => *read != f || inst.dest.is_some_and(|d| carries(d, None)),
          _ => false,
        });
        scalar && object
      };
      inst.op.operands().into_iter().enumerate().all(ok)
    });
    let ends = self.func.blocks.iter().all(|block| {
      let given = block.term.targets().into_iter().all(|t| {
        let params = &self.func.block(t.block).params;
        t.args.iter().zip(params).all(|(a, p)| {
          (!carries(*a, None) || carries(*p, None)) && fields_of(*a).all(|f| carries(*p, Some(f)))
        })
      });
      // (What else it reads is a condition, or a message.)
      given
    });
    insts && ends
  }

  /// Whether whatever's added to a total is in what the function gives. It is if no total from
  /// before that is read after it, and none starts again: what's read then comes from the sum.
  /// `if x { n } else { n + f() }` is fine, and asking `x` after the call isn't.
  fn never_thrown_away(&self) -> bool {
    self.sums.iter().all(|sum| {
      let (from, at) = sum.call.unwrap_or(sum.asked);
      let is_the_sum = |at: (usize, usize)| at == sum.at || at == sum.asked;
      let old = |place: &Place| {
        let (made_in, made_at) = match self.given.get(&place.0) {
          Some(Given::Param(b, _)) => (Some(*b), None),
          Some(Given::Inst(b, i)) => (Some(*b), Some(*i)),
          None => (None, None),
        };
        // (Where it's made again on the way, it's one from after.)
        let later = self.reached(from, made_in);
        let is_old = |(b, i): (usize, usize)| {
          let same_round = b == from && i > at;
          let made_since = made_in == Some(from) && made_at.is_some_and(|m| m > at);
          (later.contains(&b) || (same_round && !made_since)) && !is_the_sum((b, i))
        };
        self.read_at(*place).into_iter().any(is_old)
      };
      let later = self.reached(from, None);
      let starts_again = |(by, _): &(Use, Var)| by.block() == from || later.contains(&by.block());
      !self.carries.iter().any(old) && !self.starts.iter().any(starts_again)
    })
  }

  /// Where a place is read: which instruction of which block, one past them all for its end.
  fn read_at(&self, (v, field): Place) -> Vec<(usize, usize)> {
    let mut all = Vec::new();
    for (b, block) in self.func.blocks.iter().enumerate() {
      for (i, inst) in block.insts.iter().enumerate() {
        let reads = match (&inst.op, field) {
          (Op::Field(object, f), Some(field)) => *object == v && *f == field,
          (op, _) => op.operands().contains(&v),
        };
        if reads {
          all.push((b, i));
        }
      }
      if block.term.operands().contains(&v) {
        all.push((b, block.insts.len()));
      }
    }
    all
  }

  /// The blocks that can be come to from `from`, but not by way of `but`, or it.
  fn reached(&self, from: usize, but: Option<usize>) -> HashSet<usize> {
    let mut seen = HashSet::new();
    let mut left = vec![from];
    while let Some(b) = left.pop() {
      for t in self.func.blocks[b].term.targets() {
        let to = t.block.0 as usize;
        if Some(to) != but && seen.insert(to) {
          left.push(to);
        }
      }
    }
    seen
  }

  fn is_0(&self, v: Var) -> bool {
    let at = self.defined.get(&v);
    at.is_some_and(|at| matches!(self.inst(*at).op, Op::NumConst(Num::Int(0))))
  }

  /// Whether the total can be added to all that starts without: it's nothing to do for a 0, and for
  /// another it's at the end of a block that only goes one way.
  fn starts_can_be_added(&self) -> bool {
    self.starts.iter().all(|(by, v)| {
      let at_the_end = match by {
        Use::Ret(_) => true,
        Use::Edge(b, ..) => matches!(self.func.blocks[*b].term, Terminator::Jump(_)),
        Use::Field(..) | Use::Call(..) => false,
      };
      self.is_0(*v) || (at_the_end && self.at_least_0(by.block(), *v))
    })
  }
}

/// Leaves `func` calling the function this gives, which has the total as its last parameter.
fn rewrite(func: &mut Function, found: Found) -> Function {
  let mut with = func.clone();
  with.name = format!("{}.total", func.name);
  let given = var(&mut with, func.ret);
  with.params.push(given);
  let is_0 = |with: &Function, v: Var| {
    let insts = with.blocks.iter().flat_map(|b| &b.insts);
    let mut of = insts.filter(|i| i.dest == Some(v));
    of.any(|i| matches!(i.op, Op::NumConst(Num::Int(0))))
  };
  let stop = with.blocks[found.stop].clone();

  for sum in &found.sums {
    let Some((b, i)) = sum.call else { continue };
    let start = found.starts.iter().any(|(by, _)| *by == Use::Call(b, i));
    let total = if start { given } else { sum.total };
    let inst = &mut with.blocks[b].insts[i];
    let gives = inst.dest.expect("a sum's operand");
    if let Op::Call { func, args } = &mut inst.op {
      *func = format!("{}.total", func);
      args.push(total);
    }
    with.blocks[sum.asked.0].insts[sum.asked.1].op = Op::Bool(true);
    with.blocks[sum.at.0].insts[sum.at.1].op = Op::SameBits(gives);
  }
  // Where a block now ends, if something was added there.
  let mut ends: HashMap<usize, usize> = HashMap::new();
  for (by, v) in found.starts {
    let now = |b: usize| ends.get(&b).copied().unwrap_or(b);
    let nothing = is_0(&with, v);
    match by {
      Use::Ret(b) | Use::Edge(b, ..) if !nothing => {
        let (sum, end) = add(&mut with, now(b), given, v, &stop);
        ends.insert(b, end);
        let read = match (by, &mut with.blocks[end].term) {
          (Use::Edge(_, way, i), term) => &mut term.targets_mut().swap_remove(way).args[i],
          (_, Terminator::Ret(v)) => v,
          _ => unreachable!("where a function returns"),
        };
        *read = sum;
      }
      Use::Ret(b) => with.blocks[now(b)].term = Terminator::Ret(given),
      Use::Edge(b, way, i) => {
        with.blocks[now(b)].term.targets_mut().swap_remove(way).args[i] = given;
      }
      Use::Field(b, i, field) => {
        if let Op::MakeObject { fields, .. } = &mut with.blocks[b].insts[i].op {
          fields[field] = given;
        }
      }
      // (Done above, with the call.)
      Use::Call(..) => {}
    }
  }

  let (zero, all) = (var(func, func.ret), var(func, func.ret));
  let mut args = func.params.clone();
  args.push(zero);
  let inst = |dest, op| Inst {
    dest: Some(dest),
    op,
    at: None,
  };
  let call = Op::Call {
    func: with.name.clone(),
    args,
  };
  func.blocks = vec![Block {
    params: Vec::new(),
    insts: vec![inst(zero, Op::NumConst(Num::Int(0))), inst(all, call)],
    term: Terminator::Ret(all),
  }];
  with
}

/// Has block `b` work out `x + y` at its end, stopping as `stop` does if that overflows. Gives the sum,
/// and the block that now ends as `b` did.
fn add(func: &mut Function, b: usize, x: Var, y: Var, stop: &Block) -> (Var, usize) {
  let (fits, sum) = (var(func, Kind::Bool), var(func, func.ret));
  let mut stop = stop.clone();
  if let Terminator::Fail(message, _) = &mut stop.term {
    *message = var(func, Kind::Str);
    stop.insts[0].dest = Some(*message);
  }
  let inst = |dest, op| Inst {
    dest: Some(dest),
    op,
    at: None,
  };
  let end = func.blocks.len();
  let to = |i: usize| Target {
    block: BlockId(i as u32),
    args: Vec::new(),
  };
  let block = &mut func.blocks[b];
  let asked = Op::ArithOk(ArithOp::Add, x, y);
  block.insts.push(inst(fits, asked));
  let asks = Terminator::Branch {
    cond: fits,
    then: to(end),
    otherwise: to(end + 1),
  };
  let term = std::mem::replace(&mut block.term, asks);
  func.blocks.push(Block {
    params: Vec::new(),
    insts: vec![inst(sum, Op::Arith(ArithOp::Add, x, y))],
    term,
  });
  func.blocks.push(stop);
  (sum, end)
}
