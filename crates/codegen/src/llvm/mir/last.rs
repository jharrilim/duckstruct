//! What was pushed last, kept beside the array, in place of reading it back:
//!
//! ```text
//! for x in xs |[0]| |sums, i| sums.push(sums[i] + x)
//! ```
//!
//! Each round reads the element that the round before wrote. A processor can't start on a round
//! until it has it, and getting it from memory takes longer than the rest of the round does. LLVM
//! leaves it there, as it can't tell that it's the same place. Here it can be told: `sums` is one
//! longer each round, as `i` is, so `sums[i]` is always the last (see
//! docs/design/last-pushed.md).
//!
//! So where an element that's read is known to be its array's last, and what that is is known
//! wherever the array may come from, that's what is used. A block that's given the array is given
//! its last element too.
//!
//! A function that reads the last element of an array it's given (`last()`) has a version that's
//! given that as well, for calls where it's known.
//!
//! Only for numbers and booleans, which nothing counts. Run before `check_ahead`, whose loops are
//! then those that are left, and before the ownership pass.

use std::collections::{HashMap, HashSet};

use tycheck::typed_hir::Num;

use super::merge::var;
use super::ranges::Range;
use super::{ArithOp, Function, Kind, Op, Program, Var};

/// The functions that read the last element of an array they're given, by name: which parameter
/// that is, and the element's kind.
type Reads = HashMap<String, (usize, Kind)>;

pub(crate) fn keep_last(program: &mut Program) {
  let pushes = |f: &Function| has(f, |op| matches!(op, Op::ArrayPush(..)));
  if !program.functions.iter().any(pushes) && !pushes(&program.main) {
    return;
  }
  let reads = program.functions.iter();
  let reads: Reads = reads
    .filter_map(|f| Some((f.name.clone(), reads_last(f)?)))
    .collect();
  let mut called: HashSet<String> = HashSet::new();
  for f in program.functions.iter_mut().chain([&mut program.main]) {
    if has(f, |op| matches!(op, Op::ArrayPush(..))) {
      keep_last_in(f, &reads, &mut called);
    }
  }
  // Those are called by another version, which is given the element too.
  let versions = program
    .functions
    .iter()
    .filter(|f| called.contains(&f.name));
  let versions: Vec<Function> = versions.map(|f| given_last(f, reads[&f.name])).collect();
  for name in called {
    if let Some(shown) = program.source_names.get(&name).cloned() {
      program.source_names.insert(version_of(&name), shown);
    }
  }
  program.functions.extend(versions);
}

fn has(func: &Function, wanted: fn(&Op) -> bool) -> bool {
  let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
  insts.any(|i| wanted(&i.op))
}

fn version_of(name: &str) -> String {
  format!("{name}.last")
}

/// The first parameter of `func` that it reads the last element of, and that element's kind.
fn reads_last(func: &Function) -> Option<(usize, Kind)> {
  let is_array = |v: &Var| matches!(func.kind(*v), Kind::Array(_));
  if func.coroutine || !func.params.iter().any(is_array) {
    return None;
  }
  let known = Known::of(func);
  let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
  insts.find_map(|inst| {
    let (Op::ArrayGet(xs, i), Some(dest)) = (&inst.op, inst.dest) else {
      return None;
    };
    let at = func.params.iter().position(|p| p == xs)?;
    let kind = func.kind(dest);
    (is_kept(kind) && known.is_last(*xs, *i)).then_some((at, kind))
  })
}

/// `func`, given the last element of its parameter `at` as well.
fn given_last(func: &Function, (at, kind): (usize, Kind)) -> Function {
  let mut func = func.clone();
  func.name = version_of(&func.name);
  let array = func.params[at];
  let known = Known::of(&func);
  let gets = func.blocks.iter().flat_map(|b| &b.insts);
  let reads: Vec<Read> = gets
    .filter_map(|inst| match inst.op {
      Op::ArrayGet(xs, i) if xs == array && known.is_last(xs, i) => Some(Read { xs, i }),
      _ => None,
    })
    .collect();
  let there = known.there(&reads);
  let last = var(&mut func, kind);
  func.params.push(last);
  use_last(&mut func, &reads, &there, &HashMap::from([(array, last)]));
  func
}

/// Whether an element of this kind is worth it, and isn't counted.
fn is_kept(kind: Kind) -> bool {
  kind.is_number() || kind == Kind::Bool
}

/// An element that's read, which is the last of its array.
#[derive(Clone, Copy, PartialEq)]
struct Read {
  xs: Var,
  i: Var,
}

/// Has each of `reads` be what the last element of its array is by `lasts`. They're within it, as
/// it has one, which is what those `there` ask.
fn use_last(
  func: &mut Function,
  reads: &[Read],
  there: &HashSet<(Var, Var)>,
  lasts: &HashMap<Var, Var>,
) {
  for inst in func.blocks.iter_mut().flat_map(|b| &mut b.insts) {
    match inst.op {
      Op::ArrayGet(xs, i) if reads.contains(&Read { xs, i }) => {
        inst.op = Op::SameBits(lasts[&xs]);
      }
      Op::IntWithin(i, length) if there.contains(&(i, length)) => inst.op = Op::Bool(true),
      _ => {}
    }
  }
}

/// An integer, as so many more than something that isn't known.
#[derive(Clone, Copy, PartialEq, Debug)]
struct Sum {
  of: Of,
  more: i64,
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Of {
  /// (So it's just the number.)
  Nothing,
  Number(Var),
  /// The length of an array.
  Length(Var),
}

impl Sum {
  fn add(self, more: i64) -> Option<Sum> {
    let more = self.more.checked_add(more)?;
    Some(Sum { more, ..self })
  }

  /// How much more it is than `other`, if they're of the same thing.
  fn less(self, other: Sum) -> Option<i64> {
    let same = self.of == other.of;
    same.then(|| self.more.checked_sub(other.more)).flatten()
  }
}

/// Where what a block is given comes from: each block that goes there, and which of its ways out
/// that is.
type Ways = Vec<(usize, usize)>;

struct Known<'f> {
  func: &'f Function,
  ops: HashMap<Var, &'f Op>,
  /// The block each of these is given to, and its place among what that is given.
  given: HashMap<Var, (usize, usize)>,
  ways: Vec<Ways>,
  /// The blocks that are come back to.
  heads: HashSet<usize>,
  /// What each integer is, and each array's length, where that's more than itself.
  sums: HashMap<Var, Sum>,
}

impl<'f> Known<'f> {
  fn of(func: &'f Function) -> Known<'f> {
    let order = func.reverse_postorder();
    let mut place = vec![usize::MAX; func.blocks.len()];
    for (i, b) in order.iter().enumerate() {
      place[b.0 as usize] = i;
    }
    let mut known = Known {
      func,
      ops: HashMap::new(),
      given: HashMap::new(),
      ways: vec![Vec::new(); func.blocks.len()],
      heads: HashSet::new(),
      sums: HashMap::new(),
    };
    for b in order.iter().map(|b| b.0 as usize) {
      let block = &func.blocks[b];
      for inst in &block.insts {
        known.ops.extend(inst.dest.map(|d| (d, &inst.op)));
      }
      let params = block.params.iter().enumerate();
      known.given.extend(params.map(|(i, p)| (*p, (b, i))));
      for (way, t) in block.term.targets().iter().enumerate() {
        let to = t.block.0 as usize;
        known.ways[to].push((b, way));
        if place[to] <= place[b] {
          known.heads.insert(to);
        }
      }
    }
    // (Each after what it's made of, but for what a loop's first block is given.)
    for b in order {
      let block = func.block(b);
      let given = block.params.iter().map(|p| (*p, known.same(*p)));
      let given: Vec<_> = given.collect();
      known.learn(given);
      for inst in &block.insts {
        let Some(dest) = inst.dest else { continue };
        let sum = match func.kind(dest) {
          Kind::Array(_) => known.length_of(&inst.op),
          _ if known.is_int(dest) => known.number_of(dest, &inst.op),
          _ => None,
        };
        known.learn([(dest, sum)]);
      }
    }
    known
  }

  fn learn(&mut self, sums: impl IntoIterator<Item = (Var, Option<Sum>)>) {
    let sums = sums.into_iter();
    self
      .sums
      .extend(sums.filter_map(|(v, sum)| Some((v, sum?))));
  }

  /// What `v`, which a block is given, may be: one for each way there.
  fn from(&self, v: Var) -> Option<(usize, Vec<Var>)> {
    let (block, at) = *self.given.get(&v)?;
    let arg = |(b, way): &(usize, usize)| self.func.blocks[*b].term.targets()[*way].args[at];
    Some((block, self.ways[block].iter().map(arg).collect()))
  }

  /// What a block is given is, if it's the same whichever way that's come to. (In a loop's first
  /// block it's another each round.)
  fn same(&self, v: Var) -> Option<Sum> {
    let (block, from) = self.from(v)?;
    if self.heads.contains(&block) {
      return None;
    }
    let what = |v: Var| match self.func.kind(v) {
      Kind::Array(_) => Some(self.length(v)),
      _ if self.is_int(v) => Some(self.number(v)),
      _ => None,
    };
    let (first, others) = from.split_first()?;
    let first = what(*first)?;
    others
      .iter()
      .all(|o| what(*o) == Some(first))
      .then_some(first)
  }

  fn number(&self, v: Var) -> Sum {
    let itself = Sum {
      of: Of::Number(v),
      more: 0,
    };
    self.sums.get(&v).copied().unwrap_or(itself)
  }

  fn length(&self, xs: Var) -> Sum {
    let itself = Sum {
      of: Of::Length(xs),
      more: 0,
    };
    self.sums.get(&xs).copied().unwrap_or(itself)
  }

  /// What the integer `op` gives is, by those it's made of.
  fn number_of(&self, dest: Var, op: &Op) -> Option<Sum> {
    let just = |more| Sum {
      of: Of::Nothing,
      more,
    };
    match op {
      Op::Int(n) => Some(just(*n)),
      Op::NumConst(Num::Int(n)) => i64::try_from(*n).ok().map(just),
      Op::ArrayLen(xs) => Some(self.length(*xs)),
      Op::SameBits(x) if self.is_int(*x) => Some(self.number(*x)),
      // (`Arith` is only worked out where it doesn't overflow.)
      Op::IntAdd(a, b) | Op::Arith(ArithOp::Add, a, b) => {
        let (a, b) = (self.number(*a), self.number(*b));
        match (a.of, b.of) {
          (_, Of::Nothing) => a.add(b.more),
          (Of::Nothing, _) => b.add(a.more),
          _ => None,
        }
      }
      Op::IntSub(a, b) | Op::Arith(ArithOp::Sub, a, b) => {
        let (a, b) = (self.number(*a), self.number(*b));
        let less = || a.add(b.more.checked_neg()?);
        (b.of == Of::Nothing).then(less).flatten()
      }
      Op::Convert(x) if self.is_int(*x) && self.keeps(*x, dest) => Some(self.number(*x)),
      _ => None,
    }
  }

  /// Whether it's an integer that a length fits in.
  fn is_int(&self, v: Var) -> bool {
    match self.func.kind(v) {
      Kind::Int => true,
      Kind::Num(t) => t.is_int() && t.bits() >= 32,
      _ => false,
    }
  }

  /// Whether `from` is the same number once converted to be `to`, whichever it is.
  fn keeps(&self, from: Var, to: Var) -> bool {
    let range = |v| Range::of_kind(self.func.kind(v));
    match self.func.kind(from) {
      // An array's length or a loop's count, as a number of the program's. (32 bits hold either:
      // with more elements than that, `length()` itself wouldn't be right.)
      Kind::Int => true,
      _ => match (range(from), range(to)) {
        (Some(from), Some(to)) => from.within(to),
        _ => false,
      },
    }
  }

  /// The length of the array `op` gives.
  fn length_of(&self, op: &Op) -> Option<Sum> {
    match op {
      Op::MakeArray { elems, .. } => Some(Sum {
        of: Of::Nothing,
        more: elems.len() as i64,
      }),
      Op::ArrayPush(before, _) => self.length(*before).add(1),
      Op::ArraySet(before, ..) => Some(self.length(*before)),
      _ => None,
    }
  }

  /// Whether `i` is where the last element of `xs` is, if that has any.
  fn is_last(&self, xs: Var, i: Var) -> bool {
    let (length, at) = (self.length(xs), self.number(i));
    if let Some(more) = length.less(at) {
      return more == 1;
    }
    let (Of::Length(array), Of::Number(count)) = (length.of, at.of) else {
      return false;
    };
    let more = self.longer(array, count);
    let more = more.and_then(|m| m.checked_add(length.more)?.checked_sub(at.more));
    more == Some(1)
  }

  /// How much longer `array` is than `count`, two things a loop's first block is given, if that's
  /// the same in every round: it is ahead of the loop, and each round adds as much to both.
  fn longer(&self, array: Var, count: Var) -> Option<i64> {
    let ((block, arrays), (other, counts)) = (self.from(array)?, self.from(count)?);
    if block != other || arrays.is_empty() {
      return None;
    }
    let mut longer = None;
    for (xs, n) in arrays.into_iter().zip(counts) {
      let (length, n) = (self.length(xs), self.number(n));
      if (length.of, n.of) == (Of::Length(array), Of::Number(count)) {
        if length.more != n.more {
          return None;
        }
        continue;
      }
      let by = length.less(n)?;
      if *longer.get_or_insert(by) != by {
        return None;
      }
    }
    longer
  }

  /// The last element of `xs`, where it's made.
  fn last(&self, xs: Var) -> Option<Var> {
    match self.ops.get(&xs)? {
      Op::MakeArray { elems, .. } => elems.last().copied(),
      Op::ArrayPush(_, x) => Some(*x),
      Op::ArraySet(before, i, x) if self.is_last(*before, *i) => Some(*x),
      _ => None,
    }
  }

  /// The questions of whether what's read is within its array: of an index, and a length.
  fn there(&self, reads: &[Read]) -> HashSet<(Var, Var)> {
    let insts = self.func.blocks.iter().flat_map(|b| &b.insts);
    let asked = insts.filter_map(|inst| match inst.op {
      Op::IntWithin(i, length) => Some((i, length)),
      _ => None,
    });
    asked
      .filter(|(i, length)| match self.ops.get(length) {
        Some(Op::ArrayLen(xs)) => reads.contains(&Read { xs: *xs, i: *i }),
        _ => false,
      })
      .collect()
  }

  /// What blocks are given that `xs` may come from, itself first, if the last element of each
  /// array that's made for them is known, and is a `kind`.
  fn arrays(&self, xs: Var, kind: Kind) -> Option<Vec<Var>> {
    let mut found = Vec::new();
    let mut seen = HashSet::new();
    let mut left = vec![xs];
    while let Some(xs) = left.pop() {
      if !seen.insert(xs) {
        continue;
      }
      if let Some(last) = self.last(xs) {
        if self.func.kind(last) != kind {
          return None;
        }
        continue;
      }
      let (_, from) = self.from(xs)?;
      found.push(xs);
      left.extend(from);
    }
    Some(found)
  }
}

fn keep_last_in(func: &mut Function, functions: &Reads, called: &mut HashSet<String>) {
  func.drop_unreachable();
  let known = Known::of(func);
  let mut reads: Vec<Read> = Vec::new();
  // The arrays given to a function that reads the last element, by what it gives.
  let mut calls: HashMap<Var, Var> = HashMap::new();
  // The arrays that blocks are given and are to be given the last element of.
  let mut arrays: Vec<(Var, Kind)> = Vec::new();
  let mut kept: HashSet<Var> = HashSet::new();
  for inst in func.blocks.iter().flat_map(|b| &b.insts) {
    let Some(dest) = inst.dest else { continue };
    let (xs, kind) = match &inst.op {
      Op::ArrayGet(xs, i) if is_kept(func.kind(dest)) && known.is_last(*xs, *i) => {
        (*xs, func.kind(dest))
      }
      Op::Call { func: name, args } => match functions.get(name) {
        Some((at, kind)) => (args[*at], *kind),
        None => continue,
      },
      _ => continue,
    };
    let Some(from) = known.arrays(xs, kind) else {
      continue;
    };
    match &inst.op {
      Op::ArrayGet(_, i) => reads.push(Read { xs, i: *i }),
      _ => {
        calls.insert(dest, xs);
      }
    }
    for xs in from {
      if kept.insert(xs) {
        arrays.push((xs, kind));
      }
    }
  }
  if reads.is_empty() && calls.is_empty() {
    return;
  }
  let there = known.there(&reads);
  // What the last element of each array is.
  let made = known.ops.keys();
  let mut lasts: HashMap<Var, Var> = made
    .filter_map(|xs| Some((*xs, known.last(*xs)?)))
    .collect();
  let given: Vec<(Var, Kind, usize, usize, Ways)> = arrays
    .into_iter()
    .map(|(xs, kind)| {
      let (block, at) = known.given[&xs];
      (xs, kind, block, at, known.ways[block].clone())
    })
    .collect();
  for (xs, kind, ..) in &given {
    lasts.insert(*xs, var(func, *kind));
  }
  for (xs, _, block, at, ways) in given {
    func.blocks[block].params.push(lasts[&xs]);
    for (b, way) in ways {
      let mut targets = func.blocks[b].term.targets_mut();
      let args = &mut targets[way].args;
      args.push(lasts[&args[at]]);
    }
  }
  use_last(func, &reads, &there, &lasts);
  for inst in func.blocks.iter_mut().flat_map(|b| &mut b.insts) {
    let Some(xs) = inst.dest.and_then(|d| calls.get(&d)) else {
      continue;
    };
    if let Op::Call { func: name, args } = &mut inst.op {
      args.push(lasts[xs]);
      let version = version_of(name);
      called.insert(std::mem::replace(name, version));
    }
  }
}
