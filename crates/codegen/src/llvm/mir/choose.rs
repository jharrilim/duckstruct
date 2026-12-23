//! An `if` on whether a number is even or odd, with no branch:
//!
//! ```text
//! if n % 2 == 0 { n / 2 } else { 3 * n + 1 }
//! ```
//!
//! Which way that goes is as good as a coin toss for most numbers, so a processor guesses it
//! wrong half the time, and a wrong guess takes longer than either arm does. LLVM would work out
//! both and choose one, but an overflow check in an arm stops the program, so it can't. Here
//! both are worked out with nothing stopping. If nothing overflowed in either, one is chosen. If
//! something did, the `if` runs as it was, which does the right thing whichever arm it was in
//! (see docs/design/cheaper-checks.md).
//!
//! Where a processor can guess, a branch is quicker. So it's only for those conditions, and only
//! of a value that a loop works out from what it was the round before, as `n` above is. Numbers
//! in an array may well be all even, or all odd.
//!
//! Run after the passes that look for loops, and before the ownership pass.

use std::collections::{HashMap, HashSet};

use tycheck::typed_hir::Num;

use super::effects::Loops;
use super::merge::var;
use super::{ArithOp, Block, BlockId, CmpOp, Function, Inst, Kind, Op, Program};
use super::{Target, Terminator, Var};

/// The most instructions of an arm that's worked out whether it's wanted or not.
const MOST_WORKED_OUT: usize = 8;

pub(crate) fn choose_arms(program: &mut Program) {
  for f in &mut program.functions {
    choose_in(f);
  }
  choose_in(&mut program.main);
}

fn choose_in(func: &mut Function) {
  let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
  if !insts.any(|i| matches!(i.op, Op::ArithOk(..))) {
    return;
  }
  let mut made = HashMap::new();
  for inst in func.blocks.iter().flat_map(|b| &b.insts) {
    if let Some(d) = inst.dest {
      made.insert(d, inst.op.clone());
    }
  }
  // (Each adds blocks, but changes none that another goes through, as those end in checks.)
  let running = Running::of(func, &made);
  let blocks = func.reverse_postorder().into_iter().map(|b| b.0 as usize);
  let found: Vec<(usize, Arms)> = blocks
    .filter_map(|b| Some((b, find(func, b, &made, &running)?)))
    .collect();
  for (b, arms) in found {
    rewrite(func, b, arms);
  }
}

/// The ways through each arm of an `if`: where it goes, block by block, up to where they meet.
struct Arms {
  cond: Var,
  then: Vec<Target>,
  otherwise: Vec<Target>,
  /// What's halved in the arm that's only wanted if it's even: a shift does that, and is quicker
  /// than a division, which rounds what's below 0 up.
  halved: Vec<Var>,
}

fn find(func: &Function, b: usize, made: &HashMap<Var, Op>, running: &Running) -> Option<Arms> {
  let Terminator::Branch {
    cond,
    then,
    otherwise,
  } = &func.blocks[b].term
  else {
    return None;
  };
  let (of, if_even) = parity(func, *cond, made)?;
  if !running.has(of, b) {
    return None;
  }
  let mut then = way(func, then, made);
  let mut otherwise = way(func, otherwise, made);
  let meet = |t: &Target| otherwise.iter().position(|o| o.block == t.block);
  let (i, j) = then
    .iter()
    .enumerate()
    .find_map(|(i, t)| Some((i, meet(t)?)))?;
  then.truncate(i + 1);
  otherwise.truncate(j + 1);

  let (x, y) = (&then[i], &otherwise[j]);
  let insts = |way: &[Target]| -> Vec<Op> {
    let blocks = way[..way.len() - 1].iter();
    let insts = blocks.flat_map(|t| &func.block(t.block).insts);
    insts.map(|i| i.op.clone()).collect()
  };
  let (in_then, in_otherwise) = (insts(&then), insts(&otherwise));
  let work = |ops: &[Op]| ops.iter().filter(|o| is_work(o)).count();
  if work(&in_then).max(work(&in_otherwise)) > MOST_WORKED_OUT {
    return None;
  }
  // (With no check, LLVM does this by itself.)
  let checks = |ops: &[Op]| ops.iter().any(|o| matches!(o, Op::ArithOk(..)));
  if !checks(&in_then) && !checks(&in_otherwise) {
    return None;
  }
  let to_choose = x.args.iter().zip(&y.args).all(|(a, b)| {
    let plain = |v: Var| is_plain(func.kind(v));
    let fields = |v: &Var| match made.get(v) {
      Some(Op::MakeObject { fields, .. }) => fields.iter().all(|f| plain(*f)),
      _ => false,
    };
    a == b || plain(*a) || fields(a) || fields(b)
  });
  let even = match if_even {
    Some(true) => &then[..i],
    Some(false) => &otherwise[..j],
    None => &[],
  };
  let halved = even.iter().flat_map(|t| &func.block(t.block).insts);
  let halved = halved.filter(|i| match &i.op {
    Op::Arith(ArithOp::Div, x, by) => constant(*by, made) == Some(2) && is_same(*x, of, made),
    _ => false,
  });
  let halved = halved.filter_map(|i| i.dest).collect();
  to_choose.then_some(Arms {
    cond: *cond,
    then,
    otherwise,
    halved,
  })
}

fn is_plain(kind: Kind) -> bool {
  kind.is_number() || kind == Kind::Bool
}

/// The number that `cond` is true of if it's even, or if it's odd: `x % 2` or `x & 1`, compared
/// with 0 or 1. With whether it's surely even where `cond` is true, or where it's false, if it is
/// in either.
fn parity(func: &Function, cond: Var, made: &HashMap<Var, Op>) -> Option<(Var, Option<bool>)> {
  let Some(Op::Compare(op @ (CmpOp::Eq | CmpOp::Ne), a, b)) = made.get(&cond) else {
    return None;
  };
  let (left, with) = match (constant(*a, made), constant(*b, made)) {
    (_, Some(n @ (0 | 1))) => (a, n),
    (Some(n @ (0 | 1)), _) => (b, n),
    _ => return None,
  };
  let (of, by_bit) = match made.get(left)? {
    Op::Arith(ArithOp::Rem, x, by) if constant(*by, made) == Some(2) => (*x, false),
    Op::Arith(ArithOp::And, x, by) if constant(*by, made) == Some(1) => (*x, true),
    Op::Arith(ArithOp::And, by, x) if constant(*by, made) == Some(1) => (*x, true),
    _ => return None,
  };
  // (`-1 % 2` is -1, so one that isn't 1 may be odd.)
  let unsigned = matches!(func.kind(of), Kind::Num(t) if !t.is_signed());
  let says = with == 0 || by_bit || unsigned;
  let even = (*op == CmpOp::Eq) == (with == 0);
  Some((of, says.then_some(even)))
}

/// A value, or one that's in it, by the way there through objects: the last step first.
type Part = (Var, Vec<usize>);

/// What loops work out from what it was the round before.
struct Running<'f> {
  made: &'f HashMap<Var, Op>,
  loops: Loops,
  /// The block that each parameter is of, with its place.
  params: HashMap<Var, (usize, usize)>,
  /// What each block is given, with the block it's from.
  given: HashMap<usize, Vec<(usize, &'f [Var])>>,
}

impl<'f> Running<'f> {
  fn of(func: &'f Function, made: &'f HashMap<Var, Op>) -> Running<'f> {
    let mut params = HashMap::new();
    let mut given: HashMap<usize, Vec<(usize, &[Var])>> = HashMap::new();
    for (b, block) in func.blocks.iter().enumerate() {
      params.extend(block.params.iter().enumerate().map(|(i, p)| (*p, (b, i))));
      for to in block.term.targets() {
        let to_it = given.entry(to.block.0 as usize).or_default();
        to_it.push((b, &to.args));
      }
    }
    Running {
      made,
      loops: Loops::of(func),
      params,
      given,
    }
  }

  /// Whether `v`, in block `b`, is one of those, of the innermost loop that `b` is in.
  ///
  /// One that only a constant is added to isn't: that's even every other time, or always, which
  /// is easily guessed.
  fn has(&self, v: Var, b: usize) -> bool {
    let (v, path) = self.source((v, Vec::new()));
    let Some((head, i)) = self.params.get(&v) else {
      return false;
    };
    let Some((_, blocks)) = self.loops.around(b).filter(|(h, _)| h == head) else {
      return false;
    };
    let start = (v, path);
    let mut seen = HashSet::new();
    // Each with whether it's been changed on the way, by more than a constant that's added.
    let from_last = self.given[head].iter().filter(|(b, _)| blocks.contains(b));
    let mut next: Vec<(Part, bool)> = from_last
      .map(|(_, args)| ((args[*i], start.1.clone()), false))
      .collect();
    while let Some((part, changed)) = next.pop() {
      let part = self.source(part);
      if part == start {
        if changed {
          return true;
        }
        continue;
      }
      if !seen.insert((part.clone(), changed)) {
        continue;
      }
      let (v, path) = part;
      if let Some((b, i)) = self.params.get(&v) {
        // (What it's given from outside of the loop isn't from the last round.)
        if blocks.contains(b) && b != head {
          let given = self.given[b].iter();
          next.extend(given.map(|(_, args)| ((args[*i], path.clone()), changed)));
        }
        continue;
      }
      match self.made.get(&v) {
        Some(Op::Arith(op, x, y)) => {
          let adds = matches!(op, ArithOp::Add | ArithOp::Sub);
          let by_constant = [x, y].iter().any(|v| constant(**v, self.made).is_some());
          let changed = changed || !(adds && by_constant);
          next.extend([*x, *y].map(|v| ((v, Vec::new()), changed)));
        }
        Some(Op::Choose(_, x, y)) => {
          next.extend([*x, *y].map(|v| ((v, path.clone()), changed)));
        }
        _ => {}
      }
    }
    false
  }

  /// Where it's from, through objects and conversions.
  fn source(&self, (mut v, mut path): Part) -> Part {
    loop {
      match self.made.get(&v) {
        Some(Op::Convert(of)) => v = *of,
        Some(Op::Field(of, i)) => {
          path.push(*i);
          v = *of;
        }
        Some(Op::MakeObject { fields, .. }) if !path.is_empty() => {
          let i = path.pop().expect("it isn't empty");
          v = fields[i];
        }
        _ => return (v, path),
      }
    }
  }
}

/// Whether two are the same value, by what they're made from.
fn is_same(a: Var, b: Var, made: &HashMap<Var, Op>) -> bool {
  match (made.get(&a), made.get(&b)) {
    _ if a == b => true,
    (Some(Op::Field(x, i)), Some(Op::Field(y, j))) => i == j && is_same(*x, *y, made),
    _ => false,
  }
}

fn constant(v: Var, made: &HashMap<Var, Op>) -> Option<i128> {
  match made.get(&v) {
    Some(Op::NumConst(Num::Int(n))) => Some(*n),
    _ => None,
  }
}

/// Where control goes from `to`, for as long as all it goes through can be worked out with
/// nothing stopping: straight on, or on from an overflow check that holds.
fn way(func: &Function, to: &Target, made: &HashMap<Var, Op>) -> Vec<Target> {
  let mut way = vec![to.clone()];
  loop {
    let block = func.block(way.last().expect("the first").block);
    if !block.insts.iter().all(|i| can_work_out(func, i, made)) {
      return way;
    }
    let next = match &block.term {
      Terminator::Jump(to) => to,
      Terminator::Branch {
        cond,
        then,
        otherwise,
      } if matches!(made.get(cond), Some(Op::ArithOk(..)))
        && block.insts.iter().any(|i| i.dest == Some(*cond))
        && matches!(func.block(otherwise.block).term, Terminator::Fail(..)) =>
      {
        then
      }
      _ => return way,
    };
    if way.iter().any(|t| t.block == next.block) {
      return way;
    }
    way.push(next.clone());
  }
}

/// Whether it does nothing but make a value, quickly, whatever it's given.
fn can_work_out(func: &Function, inst: &Inst, made: &HashMap<Var, Op>) -> bool {
  match &inst.op {
    Op::Arith(ArithOp::Div | ArithOp::Rem, a, by) => {
      let known = constant(*by, made).is_some_and(|n| n != 0 && n != -1);
      known && func.kind(*a).is_integer()
    }
    Op::Arith(ArithOp::Shl | ArithOp::Shr, a, by) => match func.kind(*a) {
      Kind::Num(t) => constant(*by, made).is_some_and(|n| (0..i128::from(t.bits())).contains(&n)),
      _ => false,
    },
    Op::ArithOk(op, ..) => matches!(op, ArithOp::Add | ArithOp::Sub | ArithOp::Mul),
    Op::MakeObject { fields, .. } => fields.iter().all(|f| is_plain(func.kind(*f))),
    Op::Compare(_, a, _) => is_plain(func.kind(*a)),
    Op::Convert(_) => inst.dest.is_some_and(|d| func.kind(d).is_number()),
    // (Not an object, which may have something counted in it.)
    Op::LoadGlobal(_) => inst.dest.is_some_and(|d| is_plain(func.kind(d))),
    op => matches!(
      op,
      Op::DebugBind(..)
        | Op::Number(_)
        | Op::NumConst(_)
        | Op::Bool(_)
        | Op::Arith(..)
        | Op::Neg(_)
        | Op::Not(_)
        | Op::Field(..)
    ),
  }
}

/// Whether it's an instruction that takes the processor any time. (A check is part of the
/// arithmetic it's for.)
fn is_work(op: &Op) -> bool {
  !matches!(
    op,
    Op::DebugBind(..)
      | Op::Number(_)
      | Op::NumConst(_)
      | Op::Bool(_)
      | Op::ArithOk(..)
      | Op::Field(..)
      | Op::MakeObject { .. }
  )
}

/// Works out both arms where the `if` is, and goes to it only if something in one doesn't fit.
fn rewrite(func: &mut Function, b: usize, arms: Arms) {
  let mut insts = Vec::new();
  let mut fits = Vec::new();
  let mut objects = HashMap::new();
  let mut work_out = |func: &mut Function, way: &[Target]| -> Vec<Var> {
    let mut new: HashMap<Var, Var> = HashMap::new();
    let now = |new: &HashMap<Var, Var>, v: Var| new.get(&v).copied().unwrap_or(v);
    let (last, before) = way.split_last().expect("where they meet");
    for to in before {
      let block = func.block(to.block).clone();
      for (p, a) in block.params.iter().zip(&to.args) {
        let a = now(&new, *a);
        new.insert(*p, a);
      }
      for mut inst in block.insts {
        let Some(dest) = inst.dest else { continue };
        for v in inst.op.operands_mut() {
          *v = now(&new, *v);
        }
        let made = var(func, func.kind(dest));
        new.insert(dest, made);
        inst.dest = Some(made);
        match &inst.op {
          Op::ArithOk(..) => fits.push(made),
          Op::MakeObject { shape, fields } => {
            objects.insert(made, (*shape, fields.clone()));
          }
          _ => {}
        }
        if arms.halved.contains(&dest) {
          let Op::Arith(_, x, by) = &mut inst.op else {
            unreachable!("found as a division");
          };
          let (x, kind) = (*x, func.kind(*by));
          let one = var(func, kind);
          insts.push(Inst {
            dest: Some(one),
            op: Op::NumConst(Num::Int(1)),
            at: None,
          });
          inst.op = Op::Arith(ArithOp::Shr, x, one);
        }
        insts.push(inst);
      }
    }
    last.args.iter().map(|a| now(&new, *a)).collect()
  };
  let then = work_out(func, &arms.then);
  let otherwise = work_out(func, &arms.otherwise);

  let add = |func: &mut Function, insts: &mut Vec<Inst>, kind: Kind, op: Op| {
    let dest = var(func, kind);
    insts.push(Inst {
      dest: Some(dest),
      op,
      at: None,
    });
    dest
  };
  // (Both, which is the second if the first is so.)
  let mut all = fits[0];
  for fit in &fits[1..] {
    all = add(func, &mut insts, Kind::Bool, Op::Choose(all, *fit, all));
  }

  let mut choosing = Vec::new();
  let mut chosen = Vec::new();
  for (x, y) in then.into_iter().zip(otherwise) {
    if x == y {
      chosen.push(x);
      continue;
    }
    let kind = func.kind(x);
    let object = objects.get(&x).or(objects.get(&y)).cloned();
    let Some((shape, like)) = object else {
      let op = Op::Choose(arms.cond, x, y);
      chosen.push(add(func, &mut choosing, kind, op));
      continue;
    };
    // Each field by itself, as LLVM keeps an object that's chosen whole.
    let mut fields = Vec::new();
    for (i, field) in like.iter().enumerate() {
      let kind = func.kind(*field);
      let mut of = |func: &mut Function, v: Var| match objects.get(&v) {
        Some((_, fields)) => fields[i],
        None => add(func, &mut choosing, kind, Op::Field(v, i)),
      };
      let (x, y) = (of(func, x), of(func, y));
      fields.push(match x == y {
        true => x,
        false => add(func, &mut choosing, kind, Op::Choose(arms.cond, x, y)),
      });
    }
    let whole = Op::MakeObject { shape, fields };
    chosen.push(add(func, &mut choosing, kind, whole));
  }

  let meet = arms.then.last().expect("where they meet").block;
  let quick = BlockId(func.blocks.len() as u32);
  let to = |block| Target {
    block,
    args: Vec::new(),
  };
  let branch = Terminator::Branch {
    cond: all,
    then: to(quick),
    otherwise: to(BlockId(quick.0 + 1)),
  };
  func.blocks.push(Block {
    params: Vec::new(),
    insts: choosing,
    term: Terminator::Jump(Target {
      block: meet,
      args: chosen,
    }),
  });
  let as_it_was = std::mem::replace(&mut func.blocks[b].term, branch);
  func.blocks.push(Block {
    params: Vec::new(),
    insts: Vec::new(),
    term: as_it_was,
  });
  func.blocks[b].insts.extend(insts);
}
