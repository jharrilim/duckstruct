//! Which values a function is given by pointer, and which of those its callers can point to where they
//! are already (see docs/design/large-values.md).
//!
//! An object or a union is a struct at the LLVM level, and is passed as its fields: each in a
//! register, or past the first six, copied to the stack for each call. So one of more than a few is
//! passed by a pointer, which a function reads what it uses of it through.
//!
//! Nothing changes a value while something holds it (an update in place needs its only reference). So a caller
//! can point into an array, a box or what it was given itself, if that's sure to be held until the call
//! returns. It is if:
//!
//! - it's *lent* (see `ownership`): something else holds it for as long as the caller runs. Or
//! - it's still used after the call, if only to be dropped: the caller holds it until then. Or
//! - it was read out of something that is.
//!
//! What isn't is copied to the caller's stack, which is what passing it as its fields did.
//!
//! But for one thing: a call that's the last thing a function does takes the function's place on the
//! stack, so that functions that call each other like that can do so forever. Something copied for the call
//! would be in the place it takes. So what would be copied for such a call is passed as its fields.
//!
//! Runs last, once the `dup`s and `drop`s are written, as those say until when a thing is held.

use std::collections::{HashMap, HashSet};

use super::{Block, Function, Kind, Op, Program, Terminator, ThreadOp, Var};

/// What's passed by pointer in a program.
#[derive(Default)]
pub(crate) struct ByPointer {
  /// For each function given something by pointer, by LLVM name: which of its parameters are.
  params: HashMap<String, Vec<bool>>,
  /// For each function, by LLVM name, the arguments of its calls that can be pointed to where they are: the
  /// variable a call gives, and which argument.
  in_place: HashMap<String, HashSet<(Var, usize)>>,
}

impl ByPointer {
  /// `is_large` says which kinds of value are passed by pointer, and `is_wide` which hold a vector that functions for
  /// wider processors have in other registers.
  pub(crate) fn of(
    program: &Program,
    is_large: impl Fn(Kind) -> bool,
    is_wide: impl Fn(Kind) -> bool,
  ) -> ByPointer {
    let every = || program.functions.iter().chain([&program.main]);
    // Those C calls, or that go by their address, are called as what they're declared to be.
    let mut fixed: HashSet<&str> = HashSet::new();
    for i in every().flat_map(|f| &f.blocks).flat_map(|b| &b.insts) {
      if let Op::CallbackAddress(name) | Op::Thread(ThreadOp::Start(name, _), _) = &i.op {
        fixed.insert(name);
      }
    }
    fixed.extend(program.c_functions.keys().map(String::as_str));
    fixed.extend(program.exported.iter().map(String::as_str));
    let mut params = HashMap::new();
    for f in &program.functions {
      // A coroutine goes on after its caller has, so it keeps its parameters itself.
      if f.coroutine || fixed.contains(f.name.as_str()) {
        continue;
      }
      let large: Vec<bool> = f.params.iter().map(|p| is_large(f.kind(*p))).collect();
      if large.contains(&true) {
        params.insert(f.name.clone(), large);
      }
    }
    let mut found = ByPointer {
      params,
      in_place: HashMap::new(),
    };
    // Where a function has versions for those, each would look for such a vector where its own kind does, and only in
    // memory is it in one place for all. So it's always that, though a function in the way of a last call then is one.
    let mut wide = program.functions.iter().filter_map(|f| f.wide);
    let has_versions = wide.any(|w| w.bits() > crate::llvm::vectors::IN_ANY_REGISTER);
    let kept = program.functions.iter().filter(|_| has_versions);
    let kept = kept.filter(|f| f.params.iter().any(|p| is_wide(f.kind(*p))));
    let kept: HashSet<&str> = kept.map(|f| f.name.as_str()).collect();
    let none = HashSet::new();
    // (What a function is given as its fields isn't somewhere that it can point to in turn.)
    while !found.params.is_empty() {
      found.in_place = every()
        .map(|f| {
          let lent = program.lent.get(&f.name).unwrap_or(&none);
          (f.name.clone(), found.in_place_in(f, lent))
        })
        .collect();
      let mut in_the_way = found.in_the_way(&program.functions);
      in_the_way.retain(|name| !kept.contains(name.as_str()));
      if in_the_way.is_empty() {
        break;
      }
      found.params.retain(|name, _| !in_the_way.contains(name));
    }
    found
  }

  /// Whether the function called `name` is given its parameter `i` by pointer.
  pub(crate) fn param(&self, name: &str, i: usize) -> bool {
    let large = self.params.get(name);
    large.is_some_and(|large| large.get(i) == Some(&true))
  }

  /// Whether the argument `i` of the call in the function called `name` that gives `dest` can be pointed to
  /// where it is.
  pub(crate) fn in_place(&self, name: &str, dest: Option<Var>, i: usize) -> bool {
    let (Some(calls), Some(dest)) = (self.in_place.get(name), dest) else {
      return false;
    };
    calls.contains(&(dest, i))
  }

  /// The functions that a call would copy something for, that's the last thing a function does which they
  /// can come to call in turn.
  fn in_the_way(&self, functions: &[Function]) -> HashSet<String> {
    let mut last_calls: Vec<(&str, &str)> = Vec::new();
    for f in functions {
      for (dest, callee, args) in f.blocks.iter().filter_map(|b| last_call(f, b)) {
        let copied = |i| self.param(callee, i) && !self.in_place(&f.name, Some(dest), i);
        if (0..args).any(copied) {
          last_calls.push((&f.name, callee));
        }
      }
    }
    if last_calls.is_empty() {
      return HashSet::new();
    }
    let calls: HashMap<&str, HashSet<&str>> = functions
      .iter()
      .map(|f| {
        let insts = f.blocks.iter().flat_map(|b| &b.insts);
        let called = insts.filter_map(|i| match &i.op {
          Op::Call { func, .. } => Some(func.as_str()),
          _ => None,
        });
        (f.name.as_str(), called.collect())
      })
      .collect();
    let comes_to = |from: &str, to: &str| {
      let mut seen: HashSet<&str> = HashSet::new();
      let mut next = vec![from];
      while let Some(f) = next.pop() {
        if f == to {
          return true;
        }
        if let Some(called) = calls.get(f) {
          next.extend(called.iter().filter(|c| seen.insert(c)));
        }
      }
      false
    };
    last_calls
      .into_iter()
      .filter(|(caller, callee)| comes_to(callee, caller))
      .map(|(_, callee)| callee.to_string())
      .collect()
  }

  fn in_place_in(&self, func: &Function, lent: &HashSet<Var>) -> HashSet<(Var, usize)> {
    let mut out = HashSet::new();
    let mut held: Option<Held> = None;
    for (b, block) in func.blocks.iter().enumerate() {
      for (at, i) in block.insts.iter().enumerate() {
        let (Op::Call { func: callee, args }, Some(dest)) = (&i.op, i.dest) else {
          continue;
        };
        for (n, arg) in args.iter().enumerate() {
          if !self.param(callee, n) {
            continue;
          }
          let held = held.get_or_insert_with(|| Held::of(func, lent));
          if held.has_a_place(self, *arg) && held.stays(*arg, b, at) {
            out.insert((dest, n));
          }
        }
      }
    }
    out
  }
}

/// The call that `block` ends with, if what it gives is what `func` does, with nothing in between: that, what's
/// called, and how many arguments it has.
pub(super) fn last_call<'a>(func: &'a Function, block: &'a Block) -> Option<(Var, &'a str, usize)> {
  let last = block.insts.last()?;
  let (Op::Call { func: callee, args }, Some(dest)) = (&last.op, last.dest) else {
    return None;
  };
  let (mut given, mut term) = (dest, &block.term);
  // (Through blocks that do nothing but pass it on. A loop of those would have no end.)
  for _ in 0..func.blocks.len() {
    match term {
      Terminator::Ret(v) => return (*v == given).then_some((dest, callee, args.len())),
      Terminator::Jump(t) => {
        let next = func.block(t.block);
        let i = t.args.iter().position(|a| *a == given)?;
        if !next.insts.is_empty() {
          return None;
        }
        (given, term) = (next.params[i], &next.term);
      }
      _ => return None,
    }
  }
  None
}

/// What a function holds, and until when.
struct Held<'a> {
  func: &'a Function,
  lent: &'a HashSet<Var>,
  /// What gives each variable that's read out of another.
  read: HashMap<Var, &'a Op>,
  /// For each block, what's used after it.
  after: Vec<HashSet<Var>>,
}

impl<'a> Held<'a> {
  fn of(func: &'a Function, lent: &'a HashSet<Var>) -> Self {
    let insts = func.blocks.iter().flat_map(|b| &b.insts);
    let read = insts.filter_map(|i| Some((i.dest?, &i.op)));
    // (What's taken out of its array isn't there any more.)
    let insts = func.blocks.iter().flat_map(|b| &b.insts);
    let taken = insts.filter_map(|i| match i.op {
      Op::ArrayTake { x, .. } => Some(x),
      _ => None,
    });
    let taken: HashSet<Var> = taken.collect();
    let read: HashMap<Var, &Op> = read
      .filter(|(v, _)| !taken.contains(v))
      .filter(|(_, op)| {
        matches!(
          op,
          Op::Field(..) | Op::UnionMember(..) | Op::Unbox(_) | Op::ArrayGet(..)
        )
      })
      .collect();
    // Only what something was read out of is asked about.
    let from: HashSet<Var> = read.values().filter_map(|op| op.read_out_of()).collect();
    let live_in = super::ownership::liveness(func, &from, &Default::default());
    let after = func.blocks.iter().map(|b| {
      let targets = b.term.targets().into_iter();
      let next = targets.flat_map(|t| live_in[t.block.0 as usize].iter().copied());
      next.chain(b.term.operands()).collect()
    });
    let after = after.collect();
    Held {
      func,
      lent,
      read,
      after,
    }
  }

  /// Whether `v` is somewhere in memory: in an array or a box, or what this function was given by pointer,
  /// or part of one of those.
  fn has_a_place(&self, by_pointer: &ByPointer, v: Var) -> bool {
    match self.read.get(&v) {
      Some(Op::Unbox(_) | Op::ArrayGet(..)) => true,
      Some(Op::Field(from, _) | Op::UnionMember(from, _)) => self.has_a_place(by_pointer, *from),
      _ => {
        let param = self.func.params.iter().position(|p| *p == v);
        param.is_some_and(|i| by_pointer.param(&self.func.name, i))
      }
    }
  }

  /// Whether the place `v` is at is as it is until the call `at` in block `b` returns.
  fn stays(&self, v: Var, b: usize, at: usize) -> bool {
    match self.read.get(&v) {
      Some(Op::Field(from, _) | Op::UnionMember(from, _)) => self.stays(*from, b, at),
      Some(Op::Unbox(from) | Op::ArrayGet(from, _)) => self.is_held(*from, b, at),
      // What this function was given is where its caller keeps it.
      _ => true,
    }
  }

  /// Whether the array or box `v`, or one in the object `v`, is held until then.
  fn is_held(&self, v: Var, b: usize, at: usize) -> bool {
    let rest = &self.func.blocks[b].insts[at + 1..];
    self.lent.contains(&v)
      || self.after[b].contains(&v)
      || rest.iter().any(|i| i.op.operands().contains(&v))
      || self
        .read
        .get(&v)
        .and_then(|op| op.read_out_of())
        .is_some_and(|from| self.is_held(from, b, at))
  }
}
