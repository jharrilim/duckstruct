//! What calling a function can do besides give its result: change something, give something else
//! next time, stop the program, or never return. Work can be put in another order, or left out,
//! where nobody could tell (see docs/design/effects.md).
//!
//! Using memory isn't counted, nor is running out of it, and nothing a program can see happens
//! when a value is let go of.

use std::collections::{BTreeSet, HashMap, HashSet};

use super::{Function, Op, Program, Terminator, Var};
use crate::llvm::string_methods::StrMethod;

/// What some code may do. With none of these, all it does is give its result.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct Facts {
  /// Change something outside it: print, write a file, start a task.
  pub(crate) acts: bool,
  /// Give something else next time: a clock, a file, a name that's set again.
  pub(crate) reads: bool,
  /// End the program: an overflow, an index out of range, `exit`.
  pub(crate) stops: bool,
  /// Never return.
  pub(crate) endless: bool,
}

impl Facts {
  const NONE: Facts = Facts {
    acts: false,
    reads: false,
    stops: false,
    endless: false,
  };
  const ALL: Facts = Facts {
    acts: true,
    reads: true,
    stops: true,
    endless: true,
  };
  const ACTS: Facts = Facts {
    acts: true,
    ..Facts::NONE
  };
  const READS: Facts = Facts {
    reads: true,
    ..Facts::NONE
  };
  const STOPS: Facts = Facts {
    stops: true,
    ..Facts::NONE
  };
  const ENDLESS: Facts = Facts {
    endless: true,
    ..Facts::NONE
  };

  pub(crate) fn and(self, other: Facts) -> Facts {
    Facts {
      acts: self.acts || other.acts,
      reads: self.reads || other.reads,
      stops: self.stops || other.stops,
      endless: self.endless || other.endless,
    }
  }

  pub(crate) fn is_quiet(self) -> bool {
    self == Facts::NONE
  }
}

/// The facts of each of a program's functions, and what's needed to tell those of a part of one.
pub(crate) struct Effects {
  functions: HashMap<String, Facts>,
  /// The top-level names that may be set more than once, or by a function.
  set_again: HashSet<String>,
}

impl Effects {
  pub(crate) fn of(program: &Program) -> Effects {
    let mut effects = Effects {
      functions: HashMap::new(),
      set_again: set_again(program),
    };
    // Each function's own facts, and which it calls.
    let mut left: Vec<(&str, Facts, HashSet<&str>)> = Vec::new();
    for f in &program.functions {
      if f.coroutine {
        // (A call of it starts a task.)
        effects.functions.insert(f.name.clone(), Facts::ALL);
        continue;
      }
      let own = effects.own(f);
      let calls = f.blocks.iter().flat_map(|b| &b.insts);
      let calls = calls.filter_map(|i| match &i.op {
        Op::Call { func, .. } => Some(func.as_str()),
        _ => None,
      });
      left.push((&f.name, own, calls.collect()));
    }
    let known: HashSet<&str> = program.functions.iter().map(|f| f.name.as_str()).collect();
    let called = |effects: &Effects, calls: &HashSet<&str>| {
      let facts = calls.iter().map(|c| match known.contains(c) {
        true => effects.functions.get(*c).copied(),
        false => Some(Facts::ALL),
      });
      facts
        .reduce(|a, b| Some(a?.and(b?)))
        .unwrap_or(Some(Facts::NONE))
    };
    // Those whose calls are all known, until there are no more.
    loop {
      let before = left.len();
      left.retain(|(name, own, calls)| match called(&effects, calls) {
        Some(facts) => {
          effects.functions.insert(name.to_string(), own.and(facts));
          false
        }
        None => true,
      });
      if left.len() == before {
        break;
      }
    }
    // The rest come back to themselves, or call one that does.
    for (name, own, _) in &left {
      let facts = own.and(Facts::ENDLESS);
      effects.functions.insert(name.to_string(), facts);
    }
    let mut changed = true;
    while changed {
      changed = false;
      for (name, _, calls) in &left {
        let old = effects.functions[*name];
        let new = old.and(called(&effects, calls).unwrap_or(Facts::ALL));
        if new != old {
          effects.functions.insert(name.to_string(), new);
          changed = true;
        }
      }
    }
    effects
  }

  /// A function's facts but for those of the functions it calls.
  fn own(&self, func: &Function) -> Facts {
    let order = func.reverse_postorder();
    let mut facts = Facts::NONE;
    for b in &order {
      let block = func.block(*b);
      let insts = block
        .insts
        .iter()
        .filter(|i| !matches!(i.op, Op::Call { .. }));
      facts = insts.fold(facts, |all, i| all.and(self.of_op(&i.op)));
      facts = facts.and(of_terminator(&block.term));
    }
    if Loops::of(func).may_not_end(&order.iter().map(|b| b.0 as usize).collect()) {
      facts = facts.and(Facts::ENDLESS);
    }
    facts
  }

  /// What running these blocks of a function may do. `loops` are the function's.
  pub(crate) fn of_blocks(
    &self,
    func: &Function,
    loops: &Loops,
    blocks: &BTreeSet<usize>,
  ) -> Facts {
    let mut facts = Facts::NONE;
    for b in blocks {
      let block = &func.blocks[*b];
      let insts = block.insts.iter().map(|i| self.of_op(&i.op));
      facts = insts.fold(facts, Facts::and);
      facts = facts.and(of_terminator(&block.term));
    }
    match loops.may_not_end(blocks) {
      true => facts.and(Facts::ENDLESS),
      false => facts,
    }
  }

  /// What an operation may do. Every one is written out: one that isn't thought about here
  /// mustn't be taken to do nothing.
  pub(crate) fn of_op(&self, op: &Op) -> Facts {
    match op {
      Op::Call { func, .. } => self.functions.get(func).copied().unwrap_or(Facts::ALL),
      Op::LoadGlobal(name) if self.set_again.contains(name) => Facts::READS,
      Op::StoreGlobal(name, _) if self.set_again.contains(name) => Facts::ACTS,
      Op::StrMethod { method, .. } => of_str_method(*method),
      Op::LoadGlobal(_)
      // (Set once, before anything that reads it.)
      | Op::StoreGlobal(..)
      | Op::DebugBind(..)
      | Op::Number(_)
      | Op::NumConst(_)
      | Op::Bool(_)
      | Op::Str(_)
      | Op::Bytes(_)
      | Op::Arith(..)
      | Op::ArithOk(..)
      | Op::Convert(_)
      | Op::BitCast(_)
      | Op::Neg(_)
      | Op::TopBit(_)
      | Op::Opaque(_)
      | Op::NumberIntrinsic(..)
      | Op::Not(_)
      | Op::Choose(..)
      | Op::Compare(..)
      | Op::Concat(..)
      | Op::NumberToString(_)
      | Op::Split(..)
      | Op::BytesLen(_)
      | Op::ByteAt(..)
      | Op::WordAt { .. }
      | Op::BytesMethod { .. }
      | Op::Equal(..)
      | Op::ArrayJoin(..)
      | Op::ArrayRest(..)
      | Op::ArrayOrder(..)
      | Op::ArraySorted(..)
      | Op::Vector(..)
      | Op::ArrayDot(..)
      | Op::ArrayDotAt { .. }
      | Op::ArrayFetch(..)
      | Op::ArrayMatmul(..)
      | Op::ArrayLaid(..)
      | Op::BytesOfNumbers { .. }
      | Op::NumbersOfBytes { .. }
      | Op::IsNull(_)
      | Op::SameBits(_)
      | Op::CallbackAddress(_)
      | Op::COffset(..)
      | Op::MakeObject { .. }
      | Op::Field(..)
      | Op::MakeFunc { .. }
      | Op::Int(_)
      | Op::IntAdd(..)
      | Op::IntSub(..)
      | Op::IntLt(..)
      | Op::IntEq(..)
      | Op::IntWithin(..)
      | Op::IntToNumber(_)
      | Op::NumberToInt(_)
      | Op::MakeArray { .. }
      | Op::ArrayLen(_)
      | Op::ArrayPush(..)
      | Op::ArraySet(..)
      | Op::ArrayPut(..)
      | Op::ArrayOwnIf(..)
      | Op::ArrayLone(_)
      | Op::ArrayTake { .. }
      | Op::ArrayReserve(_)
      // (Into an array that nothing has read yet.)
      | Op::ArrayInit(..)
      | Op::Map(..)
      | Op::ArrayGet(..)
      | Op::Zero
      | Op::HasWide(_)
      | Op::MakeUnion { .. }
      | Op::UnionTag(_)
      | Op::MakeBox { .. }
      | Op::Unbox(_)
      | Op::UnionMember(..)
      | Op::Dup(_)
      | Op::Drop(_) => Facts::NONE,
      Op::ReadFile(_) | Op::FileErrorKind { .. } => Facts::READS,
      // (Of memory that C may write to.)
      Op::ForeignLoad(..)
      | Op::CallbackContext(..)
      | Op::CLoad(..)
      | Op::CArrayOut(..)
      | Op::ForeignText(_) => Facts::READS,
      Op::Print(_) | Op::Write { .. } | Op::WriteFile(..) | Op::ReplaceGlobal(..) | Op::Hidden(_) => Facts::ACTS,
      Op::Await(_)
      | Op::Suspend(_)
      | Op::Stopped(_)
      | Op::TaskResult(_)
      | Op::LetGo(_)
      | Op::TakeResult { .. }
      | Op::Adopt(_)
      | Op::Within { .. }
      | Op::Race
      | Op::RaceAdd { .. }
      | Op::AwaitBlocking(_)
      | Op::ReadFileAsync(_)
      | Op::WriteFileAsync(..)
      | Op::Net(..)
      | Op::Sqlite(..)
      | Op::Window(..)
      | Op::Audio(..)
      | Op::Foreign { .. }
      | Op::ForeignThrough { .. }
      | Op::ForeignSlot(_)
      | Op::KeepCallback(_)
      | Op::HandOver(_)
      | Op::ReleaseHandle(..)
      | Op::CMemory { .. }
      | Op::CStore(..)
      | Op::CArrayIn(..)
      | Op::Crypto(..)
      | Op::Compress(..)
      | Op::Big(..)
      | Op::Channel(..)
      | Op::Thread(..) => Facts::ALL,
    }
  }
}

/// Not only methods: what else is in `StrMethod` asks the system for something, or changes it.
fn of_str_method(method: StrMethod) -> Facts {
  match method {
    StrMethod::Length
    | StrMethod::Slice
    | StrMethod::IndexOf
    | StrMethod::Contains
    | StrMethod::StartsWith
    | StrMethod::EndsWith
    | StrMethod::Split
    | StrMethod::Chars
    | StrMethod::Trim
    | StrMethod::TrimStart
    | StrMethod::TrimEnd
    | StrMethod::Repeat
    | StrMethod::ToUppercase
    | StrMethod::ToLowercase
    | StrMethod::ToBytes
    | StrMethod::IsDecimal
    | StrMethod::ToNumber
    | StrMethod::SplitTimes
    | StrMethod::IndexFrom
    | StrMethod::Fixed
    | StrMethod::Join
    | StrMethod::ParseNumber
    | StrMethod::Scaled
    | StrMethod::CodeOf
    | StrMethod::FromCode
    | StrMethod::JsonQuote
    // (What the program was started with doesn't change.)
    | StrMethod::ArgCount
    | StrMethod::Arg => Facts::NONE,
    StrMethod::EnvHas
    | StrMethod::EnvGet
    | StrMethod::Now
    | StrMethod::IsTty
    | StrMethod::RandomBytes
    | StrMethod::RandomU32
    | StrMethod::LocalOffset
    | StrMethod::Monotonic
    | StrMethod::Cwd
    | StrMethod::SysInfo
    | StrMethod::CanRun
    | StrMethod::Pid => Facts::READS,
    StrMethod::Chdir | StrMethod::Term | StrMethod::WriteBytes => Facts::ALL,
  }
}

fn of_terminator(term: &Terminator) -> Facts {
  match term {
    Terminator::Ret(_) | Terminator::Jump(_) | Terminator::Branch { .. } => Facts::NONE,
    Terminator::Abort
    | Terminator::Fail(..)
    | Terminator::FailWith { .. }
    | Terminator::Exit(_) => Facts::STOPS,
    Terminator::Cancelled | Terminator::Unset => Facts::ALL,
  }
}

/// The names that aren't set just once, by the top level.
pub(super) fn set_again(program: &Program) -> HashSet<String> {
  let mut once: HashSet<&str> = HashSet::new();
  let mut again: HashSet<String> = HashSet::new();
  let versions = program.functions.iter();
  let versions = versions.filter(|f| super::versions::is_top_level(&f.name));
  for f in versions.chain([&program.main]) {
    once.clear();
    for inst in f.blocks.iter().flat_map(|b| &b.insts) {
      match &inst.op {
        Op::StoreGlobal(name, _) if once.insert(name) => {}
        Op::StoreGlobal(name, _) | Op::ReplaceGlobal(name, _) => {
          again.insert(name.clone());
        }
        _ => {}
      }
    }
  }
  let functions = program.functions.iter();
  // (Only one of the top level's versions is run, so each sets what the top level would. See `versions`.)
  let functions = functions.filter(|f| !super::versions::is_top_level(&f.name));
  let blocks = functions.flat_map(|f| &f.blocks);
  for inst in blocks.flat_map(|b| &b.insts) {
    if let Op::StoreGlobal(name, _) | Op::ReplaceGlobal(name, _) = &inst.op {
      again.insert(name.clone());
    }
  }
  again
}

/// A function's loops.
pub(crate) struct Loops {
  /// The nearest block that dominates each, but for the first and those that can't be reached.
  above: Vec<Option<usize>>,
  loops: Vec<Loop>,
  /// Blocks gone back to by something they don't dominate. (Lowering makes no such loops.)
  tangled: BTreeSet<usize>,
}

struct Loop {
  head: usize,
  blocks: BTreeSet<usize>,
  /// Whether it counts up to something that stays the same, so that it ends.
  counts: bool,
}

impl Loops {
  pub(crate) fn of(func: &Function) -> Loops {
    let order = func.reverse_postorder();
    let above = func.immediate_dominators(&order);
    let mut loops = Loops {
      above,
      loops: Vec::new(),
      tangled: BTreeSet::new(),
    };
    let mut place = vec![usize::MAX; func.blocks.len()];
    let mut before: Vec<Vec<usize>> = vec![Vec::new(); func.blocks.len()];
    for (i, b) in order.iter().enumerate() {
      place[b.0 as usize] = i;
      for t in func.block(*b).term.targets() {
        before[t.block.0 as usize].push(b.0 as usize);
      }
    }
    for head in order.iter().map(|b| b.0 as usize) {
      let later = |b: &usize| place[*b] >= place[head];
      let (back, tangled): (Vec<usize>, Vec<usize>) = before[head]
        .iter()
        .copied()
        .filter(later)
        .partition(|b| loops.dominates(head, *b));
      if !tangled.is_empty() {
        loops.tangled.insert(head);
      }
      if back.is_empty() {
        continue;
      }
      let mut blocks = BTreeSet::from([head]);
      let mut next = back.clone();
      while let Some(b) = next.pop() {
        if blocks.insert(b) {
          next.extend(&before[b]);
        }
      }
      let counts = counts(func, head, &blocks, &back);
      loops.loops.push(Loop {
        head,
        blocks,
        counts,
      });
    }
    loops
  }

  /// Whether every way to `b` from the function's start goes through `a`.
  pub(crate) fn dominates(&self, a: usize, b: usize) -> bool {
    let mut up = Some(b);
    while let Some(b) = up {
      if a == b {
        return true;
      }
      up = self.above[b];
    }
    false
  }

  /// The blocks of the loop that starts at `head`.
  pub(crate) fn from(&self, head: usize) -> Option<&BTreeSet<usize>> {
    let at = self.loops.iter().find(|l| l.head == head)?;
    Some(&at.blocks)
  }

  /// The innermost loop that `b` is in: where it starts, and its blocks.
  pub(crate) fn around(&self, b: usize) -> Option<(usize, &BTreeSet<usize>)> {
    let around = self.loops.iter().filter(|l| l.blocks.contains(&b));
    let innermost = around.min_by_key(|l| l.blocks.len())?;
    Some((innermost.head, &innermost.blocks))
  }

  /// The loops that count up to something that stays the same: where each starts, and its blocks.
  pub(crate) fn counted(&self) -> impl Iterator<Item = (usize, &BTreeSet<usize>)> {
    let counted = self.loops.iter().filter(|l| l.counts);
    counted
      .filter(|l| self.tangled.is_disjoint(&l.blocks))
      .map(|l| (l.head, &l.blocks))
  }

  /// The loops with no other in them that count up to something that stays the same: where
  /// each starts, and its blocks.
  pub(crate) fn innermost_counted(&self) -> impl Iterator<Item = (usize, &BTreeSet<usize>)> {
    let heads = || self.loops.iter().map(|l| l.head);
    let innermost = move |l: &&Loop| heads().all(|h| h == l.head || !l.blocks.contains(&h));
    let counted = self.loops.iter().filter(|l| l.counts).filter(innermost);
    counted
      .filter(|l| self.tangled.is_disjoint(&l.blocks))
      .map(|l| (l.head, &l.blocks))
  }

  /// Whether a loop that starts in `blocks` may never end.
  fn may_not_end(&self, blocks: &BTreeSet<usize>) -> bool {
    let endless = |l: &Loop| !l.counts && blocks.contains(&l.head);
    self.loops.iter().any(endless) || !self.tangled.is_disjoint(blocks)
  }
}

/// Whether the loop goes on only while a number that's one more each time is less than another,
/// which stays the same.
fn counts(func: &Function, head: usize, blocks: &BTreeSet<usize>, back: &[usize]) -> bool {
  let block = &func.blocks[head];
  let Terminator::Branch {
    cond, otherwise, ..
  } = &block.term
  else {
    return false;
  };
  let insts = || blocks.iter().flat_map(|b| &func.blocks[*b].insts);
  let made = |v: Var| insts().find(|i| i.dest == Some(v)).map(|i| &i.op);
  let Some(Op::IntLt(count, limit)) = made(*cond) else {
    return false;
  };
  let Some(at) = block.params.iter().position(|p| p == count) else {
    return false;
  };
  let given = |b: &usize| &func.blocks[*b].params;
  let changes = made(*limit).is_some() || blocks.iter().any(|b| given(b).contains(limit));
  let one = |v: Var| match made(v) {
    Some(Op::Int(1)) => true,
    Some(_) => false,
    None => {
      let mut all = func.blocks.iter().flat_map(|b| &b.insts);
      all.any(|i| i.dest == Some(v) && i.op == Op::Int(1))
    }
  };
  let up = |b: &usize| {
    let targets = func.blocks[*b].term.targets();
    let mut to = targets.iter().filter(|t| t.block.0 as usize == head);
    to.all(|t| match made(t.args[at]) {
      Some(Op::IntAdd(i, by)) => i == count && one(*by),
      _ => false,
    })
  };
  !changes && !blocks.contains(&(otherwise.block.0 as usize)) && back.iter().all(up)
}
