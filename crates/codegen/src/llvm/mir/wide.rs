//! More copies of a loop, for processors that can do more at a time than all can:
//!
//! ```text
//! bb1:                                 bb1(before..):
//!   ...                                  branch <enough rounds> bb8 bb2(before..)
//!   jump bb2(before..)               bb8:
//! bb2(i, sum, seen):                     wide = has_wide 256
//!   ...                                  branch wide bb9 bb2(before..)
//!   branch more bb3 bb4       ->     bb9:
//!                                        o = call main.wide1(xs, stop, before..)
//!                                        jump bb7(o.0, o.1)
//!                                    bb2(i, sum, seen):
//!                                        ...
//!                                        branch more bb3 bb7(sum, seen)
//! ```
//!
//! LLVM picks instructions for a function at a time, so the copy is a function of its own, given
//! what the loop reads and giving back what's read of it after. It's compiled for AVX2, which does
//! 256 bits at a time to the 128 that every x86-64 processor does, and isn't gone to on one
//! without it, where it would kill the program (see docs/design/wide-loops.md). There's another
//! for AVX-512, `main.wide1.widest`, which `bb9` goes to instead if `has_wide 512`.
//!
//! It's for the loops that `check_ahead` and `check_after` made without checks, and those that never
//! had any, if several rounds at a time look to be quicker. Nothing in one stops the program, so
//! no message is any different.
//!
//! Run after those, before the ownership pass.

use std::collections::{BTreeSet, HashMap, HashSet};

use super::ahead::{add, is_light};
use super::effects::Loops;
use super::merge::{rename, var};
use super::{Block, BlockId, Function, Inst, Kind, Op, Program};
use super::{Target, Terminator, Var, VarInfo, Wide};
use crate::llvm::kinds::Shape;
use crate::llvm::LlvmGenerator;

/// The fewest rounds that it's worth it for. The rounds left over from doing many at a time are
/// done one by one, and there may be more of those.
const FEWEST: i64 = 128;

/// Which loops are made for wider processors too.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum WideLoops {
  /// Those that gain from it, which are gone to for enough rounds.
  #[default]
  Long,
  /// The same, but gone to for any number of rounds: for tests, whose arrays are short.
  Any,
  None,
}

/// `narrow` are the functions that only run where there's nothing wider (`make_versions`).
pub(crate) fn widen_loops(
  program: &mut Program,
  generator: &LlvmGenerator,
  which: WideLoops,
  narrow: &HashSet<String>,
) {
  let fewest = match which {
    WideLoops::Long => FEWEST,
    WideLoops::Any => 1,
    WideLoops::None => return,
  };
  let mut made = Vec::new();
  let functions = program.functions.iter_mut().chain([&mut program.main]);
  for f in functions.filter(|f| f.wide.is_none() && !narrow.contains(&f.name)) {
    let loops = Loops::of(f);
    let mut heads: Vec<usize> = loops.innermost_counted().map(|(h, _)| h).collect();
    heads.sort_unstable();
    let mut count = 0;
    for head in heads {
      // (Again for each, as the one before added blocks.)
      let Some(found) = find(f, generator, head) else {
        continue;
      };
      count += 1;
      // (LLVM names what it takes out of a function this way too, so a backtrace has its name.)
      let name = format!("{}.wide{}", f.name, count);
      let wide = rewrite(f, generator, found, name, fewest);
      let widest = Function {
        name: widest(&wide.name),
        wide: Some(Wide::W512),
        ..wide.clone()
      };
      made.extend([wide, widest]);
    }
  }
  program.functions.extend(made);
}

/// The name of the function that does the same as `wide`, for the widest processors.
fn widest(wide: &str) -> String {
  format!("{wide}.widest")
}

struct Found {
  head: usize,
  blocks: Vec<usize>,
  /// Where its index is among what it's given, and what that stays below.
  at: usize,
  limit: Var,
  /// What it reads from before it, and the constants among that.
  reads: Vec<Var>,
  constants: Vec<Inst>,
  /// What's read after it, of what it's given, and where that is if it's the same all along (an
  /// array that it fills), as what's given back is only what isn't.
  after: Vec<(Var, Option<usize>)>,
  /// What `same_all_along` gives.
  same: HashMap<Var, Var>,
}

impl Found {
  /// What it gives back.
  fn changed(&self) -> impl Iterator<Item = Var> + '_ {
    let changed = self.after.iter().filter(|(_, same)| same.is_none());
    changed.map(|(v, _)| *v)
  }
}

fn find(func: &Function, generator: &LlvmGenerator, head: usize) -> Option<Found> {
  let loops = Loops::of(func);
  let (_, inside) = loops.innermost_counted().find(|(h, _)| *h == head)?;
  let given = &func.blocks[head].params;
  let Terminator::Branch { cond, .. } = &func.blocks[head].term else {
    return None;
  };
  let mut blocks: Vec<usize> = inside.iter().copied().collect();
  blocks.sort_unstable();
  let insts = || blocks.iter().flat_map(|b| &func.blocks[*b].insts);
  let counted = |v: Var| generator.is_counted(func.kind(v));
  for inst in insts() {
    let light = matches!(inst.op, Op::Choose(..)) || is_light(func, &inst.op);
    // (Counting what's read or written is work of another kind, and memory's.)
    let counts = match inst.op {
      Op::ArrayInit(_, _, v) => counted(v),
      _ => inst.dest.is_some_and(counted),
    };
    // (What has vectors is seen to by `versions`.)
    if !light || counts || matches!(inst.op, Op::ArithOk(..) | Op::Vector(..)) {
      return None;
    }
  }
  if insts().any(|i| matches!(i.op, Op::ArrayInit(_, _, v) if !fills_well(generator, func.kind(v))))
    || reads_by_position(func, &blocks)
  {
    return None;
  }
  // Its end is the only way out.
  for b in &blocks {
    let term = &func.blocks[*b].term;
    let out = |t: &&&Target| !inside.contains(&(t.block.0 as usize));
    let ways = term.targets().iter().filter(out).count();
    if ways != usize::from(*b == head)
      || !matches!(term, Terminator::Jump(_) | Terminator::Branch { .. })
    {
      return None;
    }
  }
  // Adding up floats has an order, which leaves nothing to do at once. And an array is only filled.
  let same = same_all_along(func, head, &blocks);
  let params = blocks.iter().flat_map(|b| &func.blocks[*b].params);
  for p in params.filter(|p| !same.contains_key(p)) {
    let is_given = given.contains(p);
    if is_given && !is_whole(generator, func.kind(*p)) || counted(*p) {
      return None;
    }
  }
  let limit = insts().find(|i| i.dest == Some(*cond)).map(|i| &i.op);
  let Some(Op::IntLt(count, limit)) = limit else {
    return None;
  };
  let at = given.iter().position(|p| p == count)?;

  let mut own: HashSet<Var> = insts().filter_map(|i| i.dest).collect();
  own.extend(blocks.iter().flat_map(|b| &func.blocks[*b].params));
  let others = func.blocks.iter().enumerate();
  let others = others.filter(|(b, _)| !inside.contains(b));
  let mut after: Vec<Var> = others.flat_map(|(_, b)| reads_of(b)).collect();
  after.extend(goes_to(func, head, inside).args.iter());
  after.retain(|v| own.contains(v));
  after.sort_unstable();
  after.dedup();
  if after.iter().any(|v| !given.contains(v)) {
    return None;
  }
  let place = |v: &Var| given.iter().position(|p| p == v);
  let after = after.iter().map(|v| {
    let is_same = same.contains_key(v);
    (*v, place(v).filter(|_| is_same))
  });
  let after = after.collect();

  let mut reads: Vec<Var> = insts().flat_map(|i| i.op.operands()).collect();
  for b in &blocks {
    let term = &func.blocks[*b].term;
    let within = term.targets().into_iter();
    let within = within.filter(|t| inside.contains(&(t.block.0 as usize)));
    reads.extend(within.flat_map(|t| &t.args));
    if let Terminator::Branch { cond, .. } = term {
      reads.push(*cond);
    }
  }
  reads.retain(|v| !own.contains(v));
  reads.sort_unstable();
  reads.dedup();
  // (LLVM does more with a constant that it knows.)
  let is_constant = |op: &Op| {
    matches!(
      op,
      Op::Number(_) | Op::NumConst(_) | Op::Bool(_) | Op::Int(_)
    )
  };
  let all = func.blocks.iter().flat_map(|b| &b.insts);
  let constants: Vec<Inst> = all
    .filter(|i| is_constant(&i.op) && i.dest.is_some_and(|d| reads.binary_search(&d).is_ok()))
    .cloned()
    .collect();
  reads.retain(|v| constants.iter().all(|i| i.dest != Some(*v)));
  let mut passed = reads.iter().chain(given);
  if passed.any(|v| generator.is_given_otherwise_to_wide(func.kind(*v))) {
    return None;
  }
  Some(Found {
    head,
    blocks,
    at,
    limit: *limit,
    reads,
    constants,
    after,
    same,
  })
}

/// Whether several elements of this kind are put in an array at once: numbers, or objects of numbers
/// that are all as big. Others have to be put together first, which takes what doing it saves.
fn fills_well(generator: &LlvmGenerator, kind: Kind) -> bool {
  let size = |k: &Kind| k.num_ty().map(|t| t.bits());
  match kind {
    Kind::Object(shape) => {
      let fields = generator.shape(shape).fields;
      let mut sizes = fields.iter().map(|(_, k)| size(k));
      let first = sizes.next().flatten();
      first.is_some() && sizes.all(|s| s == first)
    }
    kind => size(&kind).is_some(),
  }
}

/// Whether where it reads an array is something it read (`xs[order[i]]`): that's one by one.
fn reads_by_position(func: &Function, blocks: &[usize]) -> bool {
  let insts = || blocks.iter().flat_map(|b| &func.blocks[*b].insts);
  let mut read: HashSet<Var> = HashSet::new();
  loop {
    let before = read.len();
    for i in insts() {
      let is_read = matches!(i.op, Op::ArrayGet(..) | Op::ByteAt(..));
      if is_read || i.op.operands().iter().any(|v| read.contains(v)) {
        read.extend(i.dest);
      }
    }
    for t in blocks.iter().flat_map(|b| func.blocks[*b].term.targets()) {
      if blocks.contains(&(t.block.0 as usize)) {
        let given = func.block(t.block).params.iter().zip(&t.args);
        let given: Vec<Var> = given
          .filter(|(_, a)| read.contains(a))
          .map(|(p, _)| *p)
          .collect();
        read.extend(given);
      }
    }
    if read.len() == before {
      break;
    }
  }
  insts().any(|i| match i.op {
    Op::ArrayGet(_, at) | Op::ByteAt(_, at) | Op::ArrayInit(_, at, _) => read.contains(&at),
    _ => false,
  })
}

/// Which of the loop's parameters, and its blocks', are only ever one that it was given, each with
/// that one.
fn same_all_along(func: &Function, head: usize, blocks: &[usize]) -> HashMap<Var, Var> {
  let into = |b: usize| {
    let targets = blocks.iter().flat_map(|b| func.blocks[*b].term.targets());
    targets.filter(move |t| t.block.0 as usize == b)
  };
  let given = &func.blocks[head].params;
  let mut same: HashMap<Var, Var> = given.iter().map(|p| (*p, *p)).collect();
  // Each block's are known once those of what goes to it are, and then the loop's own may turn
  // out not to be, which has to be gone over again.
  loop {
    let before = same.clone();
    for b in blocks.iter().filter(|b| **b != head) {
      for (i, p) in func.blocks[*b].params.iter().enumerate() {
        let mut from = into(*b).map(|t| same.get(&t.args[i]).copied());
        let one = from.next().flatten();
        match one.filter(|one| from.all(|o| o == Some(*one))) {
          Some(one) => same.insert(*p, one),
          None => same.remove(p),
        };
      }
    }
    if same != before {
      continue;
    }
    for (i, p) in given.iter().enumerate() {
      if into(head).any(|t| same.get(&t.args[i]) != Some(p)) {
        same.remove(p);
      }
    }
    if same == before {
      return same;
    }
  }
}

/// Whether it's an integer or a boolean, or an object of only those.
fn is_whole(generator: &LlvmGenerator, kind: Kind) -> bool {
  match kind {
    Kind::Bool | Kind::Int => true,
    Kind::Object(shape) => {
      let fields = generator.shape(shape).fields;
      fields.iter().all(|(_, k)| is_whole(generator, *k))
    }
    kind => kind.is_integer(),
  }
}

fn reads_of(block: &Block) -> Vec<Var> {
  let insts = block.insts.iter().flat_map(|i| match &i.op {
    Op::DebugBind(_, v) => vec![*v],
    op => op.operands(),
  });
  insts.chain(block.term.operands()).collect()
}

/// Where the loop goes when it's done.
fn goes_to<'f>(func: &'f Function, head: usize, inside: &BTreeSet<usize>) -> &'f Target {
  let targets = func.blocks[head].term.targets().into_iter();
  let mut out = targets.filter(|t| !inside.contains(&(t.block.0 as usize)));
  out.next().expect("found by its end")
}

/// Has the loop gone to by way of asking, and gives the function that has its copy.
fn rewrite(
  func: &mut Function,
  generator: &LlvmGenerator,
  found: Found,
  name: String,
  fewest: i64,
) -> Function {
  let wide = copy_of(func, generator, &found, name);
  let head = BlockId(found.head as u32);
  let inside: BTreeSet<usize> = found.blocks.iter().copied().collect();
  let given = func.blocks[found.head].params.clone();
  let first = func.blocks.len();
  let id = |i: usize| BlockId((first + i) as u32);
  let (asks, has, which, after) = (id(0), id(1), id(2), id(3));
  let (call, call_widest) = (id(4), id(5));

  // After both: what's read of the loop is given to this, and where it went has that.
  let mut end = goes_to(func, found.head, &inside).clone();
  let reads: Vec<Var> = found.after.iter().map(|(v, _)| *v).collect();
  let now: Vec<Var> = reads.iter().map(|v| like(func, *v)).collect();
  let renamed: HashMap<Var, Var> = reads.iter().copied().zip(now.clone()).collect();
  let rename_one = |v: &mut Var| *v = renamed.get(v).copied().unwrap_or(*v);
  end.args.iter_mut().for_each(rename_one);
  let within: Vec<(usize, Block)> = found
    .blocks
    .iter()
    .map(|b| (*b, func.blocks[*b].clone()))
    .collect();
  rename(func, 0, rename_one);
  for (b, block) in within {
    func.blocks[b] = block;
  }

  // Each way to it goes to the question.
  for (b, block) in func.blocks.iter_mut().enumerate() {
    for t in block.term.targets_mut() {
      if b == found.head && !inside.contains(&(t.block.0 as usize)) {
        *t = Target {
          block: after,
          args: reads.clone(),
        };
      } else if !inside.contains(&b) && t.block == head {
        t.block = asks;
      }
    }
  }

  let was: Vec<Var> = given.iter().map(|v| like(func, *v)).collect();
  let as_it_was = Target {
    block: head,
    args: was.clone(),
  };
  let to = |block| Target {
    block,
    args: Vec::new(),
  };
  let mut insts = Vec::new();
  let rounds = Op::IntSub(found.limit, was[found.at]);
  let rounds = add(func, &mut insts, Kind::Int, rounds);
  let few = add(func, &mut insts, Kind::Int, Op::Int(fewest - 1));
  let enough = add(func, &mut insts, Kind::Bool, Op::IntLt(few, rounds));
  func.blocks.push(Block {
    params: was.clone(),
    insts,
    term: Terminator::Branch {
      cond: enough,
      then: to(has),
      otherwise: as_it_was.clone(),
    },
  });

  let mut insts = Vec::new();
  let is = add(func, &mut insts, Kind::Bool, Op::HasWide(Wide::W256));
  func.blocks.push(Block {
    params: Vec::new(),
    insts,
    term: Terminator::Branch {
      cond: is,
      then: to(which),
      otherwise: as_it_was,
    },
  });

  let mut insts = Vec::new();
  let is = add(func, &mut insts, Kind::Bool, Op::HasWide(Wide::W512));
  func.blocks.push(Block {
    params: Vec::new(),
    insts,
    term: Terminator::Branch {
      cond: is,
      then: to(call_widest),
      otherwise: to(call),
    },
  });
  func.blocks.push(Block {
    params: now,
    insts: Vec::new(),
    term: Terminator::Jump(end),
  });

  for name in [wide.name.clone(), widest(&wide.name)] {
    let mut insts = Vec::new();
    let args = was.iter().chain(&found.reads).copied().collect();
    let called = Op::Call { func: name, args };
    let all = add(func, &mut insts, wide.ret, called);
    let changed = found.changed().count();
    let mut given_back = 0;
    let mut args = Vec::new();
    for (v, same) in &found.after {
      args.push(match same {
        Some(at) => was[*at],
        None if changed == 1 => all,
        None => {
          given_back += 1;
          add(
            func,
            &mut insts,
            func.kind(*v),
            Op::Field(all, given_back - 1),
          )
        }
      });
    }
    func.blocks.push(Block {
      params: Vec::new(),
      insts,
      term: Terminator::Jump(Target { block: after, args }),
    });
  }
  wide
}

fn like(func: &mut Function, v: Var) -> Var {
  var(func, func.kind(v))
}

/// The loop as a function: given what the loop is and then what it reads, and giving back what's
/// read after it (an object of that, if it's more than one).
fn copy_of(func: &Function, generator: &LlvmGenerator, found: &Found, name: String) -> Function {
  let head = &func.blocks[found.head];
  let kinds: Vec<Kind> = found.changed().map(|v| func.kind(v)).collect();
  let ret = match &kinds[..] {
    // (A function gives something.)
    [] => Kind::Bool,
    [kind] => *kind,
    kinds => {
      let fields = kinds.iter().enumerate();
      let fields = fields.map(|(i, k)| (i.to_string(), *k)).collect();
      Kind::Object(generator.intern_shape(Shape { name: None, fields }))
    }
  };
  let mut wide = Function {
    name,
    params: Vec::new(),
    ret,
    vars: Vec::new(),
    blocks: vec![Block::empty()],
    coroutine: false,
    at: func.at,
    wide: Some(Wide::W256),
    from_narrow: true,
  };

  let mut new: HashMap<Var, Var> = HashMap::new();
  let mut now = |wide: &mut Function, v: Var| {
    *new.entry(v).or_insert_with(|| {
      wide.vars.push(VarInfo {
        kind: func.kind(v),
        name: None,
      });
      Var(wide.vars.len() as u32 - 1)
    })
  };
  // (What the loop starts with is another variable than what it's given each time round.)
  let start: Vec<Var> = head
    .params
    .iter()
    .map(|p| var(&mut wide, func.kind(*p)))
    .collect();
  wide.params.extend(&start);
  for v in &found.reads {
    let v = now(&mut wide, *v);
    wide.params.push(v);
  }
  // What's the same all along isn't given round and round, as an array would then be counted.
  let same = |v: Var| found.same.get(&v).copied();
  let first = |v: Var| Some(start[head.params.iter().position(|p| *p == v)?]);
  let mut insts = found.constants.clone();
  for d in insts.iter_mut().filter_map(|i| i.dest.as_mut()) {
    *d = now(&mut wide, *d);
  }
  let changing = |params: &[Var], args: &[Var]| -> Vec<Var> {
    let args = params.iter().zip(args);
    let args = args.filter(|(p, _)| same(**p).is_none());
    args.map(|(_, a)| *a).collect()
  };
  // Its blocks come after the first, in their order, and then its end.
  let places = found.blocks.iter().enumerate();
  let place: HashMap<usize, BlockId> = places.map(|(i, b)| (*b, BlockId(i as u32 + 1))).collect();
  let end = BlockId(found.blocks.len() as u32 + 1);
  wide.blocks[0] = Block {
    params: Vec::new(),
    insts,
    term: Terminator::Jump(Target {
      block: place[&found.head],
      args: changing(&head.params, &start),
    }),
  };
  for b in &found.blocks {
    let mut block = func.blocks[*b].clone();
    block.insts.retain(|i| !matches!(i.op, Op::DebugBind(..)));
    for t in block.term.targets_mut() {
      *t = match place.get(&(t.block.0 as usize)) {
        Some(b) => Target {
          block: *b,
          args: changing(&func.block(t.block).params, &t.args),
        },
        None => Target {
          block: end,
          args: Vec::new(),
        },
      };
    }
    block.params = changing(&block.params, &block.params);
    let dests = block.insts.iter_mut().filter_map(|i| i.dest.as_mut());
    for v in block.params.iter_mut().chain(dests) {
      *v = now(&mut wide, *v);
    }
    let mut now = |wide: &mut Function, v: Var| match same(v).and_then(first) {
      Some(v) => v,
      None => now(wide, v),
    };
    for inst in &mut block.insts {
      for v in inst.op.operands_mut() {
        *v = now(&mut wide, *v);
      }
    }
    for v in block.term.operands_mut() {
      *v = now(&mut wide, *v);
    }
    wide.blocks.push(block);
  }

  let gives: Vec<Var> = found.changed().map(|v| now(&mut wide, v)).collect();
  let mut insts = Vec::new();
  let all = match (&gives[..], ret) {
    ([one], _) => *one,
    (_, Kind::Object(shape)) => {
      let fields = gives;
      add(&mut wide, &mut insts, ret, Op::MakeObject { shape, fields })
    }
    _ => add(&mut wide, &mut insts, ret, Op::Bool(true)),
  };
  wide.blocks.push(Block {
    params: Vec::new(),
    insts,
    term: Terminator::Ret(all),
  });
  wide
}
