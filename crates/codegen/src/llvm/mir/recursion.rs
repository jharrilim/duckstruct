//! Recursion that adds up, as a loop: `1 + count(left) + count(right)` or
//! `fib(n - 1) + fib(n - 2)`. The last call there isn't the last thing done, as what it gives
//! is added to the rest, but the rest can be added to a total kept while the function starts
//! again with that call's arguments (see docs/design/range-analysis.md).
//!
//! That adds in another order, and an integer overflow stops the program, so it has to be one
//! that overflows just when the first did. It is where nothing added is below 0: a sum of those
//! never shrinks, so either every order fits or none does. That's what `ranges` is asked. LLVM
//! makes such loops too, but not of additions that are checked, and it doesn't know this.
//!
//! What's printed, or fails in another way, is still the same: a total that overflows makes the
//! call it was to start again for before it says so. It overflows during another call than it
//! did, though, so where the program says it was has to be the same for them all.

use std::collections::HashMap;

use tycheck::typed_hir::Num;

use super::ranges::{Ranges, Value};
use super::{
  ArithOp, Block, BlockId, Function, Inst, Kind, Op, Program, Target, Terminator, Var, VarInfo,
};

pub(crate) fn loop_recursion(program: &mut Program) {
  for f in &mut program.functions {
    if let Some(found) = find(f) {
      rewrite(f, found);
    }
  }
}

/// A call of the function by itself whose result, with some more added, is what it gives.
struct Site {
  block: usize,
  /// Which instruction the call is.
  inst: usize,
  args: Vec<Var>,
  /// What's added.
  terms: Vec<Term>,
}

struct Term {
  value: Var,
  /// The constant it is, if that's made after the call.
  constant: Option<Inst>,
  /// The block that stops the program where adding it overflows.
  stop: usize,
}

struct Found {
  sites: Vec<Site>,
  /// A block that stops the program for a sum that overflows.
  stop: usize,
}

fn find(func: &Function) -> Option<Found> {
  let whole = matches!(func.ret, Kind::Num(t) if t.is_int());
  if !whole || func.coroutine {
    return None;
  }
  let itself = |i: &Inst| matches!(&i.op, Op::Call { func: f, .. } if *f == func.name);
  if !func.blocks.iter().any(|b| b.insts.iter().any(itself)) {
    return None;
  }
  let mut defined = HashMap::new();
  for (b, block) in func.blocks.iter().enumerate() {
    let insts = block.insts.iter().enumerate();
    defined.extend(insts.filter_map(|(i, inst)| Some((inst.dest?, (b, i)))));
  }
  let mut sites = Vec::new();
  for b in func.reverse_postorder() {
    let b = b.0 as usize;
    // (Only the last can be: the ones before have it after them.)
    if let Some(i) = func.blocks[b].insts.iter().rposition(itself) {
      sites.extend(site(func, &defined, b, i));
    }
  }
  let mut stops = sites.iter().flat_map(|s| &s.terms).map(|t| t.stop);
  let stop = stops.next()?;
  // (Another addition, or one of another call, is somewhere else.)
  if !stops.all(|s| says_the_same(&func.blocks[s], &func.blocks[stop])) {
    return None;
  }
  let ranges = when_called(func)?;
  let least = |b: usize, v: Var| ranges.at(b, v).range().map_or(-1, |r| r.lo);
  let from_0 = sites.iter().all(|s| {
    let gives = func.blocks[s.block].insts[s.inst].dest;
    let constant = |t: &Term| t.constant.is_some();
    gives.is_some_and(|v| least(s.block, v) >= 0)
      && s.terms.iter().all(|t| {
        let at = if constant(t) {
          defined[&t.value].0
        } else {
          s.block
        };
        least(at, t.value) >= 0
      })
  });
  from_0.then_some(Found { sites, stop })
}

/// Whether two blocks that stop the program do so with the same message, at the same place.
pub(super) fn says_the_same(a: &Block, b: &Block) -> bool {
  let said = |b: &Block| match (&b.insts[..], &b.term) {
    ([message], Terminator::Fail(_, at)) => Some((message.op.clone(), *at)),
    _ => None,
  };
  said(a).is_some() && said(a) == said(b)
}

/// The call at `inst` of `block`, if all that's done after it is to add to what it gives and
/// return that.
fn site(
  func: &Function,
  defined: &HashMap<Var, (usize, usize)>,
  block: usize,
  inst: usize,
) -> Option<Site> {
  let call = &func.blocks[block].insts[inst];
  let Op::Call { args, .. } = &call.op else {
    return None;
  };
  let mut sum = call.dest?;
  let mut terms: Vec<Term> = Vec::new();
  let mut constants: HashMap<Var, &Inst> = HashMap::new();
  // The check whose addition comes next, and where it goes if that overflows.
  let mut check: Option<(Var, Var)> = None;
  let mut fits: Option<Var> = None;
  let (mut b, mut from) = (block, inst + 1);
  // (Each block once: a loop isn't gone round.)
  for _ in 0..func.blocks.len() {
    for i in &func.blocks[b].insts[from..] {
      match (&i.op, i.dest) {
        (Op::NumConst(_), Some(dest)) => {
          constants.insert(dest, i);
        }
        (Op::ArithOk(ArithOp::Add, x, y), Some(dest)) if check.is_none() => {
          let other = match (*x == sum, *y == sum) {
            (true, false) => *y,
            (false, true) => *x,
            _ => return None,
          };
          check = Some((*x, *y));
          fits = Some(dest);
          let constant = constants.get(&other).map(|i| (*i).clone());
          if constant.is_none() && after(func, defined, other, block, inst) {
            return None;
          }
          terms.push(Term {
            value: other,
            constant,
            stop: usize::MAX,
          });
        }
        (Op::Arith(ArithOp::Add, x, y), Some(dest)) if check == Some((*x, *y)) => {
          // (Checked, and gone on from.)
          if fits.is_some() {
            return None;
          }
          check = None;
          sum = dest;
        }
        _ => return None,
      }
    }
    match &func.blocks[b].term {
      Terminator::Ret(v) if *v == sum && check.is_none() => {
        return Some(Site {
          block,
          inst,
          args: args.clone(),
          terms,
        });
      }
      Terminator::Branch {
        cond,
        then,
        otherwise,
      } if Some(*cond) == fits && then.args.is_empty() && otherwise.args.is_empty() => {
        // (A message, and stopping with it.)
        let stop = func.block(otherwise.block);
        match (&stop.insts[..], &stop.term) {
          ([message], Terminator::Fail(v, _)) if message.dest == Some(*v) => {}
          _ => return None,
        }
        terms.last_mut()?.stop = otherwise.block.0 as usize;
        fits = None;
        b = then.block.0 as usize;
      }
      Terminator::Jump(to) if check.is_none() => {
        let given = to.args.iter().position(|a| *a == sum)?;
        let next = func.block(to.block);
        // (What else it's given isn't what's returned, so it'd be for something done there.)
        if to.args.len() != 1 || !next.insts.is_empty() {
          return None;
        }
        sum = next.params[given];
        b = to.block.0 as usize;
      }
      _ => return None,
    }
    from = 0;
  }
  None
}

/// Whether `v` is only given a value after the instruction `inst` of `block`, or might be. What
/// the call's result is added to was worked out before it if it's in a block that dominates
/// its, and it does if it isn't in one that's only come to from it.
pub(super) fn after(
  func: &Function,
  defined: &HashMap<Var, (usize, usize)>,
  v: Var,
  block: usize,
  inst: usize,
) -> bool {
  if let Some((b, i)) = defined.get(&v) {
    if *b == block {
      return *i >= inst;
    }
  }
  if func.params.contains(&v) || func.blocks[block].params.contains(&v) {
    return false;
  }
  let order = func.reverse_postorder();
  let above = func.immediate_dominators(&order);
  let mut up = above[block];
  while let Some(b) = up {
    if defined.get(&v).is_some_and(|(at, _)| *at == b) || func.blocks[b].params.contains(&v) {
      return false;
    }
    up = above[b];
  }
  true
}

/// `func`'s values, whatever it's called with, where what a call of itself gives is what it can
/// be given what those pass: `fib(n - 1)` is only come to with `n` at least 2, and `fib` of
/// anything from 0 is from 0.
pub(super) fn when_called(func: &Function) -> Option<Ranges<'_>> {
  let any: Vec<Value> = func
    .params
    .iter()
    .map(|p| Value::any(func.kind(*p)))
    .collect();
  let mut args = vec![Value::Never; any.len()];
  let mut gives = Value::Never;
  for round in 0..12 {
    let mut new = Ranges::new(func, &any, &gives)?.calls_itself_with();
    let within = Ranges::new(func, &args, &gives)?.calls_itself_with();
    for ((new, within), old) in new.iter_mut().zip(&within).zip(&args) {
      *new = old.join(new).join(within);
      if round > 2 {
        *new = old.widen(new);
      }
    }
    let mut now = gives.join(&Ranges::new(func, &new, &gives)?.ret);
    if round > 2 {
      now = gives.widen(&now);
    }
    if new == args && now == gives {
      return Ranges::new(func, &any, &gives);
    }
    (args, gives) = (new, now);
  }
  None
}

fn rewrite(func: &mut Function, Found { sites, stop }: Found) {
  let ret = func.ret;
  let stop = func.blocks[stop].clone();
  let stops: Vec<Vec<Block>> = sites
    .iter()
    .map(|s| {
      let stops = s.terms.iter().map(|t| func.blocks[t.stop].clone());
      stops.collect()
    })
    .collect();
  let mut edit = Edit { func };

  // Its parameters that change, and the total.
  let args: Vec<&[Var]> = sites.iter().map(|s| &s.args[..]).collect();
  let changed = changing(edit.func, &args);
  let start = edit.start(&changed);
  let total = edit.var(ret);
  edit.func.blocks[start.0 as usize].params.push(total);
  let moved = |b: usize| if b == 0 { start.0 as usize } else { b };
  let zero = edit.var(ret);
  edit.func.blocks[0].insts.push(Inst {
    dest: Some(zero),
    op: Op::NumConst(Num::Int(0)),
    at: None,
  });
  if let Terminator::Jump(first) = &mut edit.func.blocks[0].term {
    first.args.push(zero);
  }

  // Anything else that's returned, with the total added.
  let returns: Vec<usize> = (0..edit.func.blocks.len())
    .filter(|b| matches!(edit.func.blocks[*b].term, Terminator::Ret(_)))
    .collect();
  for b in returns {
    let Terminator::Ret(v) = edit.func.blocks[b].term else {
      continue;
    };
    let (sum, end) = edit.add(b, total, v, &stop, None);
    edit.func.blocks[end].term = Terminator::Ret(sum);
  }

  for (site, stops) in sites.iter().zip(&stops) {
    let b = moved(site.block);
    let call = edit.func.blocks[b].insts[site.inst].clone();
    edit.func.blocks[b].insts.truncate(site.inst);
    let (mut sum, mut end) = (total, b);
    for (term, stop) in site.terms.iter().zip(stops) {
      let value = match &term.constant {
        Some(constant) => {
          let dest = edit.var(ret);
          edit.func.blocks[end].insts.push(Inst {
            dest: Some(dest),
            ..constant.clone()
          });
          dest
        }
        None => term.value,
      };
      (sum, end) = edit.add(end, sum, value, stop, Some(&call));
    }
    let mut args: Vec<Var> = changed.iter().map(|i| site.args[*i]).collect();
    args.push(sum);
    edit.func.blocks[end].term = Terminator::Jump(Target { block: start, args });
  }
  edit.func.drop_unreachable();
}

/// Which of `func`'s parameters aren't passed on as they are by one of the calls of itself with
/// these arguments.
fn changing(func: &Function, calls: &[&[Var]]) -> Vec<usize> {
  let same = |i: usize| calls.iter().all(|args| args[i] == func.params[i]);
  (0..func.params.len()).filter(|i| !same(*i)).collect()
}

/// An async function that ends by waiting for itself, as a loop. `keep(asks, next).await` last of
/// all has nothing to do after it, but as a call it leaves its own task waiting for the new one, and
/// that for the one after. A task that answers whatever comes, for as long as the program runs,
/// would take more memory with each one.
///
/// It stops where it did if it's cancelled: the first `await` that finds out is one in the new
/// round, rather than one of a task it started.
pub(crate) fn loop_awaits(program: &mut Program) {
  for func in &mut program.functions {
    if !func.coroutine {
      continue;
    }
    let sites: Vec<(usize, Vec<Var>)> = (0..func.blocks.len())
      .filter_map(|b| Some((b, awaits_itself(func, b)?)))
      .collect();
    if sites.is_empty() {
      continue;
    }
    let args: Vec<&[Var]> = sites.iter().map(|(_, args)| &args[..]).collect();
    let changed = changing(func, &args);
    let mut edit = Edit { func };
    let start = edit.start(&changed);
    for (b, args) in &sites {
      let b = if *b == 0 { start.0 as usize } else { *b };
      let block = &mut edit.func.blocks[b];
      // (The call, and what waits for it.)
      let call = |i: &Inst| matches!(i.op, Op::Call { .. });
      let at = block.insts.iter().rposition(call).expect("the call");
      block.insts.truncate(at);
      let args = changed.iter().map(|i| args[*i]).collect();
      block.term = Terminator::Jump(Target { block: start, args });
    }
    edit.func.drop_unreachable();
  }
}

/// What `func` calls itself with, if `block` ends with that, waiting for it, and returning what it
/// gives.
fn awaits_itself(func: &Function, block: usize) -> Option<Vec<Var>> {
  let insts = &func.blocks[block].insts;
  let call = insts.iter().rposition(|i| match &i.op {
    Op::Call { func: f, .. } => *f == func.name,
    _ => false,
  })?;
  let Op::Call { args, .. } = &insts[call].op else {
    return None;
  };
  let task = insts[call].dest?;
  let (mut b, mut given) = match (&insts[call + 1..], &func.blocks[block].term) {
    ([wait], _) if matches!(wait.op, Op::Await(t) if t == task) => (block, wait.dest?),
    // In a program that cancels: whether to leave is asked before there's a result.
    (
      [wait, asked],
      Terminator::Branch {
        cond,
        then,
        otherwise,
      },
    ) if matches!(wait.op, Op::Suspend(t) if t == task)
      && matches!(asked.op, Op::Stopped(t) if t == task)
      && asked.dest == Some(*cond) =>
    {
      let leave = func.block(then.block);
      if !leave.insts.is_empty() || !matches!(leave.term, Terminator::Cancelled) {
        return None;
      }
      match &func.block(otherwise.block).insts[..] {
        [result] if matches!(result.op, Op::TaskResult(t) if t == task) => {
          (otherwise.block.0 as usize, result.dest?)
        }
        _ => return None,
      }
    }
    _ => return None,
  };
  // (Each block once: a loop isn't gone round.)
  for _ in 0..func.blocks.len() {
    match &func.blocks[b].term {
      Terminator::Ret(v) if *v == given => return Some(args.clone()),
      Terminator::Jump(to) if to.args == [given] => {
        let next = func.block(to.block);
        if !next.insts.is_empty() {
          return None;
        }
        given = next.params[0];
        b = to.block.0 as usize;
      }
      _ => return None,
    }
  }
  None
}

struct Edit<'f> {
  func: &'f mut Function,
}

impl Edit<'_> {
  /// The function's start as a block to go back to, which it gives. That one's parameters are the
  /// function's `changed` ones, and the function has new ones, which its first block passes on.
  fn start(&mut self, changed: &[usize]) -> BlockId {
    let start = self.block();
    let mut params = Vec::new();
    for i in changed {
      let old = self.func.params[*i];
      let info = self.func.vars[old.0 as usize].clone();
      self.func.vars.push(info);
      self.func.params[*i] = Var(self.func.vars.len() as u32 - 1);
      params.push(old);
    }
    let first = std::mem::replace(&mut self.func.blocks[0], Block::empty());
    self.func.blocks[start.0 as usize] = Block { params, ..first };
    let args = changed.iter().map(|i| self.func.params[*i]).collect();
    self.func.blocks[0].term = Terminator::Jump(Target { block: start, args });
    start
  }

  fn var(&mut self, kind: Kind) -> Var {
    self.func.vars.push(VarInfo { kind, name: None });
    Var(self.func.vars.len() as u32 - 1)
  }

  fn block(&mut self) -> BlockId {
    self.func.blocks.push(Block::empty());
    BlockId(self.func.blocks.len() as u32 - 1)
  }

  /// `x + y` at the end of block `b`: the sum, and the block it goes on in. It stops the
  /// program as the block `stop` did if that overflows, having made `call` if there's one.
  fn add(&mut self, b: usize, x: Var, y: Var, stop: &Block, call: Option<&Inst>) -> (Var, usize) {
    let kind = self.func.ret;
    let (fits, sum) = (self.var(Kind::Bool), self.var(kind));
    let (then, otherwise) = (self.block(), self.block());
    let inst = |dest, op| Inst {
      dest: Some(dest),
      op,
      at: None,
    };
    let block = &mut self.func.blocks[b];
    block
      .insts
      .push(inst(fits, Op::ArithOk(ArithOp::Add, x, y)));
    block.term = Terminator::Branch {
      cond: fits,
      then: Target {
        block: then,
        args: Vec::new(),
      },
      otherwise: Target {
        block: otherwise,
        args: Vec::new(),
      },
    };
    self.func.blocks[then.0 as usize]
      .insts
      .push(inst(sum, Op::Arith(ArithOp::Add, x, y)));
    let mut stop = stop.clone();
    if let Terminator::Fail(message, _) = &mut stop.term {
      *message = self.var(Kind::Str);
      stop.insts[0].dest = Some(*message);
    }
    if let Some(call) = call {
      let dest = Some(self.var(kind));
      let call = Inst {
        dest,
        ..call.clone()
      };
      stop.insts.insert(0, call);
    }
    self.func.blocks[otherwise.0 as usize] = stop;
    (sum, then.0 as usize)
  }
}
