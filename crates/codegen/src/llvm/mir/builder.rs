//! Building a [`Function`] one instruction at a time, the way lowering does: create
//! variables and blocks, append to the current block, end it with a terminator.

use super::{Block, BlockId, Function, Inst, Kind, Op, Place, Target, Terminator, Var, VarInfo};

#[derive(Clone)]
pub(crate) struct FunctionBuilder {
  func: Function,
  current: BlockId,
  /// The place the instructions made now are lowered from.
  at: Option<Place>,
  /// Whether to say where each source name is bound (`Op::DebugBind`), for debuggers.
  binds: bool,
  /// What each array and map that has let go of an element (`__emptied`) was before.
  emptied: Vec<(Var, Var)>,
}

impl FunctionBuilder {
  /// A function named `name` returning `ret`, positioned at its (empty) entry block.
  pub(crate) fn new(name: impl Into<String>, ret: Kind) -> Self {
    let func = Function {
      name: name.into(),
      params: Vec::new(),
      ret,
      vars: Vec::new(),
      blocks: vec![Block {
        params: Vec::new(),
        insts: Vec::new(),
        term: Terminator::Unset,
      }],
      coroutine: false,
      at: None,
      wide: None,
      from_narrow: false,
    };
    Self {
      func,
      current: BlockId(0),
      at: None,
      binds: false,
      emptied: Vec::new(),
    }
  }

  /// Say where each source name is bound, for debuggers (see `bind`).
  pub(crate) fn set_binds(&mut self, on: bool) {
    self.binds = on;
  }

  /// Puts `name` in `scope` as `v`, and with debug variables, says that it's `v` from here.
  pub(crate) fn bind(&mut self, scope: &mut super::lower::Scope, name: &str, v: Var) {
    scope.insert(name.to_string(), v);
    // (Not the names lowering makes up, `__ds_destructure0`: they aren't the program's.)
    if self.binds && !name.starts_with("__ds_") {
      self.emit_void(Op::DebugBind(name.to_string(), v));
    }
  }

  /// Makes `at` the place of the instructions made from now on, and returns the place
  /// before. `None` keeps the place before.
  pub(crate) fn set_place(&mut self, at: Option<Place>) -> Option<Place> {
    match at {
      Some(_) => std::mem::replace(&mut self.at, at),
      None => self.at,
    }
  }

  /// The place of the instructions made now.
  pub(crate) fn place(&self) -> Option<Place> {
    self.at
  }

  /// Puts back a place [`set_place`](Self::set_place) returned.
  pub(crate) fn restore_place(&mut self, at: Option<Place>) {
    self.at = at;
  }

  /// Stops the program with `message` (`Terminator::Fail`), saying it failed at the place
  /// of the code being lowered.
  pub(crate) fn fail(&mut self, message: Var) {
    let at = self.at;
    self.terminate(Terminator::Fail(message, at));
  }

  /// Notes where the function's body is written.
  pub(crate) fn set_function_place(&mut self, at: Option<Place>) {
    self.func.at = at;
    if self.at.is_none() {
      self.at = at;
    }
  }

  /// A new variable of `kind`, with an optional source name.
  pub(crate) fn var(&mut self, kind: Kind, name: Option<&str>) -> Var {
    self.func.vars.push(VarInfo {
      kind,
      name: name.map(str::to_string),
    });
    Var(self.func.vars.len() as u32 - 1)
  }

  /// What makes `v`, if that's an instruction there is already.
  pub(crate) fn made(&self, v: Var) -> Option<&Op> {
    let mut insts = self.func.blocks.iter().rev().flat_map(|b| &b.insts);
    insts.find(|i| i.dest == Some(v)).map(|i| &i.op)
  }

  /// Add a function parameter.
  /// The kinds of the parameters so far.
  pub(crate) fn param_kinds(&self) -> Vec<Kind> {
    self.func.params.iter().map(|p| self.kind(*p)).collect()
  }

  pub(crate) fn param(&mut self, kind: Kind, name: Option<&str>) -> Var {
    let v = self.var(kind, name);
    self.func.params.push(v);
    v
  }

  /// A new, empty block (not yet current).
  pub(crate) fn block(&mut self) -> BlockId {
    self.func.blocks.push(Block {
      params: Vec::new(),
      insts: Vec::new(),
      term: Terminator::Unset,
    });
    BlockId(self.func.blocks.len() as u32 - 1)
  }

  /// Add a parameter to `block`: a value its predecessors pass in.
  pub(crate) fn block_param(&mut self, block: BlockId, kind: Kind, name: Option<&str>) -> Var {
    let v = self.var(kind, name);
    self.func.blocks[block.0 as usize].params.push(v);
    v
  }

  /// Make `block` the one instructions are appended to.
  pub(crate) fn switch_to(&mut self, block: BlockId) {
    self.current = block;
  }

  pub(crate) fn current(&self) -> BlockId {
    self.current
  }

  /// Whether the current block already has its terminator.
  pub(crate) fn is_terminated(&self) -> bool {
    !matches!(
      self.func.blocks[self.current.0 as usize].term,
      Terminator::Unset
    )
  }

  /// Append `op`, defining a new variable of `kind`.
  pub(crate) fn emit(&mut self, kind: Kind, op: Op) -> Var {
    let dest = self.var(kind, None);
    self.push(Some(dest), op);
    dest
  }

  /// Append `op`, which produces no value.
  pub(crate) fn emit_void(&mut self, op: Op) {
    self.push(None, op);
  }

  fn push(&mut self, dest: Option<Var>, op: Op) {
    debug_assert!(!self.is_terminated(), "appending to a terminated block");
    self.func.blocks[self.current.0 as usize].insts.push(Inst {
      dest,
      op,
      at: self.at,
    });
  }

  /// Give `var` a source name (for printing).
  pub(crate) fn name(&mut self, var: Var, name: &str) {
    self.func.vars[var.0 as usize].name = Some(name.to_string());
  }

  /// Change `var`'s kind: a loop's result, once its body shows what an empty array
  /// accumulator becomes.
  pub(crate) fn set_kind(&mut self, var: Var, kind: Kind) {
    self.func.vars[var.0 as usize].kind = kind;
  }

  /// Make `var`, an array written out with nothing in it (or one reserved, with nothing
  /// written in it yet), one of kind `arr`.
  pub(crate) fn retype_empty_array(&mut self, var: Var, arr: usize) {
    let made = self
      .func
      .blocks
      .iter_mut()
      .flat_map(|b| &mut b.insts)
      .find(|i| i.dest == Some(var));
    if let Some(Inst { op, .. }) = made {
      if let Op::MakeArray { arr: made, elems } = op {
        debug_assert!(elems.is_empty());
        *made = arr;
      } else {
        debug_assert!(matches!(op, Op::ArrayReserve(_)));
      }
      self.set_kind(var, Kind::Array(arr));
    }
  }

  pub(crate) fn kind(&self, var: Var) -> Kind {
    self.func.kind(var)
  }

  /// `emptied` is `whole` without its hold on one element, which is only to be set.
  pub(crate) fn note_emptied(&mut self, emptied: Var, whole: Var) {
    if emptied != whole {
      self.emptied.push((emptied, whole));
    }
  }

  /// The array or map `var`, or if it has let go of an element, what it was before: one whose
  /// elements can all be read, to convert them.
  pub(crate) fn whole(&self, var: Var) -> Var {
    let whole = self.emptied.iter().find(|(emptied, _)| *emptied == var);
    whole.map_or(var, |(_, whole)| *whole)
  }

  /// The instruction that defined `var`, if one did (rather than a parameter).
  pub(crate) fn defined_by(&self, var: Var) -> Option<&Op> {
    self
      .func
      .blocks
      .iter()
      .flat_map(|b| &b.insts)
      .find(|i| i.dest == Some(var))
      .map(|i| &i.op)
  }

  /// What the call that made `var` was given, with the call taken back: where it's the last thing
  /// done so far, of one argument, and `is` says so of the function's name.
  pub(crate) fn take_back(&mut self, var: Var, is: impl Fn(&str) -> bool) -> Option<Var> {
    let insts = &mut self.func.blocks[self.current.0 as usize].insts;
    let last = insts.last().filter(|inst| inst.dest == Some(var))?;
    let Op::Call { func, args } = &last.op else {
      return None;
    };
    let [given] = args[..] else {
      return None;
    };
    if !is(func) {
      return None;
    }
    insts.pop();
    Some(given)
  }

  /// What each block that goes to the one with the parameter `var` gives for it, and the block
  /// it's from. `None` if `var` isn't a block's parameter.
  pub(crate) fn given_for(&self, var: Var) -> Option<Vec<(BlockId, Var)>> {
    let mut blocks = self.func.blocks.iter().enumerate();
    let (block, at) = blocks.find_map(|(i, b)| {
      let at = b.params.iter().position(|p| *p == var)?;
      Some((BlockId(i as u32), at))
    })?;
    let mut given = Vec::new();
    for (i, b) in self.func.blocks.iter().enumerate() {
      for target in b.term.targets() {
        if target.block == block {
          given.push((BlockId(i as u32), target.args[at]));
        }
      }
    }
    Some(given)
  }

  /// Opens a block that has ended again, for more instructions, and gives how it ended.
  pub(crate) fn reopen(&mut self, block: BlockId) -> Terminator {
    self.current = block;
    let term = &mut self.func.blocks[block.0 as usize].term;
    std::mem::replace(term, Terminator::Unset)
  }

  /// End the current block.
  pub(crate) fn terminate(&mut self, term: Terminator) {
    debug_assert!(!self.is_terminated(), "block terminated twice");
    self.func.blocks[self.current.0 as usize].term = term;
  }

  pub(crate) fn ret(&mut self, value: Var) {
    self.terminate(Terminator::Ret(value));
  }

  pub(crate) fn jump(&mut self, block: BlockId, args: Vec<Var>) {
    self.terminate(Terminator::Jump(Target { block, args }));
  }

  pub(crate) fn branch(
    &mut self,
    cond: Var,
    then: (BlockId, Vec<Var>),
    otherwise: (BlockId, Vec<Var>),
  ) {
    self.terminate(Terminator::Branch {
      cond,
      then: Target {
        block: then.0,
        args: then.1,
      },
      otherwise: Target {
        block: otherwise.0,
        args: otherwise.1,
      },
    });
  }

  /// Make this function a coroutine (it contains `await`).
  pub(crate) fn set_coroutine(&mut self) {
    self.func.coroutine = true;
  }

  /// Whether it's the program's top level.
  pub(crate) fn is_top_level(&self) -> bool {
    self.func.name == "main"
  }

  pub(crate) fn is_coroutine(&self) -> bool {
    self.func.coroutine
  }

  /// The function built. Blocks nothing reaches are emptied: lowering goes on in one after
  /// the program has stopped (an element of `[]`), where it may use values that the blocks
  /// that do run hold.
  pub(crate) fn finish(mut self) -> Function {
    let mut reached = vec![false; self.func.blocks.len()];
    let mut next = vec![BlockId(0)];
    while let Some(BlockId(i)) = next.pop() {
      if !std::mem::replace(&mut reached[i as usize], true) {
        next.extend(
          self.func.blocks[i as usize]
            .term
            .targets()
            .iter()
            .map(|t| t.block),
        );
      }
    }
    for (block, reached) in self.func.blocks.iter_mut().zip(reached) {
      if !reached {
        block.insts.clear();
        block.term = Terminator::Abort;
      }
    }
    // Number constants and conversions nothing reads (a literal converted to another number
    // type while lowering leaves the one it was): gone, until none is left.
    loop {
      let used: std::collections::HashSet<Var> = self
        .func
        .blocks
        .iter()
        .flat_map(|b| {
          b.insts
            .iter()
            .flat_map(|i| i.op.operands())
            .chain(b.term.operands())
        })
        .collect();
      let mut removed = false;
      for block in self.func.blocks.iter_mut() {
        let before = block.insts.len();
        block.insts.retain(|i| {
          !matches!(i.op, Op::NumConst(_) | Op::Number(_) | Op::Convert(_))
            || i.dest.is_some_and(|d| used.contains(&d))
        });
        removed |= block.insts.len() != before;
      }
      if !removed {
        break;
      }
    }
    self.func
  }
}
