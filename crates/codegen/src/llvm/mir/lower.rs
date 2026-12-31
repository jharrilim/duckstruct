//! Lowering the typed HIR to MIR: deciding every value's kind, which function versions
//! exist, and what folds to a constant. Emission then only translates.
//!
//! Function versions are lowered on first use, one per combination of argument kinds
//! (and, for closures, per function shape). A version whose return kind the type checker didn't pin down is
//! lowered to find out: a recursive call met along the way assumes a number, and if the
//! body turns out to return something else, it is lowered again knowing that.

use std::collections::{HashMap, HashSet};

use hir::ty::HELD;
use tycheck::typed_hir::NumTy;
use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{
    holds_any_number, ArrayTy, BinaryOp, ForeignArg, FunctionDef, Operator, Ty, TypeTest,
    TypedCaseStep, TypedExpr, TypedStmt, UnaryOp, NEGATE,
  },
  vectors::{mask_item, vector_item, vector_leaf},
  TyCheck,
};

use super::ranges::Range;
use super::{
  ArithOp, AudioOp, BigOp, BlockId, CmpOp, CompressOp, CryptoOp, Function, FunctionBuilder, Global,
  GlobalInit, Kind, MessagePart, NetOp, Op, Program, SqliteOp, Var, WindowOp,
};
use crate::llvm::{FuncShape, LlvmGenerator, Shape};

mod channels;
mod json;
mod literals;
mod maps;
mod text;
mod threads;
mod vectors;

use maps::MAP_IMPLS;

/// A field of a C struct: its name, where it is from the struct's start, and its layout.
type CFieldAt = (String, u64, hir::CField);

/// Local variables in scope: name to SSA variable. Blocks clone it, so `let`s are only
/// visible after them in their own block.
pub(super) type Scope = HashMap<String, Var>;

/// Functions defined in blocks: name to definition.
type LocalFunctions = std::rc::Rc<HashMap<String, TypedDatabaseIdx>>;

/// Functions a block defines that call each other (directly or through one another) and
/// capture what the block defines. None captures another, which would make a reference
/// cycle: each captures what any of them uses (`captures`), and a member's body makes the
/// closures of the others it uses from those.
#[derive(Debug)]
struct Group {
  /// Each member's name and definition.
  members: Vec<(String, TypedDatabaseIdx)>,
  /// What any member refers to, other than the members and its own parameters (sorted).
  captures: Vec<String>,
}

/// Part of a message for a program stopping partway (`Lowerer::fail`).
enum Piece<'a> {
  Text(&'a str),
  /// A number, written as `print` writes it.
  Number(Var),
}

/// How many versions of one function may be lowered within each other (each calling the next
/// with values of other kinds) before it's taken to have no end of them.
const MAX_NESTED_VERSIONS: usize = 32;

/// Before the place in an error that has one (`Lowerer::with_place`).
const PLACED: &str = " (at ";

struct Lowerer<'g, 't> {
  generator: &'g LlvmGenerator<'t>,
  /// The globals' kinds: those `global_kinds` has, and for the rest what their types say.
  globals: HashMap<String, Kind>,
  global_kinds: &'g GlobalKinds,
  functions: Vec<Function>,
  /// The kinds (by `Kind::code`) there's a function writing values of: see `text.rs`.
  text_functions: HashSet<String>,
  /// What each function with a declared result declares, by its body.
  declared_results: HashMap<TypedDatabaseIdx, &'t Ty>,
  /// Return kinds of versions lowered (or being lowered with a known return kind).
  ret_kinds: HashMap<String, Kind>,
  /// Versions being lowered whose return kind isn't known yet.
  in_progress: HashSet<String>,
  /// How many versions of each function, by its body, are being lowered within each other.
  nested: HashMap<TypedDatabaseIdx, usize>,
  /// The error for a function with no end of versions, once one's been found: nothing more is
  /// lowered then.
  endless: Option<String>,
  /// What recursive calls assumed versions in progress return: what the function's type
  /// says, or a number, unless a conditional showed otherwise (see `provisional`).
  assumed: HashMap<String, Kind>,
  /// What versions that were forgotten (`forget_callers`) returned: the first to assume when
  /// they're lowered again.
  returned: HashMap<String, Kind>,
  /// A version lowered as if its recursive calls never came back, to learn what it returns
  /// without them (`returns_without_recursion`).
  without_recursion: Option<String>,
  /// The versions that never come back, by their names: each run stops the program.
  endings: HashSet<String>,
  /// For each function being lowered (innermost last): the variables holding the result
  /// of a recursive call whose kind was assumed, and the version called. A conditional
  /// joining one with another kind gives it that kind, as the type checker does.
  provisional: Vec<HashMap<Var, String>>,
  /// The functions of the blocks around what's being lowered (by name), defined with
  /// `f name(...)` or `let name = f(...) ...`: what a name means where it isn't in scope,
  /// as a function that captures nothing isn't given a closure of itself or the others.
  local_functions: LocalFunctions,
  /// What `local_functions` is for the body of each function made in a block or another
  /// function, by that body: those around its definition, not around a call to it.
  functions_around: HashMap<TypedDatabaseIdx, LocalFunctions>,
  /// Functions of the blocks being lowered not made yet, as they use something the block
  /// defines further down: by definition, what they still wait for (see `block_needs`).
  unmade: HashMap<TypedDatabaseIdx, Vec<String>>,
  /// The group of each block function in one (see `Group`), by its definition.
  groups: HashMap<TypedDatabaseIdx, std::rc::Rc<Group>>,
  /// Lowering a blocking version (for `sync`): calls to async functions call their
  /// blocking versions, which give values rather than tasks.
  blocking: bool,
  /// Whether the program has any maps.
  has_maps: bool,
  /// For each function version being lowered (innermost last), the blocks where a `?`
  /// failed and what failed: returned once the body's result kind is known.
  early_returns: Vec<Vec<(BlockId, Var)>>,
  /// In the function being lowered, the `with let`s around what's being lowered, innermost
  /// last: the call that closes each, and the names it uses.
  closings: Vec<(TypedDatabaseIdx, Scope)>,
  /// The coroutines made for async `file::read` and `file::write` calls, by name (one per
  /// result kind).
  file_coroutines: HashSet<String>,
  /// Boxes `can_coerce` is deciding about, assumed to convert while it looks inside (a
  /// `Tree<i32>` holds `Tree<i32>`s).
  coercing: std::cell::RefCell<Vec<(Kind, Kind)>>,
  /// The loops of the function being lowered (innermost last), for their `break`s.
  loops: Vec<LoopExits>,
  /// Values lowered in a block nothing reaches, after a `break`: a branch giving one never
  /// arrives where branches join. Of the function being lowered: a `Var` is a number in
  /// its own function (`in_own_function`).
  nevers: HashSet<Var>,
  /// The kinds of numbers in arrays that were put together with others, in the order met: what
  /// a loop's array should have started as (`Lowerer::holds_both`).
  joined_numbers: Vec<(Kind, Kind)>,
  /// Expressions whose value nothing uses (statements): a plain loop there builds no
  /// array of its body's values.
  discarded: HashSet<TypedDatabaseIdx>,
  /// In a program that can cancel tasks, the expressions whose value, if it's a task, nobody
  /// will wait for.
  let_go: HashSet<TypedDatabaseIdx>,
  /// The kind of each trait method made in a block, once lowered: a closure of the block's
  /// names it uses, kept in a global (see `make_method`).
  block_methods: HashMap<TypedDatabaseIdx, Kind>,
  /// The source name of each version lowered, by LLVM name (see `Program::source_names`).
  source_names: HashMap<String, String>,
  /// The trampoline C calls for each function value (by its shape) given as each callback
  /// signature (by its number): its LLVM name.
  trampolines: HashMap<(usize, u32), String>,
  /// Those trampolines' C parameters and results (see `Program::c_functions`).
  c_functions: HashMap<String, (Vec<hir::CType>, hir::CType)>,
  /// The functions C calls by their names (`export f`).
  exported: HashSet<String>,
  /// The box each exported type (`export type`) is kept in for C, and its value's kind.
  handle_boxes: HashMap<String, (Kind, usize)>,
}

/// A loop being lowered: what a bare `break` gives (the value so far), and the blocks its
/// `break`s leave from, with their values. They jump to its exit once the loop's kind,
/// which they may widen, is known.
struct LoopExits {
  so_far: Var,
  /// How many `with let`s are around the loop: a `break` closes those inside it.
  closings: usize,
  breaks: Vec<(BlockId, Var)>,
}

/// Which `file` function a call is.
#[derive(Clone, Copy, PartialEq, Eq)]
enum FileOp {
  Read,
  Write,
  ReadBytes,
  WriteBytes,
}

impl FileOp {
  fn name(self) -> &'static str {
    match self {
      FileOp::Read => "read",
      FileOp::Write => "write",
      FileOp::ReadBytes => "read_bytes",
      FileOp::WriteBytes => "write_bytes",
    }
  }

  fn writes(self) -> bool {
    matches!(self, FileOp::Write | FileOp::WriteBytes)
  }
}

/// The built-in a linked `file` module's function stands for (`file/__read` is `read`):
/// LLVM implements these itself rather than compiling their code, which calls leaves it
/// doesn't have. (`read` calls `__read`, and so on, when it's given its path as a string, and `write`
/// without a mode too.) The module's other functions are compiled.
fn file_builtin(name: &str) -> Option<&'static str> {
  match name {
    "file/__read" => Some("read"),
    "file/__write" => Some("write"),
    "file/__read_bytes" => Some("read_bytes"),
    "file/__write_bytes" => Some("write_bytes"),
    _ => None,
  }
}

/// `k` spelled out for an error message: a task's result, a union's members and an
/// object's fields, a few levels deep.
pub(super) fn debug_kind(g: &LlvmGenerator<'_>, k: Kind, depth: usize) -> String {
  if depth > 4 {
    return k.to_string();
  }
  match k {
    Kind::Task(id) => format!("{}<{}>", k, debug_kind(g, g.task_result(id), depth + 1)),
    Kind::Array(id) => match g.array_elem(id) {
      Some(element) => format!("{}<{}>", k, debug_kind(g, element, depth + 1)),
      None => k.to_string(),
    },
    Kind::Channel(_) => match g.channel_carries(k) {
      Some(carried) => format!("{}<{}>", k, debug_kind(g, carried, depth + 1)),
      None => k.to_string(),
    },
    Kind::Union(_) => format!(
      "{}[{}]",
      k,
      g.members(k)
        .into_iter()
        .map(|m| debug_kind(g, m, depth + 1))
        .collect::<Vec<_>>()
        .join(" | ")
    ),
    Kind::Object(id) => {
      let s = g.shape(id);
      format!(
        "{}:{}{{{}}}",
        k,
        s.name.unwrap_or_default(),
        s.fields
          .into_iter()
          .map(|(n, fk)| format!("{}: {}", n, debug_kind(g, fk, depth + 1)))
          .collect::<Vec<_>>()
          .join(", ")
      )
    }
    _ => k.to_string(),
  }
}

/// Lower the whole program: globals, the functions whose parameter kinds are all known
/// (annotated parameters, say: they're lowered even if nothing calls them), and `main`.
///
/// A global's kind is told by its type before its value is lowered, as functions read it. Where
/// the value turns out to be laid out otherwise, and can't be converted (a task, whose
/// function may give more than the checker knows this call does), the program is lowered
/// again with the global of its value's kind.
pub(crate) fn lower_program(generator: &LlvmGenerator<'_>) -> Result<Program, String> {
  let kinds = GlobalKinds::default();
  for _ in 0..MAX_GLOBAL_ROUNDS {
    kinds.changed.set(false);
    let program = lower_with(generator, &kinds);
    if !kinds.changed.get() {
      return program;
    }
  }
  Err("LLVM backend: the top level's values depend on each other's layouts".to_string())
}

/// How many times a program is lowered to settle its globals' kinds: each time settles at
/// least the first that wasn't, and those after it only differ if they use it.
const MAX_GLOBAL_ROUNDS: usize = 16;

/// The kinds found for globals whose types told another, and whether any was just found.
#[derive(Default)]
struct GlobalKinds {
  found: std::cell::RefCell<HashMap<String, Kind>>,
  changed: std::cell::Cell<bool>,
}

fn lower_with<'g>(
  generator: &'g LlvmGenerator<'_>,
  global_kinds: &'g GlobalKinds,
) -> Result<Program, String> {
  let tycheck = generator.tycheck();
  let externals = generator.external_functions();
  let mut lowerer = Lowerer {
    generator,
    global_kinds,
    globals: HashMap::new(),
    functions: Vec::new(),
    text_functions: HashSet::new(),
    declared_results: tycheck.declared_open_results().collect(),
    ret_kinds: HashMap::new(),
    in_progress: HashSet::new(),
    nested: HashMap::new(),
    endless: None,
    assumed: HashMap::new(),
    returned: HashMap::new(),
    without_recursion: None,
    endings: HashSet::new(),
    provisional: Vec::new(),
    local_functions: LocalFunctions::default(),
    functions_around: HashMap::new(),
    unmade: HashMap::new(),
    groups: HashMap::new(),
    blocking: false,
    has_maps: tycheck
      .ty_db
      .exprs()
      .any(|e| matches!(e, TypedExpr::Map { .. })),
    early_returns: Vec::new(),
    closings: Vec::new(),
    file_coroutines: HashSet::new(),
    coercing: std::cell::RefCell::new(Vec::new()),
    loops: Vec::new(),
    nevers: HashSet::new(),
    joined_numbers: Vec::new(),
    discarded: HashSet::new(),
    let_go: HashSet::new(),
    block_methods: HashMap::new(),
    source_names: HashMap::new(),
    trampolines: HashMap::new(),
    c_functions: HashMap::new(),
    exported: HashSet::new(),
    handle_boxes: HashMap::new(),
  };
  // Whether any impl in a block uses the block's names.
  let in_blocks = tycheck
    .trait_impls()
    .iter()
    .any(|(_, _, method, ..)| tycheck.uses_block_names(method));
  let mut globals = Vec::new();
  let mut main_steps: Vec<(Option<String>, TypedDatabaseIdx)> = Vec::new();
  let mut eager: Vec<(String, TypedDatabaseIdx, Vec<Kind>)> = Vec::new();

  for (name, stmt) in tycheck.ty_db.defs_iter() {
    if let (true, TypedStmt::VariableDef { value, .. } | TypedStmt::Expr(value)) = (in_blocks, stmt)
    {
      // Its methods' kinds, for what calls them from here on. Failing that (it may need
      // the kind of a global further down), once all the globals' are known.
      if lowerer.makes_methods(value) {
        let _ = lowerer.probe_methods(stmt);
      }
    }
    match stmt {
      TypedStmt::VariableDef { value, .. } => {
        if externals.contains_key(name) {
          continue;
        }
        let expr = tycheck.ty_db.expr(value);
        // `let f = f(x) = ...` defines a function: no global.
        if matches!(expr, TypedExpr::FunctionDef(_)) {
          continue;
        }
        let (kind, init) = match expr {
          TypedExpr::Number { ty, val: Some(v) } => {
            let t = tycheck::typed_hir::settle(*ty, Some(*v));
            match Kind::number(t) {
              Kind::Number => (Kind::Number, GlobalInit::Number(v.as_f64())),
              kind => (kind, GlobalInit::Num(v.cast(t))),
            }
          }
          TypedExpr::Boolean { val: Some(b) } => (Kind::Bool, GlobalInit::Bool(*b)),
          other => {
            let found = global_kinds.found.borrow().get(name).copied();
            let kind = match (found, other.ty()) {
              (Some(found), _) => found,
              (None, Ty::String(_)) => Kind::Str,
              (None, ty) => match generator.kind_from_ty(&ty) {
                Some(kind) => kind,
                // The type doesn't say (a function value, an object holding one): lower
                // the value once, in a builder that's then thrown away, to see what it is.
                // `main` computes it for real. Earlier globals' kinds are known by now.
                None => lowerer.probe_kind(value).unwrap_or(Kind::Number),
              },
            };
            main_steps.push((Some(name.clone()), *value));
            (kind, GlobalInit::Zero)
          }
        };
        lowerer.globals.insert(name.clone(), kind);
        globals.push(Global {
          name: name.clone(),
          kind,
          init,
        });
      }
      TypedStmt::FunctionDef { value, .. } => {
        if externals.contains_key(name)
          || (file_builtin(name).is_some() && externals.contains_key("file/read"))
        {
          continue;
        }
        // What gives a default in the prelude: only where something uses it.
        if tycheck.hir_db.is_prelude(name) {
          continue;
        }
        if let TypedExpr::FunctionDef(FunctionDef { params, .. }) = tycheck.ty_db.expr(value) {
          let kinds: Option<Vec<Kind>> = params
            .values()
            .map(|p| generator.kind_from_ty(&tycheck.ty_db.expr(p).ty()))
            .collect();
          if let Some(kinds) = kinds {
            eager.push((name.clone(), *value, kinds));
          }
        }
      }
      TypedStmt::Expr(expr) => main_steps.push((None, *expr)),
      TypedStmt::StructDef { .. } | TypedStmt::TraitDef { .. } | TypedStmt::ImplDef { .. } => {}
    }
  }

  if in_blocks {
    for (_, stmt) in tycheck.ty_db.defs_iter() {
      if let TypedStmt::VariableDef { value, .. } | TypedStmt::Expr(value) = stmt {
        if lowerer.makes_methods(value) {
          lowerer.probe_methods(stmt)?;
        }
      }
    }
  }

  let mut failed = None;
  for (name, value, kinds) in &eager {
    if let TypedExpr::FunctionDef(def) = tycheck.ty_db.expr(value) {
      let ret_ty = match &def.ty {
        Ty::Function { ret: Some(ret), .. } => (**ret).clone(),
        _ => Ty::Void,
      };
      if let Err(e) = lowerer.version(name, def, None, kinds, &ret_ty) {
        // (Perhaps as a global it uses has another kind, which `main` tells.)
        failed = failed.or(Some(e));
      }
    }
  }

  let main = lowerer.lower_main(&main_steps, &HashSet::new());
  let mut main = match failed {
    Some(e) => return Err(e),
    None => main?,
  };
  // The functions C calls by their names (`export f`), before what's unused is worked out.
  for export in tycheck.hir_db.exports().to_vec() {
    lowerer.lower_export(&export)?;
  }
  // A type C lets go of through an export that takes it has no `_free`.
  let freed: Vec<hir::ExportTypeSig> = tycheck.hir_db.freed_types().into_iter().cloned().collect();
  for export in freed {
    lowerer.lower_export_free(&export)?;
  }
  // A global nothing reads (each use was replaced by its known value, say), whose value
  // only computes it: `main` is made again without it, as LLVM keeps a global that holds
  // memory from `malloc` for leak checkers to find, and so the work of making it.
  let loaded = loaded_globals(lowerer.functions.iter().chain([&main]));
  let unused: HashSet<String> = main_steps
    .iter()
    .filter_map(|(name, value)| name.as_ref().map(|name| (name, value)))
    .filter(|(name, value)| !loaded.contains(name.as_str()) && tycheck.is_pure(value))
    .map(|(name, _)| name.clone())
    .collect();
  if !unused.is_empty() {
    lowerer.nevers.clear();
    main = lowerer.lower_main(&main_steps, &unused)?;
    globals.retain(|g| !unused.contains(&g.name));
  }

  let mut methods: Vec<(String, Kind)> = lowerer
    .block_methods
    .iter()
    .map(|(def, kind)| (lowerer.method_global(def), *kind))
    .collect();
  methods.sort_by(|a, b| a.0.cmp(&b.0));
  for (name, kind) in methods {
    globals.push(Global {
      name: is_made(&name),
      kind: Kind::Bool,
      init: GlobalInit::Bool(false),
    });
    globals.push(Global {
      name,
      kind,
      init: GlobalInit::Zero,
    });
  }

  threads::check_threads(generator, &lowerer.functions, &lowerer.source_names)?;
  Ok(Program {
    lent: HashMap::new(),
    globals,
    functions: lowerer.functions,
    main,
    source_names: lowerer.source_names,
    c_functions: lowerer.c_functions,
    exported: lowerer.exported,
    files: generator.debug_file_paths()?,
    main_file: generator.debug_program_file(),
  })
}

/// The names of the globals that `functions` read.
fn loaded_globals<'f>(functions: impl Iterator<Item = &'f Function>) -> HashSet<&'f str> {
  functions
    .flat_map(|f| &f.blocks)
    .flat_map(|block| &block.insts)
    .filter_map(|inst| match &inst.op {
      Op::LoadGlobal(name) => Some(name.as_str()),
      _ => None,
    })
    .collect()
}

impl Lowerer<'_, '_> {
  /// `main`: the top level's statements in order (`steps`), storing each global's value,
  /// but for the globals in `skip`, whose values aren't made.
  fn lower_main(
    &mut self,
    steps: &[(Option<String>, TypedDatabaseIdx)],
    skip: &HashSet<String>,
  ) -> Result<Function, String> {
    let tycheck = self.generator.tycheck();
    let generator = self.generator;
    let mut b = FunctionBuilder::new("main", Kind::Number);
    b.set_binds(generator.debug_variables());
    // A top level that awaits is a coroutine (`main` starts it, then runs the scheduler).
    if steps
      .iter()
      .any(|(_, value)| tycheck.ty_db.contains_await(value))
    {
      b.set_coroutine();
    }
    let scope = Scope::new();
    for (name, value) in steps {
      if name.as_ref().is_some_and(|name| skip.contains(name)) {
        continue;
      }
      if name.is_none() {
        self.discard(*value);
      }
      let mut v = self.expr(&mut b, value, &scope)?;
      if let Some(name) = name {
        let kind = self.globals[name];
        if b.kind(v) != kind && self.fits(b.kind(v), kind) {
          v = self.coerce(&mut b, v, kind)?;
        }
        if generator.join_kinds(kind, b.kind(v)) != Some(kind) && !self.nevers.contains(&v) {
          let found = b.kind(v);
          self.globals.insert(name.clone(), found);
          let mut kinds = self.global_kinds.found.borrow_mut();
          kinds.insert(name.clone(), found);
          self.global_kinds.changed.set(true);
        }
        b.emit_void(Op::StoreGlobal(name.clone(), v));
      }
    }
    let zero = b.emit(Kind::Number, Op::Number(0.0));
    b.ret(zero);
    Ok(b.finish())
  }
}

/// The type of element `i` of a tuple of type `ty`, or of a union of tuples: their members
/// joined.
fn tuple_element_ty(ty: &Ty, i: usize) -> Ty {
  match ty {
    Ty::Tuple(tys) => tys.get(i).cloned().unwrap_or(Ty::Generic),
    Ty::Union(_) => {
      let members: Vec<Ty> = ty
        .members()
        .iter()
        .map(|m| tuple_element_ty(m, i))
        .collect();
      Ty::union(members)
    }
    _ => Ty::Generic,
  }
}

/// What the name of a function's blocking version (for `sync`) ends with.
const BLOCKING: &str = "__sync";
/// What the functions that make a task that's done of a value are named, before its kind.
const DONE_TASK: &str = "ds_task_of__";

/// What an expression that's awaited gave ([`Lowerer::awaited_expr`]).
enum Awaited {
  /// What's still to be waited for, if it's a task or holds some.
  Task(Var),
  /// The value already, which may itself be a task.
  Value(Var),
}

/// The global saying whether the method kept in global `method` has been made.
fn is_made(method: &str) -> String {
  format!("{}$made", method)
}

impl Lowerer<'_, '_> {
  /// Whether evaluating `value` makes trait methods in a block (see `make_method`) whose
  /// kinds aren't known yet.
  fn makes_methods(&self, value: &TypedDatabaseIdx) -> bool {
    let tycheck = self.generator.tycheck();
    let mut seen = HashSet::new();
    let mut stack = vec![*value];
    while let Some(idx) = stack.pop() {
      if !seen.insert(idx) {
        continue;
      }
      let expr = tycheck.ty_db.expr(&idx);
      if let TypedExpr::Block { stmts, .. } = expr {
        let found = stmts.iter().any(|stmt| match stmt {
          TypedStmt::ImplDef { methods, .. } => methods
            .iter()
            .any(|m| tycheck.uses_block_names(m) && !self.block_methods.contains_key(m)),
          _ => false,
        });
        if found {
          return true;
        }
      }
      stack.extend(expr.children());
    }
    false
  }

  /// Learns the kinds of the methods top-level statement `stmt` makes, by lowering it as
  /// `probe_kind` does. If it can't be, what it got to is forgotten.
  fn probe_methods(&mut self, stmt: &TypedStmt) -> Result<(), String> {
    if let TypedStmt::Expr(value) = stmt {
      self.discarded.insert(*value);
    }
    let lowered = self.functions.len();
    let ret_kinds = self.ret_kinds.clone();
    let in_progress = self.in_progress.clone();
    let assumed = self.assumed.clone();
    let provisional = self.provisional.clone();
    let local_functions = self.local_functions.clone();
    let functions_around = self.functions_around.clone();
    let unmade = self.unmade.clone();
    let groups = self.groups.clone();
    let early_returns = self.early_returns.clone();
    let closings = self.closings.clone();
    let file_coroutines = self.file_coroutines.clone();
    let text_functions = self.text_functions.clone();
    let trampolines = self.trampolines.clone();
    let block_methods = self.block_methods.clone();
    let blocking = self.blocking;
    let result = self.probe_kind(stmt.value());
    if result.is_err() {
      self.functions.truncate(lowered);
      self.ret_kinds = ret_kinds;
      self.in_progress = in_progress;
      self.assumed = assumed;
      self.provisional = provisional;
      self.local_functions = local_functions;
      self.functions_around = functions_around;
      self.unmade = unmade;
      self.groups = groups;
      self.early_returns = early_returns;
      self.closings = closings;
      self.file_coroutines = file_coroutines;
      self.text_functions = text_functions;
      self.trampolines = trampolines;
      self.block_methods = block_methods;
      self.blocking = blocking;
    }
    result.map(|_| ())
  }

  /// The global that the trait method `def`, made in a block, is kept in. No name in a
  /// program has a `$` and the hex of a hash after it (see `site_label`).
  fn method_global(&self, def: &TypedDatabaseIdx) -> String {
    match self.generator.tycheck().ty_db.expr(def) {
      TypedExpr::FunctionDef(fd) => format!(
        "{}${}",
        fd.name.as_deref().unwrap_or(""),
        self.generator.site_label(fd)
      ),
      _ => format!("${}", u32::from(def.into_raw())),
    }
  }

  /// Makes `def`, a trait method that uses names of the block its impl is in: a closure,
  /// kept in a global as it can be called wherever its trait's methods can.
  fn make_method(
    &mut self,
    b: &mut FunctionBuilder,
    def: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<(), String> {
    let name = self.method_global(def);
    let v = self.closure(b, def, Some(name.clone()), scope)?;
    let kind = b.kind(v);
    if *self.block_methods.entry(*def).or_insert(kind) != kind {
      return Err(format!(
        "LLVM backend: the method `{}` uses names of its block that have different types each time the block runs",
        name.split('$').next().unwrap_or_default()
      ));
    }
    let made = b.emit(Kind::Bool, Op::Bool(true));
    b.emit_void(Op::StoreGlobal(is_made(&name), made));
    b.emit_void(Op::ReplaceGlobal(name, v));
    Ok(())
  }

  /// Calls the trait method `def`, whose name is `method`, with arguments already lowered
  /// (the receiver first, if it takes it).
  fn call_trait_method(
    &mut self,
    b: &mut FunctionBuilder,
    method: &str,
    def: &TypedDatabaseIdx,
    arg_vars: Vec<Var>,
    ty: &Ty,
  ) -> Result<Var, String> {
    if let Some(never) = arg_vars.iter().find(|v| self.nevers.contains(v)) {
      return Ok(*never);
    }
    let tycheck = self.generator.tycheck();
    if !tycheck.uses_block_names(def) {
      let TypedExpr::FunctionDef(fn_def) = tycheck.ty_db.expr(def) else {
        return Err(format!("LLVM backend: `{}` has no definition", method));
      };
      let arg_vars = self.settle_empty_arrays(b, fn_def, arg_vars)?;
      let arg_vars = self.settle_numbers(b, fn_def, arg_vars)?;
      let kinds: Vec<Kind> = arg_vars.iter().map(|v| b.kind(*v)).collect();
      let (func, ret, assumed) = self.version(method, fn_def, None, &kinds, ty)?;
      return Ok(self.emit_call(b, func, arg_vars, ret, assumed));
    }
    let Some(kind) = self.block_methods.get(def).copied() else {
      return Err(format!(
        "LLVM backend: `{}` can't be called here: the block its impl is in, whose names it uses, hasn't run",
        method
      ));
    };
    // The block may not have run (one in an `if`, say).
    let name = self.method_global(def);
    let made = b.emit(Kind::Bool, Op::LoadGlobal(is_made(&name)));
    let (ready, stop) = (b.block(), b.block());
    b.branch(made, (ready, vec![]), (stop, vec![]));
    b.switch_to(stop);
    let message = format!(
      "`{}` was called before the block its impl is in, whose names it uses, ran",
      method
    );
    self.fail(b, &[Piece::Text(&message)]);
    b.switch_to(ready);
    let value = b.emit(kind, Op::LoadGlobal(name));
    self.call_with(b, value, arg_vars, ty)
  }

  /// The kind `value` evaluates to, found by lowering it into a builder that's then
  /// discarded (function versions it needs are kept: `main` needs them too).
  fn probe_kind(&mut self, value: &TypedDatabaseIdx) -> Result<Kind, String> {
    self.in_own_function(|this| {
      let mut b = FunctionBuilder::new("probe", Kind::Number);
      let v = this.expr(&mut b, value, &Scope::new())?;
      Ok(b.kind(v))
    })
  }

  /// `lower`, building another function in the middle of this one's: the loops and values
  /// that never arrive are its own, since its `Var`s are numbered from 0 again.
  fn in_own_function<T>(&mut self, lower: impl FnOnce(&mut Self) -> T) -> T {
    let loops = std::mem::take(&mut self.loops);
    let closings = std::mem::take(&mut self.closings);
    let nevers = std::mem::take(&mut self.nevers);
    let out = lower(self);
    self.loops = loops;
    self.closings = closings;
    self.nevers = nevers;
    out
  }

  /// The version of `name` for `arg_kinds`, lowering it on first use. Returns its LLVM name
  /// and return kind.
  /// Returns its LLVM name, its return kind, and whether that kind is only assumed (a
  /// recursive call to a version still being lowered).
  ///
  /// `closure` is the function shape of the value being called, if any: a closure that
  /// captured something gets its own versions, taking the captures as a first parameter.
  fn version(
    &mut self,
    name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    ret_ty: &Ty,
  ) -> Result<(String, Kind, bool), String> {
    if arg_kinds.len() != def.params.len() {
      return Err(format!(
        "LLVM backend: `{}` takes {} arguments but got {}",
        name,
        def.params.len(),
        arg_kinds.len()
      ));
    }
    let closure = self.generator.capturing(closure);
    let mut llvm_name = self.generator.version_name(name, def, closure, arg_kinds);
    // An async function (its body awaits) is a coroutine, whose call gives its task; under
    // `sync`, a blocking version instead, whose call gives the value.
    let is_async = self.generator.tycheck().ty_db.contains_await(&def.body);
    let blocking = is_async && self.blocking;
    let coroutine = is_async && !self.blocking;
    if blocking {
      llvm_name.push_str(BLOCKING);
    }
    if !self.source_names.contains_key(&llvm_name) {
      // A function value's own name, if it has one: `lambda` stands in for none. A test's
      // body is the top of the test, as the runner that calls it is (see `backtrace`).
      let hir = &self.generator.tycheck().hir_db;
      let source = match &def.name {
        _ if hir.is_test_body(def.body_hir) => crate::llvm::backtrace::TEST_BODY.to_string(),
        Some(_) => name.to_string(),
        None => "a closure".to_string(),
      };
      self.source_names.insert(llvm_name.clone(), source);
    }
    let ret_ty = match ret_ty {
      Ty::Task(t) if is_async => t.as_ref(),
      other => other,
    };
    // Every call of it shares the layout it declares, whichever is lowered first: the error
    // of a `Result<T, E>` is any `E`, though the body only gives one of its variants.
    let declared_ty = self
      .declared_results
      .get(&def.body)
      .map(|declared| TyCheck::with_declared_args(ret_ty, declared));
    let ret_ty = declared_ty.as_ref().unwrap_or(ret_ty);
    // A result the checker could only call `number` (an argument's number type wasn't known
    // where it worked the body out), from a version whose arguments are numbers of other
    // types: its body says what it gives (an `[i32]`, not an `[f64]` made from one).
    // Declared to give a `number`, it says no more.
    let unsaid = declared_ty
      .as_ref()
      .is_none_or(|t| matches!(t, Ty::Number(tycheck::typed_hir::NumTy::Any, _)));
    let ret_ty =
      if unsaid && arg_kinds.iter().any(|k| self.holds_num(*k)) && holds_any_number(ret_ty) {
        &Ty::Generic
      } else if carries_unknown(ret_ty) {
        // One with a channel of its own type parameter's (`f boxed<T>(v: T): Box<T> = make(v)`,
        // where the checker only knows `make`'s `T` to be `boxed`'s).
        &Ty::Generic
      } else {
        ret_ty
      };
    let gives = |generator: &LlvmGenerator<'_>, kind: Kind| {
      if coroutine {
        Kind::Task(generator.intern_task(kind))
      } else {
        kind
      }
    };
    if let Some(kind) = self.ret_kinds.get(&llvm_name) {
      return Ok((llvm_name, gives(self.generator, *kind), false));
    }
    if self.in_progress.contains(&llvm_name) {
      // A recursive call before the return kind is known: the kind of what the function
      // gives, if its type says, though the call's own doesn't.
      let returned = self.returned.get(&llvm_name).copied();
      let given = returned.or_else(|| self.whole_result(def));
      let kind = *self
        .assumed
        .entry(llvm_name.clone())
        .or_insert(given.unwrap_or(Kind::Number));
      return Ok((llvm_name, gives(self.generator, kind), true));
    }
    if let Some(error) = &self.endless {
      return Err(error.clone());
    }
    // (`f grows(x) = if c { x } else { grows([x]) }`, where the checker had no reason to look
    // at each version by itself: it reports the others.)
    if self
      .nested
      .get(&def.body)
      .is_some_and(|n| *n >= MAX_NESTED_VERSIONS)
    {
      let error = format!(
        "`{}` calls itself with a new type each time, so there's no end to its versions",
        tycheck::scope::called_name(name)
      );
      self.endless = Some(error.clone());
      return Err(error);
    }
    *self.nested.entry(def.body).or_default() += 1;
    let outer_blocking = std::mem::replace(&mut self.blocking, blocking);
    let result = self.lower_version(&llvm_name, def, closure, arg_kinds, ret_ty, coroutine);
    self.blocking = outer_blocking;
    if let Some(n) = self.nested.get_mut(&def.body) {
      *n -= 1;
    }
    let (llvm_name, ret, assumed) = result?;
    Ok((llvm_name, gives(self.generator, ret), assumed))
  }

  /// The kind of everything `def`'s body may give, whatever it's called with (for an async
  /// one, its task's value), laid out as it declares. `None` if its type doesn't say.
  fn whole_result(&self, def: &FunctionDef) -> Option<Kind> {
    let Ty::Function { ret: Some(ret), .. } = &def.ty else {
      return None;
    };
    let ret = match ret.as_ref() {
      Ty::Task(t) if self.generator.tycheck().ty_db.contains_await(&def.body) => t,
      ret => ret,
    };
    match self.declared_results.get(&def.body) {
      Some(declared) => self
        .generator
        .kind_from_ty(&TyCheck::with_declared_args(ret, declared)),
      None => self.generator.kind_from_ty(ret),
    }
  }

  /// `version`, once it's decided which version: lower it, learning its return kind.
  fn lower_version(
    &mut self,
    llvm_name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    ret_ty: &Ty,
    coroutine: bool,
  ) -> Result<(String, Kind, bool), String> {
    let llvm_name = llvm_name.to_string();
    let since = self.functions.len();
    let declared = self.generator.kind_from_ty(ret_ty);
    if let Some(kind) = declared {
      self.ret_kinds.insert(llvm_name.clone(), kind);
    } else {
      self.in_progress.insert(llvm_name.clone());
    }
    let mut func = self.lower_body(&llvm_name, def, closure, arg_kinds, declared, coroutine);
    // It gives a kind its declared one joins to, but isn't (a number where its type said an
    // `i32`): its recursive calls took the declared kind, so it's lowered again with this one.
    if let (Some(d), Ok(f)) = (declared, &func) {
      if f.ret != d {
        let ret = f.ret;
        self.forget_callers(&llvm_name, since);
        self.ret_kinds.insert(llvm_name.clone(), ret);
        func = self.lower_body(&llvm_name, def, closure, arg_kinds, Some(ret), coroutine);
      }
    }
    if declared.is_none() {
      if let Some(assumed) = self.assumed.remove(&llvm_name) {
        func = self.settle_recursion(
          &llvm_name, def, closure, arg_kinds, coroutine, assumed, func, since,
        );
      }
    }
    self.in_progress.remove(&llvm_name);
    if func.is_err() {
      // (Another attempt at what calls it mustn't take it to be there.)
      self.ret_kinds.remove(&llvm_name);
    }
    let func = func?;
    // A function declared to return `[]` may return an array with elements.
    self.ret_kinds.insert(llvm_name.clone(), func.ret);
    let ret = func.ret;
    self.functions.push(func);
    Ok((llvm_name, ret, false))
  }

  /// A version whose recursive calls assumed it returns `assumed` (a number, unless a
  /// join showed otherwise), lowered as `first`: when that isn't what it returned (or it
  /// failed, the assumption making it use a number where it can't), lowered again
  /// assuming each other kind it may return, until one gives that kind back. Tried in
  /// turn: the kinds `first` returned other than the assumed one, then the arguments'
  /// (an accumulator's is often the result's), or if it failed, first the one it returns where it
  /// doesn't call itself; then a string, a boolean and an empty
  /// array; and after any attempt giving another kind, that kind (`[]`, say, giving an
  /// array of numbers). Failing that, lowered with the kind `first` returned, or `first`'s
  /// error. The versions lowered meanwhile (from `since` on) that call it are lowered again with it,
  /// as they assumed the same.
  #[allow(clippy::too_many_arguments)]
  fn settle_recursion(
    &mut self,
    llvm_name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    coroutine: bool,
    assumed: Kind,
    first: Result<Function, String>,
    since: usize,
  ) -> Result<Function, String> {
    if self.endless.is_some() {
      return first;
    }
    let mut tried = vec![assumed];
    if let Ok(f) = &first {
      if f.ret == assumed {
        if self.agrees(f, since) {
          return first;
        }
        // (A join showed what to assume after some of the calls.)
        tried.clear();
      }
    }
    let mut candidates: Vec<Kind> = Vec::new();
    if let Ok(f) = &first {
      candidates.extend(
        self
          .generator
          .members(f.ret)
          .into_iter()
          .filter(|k| !tried.contains(k)),
      );
    }
    if first.is_err() {
      candidates
        .extend(self.returns_without_recursion(llvm_name, def, closure, arg_kinds, coroutine));
    }
    candidates.extend(arg_kinds.iter().copied());
    let empty = Kind::Array(self.generator.intern_array(None));
    candidates.extend([Kind::Str, Kind::Bool, empty, self.generator.map_kind(None)]);
    let mut candidates: std::collections::VecDeque<Kind> = candidates.into();
    while let Some(guess) = candidates.pop_front() {
      if tried.contains(&guess) || tried.len() > 12 {
        continue;
      }
      tried.push(guess);
      self.forget_callers(llvm_name, since);
      self.assumed.insert(llvm_name.to_string(), guess);
      let attempt = self.lower_body(llvm_name, def, closure, arg_kinds, None, coroutine);
      let settled = self.assumed.remove(llvm_name).unwrap_or(guess);
      if let Ok(f) = attempt {
        if f.ret == settled && self.agrees(&f, since) {
          return Ok(f);
        }
        candidates.push_front(f.ret);
      }
    }
    // Recursive calls assumed another kind; lower again with the one it returned.
    let f = first?;
    self.forget_callers(llvm_name, since);
    self.ret_kinds.insert(llvm_name.to_string(), f.ret);
    self.lower_body(llvm_name, def, closure, arg_kinds, Some(f.ret), coroutine)
  }

  /// Whether the calls of the version `func`, in itself and in the versions lowered from `since` on,
  /// take it to return what it does.
  fn agrees(&self, func: &Function, since: usize) -> bool {
    let gives = match func.coroutine {
      true => Kind::Task(self.generator.intern_task(func.ret)),
      false => func.ret,
    };
    let functions = self.functions[since..].iter().chain([func]);
    functions.into_iter().all(|f| {
      let mut insts = f.blocks.iter().flat_map(|b| &b.insts);
      insts.all(|i| match (&i.op, i.dest) {
        (Op::Call { func: called, .. }, Some(dest)) if *called == func.name => {
          f.kind(dest) == gives
        }
        _ => true,
      })
    })
  }

  /// Forgets the versions lowered from `since` on that call `llvm_name`, themselves or through
  /// others that do, as they were lowered assuming it returns another kind than is tried next:
  /// `Expr::Times`'s version of a method calls `Expr::Plus`'s, which calls it back.
  fn forget_callers(&mut self, llvm_name: &str, since: usize) {
    let mut forgotten = HashSet::from([llvm_name.to_string()]);
    loop {
      let before = self.functions.len();
      let lowered = self.functions.split_off(since);
      for f in lowered {
        let mut insts = f.blocks.iter().flat_map(|b| &b.insts);
        let calls = insts.any(|i| match &i.op {
          Op::Call { func: name, .. }
          | Op::CallbackAddress(name)
          | Op::Thread(super::ThreadOp::Start(name, _), _) => forgotten.contains(name),
          _ => false,
        });
        if !calls {
          self.functions.push(f);
          continue;
        }
        self.returned.insert(f.name.clone(), f.ret);
        self.ret_kinds.remove(&f.name);
        self.endings.remove(&f.name);
        self.trampolines.retain(|_, made| *made != f.name);
        self.text_functions.remove(&f.name);
        forgotten.insert(f.name);
      }
      if self.functions.len() == before {
        return;
      }
    }
  }

  /// What a version returns where it doesn't call itself: a `Result` of what its base case gives and of the
  /// errors it stops at (`go(n + 1)?`, which can't be lowered with the call a number). Lowered to
  /// find out, and then forgotten.
  fn returns_without_recursion(
    &mut self,
    llvm_name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    coroutine: bool,
  ) -> Option<Kind> {
    let lowered = self.functions.len();
    let (ret_kinds, assumed) = (self.ret_kinds.clone(), self.assumed.clone());
    let file_coroutines = self.file_coroutines.clone();
    let (text_functions, trampolines) = (self.text_functions.clone(), self.trampolines.clone());
    let outer = self.without_recursion.replace(llvm_name.to_string());
    let found = self.lower_body(llvm_name, def, closure, arg_kinds, None, coroutine);
    self.without_recursion = outer;
    self.functions.truncate(lowered);
    (self.ret_kinds, self.assumed) = (ret_kinds, assumed);
    self.file_coroutines = file_coroutines;
    (self.text_functions, self.trampolines) = (text_functions, trampolines);
    found.ok().map(|f| f.ret)
  }

  fn lower_body(
    &mut self,
    llvm_name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    declared: Option<Kind>,
    coroutine: bool,
  ) -> Result<Function, String> {
    // Its names mean what they do where it's defined, wherever it's called from.
    let around = self
      .functions_around
      .get(&def.body)
      .cloned()
      .unwrap_or_default();
    let outer = std::mem::replace(&mut self.local_functions, around);
    let func = self.in_own_function(|this| {
      this.lower_body_inner(llvm_name, def, closure, arg_kinds, declared, coroutine)
    });
    self.local_functions = outer;
    func
  }

  fn lower_body_inner(
    &mut self,
    llvm_name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    declared: Option<Kind>,
    coroutine: bool,
  ) -> Result<Function, String> {
    // The return kind is filled in once the body's is known.
    let mut b = FunctionBuilder::new(llvm_name, declared.unwrap_or(Kind::Number));
    b.set_function_place(self.generator.place_of(&def.body));
    b.set_binds(self.generator.debug_variables());
    if coroutine {
      b.set_coroutine();
    }
    let mut scope = Scope::new();
    // A closure's captures come first, as one value; unpack them into locals.
    let env = closure.map(|id| (id, b.param(Kind::Func(id), Some("captures"))));
    for ((param, _), kind) in def.params.iter().zip(arg_kinds) {
      let v = b.param(*kind, Some(param));
      b.bind(&mut scope, param, v);
    }
    if let Some((id, env)) = env {
      let shape = self.generator.func_shape(id);
      // (A group's member captures what any of them uses: its own parameters come first.)
      let mut captured = Vec::with_capacity(shape.captures.len());
      for (i, (name, kind)) in shape.captures.iter().enumerate() {
        let v = b.emit(*kind, Op::Field(env, i));
        b.name(v, name);
        if !scope.contains_key(name) {
          b.bind(&mut scope, name, v);
        }
        captured.push(v);
      }
      // A named closure (a function defined in a block) calls itself through its own
      // value, which is what this version was given.
      if let Some(name) = &shape.name {
        scope.entry(name.clone()).or_insert(env);
      }
      // The other members of its group it uses, made from the same captures.
      if let Some(group) = self.groups.get(&shape.def).cloned() {
        let mut used = HashSet::new();
        self.generator.referenced_names(&def.body, &mut used);
        for (name, idx) in &group.members {
          if !used.contains(name) || scope.contains_key(name) {
            continue;
          }
          let id = self.generator.intern_func(FuncShape {
            def: *idx,
            name: Some(name.clone()),
            captures: shape.captures.clone(),
          })?;
          let v = b.emit(
            Kind::Func(id),
            Op::MakeFunc {
              shape: id,
              captures: captured.clone(),
            },
          );
          scope.insert(name.clone(), v);
        }
      }
    }
    self.provisional.push(HashMap::new());
    self.early_returns.push(Vec::new());
    // A function lowered while lowering a loop's body (at a call in it) has loops of its own.
    let outer_loops = std::mem::take(&mut self.loops);
    let outer_closings = std::mem::take(&mut self.closings);
    let type_params = self.generator.type_params_of(def, arg_kinds);
    let outer_params = self.generator.type_params.replace(type_params);
    let result = self.expr(&mut b, &def.body, &scope);
    self.generator.type_params.replace(outer_params);
    self.loops = outer_loops;
    self.closings = outer_closings;
    let early = self.early_returns.pop().unwrap_or_default();
    self.provisional.pop();
    let result = result?;
    let whole = self.whole_result(def);
    // (Where its calls of itself are left out, that they never come back says nothing.)
    let is_whole = self.without_recursion.as_deref() != Some(llvm_name);
    if early.is_empty() && !coroutine && is_whole && self.nevers.contains(&result) {
      self.endings.insert(llvm_name.to_string());
    } else {
      self.endings.remove(llvm_name);
    }
    if !early.is_empty() {
      let ret = self.return_early(&mut b, result, &early, [declared, whole])?;
      let mut func = b.finish();
      func.ret = ret;
      return Ok(func);
    }
    // A body that never ends gives nothing to fit what it declares.
    if let Some(ret) = declared.filter(|_| self.nevers.contains(&result)) {
      b.terminate(super::Terminator::Abort);
      let mut func = b.finish();
      func.ret = ret;
      return Ok(func);
    }
    let body_kind = b.kind(result);
    let mismatch = || {
      format!(
        "LLVM backend: body of `{}` gives {}, not its declared return type {}",
        llvm_name,
        debug_kind(self.generator, body_kind, 0),
        declared
          .map(|d| debug_kind(self.generator, d, 0))
          .unwrap_or_default(),
      )
    };
    let (result, ret) = match declared {
      None => (result, body_kind),
      Some(d) => match self.generator.join_kinds(d, body_kind) {
        // What it declares, when its value converts to that: a body whose union holds
        // narrower versions of the declared members (`Result::Err` of some of an enum's
        // variants beside one of any) gives what callers, and a task of it, expect.
        Some(_)
          if d != body_kind && matches!(d, Kind::Union(_)) && self.can_coerce(body_kind, d) =>
        {
          (self.coerce(&mut b, result, d)?, d)
        }
        Some(k) if k == body_kind => (result, k),
        // Kinds that join, but not to the body's own (its union's members differ in how
        // they were built from the declared one's): its value, converted.
        Some(k) => (self.coerce(&mut b, result, k)?, k),
        // Declared a union, but this version's body gives only some of its members (its
        // argument kinds decided an `is` test): wrap the value in the union callers expect.
        None if matches!(d, Kind::Union(_)) => {
          let members = self.generator.members(d);
          if !self
            .generator
            .members(body_kind)
            .iter()
            .all(|m| members.contains(m) || self.can_coerce(*m, d))
          {
            return Err(mismatch());
          }
          (self.coerce(&mut b, result, d)?, d)
        }
        // The body gives a union, of which the call this version was made for gives one
        // member (the checker worked out a loop over constant elements, say). Other calls
        // with these argument kinds may give another: the union, narrowed at each call. Laid
        // out as the function declares, as its other calls expect.
        None if self.generator.members(body_kind).contains(&d) => {
          match whole.filter(|w| self.fits(body_kind, *w)) {
            Some(whole) => (self.coerce(&mut b, result, whole)?, whole),
            None => (result, body_kind),
          }
        }
        // The same, for a union inside what the body gives (`(Option::None, i32)`, the body
        // giving a tuple of any `Option`): what the body gives, narrowed at each call.
        None if !self.goes_in(body_kind, d) && self.may_be(body_kind, d) => {
          match whole.filter(|w| self.goes_in(body_kind, *w)) {
            Some(whole) => (self.coerce(&mut b, result, whole)?, whole),
            None => (result, body_kind),
          }
        }
        // Declared a struct whose fields are wider than the body's (`Result<A | B, _>`,
        // the body giving `Result::Ok` of an `A`): converted to it.
        None if self.can_coerce(body_kind, d) => (self.coerce(&mut b, result, d)?, d),
        None => return Err(mismatch()),
      },
    };
    b.ret(result);
    let mut func = b.finish();
    func.ret = ret;
    Ok(func)
  }

  /// `await expr`: a task's value (suspending a coroutine, or running the scheduler in a
  /// blocking version); for an array or object written out, each task's value in the same
  /// shape, every one started before the first is waited for. Anything that isn't a task is
  /// its own value.
  fn lower_await(
    &mut self,
    b: &mut FunctionBuilder,
    expr: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    let tycheck = self.generator.tycheck();
    match tycheck.ty_db.expr(expr) {
      TypedExpr::Array {
        vals: Some(vals), ..
      } => {
        let mut elems = Vec::with_capacity(vals.len());
        for v in vals {
          elems.push(self.awaited_expr(b, v, scope)?);
        }
        let mut awaited = Vec::with_capacity(elems.len());
        for v in elems {
          awaited.push(self.await_given(b, v)?);
        }
        self.make_array(b, awaited)
      }
      TypedExpr::Object { fields, .. } => {
        let mut vals = Vec::with_capacity(fields.len());
        for (name, value) in fields {
          vals.push((name.clone(), self.awaited_expr(b, value, scope)?));
        }
        let mut awaited = Vec::with_capacity(vals.len());
        for (name, v) in vals {
          awaited.push((name, self.await_given(b, v)?));
        }
        let mut vals = awaited;
        vals.sort_by(|x, y| x.0.cmp(&y.0));
        let shape = self.generator.intern_shape(Shape {
          name: None,
          fields: vals.iter().map(|(n, v)| (n.clone(), b.kind(*v))).collect(),
        });
        Ok(b.emit(
          Kind::Object(shape),
          Op::MakeObject {
            shape,
            fields: vals.into_iter().map(|(_, v)| v).collect(),
          },
        ))
      }
      _ => {
        let v = self.awaited_expr(b, expr, scope)?;
        self.await_given(b, v)
      }
    }
  }

  /// `idx`, which is awaited there. A call that's run blocking gives its value, with no task made
  /// for it to be read out of.
  fn awaited_expr(
    &mut self,
    b: &mut FunctionBuilder,
    idx: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Awaited, String> {
    let v = self.expr(b, idx, scope)?;
    // (Only of a call written there: a name's task may be used again.)
    let is_call = matches!(
      self.generator.tycheck().ty_db.expr(idx),
      TypedExpr::FunctionCall { .. } | TypedExpr::DynamicMethodCall { .. }
    );
    let value = is_call.then(|| b.take_back(v, |func| func.starts_with(DONE_TASK)));
    Ok(match value.flatten() {
      Some(value) => Awaited::Value(value),
      None => Awaited::Task(v),
    })
  }

  /// What `await` gives for what [`Self::awaited_expr`] did.
  fn await_given(&mut self, b: &mut FunctionBuilder, given: Awaited) -> Result<Var, String> {
    match given {
      Awaited::Value(v) => Ok(v),
      Awaited::Task(v) => self.await_all(b, v),
    }
  }

  /// Whether `await` on a value of `kind` waits for anything: it's a task, or an array or object
  /// (not a struct, or a tuple) with one in it, however deep.
  fn holds_awaited(&self, kind: Kind) -> bool {
    match kind {
      Kind::Task(_) => true,
      Kind::Array(arr) => self
        .generator
        .array_elem(arr)
        .is_some_and(|elem| self.holds_awaited(elem)),
      Kind::Object(shape) => {
        let shape = self.generator.shape(shape);
        shape.name.is_none() && shape.fields.iter().any(|(_, k)| self.holds_awaited(*k))
      }
      Kind::Union(_) => {
        let members = self.generator.members(kind);
        members.into_iter().any(|m| self.holds_awaited(m))
      }
      _ => false,
    }
  }

  /// What `await` gives for `v`: a task's value, and an array or object with each task in it
  /// replaced by its value.
  fn await_all(&mut self, b: &mut FunctionBuilder, v: Var) -> Result<Var, String> {
    let kind = b.kind(v);
    if self.nevers.contains(&v) || !self.holds_awaited(kind) {
      return Ok(v);
    }
    match kind {
      Kind::Array(arr) => match self.generator.array_elem(arr) {
        Some(elem) => self.await_array(b, v, elem),
        None => Ok(v),
      },
      Kind::Object(shape) => {
        let fields = self.generator.shape(shape).fields;
        let mut vals = Vec::with_capacity(fields.len());
        for (i, (name, kind)) in fields.iter().enumerate() {
          let field = b.emit(*kind, Op::Field(v, i));
          vals.push((name.clone(), self.await_all(b, field)?));
        }
        let shape = self.generator.intern_shape(Shape {
          name: None,
          fields: vals.iter().map(|(n, x)| (n.clone(), b.kind(*x))).collect(),
        });
        Ok(b.emit(
          Kind::Object(shape),
          Op::MakeObject {
            shape,
            fields: vals.into_iter().map(|(_, x)| x).collect(),
          },
        ))
      }
      // (A handler that may or may not wait.)
      Kind::Union(_) => {
        self.switch_on_union(b, v, |lowerer, b, member, _| lowerer.await_all(b, member))
      }
      _ => self.await_task(b, v),
    }
  }

  /// `v`, what a call that was run blocking gave, as the task that a call gives: one that's done.
  fn done_task(&mut self, b: &mut FunctionBuilder, v: Var) -> Var {
    let kind = b.kind(v);
    let name = format!("{}{}", DONE_TASK, self.generator.code(kind));
    if !self.file_coroutines.contains(&name) {
      self.file_coroutines.insert(name.clone());
      let mut fb = FunctionBuilder::new(&name, kind);
      fb.set_coroutine();
      let value = fb.param(kind, Some("value"));
      fb.ret(value);
      self.functions.push(fb.finish());
    }
    b.emit(
      Kind::Task(self.generator.intern_task(kind)),
      Op::Call {
        func: name,
        args: vec![v],
      },
    )
  }

  /// A call of `file::read`, `write`, `read_bytes` or `write_bytes` (`args`: the path,
  /// then any contents).
  /// Blocking, a task of the `Result` that's done; otherwise a call to a coroutine made for it, which waits for the file helper thread and gives the `Result`.
  fn file_call(
    &mut self,
    b: &mut FunctionBuilder,
    op: FileOp,
    args: Vec<Var>,
  ) -> Result<Var, String> {
    // What its declaration says (the call's type may be narrower).
    let tycheck = self.generator.tycheck();
    let value = match op {
      FileOp::Read => Ty::String(None),
      FileOp::ReadBytes => Ty::Bytes(None),
      FileOp::Write | FileOp::WriteBytes => Ty::number(),
    };
    let result_ty = {
      // The prelude's, whatever the program's own hide.
      let name = |item| tycheck.hir_db.prelude_name(item);
      let error = tycheck.enum_ty(name("FileError"), &[]);
      tycheck.enum_ty(name("Result"), &[value, error])
    };
    let ret = self.generator.kind_from_ty(&result_ty).ok_or_else(|| {
      format!(
        "LLVM backend: `{}` gives a {}, which has no layout",
        op.name(),
        result_ty.written()
      )
    })?;
    if self.blocking {
      let raw = match op {
        FileOp::Read | FileOp::ReadBytes => b.emit(Kind::Str, Op::ReadFile(args[0])),
        FileOp::Write | FileOp::WriteBytes => b.emit(Kind::Number, Op::WriteFile(args[0], args[1])),
      };
      let result = self.file_result(b, op, raw, args[0], ret)?;
      return Ok(self.done_task(b, result));
    }
    let name = format!("ds_file_{}__{}", op.name(), ret);
    if !self.file_coroutines.contains(&name) {
      self.file_coroutines.insert(name.clone());
      let mut fb = FunctionBuilder::new(&name, ret);
      fb.set_coroutine();
      let path = fb.param(Kind::Str, Some("path"));
      let (raw_kind, start) = match op {
        FileOp::Read | FileOp::ReadBytes => (Kind::Str, Op::ReadFileAsync(path)),
        FileOp::Write | FileOp::WriteBytes => {
          let kind = if op == FileOp::Write {
            Kind::Str
          } else {
            Kind::Bytes
          };
          let contents = fb.param(kind, Some("contents"));
          (Kind::Number, Op::WriteFileAsync(path, contents))
        }
      };
      let task = fb.emit(Kind::Task(self.generator.intern_task(raw_kind)), start);
      let raw = if self.generator.cancels() {
        let (leave, go_on) = Self::suspend(&mut fb, task);
        fb.switch_to(leave);
        fb.terminate(super::Terminator::Cancelled);
        fb.switch_to(go_on);
        fb.emit(raw_kind, Op::TaskResult(task))
      } else {
        fb.emit(raw_kind, Op::Await(task))
      };
      let result = self.file_result(&mut fb, op, raw, path, ret)?;
      fb.ret(result);
      self.functions.push(fb.finish());
    }
    let task = Kind::Task(self.generator.intern_task(ret));
    Ok(b.emit(task, Op::Call { func: name, args }))
  }

  /// `raw`, what a read (the file's bytes as a string's block, null if it failed) or
  /// write (bytes written, -1 if it failed) of `path` gave, as a `Result` of kind `ret`:
  /// `Ok` with it (as bytes for `read_bytes`), or `Err` with a `FileError`. A `read` of a
  /// file that isn't UTF-8 is `FileError::NotText`.
  fn file_result(
    &mut self,
    b: &mut FunctionBuilder,
    op: FileOp,
    raw: Var,
    path: Var,
    ret: Kind,
  ) -> Result<Var, String> {
    let member = |lowerer: &Self, of: Kind, name: &str| -> Result<(Kind, usize), String> {
      let name = lowerer.generator.tycheck().hir_db.prelude_name(name);
      let candidates = match of {
        Kind::Union(_) => lowerer.generator.members(of),
        k => vec![k],
      };
      candidates
        .into_iter()
        .find_map(|k| match k {
          Kind::Object(id) if lowerer.generator.shape(id).name.as_deref() == Some(name) => {
            Some((k, id))
          }
          _ => None,
        })
        .ok_or_else(|| format!("LLVM backend: {} has no `{}`", of, name))
    };
    let (ok, ok_shape) = member(self, ret, "Result::Ok")?;
    let (err, err_shape) = member(self, ret, "Result::Err")?;
    let error_kind = self
      .generator
      .shape(err_shape)
      .fields
      .first()
      .map(|(_, k)| *k)
      .ok_or("LLVM backend: `Result::Err` has no field")?;
    let failed = match op {
      FileOp::Read | FileOp::ReadBytes => b.emit(Kind::Bool, Op::IsNull(raw)),
      FileOp::Write | FileOp::WriteBytes => {
        let zero = b.emit(Kind::Number, Op::Number(0.0));
        b.emit(Kind::Bool, Op::Compare(CmpOp::Lt, raw, zero))
      }
    };
    let (ok_block, fail_block, join) = (b.block(), b.block(), b.block());
    let result = b.block_param(join, ret, None);
    b.branch(failed, (fail_block, vec![]), (ok_block, vec![]));

    b.switch_to(ok_block);
    let read = match op {
      FileOp::Read | FileOp::ReadBytes => Some(b.emit(
        Kind::Bytes,
        Op::StrMethod {
          method: crate::llvm::string_methods::StrMethod::ToBytes,
          args: vec![raw],
        },
      )),
      FileOp::Write | FileOp::WriteBytes => None,
    };
    // Text that isn't UTF-8: `FileError::NotText { path, at }`.
    if let (FileOp::Read, Some(data)) = (op, read) {
      let at = b.emit(
        Kind::Number,
        Op::BytesMethod {
          method: crate::llvm::bytes_methods::BytesMethod::TextErrorAt,
          args: vec![data],
        },
      );
      let zero = b.emit(Kind::Number, Op::Number(0.0));
      let not_text = b.emit(Kind::Bool, Op::Compare(CmpOp::Ge, at, zero));
      let (bad, text) = (b.block(), b.block());
      b.branch(not_text, (bad, vec![]), (text, vec![]));
      b.switch_to(bad);
      let (kind, shape) = member(self, error_kind, "FileError::NotText")?;
      let fields = self
        .generator
        .shape(shape)
        .fields
        .iter()
        .map(|(name, _)| if name == "at" { at } else { path })
        .collect();
      let error = b.emit(kind, Op::MakeObject { shape, fields });
      let error = self.coerce(b, error, error_kind)?;
      let value = b.emit(
        err,
        Op::MakeObject {
          shape: err_shape,
          fields: vec![error],
        },
      );
      let value = self.coerce(b, value, ret)?;
      b.jump(join, vec![value]);
      b.switch_to(text);
    }
    let value = b.emit(
      ok,
      Op::MakeObject {
        shape: ok_shape,
        fields: vec![match op {
          FileOp::ReadBytes => read.expect("read"),
          _ => raw,
        }],
      },
    );
    let value = self.coerce(b, value, ret)?;
    b.jump(join, vec![value]);

    // Why: 0 not there, 1 not allowed, 2 something else.
    b.switch_to(fail_block);
    let why = b.emit(
      Kind::Int,
      Op::FileErrorKind {
        path,
        write: op.writes(),
      },
    );
    let variants = [
      "FileError::NotFound",
      "FileError::Denied",
      "FileError::Failed",
    ];
    for (i, variant) in variants.iter().enumerate() {
      let next = if i + 1 < variants.len() {
        let index = b.emit(Kind::Int, Op::Int(i as i64));
        let is_this = b.emit(Kind::Bool, Op::IntEq(why, index));
        let (this, next) = (b.block(), b.block());
        b.branch(is_this, (this, vec![]), (next, vec![]));
        b.switch_to(this);
        Some(next)
      } else {
        None
      };
      let (kind, shape) = member(self, error_kind, variant)?;
      // `Failed` has a `code` too: the system's name for what went wrong, which isn't
      // known here.
      let names: Vec<String> = self
        .generator
        .shape(shape)
        .fields
        .iter()
        .map(|(name, _)| name.clone())
        .collect();
      let fields = names
        .iter()
        .map(|name| match name.as_str() {
          "code" => b.emit(Kind::Str, Op::Str(String::new())),
          _ => path,
        })
        .collect();
      let error = b.emit(kind, Op::MakeObject { shape, fields });
      let error = self.coerce(b, error, error_kind)?;
      let value = b.emit(
        err,
        Op::MakeObject {
          shape: err_shape,
          fields: vec![error],
        },
      );
      let value = self.coerce(b, value, ret)?;
      b.jump(join, vec![value]);
      if let Some(next) = next {
        b.switch_to(next);
      }
    }
    b.switch_to(join);
    Ok(result)
  }

  /// `expr?`: the `Ok` (`Some`) member's value. The `Err` (`None`) member is returned from
  /// the function, rebuilt as the function's own failure kind; at the top level, its
  /// error's `message()` is written to stderr and the program ends with status 1.
  fn lower_try(
    &mut self,
    b: &mut FunctionBuilder,
    expr: &TypedDatabaseIdx,
    fails: &str,
    top_level: bool,
    scope: &Scope,
  ) -> Result<Var, String> {
    let v = self.expr(b, expr, scope)?;
    // What never arrives has nothing to take out.
    if self.nevers.contains(&v) {
      return Ok(v);
    }
    let members = match b.kind(v) {
      Kind::Union(_) => self.generator.members(b.kind(v)),
      k => vec![k],
    };
    let is_failure = |lowerer: &Self, k: Kind| matches!(k, Kind::Object(s) if lowerer.generator.shape(s).name.as_deref() == Some(fails));
    let is_union = members.len() > 1 || matches!(b.kind(v), Kind::Union(_));
    let tag = is_union.then(|| b.emit(Kind::Int, Op::UnionTag(v)));
    let mut results: Vec<(BlockId, Var)> = Vec::new();
    for (i, member_kind) in members.iter().enumerate() {
      let next = if i + 1 < members.len() {
        let index = b.emit(Kind::Int, Op::Int(i as i64));
        let is_this = b.emit(Kind::Bool, Op::IntEq(tag.expect("a union"), index));
        let (this, next) = (b.block(), b.block());
        b.branch(is_this, (this, vec![]), (next, vec![]));
        b.switch_to(this);
        Some(next)
      } else {
        None
      };
      let member = if is_union {
        b.emit(*member_kind, Op::UnionMember(v, i))
      } else {
        v
      };
      if is_failure(self, *member_kind) {
        self.try_failure(b, member, top_level, scope)?;
      } else {
        let value = self.read_field(b, member, HELD)?;
        results.push((b.current(), value));
      }
      if let Some(next) = next {
        b.switch_to(next);
      }
    }
    let Some(kind) = results
      .iter()
      .map(|(_, v)| b.kind(*v))
      .reduce(|a, k| self.generator.join_or_union(a, k))
    else {
      // It always fails: what follows never runs. Where branches join, this one adds
      // nothing to the kind of their value, as for a `break`.
      return Ok(self.never_value(b));
    };
    let join = b.block();
    let result = b.block_param(join, kind, None);
    for (end, value) in results {
      b.switch_to(end);
      let value = self.coerce(b, value, kind)?;
      b.jump(join, vec![value]);
    }
    b.switch_to(join);
    Ok(result)
  }

  /// A string, number or boolean (or a union of them) as text, written as `print` writes
  /// it.
  fn as_text(&mut self, b: &mut FunctionBuilder, v: Var) -> Result<Var, String> {
    match b.kind(v) {
      Kind::Str => Ok(v),
      Kind::Number | Kind::Num(_) => Ok(Self::number_text(b, v)),
      Kind::Bool => {
        let (yes, no, join) = (b.block(), b.block(), b.block());
        let text = b.block_param(join, Kind::Str, None);
        b.branch(v, (yes, vec![]), (no, vec![]));
        for (block, word) in [(yes, "true"), (no, "false")] {
          b.switch_to(block);
          let w = b.emit(Kind::Str, Op::Str(word.to_string()));
          b.jump(join, vec![w]);
        }
        b.switch_to(join);
        Ok(text)
      }
      Kind::Union(_) => self.switch_on_union_partial(b, v, |lowerer, b, member, _| {
        lowerer.as_text(b, member).map(Some)
      }),
      kind if self.own_text(kind).is_some() => self.written(b, v),
      other => Err(format!("LLVM backend: cannot put {} in a string", other)),
    }
  }

  /// Stops the program partway, with a message of text and numbers (written as `print`
  /// writes them), joined.
  fn fail(&self, b: &mut FunctionBuilder, pieces: &[Piece<'_>]) {
    if let [Piece::Text(t)] = pieces {
      let message = b.emit(Kind::Str, Op::Str(t.to_string()));
      return b.fail(message);
    }
    let parts = pieces.iter().map(|piece| match piece {
      Piece::Text(t) => MessagePart::Text(t.to_string()),
      Piece::Number(n) => MessagePart::Number(*n),
    });
    b.terminate(super::Terminator::FailWith {
      parts: parts.collect(),
      at: b.place(),
    });
  }

  /// A `?`'s failing member `failure` (an `Err` or a `None`): returned from the function,
  /// or at the top level, its error's message reported and the program ended.
  fn try_failure(
    &mut self,
    b: &mut FunctionBuilder,
    failure: Var,
    top_level: bool,
    scope: &Scope,
  ) -> Result<(), String> {
    if top_level {
      let error = self.read_field(b, failure, HELD)?;
      let message = self.method_call(b, error, "message", None, &[], &Ty::String(None), scope)?;
      if b.kind(message) != Kind::Str {
        return Err(format!(
          "LLVM backend: `message()` gives {}, not a string",
          b.kind(message)
        ));
      }
      self.close_down_to(b, 0)?;
      // (A program's own `Err`, which says what went wrong: no place.)
      b.terminate(super::Terminator::Fail(message, None));
      return Ok(());
    }
    self.close_down_to(b, 0)?;
    // Returned once the function's result kind is known (`return_early`).
    let Some(early) = self.early_returns.last_mut() else {
      return Err("LLVM backend: `?` outside a function".to_string());
    };
    early.push((b.current(), failure));
    Ok(())
  }

  /// Closes what the `with let`s around here opened, from the innermost out, but for the
  /// outer `outside` of them: on the way out of their blocks.
  fn close_down_to(&mut self, b: &mut FunctionBuilder, outside: usize) -> Result<(), String> {
    let all = self.closings.clone();
    let mut result = Ok(());
    for i in (outside..all.len()).rev() {
      // Closing one isn't inside it.
      self.closings.truncate(i);
      let (close, scope) = &all[i];
      self.discarded.insert(*close);
      result = result.and(self.expr(b, close, scope).map(|_| ()));
    }
    self.closings = all;
    result
  }

  /// The end of a function body that uses `?`: `result` returned, and each failure `?`s
  /// left unterminated in `early` (its block and value). With a declared result kind (the
  /// first of `declared` that takes them all) each
  /// failure is rebuilt as its member (`Result::Err(Empty)` as the declared
  /// `Result::Err` whose error is any `ParseError`); otherwise, or where one doesn't fit,
  /// the result kind is all of their kinds together. Gives the result kind.
  fn return_early(
    &mut self,
    b: &mut FunctionBuilder,
    result: Var,
    early: &[(BlockId, Var)],
    declared: [Option<Kind>; 2],
  ) -> Result<Kind, String> {
    // A body that never ends normally (it always fails at a `?`) returns only its failures.
    let finishes = !self.nevers.contains(&result);
    let fits_declared = declared.into_iter().flatten().find(|d| {
      (!finishes || self.generator.join_or_union(*d, b.kind(result)) == *d)
        && early
          .iter()
          .all(|(_, v)| self.rebuilt_member(b.kind(*v), *d).is_some())
    });
    let ret = match fits_declared {
      Some(d) => d,
      None => early
        .iter()
        .map(|(_, v)| b.kind(*v))
        .chain(finishes.then(|| b.kind(result)))
        .reduce(|a, k| self.generator.join_or_union(a, k))
        .unwrap_or(b.kind(result)),
    };
    if finishes {
      let returned = self.coerce(b, result, ret)?;
      b.ret(returned);
    } else {
      b.terminate(super::Terminator::Abort);
    }
    for (block, failure) in early {
      b.switch_to(*block);
      let mut value = *failure;
      if let Some((target, target_shape)) = self.rebuilt_member(b.kind(value), ret) {
        if target != b.kind(value) {
          let mut fields = Vec::new();
          for (field, field_kind) in self.generator.shape(target_shape).fields {
            let v = self.read_field(b, value, &field)?;
            fields.push(self.coerce(b, v, field_kind)?);
          }
          value = b.emit(
            target,
            Op::MakeObject {
              shape: target_shape,
              fields,
            },
          );
        }
      }
      let value = self.coerce(b, value, ret)?;
      b.ret(value);
    }
    Ok(ret)
  }

  /// The member of `ret` that a failure of kind `failure` (an `Err` or a `None` struct)
  /// is returned as: the struct of the same name whose every field takes the failure's
  /// (the same kind, or a union including it). `None` if there's no such member.
  fn rebuilt_member(&self, failure: Kind, ret: Kind) -> Option<(Kind, usize)> {
    let Kind::Object(failure_shape) = failure else {
      return None;
    };
    let failure_shape = self.generator.shape(failure_shape);
    let candidates = match ret {
      Kind::Union(_) => self.generator.members(ret),
      k => vec![k],
    };
    candidates.into_iter().find_map(|k| {
      let Kind::Object(id) = k else {
        return None;
      };
      let shape = self.generator.shape(id);
      let fits = shape.name == failure_shape.name
        && shape.fields.len() == failure_shape.fields.len()
        && shape
          .fields
          .iter()
          .zip(&failure_shape.fields)
          .all(|((n, want), (m, got))| {
            n == m
              && (want == got
                || (want.is_number() && got.is_number())
                || self.generator.join_or_union(*want, *got) == *want
                // A field whose own fields are narrower (`Option::Some` of one variant,
                // for an `Option` of the enum), converted in turn.
                || (matches!(
                  got,
                  Kind::Object(_) | Kind::Union(_) | Kind::Task(_) | Kind::Boxed(_) | Kind::Channel(_)
                ) && self.can_coerce(*got, *want))
                || (matches!(got, Kind::Array(_)) && self.goes_in(*got, *want)))
          });
      fits.then_some((k, id))
    })
  }

  /// A new array of `elems`. Elements of different kinds (`[n, "a"]`) make a union
  /// element kind, and each element is put into it.
  fn make_array(&mut self, b: &mut FunctionBuilder, mut elems: Vec<Var>) -> Result<Var, String> {
    let elem = elems
      .iter()
      .map(|v| b.kind(*v))
      .reduce(|a, k| self.generator.join_or_union(a, k));
    if let Some(kind) = elem {
      // (As where two arrays of them are joined.)
      let numbers: Vec<Kind> = elems.iter().map(|v| b.kind(*v)).collect();
      for pair in numbers.windows(2) {
        if pair[0] != pair[1] && pair.iter().all(|k| k.is_number()) {
          self.joined_numbers.push((pair[0], pair[1]));
        }
      }
      for v in elems.iter_mut() {
        *v = self.coerce(b, *v, kind)?;
      }
    }
    let arr = self.generator.intern_array(elem);
    Ok(b.emit(Kind::Array(arr), Op::MakeArray { arr, elems }))
  }

  /// The kind of what [`Self::await_all`] gives for a value of `kind`.
  fn awaited_kind(&self, kind: Kind) -> Kind {
    if !self.holds_awaited(kind) {
      return kind;
    }
    match kind {
      Kind::Task(id) => self.generator.task_result(id),
      Kind::Array(arr) => {
        let elem = self.generator.array_elem(arr);
        let elems = elem.and_then(|elem| {
          let members = self.generator.members(elem).into_iter();
          members
            .map(|m| self.awaited_kind(m))
            .reduce(|a, k| self.generator.join_or_union(a, k))
        });
        Kind::Array(self.generator.intern_array(elems))
      }
      Kind::Object(shape) => {
        let fields = self.generator.shape(shape).fields.into_iter();
        let fields = fields.map(|(n, k)| (n, self.awaited_kind(k))).collect();
        Kind::Object(self.generator.intern_shape(Shape { name: None, fields }))
      }
      _ => {
        let members = self.generator.members(kind).into_iter();
        members
          .map(|m| self.awaited_kind(m))
          .reduce(|a, k| self.generator.join_or_union(a, k))
          .unwrap_or(kind)
      }
    }
  }

  /// `await tasks` for an array of tasks `xs` (the elements of kind `elem`: one task kind, or
  /// a union with tasks among its members): a new array of each one's result, in order,
  /// awaiting them one after another. Tasks of different result kinds give an array of the
  /// join of their results.
  fn await_array(&mut self, b: &mut FunctionBuilder, xs: Var, elem: Kind) -> Result<Var, String> {
    let result = self
      .generator
      .members(elem)
      .into_iter()
      .map(|m| self.awaited_kind(m))
      .reduce(|a, k| self.generator.join_or_union(a, k))
      .ok_or("LLVM backend: `await` on an array with no element kind")?;
    let out = self.generator.intern_array(Some(result));
    let out_kind = Kind::Array(out);
    let init = b.emit(
      out_kind,
      Op::MakeArray {
        arr: out,
        elems: Vec::new(),
      },
    );
    let len = b.emit(Kind::Int, Op::ArrayLen(xs));
    let start = b.emit(Kind::Int, Op::Int(0));
    let (header, body, exit) = (b.block(), b.block(), b.block());
    let i = b.block_param(header, Kind::Int, Some("i"));
    let acc = b.block_param(header, out_kind, None);
    let done = b.block_param(exit, out_kind, None);
    b.jump(header, vec![start, init]);
    b.switch_to(header);
    let more = b.emit(Kind::Bool, Op::IntLt(i, len));
    b.branch(more, (body, vec![]), (exit, vec![acc]));
    b.switch_to(body);
    let t = b.emit(elem, Op::ArrayGet(xs, i));
    let value = self.await_all(b, t)?;
    let value = self.coerce(b, value, result)?;
    let pushed = b.emit(out_kind, Op::ArrayPush(acc, value));
    let one = b.emit(Kind::Int, Op::Int(1));
    let next = b.emit(Kind::Int, Op::IntAdd(i, one));
    b.jump(header, vec![next, pushed]);
    b.switch_to(exit);
    Ok(done)
  }

  /// `__task_race(xs)`: a task of kind `kind` that ends when the first of the tasks in array
  /// `xs` does, the others cancelled, with its index as `n`. An element that's a value
  /// already (a union member that isn't a task) is a task that ends on the next turn; an
  /// array of no tasks at all, one of values, is won by the first.
  fn race(&mut self, b: &mut FunctionBuilder, xs: Var, kind: Kind) -> Result<Var, String> {
    let elem = self.array_elem(b.kind(xs))?;
    let has_tasks = elem.is_some_and(|elem| {
      self
        .generator
        .members(elem)
        .iter()
        .any(|m| matches!(m, Kind::Task(_)))
    });
    let (Some(elem), true) = (elem, has_tasks) else {
      let now = b.emit(Kind::Number, Op::Number(0.0));
      return Ok(b.emit(kind, Op::Net(NetOp::Sleep, vec![now])));
    };
    let race = b.emit(kind, Op::Race);
    let len = b.emit(Kind::Int, Op::ArrayLen(xs));
    let start = b.emit(Kind::Int, Op::Int(0));
    let (header, body, exit) = (b.block(), b.block(), b.block());
    let i = b.block_param(header, Kind::Int, Some("i"));
    b.jump(header, vec![start]);
    b.switch_to(header);
    let more = b.emit(Kind::Bool, Op::IntLt(i, len));
    b.branch(more, (body, vec![]), (exit, vec![]));
    b.switch_to(body);
    let index = b.emit(Kind::Number, Op::IntToNumber(i));
    let t = b.emit(elem, Op::ArrayGet(xs, i));
    let add = |b: &mut FunctionBuilder, task: Var| {
      let task = match b.kind(task) {
        Kind::Task(_) => task,
        _ => {
          let now = b.emit(Kind::Number, Op::Number(0.0));
          b.emit(kind, Op::Net(NetOp::Sleep, vec![now]))
        }
      };
      b.emit_void(Op::RaceAdd { race, task, index });
      b.emit(Kind::Int, Op::Int(0))
    };
    if matches!(elem, Kind::Task(_)) {
      add(b, t);
    } else {
      self.switch_on_union(b, t, |_, b, member, _| Ok(add(b, member)))?;
    }
    let one = b.emit(Kind::Int, Op::Int(1));
    let next = b.emit(Kind::Int, Op::IntAdd(i, one));
    b.jump(header, vec![next]);
    b.switch_to(exit);
    Ok(race)
  }

  /// Waits for `task`, in a program that can cancel tasks: the blocks to leave in, and to go
  /// on in with its result.
  /// Task `task` as a task of kind `to` (a `Task<i32>` where a `Task<number>` is
  /// declared): a task that waits for it and converts what it gives.
  fn convert_task(&mut self, b: &mut FunctionBuilder, task: Var, to: Kind) -> Result<Var, String> {
    let (Kind::Task(from_id), Kind::Task(to_id)) = (b.kind(task), to) else {
      return Err(format!(
        "LLVM backend: converting {} to {}",
        b.kind(task),
        to
      ));
    };
    let (from_result, to_result) = (
      self.generator.task_result(from_id),
      self.generator.task_result(to_id),
    );
    let name = format!(
      "ds_task_as__{}__{}",
      self.generator.code(from_result),
      self.generator.code(to_result)
    );
    if !self.file_coroutines.contains(&name) {
      self.file_coroutines.insert(name.clone());
      let mut fb = FunctionBuilder::new(&name, to_result);
      fb.set_coroutine();
      let inner = fb.param(b.kind(task), Some("task"));
      let raw = if self.generator.cancels() {
        // It stands for `inner`: cancelling it is cancelling that.
        fb.emit_void(Op::Adopt(inner));
        let (leave, go_on) = Self::suspend(&mut fb, inner);
        fb.switch_to(leave);
        fb.terminate(super::Terminator::Cancelled);
        fb.switch_to(go_on);
        fb.emit(from_result, Op::TaskResult(inner))
      } else {
        fb.emit(from_result, Op::Await(inner))
      };
      let result = self.coerce(&mut fb, raw, to_result)?;
      fb.ret(result);
      self.functions.push(fb.finish());
    }
    Ok(b.emit(
      to,
      Op::Call {
        func: name,
        args: vec![task],
      },
    ))
  }

  /// A box's struct as the one of box kind `to` holds (a `Tree<i32>` as a `Tree<number>`),
  /// by a function of its own, which converts the boxes it holds by calling itself.
  fn convert_box(&mut self, b: &mut FunctionBuilder, v: Var, to: Kind) -> Result<Var, String> {
    let (from, Kind::Boxed(to_id)) = (b.kind(v), to) else {
      return Err(format!("LLVM backend: converting {} to {}", b.kind(v), to));
    };
    let name = format!(
      "ds_box_as__{}__{}",
      self.generator.code(from),
      self.generator.code(to)
    );
    if !self.file_coroutines.contains(&name) {
      self.file_coroutines.insert(name.clone());
      let mut fb = FunctionBuilder::new(&name, to);
      let inner_kind = self.generator.box_inner(to_id);
      let Kind::Object(shape) = inner_kind else {
        return Err(format!("LLVM backend: a box of {}", inner_kind));
      };
      let boxed = fb.param(from, Some("boxed"));
      let mut fields = Vec::new();
      for (field, field_kind) in self.generator.shape(shape).fields {
        let f = self.read_field(&mut fb, boxed, &field)?;
        fields.push(self.coerce(&mut fb, f, field_kind)?);
      }
      let rebuilt = fb.emit(inner_kind, Op::MakeObject { shape, fields });
      let result = fb.emit(
        to,
        Op::MakeBox {
          boxed: to_id,
          value: rebuilt,
        },
      );
      fb.ret(result);
      self.functions.push(fb.finish());
    }
    Ok(b.emit(
      to,
      Op::Call {
        func: name,
        args: vec![v],
      },
    ))
  }

  fn suspend(b: &mut FunctionBuilder, task: Var) -> (BlockId, BlockId) {
    b.emit_void(Op::Suspend(task));
    let stopped = b.emit(Kind::Bool, Op::Stopped(task));
    let (leave, go_on) = (b.block(), b.block());
    b.branch(stopped, (leave, vec![]), (go_on, vec![]));
    (leave, go_on)
  }

  /// Notes that nothing uses `idx`'s value.
  fn discard(&mut self, idx: TypedDatabaseIdx) {
    self.discarded.insert(idx);
    if self.generator.cancels() {
      let tycheck = self.generator.tycheck();
      tycheck.ty_db.values_of(&idx, &mut |v| {
        self.let_go.insert(v);
      });
    }
  }

  /// `await` on a task: its result.
  fn await_task(&mut self, b: &mut FunctionBuilder, v: Var) -> Result<Var, String> {
    let Kind::Task(id) = b.kind(v) else {
      return Ok(v);
    };
    let result = self.generator.task_result(id);
    if !b.is_coroutine() {
      return Ok(b.emit(result, Op::AwaitBlocking(v)));
    }
    if !self.generator.cancels() {
      return Ok(b.emit(result, Op::Await(v)));
    }
    let (leave, go_on) = Self::suspend(b, v);
    b.switch_to(leave);
    self.close_down_to(b, 0)?;
    if b.is_top_level() {
      let message = "waited for a task that was cancelled".to_string();
      let message = b.emit(Kind::Str, Op::Str(message));
      b.fail(message);
    } else {
      b.terminate(super::Terminator::Cancelled);
    }
    b.switch_to(go_on);
    Ok(b.emit(result, Op::TaskResult(v)))
  }

  /// Lower `idx` in the current block, returning the variable holding its value.
  fn expr(
    &mut self,
    b: &mut FunctionBuilder,
    idx: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    // What it's lowered to is where it's written.
    let outer = b.set_place(self.generator.place_of(idx));
    let v = self.expr_placed(b, idx, scope);
    b.restore_place(outer);
    v.map_err(|error| self.with_place(error, idx))
  }

  /// `error`, met lowering `idx`, with where that is in the program's own code. (The innermost
  /// place is noted first, and stays.)
  fn with_place(&self, error: String, idx: &TypedDatabaseIdx) -> String {
    if !error.starts_with("LLVM backend: ") || error.contains(PLACED) {
      return error;
    }
    let place = self.generator.place_of(idx);
    match place.and_then(|at| self.generator.own_place(at)) {
      Some(place) => format!("{error}{PLACED}{place})"),
      None => error,
    }
  }

  fn expr_placed(
    &mut self,
    b: &mut FunctionBuilder,
    idx: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    let v = self.expr_value(b, idx, scope)?;
    if self.let_go.contains(idx) && matches!(b.kind(v), Kind::Task(_)) {
      b.emit_void(Op::LetGo(v));
    }
    // A call of a function that never comes back (one that ends with `os::exit`), or a wait
    // for one: nothing after it runs.
    let node = self.generator.tycheck().ty_db.expr(idx);
    let comes_back = !matches!(node.ty(), Ty::Never)
      || !matches!(
        node,
        TypedExpr::FunctionCall { .. }
          | TypedExpr::DynamicMethodCall { .. }
          | TypedExpr::Await { .. }
          | TypedExpr::Sync { .. }
      );
    if !comes_back && !self.nevers.contains(&v) {
      b.terminate(super::Terminator::Abort);
      return Ok(self.never_value(b));
    }
    // A version is shared by every call with its argument kinds, so it gives what any of
    // them may (a union); the checker may know which member this call gives (a loop over
    // constant elements that `break`s, say).
    // A channel made where what it carries isn't said (`channel()`'s), where it is.
    // And a number that's declared to be of a type parameter is what that is in this version.
    let of_params = self.generator.tycheck().lets_of_params.get(idx);
    let v = match self.generator.tycheck().ty_db.expr(idx).ty_ref().as_ref() {
      ty @ Ty::Channel(_) => self.channel_as(b, v, of_params.unwrap_or(ty))?,
      _ => match of_params.and_then(|written| self.generator.kind_from_ty(written)) {
        Some(kind) if kind != b.kind(v) && self.can_coerce(b.kind(v), kind) => {
          self.coerce(b, v, kind)?
        }
        _ => v,
      },
    };
    match self.generator.tycheck().ty_db.expr(idx) {
      TypedExpr::FunctionCall { ty, .. } => self.narrow_to_ty(b, v, ty),
      _ => Ok(v),
    }
  }

  /// Whether `node` works something out, which a value known while compiling can replace. A
  /// literal is already as plain as it gets, and an array or object is better built from
  /// its parts (each replaced on its own). Reading an array out of something shares it,
  /// where its value would be another copy.
  fn may_replace(node: &TypedExpr) -> bool {
    let reads = matches!(
      node,
      TypedExpr::ObjectFieldAccess { .. }
        | TypedExpr::Index { .. }
        | TypedExpr::ArrayElement { .. }
        | TypedExpr::ArrayElementFromEnd { .. }
        | TypedExpr::ArrayRest { .. }
    );
    match node {
      TypedExpr::Binary { .. }
      | TypedExpr::Unary { .. }
      | TypedExpr::Block { .. }
      | TypedExpr::Conditional { .. }
      | TypedExpr::FunctionCall { .. }
      | TypedExpr::Interpolated { .. }
      | TypedExpr::Is { .. }
      | TypedExpr::Match { .. }
      | TypedExpr::For { .. } => true,
      _ => reads && !matches!(node.ty(), Ty::Array(_)),
    }
  }

  /// The value that `ty` says is known while compiling, when it's one an operation can hold:
  /// a number, boolean, string or bytes, or an array of one of those.
  fn known_value(&mut self, b: &mut FunctionBuilder, ty: &Ty) -> Option<Var> {
    let Ty::Array(ArrayTy::Elements(elems)) = ty else {
      return Self::known_scalar(b, ty);
    };
    let kind = match elems.first() {
      Some(first) => Some(Self::scalar_kind(first)?),
      None => None,
    };
    if !elems.iter().all(|e| Self::scalar_kind(e) == kind) {
      return None;
    }
    let elems = elems
      .iter()
      .map(|e| Self::known_scalar(b, e))
      .collect::<Option<Vec<Var>>>()?;
    let arr = self.generator.intern_array(kind);
    Some(b.emit(Kind::Array(arr), Op::MakeArray { arr, elems }))
  }

  /// The kind of the known number, boolean, string or bytes that `ty` is the type of.
  fn scalar_kind(ty: &Ty) -> Option<Kind> {
    match ty {
      Ty::Number(t, Some(v)) => Some(Kind::number(tycheck::typed_hir::settle(*t, Some(*v)))),
      Ty::Boolean(Some(_)) => Some(Kind::Bool),
      Ty::String(Some(_)) => Some(Kind::Str),
      Ty::Bytes(Some(_)) => Some(Kind::Bytes),
      _ => None,
    }
  }

  /// A machine integer (a length, a position) as the language's `i32`.
  fn int_as_i32(b: &mut FunctionBuilder, v: Var) -> Var {
    b.emit(Kind::Num(tycheck::typed_hir::NumTy::I32), Op::Convert(v))
  }

  /// The constant `n` as a number of kind `kind`.
  fn number_op(kind: Kind, n: tycheck::typed_hir::Num) -> Op {
    match kind.num_ty() {
      Some(t) if kind != Kind::Number => Op::NumConst(n.cast(t)),
      _ => Op::Number(n.as_f64()),
    }
  }

  /// The constant `v` holds, as a number of kind `to`, if `v` is a constant and `to` holds
  /// it exactly.
  fn constant_as(b: &FunctionBuilder, v: Var, to: Kind) -> Option<Op> {
    use tycheck::typed_hir::Num;
    let n = match b.defined_by(v)? {
      Op::NumConst(n) => *n,
      Op::Number(f) if f.fract() == 0.0 && f.abs() < 9.0e15 => Num::Int(*f as i128),
      Op::Number(f) => Num::Float(*f),
      _ => return None,
    };
    let t = to.num_ty()?;
    let fitted = n.fit(t)?;
    // (An `f32` that isn't the decimal written isn't it exactly.)
    if fitted.as_f64() != n.as_f64() {
      return None;
    }
    Some(Self::number_op(to, fitted))
  }

  /// The kind that numbers of kinds `a` and `b` are worked out in, where one is an `i64` or a `u64`. The
  /// checker has nothing but a literal be put with those: one that's an `i32` here (or an `i64`, if
  /// it's larger), and the other's type in the function's body. Numbers of any two types can be
  /// `compared`, though, so then it's one that has the values of both.
  fn literal_meets(a: Kind, b: Kind, compared: bool) -> Option<Kind> {
    let [i32, i64, u64] = [NumTy::I32, NumTy::I64, NumTy::U64].map(Kind::Num);
    let is = |x: Kind, y: Kind| (a, b) == (x, y) || (a, b) == (y, x);
    match () {
      _ if is(i32, i64) => Some(i64),
      _ if !compared && (is(i32, u64) || is(i64, u64)) => Some(u64),
      _ => None,
    }
  }

  /// `v`, a number, as one of kind `to` (unchanged when it is one already).
  fn convert_number(&mut self, b: &mut FunctionBuilder, v: Var, to: Kind) -> Result<Var, String> {
    let from = b.kind(v);
    if from == to {
      return Ok(v);
    }
    if !from.is_number() || !to.is_number() {
      return Err(format!("LLVM backend: converting {} to {}", from, to));
    }
    // A constant: converted now, as `as` converts it.
    let known = match b.defined_by(v) {
      Some(Op::NumConst(n)) => Some(*n),
      Some(Op::Number(f)) => Some(tycheck::typed_hir::Num::Float(*f)),
      _ => None,
    };
    if let Some(n) = known {
      return Ok(b.emit(to, Self::number_op(to, n)));
    }
    Ok(b.emit(to, Op::Convert(v)))
  }

  /// The positions of the elements of `xs`, of kind `elem`, in order: an array of numbers.
  fn array_order(
    &mut self,
    b: &mut FunctionBuilder,
    xs: Var,
    elem: Option<Kind>,
    descending: Var,
  ) -> Result<Var, String> {
    let order = Kind::Array(self.generator.intern_array(Some(Kind::Number)));
    match elem {
      // `[]`: nothing to put in order.
      None => self.make_array(b, Vec::new()),
      Some(k)
        if Self::part_kind(k) == k && (k.is_number() || matches!(k, Kind::Str | Kind::Bytes)) =>
      {
        Ok(b.emit(order, Op::ArrayOrder(xs, descending)))
      }
      // Floats of another type: put in order as f64s, which hold them all.
      Some(k) if k.is_number() => {
        let want = self.generator.intern_array(Some(Kind::Number));
        let xs = self.convert_array(b, xs, k, want)?;
        Ok(b.emit(order, Op::ArrayOrder(xs, descending)))
      }
      // Keys of more than one part: a tuple's, or an array's.
      Some(k @ (Kind::Object(_) | Kind::Array(_))) => self.order_by_parts(b, xs, k, descending),
      Some(other) => Err(format!(
        "LLVM backend: only numbers, strings or bytes can be sorted, not {}",
        other
      )),
    }
  }

  /// `__order` of `keys`, each of kind `key` a tuple or an array of numbers, strings or bytes: put
  /// in order part by part, the first that differs deciding, and one that runs out first
  /// being less. That's stable sorts by each part in turn, the last part first, so each is
  /// a sort of one of those (`nan` going last in each, as alone).
  fn order_by_parts(
    &mut self,
    b: &mut FunctionBuilder,
    keys: Var,
    key: Kind,
    descending: Var,
  ) -> Result<Var, String> {
    let numbers = Kind::Array(self.generator.intern_array(Some(Kind::Number)));
    let n = b.emit(Kind::Int, Op::ArrayLen(keys));
    let first = self.array_from(b, n, numbers, &mut |_, b, i| {
      Ok(b.emit(Kind::Number, Op::IntToNumber(i)))
    })?;
    match key {
      Kind::Object(id) => {
        let parts: Vec<Kind> = {
          let shape = self.generator.shape(id);
          (0..shape.fields.len())
            .map(|p| {
              let name = p.to_string();
              shape
                .fields
                .iter()
                .find(|(n, _)| *n == name)
                .map(|(_, k)| Self::part_kind(*k))
                .ok_or_else(|| format!("LLVM backend: a key without part {}", p))
            })
            .collect::<Result<_, _>>()?
        };
        let mut order = first;
        for (p, part) in parts.into_iter().enumerate().rev() {
          let name = p.to_string();
          order =
            self.sorted_by_part(b, keys, key, order, n, descending, part, &mut |l, b, k| {
              let x = l.read_field(b, k, &name)?;
              l.as_part(b, x)
            })?;
        }
        Ok(order)
      }
      Kind::Array(arr) => {
        let part = match self.generator.array_elem(arr) {
          Some(k) => Self::part_kind(k),
          // Keys that are all `[]`: as they are.
          None => return Ok(first),
        };
        // The longest key's length.
        let zero = b.emit(Kind::Int, Op::Int(0));
        let longest = Self::longest(b, keys, key, n);
        // Each place from the last: by the part there (or, where a key has none, a stand-in),
        // then by whether there's one, a key without coming first.
        let (header, body, exit) = (b.block(), b.block(), b.block());
        let at = b.block_param(header, Kind::Int, Some("at"));
        let so_far = b.block_param(header, numbers, None);
        let done = b.block_param(exit, numbers, None);
        b.jump(header, vec![longest, first]);
        b.switch_to(header);
        let more = b.emit(Kind::Bool, Op::IntLt(zero, at));
        b.branch(more, (body, vec![]), (exit, vec![so_far]));
        b.switch_to(body);
        let one = b.emit(Kind::Int, Op::Int(1));
        let place = b.emit(Kind::Int, Op::IntSub(at, one));
        let elem = part;
        let by_part =
          self.sorted_by_part(b, keys, key, so_far, n, descending, part, &mut |l, b, k| {
            let len = b.emit(Kind::Int, Op::ArrayLen(k));
            let has = b.emit(Kind::Bool, Op::IntLt(place, len));
            let (yes, no, join) = (b.block(), b.block(), b.block());
            let value = b.block_param(join, elem, None);
            b.branch(has, (yes, vec![]), (no, vec![]));
            b.switch_to(yes);
            let inner = match b.kind(k) {
              Kind::Array(a) => l.generator.array_elem(a),
              _ => None,
            }
            .ok_or("LLVM backend: a key that isn't an array")?;
            let x = b.emit(inner, Op::ArrayGet(k, place));
            let x = l.as_part(b, x)?;
            b.jump(join, vec![x]);
            b.switch_to(no);
            let stand_in = match elem {
              Kind::Str => b.emit(Kind::Str, Op::Str(String::new())),
              Kind::Bytes => b.emit(Kind::Bytes, Op::Bytes(Vec::new())),
              _ => b.emit(elem, Self::number_op(elem, tycheck::typed_hir::Num::Int(0))),
            };
            b.jump(join, vec![stand_in]);
            b.switch_to(join);
            Ok(value)
          })?;
        let by_having = self.sorted_by_part(
          b,
          keys,
          key,
          by_part,
          n,
          descending,
          Kind::Number,
          &mut |_, b, k| {
            let len = b.emit(Kind::Int, Op::ArrayLen(k));
            let has = b.emit(Kind::Bool, Op::IntLt(place, len));
            let (yes, no) = (
              b.emit(Kind::Number, Op::Number(1.0)),
              b.emit(Kind::Number, Op::Number(0.0)),
            );
            Ok(Self::pick(b, has, Kind::Number, yes, no))
          },
        )?;
        b.jump(header, vec![place, by_having]);
        b.switch_to(exit);
        Ok(done)
      }
      other => Err(format!("LLVM backend: {} can't be sorted", other)),
    }
  }

  /// What a part of a key is sorted as: a float as an `f64`, which holds it, and an integer
  /// (an `f64` doesn't hold every one beyond 2^53), a string or bytes as it is.
  fn part_kind(k: Kind) -> Kind {
    if k.is_number() && !k.is_integer() {
      Kind::Number
    } else {
      k
    }
  }

  /// A part of a key as [`Lowerer::part_kind`] has it.
  fn as_part(&mut self, b: &mut FunctionBuilder, x: Var) -> Result<Var, String> {
    match b.kind(x) {
      Kind::Int => Ok(b.emit(Kind::Number, Op::IntToNumber(x))),
      k if k.is_number() => self.convert_number(b, x, Self::part_kind(k)),
      Kind::Str | Kind::Bytes => Ok(x),
      other => Err(format!("LLVM backend: a key's part can't be {}", other)),
    }
  }

  /// `order`, the positions of the `n` `keys` in order so far, put in order by each key's
  /// `part` (of kind `kind`, as [`Lowerer::part_kind`] gives), ties keeping their order.
  #[allow(clippy::too_many_arguments)]
  fn sorted_by_part(
    &mut self,
    b: &mut FunctionBuilder,
    keys: Var,
    key: Kind,
    order: Var,
    n: Var,
    descending: Var,
    kind: Kind,
    part: &mut dyn FnMut(&mut Self, &mut FunctionBuilder, Var) -> Result<Var, String>,
  ) -> Result<Var, String> {
    let numbers = b.kind(order);
    let column_kind = Kind::Array(self.generator.intern_array(Some(kind)));
    let column = self.array_from(b, n, column_kind, &mut |l, b, j| {
      let at = b.emit(Kind::Number, Op::ArrayGet(order, j));
      let at = b.emit(Kind::Int, Op::NumberToInt(at));
      let k = b.emit(key, Op::ArrayGet(keys, at));
      part(l, b, k)
    })?;
    let moves = b.emit(numbers, Op::ArrayOrder(column, descending));
    self.array_from(b, n, numbers, &mut |_, b, j| {
      let from = b.emit(Kind::Number, Op::ArrayGet(moves, j));
      let from = b.emit(Kind::Int, Op::NumberToInt(from));
      Ok(b.emit(Kind::Number, Op::ArrayGet(order, from)))
    })
  }

  /// A new array of kind `kind` of `n` elements, each `each(i)`.
  fn array_from(
    &mut self,
    b: &mut FunctionBuilder,
    n: Var,
    kind: Kind,
    each: &mut dyn FnMut(&mut Self, &mut FunctionBuilder, Var) -> Result<Var, String>,
  ) -> Result<Var, String> {
    let made = b.emit(kind, Op::ArrayReserve(n));
    let zero = b.emit(Kind::Int, Op::Int(0));
    let (header, body, exit) = (b.block(), b.block(), b.block());
    let i = b.block_param(header, Kind::Int, Some("i"));
    b.jump(header, vec![zero]);
    b.switch_to(header);
    let more = b.emit(Kind::Bool, Op::IntLt(i, n));
    b.branch(more, (body, vec![]), (exit, vec![]));
    b.switch_to(body);
    let x = each(self, b, i)?;
    b.emit_void(Op::ArrayInit(made, i, x));
    let one = b.emit(Kind::Int, Op::Int(1));
    let i_next = b.emit(Kind::Int, Op::IntAdd(i, one));
    b.jump(header, vec![i_next]);
    b.switch_to(exit);
    Ok(made)
  }

  /// The length of the longest of the `n` arrays in `keys`, each of kind `key` (0 for none).
  fn longest(b: &mut FunctionBuilder, keys: Var, key: Kind, n: Var) -> Var {
    let zero = b.emit(Kind::Int, Op::Int(0));
    let (header, body, exit) = (b.block(), b.block(), b.block());
    let i = b.block_param(header, Kind::Int, Some("i"));
    let most = b.block_param(header, Kind::Int, None);
    let done = b.block_param(exit, Kind::Int, None);
    b.jump(header, vec![zero, zero]);
    b.switch_to(header);
    let more = b.emit(Kind::Bool, Op::IntLt(i, n));
    b.branch(more, (body, vec![]), (exit, vec![most]));
    b.switch_to(body);
    let k = b.emit(key, Op::ArrayGet(keys, i));
    let len = b.emit(Kind::Int, Op::ArrayLen(k));
    let longer = b.emit(Kind::Bool, Op::IntLt(most, len));
    let next = Self::pick(b, longer, Kind::Int, len, most);
    let one = b.emit(Kind::Int, Op::Int(1));
    let i_next = b.emit(Kind::Int, Op::IntAdd(i, one));
    b.jump(header, vec![i_next, next]);
    b.switch_to(exit);
    done
  }

  /// `yes` where `is` holds, else `no`: values already made, of kind `kind`.
  fn pick(b: &mut FunctionBuilder, is: Var, kind: Kind, yes: Var, no: Var) -> Var {
    let (on_yes, on_no, join) = (b.block(), b.block(), b.block());
    let v = b.block_param(join, kind, None);
    b.branch(is, (on_yes, vec![]), (on_no, vec![]));
    b.switch_to(on_yes);
    b.jump(join, vec![yes]);
    b.switch_to(on_no);
    b.jump(join, vec![no]);
    b.switch_to(join);
    v
  }

  /// A runtime helper's f64 result as the number type the checker gave the call.
  fn checked_number_result(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    ty: &Ty,
  ) -> Result<Var, String> {
    let have = b.kind(v);
    let holds_numbers = |k: Kind| {
      k == Kind::Number
        || matches!(k, Kind::Array(arr) if self.generator.array_elem(arr) == Some(Kind::Number))
    };
    if !holds_numbers(have) {
      return Ok(v);
    }
    match self.generator.kind_from_ty(ty) {
      Some(k) if k != have && self.can_coerce(have, k) => self.coerce(b, v, k),
      _ => Ok(v),
    }
  }

  /// Number `v` as text: a known integer written while compiling.
  pub(super) fn number_text(b: &mut FunctionBuilder, v: Var) -> Var {
    if let (Some(Op::NumConst(tycheck::typed_hir::Num::Int(i))), true) =
      (b.defined_by(v), b.kind(v).is_integer())
    {
      let text = i.to_string();
      return b.emit(Kind::Str, Op::Str(text));
    }
    b.emit(Kind::Str, Op::NumberToString(v))
  }

  fn known_scalar(b: &mut FunctionBuilder, ty: &Ty) -> Option<Var> {
    let op = match ty {
      Ty::Number(_, Some(v)) => Self::number_op(Self::scalar_kind(ty)?, *v),
      Ty::Boolean(Some(v)) => Op::Bool(*v),
      Ty::String(Some(s)) => Op::Str(s.to_string()),
      Ty::Bytes(Some(bytes)) => Op::Bytes(bytes.clone()),
      _ => return None,
    };
    Some(b.emit(Self::scalar_kind(ty)?, op))
  }

  fn expr_value(
    &mut self,
    b: &mut FunctionBuilder,
    idx: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    let tycheck = self.generator.tycheck();
    let node = tycheck.ty_db.expr(idx);

    // Replace with the compile-time value only when evaluating it does nothing else.
    if Self::may_replace(node) && node.ty().has_value() && tycheck.is_pure(idx) {
      if let Some(v) = self.known_value(b, &node.ty()) {
        return Ok(v);
      }
    }

    match node {
      TypedExpr::Number { ty, val } => {
        let v = val.unwrap_or(tycheck::typed_hir::Num::Int(0));
        let kind = Kind::number(tycheck::typed_hir::settle(*ty, Some(v)));
        Ok(b.emit(kind, Self::number_op(kind, v)))
      }
      // `value as T`: a number made another type.
      TypedExpr::Cast { expr, ty } => {
        let v = self.expr(b, expr, scope)?;
        if let Some((num, count)) = tycheck::vectors::vector_of(ty) {
          return self.vector_as(b, v, Kind::Vector(num, count));
        }
        let to = match ty {
          Ty::Number(t, v) => Kind::number(tycheck::typed_hir::settle(*t, *v)),
          // A value that's taken for any of its type.
          _ => {
            return match self.generator.kind_from_ty(ty) {
              Some(kind) => self.coerce(b, v, kind),
              None => Ok(v),
            }
          }
        };
        self.convert_number(b, v, to)
      }
      TypedExpr::Boolean { val: Some(v) } => Ok(b.emit(Kind::Bool, Op::Bool(*v))),
      TypedExpr::Boolean { val: None } => {
        Err("LLVM backend: boolean literal without a value".to_string())
      }
      TypedExpr::String { val, .. } => Ok(b.emit(
        Kind::Str,
        Op::Str(val.as_deref().unwrap_or_default().to_string()),
      )),
      TypedExpr::Bytes { val } => {
        Ok(b.emit(Kind::Bytes, Op::Bytes(val.clone().unwrap_or_default())))
      }
      TypedExpr::VariableRef { var, ty } => {
        // A reference doesn't re-run the definition, so a known value is safe to inline.
        if let Some(v) = Self::known_scalar(b, ty) {
          return Ok(v);
        }
        if let Some(v) = scope.get(var) {
          return Ok(*v);
        }
        if let Some(kind) = self.globals.get(var) {
          let v = b.emit(*kind, Op::LoadGlobal(var.clone()));
          b.name(v, var);
          return Ok(v);
        }
        self.is_made(var)?;
        let local = self.local_functions.get(var).copied();
        let own = || tycheck.ty_db.own_definition(var).map(|stmt| *stmt.value());
        if let Some(def) = local.or_else(own) {
          // A top-level function used as a value captures nothing, nor does a block's that
          // isn't in scope where it's used (in its own body, or another's).
          if let TypedExpr::FunctionDef(_) = tycheck.ty_db.expr(&def) {
            let shape = self.generator.intern_func(FuncShape {
              def,
              name: Some(var.clone()),
              captures: Vec::new(),
            })?;
            return Ok(b.emit(
              Kind::Func(shape),
              Op::MakeFunc {
                shape,
                captures: Vec::new(),
              },
            ));
          }
        }
        Err(format!("unknown variable: {}", var))
      }
      TypedExpr::FunctionParameter { name, .. } => scope
        .get(name)
        .copied()
        .ok_or_else(|| format!("LLVM backend: parameter `{}` is not in scope", name)),
      TypedExpr::Binary { op, lhs, rhs, .. } => self.binary(b, op, lhs, rhs, scope),
      TypedExpr::Await { expr, .. } => self.lower_await(b, expr, scope),
      // Left for the loop's exit to jump from (see `for_loop`).
      TypedExpr::Break { value, .. } => {
        let v = match value {
          Some(v) => self.expr(b, v, scope)?,
          None => self
            .loops
            .last()
            .map(|l| l.so_far)
            .ok_or_else(|| "LLVM backend: `break` outside a loop".to_string())?,
        };
        let outside = self.loops.last().map_or(0, |l| l.closings);
        self.close_down_to(b, outside)?;
        let from = b.current();
        self
          .loops
          .last_mut()
          .ok_or_else(|| "LLVM backend: `break` outside a loop".to_string())?
          .breaks
          .push((from, v));
        Ok(self.never_value(b))
      }
      TypedExpr::Foreign {
        symbol,
        args,
        ret,
        ret_ty,
        ty,
        through,
        ..
      } => self.foreign(b, symbol, args, *ret, ret_ty, ty, through.as_ref(), scope),
      TypedExpr::Unsafe { body, .. } => self.expr(b, body, scope),
      TypedExpr::CMemory { op, args, elem, ty } => self.c_memory(b, *op, args, elem, ty, scope),
      TypedExpr::Closing { body, close, .. } => {
        let outside = self.closings.len();
        self.closings.push((*close, scope.clone()));
        let value = self.expr(b, body, scope);
        if value.is_err() {
          self.closings.truncate(outside);
        }
        let value = value?;
        self.close_down_to(b, outside)?;
        self.closings.truncate(outside);
        Ok(value)
      }
      TypedExpr::Try {
        expr,
        fails,
        top_level,
        ..
      } => self.lower_try(b, expr, fails, *top_level, scope),
      // `sync call`: the call's blocking version, which gives its value.
      TypedExpr::Sync { expr, .. } => {
        let outer = std::mem::replace(&mut self.blocking, true);
        let v = self.awaited_expr(b, expr, scope);
        self.blocking = outer;
        match v? {
          Awaited::Value(v) => Ok(v),
          Awaited::Task(v) => match b.kind(v) {
            Kind::Task(id) => Ok(b.emit(self.generator.task_result(id), Op::AwaitBlocking(v))),
            _ => Ok(v),
          },
        }
      }
      TypedExpr::Unary { op, expr, .. } => {
        let inner = self.expr(b, expr, scope)?;
        self.unary_var(b, op, inner)
      }
      TypedExpr::Block { stmts, .. } => {
        let mut scope = scope.clone();
        let mut last = None;
        // A function defined in a block (`f name(...)`, or `let name = f(...) ...`) is a
        // closure over the block's locals. It's made where it's defined, or, when it uses a
        // function the block defines further down that is itself a closure, once that one
        // is made. (Making one has no effect, and it can't change, so when doesn't matter
        // otherwise; code that runs before a function's definition can't use it.)
        let mut needs = self.block_needs(stmts, &scope);
        self.group_functions(stmts, &mut needs);
        let outer_unmade = self.unmade.clone();
        let outer_functions = self.local_functions.clone();
        let mut waiting: Vec<(String, TypedDatabaseIdx)> = Vec::new();
        let functions = self.block_functions(stmts);
        if !functions.is_empty() {
          std::rc::Rc::make_mut(&mut self.local_functions).extend(functions.iter().cloned());
        }
        // (One can be called before it's made, if it captures nothing.)
        for (_, value) in &functions {
          self.record_functions_around(value);
        }
        for (k, stmt) in stmts.iter().enumerate() {
          match stmt {
            TypedStmt::Expr(e) => {
              if k + 1 < stmts.len() {
                self.discard(*e);
              }
              last = Some(self.expr(b, e, &scope)?)
            }
            TypedStmt::VariableDef { name, value, .. } if needs.contains_key(name) => {
              waiting.push((name.clone(), *value));
              last = None;
            }
            TypedStmt::VariableDef { name, value, .. } => {
              let v = self.expr(b, value, &scope)?;
              b.bind(&mut scope, name, v);
              last = None;
            }
            TypedStmt::FunctionDef { name, value, .. } => {
              waiting.push((name.clone(), *value));
              last = None;
            }
            // Methods that use the block's names are made as its functions are.
            TypedStmt::ImplDef { methods, .. } => {
              for method in methods.iter().filter(|m| tycheck.uses_block_names(m)) {
                waiting.push((self.method_global(method), *method));
              }
            }
            TypedStmt::StructDef { .. } | TypedStmt::TraitDef { .. } => {}
          }
          // Make what's ready, until nothing more is (one made may be what another waits
          // for); what still waits is recorded, for a call to it before it's made.
          loop {
            let ready = waiting.iter().position(|(name, _)| {
              needs
                .get(name)
                .is_none_or(|n| n.iter().all(|x| scope.contains_key(x)))
            });
            let Some(i) = ready else { break };
            let (name, value) = waiting.remove(i);
            self.unmade.remove(&value);
            if tycheck.is_method(&value) {
              self.make_method(b, &value, &scope)?;
              continue;
            }
            let v = self.expr(b, &value, &scope)?;
            b.bind(&mut scope, &name, v);
          }
          for (name, value) in &waiting {
            let missing = needs[name]
              .iter()
              .filter(|x| !scope.contains_key(*x))
              .cloned()
              .collect();
            self.unmade.insert(*value, missing);
          }
        }
        self.unmade = outer_unmade;
        self.local_functions = outer_functions;
        // A block that ends in a `let` (or has nothing) produces 0, like `print`.
        match last {
          Some(v) => Ok(v),
          None => Ok(b.emit(Kind::Number, Op::Number(0.0))),
        }
      }
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        // `if x is T ...`: which branch runs depends on `x`'s kind, so switch on it and
        // lower each branch only for the kinds that can take it (a branch was typed with
        // `x` narrowed, so it may not work for the others).
        self.with_tested_members(b, condition, scope, &mut |lowerer, b, scope| match lowerer
          .static_truth(b, condition, scope)
        {
          Some(true) => lowerer.expr(b, then_branch, scope),
          Some(false) => lowerer.expr(b, else_branch, scope),
          None => lowerer.conditional(b, condition, then_branch, else_branch, scope),
        })
      }
      TypedExpr::FunctionCall { def, args, ty, .. } => {
        // A call through a variable holding a computed function value calls that value
        // (built where its captures are in scope), not the function the checker found.
        if let Some(var) = tycheck.calls_through_variables.get(idx) {
          let value = self.expr(b, var, scope)?;
          return self.call_value(b, value, args, ty, scope);
        }
        self.call(b, def, args, ty, scope)
      }
      TypedExpr::StructConstructor { name } => Err(format!(
        "LLVM backend: `{}` is a struct type, not a value; construct it with `{} {{ }}`",
        name, name
      )),
      TypedExpr::Object { fields, .. } => {
        let fields: Vec<_> = fields.iter().collect();
        self.object(b, None, &fields, scope)
      }
      // The checker didn't know the fields of `base`, but in this version they are known.
      TypedExpr::OpenObject { base, fields, .. } => {
        let base = self.expr(b, base, scope)?;
        let mut written = Vec::with_capacity(fields.len());
        for (name, value) in fields {
          written.push((name.clone(), self.expr(b, value, scope)?));
        }
        let mut all = std::iter::once(&base).chain(written.iter().map(|(_, v)| v));
        if let Some(never) = all.find(|v| self.nevers.contains(v)) {
          return Ok(*never);
        }
        self.object_from(b, base, &written)
      }
      // An object of its elements, named `0`, `1`, ..., each of the kind its type has.
      TypedExpr::Tuple { vals, ty } => {
        let Ty::Tuple(tys) = ty else {
          return Err(format!("LLVM backend: a tuple of type `{}`", ty.written()));
        };
        let mut fields = Vec::with_capacity(vals.len());
        for (i, (value, t)) in vals.iter().zip(tys).enumerate() {
          let mut v = self.expr(b, value, scope)?;
          if self.nevers.contains(&v) {
            return Ok(v);
          }
          if let Some(to) = self
            .generator
            .kind_from_ty(t)
            .filter(|to| self.goes_in(b.kind(v), *to))
          {
            v = self.coerce(b, v, to)?;
          }
          fields.push((i.to_string(), v));
        }
        Ok(self.make_object(b, Some(crate::llvm::kinds::TUPLE), fields))
      }
      TypedExpr::StructInstance { name, fields, .. } => {
        let fields: Vec<_> = fields.iter().collect();
        let args = match self.generator.tycheck.ty_db.expr(idx).ty() {
          Ty::Instance(_, args, _) => args,
          _ => Vec::new(),
        };
        let declared = self.generator.declared_field_kinds(name, &args);
        let written = name.to_string();
        let v = self.object(b, Some((&written, &declared)), &fields, scope)?;
        // A struct that holds itself lives in a box, so its values can nest to any depth.
        match self
          .generator
          .kind_from_ty(&Ty::Instance(*name, args, None))
        {
          Some(Kind::Boxed(id)) => {
            let inner = self.generator.box_inner(id);
            // Fields whose numbers are of other types (`Tree { value: 1 }` in a
            // `Tree<number>`): converted.
            let v = if b.kind(v) != inner && self.can_coerce(b.kind(v), inner) {
              self.coerce(b, v, inner)?
            } else {
              v
            };
            if b.kind(v) != inner {
              return Err(format!(
                "LLVM backend: this `{}` is {}, but its box holds {}",
                name,
                b.kind(v),
                inner
              ));
            }
            Ok(b.emit(
              Kind::Boxed(id),
              Op::MakeBox {
                boxed: id,
                value: v,
              },
            ))
          }
          _ => Ok(v),
        }
      }
      TypedExpr::ObjectFieldAccess { object, field, .. } => {
        let obj = self.expr(b, object, scope)?;
        self.read_field(b, obj, field)
      }
      TypedExpr::DynamicMethodCall {
        receiver,
        method,
        args,
        ty,
        trait_name,
      } => {
        // The checker didn't know the receiver's type, but in this version it is known.
        let recv = self.expr(b, receiver, scope)?;
        self.method_call(b, recv, method, trait_name.as_deref(), args, ty, scope)
      }
      TypedExpr::FunctionDef(fd) => {
        let name = fd.name.clone().or_else(|| self.local_function_name(idx));
        self.closure(b, idx, name, scope)
      }
      TypedExpr::Array {
        vals: Some(vals), ..
      } => {
        let mut elems = Vec::with_capacity(vals.len());
        for v in vals {
          elems.push(self.expr(b, v, scope)?);
        }
        let elems = self.settle_together(b, vals, elems);
        self.make_array(b, elems)
      }
      TypedExpr::Map { entries, ty } => self.make_map(b, entries, ty, scope),
      TypedExpr::Array { vals: None, .. } => {
        Err("LLVM backend: incomplete array literal".to_string())
      }
      // `...rest`: a new array of the elements from `from` on.
      TypedExpr::ArrayRest {
        array,
        from,
        trailing,
        ..
      } => {
        let xs = self.expr(b, array, scope)?;
        let from = b.emit(Kind::Int, Op::Int(*from as i64));
        let trailing = b.emit(Kind::Int, Op::Int(*trailing as i64));
        Ok(b.emit(b.kind(xs), Op::ArrayRest(xs, from, trailing)))
      }
      // A name after `...`: element `len - back`; an array shorter than the pattern's
      // names aborts the program.
      TypedExpr::ArrayElementFromEnd {
        array,
        back,
        needs,
        ty,
      } => {
        let xs = self.expr(b, array, scope)?;
        let elem = self
          .array_elem(b.kind(xs))?
          .ok_or_else(|| "LLVM backend: can't destructure an empty array".to_string())?;
        let len = b.emit(Kind::Int, Op::ArrayLen(xs));
        let needs = b.emit(Kind::Int, Op::Int(*needs as i64));
        let short = b.emit(Kind::Bool, Op::IntLt(len, needs));
        let (ok, abort) = (b.block(), b.block());
        b.branch(short, (abort, vec![]), (ok, vec![]));
        b.switch_to(abort);
        b.terminate(super::Terminator::Abort);
        b.switch_to(ok);
        let back = b.emit(Kind::Int, Op::Int(*back as i64));
        let i = b.emit(Kind::Int, Op::IntSub(len, back));
        let got = b.emit(elem, Op::ArrayGet(xs, i));
        self.narrow_to_ty(b, got, ty)
      }
      // `"a ${x} b"`: each piece written as text, then joined.
      TypedExpr::Interpolated { parts, .. } => {
        let mut joined: Option<Var> = None;
        for part in parts {
          let v = self.expr(b, part, scope)?;
          let v = self.await_all(b, v)?;
          let text = self.as_text(b, v)?;
          joined = Some(match joined {
            Some(j) => b.emit(Kind::Str, Op::Concat(j, text)),
            None => text,
          });
        }
        Ok(joined.unwrap_or_else(|| b.emit(Kind::Str, Op::Str(String::new()))))
      }
      // `a..b`, as an array. (A loop over one written in it counts instead, where it can:
      // see `elements`.)
      TypedExpr::Range {
        start,
        end,
        inclusive,
        ty,
      } => {
        let elem = self.range_elem(ty);
        let (from, to) = self.range_ends(b, start, end, scope)?;
        let done = self.range_array(b, from, to, *inclusive, elem)?;
        self.narrow_to_ty(b, done, ty)
      }
      // `xs[i]` as written: an index out of range, or not a whole number, stops the program
      // with why (checked in that order, as the JavaScript backend does).
      TypedExpr::Index { array, index, ty } => {
        let xs = self.expr(b, array, scope)?;
        let n = self.expr(b, index, scope)?;
        if let Kind::Map(_) = b.kind(xs) {
          return self.map_at(b, xs, n, ty);
        }
        let elem = self.array_elem(b.kind(xs))?;
        let (Some(i), Some(elem)) = (self.index_checked(b, xs, n)?, elem) else {
          return Ok(self.never_value(b));
        };
        let got = Self::element_at(b, xs, i, elem);
        self.narrow_to_ty(b, got, ty)
      }
      TypedExpr::ArrayElement { array, index, ty } => {
        // Destructuring `let [a, b] = xs`: a short array aborts the program.
        let xs = self.expr(b, array, scope)?;
        let elem = self
          .array_elem(b.kind(xs))?
          .ok_or_else(|| "LLVM backend: can't destructure an empty array".to_string())?;
        let i = b.emit(Kind::Int, Op::Int(*index as i64));
        let len = b.emit(Kind::Int, Op::ArrayLen(xs));
        let in_bounds = b.emit(Kind::Bool, Op::IntLt(i, len));
        let ok = b.block();
        let short = b.block();
        b.branch(in_bounds, (ok, vec![]), (short, vec![]));
        b.switch_to(short);
        b.terminate(super::Terminator::Abort);
        b.switch_to(ok);
        let got = b.emit(elem, Op::ArrayGet(xs, i));
        self.narrow_to_ty(b, got, ty)
      }
      TypedExpr::For {
        binding,
        iterable,
        where_clause,
        acc_init,
        from_first,
        fold_acc,
        fold_index,
        body,
        ty,
      } => {
        let lp = Loop {
          discarded: self.discarded.contains(idx),
          binding,
          iterable,
          where_clause: where_clause.as_ref(),
          acc_init: acc_init.as_ref(),
          from_first: from_first.as_deref(),
          fold_acc: fold_acc.as_deref(),
          fold_index: fold_index.as_deref(),
          body,
          ty,
        };
        self.for_loop(b, lp, scope)
      }
      TypedExpr::While {
        condition,
        state,
        init,
        state_ty,
        body,
        ty,
      } => {
        let state = state.as_deref().zip(init.as_ref());
        self.while_loop(b, condition, state, state_ty, body, ty, scope)
      }
      // `x is T` on its own: known from the kind, or from a union's tag.
      TypedExpr::Is { subject, tests, .. } => {
        let v = self.expr(b, subject, scope)?;
        if let Kind::Union(_) = b.kind(v) {
          return self.switch_on_union(b, v, |lowerer, b, member, _| {
            let passes = tests.iter().any(|t| lowerer.kind_passes(b.kind(member), t));
            Ok(b.emit(Kind::Bool, Op::Bool(passes)))
          });
        }
        let passes = tests.iter().any(|t| self.kind_passes(b.kind(v), t));
        Ok(b.emit(Kind::Bool, Op::Bool(passes)))
      }
      // The case each member kind of the subject takes, decided at compile time.
      TypedExpr::Match {
        subject,
        subject_var,
        cases,
        ..
      } => {
        let v = self.expr(b, subject, scope)?;
        if let Kind::Union(_) = b.kind(v) {
          return self.switch_on_union_partial(b, v, |lowerer, b, member, _| {
            lowerer.match_cases(b, member, cases, subject_var.as_deref(), scope)
          });
        }
        self
          .match_cases(b, v, cases, subject_var.as_deref(), scope)?
          .ok_or_else(|| {
            format!(
              "LLVM backend: no case of this `match` matches a {}",
              b.kind(v)
            )
          })
      }
      TypedExpr::Unresolved => Err("LLVM backend: unresolved expression".to_string()),
      TypedExpr::Error => Err("LLVM backend: typed expression error".to_string()),
      // (`module::browser_only` was reported.)
      TypedExpr::Host { .. } => Err("LLVM backend: a page's own functions and values".to_string()),
    }
  }

  /// The cases of a `match` that `value` (not a union) may take, in order: the first
  /// whose type it has, unless that case has an array pattern, which also needs enough
  /// elements and otherwise falls through to the next. `None` if no case fits its kind;
  /// when the cases that do fit may all fall through, the program aborts there.
  fn match_cases(
    &mut self,
    b: &mut FunctionBuilder,
    value: Var,
    cases: &[tycheck::typed_hir::TypedMatchCase],
    subject_var: Option<&str>,
    scope: &Scope,
  ) -> Result<Option<Var>, String> {
    let kind = b.kind(value);
    let tycheck = self.generator.tycheck();
    // `[]`'s kind has no elements: a case needing some never matches it.
    let empty = matches!(kind, Kind::Array(id) if self.generator.array_elem(id).is_none());
    // A literal fits values of its kind, a number one of any type.
    let literal_fits = |l: &TypedDatabaseIdx| match tycheck.ty_db.expr(l).ty() {
      Ty::Number(..) => kind.is_number(),
      Ty::String(_) => kind == Kind::Str,
      Ty::Bytes(_) => kind == Kind::Bytes,
      Ty::Boolean(_) => kind == Kind::Bool,
      _ => false,
    };
    let fitting: Vec<_> = cases
      .iter()
      .filter(|c| {
        if c.literals.is_empty() {
          c.tests.is_empty() || c.tests.iter().any(|t| self.kind_passes(kind, t))
        } else {
          c.literals.iter().any(literal_fits)
        }
      })
      .filter(|c| !(empty && c.min_len.is_some_and(|n| n > 0)))
      .collect();
    if fitting.is_empty() {
      return Ok(None);
    }
    let mut results: Vec<(BlockId, Var)> = Vec::new();
    let mut bodies: Vec<(TypedDatabaseIdx, Var)> = Vec::new();
    let mut exhaustive = false;
    for case in fitting {
      // Where the value goes when this case doesn't take it: the next case. Made when the
      // case can fail: a test of the value (an array pattern's length, a literal), or a
      // guard.
      let mut next: Option<BlockId> = None;
      fn fall_through(b: &mut FunctionBuilder, next: &mut Option<BlockId>, cond_fails: Var) {
        let this = b.block();
        let to = *next.get_or_insert_with(|| b.block());
        b.branch(cond_fails, (to, vec![]), (this, vec![]));
        b.switch_to(this);
      }
      // A length test: arrays only (the checker rejects patterns on anything else).
      if let (Some(n), Kind::Array(_)) = (case.min_len, kind) {
        let len = b.emit(Kind::Int, Op::ArrayLen(value));
        let need = b.emit(Kind::Int, Op::Int(n as i64));
        let short = b.emit(Kind::Bool, Op::IntLt(len, need));
        fall_through(b, &mut next, short);
        // `[]`: exactly that many, so a longer array goes on too.
        if case.exact_len {
          let long = b.emit(Kind::Bool, Op::IntLt(need, len));
          fall_through(b, &mut next, long);
        }
      }
      // One equal to the value goes to the case, and the last that isn't, to the next.
      let literals: Vec<_> = case.literals.iter().filter(|l| literal_fits(l)).collect();
      let matched = (literals.len() > 1).then(|| b.block());
      for (i, lit) in literals.iter().enumerate() {
        let lit = self.expr(b, lit, scope)?;
        // Numbers of different types compared as f64s, which tells apart any literal
        // from a whole number of the value's type.
        let (value, lit) = if b.kind(lit) != kind && kind.is_number() {
          (
            self.convert_number(b, value, Kind::Number)?,
            self.convert_number(b, lit, Kind::Number)?,
          )
        } else {
          (value, lit)
        };
        let differs = b.emit(Kind::Bool, Op::Compare(CmpOp::Ne, value, lit));
        match matched {
          Some(matched) if i + 1 < literals.len() => {
            let other = b.block();
            b.branch(differs, (other, vec![]), (matched, vec![]));
            b.switch_to(other);
          }
          Some(matched) => {
            fall_through(b, &mut next, differs);
            b.jump(matched, vec![]);
            b.switch_to(matched);
          }
          None => fall_through(b, &mut next, differs),
        }
      }
      let mut case_scope = scope.clone();
      if let Some(name) = subject_var {
        b.bind(&mut case_scope, name, value);
      }
      if let Some(name) = &case.binding {
        b.bind(&mut case_scope, name, value);
      }
      // A pattern's names and tests, in order, then the guard: each test that fails
      // sends the value on.
      let mut never = false;
      for step in &case.steps {
        match step {
          TypedCaseStep::Let(TypedStmt::VariableDef {
            name, value: read, ..
          }) => {
            let v = self.expr(b, read, &case_scope)?;
            b.bind(&mut case_scope, name, v);
          }
          TypedCaseStep::Let(_) => {}
          TypedCaseStep::Check(check) => {
            let g = self.expect_bool(b, check, &case_scope)?;
            let fails = b.emit(Kind::Bool, Op::Not(g));
            fall_through(b, &mut next, fails);
          }
          // A part that must have a type: decided by its kind, or a union's tag. Past the
          // test, a union is only of the members that fit: several can, as an `Option::Some` of
          // `[]` and one of numbers do, and what's read from it may be in none of the others.
          TypedCaseStep::Is { var, tests, .. } => {
            let part = *case_scope
              .get(var)
              .ok_or_else(|| format!("unknown variable: {}", var))?;
            let part_kind = b.kind(part);
            let Kind::Union(_) = part_kind else {
              if !tests.iter().any(|t| self.kind_passes(part_kind, t)) {
                never = true;
                break;
              }
              continue;
            };
            let members = self.generator.members(part_kind);
            let fits: Vec<usize> = (0..members.len())
              .filter(|i| tests.iter().any(|t| self.kind_passes(members[*i], t)))
              .collect();
            if fits.is_empty() {
              never = true;
              break;
            }
            let tag = b.emit(Kind::Int, Op::UnionTag(part));
            for i in (0..members.len()).filter(|i| !fits.contains(i)) {
              let index = b.emit(Kind::Int, Op::Int(i as i64));
              let other = b.emit(Kind::Bool, Op::IntEq(tag, index));
              fall_through(b, &mut next, other);
            }
            if let [i] = fits[..] {
              let member = b.emit(members[i], Op::UnionMember(part, i));
              b.bind(&mut case_scope, var, member);
            } else if fits.len() < members.len() {
              let fitting = self.switch_on_union_partial(b, part, |_, _, member, i| {
                Ok(fits.contains(&i).then_some(member))
              })?;
              b.bind(&mut case_scope, var, fitting);
            }
          }
        }
      }
      // A part whose kind never fits: the value always goes on to the next case.
      if never {
        let to = *next.get_or_insert_with(|| b.block());
        b.jump(to, vec![]);
        b.switch_to(to);
        continue;
      }
      if let Some(guard) = &case.guard {
        let g = self.expect_bool(b, guard, &case_scope)?;
        let fails = b.emit(Kind::Bool, Op::Not(g));
        fall_through(b, &mut next, fails);
      }
      let result = self.expr(b, &case.body, &case_scope)?;
      results.push((b.current(), result));
      bodies.push((case.body, result));
      match next {
        Some(next) => b.switch_to(next),
        None => {
          exhaustive = true;
          break;
        }
      }
    }
    // Every fitting case needed more elements than the array has.
    if !exhaustive {
      b.terminate(super::Terminator::Abort);
    }
    let meets = self.arms_meet(b, &bodies);
    for ((end, v), to) in results.iter_mut().zip(meets) {
      *v = self.literal_at(b, *end, *v, to);
    }
    let results = self.arriving(b, results);
    if results.is_empty() {
      return Ok(Some(self.never_value(b)));
    }
    if let [(end, only)] = results.as_slice() {
      if exhaustive {
        b.switch_to(*end);
        return Ok(Some(*only));
      }
    }
    let kind = results
      .iter()
      .map(|(_, v)| b.kind(*v))
      .reduce(|a, k| self.generator.join_or_union(a, k))
      .expect("a fitting case");
    let join = b.block();
    let result = b.block_param(join, kind, None);
    for (end, v) in results {
      b.switch_to(end);
      let v = self.coerce(b, v, kind)?;
      b.jump(join, vec![v]);
    }
    b.switch_to(join);
    Ok(Some(result))
  }

  fn binary(
    &mut self,
    b: &mut FunctionBuilder,
    op: &BinaryOp,
    lhs: &TypedDatabaseIdx,
    rhs: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    if matches!(op, BinaryOp::And | BinaryOp::Or) {
      // `x is T && x ...`: the right side was typed with `x` narrowed, so switch on `x`
      // and lower it only for the kinds that reach it.
      let is_and = matches!(op, BinaryOp::And);
      return self.with_tested_members(b, lhs, scope, &mut |lowerer, b, scope| match lowerer
        .static_truth(b, lhs, scope)
      {
        Some(l) if l != is_and => Ok(b.emit(Kind::Bool, Op::Bool(l))),
        Some(_) => lowerer.expect_bool(b, rhs, scope),
        None => lowerer.short_circuit(b, is_and, lhs, rhs, scope),
      });
    }

    if matches!(op, BinaryOp::Add) && [lhs, rhs].iter().any(|side| self.is_part_untyped(side)) {
      let [l, r] = self.part_untyped_sides(b, [lhs, rhs], scope)?;
      return self.binary_vars(b, op, l, r);
    }
    let l = self.expr(b, lhs, scope)?;
    let r = self.expr(b, rhs, scope)?;
    if matches!(
      (op, b.kind(l), b.kind(r)),
      (BinaryOp::Add, Kind::Array(_), Kind::Array(_))
    ) {
      let sides = self.settle_together(b, &[*lhs, *rhs], vec![l, r]);
      return self.binary_vars(b, op, sides[0], sides[1]);
    }
    // (`x + 0.1`, `x` an `f32`. One that's the same in any type is as good later.)
    let small =
      |v: Var| b.kind(v).num_ty().is_some_and(|t| t.is_float()) && b.kind(v) != Kind::Number;
    if small(l) != small(r) && b.kind(l).is_number() && b.kind(r).is_number() {
      let sides = self.settle_together(b, &[*lhs, *rhs], vec![l, r]);
      return self.binary_vars(b, op, sides[0], sides[1]);
    }
    self.binary_vars(b, op, l, r)
  }

  /// `lhs && rhs` (or `||`): only evaluate the right side when the left doesn't decide it.
  fn short_circuit(
    &mut self,
    b: &mut FunctionBuilder,
    is_and: bool,
    lhs: &TypedDatabaseIdx,
    rhs: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    {
      let l = self.expect_bool(b, lhs, scope)?;
      let rhs_bb = b.block();
      let join = b.block();
      let result = b.block_param(join, Kind::Bool, None);
      // Skipping the right side means the left decided it: false for &&, true for ||.
      if is_and {
        b.branch(l, (rhs_bb, vec![]), (join, vec![l]));
      } else {
        b.branch(l, (join, vec![l]), (rhs_bb, vec![]));
      }
      b.switch_to(rhs_bb);
      let r = self.expect_bool(b, rhs, scope)?;
      b.jump(join, vec![r]);
      b.switch_to(join);
      Ok(result)
    }
  }

  /// The method that gives values of kind `kind` an operator, and what it's called, if they're of one
  /// of the program's types that has it (docs/design/operators.md).
  fn own_operator(
    &self,
    operator: Option<Operator>,
    kind: Kind,
  ) -> Option<(&'static str, TypedDatabaseIdx)> {
    let Kind::Object(shape) = self.generator.seen_through(kind) else {
      return None;
    };
    let (trait_name, method) = self.generator.tycheck().own_operator(operator)?;
    let name = self.generator.shape(shape).name?;
    let found = self
      .generator
      .tycheck()
      .trait_impl_for(&name, method, Some(trait_name))?;
    Some((method, found.0))
  }

  /// `l <op> r` on lowered operands. An operand that's a union is switched on, applying
  /// `op` to each member it may hold, but the right side of an operator that's the left's own.
  fn binary_vars(
    &mut self,
    b: &mut FunctionBuilder,
    op: &BinaryOp,
    l: Var,
    r: Var,
  ) -> Result<Var, String> {
    // A pairing of members the operator doesn't take can't occur in a program the checker
    // accepted (it leaves such pairings out of the result's type, as for an element of a
    // mixed array read where only one member is possible), so it aborts. Only a pairing of
    // two plain kinds is dropped this way: its error comes before anything is emitted.
    let pairing = |lowerer: &mut Self, b: &mut FunctionBuilder, x: Var, y: Var| {
      let plain = |v: Var| !matches!(b.kind(v), Kind::Union(_));
      let own = lowerer.own_operator(op.operator(), b.kind(x)).is_some();
      let both_plain = plain(x) && plain(y) && !own;
      match lowerer.binary_vars(b, op, x, y) {
        Ok(v) => Ok(Some(v)),
        Err(_) if both_plain => Ok(None),
        Err(e) => Err(e),
      }
    };
    if let Kind::Union(_) = b.kind(l) {
      // `x + x`: both sides are the same member, not every pairing of members.
      let same = l == r;
      return self.switch_on_union_partial(b, l, |lowerer, b, member, _| {
        pairing(lowerer, b, member, if same { member } else { r })
      });
    }
    if let Some((method, def)) = self.own_operator(op.operator(), b.kind(l)) {
      let gives = self.call_trait_method(b, method, &def, vec![l, r], &Ty::Generic)?;
      if !op.compares_order() || self.nevers.contains(&gives) {
        return Ok(gives);
      }
      // `a < b` is `a.compare(b) < 0`.
      let zero = b.emit(
        b.kind(gives),
        Self::number_op(b.kind(gives), tycheck::typed_hir::Num::Int(0)),
      );
      return self.binary_vars(b, op, gives, zero);
    }
    if let Kind::Union(_) = b.kind(r) {
      return self
        .switch_on_union_partial(b, r, |lowerer, b, member, _| pairing(lowerer, b, l, member));
    }
    let cmp = match op {
      BinaryOp::Eq => Some(CmpOp::Eq),
      BinaryOp::Neq => Some(CmpOp::Ne),
      BinaryOp::Lt => Some(CmpOp::Lt),
      BinaryOp::Lte => Some(CmpOp::Le),
      BinaryOp::Gt => Some(CmpOp::Gt),
      BinaryOp::Gte => Some(CmpOp::Ge),
      _ => None,
    };
    match (b.kind(l), b.kind(r)) {
      (Kind::Str, Kind::Str) => match (op, cmp) {
        (BinaryOp::Add, _) => Ok(b.emit(Kind::Str, Op::Concat(l, r))),
        (_, Some(c)) => Ok(b.emit(Kind::Bool, Op::Compare(c, l, r))),
        _ => Err(format!("LLVM backend: `{}` does not work on strings", op)),
      },
      (Kind::Bytes, Kind::Bytes) => match (op, cmp) {
        (BinaryOp::Add, _) => Ok(b.emit(Kind::Bytes, Op::Concat(l, r))),
        (_, Some(c)) => Ok(b.emit(Kind::Bool, Op::Compare(c, l, r))),
        _ => Err(format!("LLVM backend: `{}` does not work on bytes", op)),
      },
      (Kind::Bool, Kind::Bool) => match cmp {
        Some(c @ (CmpOp::Eq | CmpOp::Ne)) => Ok(b.emit(Kind::Bool, Op::Compare(c, l, r))),
        _ => Err(format!(
          "LLVM backend: `{}` does not work on booleans (only == and != do)",
          op
        )),
      },
      // `x << n`, `x >> n`: `n` of any integer type, checked to be less than `x`'s width.
      (lk, rk)
        if matches!(op, BinaryOp::Shl | BinaryOp::Shr) && lk.is_integer() && rk.is_integer() =>
      {
        let arith = if matches!(op, BinaryOp::Shl) {
          ArithOp::Shl
        } else {
          ArithOp::Shr
        };
        self.shift(b, arith, l, r)
      }
      // Integers of two types, in a body lowered for arguments the checker didn't see
      // (`v & 0xff`, `v` a `u32`): the right side as the left's type, as the checker
      // makes a literal.
      (lk, rk)
        if matches!(op, BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor)
          && lk.is_integer()
          && rk.is_integer()
          && lk != rk =>
      {
        let r = self.convert_number(b, r, lk)?;
        self.binary_vars(b, op, l, r)
      }
      (lk, rk)
        if matches!(
          op,
          BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor | BinaryOp::Shl | BinaryOp::Shr
        ) && lk.is_number()
          && rk.is_number()
          && !(lk.is_integer() && rk.is_integer()) =>
      {
        let arith = match op {
          BinaryOp::BitAnd => ArithOp::And,
          BinaryOp::BitOr => ArithOp::Or,
          BinaryOp::BitXor => ArithOp::Xor,
          BinaryOp::Shl => ArithOp::Shl,
          _ => ArithOp::Shr,
        };
        self.float_bitwise(b, arith, l, Some(r))
      }
      (lk, rk) if lk.is_number() && rk.is_number() => {
        // Of one type, as the checker has made them; or one is any number (`number`),
        // which works as an `f64`. In a body lowered for arguments the checker didn't see
        // (`n - 1`, `n` a `u64`), a constant is made the other side's type, as the checker
        // makes a literal, where it's exactly that.
        let (l, r) = if lk == rk {
          (l, r)
        } else if let Some(c) = Self::constant_as(b, r, lk) {
          (l, b.emit(lk, c))
        } else if let Some(c) = Self::constant_as(b, l, rk) {
          (b.emit(rk, c), r)
        } else if let Some(of) = Self::literal_meets(lk, rk, cmp.is_some()) {
          (
            self.convert_number(b, l, of)?,
            self.convert_number(b, r, of)?,
          )
        } else {
          (
            self.convert_number(b, l, Kind::Number)?,
            self.convert_number(b, r, Kind::Number)?,
          )
        };
        let kind = b.kind(l);
        let arith = match op {
          BinaryOp::Add => Some(ArithOp::Add),
          BinaryOp::Sub => Some(ArithOp::Sub),
          BinaryOp::Mul => Some(ArithOp::Mul),
          BinaryOp::Div => Some(ArithOp::Div),
          BinaryOp::Rem => Some(ArithOp::Rem),
          BinaryOp::BitAnd => Some(ArithOp::And),
          BinaryOp::BitOr => Some(ArithOp::Or),
          BinaryOp::BitXor => Some(ArithOp::Xor),
          _ => None,
        };
        match (arith, cmp) {
          // Their results always fit.
          (Some(a @ (ArithOp::And | ArithOp::Or | ArithOp::Xor)), _) if kind.is_integer() => {
            Ok(b.emit(kind, Op::Arith(a, l, r)))
          }
          (Some(ArithOp::And | ArithOp::Or | ArithOp::Xor), _) => Err(format!(
            "LLVM backend: `{}` needs integers, not {}",
            op, kind
          )),
          (Some(a), _) if kind.is_integer() => self.checked_arith(b, a, l, r),
          (Some(a), _) => Ok(b.emit(kind, Op::Arith(a, l, r))),
          (_, Some(c)) => Ok(b.emit(Kind::Bool, Op::Compare(c, l, r))),
          _ => unreachable!("`&&` and `||` are handled above"),
        }
      }
      // `[1] + [2]`: a new array of both arrays' elements. An empty array (`[]`, whose
      // element kind isn't known) joins with any array, taking its kind.
      (Kind::Array(x), Kind::Array(y)) if matches!(op, BinaryOp::Add) => {
        let kind = match (self.generator.array_elem(x), self.generator.array_elem(y)) {
          // Different kinds of elements: an array of their union (`[1] + ["a"]`).
          (Some(a), Some(c)) if a != c => {
            if a.is_number() && c.is_number() {
              self.joined_numbers.push((a, c));
            }
            let elem = self.generator.join_or_union(a, c);
            Kind::Array(self.generator.intern_array(Some(elem)))
          }
          (None, Some(_)) => b.kind(r),
          _ => b.kind(l),
        };
        // (Elements that go into the new array's as they are needn't be converted first.)
        let elem = self.array_elem(kind)?;
        let goes_in = |v: Var| match (self.array_elem(b.kind(v)), elem) {
          (Ok(Some(own)), Some(elem)) => {
            own == elem || matches!(elem, Kind::Union(_)) && self.fits_in(own, elem)
          }
          _ => true,
        };
        let as_they_are = [l, r].map(goes_in);
        let mut sides = [l, r];
        for (side, as_it_is) in sides.iter_mut().zip(as_they_are) {
          if !as_it_is {
            *side = self.coerce(b, *side, kind)?;
          }
        }
        let [l, r] = sides;
        Ok(b.emit(kind, Op::ArrayJoin(l, r)))
      }
      // `xs == []`: an array whose elements' kind isn't known has none, so it's equal to
      // another exactly when that one is empty too.
      (Kind::Array(x), Kind::Array(y))
        if x != y
          && matches!(cmp, Some(CmpOp::Eq | CmpOp::Ne))
          && (self.generator.array_elem(x).is_none() || self.generator.array_elem(y).is_none()) =>
      {
        let other = if self.generator.array_elem(x).is_none() {
          r
        } else {
          l
        };
        let len = b.emit(Kind::Int, Op::ArrayLen(other));
        let zero = b.emit(Kind::Int, Op::Int(0));
        let empty = b.emit(Kind::Bool, Op::IntEq(len, zero));
        Ok(if matches!(cmp, Some(CmpOp::Ne)) {
          b.emit(Kind::Bool, Op::Not(empty))
        } else {
          empty
        })
      }
      // `==` on arrays or objects whose numbers are of different types (`[f64]` and
      // `[i32]`): both as the kind they meet in.
      (lk @ (Kind::Array(_) | Kind::Object(_)), rk)
        if lk != rk
          && matches!(cmp, Some(CmpOp::Eq | CmpOp::Ne))
          && self.common_kind(lk, rk).is_some() =>
      {
        let kind = self.common_kind(lk, rk).unwrap_or(lk);
        let (l, r) = (self.coerce(b, l, kind)?, self.coerce(b, r, kind)?);
        let eq = b.emit(Kind::Bool, Op::Equal(l, r));
        Ok(if matches!(cmp, Some(CmpOp::Ne)) {
          b.emit(Kind::Bool, Op::Not(eq))
        } else {
          eq
        })
      }
      // Two structs of one name, or two objects or tuples, and fields whose kinds don't meet
      // (a `Set` made from `[]`, whose map's kinds aren't known, and another): field by field,
      // each as `==` takes it, stopping at the first that differs.
      (Kind::Object(x), Kind::Object(y))
        if x != y && matches!(cmp, Some(CmpOp::Eq | CmpOp::Ne)) && {
          let (sx, sy) = (self.generator.shape(x), self.generator.shape(y));
          sx.name == sy.name
            && sx.fields.len() == sy.fields.len()
            && sx
              .fields
              .iter()
              .zip(&sy.fields)
              .all(|((n, _), (m, _))| n == m)
        } =>
      {
        let names: Vec<String> = self
          .generator
          .shape(x)
          .fields
          .iter()
          .map(|(n, _)| n.clone())
          .collect();
        let exit = b.block();
        let equal = b.block_param(exit, Kind::Bool, None);
        for name in names {
          let lf = self.read_field(b, l, &name)?;
          let rf = self.read_field(b, r, &name)?;
          let same = self.binary_vars(b, &BinaryOp::Eq, lf, rf)?;
          let next = b.block();
          let differs = b.emit(Kind::Bool, Op::Bool(false));
          b.branch(same, (next, vec![]), (exit, vec![differs]));
          b.switch_to(next);
        }
        let all = b.emit(Kind::Bool, Op::Bool(true));
        b.jump(exit, vec![all]);
        b.switch_to(exit);
        Ok(if matches!(cmp, Some(CmpOp::Ne)) {
          b.emit(Kind::Bool, Op::Not(equal))
        } else {
          equal
        })
      }
      // Two maps, as maps of both's keys and values (`[:]` and any other). And two arrays, as
      // arrays of both's elements: an enum's against one of its variants' (`[Shape::Dot]`), or
      // two with no kind in common, which are equal when both are empty.
      (lk @ Kind::Map(_), rk @ Kind::Map(_)) | (lk @ Kind::Array(_), rk @ Kind::Array(_))
        if lk != rk && matches!(cmp, Some(CmpOp::Eq | CmpOp::Ne)) =>
      {
        self.widened_compared(b, cmp.unwrap_or(CmpOp::Eq), l, r)
      }
      // `==` on arrays and objects compares what they hold.
      // A channel is equal only to itself.
      (
        lk @ (Kind::Array(_)
        | Kind::Map(_)
        | Kind::Object(_)
        | Kind::Boxed(_)
        | Kind::Channel(_)
        | Kind::Vector(..)
        | Kind::Mask(_)),
        rk,
      ) if lk == rk && matches!(cmp, Some(CmpOp::Eq | CmpOp::Ne)) => {
        let eq = b.emit(Kind::Bool, Op::Equal(l, r));
        Ok(if matches!(cmp, Some(CmpOp::Ne)) {
          b.emit(Kind::Bool, Op::Not(eq))
        } else {
          eq
        })
      }
      (lk @ (Kind::Vector(..) | Kind::Mask(_)), rk) if lk == rk => Self::vector_binary(b, op, l, r)
        .ok_or_else(|| format!("LLVM backend: `{}` does not work on {}", op, lk)),
      (Kind::Vector(num, _), rk)
        if num.is_int() && rk.is_integer() && matches!(op, BinaryOp::Shl | BinaryOp::Shr) =>
      {
        self.vector_shift(b, op, l, r)
      }
      // `"count: " + 3`: the number written as text, as JavaScript writes it.
      (Kind::Str, rk) if rk.is_number() && matches!(op, BinaryOp::Add) => {
        let text = Self::number_text(b, r);
        Ok(b.emit(Kind::Str, Op::Concat(l, text)))
      }
      (lk, Kind::Str) if lk.is_number() && matches!(op, BinaryOp::Add) => {
        let text = Self::number_text(b, l);
        Ok(b.emit(Kind::Str, Op::Concat(text, r)))
      }
      // Values of different kinds are never equal (like JavaScript's `===`, which the
      // JavaScript backend emits).
      (lk, rk) if lk != rk && matches!(cmp, Some(CmpOp::Eq | CmpOp::Ne)) => {
        Ok(b.emit(Kind::Bool, Op::Bool(matches!(cmp, Some(CmpOp::Ne)))))
      }
      (lk, rk) => Err(format!(
        "LLVM backend: `{}` can't combine {} and {}",
        op, lk, rk
      )),
    }
  }

  /// Whether `l <op> r` is a product by a constant and a constant more or less, which can't
  /// overflow as the product didn't: `3 * n + 1`. The most an `i64` holds isn't a multiple of 3,
  /// so `3 * n` is at least 1 below it. LLVM doesn't see that. (Every integer product is checked
  /// before it's worked out, by `checked_arith`.)
  fn stays_by_product(b: &FunctionBuilder, op: ArithOp, l: Var, r: Var) -> bool {
    let constant = |v: Var| match b.defined_by(v) {
      Some(Op::NumConst(tycheck::typed_hir::Num::Int(n))) => Some(*n),
      _ => None,
    };
    let (product, more) = match op {
      ArithOp::Add => match (constant(r), constant(l)) {
        (Some(n), _) => (l, n),
        (_, Some(n)) => (r, n),
        _ => return false,
      },
      ArithOp::Sub => match constant(r) {
        Some(n) => (l, -n),
        _ => return false,
      },
      _ => return false,
    };
    let by = match b.defined_by(product) {
      Some(Op::Arith(ArithOp::Mul, x, y)) => constant(*y).or_else(|| constant(*x)),
      _ => None,
    };
    let (Some(by), Some(all)) = (by, Range::of_kind(b.kind(product))) else {
      return false;
    };
    // How far the last multiple is from either end.
    by != 0 && more <= all.hi % by && -more <= -all.lo % by
  }

  /// `l <op> r` on two integers of one kind: the program stops, saying why, where the
  /// result doesn't fit the type or it divides by zero (as the JavaScript backend's does).
  /// Dividing by a constant can do neither, but for 0, and -1, which the smallest value by
  /// doesn't fit.
  fn checked_arith(
    &mut self,
    b: &mut FunctionBuilder,
    op: ArithOp,
    l: Var,
    r: Var,
  ) -> Result<Var, String> {
    let kind = b.kind(l);
    let by = match b.defined_by(r) {
      Some(Op::NumConst(tycheck::typed_hir::Num::Int(n))) => *n,
      _ => 0,
    };
    let divides = matches!(op, ArithOp::Div | ArithOp::Rem) && by != 0 && by != -1;
    if divides {
      return Ok(b.emit(kind, Op::Arith(op, l, r)));
    }
    if Self::stays_by_product(b, op, l, r) {
      return Ok(b.emit(kind, Op::Arith(op, l, r)));
    }
    let ok = b.emit(Kind::Bool, Op::ArithOk(op, l, r));
    let (fine, stop) = (b.block(), b.block());
    b.branch(ok, (fine, vec![]), (stop, vec![]));
    b.switch_to(stop);
    let message = match (op, kind.num_ty()) {
      (ArithOp::Rem, _) => b.emit(Kind::Str, Op::Str("division by zero".to_string())),
      (ArithOp::Div, _) => {
        // `/` of the smallest value by -1 overflows; any other, a zero.
        let zero = b.emit(kind, Op::NumConst(tycheck::typed_hir::Num::Int(0)));
        let by_zero = b.emit(Kind::Bool, Op::Compare(CmpOp::Eq, r, zero));
        let (zero_bb, over_bb) = (b.block(), b.block());
        b.branch(by_zero, (zero_bb, vec![]), (over_bb, vec![]));
        b.switch_to(zero_bb);
        let message = b.emit(Kind::Str, Op::Str("division by zero".to_string()));
        b.fail(message);
        b.switch_to(over_bb);
        Self::overflow_message(b, kind)
      }
      _ => Self::overflow_message(b, kind),
    };
    b.fail(message);
    b.switch_to(fine);
    Ok(b.emit(kind, Op::Arith(op, l, r)))
  }

  /// A bitwise operator on numbers that aren't both integers, as JavaScript works it out:
  /// each made a 32-bit integer (`r` `None` for `~`), a shift's amount taken modulo 32,
  /// and the result made a number of `l`'s kind again. The checker only lets an integer
  /// reach one (a function's body for numbers of a type not known when it's checked).
  fn float_bitwise(
    &mut self,
    b: &mut FunctionBuilder,
    op: ArithOp,
    l: Var,
    r: Option<Var>,
  ) -> Result<Var, String> {
    use tycheck::typed_hir::{Num, NumTy};
    // An integer with a number of another kind gives a number, as arithmetic on them does.
    let kind = match b.kind(l) {
      k if k.is_integer() => Kind::Number,
      k => k,
    };
    let (wide, narrow) = (Kind::Num(NumTy::I64), Kind::Num(NumTy::I32));
    let to_i32 = |lowerer: &mut Self, b: &mut FunctionBuilder, v: Var| {
      let w = lowerer.convert_number(b, v, wide)?;
      lowerer.convert_number(b, w, narrow)
    };
    let l32 = to_i32(self, b, l)?;
    let r32 = match r {
      Some(r) => to_i32(self, b, r)?,
      None => b.emit(narrow, Op::NumConst(Num::Int(-1))),
    };
    let r32 = if matches!(op, ArithOp::Shl | ArithOp::Shr) {
      let mask = b.emit(narrow, Op::NumConst(Num::Int(31)));
      b.emit(narrow, Op::Arith(ArithOp::And, r32, mask))
    } else {
      r32
    };
    let result = b.emit(narrow, Op::Arith(op, l32, r32));
    self.convert_number(b, result, kind)
  }

  /// `l << r` or `l >> r` on integers: `r`, of any integer kind, is checked to be from 0
  /// to one less than `l`'s width in bits, in its own kind, then made `l`'s kind.
  fn shift(&mut self, b: &mut FunctionBuilder, op: ArithOp, l: Var, r: Var) -> Result<Var, String> {
    let kind = b.kind(l);
    let r = self.shift_amount(b, kind, r)?;
    Ok(b.emit(kind, Op::Arith(op, l, r)))
  }

  /// `r`, what a number of `kind` is shifted by, as a number of that kind: the program stops where it's below 0, or as
  /// many bits as there are or more.
  fn shift_amount(&mut self, b: &mut FunctionBuilder, kind: Kind, r: Var) -> Result<Var, String> {
    use tycheck::typed_hir::Num;
    let amount_kind = b.kind(r);
    let t = kind
      .num_ty()
      .ok_or("LLVM backend: shifting a number without a type")?;
    let amount_t = amount_kind
      .num_ty()
      .ok_or("LLVM backend: shifting by a number without a type")?;
    let (fine, stop) = (b.block(), b.block());
    if amount_t.is_signed() {
      let zero = b.emit(amount_kind, Op::NumConst(Num::Int(0)));
      let not_negative = b.emit(Kind::Bool, Op::Compare(CmpOp::Ge, r, zero));
      let next = b.block();
      b.branch(not_negative, (next, vec![]), (stop, vec![]));
      b.switch_to(next);
    }
    let bits = b.emit(amount_kind, Op::NumConst(Num::Int(t.bits() as i128)));
    let below = b.emit(Kind::Bool, Op::Compare(CmpOp::Lt, r, bits));
    b.branch(below, (fine, vec![]), (stop, vec![]));
    b.switch_to(stop);
    let article = if t.is_signed() { "an" } else { "a" };
    let message = b.emit(
      Kind::Str,
      Op::Str(format!(
        "shift amount is out of range: {} {} shifts by 0 to {}",
        article,
        t.name(),
        t.bits() - 1
      )),
    );
    b.fail(message);
    b.switch_to(fine);
    self.convert_number(b, r, kind)
  }

  /// What stops a program whose integer of kind `kind` overflows.
  fn overflow_message(b: &mut FunctionBuilder, kind: Kind) -> Var {
    let name = kind.num_ty().map(|t| t.name()).unwrap_or("number");
    let article = if name.starts_with('i') { "an" } else { "a" };
    b.emit(
      Kind::Str,
      Op::Str(format!(
        "integer overflow: the result doesn't fit in {} {}",
        article, name
      )),
    )
  }

  /// `v`, a union, as its one member of type `ty` when the checker knows the value has it
  /// (an element of a mixed array whose position fixes its type): the union's other
  /// members can't occur, so the program aborts on them. A union of one struct's layouts
  /// is converted to the type's. A struct or tuple with such a union in it is rebuilt with
  /// that narrowed. Anything else is `v` as it is.
  fn narrow_to_ty(&mut self, b: &mut FunctionBuilder, v: Var, ty: &Ty) -> Result<Var, String> {
    match b.kind(v) {
      Kind::Union(_) => {}
      Kind::Object(_) => {
        return match self.generator.kind_from_ty(ty) {
          Some(kind) => self.narrow_to_kind(b, v, kind),
          None => Ok(v),
        };
      }
      _ => return Ok(v),
    }
    let members = self.generator.members(b.kind(v));
    let test = match ty {
      Ty::Number(t, v) => Some(TypeTest::Number(tycheck::typed_hir::settle(*t, *v))),
      Ty::String(_) => Some(TypeTest::String),
      Ty::Bytes(_) => Some(TypeTest::Bytes),
      Ty::Boolean(_) => Some(TypeTest::Boolean),
      _ => None,
    };
    let fits: Vec<usize> = match test {
      Some(test) => (0..members.len())
        .filter(|i| self.kind_passes(members[*i], &test))
        .collect(),
      // Another type with one kind (a struct, say): the member of that kind.
      None => {
        return match self.generator.kind_from_ty(ty) {
          Some(kind) => self.narrow_to_kind(b, v, kind),
          None => Ok(v),
        };
      }
    };
    let [i] = fits[..] else {
      return Ok(v);
    };
    Ok(self.narrow_to_member(b, v, i))
  }

  /// [`Lowerer::narrow_to_ty`], to a type of kind `kind`.
  fn narrow_to_kind(&mut self, b: &mut FunctionBuilder, v: Var, kind: Kind) -> Result<Var, String> {
    let from = b.kind(v);
    if !self.narrows(from, kind) {
      return Ok(v);
    }
    if let Kind::Object(shape) = from {
      let Kind::Object(want) = kind else {
        return Ok(v);
      };
      let Shape { name, fields } = self.generator.shape(shape);
      let mut vals = Vec::with_capacity(fields.len());
      for ((field, _), (_, want)) in fields.iter().zip(self.generator.shape(want).fields) {
        let f = self.read_field(b, v, field)?;
        vals.push(self.narrow_to_kind(b, f, want)?);
      }
      let shape = self.generator.intern_shape(Shape {
        name,
        fields: fields
          .into_iter()
          .zip(&vals)
          .map(|((field, _), f)| (field, b.kind(*f)))
          .collect(),
      });
      return Ok(b.emit(
        Kind::Object(shape),
        Op::MakeObject {
          shape,
          fields: vals,
        },
      ));
    }
    // Every member is that struct, some with narrower fields (an `Option` field known to be
    // `Some`, from one branch): any can occur, and is converted.
    if self.widens_to(from, kind) {
      return self.coerce(b, v, kind);
    }
    let members = self.generator.members(from);
    if let Some(i) = members.iter().position(|m| *m == kind) {
      return Ok(self.narrow_to_member(b, v, i));
    }
    // No member is just that: the only one that may hold it, with what's in it narrowed.
    let fits: Vec<usize> = (0..members.len())
      .filter(|i| self.may_be(members[*i], kind))
      .collect();
    let [i] = fits[..] else {
      return Ok(v);
    };
    let member = self.narrow_to_member(b, v, i);
    self.narrow_to_kind(b, member, kind)
  }

  /// Whether a value of kind `from`, known to be of kind `to`, has a union to narrow: it's
  /// one, or a struct with one in it.
  fn narrows(&self, from: Kind, to: Kind) -> bool {
    match (from, to) {
      (Kind::Union(_), Kind::Union(_)) => false,
      (Kind::Union(_), _) => true,
      (Kind::Object(x), Kind::Object(y)) if x != y && self.may_be(from, to) => {
        let (x, y) = (self.generator.shape(x), self.generator.shape(y));
        let mut fields = x.fields.iter().zip(&y.fields);
        fields.any(|((_, f), (_, t))| self.narrows(*f, *t))
      }
      _ => false,
    }
  }

  /// Whether some value of kind `from` may be one of kind `to`: one goes into the other, or
  /// a union in `from` has a member that's what `to` has there.
  fn may_be(&self, from: Kind, to: Kind) -> bool {
    match (from, to) {
      _ if from == to => true,
      (_, Kind::Union(_)) => {
        let members = self.generator.members(to);
        members.into_iter().all(|t| self.may_be(from, t)) || self.goes_in(from, to)
      }
      (Kind::Union(_), _) => {
        let members = self.generator.members(from);
        members.into_iter().any(|m| self.may_be(m, to))
      }
      (Kind::Array(x), Kind::Array(y)) => {
        match (self.generator.array_elem(x), self.generator.array_elem(y)) {
          (Some(x), Some(y)) => self.may_be(x, y),
          // `[]`, which any array may be.
          _ => true,
        }
      }
      (Kind::Object(x), Kind::Object(y)) => {
        let (x, y) = (self.generator.shape(x), self.generator.shape(y));
        x.name == y.name
          && x.fields.len() == y.fields.len()
          && x
            .fields
            .iter()
            .zip(&y.fields)
            .all(|((n, f), (m, t))| n == m && self.may_be(*f, *t))
      }
      (Kind::Task(x), Kind::Task(y)) => {
        self.may_be(self.generator.task_result(x), self.generator.task_result(y))
      }
      (Kind::Map(_), Kind::Map(_)) => {
        match (self.generator.map_parts(from), self.generator.map_parts(to)) {
          (Some((k, v)), Some((wk, wv))) => self.may_be(k, wk) && self.may_be(v, wv),
          _ => true,
        }
      }
      // A box as what it holds. (`to` gets smaller each time, so this ends.)
      (Kind::Boxed(id), Kind::Object(_)) => self.may_be(self.generator.box_inner(id), to),
      _ => self.goes_in(from, to),
    }
  }

  /// Union `v` as its member `i`, aborting if it holds another.
  fn narrow_to_member(&mut self, b: &mut FunctionBuilder, v: Var, i: usize) -> Var {
    let members = self.generator.members(b.kind(v));
    let tag = b.emit(Kind::Int, Op::UnionTag(v));
    let index = b.emit(Kind::Int, Op::Int(i as i64));
    let is_it = b.emit(Kind::Bool, Op::IntEq(tag, index));
    let (it, other) = (b.block(), b.block());
    b.branch(is_it, (it, vec![]), (other, vec![]));
    b.switch_to(other);
    b.terminate(super::Terminator::Abort);
    b.switch_to(it);
    b.emit(members[i], Op::UnionMember(v, i))
  }

  /// Whether a value of `kind` passes type test `test`.
  fn kind_passes(&self, kind: Kind, test: &TypeTest) -> bool {
    let tycheck = self.generator.tycheck();
    // A box is tested as the struct it holds.
    let kind = self.generator.seen_through(kind);
    // The type key trait impls are registered under, and an object's own field names.
    let (key, fields): (Option<String>, Vec<String>) = match kind {
      Kind::Number | Kind::Num(_) => (Some("number".to_string()), Vec::new()),
      Kind::Str => (Some("string".to_string()), Vec::new()),
      Kind::Bytes => (Some("bytes".to_string()), Vec::new()),
      Kind::Bool => (Some("boolean".to_string()), Vec::new()),
      Kind::Map(_) => (Some(MAP_IMPLS.to_string()), Vec::new()),
      Kind::Channel(_) => (Some(hir::CHANNEL.to_string()), Vec::new()),
      Kind::Vector(num, count) => (Some(vector_item((num, count))), Vec::new()),
      Kind::Mask(count) => (Some(mask_item(count)), Vec::new()),
      Kind::Object(shape) => {
        let shape = self.generator.shape(shape);
        (
          shape.name,
          shape.fields.into_iter().map(|(n, _)| n).collect(),
        )
      }
      _ => (None, Vec::new()),
    };
    // (A vector is a struct to a program.)
    let is_struct = matches!(kind, Kind::Object(_) | Kind::Vector(..) | Kind::Mask(_));
    match test {
      TypeTest::Number(tycheck::typed_hir::NumTy::Any) => kind.is_number(),
      TypeTest::Number(t) => kind == Kind::number(*t),
      TypeTest::String => kind == Kind::Str,
      TypeTest::Bytes => kind == Kind::Bytes,
      TypeTest::Boolean => kind == Kind::Bool,
      TypeTest::Array => matches!(kind, Kind::Array(_)),
      TypeTest::Map => matches!(kind, Kind::Map(_)),
      // (No native value is the browser's.)
      TypeTest::Host(_) => false,
      TypeTest::Object => is_struct,
      TypeTest::Struct(name) => is_struct && key.as_deref() == Some(name),
      TypeTest::Trait(name) => match (&key, kind) {
        // A struct (or primitive) implements it through an impl; a plain object by having
        // the trait's methods as fields.
        (Some(key), _) => tycheck.has_impl(name, key),
        (None, Kind::Object(_)) => tycheck
          .trait_methods_by_name()
          .into_iter()
          .find(|(t, _)| t == name)
          .is_some_and(|(_, methods)| methods.iter().all(|m| fields.contains(m))),
        _ => false,
      },
    }
  }

  /// `if condition { then_branch } else { else_branch }`, deciding at runtime.
  fn conditional(
    &mut self,
    b: &mut FunctionBuilder,
    condition: &TypedDatabaseIdx,
    then_branch: &TypedDatabaseIdx,
    else_branch: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    let cond = self.expect_bool(b, condition, scope)?;
    let then_bb = b.block();
    let else_bb = b.block();
    let join = b.block();
    b.branch(cond, (then_bb, vec![]), (else_bb, vec![]));

    b.switch_to(then_bb);
    let then_v = self.expr(b, then_branch, scope)?;
    let then_end = b.current();
    b.switch_to(else_bb);
    let else_v = self.expr(b, else_branch, scope)?;
    let else_end = b.current();

    // A branch that `break`s never gets here: the other's value is the `if`'s, and the
    // join isn't needed.
    let arriving = self.arriving(b, vec![(then_end, then_v), (else_end, else_v)]);
    if arriving.len() < 2 {
      b.switch_to(join);
      b.terminate(super::Terminator::Abort);
      return Ok(match arriving[..] {
        [(end, v)] => {
          b.switch_to(end);
          v
        }
        _ => self.never_value(b),
      });
    }
    let meets = self.arms_meet(b, &[(*then_branch, then_v), (*else_branch, else_v)]);
    let then_v = self.literal_at(b, then_end, then_v, meets[0]);
    let else_v = self.literal_at(b, else_end, else_v, meets[1]);
    let kind = self.join_or_union_branches(b, then_v, else_v);
    let result = b.block_param(join, kind, None);
    // Each side becomes the joined kind (a union, if they differ).
    for (end, v) in [(then_end, then_v), (else_end, else_v)] {
      b.switch_to(end);
      let v = self.coerce(b, v, kind)?;
      b.jump(join, vec![v]);
    }
    b.switch_to(join);
    Ok(result)
  }

  /// The variables `condition` tests with `is`, through `!`, `&&` and `||`.
  fn tested_variables(&self, condition: &TypedDatabaseIdx, out: &mut Vec<TypedDatabaseIdx>) {
    let tycheck = self.generator.tycheck();
    match tycheck.ty_db.expr(condition) {
      TypedExpr::Is { subject, .. } => {
        if matches!(
          tycheck.ty_db.expr(subject),
          TypedExpr::VariableRef { .. } | TypedExpr::FunctionParameter { .. }
        ) {
          out.push(*subject);
        }
      }
      TypedExpr::Unary {
        op: UnaryOp::Not,
        expr,
        ..
      } => self.tested_variables(expr, out),
      TypedExpr::Binary {
        op: BinaryOp::And | BinaryOp::Or,
        lhs,
        rhs,
        ..
      } => {
        self.tested_variables(lhs, out);
        self.tested_variables(rhs, out);
      }
      _ => {}
    }
  }

  /// Run `k` once per combination of members of the union-kinded variables `condition`
  /// tests, with each variable bound to its member: under those bindings every test in
  /// it is known (`static_truth`).
  fn with_tested_members(
    &mut self,
    b: &mut FunctionBuilder,
    condition: &TypedDatabaseIdx,
    scope: &Scope,
    k: &mut dyn FnMut(&mut Self, &mut FunctionBuilder, &Scope) -> Result<Var, String>,
  ) -> Result<Var, String> {
    let tycheck = self.generator.tycheck();
    let mut tested = Vec::new();
    self.tested_variables(condition, &mut tested);
    for subject in tested {
      let name = match tycheck.ty_db.expr(&subject) {
        TypedExpr::VariableRef { var, .. } => var.clone(),
        TypedExpr::FunctionParameter { name, .. } => name.clone(),
        _ => continue,
      };
      let v = self.expr(b, &subject, scope)?;
      if let Kind::Union(_) = b.kind(v) {
        return self.switch_on_union(b, v, |lowerer, b, member, _| {
          let mut scope = scope.clone();
          b.bind(&mut scope, &name, member);
          lowerer.with_tested_members(b, condition, &scope, k)
        });
      }
    }
    k(self, b, scope)
  }

  /// `condition`'s value when the kinds in `scope` decide it: type tests on variables,
  /// combined with `!`, `&&` and `||` (all free of side effects).
  fn static_truth(
    &self,
    b: &FunctionBuilder,
    condition: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Option<bool> {
    let tycheck = self.generator.tycheck();
    match tycheck.ty_db.expr(condition) {
      TypedExpr::Is { subject, tests, .. } => {
        let name = match tycheck.ty_db.expr(subject) {
          TypedExpr::VariableRef { var, .. } => var,
          TypedExpr::FunctionParameter { name, .. } => name,
          _ => return None,
        };
        let kind = b.kind(*scope.get(name)?);
        (!matches!(kind, Kind::Union(_))).then(|| tests.iter().any(|t| self.kind_passes(kind, t)))
      }
      TypedExpr::Boolean { val } => *val,
      TypedExpr::Unary {
        op: UnaryOp::Not,
        expr,
        ..
      } => self.static_truth(b, expr, scope).map(|t| !t),
      TypedExpr::Binary {
        op: op @ (BinaryOp::And | BinaryOp::Or),
        lhs,
        rhs,
        ..
      } => {
        let is_and = matches!(op, BinaryOp::And);
        match self.static_truth(b, lhs, scope) {
          // The left side decides it: false for `&&`, true for `||`.
          Some(l) if l != is_and => Some(l),
          Some(_) => self.static_truth(b, rhs, scope),
          None => match self.static_truth(b, rhs, scope) {
            // `x && false`, `x || true`: decided, and `x` has no side effects only if
            // it's itself a test; otherwise leave it to runtime.
            Some(r) if r != is_and && self.is_test(lhs) => Some(r),
            _ => None,
          },
        }
      }
      _ => None,
    }
  }

  /// Whether `expr` is built only from type tests (so dropping it loses nothing).
  fn is_test(&self, expr: &TypedDatabaseIdx) -> bool {
    match self.generator.tycheck().ty_db.expr(expr) {
      TypedExpr::Is { subject, .. } => matches!(
        self.generator.tycheck().ty_db.expr(subject),
        TypedExpr::VariableRef { .. } | TypedExpr::FunctionParameter { .. }
      ),
      TypedExpr::Unary {
        op: UnaryOp::Not,
        expr,
        ..
      } => self.is_test(expr),
      TypedExpr::Binary {
        op: BinaryOp::And | BinaryOp::Or,
        lhs,
        rhs,
        ..
      } => self.is_test(lhs) && self.is_test(rhs),
      _ => false,
    }
  }

  /// `print(v)`, switching on a union's members. Produces 0, as `print` does.
  fn print(&mut self, b: &mut FunctionBuilder, v: Var) -> Result<Var, String> {
    self.print_to(b, v, None)
  }

  /// `print`, or with `to`, `os`'s write of `v` to a file descriptor, with a newline or
  /// without (`Op::Write`'s `fd` and `line`).
  fn print_to(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    to: Option<(Var, Var)>,
  ) -> Result<Var, String> {
    let op = |value| match to {
      Some((fd, line)) => Op::Write { value, fd, line },
      None => Op::Print(value),
    };
    match b.kind(v) {
      Kind::Union(_) => self.switch_on_union(b, v, |lowerer, b, member, _| {
        lowerer.print_to(b, member, to)
      }),
      Kind::Number | Kind::Bool | Kind::Str => {
        b.emit_void(op(v));
        Ok(b.emit(Kind::Number, Op::Number(0.0)))
      }
      // A smaller float as an `f64` holds it; an integer, written in full.
      Kind::Num(t) if t.is_float() => {
        let n = self.convert_number(b, v, Kind::Number)?;
        self.print_to(b, n, to)
      }
      // `print` of an integer whose value isn't known: written out as it's printed.
      Kind::Num(_) if to.is_none() && !matches!(b.defined_by(v), Some(Op::NumConst(_))) => {
        b.emit_void(Op::Print(v));
        Ok(b.emit(Kind::Number, Op::Number(0.0)))
      }
      // Otherwise as its text (a known one's, worked out while compiling).
      Kind::Num(_) => {
        let text = Self::number_text(b, v);
        b.emit_void(op(text));
        Ok(b.emit(Kind::Number, Op::Number(0.0)))
      }
      // Anything else, as it's written in a program.
      _ => {
        let text = self.written(b, v)?;
        b.emit_void(op(text));
        Ok(b.emit(Kind::Number, Op::Number(0.0)))
      }
    }
  }

  /// `obj.field`, switching on a union's members.
  fn read_field(&mut self, b: &mut FunctionBuilder, obj: Var, field: &str) -> Result<Var, String> {
    // An element of `[]`, say: the program has stopped already.
    if self.nevers.contains(&obj) {
      return Ok(obj);
    }
    if let Kind::Boxed(id) = b.kind(obj) {
      let inner = b.emit(self.generator.box_inner(id), Op::Unbox(obj));
      return self.read_field(b, inner, field);
    }
    if let Kind::Union(_) = b.kind(obj) {
      return self.switch_on_union(b, obj, |lowerer, b, member, _| {
        lowerer.read_field(b, member, field)
      });
    }
    let (index, kind) = self.field(b.kind(obj), field)?;
    Ok(b.emit(kind, Op::Field(obj, index)))
  }

  /// `<op> inner` on a lowered operand, switching on a union's members.
  fn unary_var(
    &mut self,
    b: &mut FunctionBuilder,
    op: &UnaryOp,
    inner: Var,
  ) -> Result<Var, String> {
    match (op, b.kind(inner)) {
      (_, Kind::Union(_)) => self.switch_on_union(b, inner, |lowerer, b, member, _| {
        lowerer.unary_var(b, op, member)
      }),
      (UnaryOp::Neg, kind) if self.own_operator(Some(NEGATE), kind).is_some() => {
        let (method, def) = self.own_operator(Some(NEGATE), kind).expect("it has one");
        self.call_trait_method(b, method, &def, vec![inner], &Ty::Generic)
      }
      // `-n` on an integer is `0 - n`, checked as that is (`-(-128i8)` doesn't fit).
      (UnaryOp::Neg, kind) if kind.is_integer() => {
        let zero = b.emit(kind, Op::NumConst(tycheck::typed_hir::Num::Int(0)));
        self.checked_arith(b, ArithOp::Sub, zero, inner)
      }
      (UnaryOp::Neg, kind) if kind.is_number() => Ok(b.emit(kind, Op::Neg(inner))),
      (UnaryOp::Neg, kind @ Kind::Vector(num, _)) => match num.is_float() {
        true => Ok(b.emit(kind, Op::Vector(super::VectorOp::Neg, vec![inner]))),
        false => {
          let zero = Self::vector_of_one(b, kind, 0);
          Ok(Self::vector_checked(b, ArithOp::Sub, zero, inner))
        }
      },
      (UnaryOp::BitNot, kind @ Kind::Mask(_)) => {
        Ok(b.emit(kind, Op::Vector(super::VectorOp::Not, vec![inner])))
      }
      (UnaryOp::BitNot, kind @ Kind::Vector(num, _)) if num.is_int() => {
        let ones = Self::vector_of_one(b, kind, -1);
        let flipped = super::VectorOp::Arith(ArithOp::Xor);
        Ok(b.emit(kind, Op::Vector(flipped, vec![inner, ones])))
      }
      // `~n` is `n ^ -1`: every bit flipped.
      (UnaryOp::BitNot, kind) if kind.is_integer() => {
        let ones = b.emit(kind, Op::NumConst(tycheck::typed_hir::Num::Int(-1)));
        Ok(b.emit(kind, Op::Arith(ArithOp::Xor, inner, ones)))
      }
      (UnaryOp::BitNot, kind) if kind.is_number() => {
        self.float_bitwise(b, ArithOp::Xor, inner, None)
      }
      (UnaryOp::Not, Kind::Bool) => Ok(b.emit(Kind::Bool, Op::Not(inner))),
      // `!n` on a number is true exactly when `n` is zero.
      (UnaryOp::Not, kind) if kind.is_number() => {
        let zero = b.emit(kind, Self::number_op(kind, tycheck::typed_hir::Num::Int(0)));
        Ok(b.emit(Kind::Bool, Op::Compare(CmpOp::Eq, inner, zero)))
      }
      (op, kind) => Err(format!("LLVM backend: `{:?}` doesn't work on {}", op, kind)),
    }
  }

  fn expect_bool(
    &mut self,
    b: &mut FunctionBuilder,
    idx: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    let v = self.expr(b, idx, scope)?;
    // One that never arrives (`known || fail(...)?`): nothing runs with what stands in for it.
    if self.nevers.contains(&v) {
      return Ok(b.emit(Kind::Bool, Op::Bool(false)));
    }
    match b.kind(v) {
      Kind::Bool => Ok(v),
      other => Err(format!(
        "LLVM backend: this position expects a boolean, but {} was produced",
        other
      )),
    }
  }

  fn call(
    &mut self,
    b: &mut FunctionBuilder,
    def: &TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Var, String> {
    if let Some(v) = self.vector_of_literal(b, def, args, scope)? {
      return Ok(v);
    }
    if let Some(v) = self.vector_call(b, def, args, ty, scope)? {
      return Ok(v);
    }
    let tycheck = self.generator.tycheck();
    let externals = self.generator.external_functions();
    let callee = tycheck.ty_db.expr(def);

    // A trait's method, whatever else has its name here.
    if let (true, TypedExpr::FunctionDef(fd)) = (tycheck.is_method(def), callee) {
      let mut arg_vars = Vec::with_capacity(args.len());
      for a in args {
        arg_vars.push(self.expr(b, a, scope)?);
      }
      let method = fd.name.as_deref().unwrap_or_default();
      return self.call_trait_method(b, method, def, arg_vars, ty);
    }

    // A built-in by name; or one of the linked `file` module's functions, which are.
    let (builtin, from_file) = match callee {
      TypedExpr::VariableRef { var, .. } => match file_builtin(var) {
        Some(name) => (Some(name), true),
        None => (Some(var.as_str()), false),
      },
      TypedExpr::FunctionDef(FunctionDef { name: Some(n), .. }) => {
        (file_builtin(n), file_builtin(n).is_some())
      }
      _ => (None, false),
    };
    if let Some(var) = builtin {
      let is_external = from_file || externals.contains_key(var);
      let vector = vector_leaf(var).filter(|_| is_external);
      if let Some((of, op)) = vector {
        return self.vector_leaf(b, of, op, args, scope);
      }
      match (var, args) {
        ("print", [arg]) if is_external => {
          let v = self.expr(b, arg, scope)?;
          return self.print(b, v);
        }
        (tycheck::asserts::WRITTEN, [arg]) if is_external => {
          let v = self.expr(b, arg, scope)?;
          if self.nevers.contains(&v) {
            return Ok(v);
          }
          return self.written(b, v);
        }
        (tycheck::BENCH_HIDDEN, [arg]) if is_external => {
          let v = self.expr(b, arg, scope)?;
          if self.nevers.contains(&v) {
            return Ok(v);
          }
          // (One variant of an enum is given as any of them.)
          let wanted = self.generator.kind_from_ty(ty);
          let v = match wanted.filter(|k| *k != b.kind(v) && self.can_coerce(b.kind(v), *k)) {
            Some(kind) => self.coerce(b, v, kind)?,
            None => v,
          };
          let kind = b.kind(v);
          return Ok(b.emit(kind, Op::Hidden(v)));
        }
        // `log`'s leaves: a line on stderr, as `os`'s `eprint` writes one, and a variable of the
        // environment, as `os`'s `env` reads it.
        ("__log_write", [line]) if is_external => {
          let v = self.expect_kind(b, line, scope, Kind::Str)?;
          let fd = b.emit(Kind::Number, Op::Number(2.0));
          let newline = b.emit(Kind::Bool, Op::Bool(true));
          return self.print_to(b, v, Some((fd, newline)));
        }
        ("__log_env", [name]) if is_external => {
          let name = self.expect_kind(b, name, scope, Kind::Str)?;
          return Ok(b.emit(
            Kind::Str,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::EnvGet,
              args: vec![name],
            },
          ));
        }
        // `json`'s writer of any value, as `__written` is `print`'s.
        ("__json_text", [arg]) if is_external => {
          let v = self.expr(b, arg, scope)?;
          if self.nevers.contains(&v) {
            return Ok(v);
          }
          return self.json_written(b, v);
        }
        (tycheck::asserts::STOP, [arg]) if is_external => {
          let message = self.expect_kind(b, arg, scope, Kind::Str)?;
          // (Without a place: an `assert`'s message has its own, and the standard
          // library's `__stop`s name the function the program called.)
          b.terminate(super::Terminator::Fail(message, None));
          return Ok(self.never_value(b));
        }
        // `os`'s stdout and stderr: what `print` writes, to either, with a newline or without.
        ("__os_write", [x, fd, line]) if is_external => {
          let v = self.expr(b, x, scope)?;
          if self.nevers.contains(&v) {
            return Ok(v);
          }
          let fd = self.expect_kind(b, fd, scope, Kind::Number)?;
          let line = self.expect_kind(b, line, scope, Kind::Bool)?;
          return self.print_to(b, v, Some((fd, line)));
        }
        // `os`'s `exit`, which has checked the status.
        ("__os_exit", [status]) if is_external => {
          let status = self.expect_kind(b, status, scope, Kind::Number)?;
          b.terminate(super::Terminator::Exit(status));
          return Ok(self.never_value(b));
        }
        ("__os_arg_count", []) if is_external => {
          return Ok(b.emit(
            Kind::Number,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::ArgCount,
              args: vec![],
            },
          ));
        }
        // Bytes to stdout or stderr, as they are.
        ("__os_write_bytes", [fd, data]) if is_external => {
          let fd = self.expect_kind(b, fd, scope, Kind::Number)?;
          let data = self.expect_kind(b, data, scope, Kind::Bytes)?;
          return Ok(b.emit(
            Kind::Number,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::WriteBytes,
              args: vec![fd, data],
            },
          ));
        }
        ("__os_pid", []) if is_external => {
          return Ok(b.emit(
            Kind::Number,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::Pid,
              args: vec![],
            },
          ));
        }
        ("__os_cwd", []) if is_external => {
          return Ok(b.emit(
            Kind::Str,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::Cwd,
              args: vec![],
            },
          ));
        }
        ("__time_monotonic", []) if is_external => {
          return Ok(b.emit(
            Kind::Number,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::Monotonic,
              args: vec![],
            },
          ));
        }
        ("__random_u32", []) if is_external => {
          return Ok(b.emit(
            Kind::Number,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::RandomU32,
              args: vec![],
            },
          ));
        }
        ("__time_now", []) if is_external => {
          return Ok(b.emit(
            Kind::Number,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::Now,
              args: vec![],
            },
          ));
        }
        // The `json`, `os` and `term` modules' leaves: string helpers beside the string methods.
        (leaf, [x])
          if is_external && crate::llvm::string_methods::StrMethod::leaf(leaf).is_some() =>
        {
          let m = crate::llvm::string_methods::StrMethod::leaf(leaf)
            .unwrap_or(crate::llvm::string_methods::StrMethod::Length);
          use crate::llvm::string_methods::StrMethod::*;
          let (takes, gives) = match m {
            FromCode | Arg | SysInfo => (Kind::Number, Kind::Str),
            EnvHas => (Kind::Str, Kind::Bool),
            IsTty => (Kind::Number, Kind::Bool),
            EnvGet | JsonQuote => (Kind::Str, Kind::Str),
            RandomBytes => (Kind::Number, Kind::Bytes),
            LocalOffset | Term => (Kind::Number, Kind::Number),
            _ => (Kind::Str, Kind::Number),
          };
          let x = self.expect_kind(b, x, scope, takes)?;
          return Ok(b.emit(
            gives,
            Op::StrMethod {
              method: m,
              args: vec![x],
            },
          ));
        }
        // The prelude's `to_bits` and `from_bits`.
        (
          leaf @ ("__f64_bits" | "__f32_bits" | "__f64_of_bits" | "__f32_of_bits" | "__f16_bits"
          | "__bf16_bits" | "__f16_of_bits" | "__bf16_of_bits"),
          [x],
        ) if is_external => {
          use tycheck::typed_hir::NumTy;
          let (from, to) = match leaf {
            "__f64_bits" => (NumTy::F64, NumTy::U64),
            "__f32_bits" => (NumTy::F32, NumTy::U32),
            "__f64_of_bits" => (NumTy::U64, NumTy::F64),
            "__f32_of_bits" => (NumTy::U32, NumTy::F32),
            "__f16_bits" => (NumTy::F16, NumTy::U16),
            "__bf16_bits" => (NumTy::BF16, NumTy::U16),
            "__f16_of_bits" => (NumTy::U16, NumTy::F16),
            _ => (NumTy::U16, NumTy::BF16),
          };
          let x = self.expect_kind(b, x, scope, Kind::number(from))?;
          return Ok(b.emit(Kind::number(to), Op::BitCast(x)));
        }
        // The `json` module's `__scaled`. (An `i64`'s bits go as an `f64`'s, as `StrMethod`s only
        // take those.)
        ("__scaled", [n, by]) if is_external => {
          use tycheck::typed_hir::NumTy;
          let n = self.expect_kind(b, n, scope, Kind::number(NumTy::I64))?;
          let n = b.emit(Kind::Number, Op::BitCast(n));
          let by = self.expect_kind(b, by, scope, Kind::Number)?;
          return Ok(b.emit(
            Kind::Number,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::Scaled,
              args: vec![n, by],
            },
          ));
        }
        // What another project builds to, which only the checker is kept from knowing.
        ("__artifact", [data]) if is_external => {
          return self.expect_kind(b, data, scope, Kind::Bytes)
        }
        // The prelude's `to_fixed`, written with `printf`.
        ("__fixed", [x, places]) if is_external => {
          let x = self.expect_kind(b, x, scope, Kind::Number)?;
          let places = self.expect_kind(b, places, scope, Kind::Number)?;
          return Ok(b.emit(
            Kind::Str,
            Op::StrMethod {
              method: crate::llvm::string_methods::StrMethod::Fixed,
              args: vec![x, places],
            },
          ));
        }
        // `y`, or `exp` of it, as the type of float that `x` is.
        (leaf @ ("__own" | "__own_exp"), [x, y]) if is_external => {
          use tycheck::typed_hir::NumTy;
          let x = self.expr(b, x, scope)?;
          let own = match b.kind(x).num_ty() {
            Some(t @ (NumTy::F32 | NumTy::F16 | NumTy::BF16)) => Kind::number(t),
            _ => Kind::Number,
          };
          let mut y = self.expect_kind(b, y, scope, Kind::Number)?;
          if leaf == "__own_exp" {
            let exp = match own.num_ty() {
              Some(NumTy::F32) => crate::llvm::exp::NAME,
              _ => "llvm.exp.f64",
            };
            y = b.emit(Kind::Number, Op::NumberIntrinsic(exp, vec![y]));
          }
          return self.convert_number(b, y, own);
        }
        // The `math` module's leaves: LLVM's intrinsics, which become the C library's
        // functions or single instructions.
        (leaf, args)
          if is_external && math_intrinsic(leaf).is_some_and(|(_, n)| n == args.len()) =>
        {
          let name = math_intrinsic(leaf)
            .map(|(name, _)| name)
            .unwrap_or_default();
          let mut xs = Vec::with_capacity(args.len());
          for a in args {
            xs.push(self.expect_kind(b, a, scope, Kind::Number)?);
          }
          return Ok(b.emit(Kind::Number, Op::NumberIntrinsic(name, xs)));
        }
        // `time`'s `within`, on a task, and `os`'s `until_signal`, which is a `within` with no
        // time and minus the signals' mask in its place. (In a blocking version what it's given
        // is a value already: it ends at once.)
        ("__time_within" | "__task_stop" | "__os_until_signal", [ms, task]) if is_external => {
          let ms = self.expect_kind(b, ms, scope, Kind::Number)?;
          let task = self.expr(b, task, scope)?;
          let kind = match self.generator.kind_from_ty(ty) {
            Some(kind @ Kind::Task(_)) => kind,
            _ => return Err("LLVM backend: `within` gives a task with no layout".to_string()),
          };
          if matches!(b.kind(task), Kind::Task(_)) {
            return Ok(b.emit(kind, Op::Within { ms, task }));
          }
          let now = b.emit(Kind::Number, Op::Number(0.0));
          return Ok(b.emit(kind, Op::Net(NetOp::Sleep, vec![now])));
        }
        // `task`'s `channel`: a new channel.
        ("__file_blocking", []) if is_external => {
          return Ok(b.emit(Kind::Bool, Op::Bool(self.blocking)))
        }
        ("__task_channel", []) if is_external => return self.make_channel(b, ty),
        // A channel of a group's errors, of the type `body`'s first parameter says.
        ("__task_errors", [body]) if is_external => {
          let body = self.expr(b, body, scope)?;
          return self.make_errors_channel(b, body);
        }
        // `thread`'s: a function run on a thread, and whether its task's been cancelled.
        (run @ ("__thread_run" | "__thread_run_apart"), [work]) if is_external => {
          let apart = run == "__thread_run_apart";
          let work = self.expr(b, work, scope)?;
          return self.start_thread(b, work, apart);
        }
        ("__thread_processors", []) if is_external => {
          return Ok(b.emit(
            Kind::Number,
            Op::Thread(super::ThreadOp::Processors, vec![]),
          ));
        }
        ("__thread_stop_requested", [id]) if is_external => {
          let id = self.expect_kind(b, id, scope, Kind::Number)?;
          return Ok(b.emit(Kind::Bool, Op::Thread(super::ThreadOp::Stopping, vec![id])));
        }
        // `task`'s `race`, on an array of tasks. (In a blocking version they're values
        // already: the first wins.)
        ("__task_race", [tasks]) if is_external => {
          let tasks = self.expr(b, tasks, scope)?;
          let kind = match self.generator.kind_from_ty(ty) {
            Some(kind @ Kind::Task(_)) => kind,
            _ => return Err("LLVM backend: `race` gives a task with no layout".to_string()),
          };
          return self.race(b, tasks, kind);
        }
        // The `net` module's leaves: the socket runtime's (`llvm::net`). Most give a task,
        // which a blocking version awaits like any other, running the scheduler.
        (leaf, args)
          if is_external && NetOp::leaf(leaf).is_some_and(|op| op.params().len() == args.len()) =>
        {
          let op = NetOp::leaf(leaf).unwrap_or(NetOp::Close);
          let mut xs = Vec::with_capacity(args.len());
          for (a, k) in args.iter().zip(op.params()) {
            xs.push(self.expect_kind(b, a, scope, *k)?);
          }
          let kind = match op {
            op if op.gives_number() => Kind::Number,
            op if op.gives_text() => Kind::Str,
            _ => match self.generator.kind_from_ty(ty) {
              Some(task @ Kind::Task(_)) => task,
              _ => {
                return Err(format!(
                  "LLVM backend: `{}` gives a {}, which isn't a task with a layout",
                  leaf,
                  ty.written()
                ))
              }
            },
          };
          return Ok(b.emit(kind, Op::Net(op, xs)));
        }
        // The `sqlite` module's leaves: calls of its C runtime (`llvm::sqlite`).
        (leaf, args)
          if is_external
            && SqliteOp::leaf(leaf).is_some_and(|op| op.params().len() == args.len()) =>
        {
          let op = SqliteOp::leaf(leaf).unwrap_or(SqliteOp::Close);
          let mut xs = Vec::with_capacity(args.len());
          for (a, k) in args.iter().zip(op.params()) {
            xs.push(self.expect_kind(b, a, scope, *k)?);
          }
          return Ok(b.emit(op.gives(), Op::Sqlite(op, xs)));
        }
        // The `window` module's leaves: calls of its C runtime (`llvm::window`).
        (leaf, args)
          if is_external
            && WindowOp::leaf(leaf).is_some_and(|op| op.params().len() == args.len()) =>
        {
          let op = WindowOp::leaf(leaf).unwrap_or(WindowOp::Why);
          let mut xs = Vec::with_capacity(args.len());
          for (a, k) in args.iter().zip(op.params()) {
            xs.push(self.expect_kind(b, a, scope, *k)?);
          }
          return Ok(b.emit(op.gives(), Op::Window(op, xs)));
        }
        // The `audio` module's leaves: calls of its C runtime (`llvm::audio`).
        (leaf, args)
          if is_external
            && AudioOp::leaf(leaf).is_some_and(|op| op.params().len() == args.len()) =>
        {
          let op = AudioOp::leaf(leaf).unwrap_or(AudioOp::Why);
          let mut xs = Vec::with_capacity(args.len());
          for (a, k) in args.iter().zip(op.params()) {
            xs.push(self.expect_kind(b, a, scope, *k)?);
          }
          return Ok(b.emit(op.gives(), Op::Audio(op, xs)));
        }
        // The `compress` module's leaves: calls of its C runtime (`llvm::compress`).
        (leaf, args)
          if is_external
            && CompressOp::leaf(leaf).is_some_and(|op| op.params().len() == args.len()) =>
        {
          let op = CompressOp::leaf(leaf).unwrap_or(CompressOp::Failure);
          let mut xs = Vec::with_capacity(args.len());
          for (a, k) in args.iter().zip(op.params()) {
            xs.push(self.expect_kind(b, a, scope, *k)?);
          }
          return Ok(b.emit(op.gives(), Op::Compress(op, xs)));
        }
        // The `big` module's leaves: calls of its C runtime (`llvm::big`).
        (leaf, args)
          if is_external && BigOp::leaf(leaf).is_some_and(|op| op.params().len() == args.len()) =>
        {
          let op = BigOp::leaf(leaf).unwrap_or(BigOp::Of);
          let mut xs = Vec::with_capacity(args.len());
          for (a, k) in args.iter().zip(op.params()) {
            xs.push(self.expect_kind(b, a, scope, *k)?);
          }
          return Ok(b.emit(op.gives(), Op::Big(op, xs)));
        }
        // The `crypto` module's leaves: calls of its C runtime (`llvm::crypto`).
        (leaf, args)
          if is_external
            && CryptoOp::leaf(leaf).is_some_and(|op| op.params().len() == args.len()) =>
        {
          let op = CryptoOp::leaf(leaf).unwrap_or(CryptoOp::Equal);
          let mut xs = Vec::with_capacity(args.len());
          for (a, k) in args.iter().zip(op.params()) {
            xs.push(self.expect_kind(b, a, scope, *k)?);
          }
          return Ok(b.emit(op.gives(), Op::Crypto(op, xs)));
        }
        // `file::read` and `file::write` give `Result`s: tasks of them for work the file
        // helper thread does, or in a blocking version the `Result` itself.
        ("read", [path]) if is_external => {
          let p = self.expect_kind(b, path, scope, Kind::Str)?;
          return self.file_call(b, FileOp::Read, vec![p]);
        }
        ("write", [path, contents]) if is_external => {
          let p = self.expect_kind(b, path, scope, Kind::Str)?;
          let c = self.expect_kind(b, contents, scope, Kind::Str)?;
          return self.file_call(b, FileOp::Write, vec![p, c]);
        }
        ("read_bytes", [path]) if is_external => {
          let p = self.expect_kind(b, path, scope, Kind::Str)?;
          return self.file_call(b, FileOp::ReadBytes, vec![p]);
        }
        ("write_bytes", [path, data]) if is_external => {
          let p = self.expect_kind(b, path, scope, Kind::Str)?;
          let d = self.expect_kind(b, data, scope, Kind::Bytes)?;
          return self.file_call(b, FileOp::WriteBytes, vec![p, d]);
        }
        _ if is_external => {
          return Err(format!(
            "LLVM backend: the builtin `{}` isn't supported",
            var
          ))
        }
        _ => {}
      }
    }
    // `recv.length()` / `recv.push(x)`: the built-in array method when the receiver is an
    // array, otherwise a call to the object's own field of that name.
    if let TypedExpr::ObjectFieldAccess { object, field, .. } = callee {
      if crate::llvm::builtins::is_builtin_name(field) {
        let recv = self.expr(b, object, scope)?;
        return self.method_call(b, recv, field, None, args, ty, scope);
      }
    }
    // Is the callee a function *value* (a parameter, a local holding a closure, a call
    // returning one, an object field, a lambda written in place)? Evaluate it first, as
    // JavaScript does. Named functions are called directly instead.
    let is_value = match callee {
      TypedExpr::FunctionParameter { .. } => true,
      TypedExpr::VariableRef { var, .. } => {
        scope.contains_key(var) || self.globals.contains_key(var)
      }
      TypedExpr::FunctionDef(FunctionDef { name: None, .. })
      | TypedExpr::FunctionCall { .. }
      | TypedExpr::Block { .. }
      | TypedExpr::Conditional { .. }
      | TypedExpr::ObjectFieldAccess { .. }
      | TypedExpr::Match { .. }
      | TypedExpr::For { .. }
      | TypedExpr::While { .. }
      | TypedExpr::Closing { .. }
      | TypedExpr::Try { .. }
      | TypedExpr::Await { .. }
      | TypedExpr::Sync { .. }
      | TypedExpr::Unsafe { .. }
      | TypedExpr::ArrayElement { .. }
      | TypedExpr::ArrayElementFromEnd { .. }
      | TypedExpr::Index { .. }
      | TypedExpr::DynamicMethodCall { .. } => true,
      _ => false,
    };
    if is_value {
      let value = self.expr(b, def, scope)?;
      return self.call_value(b, value, args, ty, scope);
    }
    // A function defined in a block, called by name: through its closure, which holds what
    // it captured.
    if let TypedExpr::FunctionDef(FunctionDef { name: Some(n), .. }) = callee {
      if let Some(value) = scope.get(n).copied() {
        if matches!(b.kind(value), Kind::Func(_)) && self.local_functions.contains_key(n) {
          return self.call_value(b, value, args, ty, scope);
        }
      }
    }
    let called = match callee {
      TypedExpr::VariableRef { var, .. } => Some(var),
      TypedExpr::FunctionDef(FunctionDef { name: Some(n), .. }) => Some(n),
      _ => None,
    };
    if let Some(name) = called.filter(|n| !scope.contains_key(*n)) {
      self.is_made(name)?;
    }
    let named = match callee {
      TypedExpr::VariableRef { var, .. }
        if !scope.contains_key(var) && !self.globals.contains_key(var) =>
      {
        // A block's function calling itself, without captures: call its version directly.
        let local = self
          .local_functions
          .get(var)
          .map(|idx| tycheck.ty_db.expr(idx));
        let own = tycheck
          .ty_db
          .own_definition(var)
          .map(|stmt| tycheck.ty_db.expr(stmt.value()));
        match local.or(own) {
          Some(TypedExpr::FunctionDef(fd)) => Some((var.as_str(), fd)),
          // A function made inside a block captures what it uses when it's made, so one
          // defined later in the block isn't there yet (and capturing each other would make
          // a reference cycle).
          _ => {
            return Err(format!(
              "LLVM backend: `{}` isn't available here: a function made inside a block can only use functions defined before it in that block",
              var
            ))
          }
        }
      }
      TypedExpr::FunctionDef(fd @ FunctionDef { name: Some(n), .. }) => Some((n.as_str(), fd)),
      _ => None,
    };
    let Some((name, fn_def)) = named else {
      return Err("call target must be a named function".to_string());
    };
    let mut arg_vars = Vec::with_capacity(args.len());
    for a in args {
      arg_vars.push(self.expr(b, a, scope)?);
    }
    if let Some(never) = arg_vars.iter().find(|v| self.nevers.contains(v)) {
      return Ok(*never);
    }
    let arg_vars = self.settle_empty_arrays(b, fn_def, arg_vars)?;
    let arg_vars = self.settle_numbers(b, fn_def, arg_vars)?;
    let kinds: Vec<Kind> = arg_vars.iter().map(|v| b.kind(*v)).collect();
    let (func, ret, assumed) = self.version(name, fn_def, None, &kinds, ty)?;
    Ok(self.emit_call(b, func, arg_vars, ret, assumed))
  }

  /// An error if the block's function `name` isn't made yet, where it's used: it uses one defined
  /// after that, or one that waits for it in turn (functions waiting have all been defined).
  fn is_made(&self, name: &str) -> Result<(), String> {
    let Some(missing) = self.still_waits_for(name) else {
      return Ok(());
    };
    let listed: Vec<String> = missing.iter().map(|m| format!("`{}`", m)).collect();
    // (Functions waiting for each other are a group, made together: these wait for something
    // further down.)
    let which = match missing.iter().all(|m| self.still_waits_for(m).is_some()) {
      true => "which uses what's defined after this call",
      false => "defined after this call",
    };
    Err(format!(
      "LLVM backend: `{}` can't be called here: it uses {}, {}",
      name,
      listed.join(", "),
      which
    ))
  }

  /// `arg_vars`, with the numbers that are to be of one type parameter (`f as_in<T>(all: [T], x: T)`)
  /// made one kind. The checker has seen to it that they are, but for one written in the program
  /// that came by a name (`by`, given a `2`), which is what the others are.
  fn settle_numbers(
    &mut self,
    b: &mut FunctionBuilder,
    def: &FunctionDef,
    mut arg_vars: Vec<Var>,
  ) -> Result<Vec<Var>, String> {
    let tycheck = self.generator.tycheck();
    let written: Vec<Option<&Ty>> = def
      .params
      .values()
      .map(|p| tycheck.generic_param_types.get(p))
      .collect();
    if written.iter().flatten().count() < 2 {
      return Ok(arg_vars);
    }
    let mut settled: HashMap<String, Kind> = HashMap::new();
    let mut differ = false;
    for (written, v) in written.iter().zip(&arg_vars) {
      let Some(written) = written else { continue };
      for (name, kind) in self.generator.type_params_in(written, b.kind(*v)) {
        let known = settled.entry(name).or_insert(kind);
        if kind != *known && kind.is_number() && known.is_number() {
          differ = true;
          if least_likely_written(kind) > least_likely_written(*known) {
            *known = kind;
          }
        }
      }
    }
    if !differ {
      return Ok(arg_vars);
    }
    let outer = self.generator.type_params.replace(settled);
    let wanted: Vec<Option<Kind>> = written
      .iter()
      .map(|w| w.and_then(|w| self.generator.kind_from_ty(w)))
      .collect();
    self.generator.type_params.replace(outer);
    for (v, kind) in arg_vars.iter_mut().zip(wanted) {
      if let Some(kind) = kind.filter(|k| *k != b.kind(*v) && self.can_coerce(b.kind(*v), *k)) {
        *v = self.coerce(b, *v, kind)?;
      }
    }
    Ok(arg_vars)
  }

  /// `arg_vars`, with each `[]` whose elements' kind isn't known given the array kind its
  /// parameter declares (`args: [string]`): so the version made for it is the one for that
  /// kind, whose body reads its elements as what they'd be.
  fn settle_empty_arrays(
    &mut self,
    b: &mut FunctionBuilder,
    def: &FunctionDef,
    arg_vars: Vec<Var>,
  ) -> Result<Vec<Var>, String> {
    let tycheck = self.generator.tycheck();
    let declared: Vec<Option<Kind>> = def
      .params
      .values()
      .map(|p| {
        self
          .generator
          .kind_from_ty(&tycheck.ty_db.expr(p).ty())
          .filter(|k| matches!(k, Kind::Array(id) if self.generator.array_elem(*id).is_some()))
      })
      .collect();
    let mut settled = Vec::with_capacity(arg_vars.len());
    for (i, v) in arg_vars.into_iter().enumerate() {
      let unknown = matches!(b.kind(v), Kind::Array(id) if self.generator.array_elem(id).is_none());
      settled.push(match declared.get(i).copied().flatten() {
        Some(want) if unknown => self.coerce(b, v, want)?,
        _ => v,
      });
    }
    Ok(settled)
  }

  /// The value of function `def`, called `name`, made here: a closure holding what it
  /// captures.
  fn closure(
    &mut self,
    b: &mut FunctionBuilder,
    def: &TypedDatabaseIdx,
    name: Option<String>,
    scope: &Scope,
  ) -> Result<Var, String> {
    let TypedExpr::FunctionDef(fd) = self.generator.tycheck().ty_db.expr(def) else {
      return Err("LLVM backend: function value without a definition".to_string());
    };
    self.record_functions_around(def);
    // A lambda captures the locals its body refers to (other than its parameters); a
    // member of a group, what any of them refers to.
    let names: Vec<String> = match self.groups.get(def) {
      Some(group) => group.captures.clone(),
      None => {
        let mut names = HashSet::new();
        self.generator.referenced_names(&fd.body, &mut names);
        names
          .into_iter()
          .filter(|n| !fd.params.contains_key(n))
          .collect()
      }
    };
    let mut captured: Vec<(String, Var)> = names
      .into_iter()
      .filter_map(|n| scope.get(&n).map(|v| (n, *v)))
      .collect();
    captured.sort_by(|a, b| a.0.cmp(&b.0));
    let shape = self.generator.intern_func(FuncShape {
      def: *def,
      name,
      captures: captured
        .iter()
        .map(|(n, v)| (n.clone(), b.kind(*v)))
        .collect(),
    })?;
    Ok(b.emit(
      Kind::Func(shape),
      Op::MakeFunc {
        shape,
        captures: captured.into_iter().map(|(_, v)| v).collect(),
      },
    ))
  }

  /// The functions `stmts` (a block) defines, with `f name(...)` or `let name = f(...) ...`.
  fn block_functions(&self, stmts: &[TypedStmt]) -> Vec<(String, TypedDatabaseIdx)> {
    stmts
      .iter()
      .filter_map(|s| match s {
        TypedStmt::FunctionDef { name, value, .. } | TypedStmt::VariableDef { name, value, .. }
          if matches!(
            self.generator.tycheck.ty_db.expr(value),
            TypedExpr::FunctionDef(_)
          ) =>
        {
          Some((name.clone(), *value))
        }
        _ => None,
      })
      .collect()
  }

  /// Has the body of function `def`, defined here, use the local functions there are here.
  fn record_functions_around(&mut self, def: &TypedDatabaseIdx) {
    if let TypedExpr::FunctionDef(fd) = self.generator.tycheck.ty_db.expr(def) {
      self
        .functions_around
        .insert(fd.body, self.local_functions.clone());
    }
  }

  /// The name of local function `def`, which a `let` gives it if it has none of its own.
  fn local_function_name(&self, def: &TypedDatabaseIdx) -> Option<String> {
    self
      .local_functions
      .iter()
      .find(|(_, value)| *value == def)
      .map(|(name, _)| name.clone())
  }

  /// What local function `name` still waits for, if it isn't made yet.
  fn still_waits_for(&self, name: &str) -> Option<&Vec<String>> {
    self.unmade.get(self.local_functions.get(name)?)
  }

  /// For each function `stmts` (a block) defines (with `f name(...)` or
  /// `let name = f(...) ...`), what it uses that the block defines
  /// (and so may not be there yet where it's defined): the block's `let`s, and its
  /// functions that capture something (directly, or through a function they use), whose
  /// closures it captures. Functions that capture nothing are called directly, so aren't
  /// waited for; nor is a function's use of itself.
  fn block_needs(&self, stmts: &[TypedStmt], scope: &Scope) -> HashMap<String, Vec<String>> {
    let tycheck = self.generator.tycheck;
    let lets: HashSet<&String> = stmts
      .iter()
      .filter_map(|s| match s {
        TypedStmt::VariableDef { name, .. } => Some(name),
        _ => None,
      })
      .collect();
    // What each function's body refers to, other than its parameters and itself. And each
    // trait method's that's made in the block.
    let refs: Vec<(String, HashSet<String>)> = stmts
      .iter()
      .flat_map(|s| match s {
        TypedStmt::FunctionDef { name, value, .. } | TypedStmt::VariableDef { name, value, .. } => {
          vec![(name.clone(), *value)]
        }
        TypedStmt::ImplDef { methods, .. } => methods
          .iter()
          .filter(|m| tycheck.uses_block_names(m))
          .map(|m| (self.method_global(m), *m))
          .collect(),
        _ => Vec::new(),
      })
      .filter_map(|(name, value)| {
        let TypedExpr::FunctionDef(fd) = tycheck.ty_db.expr(&value) else {
          return None;
        };
        let mut names = HashSet::new();
        self.generator.referenced_names(&fd.body, &mut names);
        names.retain(|n| *n != name && !fd.params.contains_key(n));
        Some((name, names))
      })
      .collect();
    let mut capturing: HashSet<String> = refs
      .iter()
      .filter(|(_, r)| r.iter().any(|n| scope.contains_key(n) || lets.contains(n)))
      .map(|(name, _)| name.clone())
      .collect();
    loop {
      let more: Vec<String> = refs
        .iter()
        .filter(|(name, r)| !capturing.contains(name) && r.iter().any(|n| capturing.contains(n)))
        .map(|(name, _)| name.clone())
        .collect();
      if more.is_empty() {
        break;
      }
      capturing.extend(more);
    }
    refs
      .into_iter()
      .map(|(name, r)| {
        let mut needs: Vec<String> = r
          .into_iter()
          .filter(|n| lets.contains(n) || capturing.contains(n))
          .collect();
        needs.sort();
        (name, needs)
      })
      .collect()
  }

  /// Finds the groups of functions in `stmts` (a block) that call each other through
  /// `needs` (see `Group`), records them, and has each member wait for what any of them
  /// waits for rather than for each other.
  fn group_functions(&mut self, stmts: &[TypedStmt], needs: &mut HashMap<String, Vec<String>>) {
    let tycheck = self.generator.tycheck;
    let functions = self.block_functions(stmts);
    // The block's functions each reaches through what it waits for.
    let reach = |from: &str| {
      let mut seen: HashSet<String> = HashSet::new();
      let mut stack = vec![from.to_string()];
      while let Some(f) = stack.pop() {
        for n in needs.get(&f).into_iter().flatten() {
          if seen.insert(n.clone()) {
            stack.push(n.clone());
          }
        }
      }
      seen
    };
    let reached: HashMap<&String, HashSet<String>> =
      functions.iter().map(|(n, _)| (n, reach(n))).collect();
    let mut grouped: HashSet<String> = HashSet::new();
    for (name, _) in &functions {
      if grouped.contains(name) {
        continue;
      }
      let members: Vec<(String, TypedDatabaseIdx)> = functions
        .iter()
        .filter(|(other, _)| {
          other == name || (reached[name].contains(other) && reached[other].contains(name))
        })
        .cloned()
        .collect();
      if members.len() < 2 {
        continue;
      }
      let names: HashSet<&String> = members.iter().map(|(n, _)| n).collect();
      let mut captures: HashSet<String> = HashSet::new();
      let mut waits: HashSet<String> = HashSet::new();
      for (member, value) in &members {
        if let TypedExpr::FunctionDef(fd) = tycheck.ty_db.expr(value) {
          let mut used = HashSet::new();
          self.generator.referenced_names(&fd.body, &mut used);
          captures.extend(
            used
              .into_iter()
              .filter(|n| !names.contains(n) && !fd.params.contains_key(n)),
          );
        }
        waits.extend(needs[member].iter().filter(|n| !names.contains(n)).cloned());
      }
      let mut captures: Vec<String> = captures.into_iter().collect();
      captures.sort();
      let mut waits: Vec<String> = waits.into_iter().collect();
      waits.sort();
      let group = std::rc::Rc::new(Group {
        members: members.clone(),
        captures,
      });
      for (member, value) in &members {
        grouped.insert(member.clone());
        needs.insert(member.clone(), waits.clone());
        self.groups.insert(*value, group.clone());
      }
    }
  }

  /// `xs.to_bytes()`: the program stops at the first element that isn't a whole number
  /// from 0 to 255, saying which; otherwise new bytes.
  fn array_to_bytes(
    &mut self,
    b: &mut FunctionBuilder,
    mut xs: Var,
    elem: Option<Kind>,
  ) -> Result<Var, String> {
    use crate::llvm::bytes_methods::BytesMethod;
    // Whole numbers of another type: checked as f64s.
    if let Some(k) = elem.filter(|k| k.is_number() && *k != Kind::Number) {
      let want = self.generator.intern_array(Some(Kind::Number));
      xs = self.convert_array(b, xs, k, want)?;
    }
    let elem = elem.map(|k| if k.is_number() { Kind::Number } else { k });
    match elem {
      // `[]`: no bytes.
      None => return Ok(b.emit(Kind::Bytes, Op::Bytes(Vec::new()))),
      Some(Kind::Number) => {}
      Some(other) => {
        return Err(format!(
          "LLVM backend: `to_bytes` takes an array of numbers, not of {}",
          other
        ))
      }
    }
    let bad = b.emit(
      Kind::Number,
      Op::BytesMethod {
        method: BytesMethod::ArrayBadByte,
        args: vec![xs],
      },
    );
    let zero = b.emit(Kind::Number, Op::Number(0.0));
    let found = b.emit(Kind::Bool, Op::Compare(CmpOp::Ge, bad, zero));
    let (stop, ok) = (b.block(), b.block());
    b.branch(found, (stop, vec![]), (ok, vec![]));
    // index 2 holds 256, which isn't a byte: a whole number from 0 to 255
    b.switch_to(stop);
    let i = b.emit(Kind::Int, Op::NumberToInt(bad));
    let x = b.emit(Kind::Number, Op::ArrayGet(xs, i));
    self.fail(
      b,
      &[
        Piece::Text("index "),
        Piece::Number(bad),
        Piece::Text(" holds "),
        Piece::Number(x),
        Piece::Text(", which isn't a byte: a whole number from 0 to 255"),
      ],
    );
    b.switch_to(ok);
    Ok(b.emit(
      Kind::Bytes,
      Op::BytesMethod {
        method: BytesMethod::ArrayToBytes,
        args: vec![xs],
      },
    ))
  }

  /// The index `n` of an element of `xs`, as an integer. One that's out of range, or not a whole
  /// number, stops the program with why (checked in that order, as the JavaScript backend does).
  /// `None` when `xs` is `[]`: any is out of range, and what follows never runs.
  fn index_checked(
    &mut self,
    b: &mut FunctionBuilder,
    xs: Var,
    n: Var,
  ) -> Result<Option<Var>, String> {
    let elem = self.array_elem(b.kind(xs))?;
    // (Any integer type: as an `f64`, which holds an index exactly.)
    let n = if b.kind(n).is_number() {
      self.convert_number(b, n, Kind::Number)?
    } else {
      n
    };
    if b.kind(n) != Kind::Number {
      return Err(format!(
        "LLVM backend: an index is {}, not a number",
        b.kind(n)
      ));
    }
    let len = Self::length_of(b, xs);
    let len_n = b.emit(Kind::Number, Op::IntToNumber(len));
    let length_is = if b.kind(xs) == Kind::Bytes {
      " is out of range: the bytes' length is "
    } else {
      " is out of range: the array's length is "
    };
    // (In a branch for arrays with elements, say.)
    if elem.is_none() {
      self.fail(
        b,
        &[
          Piece::Text("index "),
          Piece::Number(n),
          Piece::Text(" is out of range: the array's length is "),
          Piece::Number(len_n),
        ],
      );
      return Ok(None);
    }
    // A loop's counter, say: sure to be whole, so it's only checked against the length.
    if let Some(i) = Self::whole(b, n) {
      let within = b.emit(Kind::Bool, Op::IntWithin(i, len));
      let (ok, out_of_range) = (b.block(), b.block());
      b.branch(within, (ok, vec![]), (out_of_range, vec![]));
      b.switch_to(out_of_range);
      self.fail(
        b,
        &[
          Piece::Text("index "),
          Piece::Number(n),
          Piece::Text(length_is),
          Piece::Number(len_n),
        ],
      );
      b.switch_to(ok);
      return Ok(Some(i));
    }
    let zero = b.emit(Kind::Number, Op::Number(0.0));
    let from_start = b.emit(Kind::Bool, Op::Compare(CmpOp::Ge, n, zero));
    let (before_end_check, out_of_range) = (b.block(), b.block());
    b.branch(
      from_start,
      (before_end_check, vec![]),
      (out_of_range, vec![]),
    );
    b.switch_to(before_end_check);
    let before_end = b.emit(Kind::Bool, Op::Compare(CmpOp::Lt, n, len_n));
    let (in_range, not_whole) = (b.block(), b.block());
    b.branch(before_end, (in_range, vec![]), (out_of_range, vec![]));
    b.switch_to(in_range);
    let i = b.emit(Kind::Int, Op::NumberToInt(n));
    let back = b.emit(Kind::Number, Op::IntToNumber(i));
    let whole = b.emit(Kind::Bool, Op::Compare(CmpOp::Eq, back, n));
    let ok = b.block();
    b.branch(whole, (ok, vec![]), (not_whole, vec![]));
    // index 5 is out of range: the array's length is 3
    b.switch_to(out_of_range);
    self.fail(
      b,
      &[
        Piece::Text("index "),
        Piece::Number(n),
        Piece::Text(length_is),
        Piece::Number(len_n),
      ],
    );
    // index 2.5 isn't a whole number
    b.switch_to(not_whole);
    self.fail(
      b,
      &[
        Piece::Text("index "),
        Piece::Number(n),
        Piece::Text(" isn't a whole number"),
      ],
    );
    b.switch_to(ok);
    Ok(Some(i))
  }

  /// `recv.dot(other)`, for `recv` an array of `elem`s: the arrays' lengths are compared once,
  /// and different ones stop the program.
  fn array_dot(
    &mut self,
    b: &mut FunctionBuilder,
    recv: Var,
    elem: Option<Kind>,
    other: &TypedDatabaseIdx,
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Var, String> {
    let other = self.expr(b, other, scope)?;
    if self.nevers.contains(&other) {
      return Ok(other);
    }
    let other_elem = self.array_elem(b.kind(other))?;
    let (len, other_len) = (Self::length_of(b, recv), Self::length_of(b, other));
    let same = b.emit(Kind::Bool, Op::IntEq(len, other_len));
    let (ok, differ) = (b.block(), b.block());
    b.branch(same, (ok, vec![]), (differ, vec![]));
    b.switch_to(differ);
    let len = b.emit(Kind::Number, Op::IntToNumber(len));
    let other_len = b.emit(Kind::Number, Op::IntToNumber(other_len));
    self.fail(
      b,
      &[
        Piece::Text("`dot` takes arrays of the same length, not of "),
        Piece::Number(len),
        Piece::Text(" and "),
        Piece::Number(other_len),
      ],
    );
    b.switch_to(ok);
    // (Either may be a `[]`, whose elements have no kind.)
    let (Some(k), Some(_)) = (elem, other_elem) else {
      let zero = b.emit(Kind::Number, Op::Number(0.0));
      return self.checked_number_result(b, zero, ty);
    };
    let is_float = match k {
      Kind::Number => true,
      Kind::Num(t) => t.is_float(),
      _ => false,
    };
    if !is_float {
      return Err(format!("LLVM backend: `dot` of an array of {}", k));
    }
    let other = self.coerce(b, other, b.kind(recv))?;
    let sum = b.emit(k, Op::ArrayDot(recv, other));
    self.checked_number_result(b, sum, ty)
  }

  /// `xs.__dot_at(at, ys, from, count)`, `xs` an array of `elem`s: that there are as many of each
  /// is checked once. (By what's written in Duckstruct ahead of this, too, with a better message.)
  fn array_dot_at(
    &mut self,
    b: &mut FunctionBuilder,
    (xs, at): (Var, Var),
    elem: Option<Kind>,
    (ys, from): (Var, Var),
    count: Var,
    ty: &Ty,
  ) -> Result<Var, String> {
    let (at, from, count) = (
      self.as_int(b, at)?,
      self.as_int(b, from)?,
      self.as_int(b, count)?,
    );
    let one = b.emit(Kind::Int, Op::Int(1));
    for (array, at) in [(xs, at), (ys, from)] {
      let len = Self::length_of(b, array);
      // (Compared as they'd be without a sign, so a negative one is out of range too.)
      let end = b.emit(Kind::Int, Op::IntAdd(len, one));
      let starts = b.emit(Kind::Bool, Op::IntWithin(at, end));
      let (started, ok, out) = (b.block(), b.block(), b.block());
      b.branch(starts, (started, vec![]), (out, vec![]));
      b.switch_to(started);
      let left = b.emit(Kind::Int, Op::IntSub(end, at));
      let ends = b.emit(Kind::Bool, Op::IntWithin(count, left));
      b.branch(ends, (ok, vec![]), (out, vec![]));
      b.switch_to(out);
      let numbers = [count, at, len].map(|i| b.emit(Kind::Number, Op::IntToNumber(i)));
      self.fail(
        b,
        &[
          Piece::Text("can't multiply "),
          Piece::Number(numbers[0]),
          Piece::Text(" numbers at "),
          Piece::Number(numbers[1]),
          Piece::Text(": the array's length is "),
          Piece::Number(numbers[2]),
        ],
      );
      b.switch_to(ok);
    }
    let (Some(k), Some(_)) = (elem, self.array_elem(b.kind(ys))?) else {
      let zero = b.emit(Kind::Number, Op::Number(0.0));
      return self.checked_number_result(b, zero, ty);
    };
    if !k.num_ty().is_some_and(|t| t.is_float()) {
      return Err(format!("LLVM backend: `dot` of an array of {}", k));
    }
    let ys = self.coerce(b, ys, b.kind(xs))?;
    let product = Op::ArrayDotAt {
      a: xs,
      at,
      b: ys,
      from,
      count,
    };
    let sum = b.emit(k, product);
    self.checked_number_result(b, sum, ty)
  }

  /// The number `n`, which is whole, as an integer.
  fn as_int(&mut self, b: &mut FunctionBuilder, n: Var) -> Result<Var, String> {
    let n = self.convert_number(b, n, Kind::Number)?;
    if let Some(i) = Self::whole(b, n) {
      return Ok(i);
    }
    Ok(b.emit(Kind::Int, Op::NumberToInt(n)))
  }

  /// The array `recv`, of `elem`s, and the value of `arg`, which is to be one of them: the same
  /// kind as they are.
  fn fitted(
    &mut self,
    b: &mut FunctionBuilder,
    recv: Var,
    elem: Option<Kind>,
    arg: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<(Var, Var), String> {
    let mut x = self.expr(b, arg, scope)?;
    // A number of the elements' type by the checker's, lowered as another (a
    // function declaring `i32` whose body gives an `f64`, as `code` does): converted
    // to the elements' kind, rather than every element to its (in a loop, a copy of
    // the whole array at each push).
    if elem.is_some_and(|k| k.is_number()) && b.kind(x).is_number() {
      let arg_ty = self.generator.tycheck().ty_db.expr(arg).ty();
      if self.generator.kind_from_ty(&arg_ty) == elem {
        x = self.checked_number_result(b, x, &arg_ty)?;
      }
    }
    let mut recv = recv;
    // Adding to `[]` decides the element kind. A value of another kind than the
    // elements' makes them a union of both (or their join, for two kinds of one
    // shape): the elements already there are converted into it, in a new array, as
    // `push` makes one anyway.
    if let Some(k) = elem.filter(|k| *k != b.kind(x)) {
      let wider = self.generator.join_or_union(k, b.kind(x));
      if wider != k {
        let arr = self.generator.intern_array(Some(wider));
        let whole = b.whole(recv);
        recv = self.coerce(b, whole, Kind::Array(arr))?;
      }
      x = self.coerce(b, x, wider)?;
    }
    Ok((recv, x))
  }

  /// `recv.method(args)` with the receiver already evaluated: an array's built-in method
  /// (`length`, `push`), or else the function value in the object's field `method`.
  /// `trait_name`: the trait the method is from, when the checker knows it.
  #[allow(clippy::too_many_arguments)]
  fn method_call(
    &mut self,
    b: &mut FunctionBuilder,
    recv: Var,
    method: &str,
    trait_name: Option<&str>,
    args: &[TypedDatabaseIdx],
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Var, String> {
    if self.nevers.contains(&recv) {
      return Ok(recv);
    }
    if let Kind::Union(_) = b.kind(recv) {
      return self.switch_on_union(b, recv, |lowerer, b, member, _| {
        lowerer.method_call(b, member, method, trait_name, args, ty, scope)
      });
    }
    if let Kind::Array(_) = b.kind(recv) {
      let elem = self.array_elem(b.kind(recv))?;
      return match (method, args) {
        ("length", []) => {
          let len = b.emit(Kind::Int, Op::ArrayLen(recv));
          Ok(Self::int_as_i32(b, len))
        }
        ("to_bytes", []) => self.array_to_bytes(b, recv, elem),
        ("join", [sep]) => {
          let sep = self.expr(b, sep, scope)?;
          match elem {
            // `[]`: nothing to join.
            None if b.kind(sep) == Kind::Bytes => Ok(b.emit(Kind::Bytes, Op::Bytes(Vec::new()))),
            None => Ok(b.emit(Kind::Str, Op::Str(String::new()))),
            Some(Kind::Bytes) => Ok(b.emit(
              Kind::Bytes,
              Op::BytesMethod {
                method: crate::llvm::bytes_methods::BytesMethod::ArrayJoin,
                args: vec![recv, sep],
              },
            )),
            Some(Kind::Str) => Ok(b.emit(
              Kind::Str,
              Op::StrMethod {
                method: crate::llvm::string_methods::StrMethod::Join,
                args: vec![recv, sep],
              },
            )),
            Some(other) => Err(format!(
              "LLVM backend: `join` takes an array of strings or of bytes, not of {}",
              other
            )),
          }
        }
        ("__order", [descending]) => {
          let descending = self.expect_bool(b, descending, scope)?;
          let o = self.array_order(b, recv, elem, descending)?;
          self.checked_number_result(b, o, ty)
        }
        ("__sorted", [descending]) => {
          let descending = self.expect_bool(b, descending, scope)?;
          let kind = b.kind(recv);
          let sorted = match elem {
            None => recv,
            Some(k) if k.is_number() => b.emit(kind, Op::ArraySorted(recv, descending)),
            Some(k) => {
              let order = self.array_order(b, recv, elem, descending)?;
              let n = b.emit(Kind::Int, Op::ArrayLen(recv));
              self.array_from(b, n, kind, &mut |_, b, i| {
                let at = b.emit(Kind::Number, Op::ArrayGet(order, i));
                let at = b.emit(Kind::Int, Op::NumberToInt(at));
                Ok(b.emit(k, Op::ArrayGet(recv, at)))
              })?
            }
          };
          self.checked_number_result(b, sorted, ty)
        }
        ("set", [at, arg]) => {
          let n = self.expr(b, at, scope)?;
          let (recv, x) = self.fitted(b, recv, elem, arg, scope)?;
          let Some(i) = self.index_checked(b, recv, n)? else {
            return Ok(self.never_value(b));
          };
          Ok(b.emit(b.kind(recv), Op::ArraySet(recv, i, x)))
        }
        ("to_le_bytes" | "to_be_bytes", []) => match elem {
          // `[]`: no bytes.
          None => Ok(b.emit(Kind::Bytes, Op::Bytes(Vec::new()))),
          Some(k) if k.is_number() => {
            let big = method == "to_be_bytes";
            Ok(b.emit(Kind::Bytes, Op::BytesOfNumbers { xs: recv, big }))
          }
          Some(other) => Err(format!(
            "LLVM backend: `{}` takes an array of numbers, not of {}",
            method, other
          )),
        },
        ("dot", [other]) => self.array_dot(b, recv, elem, other, ty, scope),
        ("__dot_at", [at, other, from, count]) => {
          let at = self.expr(b, at, scope)?;
          let other = self.expr(b, other, scope)?;
          let from = self.expr(b, from, scope)?;
          let count = self.expr(b, count, scope)?;
          self.array_dot_at(b, (recv, at), elem, (other, from), count, ty)
        }
        ("__fetch", [at, count]) => {
          let at = self.expr(b, at, scope)?;
          let count = self.expr(b, count, scope)?;
          let (at, count) = (self.as_int(b, at)?, self.as_int(b, count)?);
          Ok(b.emit(Kind::Bool, Op::ArrayFetch(recv, at, count)))
        }
        ("__matmul", [at, other, rest @ ..]) if rest.len() == 6 => {
          let at = self.expr(b, at, scope)?;
          let other = self.expr(b, other, scope)?;
          let other = self.coerce(b, other, b.kind(recv))?;
          let mut args = [recv; 9];
          args[1] = other;
          args[2] = self.as_int(b, at)?;
          for (arg, n) in args[3..].iter_mut().zip(rest) {
            let n = self.expr(b, n, scope)?;
            *arg = self.as_int(b, n)?;
          }
          let product = b.emit(b.kind(recv), Op::ArrayMatmul(args));
          self.checked_number_result(b, product, ty)
        }
        ("__laid", [at, count, sizes, steps]) => {
          let at = self.expr(b, at, scope)?;
          let count = self.expr(b, count, scope)?;
          let (at, count) = (self.as_int(b, at)?, self.as_int(b, count)?);
          // (What C reads them as.)
          let ints = self
            .generator
            .intern_array(Some(Kind::Num(tycheck::typed_hir::NumTy::I32)));
          let sizes = self.expr(b, sizes, scope)?;
          let sizes = self.coerce(b, sizes, Kind::Array(ints))?;
          let steps = self.expr(b, steps, scope)?;
          let steps = self.coerce(b, steps, Kind::Array(ints))?;
          let laid = Op::ArrayLaid([recv, at, count, sizes, steps]);
          let laid = b.emit(b.kind(recv), laid);
          self.checked_number_result(b, laid, ty)
        }
        // (An element that isn't counted holds nothing to let go of.)
        ("__emptied", [at]) => {
          let n = self.expr(b, at, scope)?;
          let (Some(i), Some(elem)) = (self.index_checked(b, recv, n)?, elem) else {
            return Ok(self.never_value(b));
          };
          if !self.generator.is_counted(elem) {
            return Ok(recv);
          }
          let nothing = b.emit(elem, Op::Zero);
          let emptied = b.emit(b.kind(recv), Op::ArraySet(recv, i, nothing));
          b.note_emptied(emptied, recv);
          Ok(emptied)
        }
        ("push", [arg]) => {
          let (recv, x) = self.fitted(b, recv, elem, arg, scope)?;
          let arr = self.generator.intern_array(Some(b.kind(x)));
          Ok(b.emit(Kind::Array(arr), Op::ArrayPush(recv, x)))
        }
        // A method a trait impl for `array` gives (the prelude's `find`, ...).
        _ => self
          .trait_method_call(b, recv, method, trait_name, args, ty, scope)?
          .ok_or_else(|| {
            format!(
              "LLVM backend: arrays have no method `{}` taking {} arguments",
              method,
              args.len()
            )
          }),
      };
    }
    if let Kind::Channel(_) = b.kind(recv) {
      return match self.channel_method(b, recv, method, args, ty, scope)? {
        Some(v) => Ok(v),
        // One a trait impl for `Channel` gives (the prelude's `send`, `recv` and `close`).
        None => self
          .trait_method_call(b, recv, method, trait_name, args, ty, scope)?
          .ok_or_else(|| format!("LLVM backend: channels have no method `{}`", method)),
      };
    }
    if let Kind::Map(_) = b.kind(recv) {
      return match self.map_method(b, recv, method, args, ty, scope)? {
        Some(v) => Ok(v),
        // One a trait impl for `Map` gives (the prelude's `get`, ...).
        None => self
          .trait_method_call(b, recv, method, trait_name, args, ty, scope)?
          .ok_or_else(|| {
            format!(
              "LLVM backend: maps have no method `{}` taking {} arguments",
              method,
              args.len()
            )
          }),
      };
    }
    // A bytes method.
    if let Kind::Bytes = b.kind(recv) {
      // Many numbers from a position, which the prelude has checked are there.
      if let (Some((num, big)), [at, count]) =
        (tycheck::primitive_methods::numbers_read_by(method), args)
      {
        let mut ints = Vec::new();
        for a in [at, count] {
          let n = self.expr(b, a, scope)?;
          let n = self.convert_number(b, n, Kind::Number)?;
          ints.push(b.emit(Kind::Int, Op::NumberToInt(n)));
        }
        let elem = match num {
          tycheck::typed_hir::NumTy::F64 => Kind::Number,
          num => Kind::Num(num),
        };
        let of = self.generator.intern_array(Some(elem));
        return Ok(b.emit(
          Kind::Array(of),
          Op::NumbersOfBytes {
            bytes: recv,
            at: ints[0],
            count: ints[1],
            ty: num,
            big,
          },
        ));
      }
      if let (Some((num, big)), [at]) = (tycheck::primitive_methods::number_read_by(method), args) {
        let n = self.expr(b, at, scope)?;
        let n = self.convert_number(b, n, Kind::Number)?;
        let at = match Self::whole(b, n) {
          Some(at) => at,
          None => b.emit(Kind::Int, Op::NumberToInt(n)),
        };
        return Ok(b.emit(
          Kind::Num(num),
          Op::WordAt {
            bytes: recv,
            at,
            ty: num,
            big,
          },
        ));
      }
      if let Some(m) = crate::llvm::bytes_methods::BytesMethod::from_name(method) {
        use crate::llvm::bytes_methods::BytesMethod::*;
        let mut vars = vec![recv];
        for a in args {
          vars.push(self.expr(b, a, scope)?);
        }
        if m == Length {
          let len = b.emit(Kind::Int, Op::BytesLen(recv));
          return Ok(Self::int_as_i32(b, len));
        }
        // `b.slice(start)`: to the end.
        if m == Slice && args.len() == 1 {
          vars.push(b.emit(Kind::Number, Op::Number(f64::INFINITY)));
        }
        let want = if m.takes_numbers() {
          Kind::Number
        } else {
          Kind::Bytes
        };
        if want == Kind::Number {
          for v in vars.iter_mut().skip(1) {
            if b.kind(*v).is_number() {
              *v = self.convert_number(b, *v, Kind::Number)?;
            }
          }
        }
        if let Some(bad) = vars.iter().skip(1).find(|v| b.kind(**v) != want) {
          return Err(format!(
            "LLVM backend: `{}` takes {}, not {}",
            method,
            want,
            b.kind(*bad)
          ));
        }
        let kind = match m {
          Length | IndexOf | TextErrorAt | ArrayBadByte => Kind::Number,
          Contains | StartsWith | EndsWith => Kind::Bool,
          Slice | ArrayToBytes | FromHex => Kind::Bytes,
          ToTextLossy | ToHex => Kind::Str,
          Split => Kind::Array(self.generator.intern_array(Some(Kind::Bytes))),
          ToArray => Kind::Array(self.generator.intern_array(Some(Kind::Number))),
          ArrayJoin => Kind::Bytes,
        };
        let out = b.emit(
          kind,
          Op::BytesMethod {
            method: m,
            args: vars,
          },
        );
        return self.checked_number_result(b, out, ty);
      }
    }
    // A string's built-in method.
    if let Kind::Str = b.kind(recv) {
      if let Some(m) = crate::llvm::string_methods::StrMethod::from_name(method) {
        let mut vars = vec![recv];
        for a in args {
          vars.push(self.expr(b, a, scope)?);
        }
        // `s.slice(start)`: to the end.
        if m == crate::llvm::string_methods::StrMethod::Slice && args.len() == 1 {
          vars.push(b.emit(Kind::Number, Op::Number(f64::INFINITY)));
        }
        // `s.index_of(t, from)`: searched from `from`; `s.split(sep, times)`: cut at most
        // `times` times.
        let m = match m {
          crate::llvm::string_methods::StrMethod::IndexOf if args.len() == 2 => {
            crate::llvm::string_methods::StrMethod::IndexFrom
          }
          crate::llvm::string_methods::StrMethod::Split if args.len() == 2 => {
            crate::llvm::string_methods::StrMethod::SplitTimes
          }
          m => m,
        };
        for (i, v) in vars.iter_mut().enumerate().skip(1) {
          let want = if m.number_at(i) {
            Kind::Number
          } else {
            Kind::Str
          };
          if want == Kind::Number && b.kind(*v).is_number() {
            *v = self.convert_number(b, *v, Kind::Number)?;
          }
          if b.kind(*v) != want {
            return Err(format!(
              "LLVM backend: `{}` takes {}s, not {}",
              method,
              want,
              b.kind(*v)
            ));
          }
        }
        use crate::llvm::string_methods::StrMethod::*;
        let kind = match m {
          Length | IndexOf | IndexFrom | ParseNumber | Scaled | CodeOf | ToNumber | ArgCount
          | Now | RandomU32 | LocalOffset | Monotonic | Chdir | CanRun | WriteBytes | Pid
          | Term => Kind::Number,
          Contains | StartsWith | EndsWith | IsDecimal | EnvHas | IsTty => Kind::Bool,
          Slice | Trim | TrimStart | TrimEnd | Fixed | SysInfo | Repeat | ToUppercase
          | ToLowercase | FromCode | Join | EnvGet | Arg | Cwd | JsonQuote => Kind::Str,
          ToBytes | RandomBytes => Kind::Bytes,
          Split | SplitTimes | Chars => Kind::Array(self.generator.intern_array(Some(Kind::Str))),
        };
        let out = b.emit(
          kind,
          Op::StrMethod {
            method: m,
            args: vars,
          },
        );
        return self.checked_number_result(b, out, ty);
      }
    }
    // A trait method: in this version the receiver's type is known, so call its
    // implementation directly. (An object's own field of that name comes first.)
    if let Some(trait_call) =
      self.trait_method_call(b, recv, method, trait_name, args, ty, scope)?
    {
      return Ok(trait_call);
    }
    let (index, kind) = self.field(b.kind(recv), method)?;
    let callee = b.emit(kind, Op::Field(recv, index));
    self.call_value(b, callee, args, ty, scope)
  }

  /// `recv.method(args)` as a direct call to the trait implementation for `recv`'s type
  /// (a struct, `number`, `string`, `boolean` or `array`), if there is one and `recv` has
  /// no field of that name holding a function.
  #[allow(clippy::too_many_arguments)]
  fn trait_method_call(
    &mut self,
    b: &mut FunctionBuilder,
    recv: Var,
    method: &str,
    trait_name: Option<&str>,
    args: &[TypedDatabaseIdx],
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Option<Var>, String> {
    let type_key = match self.generator.seen_through(b.kind(recv)) {
      Kind::Object(shape) => {
        let shape = self.generator.shape(shape);
        // A field holding a function is what's called; one that can't be called
        // (`message: string`) leaves the name to the method.
        if shape
          .fields
          .iter()
          .any(|(name, kind)| name == method && self.generator.is_callable(*kind))
        {
          return Ok(None);
        }
        match shape.name {
          // A `Ptr`'s shape is named for what it's to as well (`Ptr<i32>`): its methods are
          // `Ptr`'s.
          Some(name) => match name.split_once('<') {
            Some((name, _)) => name.to_string(),
            None => name,
          },
          None => return Ok(None),
        }
      }
      Kind::Vector(num, count) => vector_item((num, count)),
      Kind::Mask(count) => mask_item(count),
      Kind::Number | Kind::Num(_) => "number".to_string(),
      Kind::Str => "string".to_string(),
      Kind::Bytes => "bytes".to_string(),
      Kind::Bool => "boolean".to_string(),
      Kind::Array(_) => "array".to_string(),
      Kind::Map(_) => MAP_IMPLS.to_string(),
      Kind::Channel(_) => hir::CHANNEL.to_string(),
      _ => return Ok(None),
    };
    let tycheck = self.generator.tycheck();
    let Some((fn_idx, takes_receiver)) = tycheck.trait_impl_for(&type_key, method, trait_name)
    else {
      return Ok(None);
    };
    let mut arg_vars = Vec::with_capacity(args.len() + 1);
    if takes_receiver {
      arg_vars.push(recv);
    }
    for a in args {
      arg_vars.push(self.expr(b, a, scope)?);
    }
    // Arguments left to their defaults, where the checker didn't know whose they were.
    while let Some(function) = tycheck.impl_default(&fn_idx, arg_vars.len()) {
      let Some(TypedStmt::FunctionDef { value, .. }) = tycheck.ty_db.own_definition(function)
      else {
        return Err(format!("LLVM backend: `{}` has no definition", function));
      };
      let TypedExpr::FunctionDef(default) = tycheck.ty_db.expr(value) else {
        return Err(format!("LLVM backend: `{}` isn't a function", function));
      };
      let gives = match &default.ty {
        Ty::Function { ret: Some(ret), .. } => ret.as_ref().clone(),
        _ => Ty::Generic,
      };
      let (func, ret, assumed) = self.version(function, default, None, &[], &gives)?;
      arg_vars.push(self.emit_call(b, func, Vec::new(), ret, assumed));
    }
    self
      .call_trait_method(b, method, &fn_idx, arg_vars, ty)
      .map(Some)
  }

  /// Call function value `value`: a direct call to the version of its function for what
  /// it captured and the argument kinds, passing the captures first.
  fn call_value(
    &mut self,
    b: &mut FunctionBuilder,
    value: Var,
    args: &[TypedDatabaseIdx],
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Var, String> {
    if self.nevers.contains(&value) {
      return Ok(value);
    }
    let mut arg_vars = Vec::with_capacity(args.len());
    for a in args {
      arg_vars.push(self.expr(b, a, scope)?);
    }
    // An argument that never arrives: nor is the call made.
    if let Some(never) = arg_vars.iter().find(|v| self.nevers.contains(v)) {
      return Ok(*never);
    }
    self.call_with(b, value, arg_vars, ty)
  }

  /// Call function value `value` with already lowered arguments. A union of functions
  /// becomes a switch on which one it holds, with a direct call in each case.
  fn call_with(
    &mut self,
    b: &mut FunctionBuilder,
    value: Var,
    mut arg_vars: Vec<Var>,
    ty: &Ty,
  ) -> Result<Var, String> {
    if let Kind::Union(_) = b.kind(value) {
      return self.switch_on_union(b, value, |lowerer, b, member, _| {
        lowerer.call_with(b, member, arg_vars.clone(), ty)
      });
    }
    let Kind::Func(shape_id) = b.kind(value) else {
      return Err(format!(
        "LLVM backend: can't call {}; it is not a function",
        b.kind(value)
      ));
    };
    let kinds: Vec<Kind> = arg_vars.iter().map(|v| b.kind(*v)).collect();
    let shape = self.generator.func_shape(shape_id);
    let tycheck = self.generator.tycheck();
    let TypedExpr::FunctionDef(fn_def) = tycheck.ty_db.expr(&shape.def) else {
      return Err("LLVM backend: function value without a definition".to_string());
    };
    let name = shape.name.as_deref().unwrap_or("lambda");
    let (func, ret, assumed) = self.version(name, fn_def, Some(shape_id), &kinds, ty)?;
    if !shape.captures.is_empty() {
      arg_vars.insert(0, value);
    }
    Ok(self.emit_call(b, func, arg_vars, ret, assumed))
  }

  /// Branch on which member union `u` holds, run `case` with that member's value in a block
  /// of its own, and join the results (as an `if`/`else` would). `u` is only read.
  fn switch_on_union(
    &mut self,
    b: &mut FunctionBuilder,
    u: Var,
    mut case: impl FnMut(&mut Self, &mut FunctionBuilder, Var, usize) -> Result<Var, String>,
  ) -> Result<Var, String> {
    self.switch_on_union_partial(b, u, |lowerer, b, member, i| {
      case(lowerer, b, member, i).map(Some)
    })
  }

  /// `switch_on_union`, where a case may give no value: the program aborts for that
  /// member (a `match` with no case for it).
  fn switch_on_union_partial(
    &mut self,
    b: &mut FunctionBuilder,
    u: Var,
    mut case: impl FnMut(&mut Self, &mut FunctionBuilder, Var, usize) -> Result<Option<Var>, String>,
  ) -> Result<Var, String> {
    let members = self.generator.members(b.kind(u));
    let tag = b.emit(Kind::Int, Op::UnionTag(u));
    let mut results: Vec<(BlockId, Var)> = Vec::with_capacity(members.len());
    for (i, kind) in members.iter().enumerate() {
      // The last member needs no check: it's what's left.
      let next = if i + 1 < members.len() {
        let index = b.emit(Kind::Int, Op::Int(i as i64));
        let is_this = b.emit(Kind::Bool, Op::IntEq(tag, index));
        let (this, next) = (b.block(), b.block());
        b.branch(is_this, (this, vec![]), (next, vec![]));
        b.switch_to(this);
        Some(next)
      } else {
        None
      };
      let member = b.emit(*kind, Op::UnionMember(u, i));
      match case(self, b, member, i)? {
        Some(result) => results.push((b.current(), result)),
        None => b.terminate(super::Terminator::Abort),
      }
      if let Some(next) = next {
        b.switch_to(next);
      }
    }
    let results = self.arriving(b, results);
    if results.is_empty() {
      return Ok(self.never_value(b));
    }
    // Members may give different kinds (`x + x` on a number or a string): a union of them.
    let kind = results
      .iter()
      .map(|(_, v)| b.kind(*v))
      .reduce(|a, k| self.generator.join_or_union(a, k))
      .ok_or_else(|| {
        "LLVM backend: no case of this `match` matches any of its kinds".to_string()
      })?;
    let join = b.block();
    let result = b.block_param(join, kind, None);
    for (end, v) in results {
      b.switch_to(end);
      let v = self.coerce(b, v, kind)?;
      b.jump(join, vec![v]);
    }
    b.switch_to(join);
    Ok(result)
  }

  /// Whether a value of kind `from` can be put into a field declared to be `to`: as
  /// `fits_in` says, or when it's a struct with a narrower layout than the field's own (a
  /// `Box { value: Option::None }` where a `Box<Option<number>>` goes), or an array of them.
  fn goes_in(&self, from: Kind, to: Kind) -> bool {
    if self.fits_in(from, to) {
      return true;
    }
    match (from, to) {
      // A number into a field of another number type (`number`, an f64).
      _ if from.is_number() && to.is_number() => from != to,
      (_, Kind::Union(_)) if from.is_number() => self.can_coerce(from, to),
      (Kind::Array(have), Kind::Array(want)) => {
        match (
          self.generator.array_elem(have),
          self.generator.array_elem(want),
        ) {
          (Some(h), Some(w)) => h != w && self.goes_in(h, w),
          _ => false,
        }
      }
      (Kind::Object(_) | Kind::Union(_), _) => from != to && self.can_coerce(from, to),
      (Kind::Task(_), Kind::Task(_)) | (Kind::Boxed(_), Kind::Boxed(_)) => {
        from != to && self.can_coerce(from, to)
      }
      _ => false,
    }
  }

  /// Whether a value of kind `from` can be put into `to` by `coerce`: `to` is a union
  /// holding every kind `from` may be.
  fn fits_in(&self, from: Kind, to: Kind) -> bool {
    // `k` goes into `t` as it is, or boxed.
    let fits_one = |k: Kind, t: Kind| {
      k == t || matches!(t, Kind::Boxed(id) if self.generator.box_inner(id) == k)
    };
    match (from, to) {
      (Kind::Array(have), Kind::Array(want)) => {
        have != want
          && match (
            self.generator.array_elem(have),
            self.generator.array_elem(want),
          ) {
            (None, _) => true,
            (Some(h), Some(w)) => self.fits_in(h, w),
            (Some(_), None) => false,
          }
      }
      (Kind::Map(_), Kind::Map(_)) => from != to && self.can_coerce(from, to),
      (_, Kind::Boxed(_)) => fits_one(from, to),
      (_, Kind::Union(_)) => {
        let members = self.generator.members(to);
        self
          .generator
          .members(from)
          .iter()
          .all(|k| members.iter().any(|t| fits_one(*k, *t)))
      }
      _ => false,
    }
  }

  /// `v` as a value of `kind`, which it must join with: unchanged, or put into a union.
  fn coerce(&mut self, b: &mut FunctionBuilder, v: Var, kind: Kind) -> Result<Var, String> {
    let from = b.kind(v);
    // A number into another number type's place (`number`, which takes any).
    if from != kind && from.is_number() && kind.is_number() {
      return self.convert_number(b, v, kind);
    }
    if let (Kind::Task(_), Kind::Task(_)) = (from, kind) {
      if from != kind && self.can_coerce(from, kind) {
        return self.convert_task(b, v, kind);
      }
    }
    if let (Kind::Boxed(_), Kind::Boxed(_)) = (from, kind) {
      if from != kind && self.can_coerce(from, kind) {
        return self.convert_box(b, v, kind);
      }
    }
    // An array into one whose elements are a wider union (`[Json::Null]` as `[Json]`): a
    // new array, each element converted.
    if let (Kind::Array(have), Kind::Array(want)) = (from, kind) {
      if have != want {
        // Elements that don't go into the wanted kind as they are (maps of another kind,
        // structs with narrower fields): each converted.
        if let (Some(h), Some(w)) = (
          self.generator.array_elem(have),
          self.generator.array_elem(want),
        ) {
          if h != w && !(matches!(w, Kind::Union(_)) && self.fits_in(h, w)) {
            return self.convert_array(b, v, h, want);
          }
        }
        let empty = b.emit(
          kind,
          Op::MakeArray {
            arr: want,
            elems: Vec::new(),
          },
        );
        // `[]` itself: nothing to convert, so the empty array of the wanted kind is it.
        // (Only the literal: a variable whose kind says it holds nothing may be a loop's
        // accumulator, whose kind is widened once its body shows what it holds.)
        let literal =
          matches!(b.defined_by(v), Some(Op::MakeArray { elems, .. }) if elems.is_empty());
        if literal && self.generator.array_elem(have).is_none() {
          return Ok(empty);
        }
        return Ok(b.emit(kind, Op::ArrayJoin(v, empty)));
      }
    }
    if let (Kind::Channel(_), Kind::Channel(_)) = (from, kind) {
      if from != kind && self.generator.channel_carries(from).is_none() {
        return Ok(b.emit(kind, Op::Channel(super::ChannelOp::As, vec![v])));
      }
    }
    if let (Kind::Map(_), Kind::Map(_)) = (from, kind) {
      return if from == kind {
        Ok(v)
      } else {
        self.convert_map(b, v, kind)
      };
    }
    // A struct value into the box that holds such values.
    if let Kind::Boxed(id) = kind {
      if from == self.generator.box_inner(id) {
        return Ok(b.emit(
          kind,
          Op::MakeBox {
            boxed: id,
            value: v,
          },
        ));
      }
    }
    // A struct into the struct of its name whose fields are wider (`Result::Ok` of a
    // `Request` for one of a `Request | Response`): rebuilt, each field converted.
    if let (Kind::Object(_), Kind::Object(shape)) = (from, kind) {
      if from != kind && self.rebuilt_member(from, kind).is_some() {
        let mut fields = Vec::new();
        for (field, field_kind) in self.generator.shape(shape).fields {
          let f = self.read_field(b, v, &field)?;
          fields.push(self.coerce(b, f, field_kind)?);
        }
        return Ok(b.emit(kind, Op::MakeObject { shape, fields }));
      }
    }
    // A union of such structs (`Result::Ok` of a `Cat`, or one of a `Dog`) into the
    // wider one (one of a `Cat | Dog`): each member converted.
    if let (Kind::Union(_), Kind::Object(_)) = (from, kind) {
      if self.can_coerce(from, kind) {
        return self.switch_on_union(b, v, |lowerer, b, member, _| {
          lowerer.coerce(b, member, kind)
        });
      }
    }
    let Kind::Union(union) = kind else {
      return Ok(v);
    };
    if from == kind {
      return Ok(v);
    }
    if let Kind::Union(_) = from {
      // A smaller union: re-tag each member it may hold.
      return self.switch_on_union(b, v, |lowerer, b, member, _| {
        lowerer.coerce(b, member, kind)
      });
    }
    let members = self.generator.members(kind);
    let boxed_member = members
      .iter()
      .position(|k| matches!(k, Kind::Boxed(id) if self.generator.box_inner(*id) == from));
    // A number into a union of another type of number: that member.
    let number_member = members
      .iter()
      .position(|k| from.is_number() && k.is_number());
    // An array or map where the union's holds more (`[]`, `[n]`, `[:]`): made one of those
    // first.
    let holding_member = self.generator.holding_member(from, &members);
    let (member, v) = match (members.iter().position(|k| *k == from), boxed_member) {
      (Some(m), _) => (m, v),
      (None, _) if number_member.is_some() => {
        let m = number_member.unwrap_or_default();
        (m, self.convert_number(b, v, members[m])?)
      }
      (None, _) if holding_member.is_some() => {
        let m = holding_member.unwrap_or_default();
        (m, self.coerce(b, v, members[m])?)
      }
      // A struct value whose union member is its box.
      (None, Some(m)) => {
        let boxed = self.coerce(b, v, members[m])?;
        (m, boxed)
      }
      // An object of a member's name whose fields are narrower (`Result::Err` holding some
      // of an enum's variants, for one holding any): that member, each field converted.
      (None, None) => {
        let (target, shape) = self
          .rebuilt_member(from, kind)
          .ok_or_else(|| format!("LLVM backend: {} isn't one of the kinds of {}", from, kind))?;
        let mut fields = Vec::new();
        for (field, field_kind) in self.generator.shape(shape).fields {
          let f = self.read_field(b, v, &field)?;
          fields.push(self.coerce(b, f, field_kind)?);
        }
        let rebuilt = b.emit(target, Op::MakeObject { shape, fields });
        let m = members
          .iter()
          .position(|k| *k == target)
          .ok_or_else(|| format!("LLVM backend: {} isn't one of the kinds of {}", from, kind))?;
        (m, rebuilt)
      }
    };
    Ok(b.emit(
      kind,
      Op::MakeUnion {
        union,
        member,
        value: v,
      },
    ))
  }

  /// Whether `from` goes into `to` as a struct whose fields are wider: one struct, or a
  /// union of them (`Result::Ok` of a `Cat` into one of a `Cat | Dog`).
  fn widens_to(&self, from: Kind, to: Kind) -> bool {
    matches!(to, Kind::Object(_))
      && matches!(from, Kind::Object(_) | Kind::Union(_))
      && self.can_coerce(from, to)
  }

  /// Whether [`Lowerer::coerce`] can make a value of kind `from` into one of kind `to`.
  /// The kind two arrays or objects that differ only in their numbers' types both
  /// convert to, for comparing them.
  fn common_kind(&self, a: Kind, b: Kind) -> Option<Kind> {
    match (a, b) {
      (Kind::Array(x), Kind::Array(y)) => {
        let (ex, ey) = (self.generator.array_elem(x)?, self.generator.array_elem(y)?);
        let elem = if ex == ey {
          ex
        } else if ex.is_number() && ey.is_number() {
          Kind::Number
        } else {
          self.common_kind(ex, ey)?
        };
        Some(Kind::Array(self.generator.intern_array(Some(elem))))
      }
      (Kind::Object(_), Kind::Object(shape)) => {
        let numbers_only = |x: Kind, y: Kind| x == y || (x.is_number() && y.is_number());
        let (Kind::Object(sa), sb) = (a, self.generator.shape(shape)) else {
          return None;
        };
        let sa = self.generator.shape(sa);
        let same = sa.name == sb.name
          && sa.fields.len() == sb.fields.len()
          && sa
            .fields
            .iter()
            .zip(&sb.fields)
            .all(|((n, x), (m, y))| n == m && numbers_only(*x, *y));
        if !same {
          return None;
        }
        let fields = sa
          .fields
          .iter()
          .zip(&sb.fields)
          .map(|((n, x), (_, y))| (n.clone(), if x == y { *x } else { Kind::Number }))
          .collect();
        Some(Kind::Object(self.generator.intern_shape(Shape {
          name: sa.name.clone(),
          fields,
        })))
      }
      _ => None,
    }
  }

  fn can_coerce(&self, from: Kind, to: Kind) -> bool {
    if from == to || (from.is_number() && to.is_number()) {
      return true;
    }
    match (from, to) {
      (Kind::Array(_), Kind::Array(_)) => true,
      (Kind::Boxed(x), Kind::Boxed(y)) => {
        if self.coercing.borrow().contains(&(from, to)) {
          return true;
        }
        self.coercing.borrow_mut().push((from, to));
        let (x, y) = (self.generator.box_inner(x), self.generator.box_inner(y));
        let fits = self.rebuilt_member(x, y).is_some();
        self.coercing.borrow_mut().pop();
        fits
      }
      (Kind::Task(x), Kind::Task(y)) => {
        let (x, y) = (self.generator.task_result(x), self.generator.task_result(y));
        x != y && self.can_coerce(x, y)
      }
      (Kind::Map(_), Kind::Map(_)) => {
        match (self.generator.map_parts(from), self.generator.map_parts(to)) {
          (None, _) => true,
          (Some((k, v)), Some((wk, wv))) => self.can_coerce(k, wk) && self.can_coerce(v, wv),
          (Some(_), None) => false,
        }
      }
      // A channel that doesn't say what it carries (`channel()`'s), where one that does goes.
      (Kind::Channel(_), Kind::Channel(_)) => self.generator.channel_carries(from).is_none(),
      (Kind::Object(_), Kind::Object(_)) => self.rebuilt_member(from, to).is_some(),
      (Kind::Union(_), Kind::Object(_)) => self
        .generator
        .members(from)
        .into_iter()
        .all(|m| self.can_coerce(m, to)),
      (_, Kind::Boxed(id)) => self.generator.box_inner(id) == from,
      (Kind::Union(_), Kind::Union(_)) => self
        .generator
        .members(from)
        .into_iter()
        .all(|m| self.can_coerce(m, to)),
      (_, Kind::Union(_)) => {
        let members = self.generator.members(to);
        members.contains(&from)
          || self.generator.holding_member(from, &members).is_some()
          || (from.is_number() && members.iter().any(|k| k.is_number()))
          || members
            .iter()
            .any(|k| matches!(k, Kind::Boxed(id) if self.generator.box_inner(*id) == from))
          || self.rebuilt_member(from, to).is_some()
      }
      _ => false,
    }
  }

  /// A call to version `func`, remembering its result as provisional if `ret` is assumed.
  fn emit_call(
    &mut self,
    b: &mut FunctionBuilder,
    func: String,
    args: Vec<Var>,
    ret: Kind,
    assumed: bool,
  ) -> Var {
    if assumed && self.without_recursion.as_ref() == Some(&func) {
      b.terminate(super::Terminator::Abort);
      return self.never_value(b);
    }
    let blocking = func.ends_with(BLOCKING);
    let v = b.emit(
      ret,
      Op::Call {
        func: func.clone(),
        args,
      },
    );
    if assumed {
      if let Some(provisional) = self.provisional.last_mut() {
        provisional.insert(v, func);
      }
    } else if self.endings.contains(&func) {
      b.terminate(super::Terminator::Abort);
      return self.never_value(b);
    }
    match blocking {
      true => self.done_task(b, v),
      false => v,
    }
  }

  /// The kind `then_v` and `else_v` share at a join. If they can't share one but one of
  /// them is a recursive call whose kind was only assumed, it takes the other's kind (a
  /// recursive branch has the base case's kind), and the assumption is updated: the
  /// version is lowered again if its real kind turns out different.
  fn join_branches(&mut self, b: &mut FunctionBuilder, then_v: Var, else_v: Var) -> Option<Kind> {
    let (a, c) = (b.kind(then_v), b.kind(else_v));
    if let Some(k) = self.generator.join_kinds(a, c) {
      return Some(k);
    }
    let provisional = self.provisional.last()?;
    let (guess, other) = match (provisional.get(&then_v), provisional.get(&else_v)) {
      (Some(func), None) => (func.clone(), c),
      (None, Some(func)) => (func.clone(), a),
      _ => return None,
    };
    let var = if provisional.contains_key(&then_v) {
      then_v
    } else {
      else_v
    };
    b.set_kind(var, other);
    self.assumed.insert(guess, other);
    Some(other)
  }

  /// `join_branches`, or else a union of the two kinds (a branch reading a mixed array's
  /// element joined with one that doesn't, say).
  /// Lowering goes on after a `break` in a block nothing reaches: a stand-in value there,
  /// which branches joining leave out (`arriving`).
  fn never_value(&mut self, b: &mut FunctionBuilder) -> Var {
    let dead = b.block();
    b.switch_to(dead);
    let v = b.emit(Kind::Number, Op::Number(0.0));
    self.nevers.insert(v);
    v
  }

  /// The branch results that arrive where branches join: one that never does (it
  /// `break`s) has its block end there, never reached.
  fn arriving(
    &mut self,
    b: &mut FunctionBuilder,
    results: Vec<(BlockId, Var)>,
  ) -> Vec<(BlockId, Var)> {
    let (never, arriving): (Vec<_>, Vec<_>) = results
      .into_iter()
      .partition(|(_, v)| self.nevers.contains(v));
    for (end, _) in never {
      b.switch_to(end);
      b.terminate(super::Terminator::Abort);
    }
    arriving
  }

  fn join_or_union_branches(&mut self, b: &mut FunctionBuilder, then_v: Var, else_v: Var) -> Kind {
    let (a, c) = (b.kind(then_v), b.kind(else_v));
    self
      .join_branches(b, then_v, else_v)
      .unwrap_or_else(|| self.generator.join_or_union(a, c))
  }

  fn expect_kind(
    &mut self,
    b: &mut FunctionBuilder,
    idx: &TypedDatabaseIdx,
    scope: &Scope,
    kind: Kind,
  ) -> Result<Var, String> {
    let v = self.expr(b, idx, scope)?;
    if b.kind(v) == kind {
      Ok(v)
    } else if b.kind(v).is_number() && kind.is_number() {
      // A number where another type of number goes: as `number` (an `f64`) takes any.
      self.convert_number(b, v, kind)
    } else {
      Err(format!(
        "LLVM backend: this position expects {}, but {} was produced",
        kind,
        b.kind(v)
      ))
    }
  }

  /// An object literal or struct instance: fields evaluated in source order, laid out
  /// sorted by name. A struct instance's values are put in the kinds its fields are
  /// declared to have, where that's a union holding the value's kind, or a wider layout of
  /// the same struct: so every instance of the struct shares one layout.
  fn object(
    &mut self,
    b: &mut FunctionBuilder,
    of_struct: Option<(&String, &[FieldKind])>,
    fields: &[(&String, &TypedDatabaseIdx)],
    scope: &Scope,
  ) -> Result<Var, String> {
    let mut vals = Vec::with_capacity(fields.len());
    for (name, value) in fields {
      let mut v = self.expr(b, value, scope)?;
      // A field that never arrives (`Result::Ok(fail()?)`): nor does the object.
      if self.nevers.contains(&v) {
        return Ok(v);
      }
      let declared = of_struct
        .and_then(|(_, kinds)| kinds.iter().find(|(n, _)| n == *name))
        .and_then(|(_, k)| *k);
      if let Some(to) = declared.filter(|to| self.goes_in(b.kind(v), *to)) {
        v = self.coerce(b, v, to)?;
      }
      vals.push(((*name).clone(), v));
    }
    Ok(self.make_object(b, of_struct.map(|(n, _)| n.as_str()), vals))
  }

  /// An object of the fields `written`, and the others that `base` has.
  fn object_from(
    &mut self,
    b: &mut FunctionBuilder,
    base: Var,
    written: &[(String, Var)],
  ) -> Result<Var, String> {
    match b.kind(base) {
      Kind::Boxed(id) => {
        let inner = b.emit(self.generator.box_inner(id), Op::Unbox(base));
        self.object_from(b, inner, written)
      }
      Kind::Union(_) => self.switch_on_union(b, base, |lowerer, b, member, _| {
        lowerer.object_from(b, member, written)
      }),
      Kind::Object(shape) => {
        let mut vals = Vec::new();
        for (index, (name, kind)) in self.generator.shape(shape).fields.iter().enumerate() {
          if !written.iter().any(|(n, _)| n == name) {
            vals.push((name.clone(), b.emit(*kind, Op::Field(base, index))));
          }
        }
        vals.extend(written.iter().cloned());
        Ok(self.make_object(b, None, vals))
      }
      kind => Err(format!("LLVM backend: {} has no fields to give", kind)),
    }
  }

  /// An object of fields already lowered: an instance of struct `struct_name`, or a plain
  /// object.
  fn make_object(
    &mut self,
    b: &mut FunctionBuilder,
    struct_name: Option<&str>,
    mut vals: Vec<(String, Var)>,
  ) -> Var {
    vals.sort_by(|a, b| crate::llvm::kinds::field_order(&a.0, &b.0));
    let shape = self.generator.intern_shape(Shape {
      name: struct_name.map(str::to_string),
      fields: vals.iter().map(|(n, v)| (n.clone(), b.kind(*v))).collect(),
    });
    b.emit(
      Kind::Object(shape),
      Op::MakeObject {
        shape,
        fields: vals.into_iter().map(|(_, v)| v).collect(),
      },
    )
  }

  /// The kind of a value of type `ty`, or of a union, of the members that have one: a
  /// member with no kind (`Result::Err` of an unknown error) is never a value made.
  fn kind_of_possible(&self, ty: &Ty) -> Option<Kind> {
    if let Some(kind) = self.generator.kind_from_ty(ty) {
      return Some(kind);
    }
    let Ty::Union(_) = ty else {
      return None;
    };
    ty.members()
      .iter()
      .filter_map(|m| self.generator.kind_from_ty(m))
      .reduce(|a, b| self.generator.join_or_union(a, b))
  }

  /// A call into C (docs/design/ffi.md): each parameter as C takes it, and what comes back
  /// (the result, then the `out`s) made a Duckstruct value. A handle given is looked up in
  /// the runtime's table, and one a `take` is on taken out of it, after the others are
  /// looked up; one that's been taken stops the program. A string or a handle that comes
  /// back as NULL stops it too, but for an `Option`, whose `None` that is.
  #[allow(clippy::too_many_arguments)]
  fn foreign(
    &mut self,
    b: &mut FunctionBuilder,
    symbol: &str,
    args: &[ForeignArg],
    ret: hir::CType,
    ret_ty: &Ty,
    ty: &Ty,
    through: Option<&TypedDatabaseIdx>,
    scope: &Scope,
  ) -> Result<Var, String> {
    use hir::{CType, ForeignMode};
    // Through a C function pointer: the address it holds, first.
    let address = match through {
      Some(pointer) => {
        let pointer = self.expr(b, pointer, scope)?;
        Some(self.address_of(b, pointer)?)
      }
      None => None,
    };
    let mut vars: Vec<Option<(Var, CType, bool)>> = vec![None; args.len()];
    let mut copies: Vec<Var> = Vec::new();
    // The handles taken last, so a lookup of one given twice finds it still there.
    for taking in [false, true] {
      for (i, arg) in args.iter().enumerate() {
        let Some(value) = arg.value else {
          continue;
        };
        if (arg.mode == ForeignMode::Take) != taking {
          continue;
        }
        let v = self.expr(b, &value, scope)?;
        if let CType::Callback(index) = arg.c {
          // A function value as a C function pointer, and its captures for the `context`.
          let (address, context) = self.callback_arg(b, v, index, arg, symbol)?;
          vars[i] = Some((address, arg.c, false));
          if let Some(context) = context {
            if let Some(at) = args.iter().position(|a| a.c == CType::Context) {
              vars[at] = Some((context, CType::Context, false));
            }
          }
          continue;
        }
        // An `Option<string>`: a copy of the text for the call, or NULL for `None`, so
        // what it holds needn't outlive the `Option`. It's freed once the call returns.
        if arg.c == CType::OptionalText {
          let copy = self.optional_text_copy(b, v)?;
          vars[i] = Some((copy, CType::OptionalPtr, false));
          copies.push(copy);
          continue;
        }
        let v = self.as_c(b, v, arg, symbol)?;
        vars[i] = Some((v, arg.c, false));
      }
    }
    // Callbacks C may call while this call runs, on this thread; and one C keeps is called
    // on a thread that gave one to keep.
    let lends = args.iter().any(
      |a| matches!(a.c, CType::Callback(i) if !self.generator.tycheck().hir_db.callback(i).keep),
    );
    if args.iter().any(
      |a| matches!(a.c, CType::Callback(i) if self.generator.tycheck().hir_db.callback(i).keep),
    ) {
      b.emit_void(Op::Foreign {
        symbol: "ds_ffi_kept_here".to_string(),
        args: vec![],
        ret: CType::Nothing,
      });
    }
    if lends {
      self.lend(b, 1);
    }
    let mut slots = Vec::new();
    for (i, arg) in args.iter().enumerate() {
      if arg.mode == ForeignMode::Out && arg.c == CType::Struct {
        // Memory for C to fill, its address given as the struct's.
        let field = self.c_field_of(&arg.ty)?;
        let (size, align) = self.c_size(&field)?;
        let memory = b.emit(Kind::Int, Op::CMemory { size, align });
        vars[i] = Some((memory, arg.c, false));
        slots.push((memory, arg));
      } else if arg.mode == ForeignMode::Out {
        let slot = b.emit(Kind::Int, Op::ForeignSlot(arg.c));
        vars[i] = Some((slot, arg.c, true));
        slots.push((slot, arg));
      }
    }
    let call = match address {
      Some(address) => Op::ForeignThrough {
        address,
        symbol: symbol.to_string(),
        args: vars.into_iter().flatten().collect(),
        ret,
      },
      None => Op::Foreign {
        symbol: symbol.to_string(),
        args: vars.into_iter().flatten().collect(),
        ret,
      },
    };
    let raw = match ret {
      CType::Nothing | CType::Str | CType::Bytes | CType::Array(_) | CType::HandleId => {
        b.emit_void(call);
        None
      }
      c => Some(b.emit(foreign_kind(c), call)),
    };
    if lends {
      self.lend(b, -1);
    }
    for copy in copies {
      use tycheck::typed_hir::NumTy;
      let address = b.emit(Kind::number(NumTy::U64), Op::SameBits(copy));
      b.emit_void(Op::Foreign {
        symbol: "ds_ffi_free".to_string(),
        args: vec![(address, CType::Num(NumTy::U64), false)],
        ret: CType::Nothing,
      });
    }
    let result = match raw {
      Some(raw) => Some(self.out_of_c(b, raw, ret, ret_ty, symbol, None)?),
      None => None,
    };
    let mut outs = Vec::with_capacity(slots.len());
    for (slot, arg) in slots {
      if arg.c == CType::Struct {
        let field = self.c_field_of(&arg.ty)?;
        let kind = self
          .generator
          .kind_from_ty(&arg.ty)
          .ok_or_else(|| format!("LLVM backend: `{}` gives a `{}`", symbol, arg.ty.written()))?;
        let what = format!(
          "the C function `{}` gave in its `out` `{}`",
          symbol, arg.name
        );
        outs.push(self.c_load(b, slot, 0, &field, kind, &what)?);
        continue;
      }
      let raw = b.emit(foreign_kind(arg.c), Op::ForeignLoad(slot, arg.c));
      let given = format!("the C function `{}` gave its `out` `{}`", symbol, arg.name);
      outs.push(self.out_of_c(b, raw, arg.c, &arg.ty, symbol, Some(&given))?);
    }
    match (result, outs.len()) {
      (None, 0) => Ok(b.emit(Kind::Number, Op::Number(0.0))),
      (Some(result), 0) => Ok(result),
      (None, 1) => Ok(outs[0]),
      (result, _) => {
        let Ty::Tuple(tys) = ty else {
          return Err(format!(
            "LLVM backend: `{}` gives a `{}`",
            symbol,
            ty.written()
          ));
        };
        let mut fields = Vec::with_capacity(tys.len());
        for (i, (mut v, t)) in result.into_iter().chain(outs).zip(tys).enumerate() {
          if let Some(to) = self
            .generator
            .kind_from_ty(t)
            .filter(|to| self.goes_in(b.kind(v), *to))
          {
            v = self.coerce(b, v, to)?;
          }
          fields.push((i.to_string(), v));
        }
        Ok(self.make_object(b, Some(crate::llvm::kinds::TUPLE), fields))
      }
    }
  }

  /// Counts this thread's C calls given callbacks up or down by `by`.
  fn lend(&mut self, b: &mut FunctionBuilder, by: i64) {
    use tycheck::typed_hir::{Num, NumTy};
    let by = b.emit(Kind::number(NumTy::I64), Op::NumConst(Num::Int(by as _)));
    b.emit_void(Op::Foreign {
      symbol: "ds_ffi_lend".to_string(),
      args: vec![(by, hir::CType::Num(NumTy::I64), false)],
      ret: hir::CType::Nothing,
    });
  }

  /// The function value `f`, given to the C function `symbol` as its parameter `arg`, a
  /// C function pointer of callback signature `index`: the address of its trampoline, and
  /// what's for its `context`, if it takes one (a box of its captures, or 0 for none).
  fn callback_arg(
    &mut self,
    b: &mut FunctionBuilder,
    f: Var,
    index: u32,
    arg: &ForeignArg,
    symbol: &str,
  ) -> Result<(Var, Option<Var>), String> {
    let sig = self.generator.tycheck().hir_db.callback(index).clone();
    let Kind::Func(shape_id) = b.kind(f) else {
      return Err(format!(
        "the function given to `{}` as `{}` isn't one function, known where it's given: C is given one function's address",
        symbol, arg.name
      ));
    };
    let shape = self.generator.func_shape(shape_id);
    if !shape.captures.is_empty() && !sig.has_context() {
      let names: Vec<String> = shape
        .captures
        .iter()
        .map(|(n, _)| format!("`{}`", n))
        .collect();
      return Err(format!(
        "the function given to `{}` as `{}` captures {}, which C has nowhere to keep: give it a function that captures nothing, or declare a `context` for C to hand back",
        symbol,
        arg.name,
        names.join(", ")
      ));
    }
    let tycheck = self.generator.tycheck();
    if let TypedExpr::FunctionDef(fd) = tycheck.ty_db.expr(&shape.def) {
      if tycheck.ty_db.contains_await(&fd.body) {
        return Err(format!(
          "the function given to `{}` as `{}` awaits, but C waits for a callback to return: a callback can't wait",
          symbol, arg.name
        ));
      }
    }
    let name = self.trampoline(shape_id, index, &arg.ty, symbol, &arg.name)?;
    let address = b.emit(Kind::Int, Op::CallbackAddress(name));
    if !sig.has_context() {
      return Ok((address, None));
    }
    if shape.captures.is_empty() {
      return Ok((address, Some(b.emit(Kind::Int, Op::Int(0)))));
    }
    let Kind::Boxed(boxed) = self.generator.value_box(b.kind(f)) else {
      return Err("LLVM backend: a callback's captures without a box".to_string());
    };
    let captures = b.emit(Kind::Boxed(boxed), Op::MakeBox { boxed, value: f });
    if sig.keep {
      b.emit_void(Op::KeepCallback(captures));
    }
    Ok((address, Some(captures)))
  }

  /// The function C calls for the function value of shape `shape_id` given as a C
  /// function pointer of callback signature `index`, of type `ty` (its Duckstruct
  /// function type): it converts what C gives, calls the function, and converts what it
  /// gives back. Lowered the first time; its LLVM name.
  fn trampoline(
    &mut self,
    shape_id: usize,
    index: u32,
    ty: &Ty,
    symbol: &str,
    param: &str,
  ) -> Result<String, String> {
    use hir::CType;
    if let Some(name) = self.trampolines.get(&(shape_id, index)) {
      return Ok(name.clone());
    }
    let sig = self.generator.tycheck().hir_db.callback(index).clone();
    let shape = self.generator.func_shape(shape_id);
    let name = format!("ds_callback_{}_{}", shape_id, index);
    self.trampolines.insert((shape_id, index), name.clone());
    let (param_tys, ret_ty) = match ty {
      Ty::Function { params, ret } => (
        params.clone(),
        ret.as_deref().cloned().unwrap_or(Ty::Generic),
      ),
      _ => (Vec::new(), Ty::Generic),
    };
    let raw_kind = |c: CType| match c {
      CType::Num(t) => Kind::number(t),
      CType::Bool => Kind::Bool,
      _ => Kind::Int,
    };
    let ret_kind = match sig.ret {
      CType::Nothing => Kind::Int,
      c => raw_kind(c),
    };
    let what = format!("the callback given to `{}` as `{}`", symbol, param);
    let func = self.in_own_function(|this| -> Result<Function, String> {
      let mut b = FunctionBuilder::new(name.clone(), ret_kind);
      let raws: Vec<Var> = sig
        .params
        .iter()
        .map(|c| b.param(raw_kind(*c), None))
        .collect();
      // C calls it only while it's C's to call.
      let kept = b.emit(Kind::Bool, Op::Bool(sig.keep));
      let ok = b.emit(
        Kind::Bool,
        Op::Foreign {
          symbol: "ds_ffi_called_back".to_string(),
          args: vec![(kept, CType::Bool, false)],
          ret: CType::Bool,
        },
      );
      let (fine, wrong) = (b.block(), b.block());
      b.branch(ok, (fine, vec![]), (wrong, vec![]));
      b.switch_to(wrong);
      let message = if sig.keep {
        format!(
          "C called {} on a thread that didn't give C one to keep: Duckstruct's values aren't shared between threads",
          what
        )
      } else {
        format!(
          "C called {} after the call it was given to returned, or on another thread: declare it `keep` if C keeps it",
          what
        )
      };
      this.fail(&mut b, &[Piece::Text(&message)]);
      b.switch_to(fine);
      // The function: made again when it captures nothing, read out of its box when it does.
      let f = match sig.params.iter().position(|c| *c == CType::Context) {
        Some(at) if !shape.captures.is_empty() => {
          let Kind::Boxed(boxed) = this.generator.value_box(Kind::Func(shape_id)) else {
            return Err("LLVM backend: a callback's captures without a box".to_string());
          };
          b.emit(Kind::Func(shape_id), Op::CallbackContext(raws[at], boxed))
        }
        _ if shape.captures.is_empty() => b.emit(
          Kind::Func(shape_id),
          Op::MakeFunc {
            shape: shape_id,
            captures: Vec::new(),
          },
        ),
        _ => return Err(format!("LLVM backend: {} has captures and no `context`", what)),
      };
      let mut args = Vec::new();
      let mut tys = param_tys.iter();
      for (c, raw) in sig.params.iter().zip(&raws) {
        if *c == CType::Context {
          continue;
        }
        let t = tys.next().cloned().unwrap_or(Ty::Generic);
        args.push(this.value_from_c(&mut b, *raw, *c, &t, symbol, param, &what)?);
      }
      let result = this.call_with(&mut b, f, args, &ret_ty)?;
      let back = match sig.ret {
        CType::Nothing => b.emit(Kind::Int, Op::Int(0)),
        c => {
          let given = ForeignArg {
            name: param.to_string(),
            value: None,
            c,
            mode: hir::ForeignMode::In,
            type_name: String::new(),
            ty: ret_ty.clone(),
          };
          this.as_c(&mut b, result, &given, symbol)?
        }
      };
      b.ret(back);
      Ok(b.finish())
    })?;
    self
      .c_functions
      .insert(name.clone(), (sig.params.clone(), sig.ret));
    self.source_names.insert(name.clone(), what.clone());
    self.functions.push(func);
    Ok(name)
  }

  /// What C gave a function it calls (a callback, or an export) as `param`: `raw`, of the C
  /// type `c`, made a value of the type `t`.
  #[allow(clippy::too_many_arguments)]
  fn value_from_c(
    &mut self,
    b: &mut FunctionBuilder,
    raw: Var,
    c: hir::CType,
    t: &Ty,
    symbol: &str,
    param: &str,
    what: &str,
  ) -> Result<Var, String> {
    use hir::CType;
    match c {
      CType::Num(_) | CType::Bool => Ok(raw),
      CType::Struct => {
        let field = self.c_field_of(t)?;
        let kind = self
          .generator
          .kind_from_ty(t)
          .ok_or_else(|| format!("LLVM backend: {} is given a `{}`", what, t.written()))?;
        let zero = b.emit(Kind::Int, Op::Int(0));
        let null = b.emit(Kind::Bool, Op::IntEq(raw, zero));
        let (none, some) = (b.block(), b.block());
        b.branch(null, (none, vec![]), (some, vec![]));
        b.switch_to(none);
        let message = format!("C gave {} NULL for a struct", what);
        self.fail(b, &[Piece::Text(&message)]);
        b.switch_to(some);
        self.c_load(b, raw, 0, &field, kind, what)
      }
      c => {
        let given = format!("C gave the parameter `{}` of {}", param, what);
        self.out_of_c(b, raw, c, t, symbol, Some(&given))
      }
    }
  }

  /// `export f name(...)` (docs/design/ffi.md, phase 4): a C function named `name`, which
  /// makes what C gives values, calls the function with them, and gives C what it gives. A
  /// string is a copy C frees. One that awaits runs the scheduler until it's done.
  pub(super) fn lower_export(&mut self, export: &hir::ExportSig) -> Result<(), String> {
    use hir::CType;
    let tycheck = self.generator.tycheck();
    // A module's function is named as it's linked (`lib/db/open`).
    let own = match &export.module {
      Some(module) => hir::qualified(module, &export.name),
      None => export.name.clone(),
    };
    let def = tycheck
      .ty_db
      .defs_iter()
      .into_iter()
      .find_map(|(_, stmt)| match stmt {
        TypedStmt::FunctionDef { name, value, .. } if *name == own => Some(*value),
        _ => None,
      })
      .ok_or_else(|| {
        format!(
          "LLVM backend: the exported function `{}` isn't defined",
          export.name
        )
      })?;
    let TypedExpr::FunctionDef(fd) = tycheck.ty_db.expr(&def) else {
      return Err(format!(
        "LLVM backend: the exported `{}` isn't a function",
        export.name
      ));
    };
    let (param_tys, ret_ty) = match &fd.ty {
      Ty::Function { params, ret } => (
        params.clone(),
        ret.as_deref().cloned().unwrap_or(Ty::Generic),
      ),
      _ => (Vec::new(), Ty::Generic),
    };
    let raw_kind = |c: CType| match c {
      CType::Num(t) => Kind::number(t),
      CType::Bool => Kind::Bool,
      _ => Kind::Int,
    };
    let c_params = export.c_params();
    let ret_kind = match export.ret {
      CType::Nothing => Kind::Int,
      c => raw_kind(c),
    };
    let symbol = export.name.clone();
    let what = format!("the exported function `{}`", export.name);
    let func = self.in_own_function(|this| -> Result<Function, String> {
      let mut b = FunctionBuilder::new(symbol.clone(), ret_kind);
      let raws: Vec<Var> = c_params
        .iter()
        .map(|c| b.param(raw_kind(*c), None))
        .collect();
      this.library_lock(&mut b, true);
      let f = this.expr(&mut b, &def, &Scope::new())?;
      // Each parameter's of what C gives: bytes are two (where, and how many), and the
      // result's length is where C's last says.
      let mut rest = raws.iter().copied();
      let param_raws: Vec<Vec<Var>> = export
        .params
        .iter()
        .map(|p| {
          let n = if p.bytes.is_some() { 2 } else { 1 };
          rest.by_ref().take(n).collect()
        })
        .collect();
      let result_len = export.ret_bytes.and_then(|_| rest.next());
      // What C gives, made values; the `out`s aren't the function's parameters.
      let mut args = Vec::new();
      let mut tys = param_tys.iter();
      for (p, raw) in export.params.iter().zip(&param_raws) {
        if p.out {
          continue;
        }
        let t = tys.next().cloned().unwrap_or(Ty::Generic);
        let v = match (&p.handle, p.bytes) {
          (Some(handle), _) => this.handle_from_c(&mut b, raw[0], handle, &t, &symbol, &p.name)?,
          (None, Some(optional)) => {
            this.bytes_from_c(&mut b, raw[0], raw[1], optional, &t, &symbol, &p.name)?
          }
          (None, None) => this.value_from_c(&mut b, raw[0], p.c, &t, &symbol, &p.name, &what)?,
        };
        args.push(v);
      }
      let outer = std::mem::replace(&mut this.blocking, true);
      let result = this.call_with(&mut b, f, args, &ret_ty);
      this.blocking = outer;
      let mut result = result?;
      // C has no tasks: one that awaits runs the scheduler until it's done.
      let ret_ty = match ret_ty {
        Ty::Task(inner) => *inner,
        other => other,
      };
      if let Kind::Task(id) = b.kind(result) {
        result = b.emit(this.generator.task_result(id), Op::AwaitBlocking(result));
      }
      // With `out`s it gives its result (if it has one), then each `out`.
      let outs: Vec<(&hir::ExportParam, &Vec<Var>)> = export
        .params
        .iter()
        .zip(&param_raws)
        .filter(|(p, _)| p.out)
        .collect();
      let gives_result = export.ret != CType::Nothing;
      let (value, value_ty, out_values) = if outs.is_empty() {
        (Some(result), ret_ty.clone(), Vec::new())
      } else {
        // A tuple, of the result and the `out`s (or the one `out` alone), of one type or of
        // several (one for each `Option` member, say).
        let alone = !gives_result && outs.len() == 1;
        let tys: Vec<Ty> = if alone {
          vec![ret_ty.clone()]
        } else {
          (0..usize::from(gives_result) + outs.len())
            .map(|i| tuple_element_ty(&ret_ty, i))
            .collect()
        };
        let element = |this: &mut Self, b: &mut FunctionBuilder, i: usize| {
          if alone {
            return Ok(result);
          }
          let field = i.to_string();
          match b.kind(result) {
            Kind::Union(_) => this.switch_on_union(b, result, |this, b, member, _| {
              this.read_field(b, member, &field)
            }),
            _ => this.read_field(b, result, &field),
          }
        };
        let mut at = 0;
        let value = if gives_result {
          at = 1;
          Some(element(this, &mut b, 0)?)
        } else {
          None
        };
        let mut out_values = Vec::new();
        for i in 0..outs.len() {
          let v = element(this, &mut b, at + i)?;
          out_values.push((v, tys.get(at + i).cloned().unwrap_or(Ty::Generic)));
        }
        let value_ty = if gives_result {
          tys.first().cloned().unwrap_or(Ty::Generic)
        } else {
          Ty::Generic
        };
        (value, value_ty, out_values)
      };
      // Each `out` written where C said, unless C gave NULL.
      for ((p, raws), (v, t)) in outs.iter().zip(out_values) {
        let raw = &raws[0];
        let zero = b.emit(Kind::Int, Op::Int(0));
        let null = b.emit(Kind::Bool, Op::IntEq(*raw, zero));
        let (skip, write, after) = (b.block(), b.block(), b.block());
        b.branch(null, (skip, vec![]), (write, vec![]));
        b.switch_to(write);
        let given = match p.bytes {
          Some(optional) => this.bytes_to_c(&mut b, v, optional, raws[1])?,
          None => this.export_give(&mut b, v, p.c, &t, p.handle.as_ref(), &symbol)?,
        };
        let c = match p.c {
          CType::Num(_) | CType::Bool => p.c,
          _ => CType::Ptr,
        };
        b.emit_void(Op::CStore(*raw, 0, c, given));
        b.jump(after, vec![]);
        b.switch_to(skip);
        b.jump(after, vec![]);
        b.switch_to(after);
      }
      let back = match (export.ret, value) {
        (CType::Nothing, _) | (_, None) => b.emit(Kind::Int, Op::Int(0)),
        (_, Some(v)) if export.ret_bytes.is_some() => {
          let optional = export.ret_bytes == Some(true);
          let length = result_len.ok_or("LLVM backend: bytes given without their length")?;
          this.bytes_to_c(&mut b, v, optional, length)?
        }
        (c, Some(v)) => {
          this.export_give(&mut b, v, c, &value_ty, export.ret_handle.as_ref(), &symbol)?
        }
      };
      // What C gave back to let go of (`take`), once the function's done with it: a
      // handle's reference, or a string this library gave C.
      for (p, raws) in export.params.iter().zip(&param_raws) {
        if p.take {
          this.let_go(&mut b, raws[0], p.handle.as_ref())?;
        }
      }
      this.library_lock(&mut b, false);
      b.ret(back);
      Ok(b.finish())
    })?;
    // Bytes go back as their address.
    let ret = match export.ret {
      CType::Bytes => CType::Ptr,
      c => c,
    };
    self.c_functions.insert(symbol.clone(), (c_params, ret));
    self.source_names.insert(symbol.clone(), what);
    self.exported.insert(symbol);
    self.functions.push(func);
    Ok(())
  }

  /// What an exported function gives C, as its result or an `out`: `v`, of the type `ty`,
  /// as the C type `c`. A string is a copy C frees; a handle, a box C lets go of.
  fn export_give(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    c: hir::CType,
    ty: &Ty,
    handle: Option<&hir::ExportHandle>,
    symbol: &str,
  ) -> Result<Var, String> {
    use hir::CType;
    if let Some(handle) = handle {
      return self.handle_to_c(b, v, handle, ty);
    }
    // A copy of a string, which C frees.
    let copy = |b: &mut FunctionBuilder, text: Var| {
      b.emit(
        Kind::Int,
        Op::Foreign {
          symbol: "strdup".to_string(),
          args: vec![(text, CType::Str, false)],
          ret: CType::Ptr,
        },
      )
    };
    match c {
      CType::Str => {
        let text = self.coerce(b, v, Kind::Str)?;
        Ok(copy(b, text))
      }
      CType::OptionalText => {
        let case = |this: &mut Self, b: &mut FunctionBuilder, member: Var, _| {
          if this.field(b.kind(member), HELD).is_err() {
            return Ok(b.emit(Kind::Int, Op::Int(0)));
          }
          let value = this.read_field(b, member, HELD)?;
          let text = this.coerce(b, value, Kind::Str)?;
          Ok(copy(b, text))
        };
        match b.kind(v) {
          Kind::Union(_) => self.switch_on_union(b, v, case),
          _ => case(self, b, v, 0),
        }
      }
      c => {
        let given = ForeignArg {
          name: "the result".to_string(),
          value: None,
          c,
          mode: hir::ForeignMode::In,
          type_name: String::new(),
          ty: ty.clone(),
        };
        self.as_c(b, v, &given, symbol)
      }
    }
  }

  /// The box kind a value of the exported type `name` is kept in for C, and its value's
  /// kind: one for the type, so that what's given C and what C gives back agree.
  fn handle_box(&mut self, name: &str) -> Result<(Kind, usize), String> {
    if let Some(found) = self.handle_boxes.get(name) {
      return Ok(*found);
    }
    let ty = Ty::Instance(tycheck::typed_hir::Name::new(name), Vec::new(), None);
    let kind = self
      .generator
      .kind_from_ty(&ty)
      .ok_or_else(|| format!("LLVM backend: no kind for the exported type `{}`", name))?;
    let Kind::Boxed(boxed) = self.generator.value_box(kind) else {
      return Err(format!(
        "LLVM backend: no box for the exported type `{}`",
        name
      ));
    };
    self.handle_boxes.insert(name.to_string(), (kind, boxed));
    Ok((kind, boxed))
  }

  /// `v`, of the exported type `handle` (or an `Option` of it, `ty`), given C: a box of it,
  /// counted for C, or NULL for `None`.
  fn handle_to_c(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    handle: &hir::ExportHandle,
    ty: &Ty,
  ) -> Result<Var, String> {
    let (kind, boxed) = self.handle_box(&handle.ty)?;
    let give = |this: &mut Self, b: &mut FunctionBuilder, value: Var| -> Result<Var, String> {
      let value = if b.kind(value) == kind {
        value
      } else {
        this.coerce(b, value, kind)?
      };
      let bx = b.emit(Kind::Boxed(boxed), Op::MakeBox { boxed, value });
      Ok(b.emit(Kind::Int, Op::HandOver(bx)))
    };
    if !handle.optional {
      return give(self, b, v);
    }
    let _ = ty;
    let case = |this: &mut Self, b: &mut FunctionBuilder, member: Var, _| {
      if this.field(b.kind(member), HELD).is_err() {
        return Ok(b.emit(Kind::Int, Op::Int(0)));
      }
      let value = this.read_field(b, member, HELD)?;
      give(this, b, value)
    };
    match b.kind(v) {
      Kind::Union(_) => self.switch_on_union(b, v, case),
      _ => case(self, b, v, 0),
    }
  }

  /// What C gave an exported function as its parameter `param`, a handle of the exported
  /// type `handle`: the value in its box, C's still. NULL stops the program, or is `None`
  /// for an `Option`.
  fn handle_from_c(
    &mut self,
    b: &mut FunctionBuilder,
    raw: Var,
    handle: &hir::ExportHandle,
    ty: &Ty,
    symbol: &str,
    param: &str,
  ) -> Result<Var, String> {
    let (kind, boxed) = self.handle_box(&handle.ty)?;
    let zero = b.emit(Kind::Int, Op::Int(0));
    let null = b.emit(Kind::Bool, Op::IntEq(raw, zero));
    if !handle.optional {
      let (none, some) = (b.block(), b.block());
      b.branch(null, (none, vec![]), (some, vec![]));
      b.switch_to(none);
      let message = format!(
        "C gave `{}` NULL for its parameter `{}`, a `{}`",
        symbol, param, handle.c_name
      );
      self.fail(b, &[Piece::Text(&message)]);
      b.switch_to(some);
      return Ok(b.emit(kind, Op::CallbackContext(raw, boxed)));
    }
    // `Option::None` for NULL, else `Some` of what's in the box.
    let option = self
      .generator
      .kind_from_ty(ty)
      .ok_or_else(|| format!("LLVM backend: `{}` is given a `{}`", symbol, ty.written()))?;
    let name = option_name(ty).ok_or_else(|| {
      format!(
        "LLVM backend: `{}` is given a `{}`, not an `Option`",
        symbol,
        ty.written()
      )
    })?;
    let (none, some, after) = (b.block(), b.block(), b.block());
    let given = b.block_param(after, option, None);
    b.branch(null, (none, vec![]), (some, vec![]));
    b.switch_to(none);
    let nothing = self.option(b, &name, None, option)?;
    b.jump(after, vec![nothing]);
    b.switch_to(some);
    let value = b.emit(kind, Op::CallbackContext(raw, boxed));
    let something = self.option(b, &name, Some(value), option)?;
    b.jump(after, vec![something]);
    b.switch_to(after);
    Ok(given)
  }

  /// The bytes C gives an exported function (docs/design/ffi.md, phase 4d): the `length`
  /// at `raw`, copied, of the type `ty`. NULL is `Option::None` for an `Option` of them;
  /// else it's no bytes when the length is 0, and stops the program when it isn't.
  #[allow(clippy::too_many_arguments)]
  fn bytes_from_c(
    &mut self,
    b: &mut FunctionBuilder,
    raw: Var,
    length: Var,
    optional: bool,
    ty: &Ty,
    symbol: &str,
    param: &str,
  ) -> Result<Var, String> {
    use hir::CType;
    use tycheck::typed_hir::{Num, NumTy};
    let size = Kind::number(NumTy::U64);
    let made = |b: &mut FunctionBuilder| {
      let address = b.emit(size, Op::SameBits(raw));
      b.emit(
        Kind::Bytes,
        Op::Foreign {
          symbol: "ds_ffi_export_bytes".to_string(),
          args: vec![
            (address, CType::Num(NumTy::U64), false),
            (length, CType::Num(NumTy::U64), false),
          ],
          ret: CType::MadeBytes,
        },
      )
    };
    let zero = b.emit(Kind::Int, Op::Int(0));
    let null = b.emit(Kind::Bool, Op::IntEq(raw, zero));
    if !optional {
      let (check, ok) = (b.block(), b.block());
      b.branch(null, (check, vec![]), (ok, vec![]));
      b.switch_to(check);
      let none = b.emit(size, Op::NumConst(Num::Int(0)));
      let some = b.emit(Kind::Bool, Op::Compare(CmpOp::Ne, length, none));
      let bad = b.block();
      b.branch(some, (bad, vec![]), (ok, vec![]));
      b.switch_to(bad);
      let message = format!(
        "C gave `{}` NULL for its parameter `{}`, with a length that isn't 0",
        symbol, param
      );
      self.fail(b, &[Piece::Text(&message)]);
      b.switch_to(ok);
      return Ok(made(b));
    }
    let option = self
      .generator
      .kind_from_ty(ty)
      .ok_or_else(|| format!("LLVM backend: `{}` is given a `{}`", symbol, ty.written()))?;
    let name = option_name(ty).ok_or_else(|| {
      format!(
        "LLVM backend: `{}` is given a `{}`, not an `Option`",
        symbol,
        ty.written()
      )
    })?;
    let (none, some, after) = (b.block(), b.block(), b.block());
    let given = b.block_param(after, option, None);
    b.branch(null, (none, vec![]), (some, vec![]));
    b.switch_to(none);
    let nothing = self.option(b, &name, None, option)?;
    b.jump(after, vec![nothing]);
    b.switch_to(some);
    let value = made(b);
    let something = self.option(b, &name, Some(value), option)?;
    b.jump(after, vec![something]);
    b.switch_to(after);
    Ok(given)
  }

  /// Bytes an exported function gives C (`v`, or an `Option` of them): the address of a
  /// copy C frees, with their length written where `length` says unless it's NULL. NULL,
  /// with a length of 0, for `None`.
  fn bytes_to_c(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    optional: bool,
    length: Var,
  ) -> Result<Var, String> {
    use hir::CType;
    use tycheck::typed_hir::{Num, NumTy};
    let size = Kind::number(NumTy::U64);
    let tell = |b: &mut FunctionBuilder, n: Var| {
      let zero = b.emit(Kind::Int, Op::Int(0));
      let null = b.emit(Kind::Bool, Op::IntEq(length, zero));
      let (skip, write, after) = (b.block(), b.block(), b.block());
      b.branch(null, (skip, vec![]), (write, vec![]));
      b.switch_to(write);
      b.emit_void(Op::CStore(length, 0, CType::Num(NumTy::U64), n));
      b.jump(after, vec![]);
      b.switch_to(skip);
      b.jump(after, vec![]);
      b.switch_to(after);
    };
    let give = |this: &mut Self, b: &mut FunctionBuilder, value: Var| -> Result<Var, String> {
      let data = this.coerce(b, value, Kind::Bytes)?;
      let count = b.emit(Kind::Int, Op::BytesLen(data));
      let n = b.emit(size, Op::SameBits(count));
      let copy = b.emit(
        size,
        Op::Foreign {
          symbol: "ds_ffi_export_copy".to_string(),
          args: vec![
            (data, CType::Bytes, false),
            (n, CType::Num(NumTy::U64), false),
          ],
          ret: CType::Num(NumTy::U64),
        },
      );
      tell(b, n);
      Ok(b.emit(Kind::Int, Op::SameBits(copy)))
    };
    if !optional {
      return give(self, b, v);
    }
    let case = |this: &mut Self, b: &mut FunctionBuilder, member: Var, _| {
      if this.field(b.kind(member), HELD).is_err() {
        let none = b.emit(size, Op::NumConst(Num::Int(0)));
        tell(b, none);
        return Ok(b.emit(Kind::Int, Op::Int(0)));
      }
      let value = this.read_field(b, member, HELD)?;
      give(this, b, value)
    };
    match b.kind(v) {
      Kind::Union(_) => self.switch_on_union(b, v, case),
      _ => case(self, b, v, 0),
    }
  }

  /// The address of a copy of the text an `Option<string>` given to C holds (`strdup`'s),
  /// or 0 for `None`: the caller frees it once the call returns.
  fn optional_text_copy(&mut self, b: &mut FunctionBuilder, v: Var) -> Result<Var, String> {
    let case = |this: &mut Self, b: &mut FunctionBuilder, member: Var, _| {
      if this.field(b.kind(member), HELD).is_err() {
        return Ok(b.emit(Kind::Int, Op::Int(0)));
      }
      let value = this.read_field(b, member, HELD)?;
      let text = this.coerce(b, value, Kind::Str)?;
      Ok(b.emit(
        Kind::Int,
        Op::Foreign {
          symbol: "strdup".to_string(),
          args: vec![(text, hir::CType::Str, false)],
          ret: hir::CType::Ptr,
        },
      ))
    };
    match b.kind(v) {
      Kind::Union(_) => self.switch_on_union(b, v, case),
      _ => case(self, b, v, 0),
    }
  }

  /// What C gave an export to let go of (`take`), at `raw`, unless it's NULL: the reference
  /// to `handle`'s box C held, as its `_free` would, or else a string this library gave C,
  /// freed.
  fn let_go(
    &mut self,
    b: &mut FunctionBuilder,
    raw: Var,
    handle: Option<&hir::ExportHandle>,
  ) -> Result<(), String> {
    use tycheck::typed_hir::NumTy;
    let boxed = match handle {
      Some(handle) => Some(self.handle_box(&handle.ty)?.1),
      None => None,
    };
    let zero = b.emit(Kind::Int, Op::Int(0));
    let null = b.emit(Kind::Bool, Op::IntEq(raw, zero));
    let (skip, release, after) = (b.block(), b.block(), b.block());
    b.branch(null, (skip, vec![]), (release, vec![]));
    b.switch_to(release);
    match boxed {
      Some(boxed) => b.emit_void(Op::ReleaseHandle(raw, boxed)),
      None => {
        let address = b.emit(Kind::number(NumTy::U64), Op::SameBits(raw));
        b.emit_void(Op::Foreign {
          symbol: "ds_ffi_free".to_string(),
          args: vec![(address, hir::CType::Num(NumTy::U64), false)],
          ret: hir::CType::Nothing,
        });
      }
    }
    b.jump(after, vec![]);
    b.switch_to(skip);
    b.jump(after, vec![]);
    b.switch_to(after);
    Ok(())
  }

  /// In a library, the lock an export holds for the whole call, taken (`enter`) or given
  /// up: C may call from any thread, and one at a time runs the library's code. A program's
  /// exports (C can't load a program) take none.
  fn library_lock(&self, b: &mut FunctionBuilder, enter: bool) {
    if !self.generator.library() {
      return;
    }
    let symbol = if enter {
      "ds_library_enter"
    } else {
      "ds_library_leave"
    };
    b.emit_void(Op::Foreign {
      symbol: symbol.to_string(),
      args: Vec::new(),
      ret: hir::CType::Nothing,
    });
  }

  /// `name_free`, for the exported type `export`: C letting go of a handle it was given.
  /// NULL does nothing, as for `free`.
  pub(super) fn lower_export_free(&mut self, export: &hir::ExportTypeSig) -> Result<(), String> {
    let (_, boxed) = self.handle_box(&export.ty)?;
    let name = export.free_name();
    let mut b = FunctionBuilder::new(name.clone(), Kind::Int);
    let raw = b.param(Kind::Int, None);
    self.library_lock(&mut b, true);
    let zero = b.emit(Kind::Int, Op::Int(0));
    let null = b.emit(Kind::Bool, Op::IntEq(raw, zero));
    let (skip, release, after) = (b.block(), b.block(), b.block());
    b.branch(null, (skip, vec![]), (release, vec![]));
    b.switch_to(release);
    b.emit_void(Op::ReleaseHandle(raw, boxed));
    b.jump(after, vec![]);
    b.switch_to(skip);
    b.jump(after, vec![]);
    b.switch_to(after);
    let zero = b.emit(Kind::Int, Op::Int(0));
    self.library_lock(&mut b, false);
    b.ret(zero);
    self
      .c_functions
      .insert(name.clone(), (vec![hir::CType::Ptr], hir::CType::Nothing));
    self
      .source_names
      .insert(name.clone(), format!("`{}`", name));
    self.exported.insert(name);
    self.functions.push(b.finish());
    Ok(())
  }

  /// A `Ptr`'s or a `Buffer`'s memory (docs/design/ffi.md, phase 2). What's there is told
  /// by the kinds of the values given (a `Ptr`'s kind says what it's to), not by `elem` and
  /// `ty`: a generic body is lowered for each kind it's given, but keeps its own types.
  #[allow(clippy::too_many_arguments)]
  fn c_memory(
    &mut self,
    b: &mut FunctionBuilder,
    op: tycheck::typed_hir::CMemoryOp,
    args: &[TypedDatabaseIdx],
    _elem: &Ty,
    _ty: &Ty,
    scope: &Scope,
  ) -> Result<Var, String> {
    use tycheck::typed_hir::{CMemoryOp, Num, NumTy};
    let mut values = Vec::with_capacity(args.len());
    for arg in args {
      values.push(self.expr(b, arg, scope)?);
    }
    let first = *values
      .first()
      .ok_or("LLVM backend: C memory without what it's of")?;
    // What a `Ptr`'s operation reads or writes: what the `Ptr` is to.
    let pointed = |this: &Self, b: &FunctionBuilder| -> Result<Kind, String> {
      match this.generator.pointer_to(b.kind(first)) {
        Some(Some(kind)) => Ok(kind),
        _ => Err(format!(
          "LLVM backend: C memory through a {}, not a `Ptr` to something laid out",
          b.kind(first)
        )),
      }
    };
    match op {
      CMemoryOp::Size => {
        let field = self.c_field_of_kind(b.kind(first))?;
        let (size, _) = self.c_size(&field)?;
        Ok(b.emit(Kind::number(NumTy::I64), Op::NumConst(Num::Int(size as _))))
      }
      CMemoryOp::Buffer => {
        // Its values' memory, each byte 0, in bytes the program keeps, and a `Ptr` to
        // the first of them.
        let elem = b.kind(first);
        let field = self.c_field_of_kind(elem)?;
        let (size, _) = self.c_size(&field)?;
        let count = *values
          .get(1)
          .ok_or("LLVM backend: a `Buffer` without its count")?;
        let count = self.coerce(b, count, Kind::number(NumTy::I64))?;
        let zero = b.emit(Kind::number(NumTy::I64), Op::NumConst(Num::Int(0)));
        let below = b.emit(Kind::Bool, Op::Compare(CmpOp::Lt, count, zero));
        let done = b.block();
        let n = b.block_param(done, Kind::number(NumTy::I64), None);
        let (none, some) = (b.block(), b.block());
        b.branch(below, (none, vec![]), (some, vec![]));
        b.switch_to(none);
        b.jump(done, vec![zero]);
        b.switch_to(some);
        b.jump(done, vec![count]);
        b.switch_to(done);
        let each = b.emit(Kind::number(NumTy::I64), Op::NumConst(Num::Int(size as _)));
        let length = b.emit(Kind::number(NumTy::I64), Op::Arith(ArithOp::Mul, n, each));
        let data = b.emit(
          Kind::Bytes,
          Op::Foreign {
            symbol: "ds_ffi_zeroed".to_string(),
            args: vec![(length, hir::CType::Num(NumTy::I64), false)],
            ret: hir::CType::MadeBytes,
          },
        );
        let address = b.emit(
          Kind::number(NumTy::U64),
          Op::Foreign {
            symbol: "ds_ffi_address".to_string(),
            args: vec![(data, hir::CType::Bytes, false)],
            ret: hir::CType::Num(NumTy::U64),
          },
        );
        let pointer_kind = self.generator.pointer_kind(Some(elem));
        let start = self.make_pointer(b, address, pointer_kind);
        Ok(self.make_object(
          b,
          Some("Buffer"),
          vec![
            ("count".to_string(), n),
            ("data".to_string(), data),
            ("first".to_string(), start),
          ],
        ))
      }
      CMemoryOp::Read => {
        let kind = pointed(self, b)?;
        let field = self.c_field_of_kind(kind)?;
        let address = self.address_of(b, first)?;
        self.c_load(b, address, 0, &field, kind, "what was read through a `Ptr`")
      }
      CMemoryOp::Write => {
        let kind = pointed(self, b)?;
        let field = self.c_field_of_kind(kind)?;
        let address = self.address_of(b, first)?;
        let value = *values
          .get(1)
          .ok_or("LLVM backend: a `Ptr`'s `write` without a value")?;
        self.c_store(
          b,
          address,
          0,
          &field,
          value,
          "what was written through a `Ptr`",
        )?;
        Ok(b.emit(Kind::Number, Op::Number(0.0)))
      }
      CMemoryOp::Offset => {
        let kind = pointed(self, b)?;
        let field = self.c_field_of_kind(kind)?;
        let (size, _) = self.c_size(&field)?;
        let address = self.address_of(b, first)?;
        let n = *values
          .get(1)
          .ok_or("LLVM backend: a `Ptr`'s `offset` without a count")?;
        let n = self.coerce(b, n, Kind::number(NumTy::I64))?;
        let moved = b.emit(Kind::Int, Op::COffset(address, n, size));
        let moved = b.emit(Kind::number(NumTy::U64), Op::SameBits(moved));
        let kind = b.kind(first);
        Ok(self.make_pointer(b, moved, kind))
      }
      CMemoryOp::Start => Err("LLVM backend: `__c_start` isn't used".to_string()),
    }
  }

  /// The kind of the value in the `Some` of an `Option` of kind `option`.
  fn some_value_kind(&self, option: Kind) -> Result<Kind, String> {
    self
      .generator
      .members(option)
      .into_iter()
      .chain(std::iter::once(option))
      .find_map(|m| self.field(m, HELD).ok().map(|(_, k)| k))
      .ok_or_else(|| format!("LLVM backend: no `Some` in {}", option))
  }

  /// A `Ptr` of kind `kind` holding `address` (a `u64`).
  fn make_pointer(&mut self, b: &mut FunctionBuilder, address: Var, kind: Kind) -> Var {
    let name = match kind {
      Kind::Object(id) => self.generator.shape(id).name,
      _ => None,
    };
    self.make_object(
      b,
      Some(name.as_deref().unwrap_or("Ptr")),
      vec![("address".to_string(), address)],
    )
  }

  /// Whether a value of kind `kind` is an address: a `Ptr`, or a C function pointer.
  fn is_address_kind(&self, kind: Kind) -> bool {
    self.generator.pointer_to(kind).is_some()
      || matches!(kind, Kind::Object(id) if self
        .generator
        .shape(id)
        .name
        .is_some_and(|n| self.generator.tycheck().hir_db.c_function_type(&n)))
  }

  /// How C lays out a value of kind `kind`: a number, a `boolean`, a `Ptr` or an `Option`
  /// of one, or a `struct` of an `extern` block.
  fn c_field_of_kind(&self, kind: Kind) -> Result<hir::CField, String> {
    if self.is_address_kind(kind) {
      return Ok(hir::CField::Ptr);
    }
    match kind {
      Kind::Number => Ok(hir::CField::Num(tycheck::typed_hir::NumTy::F64)),
      Kind::Num(n) => Ok(hir::CField::Num(n)),
      Kind::Bool => Ok(hir::CField::Bool),
      Kind::Object(id) => {
        let name = self.generator.shape(id).name.unwrap_or_default();
        if self.generator.tycheck().hir_db.c_struct(&name).is_some() {
          return Ok(hir::CField::Struct(name));
        }
        Err(format!("LLVM backend: C doesn't lay out a `{}`", name))
      }
      Kind::Union(_) => {
        let members = self.generator.members(kind);
        let pointers = members.iter().all(|m| match m {
          Kind::Object(id) => {
            let shape = self.generator.shape(*id);
            shape.fields.is_empty()
              || shape
                .fields
                .iter()
                .all(|(n, k)| n == HELD && self.is_address_kind(*k))
          }
          _ => false,
        });
        if pointers {
          Ok(hir::CField::OptionalPtr)
        } else {
          Err(format!("LLVM backend: C doesn't lay out a {}", kind))
        }
      }
      other => Err(format!("LLVM backend: C doesn't lay out a {}", other)),
    }
  }

  /// How C lays out a value of `ty`: a number, a `boolean`, a `Ptr` or one that may be
  /// NULL, or a `struct` of an `extern` block.
  fn c_field_of(&self, ty: &Ty) -> Result<hir::CField, String> {
    use tycheck::typed_hir::NumTy;
    let hir = &self.generator.tycheck().hir_db;
    match ty {
      Ty::Number(n, _) if !matches!(n, NumTy::Any | NumTy::F16 | NumTy::BF16) => {
        Ok(hir::CField::Num(*n))
      }
      Ty::Boolean(_) => Ok(hir::CField::Bool),
      // A C function pointer is an address, as a `Ptr` is.
      Ty::Instance(name, _, _) if name.as_str() == "Ptr" || hir.c_function_type(name.as_str()) => {
        Ok(hir::CField::Ptr)
      }
      Ty::Instance(name, _, _) if hir.c_struct(name.as_str()).is_some() => {
        Ok(hir::CField::Struct(name.to_string()))
      }
      Ty::Union(_)
        if ty.members().iter().any(|m| self.is_some(m))
          && ty.members().iter().all(|m| match m {
            Ty::Instance(name, args, _) if name.to_string().ends_with("::Some") => {
              matches!(args.first(), Some(Ty::Instance(p, _, _))
                if p.as_str() == "Ptr" || hir.c_function_type(p.as_str()))
            }
            Ty::Instance(name, _, _) => name.to_string().ends_with("::None"),
            _ => false,
          }) =>
      {
        Ok(hir::CField::OptionalPtr)
      }
      _ => Err(format!(
        "LLVM backend: C doesn't lay out a `{}`",
        ty.written()
      )),
    }
  }

  /// The size and alignment C gives `field`.
  fn c_size(&self, field: &hir::CField) -> Result<(u64, u64), String> {
    use hir::CField;
    Ok(match field {
      CField::Num(n) => {
        let size = crate::llvm::ffi::number_size(*n);
        (size, size)
      }
      CField::Bool => (1, 1),
      CField::Ptr | CField::OptionalPtr => (8, 8),
      CField::Array(n, count) => {
        let size = crate::llvm::ffi::number_size(*n);
        (size * count, size)
      }
      CField::Struct(name) => {
        let (_, size, align) = self.c_layout(name)?;
        (size, align)
      }
    })
  }

  /// The fields of the C struct `name`, each with where it is from the struct's start, and
  /// the struct's size and alignment: each field at the next multiple of its alignment, and
  /// the size a multiple of the largest, as C lays it out.
  fn c_layout(&self, name: &str) -> Result<(Vec<CFieldAt>, u64, u64), String> {
    let fields = self
      .generator
      .tycheck()
      .hir_db
      .c_struct(name)
      .ok_or_else(|| format!("LLVM backend: `{}` isn't a C struct", name))?;
    let (mut at, mut most) = (0u64, 1u64);
    let mut laid = Vec::with_capacity(fields.len());
    for (field_name, field) in fields {
      let (size, align) = self.c_size(&field)?;
      at = at.div_ceil(align) * align;
      laid.push((field_name, at, field));
      at += size;
      most = most.max(align);
    }
    Ok((laid, at.div_ceil(most) * most, most))
  }

  /// The value laid out as `field` `offset` bytes past `address` (an `Int`), made a value of
  /// kind `kind`. An address of 0 where a `Ptr` is stops the program, saying it's `what`.
  #[allow(clippy::too_many_arguments)]
  fn c_load(
    &mut self,
    b: &mut FunctionBuilder,
    address: Var,
    offset: u64,
    field: &hir::CField,
    kind: Kind,
    what: &str,
  ) -> Result<Var, String> {
    use hir::{CField, CType};
    use tycheck::typed_hir::NumTy;
    let made = match field {
      CField::Num(n) => b.emit(Kind::number(*n), Op::CLoad(address, offset, CType::Num(*n))),
      CField::Bool => b.emit(Kind::Bool, Op::CLoad(address, offset, CType::Bool)),
      CField::Ptr | CField::OptionalPtr => {
        let raw = b.emit(Kind::Int, Op::CLoad(address, offset, CType::Ptr));
        let zero = b.emit(Kind::Int, Op::Int(0));
        let null = b.emit(Kind::Bool, Op::IntEq(raw, zero));
        let (absent, present) = (b.block(), b.block());
        b.branch(null, (absent, vec![]), (present, vec![]));
        if *field == CField::Ptr {
          b.switch_to(absent);
          self.fail(
            b,
            &[Piece::Text(&format!(
              "NULL where {} has a `Ptr` (declare it `Option<Ptr<...>>` if it can be)",
              what
            ))],
          );
          b.switch_to(present);
          let address = b.emit(Kind::number(NumTy::U64), Op::SameBits(raw));
          self.make_pointer(b, address, kind)
        } else {
          let name = self
            .generator
            .tycheck()
            .hir_db
            .prelude_name("Option")
            .to_string();
          let done = b.block();
          let gives = b.block_param(done, kind, None);
          b.switch_to(present);
          let address = b.emit(Kind::number(NumTy::U64), Op::SameBits(raw));
          let pointer_kind = self.some_value_kind(kind)?;
          let pointer = self.make_pointer(b, address, pointer_kind);
          let some = self.option(b, &name, Some(pointer), kind)?;
          b.jump(done, vec![some]);
          b.switch_to(absent);
          let none = self.option(b, &name, None, kind)?;
          b.jump(done, vec![none]);
          b.switch_to(done);
          return Ok(gives);
        }
      }
      CField::Array(n, count) => {
        let array = Kind::Array(self.generator.intern_array(Some(Kind::number(*n))));
        b.emit(array, Op::CArrayOut(address, offset, *n, *count))
      }
      CField::Struct(name) => {
        let (fields, _, _) = self.c_layout(name)?;
        let mut values = Vec::with_capacity(fields.len());
        for (field_name, at, inner) in fields {
          let (_, field_kind) = self.field(kind, &field_name)?;
          let v = self.c_load(b, address, offset + at, &inner, field_kind, what)?;
          values.push((field_name, v));
        }
        self.make_object(b, Some(name), values)
      }
    };
    if b.kind(made) == kind {
      return Ok(made);
    }
    self.coerce(b, made, kind)
  }

  /// `v` stored laid out as `field`, `offset` bytes past `address` (an `Int`). An array
  /// longer than the one there stops the program, saying where it's for: `what`.
  #[allow(clippy::too_many_arguments)]
  fn c_store(
    &mut self,
    b: &mut FunctionBuilder,
    address: Var,
    offset: u64,
    field: &hir::CField,
    v: Var,
    what: &str,
  ) -> Result<(), String> {
    use hir::{CField, CType};
    match field {
      CField::Num(n) => {
        let v = match b.kind(v) {
          k if k == Kind::number(*n) => v,
          _ => self.coerce(b, v, Kind::number(*n))?,
        };
        b.emit_void(Op::CStore(address, offset, CType::Num(*n), v));
      }
      CField::Bool => b.emit_void(Op::CStore(address, offset, CType::Bool, v)),
      CField::Ptr => {
        let a = self.address_of(b, v)?;
        b.emit_void(Op::CStore(address, offset, CType::Ptr, a));
      }
      CField::OptionalPtr => {
        let case = |this: &mut Self, b: &mut FunctionBuilder, member: Var, _| {
          if this.field(b.kind(member), HELD).is_err() {
            return Ok(b.emit(Kind::Int, Op::Int(0)));
          }
          let value = this.read_field(b, member, HELD)?;
          this.address_of(b, value)
        };
        let a = match b.kind(v) {
          Kind::Union(_) => self.switch_on_union(b, v, case)?,
          _ => case(self, b, v, 0)?,
        };
        b.emit_void(Op::CStore(address, offset, CType::Ptr, a));
      }
      CField::Array(n, count) => {
        let length = b.emit(Kind::Int, Op::ArrayLen(v));
        let most = b.emit(Kind::Int, Op::Int(*count as i64));
        let over = b.emit(Kind::Bool, Op::IntLt(most, length));
        let (long, fits) = (b.block(), b.block());
        b.branch(over, (long, vec![]), (fits, vec![]));
        b.switch_to(long);
        self.fail(
          b,
          &[Piece::Text(&format!(
            "an array longer than {} for {}, which holds {}",
            count, what, count
          ))],
        );
        b.switch_to(fits);
        b.emit_void(Op::CArrayIn(address, offset, *n, v));
      }
      CField::Struct(name) => {
        let (fields, _, _) = self.c_layout(name)?;
        for (field_name, at, inner) in fields {
          let value = self.read_field(b, v, &field_name)?;
          let what = format!("field `{}` of {}", field_name, what);
          self.c_store(b, address, offset + at, &inner, value, &what)?;
        }
      }
    }
    Ok(())
  }

  /// The value `v` of a C function's parameter `arg`, as C takes it.
  fn as_c(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    arg: &ForeignArg,
    symbol: &str,
  ) -> Result<Var, String> {
    use hir::{CType, ForeignMode};
    let want = match arg.c {
      CType::Num(t) => Kind::number(t),
      CType::Bool => Kind::Bool,
      CType::Str => Kind::Str,
      CType::Bytes => Kind::Bytes,
      CType::Array(t) => Kind::Array(self.generator.intern_array(Some(Kind::number(t)))),
      CType::HandleId => return self.read_field(b, v, "handle"),
      CType::Ptr => return self.address_of(b, v),
      // Its elements, where it keeps them: C writes there.
      CType::Buffer => return self.read_field(b, v, "data"),
      // A copy of its own, laid out as C's, for the call.
      CType::Struct => {
        let field = self.c_field_of(&arg.ty)?;
        let (size, align) = self.c_size(&field)?;
        let memory = b.emit(Kind::Int, Op::CMemory { size, align });
        let what = format!("parameter `{}` of `{}`", arg.name, symbol);
        self.c_store(b, memory, 0, &field, v, &what)?;
        return Ok(memory);
      }
      CType::Handle => {
        let taker = (arg.mode == ForeignMode::Take).then_some(symbol);
        return self.look_up_handle(b, v, &arg.ty, taker, symbol);
      }
      // `None` is NULL.
      CType::OptionalHandle | CType::OptionalPtr => {
        let inner = arg.ty.members().into_iter().find(|m| self.is_some(m));
        let case = |this: &mut Self, b: &mut FunctionBuilder, member: Var, _| {
          if this.field(b.kind(member), HELD).is_err() {
            return Ok(b.emit(Kind::Int, Op::Int(0)));
          }
          let value = this.read_field(b, member, HELD)?;
          match (arg.c, &inner) {
            (CType::OptionalPtr, _) => this.address_of(b, value),
            (_, Some(Ty::Instance(_, args, _))) => {
              let handle = args.first().cloned().unwrap_or(Ty::Error);
              this.look_up_handle(b, value, &handle, None, symbol)
            }
            _ => Err(format!(
              "LLVM backend: `{}` given a `{}`",
              symbol,
              arg.ty.written()
            )),
          }
        };
        // One known to be `Some` or `None` is that member alone.
        return match b.kind(v) {
          Kind::Union(_) => self.switch_on_union(b, v, case),
          _ => case(self, b, v, 0),
        };
      }
      other => {
        return Err(format!(
          "LLVM backend: `{:?}` can't be given to the C function `{}`",
          other, symbol
        ))
      }
    };
    if want == b.kind(v) {
      return Ok(v);
    }
    // A known value may be of another kind than the parameter's type (a flexible number).
    self.coerce(b, v, want)
  }

  /// Whether `ty` is an `Option`'s `Some`.
  fn is_some(&self, ty: &Ty) -> bool {
    matches!(ty, Ty::Instance(name, _, _) if name.to_string().ends_with("::Some"))
  }

  /// The address in a `Ptr`, as an `Int`.
  fn address_of(&mut self, b: &mut FunctionBuilder, ptr: Var) -> Result<Var, String> {
    let address = self.read_field(b, ptr, "address")?;
    Ok(b.emit(Kind::Int, Op::SameBits(address)))
  }

  /// The address the handle `handle` (of the type `ty`) stands for, from the runtime's
  /// table, taken out of it for `taker`. One that's been taken stops the program.
  fn look_up_handle(
    &mut self,
    b: &mut FunctionBuilder,
    handle: Var,
    ty: &Ty,
    taker: Option<&str>,
    symbol: &str,
  ) -> Result<Var, String> {
    use hir::CType;
    let id = self.read_field(b, handle, "handle")?;
    let key = b.emit(Kind::Str, Op::Str(handle_key(ty)));
    let id_c = CType::Num(tycheck::typed_hir::NumTy::U64);
    let mut args = vec![(id, id_c, false), (key, CType::Str, false)];
    let function = match taker {
      Some(taker) => {
        args.push((
          b.emit(Kind::Str, Op::Str(taker.to_string())),
          CType::Str,
          false,
        ));
        "ds_ffi_handle_take"
      }
      None => "ds_ffi_handle_get",
    };
    let address = b.emit(
      Kind::Int,
      Op::Foreign {
        symbol: function.to_string(),
        args,
        ret: CType::Ptr,
      },
    );
    let zero = b.emit(Kind::Int, Op::Int(0));
    let gone = b.emit(Kind::Bool, Op::IntEq(address, zero));
    let (stop, ok) = (b.block(), b.block());
    b.branch(gone, (stop, vec![]), (ok, vec![]));
    b.switch_to(stop);
    let called = b.emit(Kind::Str, Op::Str(symbol.to_string()));
    let message = b.emit(
      Kind::Str,
      Op::Foreign {
        symbol: "ds_ffi_handle_message".to_string(),
        args: vec![
          (id, id_c, false),
          (key, CType::Str, false),
          (called, CType::Str, false),
        ],
        ret: CType::MadeText,
      },
    );
    b.fail(message);
    b.switch_to(ok);
    Ok(address)
  }

  /// What a C function gave (`raw`, of the kind `foreign_kind` says), as a value of the
  /// type `ty`: its result, or its `out` named `out`.
  fn out_of_c(
    &mut self,
    b: &mut FunctionBuilder,
    raw: Var,
    c: hir::CType,
    ty: &Ty,
    symbol: &str,
    given: Option<&str>,
  ) -> Result<Var, String> {
    use hir::CType;
    let stop = |this: &mut Self, b: &mut FunctionBuilder, message: &str| {
      this.fail(b, &[Piece::Text(message)]);
    };
    match c {
      CType::Num(_) | CType::Bool | CType::MadeBytes => return Ok(raw),
      CType::MadeText => {
        let bad = b.emit(Kind::Bool, Op::IsNull(raw));
        let (no, ok) = (b.block(), b.block());
        b.branch(bad, (no, vec![]), (ok, vec![]));
        b.switch_to(no);
        stop(self, b, "the text read through a `Ptr` isn't UTF-8");
        b.switch_to(ok);
        return Ok(raw);
      }
      _ => {}
    }
    let optional = matches!(
      c,
      CType::OptionalText | CType::OptionalHandle | CType::OptionalPtr
    );
    let zero = b.emit(Kind::Int, Op::Int(0));
    let null = b.emit(Kind::Bool, Op::IntEq(raw, zero));
    let (absent, present) = (b.block(), b.block());
    b.branch(null, (absent, vec![]), (present, vec![]));
    // Who gave it: `given` says, or the C function's result.
    let what = match given {
      Some(given) => given.to_string(),
      None => format!("the C function `{}` gave", symbol),
    };
    // What's there: for an `Option`, its `Some`'s value's type.
    let inner = if optional {
      ty.members()
        .into_iter()
        .find(|m| self.is_some(m))
        .and_then(|some| match some {
          Ty::Instance(_, args, _) => args.first().cloned(),
          _ => None,
        })
        .unwrap_or(Ty::Error)
    } else {
      ty.clone()
    };
    let value = |this: &mut Self, b: &mut FunctionBuilder| -> Result<Var, String> {
      match c {
        CType::Text | CType::OptionalText => {
          let text = b.emit(Kind::Str, Op::ForeignText(raw));
          let bad = b.emit(Kind::Bool, Op::IsNull(text));
          let (no, ok) = (b.block(), b.block());
          b.branch(bad, (no, vec![]), (ok, vec![]));
          b.switch_to(no);
          stop(this, b, &format!("{} text that isn't UTF-8", what));
          b.switch_to(ok);
          Ok(text)
        }
        CType::Handle | CType::OptionalHandle => {
          let key = b.emit(Kind::Str, Op::Str(handle_key(&inner)));
          let id = b.emit(
            Kind::number(tycheck::typed_hir::NumTy::U64),
            Op::Foreign {
              symbol: "ds_ffi_handle_put".to_string(),
              args: vec![(raw, CType::Ptr, false), (key, CType::Str, false)],
              ret: CType::Num(tycheck::typed_hir::NumTy::U64),
            },
          );
          let Ty::Instance(name, _, _) = &inner else {
            return Err(format!(
              "LLVM backend: a handle of type `{}`",
              inner.written()
            ));
          };
          Ok(this.make_object(b, Some(name.as_ref()), vec![("handle".to_string(), id)]))
        }
        _ => {
          let address = b.emit(
            Kind::number(tycheck::typed_hir::NumTy::U64),
            Op::SameBits(raw),
          );
          let kind = this
            .generator
            .kind_from_ty(&inner)
            .unwrap_or_else(|| this.generator.pointer_kind(None));
          Ok(this.make_pointer(b, address, kind))
        }
      }
    };
    if !optional {
      b.switch_to(absent);
      let declared = short_type_name(ty);
      stop(
        self,
        b,
        &format!(
          "{} NULL where it's declared to give a `{}` (declare it `Option<{}>` if it can)",
          what, declared, declared
        ),
      );
      b.switch_to(present);
      return value(self, b);
    }
    let option = self
      .generator
      .kind_from_ty(ty)
      .ok_or_else(|| format!("LLVM backend: `{}` gives a `{}`", symbol, ty.written()))?;
    let name = option_name(ty).ok_or_else(|| {
      format!(
        "LLVM backend: `{}` gives a `{}`, not an `Option`",
        symbol,
        ty.written()
      )
    })?;
    let done = b.block();
    let gives = b.block_param(done, option, None);
    b.switch_to(present);
    let made = value(self, b)?;
    let some = self.option(b, &name, Some(made), option)?;
    b.jump(done, vec![some]);
    b.switch_to(absent);
    let none = self.option(b, &name, None, option)?;
    b.jump(done, vec![none]);
    b.switch_to(done);
    Ok(gives)
  }

  /// `Option::Some(value)`, or with no value `Option::None`, as an `Option` (called
  /// `name` here) of kind `option`.
  fn option(
    &mut self,
    b: &mut FunctionBuilder,
    name: &str,
    value: Option<Var>,
    option: Kind,
  ) -> Result<Var, String> {
    let made = match value {
      Some(v) => self.make_object(
        b,
        Some(&format!("{name}::Some")),
        vec![(HELD.to_string(), v)],
      ),
      None => self.make_object(b, Some(&format!("{name}::None")), Vec::new()),
    };
    self.coerce(b, made, option)
  }

  /// The position and kind of `field` in objects of `kind`.
  fn field(&self, kind: Kind, field: &str) -> Result<(usize, Kind), String> {
    let Kind::Object(shape) = kind else {
      return Err(format!(
        "LLVM backend: can't read field `{}` of {}",
        field, kind
      ));
    };
    self
      .generator
      .shape(shape)
      .fields
      .iter()
      .enumerate()
      .find(|(_, (name, _))| name == field)
      .map(|(i, (_, k))| (i, *k))
      .ok_or_else(|| format!("LLVM backend: object has no field `{}`", field))
  }

  /// The element kind of arrays of `kind` (`None` for `[]`), or an error if it isn't an
  /// array.
  /// How many elements an array has, or bytes, as an integer.
  fn length_of(b: &mut FunctionBuilder, xs: Var) -> Var {
    let op = if b.kind(xs) == Kind::Bytes {
      Op::BytesLen(xs)
    } else {
      Op::ArrayLen(xs)
    };
    b.emit(Kind::Int, op)
  }

  /// The element of an array, or byte of bytes, at integer index `i` (checked already).
  fn element_at(b: &mut FunctionBuilder, xs: Var, i: Var, elem: Kind) -> Var {
    if b.kind(xs) == Kind::Bytes {
      b.emit(Kind::Num(tycheck::typed_hir::NumTy::U8), Op::ByteAt(xs, i))
    } else {
      b.emit(elem, Op::ArrayGet(xs, i))
    }
  }

  fn array_elem(&self, kind: Kind) -> Result<Option<Kind>, String> {
    match kind {
      Kind::Array(arr) => Ok(self.generator.array_elem(arr)),
      // Each byte is a `u8`.
      Kind::Bytes => Ok(Some(Kind::Num(tycheck::typed_hir::NumTy::U8))),
      other => Err(format!(
        "LLVM backend: expected an array, but got {}",
        other
      )),
    }
  }

  /// Whether the function being lowered takes numbers of types other than `f64`: a version
  /// whose body's `number`s may be of those.
  fn versioned_numbers(&self, b: &FunctionBuilder) -> bool {
    b.param_kinds().into_iter().any(|k| self.holds_num(k))
  }

  /// Whether a value of `kind` holds a number of a type other than `f64` (not looking into
  /// boxes, which may hold themselves).
  fn holds_num(&self, kind: Kind) -> bool {
    match kind {
      Kind::Num(_) => true,
      Kind::Vector(num, _) => self.holds_num(Kind::number(num)),
      Kind::Array(arr) => self
        .generator
        .array_elem(arr)
        .is_some_and(|k| self.holds_num(k)),
      Kind::Object(shape) => self
        .generator
        .shape(shape)
        .fields
        .iter()
        .any(|(_, k)| self.holds_num(*k)),
      Kind::Union(_) => self
        .generator
        .members(kind)
        .into_iter()
        .any(|k| self.holds_num(k)),
      Kind::Map(_) => self
        .generator
        .map_parts(kind)
        .is_some_and(|(k, v)| self.holds_num(k) || self.holds_num(v)),
      _ => false,
    }
  }

  /// The number kind of a range of type `ty`'s elements (the checker made its ends one).
  fn range_elem(&self, ty: &Ty) -> Kind {
    match self.generator.kind_from_ty(ty) {
      Some(Kind::Array(arr)) => self
        .generator
        .array_elem(arr)
        .filter(|k| k.is_number())
        .unwrap_or(Kind::Number),
      _ => Kind::Number,
    }
  }

  /// The start and end of a range, as they're worked out: both numbers.
  fn range_ends(
    &mut self,
    b: &mut FunctionBuilder,
    start: &TypedDatabaseIdx,
    end: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<(Var, Var), String> {
    let from = self.expr(b, start, scope)?;
    let to = self.expr(b, end, scope)?;
    for v in [from, to] {
      if !b.kind(v).is_number() {
        return Err(format!(
          "LLVM backend: a range's end is {}, not a number",
          b.kind(v)
        ));
      }
    }
    // Counted as f64s; each number is then of the range's own type.
    let from = self.convert_number(b, from, Kind::Number)?;
    let to = self.convert_number(b, to, Kind::Number)?;
    Ok((from, to))
  }

  /// `from..to` as an array: a loop pushing each number onto one, which `.push` updates in
  /// place as the only one holding it.
  fn range_array(
    &mut self,
    b: &mut FunctionBuilder,
    from: Var,
    to: Var,
    inclusive: bool,
    elem: Kind,
  ) -> Result<Var, String> {
    let kind = Kind::Array(self.generator.intern_array(Some(elem)));
    let empty = b.emit(kind, Op::Zero);
    let (header, body, exit) = (b.block(), b.block(), b.block());
    let x = b.block_param(header, Kind::Number, None);
    let acc = b.block_param(header, kind, None);
    let done = b.block_param(exit, kind, None);
    b.jump(header, vec![from, empty]);
    b.switch_to(header);
    let cmp = if inclusive { CmpOp::Le } else { CmpOp::Lt };
    let more = b.emit(Kind::Bool, Op::Compare(cmp, x, to));
    b.branch(more, (body, vec![]), (exit, vec![acc]));
    b.switch_to(body);
    let item = self.convert_number(b, x, elem)?;
    let pushed = b.emit(kind, Op::ArrayPush(acc, item));
    let one = b.emit(Kind::Number, Op::Number(1.0));
    let next = b.emit(Kind::Number, Op::Arith(ArithOp::Add, x, one));
    b.jump(header, vec![next, pushed]);
    b.switch_to(exit);
    Ok(done)
  }

  /// What a loop over `iterable` is over. A range written in the loop isn't made into an
  /// array: if its start is sure to be a whole number, as `0` and `i + 1` are, its numbers
  /// are counted.
  ///
  /// (From any other start, each number is the one before `+ 1`, rounded, which isn't always
  /// the start `+ i`.)
  fn elements(
    &mut self,
    b: &mut FunctionBuilder,
    iterable: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Elements, String> {
    let range = match self.generator.tycheck().ty_db.expr(iterable) {
      TypedExpr::Range {
        start,
        end,
        inclusive,
        ty,
      } => Some((*start, *end, *inclusive, ty.clone())),
      _ => None,
    };
    let xs = match range {
      Some((start, end, inclusive, ty)) => {
        let elem = self.range_elem(&ty);
        let (from, to) = self.range_ends(b, &start, &end, scope)?;
        if let Some(first) = Self::whole(b, from) {
          let len = Self::range_length(b, from, first, to, inclusive);
          // The first number isn't added where it's 0.
          let first = (!matches!(b.defined_by(first), Some(Op::Int(0)))).then_some(first);
          return Ok(Elements::Counted { first, len, elem });
        }
        self.range_array(b, from, to, inclusive, elem)?
      }
      None => self.expr(b, iterable, scope)?,
    };
    let xs = match b.kind(xs) {
      Kind::Map(_) => self.map_entries(b, xs),
      _ => xs,
    };
    let elem = match b.kind(xs) {
      Kind::Array(arr) => self.generator.array_elem(arr),
      Kind::Bytes => Some(Kind::Num(tycheck::typed_hir::NumTy::U8)),
      other => {
        return Err(format!(
          "LLVM backend: `for` needs an array to loop over, but got {}",
          other
        ))
      }
    };
    Ok(Elements::Of { xs, elem })
  }

  /// How many numbers there are in a range from the whole number `from` (`first`, as an
  /// integer): 0 or less if there are none. One with no end in reach (`infinity`) stops at
  /// 2^53, where numbers stop counting by 1.
  fn range_length(b: &mut FunctionBuilder, from: Var, first: Var, to: Var, inclusive: bool) -> Var {
    const LAST: f64 = 9007199254740992.0;
    let end = match Self::whole(b, to) {
      Some(end) => end,
      // The whole number the range stops before, or with `..=`, at. Not a number (`nan`),
      // there are none.
      None => {
        let round = if inclusive {
          "llvm.floor.f64"
        } else {
          "llvm.ceil.f64"
        };
        let (some, fits, join) = (b.block(), b.block(), b.block());
        let end = b.block_param(join, Kind::Int, None);
        let cmp = if inclusive { CmpOp::Le } else { CmpOp::Lt };
        let any = b.emit(Kind::Bool, Op::Compare(cmp, from, to));
        let one = b.emit(Kind::Int, Op::Int(1));
        let none = b.emit(Kind::Int, Op::IntSub(first, one));
        b.branch(any, (some, vec![]), (join, vec![none]));
        b.switch_to(some);
        let last = b.emit(Kind::Number, Op::Number(LAST));
        let whole = b.emit(Kind::Number, Op::NumberIntrinsic(round, vec![to]));
        let in_reach = b.emit(Kind::Bool, Op::Compare(CmpOp::Lt, whole, last));
        let most = b.emit(Kind::Int, Op::Int(LAST as i64));
        b.branch(in_reach, (fits, vec![]), (join, vec![most]));
        b.switch_to(fits);
        let end_at = b.emit(Kind::Int, Op::NumberToInt(whole));
        b.jump(join, vec![end_at]);
        b.switch_to(join);
        end
      }
    };
    let end = if inclusive {
      let one = b.emit(Kind::Int, Op::Int(1));
      b.emit(Kind::Int, Op::IntAdd(end, one))
    } else {
      end
    };
    if matches!(b.defined_by(first), Some(Op::Int(0))) {
      end
    } else {
      b.emit(Kind::Int, Op::IntSub(end, first))
    }
  }

  /// The number `n` as an integer, where it's sure to be a whole one, and exactly that: a
  /// loop's counter, a length, a constant, or one of those added to or taken from another.
  fn whole(b: &mut FunctionBuilder, n: Var) -> Option<Var> {
    Self::is_whole(b, n).then(|| Self::as_whole(b, n))
  }

  /// Counters and lengths stay far below the 2^53 where numbers stop being exact, as each
  /// is of something counted or held; constants are kept to what can't take them there.
  fn is_whole(b: &FunctionBuilder, n: Var) -> bool {
    const MOST: f64 = 4294967296.0;
    match b.defined_by(n) {
      Some(Op::IntToNumber(_)) => true,
      // An integer of 32 bits or fewer, which an f64 holds exactly.
      Some(Op::Convert(x)) => b
        .kind(*x)
        .num_ty()
        .is_some_and(|t| t.is_int() && t.bits() <= 32),
      // `-0` isn't the integer 0: it's written differently.
      Some(Op::Number(n)) => {
        n.fract() == 0.0 && n.abs() <= MOST && !(*n == 0.0 && n.is_sign_negative())
      }
      Some(Op::Arith(ArithOp::Add | ArithOp::Sub, x, y)) => {
        Self::is_whole(b, *x) && Self::is_whole(b, *y)
      }
      _ => false,
    }
  }

  /// `n`, for which `is_whole`, as an integer.
  fn as_whole(b: &mut FunctionBuilder, n: Var) -> Var {
    let op = match b.defined_by(n).cloned() {
      Some(Op::IntToNumber(i)) => return i,
      // An integer made from one (a length as an `i32`): the one it was made from.
      Some(Op::Convert(x)) => match b.defined_by(x).cloned() {
        Some(Op::Convert(i)) if b.kind(i) == Kind::Int => return i,
        _ => Op::Convert(x),
      },
      Some(Op::Number(n)) => Op::Int(n as i64),
      Some(Op::Arith(op, x, y)) => {
        let (x, y) = (Self::as_whole(b, x), Self::as_whole(b, y));
        if op == ArithOp::Add {
          Op::IntAdd(x, y)
        } else {
          Op::IntSub(x, y)
        }
      }
      _ => unreachable!("a number that `is_whole`"),
    };
    b.emit(Kind::Int, op)
  }

  /// `for x in xs [where c] [|init|] [|acc, i|] body`: the last body value, or with
  /// `|acc, i|` the accumulator, which each iteration replaces with the body's value.
  ///
  /// With `||` in place of `|init|`, a loop of its own first finds the first element kept,
  /// which starts the accumulator, and the loop below runs from the one after. What it
  /// gives is put in an `Option::Some`, and finding none gives `Option::None`:
  ///
  /// ```text
  ///   entry:   len = len xs; jump find(0)
  ///   find(j): branch j < len look none
  ///   look:    x = get xs[j]; [branch c found skip]; jump found
  ///   skip:    jump find(j + 1)
  ///   found:   jump header(j + 1, x)
  ///   ... the loop below, to exit(result) ...
  ///   exit:    jump done(Option::Some(result))
  ///   none:    jump done(Option::None)
  ///   done(option)
  /// ```
  ///
  /// ```text
  ///   entry:   len = len xs; jump header(0, init)
  ///   header(i, acc): branch i < len body exit(acc)
  ///   body:    x = get xs[i]; [branch c kept step(acc)]; v = body; jump step(v)
  ///   step(next): jump header(i + 1, next)
  ///   exit(result)
  /// ```
  fn for_loop(
    &mut self,
    b: &mut FunctionBuilder,
    lp: Loop<'_>,
    scope: &Scope,
  ) -> Result<Var, String> {
    let adds_others = self.may_add_others(&lp);
    if lp.acc_init.is_none() && !adds_others {
      return self
        .for_loop_from(b, &lp, scope, None)?
        .map_err(|_| "LLVM backend: a loop without a start started again".to_string());
    }
    // `|[]|`, an array of nothing yet, where the loop's type doesn't say what it holds: what
    // the body builds does, and the loop starts again from an array of that.
    let empty_start = self.starts_from_empty_array(&lp);
    let may_widen = lp.acc_init.is_some_and(|init| self.may_be_numbers(init));
    let may = empty_start || adds_others || may_widen;
    self.starting_again(b, may, |this, b, start| {
      this.for_loop_from(b, &lp, scope, start)
    })
  }

  /// Whether a loop's body gives an array, a map or a set of a union (or of arrays of one),
  /// of which the one its accumulator starts as may hold less (`[J::Null]`, given for a
  /// `[J]`): if it does, it starts again from one of both. Or something that its type doesn't say, as
  /// in a function of any `T`, or an array of that, which may be such a union.
  fn may_add_others(&self, lp: &Loop<'_>) -> bool {
    let unsaid = |ty: &Ty| matches!(ty, Ty::Generic | Ty::Param(_));
    fn of_a_union(ty: &Ty) -> bool {
      let is =
        |held: &Ty| matches!(held, Ty::Union(_) | Ty::Generic | Ty::Param(_)) || of_a_union(held);
      match ty {
        Ty::Array(a) => is(&a.element()),
        Ty::Map(key, value) => is(key) || is(value),
        Ty::Instance(_, args, _) => args.iter().any(is),
        _ => false,
      }
    }
    let body = self.generator.tycheck.ty_db.expr(lp.body).ty();
    lp.fold_acc.is_some() && (unsaid(&body) || of_a_union(&body))
  }

  /// The kind of a struct that holds what one of kind `started` does and what `built` does,
  /// the same struct of something else (a `Set` of numbers, and one of strings too) or one
  /// of either (`if s.has(x) { s } else { s.add(x) }`), if no value of the first is one.
  fn added_to_struct(&self, started: Kind, built: Kind) -> Option<Kind> {
    let Kind::Object(id) = started else {
      return None;
    };
    let name = self.generator.shape(id).name?;
    let is_same = |kind: &Kind| match kind {
      Kind::Object(id) => self.generator.shape(*id).name.as_ref() == Some(&name),
      _ => false,
    };
    let each = match built {
      Kind::Union(_) => self.generator.members(built),
      _ => vec![built],
    };
    if !each.iter().all(is_same) || self.generator.join_kinds(started, built).is_some() {
      return None;
    }
    let wider = each.iter().fold(started, |a, b| self.widened(a, *b));
    (wider != started && is_same(&wider)).then_some(wider)
  }

  /// Whether a loop's accumulator starts as `[]`, an array of nothing yet.
  fn starts_from_empty_array(&self, lp: &Loop<'_>) -> bool {
    lp.acc_init.is_some_and(|init| {
      let ty = self.generator.tycheck.ty_db.expr(init).ty();
      matches!(
        self.generator.kind_from_ty(&ty),
        Some(Kind::Array(id)) if self.generator.array_elem(id).is_none()
      )
    })
  }

  /// [`Lowerer::for_loop`], its accumulator of kind `start` if that's given. `Err` of the kind
  /// to start again with, when its body shows what a `[:]` it starts from holds.
  fn for_loop_from(
    &mut self,
    b: &mut FunctionBuilder,
    lp: &Loop<'_>,
    scope: &Scope,
    start: Option<Kind>,
  ) -> Result<Result<Var, Kind>, String> {
    let elements = self.elements(b, lp.iterable, scope)?;
    let elem = elements.kind();
    // A plain loop whose value is used: the kind of the array of its body's values. (Its
    // body giving nothing, it gives nothing.)
    let mapped = if lp.fold_acc.is_none() && !lp.discarded {
      match self.generator.tycheck.ty_db.expr(lp.body).ty() {
        Ty::Void | Ty::Error => None,
        // A body that always `break`s: the loop ends with none.
        Ty::Never => self.generator.kind_from_ty(lp.ty),
        // Only `number` where its type wasn't known: what the body gives in this version
        // decides (below), as it does for a body whose type isn't known at all.
        ty if holds_any_number(&ty) && self.versioned_numbers(b) => None,
        ty => self.generator.kind_from_ty(&Ty::array_of(ty.deconst())),
      }
      .filter(|k| matches!(k, Kind::Array(_)))
    } else {
      None
    };
    // One whose body's type isn't known (`self[i]`, in a method on any array): its array
    // starts as `[]`, and takes the kind of what the body gives.
    let learned = mapped.is_none()
      && lp.fold_acc.is_none()
      && !lp.discarded
      && matches!(lp.ty, Ty::Array(_))
      && !matches!(
        self.generator.tycheck.ty_db.expr(lp.body).ty(),
        Ty::Void | Ty::Error | Ty::Never
      );
    let mapped = match mapped {
      None if learned => Some(Kind::Array(self.generator.intern_array(None))),
      known => known,
    };
    // A plain loop over everything gives as many elements as it's over, so its array is
    // made that size, and each is written in its place, where `.push` would check each time
    // who else holds the array and whether it has room. (LLVM can then write several at
    // once.) One that may `break` can end long before, so it pushes.
    let sized = mapped.is_some()
      && elem.is_some()
      && lp.where_clause.is_none()
      && !self.generator.tycheck.ty_db.contains_break(lp.body);
    // With `||`: the `Option` kind the loop gives, where to go with no element kept, and
    // what's known once the first is found.
    let mut first = None;
    let init = if let Some(option_name) = lp.from_first {
      let option = self.generator.kind_from_ty(lp.ty).ok_or_else(|| {
        format!(
          "LLVM backend: `for` loops producing `{}` are not supported",
          lp.ty
        )
      })?;
      // An empty array whose element kind isn't known has no first element.
      let Some(elem) = elem else {
        return self.option(b, option_name, None, option).map(Ok);
      };
      let len = elements.length(b);
      let zero = b.emit(Kind::Int, Op::Int(0));
      let find = b.block();
      let look = b.block();
      let found = b.block();
      let none = b.block();
      let j = b.block_param(find, Kind::Int, Some("j"));
      b.jump(find, vec![zero]);
      b.switch_to(find);
      let more = b.emit(Kind::Bool, Op::IntLt(j, len));
      b.branch(more, (look, vec![]), (none, vec![]));
      b.switch_to(look);
      let x = elements.at(b, j, elem);
      if let Some(w) = lp.where_clause {
        // The `where` sees the names the body does; the accumulator would be this element.
        let mut scope = scope.clone();
        b.bind(&mut scope, lp.binding, x);
        if let Some(name) = lp.fold_acc {
          b.bind(&mut scope, name, x);
        }
        if let Some(name) = lp.fold_index {
          let n = Self::int_as_i32(b, j);
          b.bind(&mut scope, name, n);
        }
        let keep = self.expect_bool(b, w, &scope)?;
        let skip = b.block();
        b.branch(keep, (found, vec![]), (skip, vec![]));
        b.switch_to(skip);
        let one = b.emit(Kind::Int, Op::Int(1));
        let j_next = b.emit(Kind::Int, Op::IntAdd(j, one));
        b.jump(find, vec![j_next]);
      } else {
        b.jump(found, vec![]);
      }
      b.switch_to(found);
      let one = b.emit(Kind::Int, Op::Int(1));
      let start = b.emit(Kind::Int, Op::IntAdd(j, one));
      first = Some((option, none, len, start));
      x
    } else {
      match lp.acc_init {
        Some(i) => self.expr(b, i, scope)?,
        // A plain loop: an empty array, or with nothing to build, a placeholder.
        None => match mapped {
          Some(kind) if sized => {
            let len = elements.length(b);
            b.emit(kind, Op::ArrayReserve(len))
          }
          Some(Kind::Array(arr)) => b.emit(
            Kind::Array(arr),
            Op::MakeArray {
              arr,
              elems: Vec::new(),
            },
          ),
          _ => b.emit(Kind::Number, Op::Number(0.0)),
        },
      }
    };
    // An empty array whose element kind isn't known never runs the body, and nor does a loop that
    // starts with what's never there (an element of such an array).
    let elem = elem.filter(|_| !self.nevers.contains(&init));
    let Some(elem) = elem else {
      return Ok(Ok(init));
    };
    let first_try = start.is_none();
    let init = match start {
      Some(kind) => self.numbers_as(b, init, kind)?,
      None => init,
    };
    // The accumulator's kind is fixed here, before the body is lowered: a union of the
    // initial value's and the loop's type when they differ (`|Tree::Leaf|`, where
    // iterations give a `Tree::Node`). Each iteration's value is put into it.
    let whole = self.kind_of_possible(lp.ty);
    // Starting from the first element, which may be known as only some of an enum's variants
    // where the body gives others. (The loop's type is an `Option` of it.)
    let init = if lp.from_first.is_some() || matches!(lp.ty, Ty::Object(None)) {
      self.with_room_for(b, init, lp.body)?
    } else {
      init
    };
    // Starting from `[]`, an array of nothing yet: the array the loop makes, or a loop
    // over the accumulator in the body would be one over an empty array, which never runs.
    let starts_empty = match whole {
      Some(whole @ Kind::Array(_)) if lp.acc_init.is_some() && whole != b.kind(init) => {
        matches!(b.kind(init), Kind::Array(_))
          && self.array_elem(b.kind(init))?.is_none()
          && self.array_elem(whole)?.is_some()
      }
      _ => false,
    };
    let init = match whole {
      // A number of the loop's number type (`|0|` for a sum of `number`s).
      Some(whole)
        if lp.acc_init.is_some()
          && whole != b.kind(init)
          && whole.is_number()
          && b.kind(init).is_number() =>
      {
        self.convert_number(b, init, whole)?
      }
      Some(whole) if starts_empty => self.coerce(b, init, whole)?,
      // An array of them, too (`|[0]|`, for one of `i64`s).
      Some(whole)
        if lp.acc_init.is_some()
          && first_try
          && self.are_arrays_of_other_numbers(b.kind(init), whole) =>
      {
        self.numbers_as(b, init, whole)?
      }
      // The loop's kind itself, when the start converts into it (`Result::Ok` of a `Cat`
      // into one of a `Cat | Dog`).
      Some(whole)
        if lp.acc_init.is_some()
          && whole != b.kind(init)
          && (self.widens_to(b.kind(init), whole)
            || self.holds_open_map(b.kind(init)) && self.can_coerce(b.kind(init), whole)) =>
      {
        self.coerce(b, init, whole)?
      }
      Some(whole) if lp.acc_init.is_some() && whole != b.kind(init) => {
        let both = self.generator.join_or_union(b.kind(init), whole);
        if matches!(both, Kind::Union(_)) && self.fits_in(b.kind(init), both) {
          self.coerce(b, init, both)?
        } else {
          init
        }
      }
      _ => init,
    };
    let mut acc_kind = b.kind(init);
    let (len, start) = match first {
      Some((_, _, len, start)) => (len, start),
      None => (elements.length(b), b.emit(Kind::Int, Op::Int(0))),
    };
    let header = b.block();
    let body_bb = b.block();
    let step = b.block();
    // Where the loop ends having run every element; `break`s end it elsewhere, and both
    // go to the exit, once the kind of the loop's value is known.
    let finished = b.block();
    let exit = b.block();
    let i = b.block_param(header, Kind::Int, Some("i"));
    let acc = b.block_param(header, acc_kind, lp.fold_acc);
    let next = b.block_param(step, acc_kind, None);
    let finished_value = b.block_param(finished, acc_kind, None);
    b.jump(header, vec![start, init]);

    b.switch_to(header);
    let more = b.emit(Kind::Bool, Op::IntLt(i, len));
    b.branch(more, (body_bb, vec![]), (finished, vec![acc]));

    b.switch_to(body_bb);
    let x = elements.at(b, i, elem);
    b.name(x, lp.binding);
    let mut scope = scope.clone();
    b.bind(&mut scope, lp.binding, x);
    if let Some(name) = lp.fold_acc {
      b.bind(&mut scope, name, acc);
    }
    if let Some(name) = lp.fold_index {
      let n = Self::int_as_i32(b, i);
      b.name(n, name);
      b.bind(&mut scope, name, n);
    }
    if let Some(w) = lp.where_clause {
      let keep = self.expect_bool(b, w, &scope)?;
      let kept = b.block();
      b.branch(keep, (kept, vec![]), (step, vec![acc]));
      b.switch_to(kept);
    }
    let met = self.joined_numbers.len();
    self.loops.push(LoopExits {
      so_far: acc,
      closings: self.closings.len(),
      breaks: Vec::new(),
    });
    let value = self.expr(b, lp.body, &scope);
    let breaks = self.loops.pop().map(|l| l.breaks).unwrap_or_default();
    let value = value?;
    // A plain loop pushes the body's value onto the array so far, or with nothing to
    // build, keeps its placeholder.
    let value = match mapped {
      _ if lp.fold_acc.is_some() || self.nevers.contains(&value) => value,
      Some(_) if learned && !sized => {
        let arr = self.generator.intern_array(Some(b.kind(value)));
        b.emit(Kind::Array(arr), Op::ArrayPush(acc, value))
      }
      Some(Kind::Array(arr)) => {
        let value = match self.generator.array_elem(arr) {
          Some(elem) if self.fits(b.kind(value), elem) => self.coerce(b, value, elem)?,
          _ => value,
        };
        // One that can't be converted (a task of something narrower): the array is of what
        // the body gives, the one it starts as being empty.
        let arr = self.generator.intern_array(Some(b.kind(value)));
        if Kind::Array(arr) != acc_kind {
          acc_kind = Kind::Array(arr);
          b.retype_empty_array(init, arr);
          for v in [acc, next, finished_value] {
            b.set_kind(v, acc_kind);
          }
        }
        if sized {
          b.emit_void(Op::ArrayInit(acc, i, value));
          acc
        } else {
          b.emit(acc_kind, Op::ArrayPush(acc, value))
        }
      }
      _ => acc,
    };
    if lp.fold_acc.is_some()
      && !self.is_said(lp.ty, acc_kind, lp.body)
      && self.is_too_narrow(acc_kind, b.kind(value))
    {
      let init = lp.acc_init.map(|e| (*e, init)).filter(|_| first_try);
      return Ok(Err(self.holds_both(b, acc_kind, b.kind(value), init, met)));
    }
    // A body that always `break`s never goes on to the next element.
    let (value, body_kind) = if self.nevers.contains(&value) {
      b.terminate(super::Terminator::Abort);
      (value, acc_kind)
    } else if b.kind(value) != acc_kind
      && (self.fits_in(b.kind(value), acc_kind)
        || self.widens_to(b.kind(value), acc_kind)
        || (b.kind(value).is_number() && acc_kind.is_number())
        || self.goes_in(b.kind(value), acc_kind))
    {
      (self.coerce(b, value, acc_kind)?, acc_kind)
    } else {
      (value, b.kind(value))
    };
    if let Some(wider) = self.filled_map(acc_kind, body_kind) {
      return Ok(Err(wider));
    }
    if let (Kind::Array(started), Kind::Array(built)) = (acc_kind, body_kind) {
      let elems = |id| self.generator.array_elem(id).is_some();
      if started != built && elems(started) && elems(built) && self.may_add_others(lp) {
        let wider = self.generator.join_or_union(acc_kind, body_kind);
        if wider != acc_kind {
          return Ok(Err(wider));
        }
      }
      // (`[[]]`, of which the body fills the `[]`.)
      if started != built && elems(started) && self.fits_in(acc_kind, body_kind) {
        return Ok(Err(body_kind));
      }
    }
    if let (Some(_), Some(_)) = (
      self.generator.map_parts(acc_kind),
      self.generator.map_parts(body_kind),
    ) {
      if acc_kind != body_kind && self.may_add_others(lp) {
        let wider = self.widened(acc_kind, body_kind);
        if wider != acc_kind {
          return Ok(Err(wider));
        }
      }
    }
    // (A `Set`, or another generic struct that holds them.)
    if let Some(wider) = self.added_to_struct(acc_kind, body_kind) {
      return Ok(Err(wider));
    }
    // A `[]` in the accumulator's fields that the body fills (`|{ xs: [], end: 0 }|`), where
    // the loop's type doesn't say what with, as in a function of any `T`.
    if matches!((acc_kind, body_kind), (Kind::Object(_), Kind::Object(_)))
      && acc_kind != body_kind
      && self.goes_in(acc_kind, body_kind)
    {
      return Ok(Err(body_kind));
    }
    // Some of an enum's variants, where the body gives others and the loop's type doesn't say so, as in a
    // function of any `T`.
    if acc_kind != body_kind {
      let wider = self.generator.join_or_union(acc_kind, body_kind);
      let members = self.generator.members(wider);
      if matches!(wider, Kind::Union(_))
        && wider != acc_kind
        && !members.iter().any(|m| matches!(m, Kind::Func(_)))
        && self.fits_in(acc_kind, wider)
      {
        return Ok(Err(wider));
      }
    }
    // `|[]| |acc, i| acc.push(x)`: the loop's value takes the kind the body builds.
    let finished_kind = self
      .generator
      .join_kinds(acc_kind, body_kind)
      // The accumulator's kind is fixed before the body is lowered, so it can't widen to a
      // union of the functions the iterations produce.
      .filter(|k| !matches!(k, Kind::Union(_)) || *k == acc_kind)
      .ok_or_else(|| {
        if matches!(acc_kind, Kind::Func(_) | Kind::Union(_))
          && matches!(body_kind, Kind::Func(_) | Kind::Union(_))
        {
          // The accumulator's kind is fixed before the body is lowered; a closure holding the
          // step before's would need a kind that contains itself.
          "LLVM backend: a `for` whose value is a different function from one step to the \
           next isn't supported yet: call the functions in turn instead"
            .to_string()
        } else {
          "LLVM backend: `for` body must produce the same kind of value as its initializer"
            .to_string()
        }
      })?;
    // `|[]|` where the loop's type doesn't say what the array holds: the body, lowered with
    // the accumulator still an array of nothing, read it as one (`acc[0]`, `acc.slice(..)`
    // would find no elements), so the loop starts again from an array of what it builds.
    if let (Kind::Array(started), Kind::Array(filled)) = (acc_kind, finished_kind) {
      if self.generator.array_elem(started).is_none()
        && self.generator.array_elem(filled).is_some()
        && self.starts_from_empty_array(lp)
      {
        return Ok(Err(finished_kind));
      }
    }
    if !b.is_terminated() {
      b.jump(step, vec![value]);
    }

    b.switch_to(step);
    let one = b.emit(Kind::Int, Op::Int(1));
    let i_next = b.emit(Kind::Int, Op::IntAdd(i, one));
    b.jump(header, vec![i_next, next]);

    // An accumulator that started as `[]`, whose body fills it: from the second time round
    // it holds what the body pushed, so it has the filled array's kind, to be released as
    // one (with its elements). The empty array it starts as is laid out the same.
    if let (Kind::Array(started), Kind::Array(filled)) = (acc_kind, finished_kind) {
      if started != filled && self.generator.array_elem(started).is_none() {
        b.set_kind(acc, finished_kind);
        b.set_kind(next, finished_kind);
      }
    }
    // The loop's value: what it finished with, or a `break`'s, of any of their kinds.
    b.set_kind(finished_value, finished_kind);
    let kind = breaks
      .iter()
      .map(|(_, v)| b.kind(*v))
      .fold(finished_kind, |k, v| self.generator.join_or_union(k, v));
    let result = b.block_param(exit, kind, None);
    for (end, v) in std::iter::once((finished, finished_value)).chain(breaks) {
      b.switch_to(end);
      let v = self.coerce(b, v, kind)?;
      b.jump(exit, vec![v]);
    }
    b.switch_to(exit);
    let (Some((option, none, _, _)), Some(option_name)) = (first, lp.from_first) else {
      // A loop the checker worked out gives one of these kinds, known: that one.
      return self.narrow_to_ty(b, result, lp.ty).map(Ok);
    };
    // With `||`: what was built, if an element was found to start it.
    let built = match option_argument(lp.ty, option_name) {
      Some(ty) => self.narrow_to_ty(b, result, &ty)?,
      None => result,
    };
    let done = b.block();
    let gives = b.block_param(done, option, None);
    let some = self.option(b, option_name, Some(built), option)?;
    b.jump(done, vec![some]);
    b.switch_to(none);
    let nothing = self.option(b, option_name, None, option)?;
    b.jump(done, vec![nothing]);
    b.switch_to(done);
    Ok(Ok(gives))
  }
}

impl Lowerer<'_, '_> {
  /// `init`, what a loop starts from, where the loop's type doesn't say all it may become (an
  /// `object`'s doesn't say its fields): with room for what `body` gives, too.
  fn with_room_for(
    &mut self,
    b: &mut FunctionBuilder,
    init: Var,
    body: &TypedDatabaseIdx,
  ) -> Result<Var, String> {
    let given = self.generator.tycheck.ty_db.expr(body).ty();
    let Some(given) = self.kind_of_possible(&given) else {
      return Ok(init);
    };
    let both = self.generator.join_or_union(b.kind(init), given);
    if matches!(both, Kind::Union(_)) && both != b.kind(init) && self.fits_in(b.kind(init), both) {
      self.coerce(b, init, both)
    } else {
      Ok(init)
    }
  }

  /// `while condition |init| |state| body`: the state, which each time round the body's
  /// value replaces while the condition holds. Without a state, nothing (a zero).
  ///
  /// ```text
  ///   entry:   jump header(init)
  ///   header(s): branch condition body finished(s)
  ///   body:    v = body; jump header(v)
  ///   exit(result)
  /// ```
  #[allow(clippy::too_many_arguments)]
  fn while_loop(
    &mut self,
    b: &mut FunctionBuilder,
    condition: &TypedDatabaseIdx,
    state: Option<(&str, &TypedDatabaseIdx)>,
    state_ty: &Ty,
    body: &TypedDatabaseIdx,
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Var, String> {
    let may = state.is_some_and(|(_, init)| self.may_be_numbers(init));
    self.starting_again(b, may, |this, b, start| {
      this.while_loop_from(b, condition, state, state_ty, body, ty, scope, start)
    })
  }

  /// [`Lowerer::while_loop`], its state of kind `start` if that's given: see
  /// [`Lowerer::for_loop_from`].
  #[allow(clippy::too_many_arguments)]
  fn while_loop_from(
    &mut self,
    b: &mut FunctionBuilder,
    condition: &TypedDatabaseIdx,
    state: Option<(&str, &TypedDatabaseIdx)>,
    state_ty: &Ty,
    body: &TypedDatabaseIdx,
    ty: &Ty,
    scope: &Scope,
    start: Option<Kind>,
  ) -> Result<Result<Var, Kind>, String> {
    let init = match state {
      Some((_, init)) => self.expr(b, init, scope)?,
      None => b.emit(Kind::Number, Op::Number(0.0)),
    };
    let init = match start {
      Some(kind) => self.numbers_as(b, init, kind)?,
      None => init,
    };
    // The state's kind is fixed before the body is lowered: the one its type gives, when
    // the starting value fits in it (`|[]|`, building an array of numbers).
    let init = match self.generator.kind_from_ty(state_ty) {
      Some(whole)
        if state.is_some()
          && start.is_none()
          && self.are_arrays_of_other_numbers(b.kind(init), whole) =>
      {
        self.numbers_as(b, init, whole)?
      }
      Some(whole)
        if state.is_some()
          && !self.are_arrays_of_other_numbers(b.kind(init), whole)
          && !start.is_some_and(|kind| self.is_too_narrow(whole, kind))
          && whole != b.kind(init)
          && (self.fits_in(b.kind(init), whole) || self.goes_in(b.kind(init), whole)) =>
      {
        self.coerce(b, init, whole)?
      }
      _ => init,
    };
    let init = match state_ty {
      Ty::Object(None) if state.is_some() => self.with_room_for(b, init, body)?,
      _ => init,
    };
    let state_kind = b.kind(init);
    let header = b.block();
    let body_bb = b.block();
    let finished = b.block();
    let exit = b.block();
    let s = b.block_param(header, state_kind, state.map(|(name, _)| name));
    let finished_value = b.block_param(finished, state_kind, None);
    b.jump(header, vec![init]);

    b.switch_to(header);
    let mut scope = scope.clone();
    if let Some((name, _)) = state {
      b.bind(&mut scope, name, s);
    }
    let go = self.expect_bool(b, condition, &scope)?;
    b.branch(go, (body_bb, vec![]), (finished, vec![s]));

    b.switch_to(body_bb);
    let met = self.joined_numbers.len();
    self.loops.push(LoopExits {
      so_far: s,
      closings: self.closings.len(),
      breaks: Vec::new(),
    });
    let value = self.expr(b, body, &scope);
    let breaks = self.loops.pop().map(|l| l.breaks).unwrap_or_default();
    let value = value?;
    if self.nevers.contains(&value) {
      // A body that always `break`s never goes round again.
      b.terminate(super::Terminator::Abort);
    } else if !b.is_terminated() {
      let next = if state.is_none() {
        s
      } else if let Some(wider) = self.filled_map(state_kind, b.kind(value)) {
        return Ok(Err(wider));
      } else if !self.is_said(state_ty, state_kind, body)
        && self.is_too_narrow(state_kind, b.kind(value))
      {
        let init = state.map(|(_, e)| (*e, init)).filter(|_| start.is_none());
        return Ok(Err(self.holds_both(
          b,
          state_kind,
          b.kind(value),
          init,
          met,
        )));
      } else if b.kind(value) == state_kind {
        value
      } else if self.fits_in(b.kind(value), state_kind) || self.goes_in(b.kind(value), state_kind) {
        self.coerce(b, value, state_kind)?
      } else if self.goes_in(state_kind, b.kind(value)) {
        // A `[]` in the state that the body fills, beside one that it leaves (whose elements
        // nothing says, so neither does the state's type).
        return Ok(Err(b.kind(value)));
      } else {
        return Err(
          "LLVM backend: a `while` loop's body must give the same kind of value as its state"
            .to_string(),
        );
      };
      b.jump(header, vec![next]);
    }

    // The loop's value: the state it ended with, or a `break`'s, of any of their kinds.
    let kind = breaks
      .iter()
      .map(|(_, v)| b.kind(*v))
      .fold(state_kind, |k, v| self.generator.join_or_union(k, v));
    let result = b.block_param(exit, kind, None);
    for (end, v) in std::iter::once((finished, finished_value)).chain(breaks) {
      b.switch_to(end);
      let v = self.coerce(b, v, kind)?;
      b.jump(exit, vec![v]);
    }
    b.switch_to(exit);
    if state.is_none() {
      return Ok(Ok(result));
    }
    self.narrow_to_ty(b, result, ty).map(Ok)
  }
}

/// The parts of a `for` expression.
/// What a loop is over.
enum Elements {
  /// An array's elements, of this kind (`None` for `[]`, which has none), or the bytes of
  /// bytes.
  Of { xs: Var, elem: Option<Kind> },
  /// This many numbers (none if it's negative), counting up from `first`, an integer, or
  /// from 0: a range, for which there's no array.
  Counted {
    first: Option<Var>,
    len: Var,
    elem: Kind,
  },
}

impl Elements {
  fn kind(&self) -> Option<Kind> {
    match self {
      Elements::Of { elem, .. } => *elem,
      Elements::Counted { elem, .. } => Some(*elem),
    }
  }

  fn length(&self, b: &mut FunctionBuilder) -> Var {
    match self {
      Elements::Of { xs, .. } => Lowerer::length_of(b, *xs),
      Elements::Counted { len, .. } => *len,
    }
  }

  /// The one at `i`, an integer less than the length.
  fn at(&self, b: &mut FunctionBuilder, i: Var, elem: Kind) -> Var {
    match self {
      Elements::Of { xs, .. } => Lowerer::element_at(b, *xs, i, elem),
      Elements::Counted { first, elem, .. } => {
        let n = match first {
          Some(first) => b.emit(Kind::Int, Op::IntAdd(*first, i)),
          None => i,
        };
        if *elem == Kind::Number {
          b.emit(Kind::Number, Op::IntToNumber(n))
        } else {
          b.emit(*elem, Op::Convert(n))
        }
      }
    }
  }
}

struct Loop<'a> {
  /// Whether nothing uses the loop's value.
  discarded: bool,
  binding: &'a str,
  iterable: &'a TypedDatabaseIdx,
  where_clause: Option<&'a TypedDatabaseIdx>,
  acc_init: Option<&'a TypedDatabaseIdx>,
  /// With no starting value: what the `Option` it gives is called.
  from_first: Option<&'a str>,
  fold_acc: Option<&'a str>,
  fold_index: Option<&'a str>,
  body: &'a TypedDatabaseIdx,
  ty: &'a Ty,
}

/// `T`, in `Option<T>` (called `option` here).
fn option_argument(ty: &Ty, option: &str) -> Option<Ty> {
  ty.members().iter().find_map(|m| match m {
    Ty::Instance(name, args, _) if name.split_once("::").is_some_and(|(e, _)| e == option) => {
      args.first().cloned()
    }
    _ => None,
  })
}

/// The LLVM intrinsic a `math` module leaf is, or the C library's function, and how many numbers it takes.
fn math_intrinsic(name: &str) -> Option<(&'static str, usize)> {
  Some(match name {
    "__floor" => ("llvm.floor.f64", 1),
    "__ceil" => ("llvm.ceil.f64", 1),
    "__trunc" => ("llvm.trunc.f64", 1),
    "__round" => ("llvm.round.f64", 1),
    "__abs" => ("llvm.fabs.f64", 1),
    "__sqrt" => ("llvm.sqrt.f64", 1),
    "__exp" => ("llvm.exp.f64", 1),
    "__ln" => ("llvm.log.f64", 1),
    "__log2" => ("llvm.log2.f64", 1),
    "__log10" => ("llvm.log10.f64", 1),
    "__pow" => ("llvm.pow.f64", 2),
    "__sin" => ("llvm.sin.f64", 1),
    "__cos" => ("llvm.cos.f64", 1),
    "__tan" => ("llvm.tan.f64", 1),
    "__asin" => ("llvm.asin.f64", 1),
    "__acos" => ("llvm.acos.f64", 1),
    "__atan" => ("llvm.atan.f64", 1),
    "__atan2" => ("llvm.atan2.f64", 2),
    "__sinh" => ("llvm.sinh.f64", 1),
    "__cosh" => ("llvm.cosh.f64", 1),
    "__tanh" => ("llvm.tanh.f64", 1),
    "__fma" => ("llvm.fma.f64", 3),
    // (`llvm.roundeven` becomes a function not every C library has, where the processor can't. This rounds
    // the way that's set, which no program changes.)
    "__round_even" => ("llvm.rint.f64", 1),
    // LLVM has none for these.
    "__asinh" => ("asinh", 1),
    "__acosh" => ("acosh", 1),
    "__atanh" => ("atanh", 1),
    "__log1p" => ("log1p", 1),
    "__expm1" => ("expm1", 1),
    "__cbrt" => ("cbrt", 1),
    "__hypot" => ("hypot", 2),
    _ => return None,
  })
}

/// A struct field's name and the kind its declared type gives, if the backend can tell.
type FieldKind = (String, Option<Kind>);

/// Whether `ty` has a channel in it that doesn't say what it carries.
fn carries_unknown(ty: &Ty) -> bool {
  match ty {
    Ty::Channel(carried) => carried.has_unknown() || TyCheck::mentions_param(carried),
    Ty::Instance(_, args, _) => args.iter().any(|t| matches!(t, Ty::Generic)),
    _ => false,
  }
}

/// Of two kinds of number that should be one, the higher isn't what a number written in the program
/// is by itself: an `i32`, or an `i64` if it's large, or an `f64` if it has decimals.
fn least_likely_written(kind: Kind) -> u8 {
  use tycheck::typed_hir::NumTy;
  match kind.num_ty() {
    Some(NumTy::I32) => 0,
    Some(NumTy::I64) => 1,
    Some(NumTy::F64) => 2,
    _ => 3,
  }
}

/// The name an `Option` type's variants are under (`Option`, or as a module has it), from
/// its `None`.
fn option_name(ty: &Ty) -> Option<String> {
  let Ty::Union(members) = ty else {
    return None;
  };
  members.iter().find_map(|m| match m {
    Ty::Instance(name, _, _) => name.to_string().strip_suffix("::None").map(str::to_string),
    _ => None,
  })
}

/// The kind of what the C runtime gives for a value crossing as `c`: an address as an `Int`.
fn foreign_kind(c: hir::CType) -> Kind {
  use hir::CType;
  match c {
    CType::Num(t) => Kind::number(t),
    CType::Bool => Kind::Bool,
    CType::MadeText => Kind::Str,
    CType::MadeBytes => Kind::Bytes,
    _ => Kind::Int,
  }
}

/// What the runtime's table of handles knows a handle's type by: its name, qualified, so
/// two modules' `File`s are two types.
fn handle_key(ty: &Ty) -> String {
  match ty {
    Ty::Instance(name, _, _) => name.to_string(),
    other => other.written().to_string(),
  }
}

/// A type's name as its module writes it: `File`, not `files/File`.
fn short_type_name(ty: &Ty) -> String {
  let written = ty.written().to_string();
  written
    .rsplit(['/', ':'])
    .next()
    .unwrap_or(&written)
    .to_string()
}
