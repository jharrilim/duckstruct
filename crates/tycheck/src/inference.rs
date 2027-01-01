//! Type inference for the Duckstruct language. It does more than just inference.
//! It acts as a partial evaluator for code during type checking.
//! It also has the ability to refine parameter types based on the context of the function call.

mod access;
mod annotations;
mod arguments;
mod arms;
mod carried;
mod compared;
mod control;
mod coverage;
mod endless;
pub(crate) mod function_values;
mod functions;
mod held;
pub mod hosts;
mod index;
mod interpolation;
pub(crate) mod maps;
mod methods;
mod mixes;
pub(crate) use mixes::mixes_numbers;
mod names;
mod narrowing;
mod numbers;
mod opaque;
mod operators;
mod ops;
mod patterns;
mod primitives;
mod ranges;
mod repeats;
mod stored;
mod suspects;
mod tasks;
mod traits;
mod tries;
mod wanted;
mod written;

pub use compared::ComparedStructs;

use data_structures::{FxHashMap, FxHashSet};
use diagnostics::Diagnostic;
use std::rc::Rc;

use crate::diagnostics::{CallPath, Diagnostics};
use crate::primitive_methods::PrimitiveMethodDescriptor;
use crate::primitive_methods::PrimitiveReceiverKind;
use crate::scope::{is_name_for, written_name, Later, PendingDef, Scope, Unfinished};
use crate::typed_db::{TypedDatabase, TypedDatabaseIdx};
use crate::typed_hir::{
  ArrayTy, CMemoryOp, FunctionDef, Name, NumTy, Ty, TypedExpr, TypedStmt, OPERATORS,
};
use ast::Expr as AstExpr;
use data_structures::{index_map, FxIndexMap};
use hir::{expr::Expr, pat::Pat, stmt::Stmt, DatabaseIdx};
use syntax::{TextRange, TextSize};

/// Map from module name to its type-checked state (for resolving `foo::bar` and use bindings).
pub type ModuleMap<'a> = FxHashMap<String, &'a TyCheck>;

#[derive(Debug)]
pub enum Either<A, B> {
  Left(A),
  Right(B),
}

/// A trait method's annotations as written: parameter types (lined up with its
/// parameters) and return type.
#[derive(Debug, Clone, PartialEq)]
pub struct TraitSignature {
  pub params: Vec<String>,
  /// For each parameter with a default, the function that gives it.
  pub defaults: Vec<Option<String>>,
  pub param_types: Vec<Option<hir::ty::TypeExpr>>,
  pub ret: Option<hir::ty::TypeExpr>,
}

/// What a variable refers to.
#[derive(Clone, Debug)]
enum Refers {
  /// What it's defined as.
  To(TypedDatabaseIdx),
  /// A function that had no definition yet where it's written.
  Later(Rc<Later>),
}

/// See [`TyCheck::host_names`].
pub type HostNames = fn(&str) -> Vec<(&'static str, &'static str)>;
/// A method whose body is being checked, where it's written.
#[derive(Debug)]
struct MethodChecked {
  name: String,
  /// The types its impl is for.
  types: Vec<String>,
  /// How many functions' bodies its own is in, with itself.
  depth: usize,
  is_async: bool,
  /// Whether it uses `?`.
  has_try: bool,
  /// Whether it calls itself, on any value of those types.
  calls_itself: bool,
}

/// An impl being checked: its trait, the types it's for, and its methods. They may be called in it, on any
/// value of the type, before what they give is known.
type ImplMaking = (String, Vec<String>, FxIndexMap<String, DeclaredMethod>);

/// How a method of an impl is declared.
#[derive(Debug, Clone)]
struct DeclaredMethod {
  /// The type of each parameter where it's written, `self` first.
  params: Vec<Option<hir::ty::TypeExpr>>,
  /// The type of what it gives, if it's written and the method has no type parameters.
  gives: Option<hir::ty::TypeExpr>,
}

#[derive(Debug)]
pub struct TyCheck {
  pub hir_db: Rc<hir::Database>,
  pub ty_db: TypedDatabase,
  /// The standard library module that exports a name, if any (`pi` → `math`), to suggest
  /// its `use` when the name isn't defined. Set by the compiler, which has the library.
  pub stdlib_exports: Option<fn(&str) -> Option<&'static str>>,
  /// Every member of a type of `browser`'s, by name, each with the browser's own for it: a program
  /// is only given those it names.
  pub host_names: Option<HostNames>,
  /// Whether a linked module is the standard library's (`http`): its traits come with the
  /// types it declares (see `opaque.rs`). Set by the compiler, which has the library.
  pub stdlib_modules: Option<fn(&str) -> bool>,
  /// Whether it's for JavaScript, where nothing can wait for a task that's already running
  /// without pausing: giving one to a `sync` call is an error. Set by the compiler.
  pub for_js: bool,
  /// Whether functions that are values get versions for what they're called with, as
  /// JavaScript's do (see `function_values.rs`). Set by the compiler: a native build makes
  /// its own.
  pub versions_values: bool,
  /// The files it's made of, for `assert` and `here()` to say where they are. Set by the
  /// compiler, which has them.
  pub files: crate::places::Files,
  /// What the names of the built-in functions mean where nothing else has them.
  built_ins: FxHashSet<TypedDatabaseIdx>,
  /// What the name `assert` means where nothing else has it.
  assert_builtin: Option<TypedDatabaseIdx>,
  /// The linked module whose code is being checked (`None`: the program's own). See
  /// [`Diagnostics::context`].
  origin: Option<Rc<str>>,
  /// The call in the program's own code that led into the module code being checked.
  entry_call: Option<syntax::TextRange>,
  /// The calls made in modules' code since then.
  module_calls: CallPath,
  /// The linked modules whose own mistakes are looked for, by name (see `suspects.rs`). Set by the
  /// compiler: those that nothing else checks.
  pub looks_into: FxHashSet<String>,
  /// Those that may have some.
  pub suspects: FxHashSet<String>,
  /// The one of them whose own statement is being checked.
  owner: Option<Rc<str>>,
  /// The place of the last file that what's been checked since that began goes by.
  last_place: std::cell::Cell<usize>,
  #[allow(unused)]
  pub diagnostics: Diagnostics,
  /// What the checked file's names are, for an editor to show (see `names.rs`).
  names: names::Names,
  /// Built-in methods on primitives (e.g. array `length`), from `duckstruct-std` when compiling.
  pub(crate) primitive_methods: Option<&'static [PrimitiveMethodDescriptor]>,
  /// Whether the expression being checked is the prelude's code.
  prelude_code: bool,
  /// The call being checked, as `infer_function_call` is called for it.
  calling: Option<DatabaseIdx>,
  /// Whether the field access about to be checked is what a call calls (`a.b()`): a
  /// method's name, which may be a trait's, rather than a field read.
  called_access: bool,
  /// How many calls of a function from inside its own body have been met with no guess
  /// yet for what they give (see `infer_function`).
  unguessed_calls: usize,
  /// How many `if`s have left such a call's branch out of their type (see
  /// `infer_conditional`).
  left_out_branches: usize,
  /// Whether an `if` keeps such a branch, making its type unknown: set where no guess
  /// held.
  keep_unguessed_branches: bool,
  trait_requirements: FxIndexMap<String, FxIndexMap<String, usize>>,
  impl_registry: FxHashSet<(String, String)>,
  /// The methods of each impl checked, by its trait and type, and where the first is written (if
  /// it has any).
  impls_made: FxHashMap<ImplAt, Vec<TypedDatabaseIdx>>,
  /// The operators' traits that types of the program's implement, wherever they do, and those types
  /// (see `operators.rs`), each with the place of the first file that has such an impl.
  operator_impls: FxHashMap<(String, String), usize>,
  /// The program's types that say how they're written, by implementing `ToString` (see
  /// `interpolation.rs`), each with the place of the first file that has it do so.
  text_impls: FxHashMap<String, usize>,
  /// The `to_string` of each, the type it's for, and the module it's in: checked once everything's
  /// defined.
  own_texts: Vec<(TypedDatabaseIdx, String, Option<Rc<str>>)>,
  /// The impls being checked (see `ImplMaking`).
  impls_making: Vec<ImplMaking>,
  /// The methods of those impls whose own bodies are being checked, innermost last.
  methods_checked: Vec<MethodChecked>,
  /// The methods that impls anywhere in the program give each type (and each variant of an enum): the
  /// trait, the method, how many parameters it has, and the place of the file it's in. A method may call
  /// one of an impl that's further down.
  impls_ahead: FxHashMap<String, Vec<(String, String, usize, usize)>>,
  /// Each type's `impl T { .. }` blocks, in order. What one has without a `self` (`T::make`) is a function,
  /// checked ahead of the block's methods, which it may call as they may each other.
  /// Each with the place of the file it's in.
  own_impls: FxHashMap<String, Vec<(ImplMaking, usize)>>,
  pub(crate) trait_impl_methods: FxHashMap<(String, String, String), TypedDatabaseIdx>,
  /// Each impl method's checked function, and the HIR function it was checked from.
  impl_method_sources: FxHashMap<TypedDatabaseIdx, DatabaseIdx>,
  /// The trait method implementations whose purity is being worked out (see `is_pure`).
  pub(crate) pure_functions_in_progress: std::cell::RefCell<FxHashSet<TypedDatabaseIdx>>,
  /// See [`TyCheck::uses_block_names`].
  block_methods: FxHashSet<TypedDatabaseIdx>,
  struct_names: FxHashSet<String>,
  /// Each generic struct's type parameters (`Pair` to `A`, `B`); an enum's variants have
  /// the enum's.
  pub struct_params: FxIndexMap<String, Vec<String>>,
  /// The type parameters of the declaration being checked, which its field types may use.
  type_param_scope: Vec<String>,
  /// What the type parameters in scope are in the function body being checked: what their
  /// bounds allow, or in the body as it's checked for one call, what the call gives them.
  body_type_params: FxIndexMap<String, Ty>,
  /// Those in scope in each function's body, by its definition, as their bounds have them
  /// (or, of a function defined in a body checked for one call, what that gave them).
  type_params_in: FxHashMap<TypedDatabaseIdx, FxIndexMap<String, Ty>>,
  /// What a `let` in a generic function's body is given that takes its type from what's declared,
  /// where that's of its type parameters: a channel (`let c: Channel<T> = channel()`), and each number
  /// written in the program (`let zero: T = 0`). With the type as written: what it is differs from
  /// call to call.
  pub lets_of_params: FxHashMap<TypedDatabaseIdx, Ty>,
  /// A generic function's parameters typed with its type parameters (`p: Pair<A, B>`), by
  /// parameter, as written; calls check the type parameters agree.
  pub generic_param_types: FxHashMap<TypedDatabaseIdx, Ty>,
  /// A generic function's declared result written with its type parameters (and where),
  /// by function, checked at each call.
  generic_ret_types: FxHashMap<TypedDatabaseIdx, (Ty, TextRange)>,
  /// The same with every type parameter unknown (see [`TyCheck::declared_open`]).
  open_ret_types: FxHashMap<TypedDatabaseIdx, Ty>,
  /// The functions whose calls go by the types they're written with (see `written.rs`), with the
  /// result (an async one's value).
  written_results: FxHashMap<TypedDatabaseIdx, Ty>,
  /// What each function needs that had no definition yet where it's defined: the functions further
  /// down that its body uses, or one that it calls does, and methods beside it (see `written.rs`).
  needs: FxHashMap<TypedDatabaseIdx, Vec<written::Need>>,
  /// Those that something's used in that wasn't known yet where they're defined.
  unsure: FxHashSet<TypedDatabaseIdx>,
  /// The functions being checked, innermost last.
  checking: Vec<written::Checking>,
  /// Functions declared to return a type, where what the body gives may only be known at a call, as
  /// with a parameter that isn't declared to be one: where that type is written.
  unsure_ret_types: FxHashMap<TypedDatabaseIdx, TextRange>,
  /// What the `?`s of each function being checked (innermost last), and of the top level,
  /// take apart.
  try_scopes: Vec<tries::TryScope>,
  /// What the `break`s of each loop being checked (innermost last) give it.
  loop_scopes: Vec<control::LoopScope>,
  /// Each annotated function's declared result (its value's, for an async one), where its
  /// type is the body's, perhaps narrower (`Result::Ok<number, _>` for a body that only
  /// gives an `Ok`).
  declared_ret_types: FxHashMap<TypedDatabaseIdx, Ty>,
  /// Each enum's variants (`E` to `E::A`, `E::B`, ...), in order: an enum is a struct per
  /// variant, named `E::A`, and `E` as a type is the union of them.
  enum_variants: FxIndexMap<String, Vec<String>>,
  /// The names of each variant's fields, as written.
  variant_fields: FxHashMap<String, Vec<String>>,
  /// The structs and variants whose fields have no names (`struct Meters(f64)`), and how
  /// many each has. The fields are called `0`, `1`, ..., as a tuple's elements are.
  positional: FxHashMap<String, usize>,
  /// The traits this module defines, known before their definitions are checked, so a
  /// trait name can be a type anywhere in the file.
  trait_names: FxHashSet<String>,
  /// Each struct's declared fields and their types, in declaration order.
  pub struct_fields: FxIndexMap<String, Vec<(String, Ty)>>,
  /// For each struct with defaults, the fields that have one, each with the function that
  /// gives it.
  struct_defaults: FxIndexMap<String, FxIndexMap<String, String>>,
  /// For each function with parameter defaults, the functions that give them, lined up
  /// with its parameters.
  param_defaults: FxHashMap<TypedDatabaseIdx, Vec<Option<String>>>,
  /// The named functions being checked, outermost first, for calls to themselves.
  defining: Vec<(String, arguments::CallSignature, DatabaseIdx)>,
  /// How many arguments have been worked out before their call, to keep their order.
  arguments_before: usize,
  /// The `opaque struct`s (see `opaque.rs`).
  opaque_structs: FxHashSet<String>,
  /// The linked module whose code is being checked (`None`: the program's, the
  /// prelude's, or the checked file's own).
  code_module: Option<Rc<str>>,
  /// Each trait's method signatures as written (parameter and return annotations), which
  /// impl methods inherit.
  pub trait_signatures: FxIndexMap<String, FxIndexMap<String, TraitSignature>>,
  /// Parameters with a type annotation: their type is what was written, not learned from
  /// how the body uses them.
  annotated_params: FxHashSet<TypedDatabaseIdx>,
  /// Loop elements whose fields are learned from use, like an unannotated parameter's:
  /// the first pass over a loop sees an element as an object of unknown fields.
  learned_elements: FxHashSet<TypedDatabaseIdx>,
  /// Functions whose bodies are being re-inferred for a call right now, innermost last.
  /// Used to stop inlining a recursive function whose recursion cannot be decided.
  inlining: Vec<TypedDatabaseIdx>,
  /// How much of what's around the code being checked may not run: branches of a condition that isn't
  /// known, what comes after a `?`, and the like.
  undecided: usize,
  /// What that was where the body of each of `inlining` began.
  undecided_at: Vec<usize>,
  /// What each of those was given, by its place in `inlining`.
  inlining_given: Vec<Vec<Ty>>,
  /// Calls, of the function whose body they're in, that give what it does, whatever that
  /// is: it's given values of the same types again (see `gives_what_its_function_does`).
  same_again: FxHashSet<TypedDatabaseIdx>,
  /// Calls of the method whose body they're in, where it's written, each with whether that's async: then
  /// awaiting one gives what the method's body does.
  own_calls: FxHashMap<TypedDatabaseIdx, bool>,
  /// Functions that call themselves with a new type each time (`grows([x])`), so that their
  /// versions have no end (see `number_version`), and those of them that were reported.
  endless: FxHashMap<TypedDatabaseIdx, bool>,
  /// The bodies of the functions reported for giving what they give in something more (`endless.rs`).
  endless_results: FxHashSet<DatabaseIdx>,
  /// What methods called on arrays may be given, in bodies checked again (see `held.rs`).
  held: held::Held,
  /// What each variable refers to: what its name means where it's written. Where a call's
  /// body comes to it as an argument, the same name can mean something else.
  refers: FxHashMap<TypedDatabaseIdx, Refers>,
  /// References to another module's items (`use m::{x}`, `m::x`). Their `var` names the
  /// item in that module, so a call through one is typed from the item's signature rather
  /// than by looking the name up here, where it could be a different function.
  imported_refs: FxHashSet<TypedDatabaseIdx>,
  /// Each call's arguments as they're written, by the callee's expression: a call is checked
  /// once for each check of the body it's in, and reading them goes through its syntax.
  written_arguments: FxHashMap<DatabaseIdx, Rc<[ast::expr::Argument]>>,
  /// Function bodies inlined for calls in the current top-level statement (see
  /// `MAX_INLINED_BODIES`).
  inlined_bodies: usize,
  /// What checking function bodies for calls found, for the calls that would find the same.
  repeats: repeats::Repeats,
  /// Hidden names given so far to `let`s in blocks that shadow a name already in scope
  /// (see `infer_block`), numbering each one apart.
  local_shadows: usize,
  /// Functions defined further down being checked ahead of a call to them (see
  /// `call_ahead`), so two that call each other don't check each other forever.
  checking_ahead: Vec<DatabaseIdx>,
  /// Whether one checked ahead uses an operator whose impl is further down still, so that what
  /// it was found to give is only good until that's reached.
  missed_operator: std::cell::Cell<bool>,
  /// What a call gives to each function that calls itself and doesn't declare its result,
  /// worked out where it's defined (see `infer_function`): a call that isn't followed (one
  /// with an unknown argument, inside a call to it) gives that, rather than a type that
  /// isn't known, which a `match` around the call would leave out.
  recursive_results: FxHashMap<TypedDatabaseIdx, Ty>,
  /// What checking ahead found, so a later function is checked once however many calls
  /// to it there are (rather than once per call, which takes exponential time for
  /// functions that each call the next one twice): its definition, keyed by where its
  /// value is and its block's depth, and the type of a call to it, keyed also by the
  /// call's argument types. Forgotten when that block is left (see `forget_ahead`), as
  /// a block checked again (in a call with other arguments) may give other types.
  ahead_defs: FxHashMap<(DatabaseIdx, usize), TypedDatabaseIdx>,
  /// Those of them with mistakes, as they're checked there: what a name they use means may only be
  /// known once they're reached.
  ahead_wrong: FxHashSet<(DatabaseIdx, usize)>,
  ahead_calls: FxHashMap<(DatabaseIdx, usize, String), Ty>,
  /// How many calls of functions further down went by their written types, rather than have those checked
  /// ahead, and whether none is to now (see `written.rs`).
  went_ahead: usize,
  looks_ahead: bool,
  /// What was put in `ahead_defs` and `ahead_calls`, in order: a function whose body is
  /// checked again (see `infer_function`) forgets what checking it before found ahead, as
  /// that was found with an earlier guess for what its call to itself gives.
  ahead_log: Vec<(DatabaseIdx, usize, Option<String>)>,
  /// Calls through a variable holding a computed function value (a call's result, a
  /// lambda, a block), keyed by the call, with the variable reference to call through.
  /// The call itself is typed by following the variable's definition, so its `def` is
  /// the function found there; code generators should instead call the value the
  /// variable holds, which was built where that function's captures are in scope
  /// (`let m = maker(s); m()` with `maker` returning a closure over its locals).
  pub calls_through_variables: FxHashMap<TypedDatabaseIdx, TypedDatabaseIdx>,
  /// Each literal of an array made the type its elements settle on together (`1` in
  /// `[1, 9007199254740993]`, an `i64`), and the flexible literal it was: where the array is
  /// given for one of another number type (`let xs: [u64] = ...`), its elements are that.
  settled_literals: FxHashMap<TypedDatabaseIdx, TypedDatabaseIdx>,
  /// The conversions of numbers that stay the type they were made: those the program writes
  /// (`1 as i64`), and those with a name. Others are of a literal, to the type of what it met.
  kept_casts: FxHashSet<TypedDatabaseIdx>,
  /// The array literals that sets of a declared number type are made from (`[2, 1]` in
  /// `let s: Set<u8> = [2, 1].to_set()`), and that type (see `wanted.rs`).
  wanted_elements: FxHashMap<DatabaseIdx, Ty>,
  /// Expressions written where numbers of any type may be held together (`let xs: [number] =
  /// [n, 0.5]`): see `check_mix`.
  holds_any_number: FxHashSet<DatabaseIdx>,
  /// The errors that stand for what `check_mix` reported.
  reported_mixes: FxHashSet<TypedDatabaseIdx>,
  /// How many loops around here are being checked to learn what their state is.
  learning_loops: usize,
  /// The types that calls are wanted to give, for what the channels they make carry.
  wanted_results: carried::WantedResults,
  /// The types given to arguments that a channel is to carry, by where they're written, as the
  /// check of the definition they're in found them.
  carried: FxHashMap<DatabaseIdx, Ty>,
  /// A call given a number that isn't an `f64` (an `i32`, say), with its function's body
  /// checked for its arguments' types alone, not their values: the body a code generator
  /// that emits a function once for every call (JavaScript) emits a version of the function
  /// from, as an integer's `/` truncates where a float's doesn't. Its parameters are
  /// referred to by name. See `number_version`.
  pub number_versions: FxHashMap<TypedDatabaseIdx, TypedDatabaseIdx>,
  /// Those bodies, by function and argument types (`None` while one is checked, or where
  /// checking it failed).
  version_bodies: FxHashMap<(TypedDatabaseIdx, String), Option<TypedDatabaseIdx>>,
  /// Whether the next body `check_called_body` checks is checked afresh (a version's).
  fresh_body: bool,
  /// Calls met while their version's body is checked (a recursive call): given it after.
  version_callers: FxHashMap<(TypedDatabaseIdx, String), Vec<TypedDatabaseIdx>>,
  /// The versions whose body can't be checked with their arguments' types.
  failed_versions: FxHashSet<(TypedDatabaseIdx, String)>,
  /// What function values are called with, and their versions for that (see
  /// `function_values.rs`).
  pub function_values: function_values::FunctionValues,
  /// The bodies of the top level's functions.
  top_level_functions: FxHashSet<DatabaseIdx>,
  /// Whether what's being checked is a body followed for one call, which isn't in the output.
  follows_call: bool,
  /// Structs some `x is Name` tests for: the JavaScript backend tags their instances, so
  /// the test can be made at runtime.
  pub tested_structs: FxHashSet<String>,
  /// What the program's `extern "js"` blocks declare (see `hosts.rs`).
  hosts: Rc<hir::host::HostTable>,
  /// The call the browser makes of a function it's given: by the call it's given in, and which
  /// of that's arguments it is.
  pub handler_calls: FxHashMap<(TypedDatabaseIdx, usize), TypedDatabaseIdx>,
  /// The same of one in options it's given, by the function.
  pub option_handlers: FxHashMap<TypedDatabaseIdx, TypedDatabaseIdx>,
}

/// How deep calls to one function may be inlined when every argument is a known
/// value (e.g. `fact(10)`), before falling back to an ordinary call of unknown result.
const MAX_CONSTANT_INLINE_DEPTH: usize = 64;
/// How many versions of a function's body may be within each other, for calls it makes to
/// itself with other types, before it's taken to have no end of them.
const MAX_VERSION_DEPTH: usize = MAX_CONSTANT_INLINE_DEPTH + 36;

/// How deep in calls to one function its versions are still for the very functions they're
/// given, rather than for any of their type.
const MAX_FUNCTIONS_GIVEN: usize = 2;
/// How many function bodies one top-level statement may inline for its calls. The depth
/// limit alone still lets a function that calls itself twice (`fib(40)`) inline 2^depth
/// bodies; past this budget a call is kept with a result that isn't known.
const MAX_INLINED_BODIES: usize = 20_000;
/// How many bodies one top-level statement may have checked, loops' bodies for each known
/// element included, for a loop over known elements to be worked out element by element
/// (see `TyCheck::unrolls`). Each element is a check of the loop's body, with calls in it
/// checked again for that element, and loops nest: two loops over 64 elements, in a
/// function called for each of a few known arrays, are tens of thousands of checks for
/// one statement. Past this, a loop's type is the one its body gives for any element.
const MAX_UNROLLED_BODIES: usize = 4_096;
/// Stack to keep free before inferring an expression; with less, `infer_expr` moves to a
/// new segment of `STACK_SEGMENT` bytes.
const RED_ZONE: usize = 256 * 1024;
const STACK_SEGMENT: usize = 4 * 1024 * 1024;

/// An impl: its trait and type, and where its first method is written.
type ImplAt = ((String, String), Option<DatabaseIdx>);

impl TyCheck {
  /// Whether this is the prelude's code, checked without knowing of any built-in method
  /// (as the checker's own tests check): its calls of them are taken on trust.
  pub(crate) fn trusts_builtins(&self) -> bool {
    self.primitive_methods.is_none() && self.prelude_code
  }

  pub fn new(hir_db: hir::Database) -> Self {
    // The types' statements: the top level's, and those in blocks, which have names of their own.
    let top_level = hir_db.defs_iter().into_iter().map(|(_, stmt)| stmt);
    let types: Vec<Stmt> = top_level
      .chain(hir_db.block_stmts())
      .filter(|stmt| matches!(stmt, Stmt::StructDef { .. } | Stmt::TraitDef { .. }))
      .cloned()
      .collect();
    let operators: Vec<&str> = OPERATORS
      .iter()
      .map(|(name, _)| hir_db.prelude_name(name))
      .collect();
    let stmts = || {
      let top_level = hir_db.defs_iter().into_iter().map(|(_, stmt)| stmt);
      top_level.chain(hir_db.block_stmts())
    };
    // (One with no methods is a mistake, told of where it is.)
    let place = |methods: &[hir::stmt::ImplMethod]| {
      let first = methods.first();
      first.map_or(usize::MAX, |m| hir_db.place_of(m.value))
    };
    let to_string = hir_db.prelude_name(interpolation::TO_STRING);
    let mut text_impls: FxHashMap<String, usize> = FxHashMap::default();
    let mut operator_impls: FxHashMap<(String, String), usize> = FxHashMap::default();
    for stmt in stmts() {
      let Stmt::ImplDef {
        trait_name,
        for_type,
        methods,
      } = stmt
      else {
        continue;
      };
      let at = place(methods);
      if trait_name == to_string && !interpolation::WITH_TEXT.contains(&for_type.as_str()) {
        let first = text_impls.entry(for_type.clone()).or_insert(at);
        *first = at.min(*first);
      }
      if operators.contains(&trait_name.as_str()) {
        let of = (trait_name.clone(), for_type.clone());
        let first = operator_impls.entry(of).or_insert(at);
        *first = at.min(*first);
      }
    }
    let top_level = hir_db.defs_iter().into_iter().map(|(_, stmt)| stmt);
    let mut impls_ahead: FxHashMap<String, Vec<(String, String, usize, usize)>> =
      FxHashMap::default();
    let mut own_impls: FxHashMap<String, Vec<(ImplMaking, usize)>> = FxHashMap::default();
    for stmt in top_level.chain(hir_db.block_stmts()) {
      let Stmt::ImplDef {
        trait_name,
        for_type,
        methods,
      } = stmt
      else {
        continue;
      };
      if hir::own_trait_type(trait_name).is_some() {
        let making = (
          trait_name.clone(),
          vec![for_type.clone()],
          traits::declared_methods(&hir_db, methods),
        );
        let of_type = own_impls.entry(for_type.clone()).or_default();
        of_type.push((making, place(methods)));
      }
      let at = place(methods);
      let of_type = impls_ahead.entry(for_type.clone()).or_default();
      of_type.extend(
        methods
          .iter()
          .filter_map(|m| match hir_db.get_expr(&m.value) {
            Expr::Function { params, .. } => {
              Some((trait_name.clone(), m.name.clone(), params.len(), at))
            }
            _ => None,
          }),
      );
    }
    let mut struct_names: FxHashSet<String> = FxHashSet::default();
    let mut struct_params: FxIndexMap<String, Vec<String>> = FxIndexMap::default();
    let mut enum_variants: FxIndexMap<String, Vec<String>> = FxIndexMap::default();
    let mut variant_fields: FxHashMap<String, Vec<String>> = FxHashMap::default();
    let mut positional: FxHashMap<String, usize> = FxHashMap::default();
    let mut trait_names: FxHashSet<String> = FxHashSet::default();
    for stmt in &types {
      match stmt {
        Stmt::StructDef {
          name,
          type_params,
          fields,
          ..
        } => {
          struct_names.insert(name.clone());
          if hir::ty::are_positional(fields) {
            positional.insert(name.clone(), fields.len());
          }
          if !type_params.is_empty() {
            struct_params.insert(name.clone(), type_params.clone());
          }
          if let Some((enum_name, _)) = name.split_once("::") {
            let variants = enum_variants.entry(enum_name.to_string()).or_default();
            variants.push(name.clone());
            let fields = fields.iter().map(|f| f.name.clone()).collect();
            variant_fields.insert(name.clone(), fields);
          }
        }
        Stmt::TraitDef { name, .. } => {
          trait_names.insert(name.clone());
        }
        _ => {}
      }
    }
    for (name, variants) in &enum_variants {
      if let Some(methods) = impls_ahead.get(name).cloned() {
        for variant in variants {
          let of_variant = impls_ahead.entry(variant.clone()).or_default();
          of_variant.extend(methods.iter().cloned());
        }
      }
    }
    // (An impl for an enum is one for each of its variants.)
    for (name, blocks) in &mut own_impls {
      if let Some(variants) = enum_variants.get(name) {
        for ((_, types, _), _) in blocks {
          types.clone_from(variants);
        }
      }
    }
    crate::typed_hir::register_enums(
      enum_variants
        .iter()
        .map(|(name, variants)| (name.clone(), variants.clone())),
    );
    // Each trait's methods and signatures, up front, so code before a trait's definition
    // can use it as a type. (Its definition registers them again, reporting bad types.)
    let mut trait_requirements: FxIndexMap<String, FxIndexMap<String, usize>> =
      FxIndexMap::default();
    let mut trait_signatures: FxIndexMap<String, FxIndexMap<String, TraitSignature>> =
      FxIndexMap::default();
    for stmt in &types {
      if let Stmt::TraitDef { name, methods, .. } = stmt {
        trait_requirements.insert(
          name.clone(),
          methods
            .iter()
            .map(|m| (m.name.clone(), m.params.len()))
            .collect(),
        );
        trait_signatures.insert(
          name.clone(),
          methods
            .iter()
            .map(|m| {
              (
                m.name.clone(),
                TraitSignature {
                  params: m.params.clone(),
                  defaults: m.defaults.clone(),
                  param_types: m.param_types.clone(),
                  ret: m.ret.clone(),
                },
              )
            })
            .collect(),
        );
      }
    }
    // Messages name a linked module's items, and a block's, by their own names (`square`, not
    // `lib/shapes/square`). Longest first: `shapes/` is also the end of
    // `geometry/shapes/`.
    let hosts = Rc::new(hir_db.hosts());
    let mut qualifiers: Vec<String> = hir_db
      .name_owners()
      .map(|m| hir::qualified(m, ""))
      .collect();
    qualifiers.sort_by_key(|q| std::cmp::Reverse(q.len()));
    let diagnostics = Diagnostics {
      qualifiers,
      ..Diagnostics::default()
    };
    Self {
      hir_db: Rc::new(hir_db),
      hosts,
      handler_calls: FxHashMap::default(),
      option_handlers: FxHashMap::default(),
      ty_db: TypedDatabase::default(),
      diagnostics,
      names: names::Names::default(),
      primitive_methods: None,
      prelude_code: false,
      calling: None,
      called_access: false,
      unguessed_calls: 0,
      left_out_branches: 0,
      keep_unguessed_branches: false,
      trait_requirements,
      impl_registry: FxHashSet::default(),
      impls_made: FxHashMap::default(),
      operator_impls,
      text_impls,
      own_texts: Vec::new(),
      impls_making: Vec::new(),
      methods_checked: Vec::new(),
      impls_ahead,
      own_impls,
      trait_impl_methods: FxHashMap::default(),
      impl_method_sources: FxHashMap::default(),
      pure_functions_in_progress: Default::default(),
      block_methods: FxHashSet::default(),
      struct_names,
      struct_params,
      type_param_scope: Vec::new(),
      body_type_params: FxIndexMap::default(),
      type_params_in: FxHashMap::default(),
      lets_of_params: FxHashMap::default(),
      generic_param_types: FxHashMap::default(),
      generic_ret_types: FxHashMap::default(),
      open_ret_types: FxHashMap::default(),
      written_results: FxHashMap::default(),
      needs: FxHashMap::default(),
      unsure: FxHashSet::default(),
      checking: Vec::new(),
      unsure_ret_types: FxHashMap::default(),
      try_scopes: vec![tries::TryScope::top_level()],
      loop_scopes: Vec::new(),
      declared_ret_types: FxHashMap::default(),
      recursive_results: FxHashMap::default(),
      ahead_log: Vec::new(),
      enum_variants,
      variant_fields,
      positional,
      trait_names,
      struct_fields: FxIndexMap::default(),
      struct_defaults: FxIndexMap::default(),
      param_defaults: FxHashMap::default(),
      defining: Vec::new(),
      arguments_before: 0,
      opaque_structs: FxHashSet::default(),
      code_module: None,
      annotated_params: FxHashSet::default(),
      learned_elements: FxHashSet::default(),
      stdlib_exports: None,
      host_names: None,
      stdlib_modules: None,
      for_js: false,
      versions_values: true,
      files: Default::default(),
      built_ins: FxHashSet::default(),
      assert_builtin: None,
      origin: None,
      entry_call: None,
      module_calls: CallPath::default(),
      looks_into: FxHashSet::default(),
      suspects: FxHashSet::default(),
      owner: None,
      last_place: std::cell::Cell::new(0),
      trait_signatures,
      inlining: Vec::new(),
      undecided: 0,
      undecided_at: Vec::new(),
      inlining_given: Vec::new(),
      same_again: FxHashSet::default(),
      own_calls: FxHashMap::default(),
      endless: FxHashMap::default(),
      endless_results: FxHashSet::default(),
      held: held::Held::default(),
      imported_refs: FxHashSet::default(),
      written_arguments: FxHashMap::default(),
      inlined_bodies: 0,
      repeats: repeats::Repeats::default(),
      local_shadows: 0,
      checking_ahead: Vec::new(),
      missed_operator: std::cell::Cell::new(false),
      refers: FxHashMap::default(),
      ahead_defs: FxHashMap::default(),
      ahead_wrong: FxHashSet::default(),
      ahead_calls: FxHashMap::default(),
      went_ahead: 0,
      looks_ahead: false,
      calls_through_variables: FxHashMap::default(),
      settled_literals: FxHashMap::default(),
      kept_casts: FxHashSet::default(),
      wanted_elements: FxHashMap::default(),
      holds_any_number: FxHashSet::default(),
      reported_mixes: FxHashSet::default(),
      learning_loops: 0,
      wanted_results: FxHashMap::default(),
      carried: FxHashMap::default(),
      number_versions: FxHashMap::default(),
      version_bodies: FxHashMap::default(),
      version_callers: FxHashMap::default(),
      failed_versions: FxHashSet::default(),
      fresh_body: false,
      function_values: function_values::FunctionValues::default(),
      top_level_functions: FxHashSet::default(),
      follows_call: false,
      tested_structs: FxHashSet::default(),
    }
  }

  /// Which file the expression `idx` was checked from is written in, and where in it:
  /// `None` for one made by the checker rather than written.
  pub fn written_at(
    &self,
    idx: &TypedDatabaseIdx,
  ) -> Option<(crate::places::SourceFile, TextRange)> {
    use crate::places::SourceFile;
    let hir = self.ty_db.source(idx)?;
    let span = self.hir_db.get_expr(&hir).span();
    let file = if self.hir_db.is_from_prelude(hir) {
      SourceFile::Prelude
    } else {
      match self.hir_db.module_of(hir) {
        Some(module) => SourceFile::Module(module.to_string()),
        None => SourceFile::Program,
      }
    };
    Some((file, span))
  }

  /// A file's label (`src/main.ds`, `std::json`, `prelude.ds`) and text, if it's known.
  pub fn file_text(&self, file: &crate::places::SourceFile) -> Option<(String, Rc<str>)> {
    use crate::places::SourceFile;
    let known = |f: &crate::places::File| (f.label.clone(), Rc::clone(&f.text));
    match file {
      SourceFile::Program => self.files.program.as_ref().map(known),
      SourceFile::Module(name) => self.files.modules.get(name).map(known),
      SourceFile::Prelude => Some((
        "prelude.ds".to_string(),
        Rc::from(self.hir_db.prelude_source()),
      )),
    }
  }

  /// `span`, in the file being checked, as a string: `"src/main.ds:3:5"`.
  pub(crate) fn place_of(&mut self, span: TextRange) -> TypedDatabaseIdx {
    let place = self.files.place(self.code_module.as_deref(), span);
    self.ty_db.alloc(TypedExpr::String {
      val: Some(place.into()),
    })
  }

  /// Marks the code being checked as `origin`'s (a linked module's; `None`, the
  /// program's), returning what it was before.
  pub(crate) fn check_in(&mut self, origin: Option<Rc<str>>) -> Option<Rc<str>> {
    let before = std::mem::replace(&mut self.origin, origin);
    // (Its own statement's code is as the program's is, when its mistakes are looked for.)
    let is_owners = self.owner.is_some() && self.origin == self.owner;
    self.diagnostics.context =
      self
        .origin
        .clone()
        .filter(|_| !is_owners)
        .map(|module| crate::diagnostics::InModule {
          module,
          call: self.entry_call,
          through: self.module_calls.clone(),
        });
    before
  }

  /// Infers types for all statements in the HIR database.
  pub fn infer(&mut self) {
    self.infer_with_modules(None, None, None, None);
  }

  /// Infers types with an optional module map for resolving imports and path refs,
  /// an optional prelude (e.g. stdlib globals) injected into the initial scope,
  /// optional global external functions `(name, signature)` from `duckstruct-std` (each
  /// [`Ty`] must be [`Ty::Function`]), and optional built-in primitive methods.
  pub fn infer_with_modules(
    &mut self,
    module_map: Option<&ModuleMap<'_>>,
    prelude: Option<&[(String, TypedExpr)]>,
    external_functions: Option<&[(String, Ty)]>,
    primitive_methods: Option<&'static [PrimitiveMethodDescriptor]>,
  ) {
    self.primitive_methods = primitive_methods;
    for problem in self.hir_db.byte_problems().to_vec() {
      use ast::expr::ByteProblemKind;
      let (message, label, help) = match problem.reason {
        ByteProblemKind::BadHex => (
          "`\\x` needs two hex digits".to_string(),
          "not a byte".to_string(),
          "write a byte from `\\x00` to `\\xff`".to_string(),
        ),
        ByteProblemKind::UnknownEscape(c) => (
          format!("a byte literal has no `\\{}` escape", c),
          "unknown escape".to_string(),
          "the escapes are `\\n`, `\\t`, `\\r`, `\\0`, `\\\\`, `\\\"`, `\\$` and `\\xNN`"
            .to_string(),
        ),
        ByteProblemKind::Value => (
          "a value can't go in a byte literal".to_string(),
          "`${` starts a value".to_string(),
          "join bytes with `+`, like `b\"id=\" + \"${id}\".to_bytes()`, or write `\\$` for a `$`"
            .to_string(),
        ),
      };
      self.diagnostics.push(
        Diagnostic::error("parse::byte_literal", message, problem.span)
          .with_primary_label(label)
          .with_help(help),
      );
    }
    for problem in self.hir_db.string_problems().to_vec() {
      use ast::expr::StrProblemKind;
      let escapes = "the escapes are `\\n`, `\\t`, `\\r`, `\\0`, `\\\\`, `\\\"`, `\\$`, `\\xNN` (to `\\x7f`) and `\\u{N}`";
      let (message, label, help) = match problem.reason {
        StrProblemKind::BadHex => (
          "`\\x` needs two hex digits".to_string(),
          "not a character".to_string(),
          "write an ASCII character from `\\x00` to `\\x7f`, or `\\u{N}` for any other".to_string(),
        ),
        StrProblemKind::HexNotAscii(b) => (
          format!("`\\x{:02x}` isn't a character in a string", b),
          "past `\\x7f`".to_string(),
          format!(
            "a string is UTF-8, where `\\x80` to `\\xff` aren't characters on their own: write `\\u{{{:x}}}` for U+{:04X}, or put the byte in a byte literal, `b\"\\x{:02x}\"`",
            b, b, b
          ),
        ),
        StrProblemKind::BadUnicode => (
          "`\\u` needs one to six hex digits in braces".to_string(),
          "not a character".to_string(),
          "write a character as `\\u{N}`, like `\\u{e9}` for `é`".to_string(),
        ),
        StrProblemKind::NotAChar(n) => (
          format!("`\\u{{{:x}}}` isn't a Unicode character", n),
          "not a character".to_string(),
          "a character is from `\\u{0}` to `\\u{10ffff}`, other than `\\u{d800}` to `\\u{dfff}`".to_string(),
        ),
        StrProblemKind::UnknownEscape(c) => (
          format!("a string has no `\\{}` escape", c),
          "unknown escape".to_string(),
          format!("{}; write `\\\\{}` for a backslash and `{}`", escapes, c, c),
        ),
      };
      self.diagnostics.push(
        Diagnostic::error("parse::string_literal", message, problem.span)
          .with_primary_label(label)
          .with_help(help),
      );
    }
    for (span, problem) in self.hir_db.regex_problems().to_vec() {
      self.diagnostics.push(
        Diagnostic::error(
          "parse::regex_literal",
          "this regex literal doesn't compile".to_string(),
          span,
        )
        .with_primary_label(problem.reason),
      );
    }
    for (span, problem) in self.hir_db.num_problems().to_vec() {
      use ast::num::NumProblem;
      let (message, label, help) = match problem {
        NumProblem::UnknownSuffix(suffix) => (
          format!("`{}` isn't a number type", suffix),
          "unknown suffix".to_string(),
          format!(
            "the number types are {}",
            crate::english::and_list(
              &ast::num::NUM_TYS
                .iter()
                .map(|t| format!("`{}`", t))
                .collect::<Vec<_>>()
            )
          ),
        ),
        NumProblem::IntSuffixOnDecimal(t) => (
          format!("{} is a whole number", crate::english::a(t.name())),
          "this has a fraction or an exponent".to_string(),
          "write a float suffix (`f64`), or the whole number's digits alone".to_string(),
        ),
        NumProblem::TooLarge(t) => (
          format!(
            "this number is too large for {}",
            crate::english::a(t.concrete().name())
          ),
          "it would be infinity".to_string(),
          "`math` has `infinity`, if that's what is meant".to_string(),
        ),
        NumProblem::BadRadix(radix) => {
          let (prefix, digits, example) = if radix == 16 {
            ("0x", "`0`-`9` and `a`-`f`", "0xffu8")
          } else {
            ("0b", "`0` and `1`", "0b1010u8")
          };
          (
            format!("this isn't a `{}` number", prefix),
            format!("`{}` numbers are written with {}", prefix, digits),
            format!("an integer type may follow the digits, like `{}`", example),
          )
        }
        NumProblem::OutOfRange(t) if t.is_flexible() => (
          "this number is too large for any integer type".to_string(),
          "the largest is `u64`'s 18446744073709551615".to_string(),
          "write it as a float, with a `.0` at the end".to_string(),
        ),
        NumProblem::OutOfRange(t) => {
          let (lo, hi) = t.int_range();
          (
            format!("this number doesn't fit in {}", crate::english::a(t.name())),
            format!("{} holds {} to {}", crate::english::a(t.name()), lo, hi),
            "use a wider type".to_string(),
          )
        }
      };
      self.diagnostics.push(
        Diagnostic::error("parse::number_literal", message, span)
          .with_primary_label(label)
          .with_help(help),
      );
    }
    for twice in self.hir_db.twice_defined().to_vec() {
      let name = twice.name;
      self.diagnostics.push(
        Diagnostic::error(
          "type::duplicate_type",
          format!("`{name}` is defined twice"),
          twice.again,
        )
        .with_primary_label(format!("`{name}` defined again here"))
        .with_label(twice.first, format!("`{name}` first defined here"))
        .with_help(
          "a type is known by its name in the whole block or file: call one of them something else"
            .to_string(),
        ),
      );
    }
    for problem in self.hir_db.foreign_problems().to_vec() {
      self.diagnostics.push(
        Diagnostic::error("ffi::declaration", problem.message, problem.span)
          .with_primary_label(problem.label),
      );
    }
    for span in self.hir_db.needless_unsafe().to_vec() {
      self.diagnostics.push(
        Diagnostic::warning(
          "ffi::needless_unsafe",
          "`unsafe` around nothing that reads raw memory".to_string(),
          span,
        )
        .with_primary_label("nothing in this block reads through a `Ptr`".to_string())
        .with_help(
          "remove `unsafe`, so the blocks that have it are the ones that read memory C gave"
            .to_string(),
        ),
      );
    }
    for span in self.hir_db.misplaced_uses().to_vec() {
      self.diagnostics.push(
        Diagnostic::error(
          "module::use_in_block",
          "`use` goes at the top level of a file".to_string(),
          span,
        )
        .with_primary_label("this `use` is inside a block".to_string())
        .with_help(
          "move it to the top level: what it imports can then be used anywhere in the file"
            .to_string(),
        ),
      );
    }
    let mut scope = Scope::default();
    if let Some(prelude_items) = prelude {
      for (name, expr) in prelude_items.iter() {
        let idx = self.ty_db.alloc(expr.clone());
        self.ty_db.define(
          name.clone(),
          TypedStmt::VariableDef {
            name: name.clone(),
            value: idx,
            pub_vis: false,
          },
        );
        scope.define(name.clone(), idx);
      }
    }
    if let Some(ext_fns) = external_functions {
      for (name, ty) in ext_fns.iter() {
        if !matches!(ty, Ty::Function { .. }) {
          debug_assert!(
            false,
            "duckstruct-std external `{name}` must use Ty::Function, got {ty}"
          );
          continue;
        }
        let idx = self.ty_db.alloc(TypedExpr::VariableRef {
          var: name.clone(),
          ty: ty.clone(),
        });
        self.ty_db.define(
          name.clone(),
          TypedStmt::VariableDef {
            name: name.clone(),
            value: idx,
            pub_vis: false,
          },
        );
        scope.define(name.clone(), idx);
        self.built_ins.insert(idx);
        if name == "assert" {
          self.assert_builtin = Some(idx);
        }
      }
    }
    if let Some(map) = module_map {
      let hir_db = Rc::clone(&self.hir_db);
      for (path, alias) in hir_db.uses.iter() {
        if path.len() >= 2 {
          let mod_key = path[0..path.len() - 1].join("::");
          if let Some(dep) = map.get(&mod_key) {
            let item_name = path.last().unwrap();
            if let Some(typed_stmt) = dep.ty_db.definition(item_name) {
              let is_pub = match typed_stmt {
                TypedStmt::VariableDef { pub_vis, .. }
                | TypedStmt::FunctionDef { pub_vis, .. }
                | TypedStmt::StructDef { pub_vis, .. }
                | TypedStmt::TraitDef { pub_vis, .. } => *pub_vis,
                _ => false,
              };
              if is_pub {
                // Import trait requirements into the current module scope so impl validation
                // can resolve traits only when they are explicitly brought into scope.
                if matches!(typed_stmt, TypedStmt::TraitDef { .. }) {
                  let bind_name = alias.as_deref().unwrap_or(item_name);
                  if let Some(reqs) = dep.trait_requirements.get(item_name) {
                    self
                      .trait_requirements
                      .insert(bind_name.to_string(), reqs.clone());
                  }
                  if let Some(sigs) = dep.trait_signatures.get(item_name) {
                    self
                      .trait_signatures
                      .insert(bind_name.to_string(), sigs.clone());
                  }
                }
                let idx = self.import_ref(dep, typed_stmt, item_name);
                let bind_name = alias.as_deref().unwrap_or(item_name);
                scope.define(bind_name.to_string(), idx);
              }
            }
          }
        }
      }
    }
    let top_level: Vec<Stmt> = self
      .hir_db
      .clone()
      .defs_iter()
      .into_iter()
      .map(|(_, s)| s.clone())
      .collect();
    for statement in &top_level {
      if let Stmt::FunctionDef { value, .. } = statement {
        if let Expr::Function { body, .. } = self.hir_db.get_expr(value) {
          self.top_level_functions.insert(*body);
        }
      }
    }
    let functions = self.function_definitions(&top_level).into_iter();
    // A `let` that defines a name first keeps it.
    scope.declare_pending(functions.map(|(name, def)| (name, def, None)));
    self.declare_structs(&mut scope, &top_level, module_map);
    self.declare_hosts(&mut scope, module_map);
    // How many times each top-level name has been defined so far.
    let mut defined: FxHashMap<String, usize> = FxHashMap::default();
    self.suspects.extend(self.hir_db.suspects().iter().cloned());
    let hir_db = Rc::clone(&self.hir_db);
    for (top_level, module) in hir_db.top_level() {
      let (stmt_ident, statement) = (&top_level.name, &top_level.stmt);
      self.inlined_bodies = 0;
      // A linked module's own statements: what's wrong in them is its own check's to say, which is
      // done if there's anything (see `suspects.rs`).
      // (One written for it, to read its types from JSON say, has no place in its file.)
      let origin = module.or_else(|| match statement {
        Stmt::VariableDef { value, .. } | Stmt::FunctionDef { value, .. } | Stmt::Expr(value) => {
          hir_db.module_of(*value)
        }
        Stmt::ImplDef { methods, .. } => methods.first().and_then(|m| hir_db.module_of(m.value)),
        _ => None,
      });
      let before = scope.frame_def(stmt_ident);
      let earlier = defined.get(stmt_ident).copied().unwrap_or_default();
      let mut typed_stmt = self.for_module(module, |this| {
        let errors = this.ty_db.errors();
        this.check_in(origin.map(Rc::from));
        let typed_stmt = match statement {
          // (Its body calls it by that name too.)
          Stmt::FunctionDef {
            name,
            value,
            pub_vis,
          } if earlier > 0 => {
            let hidden = Some(shadow_name(name, earlier).into());
            this.infer_function_def(&mut scope, name, value, *pub_vis, hidden, module_map)
          }
          _ => this.infer_stmt(&mut scope, Either::Left(statement), module_map),
        };
        if let Stmt::Expr(e) = statement {
          this.warn_unused_result(e, &typed_stmt);
        }
        this.check_in(None);
        this.look_for_mistakes(&typed_stmt, errors);
        typed_stmt
      });
      // A `let` or a function that redefines a top-level name shadows the earlier definition,
      // which stays for what uses it: the new one goes by a hidden name of its own.
      if !stmt_ident.is_empty() {
        let count = defined.entry(stmt_ident.clone()).or_default();
        *count += 1;
        if let (TypedStmt::VariableDef { name, .. } | TypedStmt::FunctionDef { name, .. }, 2..) =
          (&mut typed_stmt, *count)
        {
          let binding = shadow_name(stmt_ident, *count - 1);
          *name = binding.clone();
          scope.rename(stmt_ident.clone(), binding.clone(), before);
          self.ty_db.define(binding.clone(), typed_stmt);
          self.ty_db.alias(stmt_ident.clone(), &binding);
          continue;
        }
      }
      self.ty_db.define(stmt_ident.clone(), typed_stmt);
    }
    self.check_own_texts(&scope, module_map);
    self.version_function_values(&scope, module_map);
  }

  pub fn infer_stmt(
    &mut self,
    scope: &mut Scope,
    stmt: Either<&Stmt, &DatabaseIdx>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedStmt {
    match stmt {
      Either::Left(stmt) => match stmt {
        Stmt::VariableDef {
          name,
          value,
          pub_vis,
          ty,
        } => {
          let value_span = self.hir_db.get_expr(value).span();
          scope.start_let(name);
          if let Some(annotation) = ty {
            self.want_written(value, annotation, module_map);
          }
          let written = *value;
          let before = self.ty_db.next_expr();
          // A pattern may name a part that has no value (`Result::Ok(value)`, of a function that ends in
          // `print(...)`): it's using the name that's an error then.
          let value = if matches!(self.hir_db.get_expr(value), Expr::PatternRead { .. }) {
            self.infer_expr(scope, value, module_map)
          } else {
            self.infer_value(scope, value, module_map)
          };
          if let Some(span) = self.hir_db.name_span(&written) {
            self.note_name(written, span, value);
          }
          // `let name: Type = value`: the value must fit the type. The binding keeps the
          // value's own (more precise) type, so known values still fold. (What an array or a
          // map may be given is still what's declared: see `held.rs`.)
          let mut value = value;
          // A channel has to say what it carries where it's made (docs/design/channels.md).
          if ty.is_none() && Self::is_open_channel(&self.ty_db.expr(&value).ty()) {
            self.diagnostics.push(
              Diagnostic::error(
                "type::channel",
                format!("`{}` doesn't say what its channel carries", name),
                value_span,
              )
              .with_primary_label("a `Channel` of what?".to_string())
              .with_help(format!(
                "say it where it's kept: `let {}: Channel<string> = channel()`",
                name
              )),
            );
          }
          if let Some(annotation) = ty {
            let declared = self.resolve_type(annotation, module_map);
            // `let x: f64 = 1`: the flexible number is the declared type.
            value = self.convert_to(value, &declared, value_span);
            let open = Self::is_open_channel(&self.ty_db.expr(&value).ty_ref());
            let numbers =
              declared.has_unknown() && numbers::holds_flexible(&self.ty_db.expr(&value).ty_ref());
            if !self.body_type_params.is_empty() && (open || numbers) {
              // (As parameters, not as what this call gives them, which may be an array of nothing known.)
              let in_body = std::mem::take(&mut self.body_type_params);
              let declaring = self.type_param_scope.clone();
              self.type_param_scope.extend(in_body.keys().cloned());
              let written = self.resolve_type(annotation, module_map);
              self.type_param_scope = declaring;
              self.body_type_params = in_body;
              if numbers {
                value = self.numbers_of_params(value, &written, &declared);
              } else if Self::mentions_param(&written) {
                self.lets_of_params.insert(value, written);
              }
            }
            self.settle_map(&value, &declared);
            let actual = self.ty_db.expr(&value).ty();
            // (`let user: User = u`, of a parameter only known by what's read of it.)
            let unknown = matches!(actual, Ty::Generic) || self.may_be_given(&value, &declared);
            let fits = self.conforms(&actual, &declared, module_map)
              && self.stored_functions_do(scope, value, &declared, module_map);
            if !unknown && !fits && !matches!(actual, Ty::Error) {
              // A destructuring `let` is lowered through a hidden variable.
              let (what, title) = if name.starts_with("__ds_destructure") {
                (
                  "the destructured value".to_string(),
                  "the destructured value doesn't match its declared type".to_string(),
                )
              } else {
                (
                  format!("`{}`", name),
                  format!("the value of `{}` doesn't match its declared type", name),
                )
              };
              self.diagnostics.push(
                Diagnostic::error("type::mismatch", title, value_span)
                  .with_primary_label(format!(
                    "expected `{}`, found `{}`",
                    declared.written(),
                    actual.written()
                  ))
                  .with_label(
                    self.type_span(annotation),
                    format!("{} is declared `{}` here", what, declared.written()),
                  ),
              );
            } else {
              let is_new = u32::from(value.into_raw()) >= before;
              if is_new {
                self.settle_struct(&value, &declared);
              }
              value = self.declare_held(value, &declared, is_new);
              if unknown && self.says_it_all(&declared) {
                value = self.ty_db.alloc(TypedExpr::Cast {
                  expr: value,
                  ty: declared,
                });
              }
            }
          }
          scope.define_let(name.clone(), value);
          TypedStmt::VariableDef {
            name: name.clone(),
            value,
            pub_vis: *pub_vis,
          }
        }
        Stmt::FunctionDef {
          name,
          value,
          pub_vis,
        } => self.infer_function_def(scope, name, value, *pub_vis, None, module_map),
        Stmt::StructDef {
          name,
          pub_vis,
          type_params,
          fields,
          opaque,
          ..
        } => {
          let mut changes = *opaque && self.opaque_structs.insert(name.clone());
          // Its fields may use its type parameters.
          let outer_params = std::mem::replace(&mut self.type_param_scope, type_params.clone());
          let mut declared = Vec::with_capacity(fields.len());
          for (i, field) in fields.iter().enumerate() {
            if let Some(first) = fields[..i].iter().find(|f| f.name == field.name) {
              self.diagnostics.push(
                Diagnostic::error(
                  "type::duplicate_field",
                  format!("struct `{}` declares field `{}` twice", name, field.name),
                  self.struct_field_span(&field.ty),
                )
                .with_primary_label(format!("`{}` declared again here", field.name))
                .with_label(
                  self.struct_field_span(&first.ty),
                  format!("`{}` first declared here", field.name),
                ),
              );
              continue;
            }
            let ty = self.resolve_type(&field.ty, module_map);
            // A struct can't hold itself directly: with no mutation and no "nothing" value,
            // no instance of it could ever be built.
            if matches!(&ty, Ty::Instance(n, _, _) if n == name) {
              self.diagnostics.push(
                Diagnostic::error(
                  "type::recursive_struct",
                  format!("struct `{}` contains itself", name),
                  self.struct_field_span(&field.ty),
                )
                .with_primary_label(format!(
                  "`{}` holds {}",
                  field.name,
                  crate::english::a(name)
                ))
                .with_note(format!(
                  "every `{}` would need another `{}` inside it, so none could ever be built",
                  name, name
                )),
              );
            }
            declared.push((field.name.clone(), ty));
          }
          self.type_param_scope = outer_params;
          changes |= self.struct_fields.get(name) != Some(&declared);
          self.struct_fields.insert(name.clone(), declared);
          let defaults = fields
            .iter()
            .filter_map(|f| Some((f.name.clone(), f.default.clone()?)))
            .collect();
          changes |= self.struct_defaults.get(name) != Some(&defaults);
          self.struct_defaults.insert(name.clone(), defaults);
          // One defined in a function's body is defined again, the same, at each call.
          if changes {
            self.repeats.forget_types(std::slice::from_ref(name));
          }
          let ctor = self
            .ty_db
            .alloc(TypedExpr::StructConstructor { name: name.into() });
          scope.define(name.clone(), ctor);
          TypedStmt::StructDef {
            name: name.clone(),
            value: ctor,
            pub_vis: *pub_vis,
          }
        }
        // (Defined up front: see `declare_hosts`. Like a trait, it's nothing that runs.)
        Stmt::Host {
          name,
          pub_vis,
          item,
        } => {
          self.check_host(name, item, module_map);
          let value = self.ty_db.alloc(TypedExpr::Unresolved);
          TypedStmt::TraitDef {
            name: name.clone(),
            value,
            pub_vis: *pub_vis,
          }
        }
        Stmt::TraitDef {
          name,
          methods,
          pub_vis,
        } => {
          // Resolve the annotations once so unknown types are reported at the trait; impls
          // inherit the written types.
          let mut signatures = FxIndexMap::default();
          for method in methods {
            for t in method.param_types.iter().flatten().chain(method.ret.iter()) {
              self.resolve_type(t, module_map);
            }
            signatures.insert(
              method.name.clone(),
              TraitSignature {
                params: method.params.clone(),
                defaults: method.defaults.clone(),
                param_types: method.param_types.clone(),
                ret: method.ret.clone(),
              },
            );
          }
          let requirements: FxIndexMap<String, usize> = methods
            .iter()
            .map(|method| (method.name.clone(), method.params.len()))
            .collect();
          // Known up front (see `TyCheck::new`), so this changes nothing a check could
          // depend on, unless it's one that wasn't: in a block, say.
          let changes = self.trait_signatures.get(name) != Some(&signatures)
            || self.trait_requirements.get(name) != Some(&requirements);
          self.trait_signatures.insert(name.clone(), signatures);
          self.trait_requirements.insert(name.clone(), requirements);
          if changes {
            self.repeats.forget();
          }
          let value = self.ty_db.alloc(TypedExpr::Unresolved);
          TypedStmt::TraitDef {
            name: name.clone(),
            value,
            pub_vis: *pub_vis,
          }
        }
        Stmt::ImplDef {
          trait_name,
          for_type,
          methods,
        } => {
          // What it changes is what's implemented for the type, or each variant of an enum,
          // and checks that looked at that before its methods are checked, or since.
          // `impl Total for Map`: for every map, unless the program has a `Map` of its own.
          let own =
            self.struct_names.contains(for_type) || self.enum_variants.contains_key(for_type);
          let built_in = maps::IMPL_KEY.to_string();
          let channel = hir::CHANNEL.to_string();
          let for_type = if for_type == "Map" && !own {
            &built_in
          } else if for_type == "Channel" && !own {
            &channel
          } else {
            for_type
          };
          let variants = self.enum_variants.get(for_type).into_iter().flatten();
          let types: Vec<String> = [for_type].into_iter().chain(variants).cloned().collect();
          self.repeats.forget_types(&types);
          let methods = self.validate_trait_impl(scope, trait_name, for_type, methods, module_map);
          self.repeats.forget_types(&types);
          if self.checking_ahead.is_empty() && self.missed_operator.take() {
            self.forget_ahead_since(0);
          }
          let value = self.ty_db.alloc(TypedExpr::Unresolved);
          TypedStmt::ImplDef {
            trait_name: trait_name.clone(),
            for_type: for_type.clone(),
            methods,
            value,
          }
        }
        Stmt::Expr(expr_idx) => TypedStmt::Expr(self.infer_expr(scope, expr_idx, module_map)),
        Stmt::Use { .. } => todo!("use statements are resolved in infer_with_modules"),
      },
      Either::Right(expr_idx) => TypedStmt::Expr(self.infer_expr(scope, expr_idx, module_map)),
    }
  }

  pub fn infer_expr(
    &mut self,
    scope: &mut Scope,
    expr_idx: &DatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    // Inference recurses as deeply as expressions nest, and inlining calls nests deeper
    // still (a recursive call is followed up to `MAX_CONSTANT_INLINE_DEPTH` levels). When
    // the stack runs low, continue on a newly allocated segment instead of overflowing:
    // threads other than the main one get as little as 2 MiB.
    //
    // Which module's code it is: an opaque struct's insides are its module's alone.
    // Calls inline bodies from other modules, so it's set for each expression and put
    // back after.
    let hir_db = Rc::clone(&self.hir_db);
    let module = hir_db.module_of(*expr_idx);
    let outer = (self.code_module.as_deref() != module)
      .then(|| std::mem::replace(&mut self.code_module, module.map(Rc::from)));
    let prelude_code = std::mem::replace(&mut self.prelude_code, hir_db.is_from_prelude(*expr_idx));
    let typed = stacker::maybe_grow(RED_ZONE, STACK_SEGMENT, || {
      self.infer_expr_on_stack(scope, expr_idx, module_map)
    });
    self.ty_db.note_source(typed, *expr_idx);
    let typed = self.check_mix(expr_idx, typed);
    self.prelude_code = prelude_code;
    if let Some(outer) = outer {
      self.code_module = outer;
    }
    typed
  }

  fn infer_expr_on_stack(
    &mut self,
    scope: &mut Scope,
    expr_idx: &DatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let hir_db = Rc::clone(&self.hir_db);
    let expr = hir_db.get_expr(expr_idx);

    let expr = match expr {
      Expr::VariableRef { var, ast } => {
        let t = self.infer_variable_ref(scope, var);
        // (What it is isn't known until it's defined, so nor is what's wrong with how it's used.)
        if matches!(self.refers.get(&t), Some(Refers::Later(_))) {
          self.note_unsure();
        }
        if self.built_ins.contains(&t) {
          if let Some(function) = self.hir_db.built_in_as_value(*expr_idx) {
            return self.infer_expr(scope, &function, module_map);
          }
        }
        // An undefined name. (A call's callee is looked up without this, so calling an
        // undefined function reports the call's own error, with its suggestions.)
        if matches!(self.ty_db.expr(&t), TypedExpr::Error) && scope.def(var).is_none() {
          if scope.is_too_early(var) {
            self.push_used_before_definition(var, ast.span());
          } else {
            let mut d = Diagnostic::error(
              "type::undefined",
              format!("cannot find `{}` in this scope", var),
              ast.span(),
            )
            .with_primary_label("not found in this scope".to_string());
            if let Some(help) = self.stdlib_use_help(var) {
              d = d.with_help(help);
            }
            self.diagnostics.push(d);
          }
        }
        if !self.check_host_value(t, ast.span()) {
          return self.ty_db.alloc(TypedExpr::Error);
        }
        // (By a name, a literal is of the type that was made: `n` in a case for `6`.)
        if matches!(self.ty_db.expr(&t), TypedExpr::Cast { .. }) {
          self.kept_casts.insert(t);
        }
        self.note_use(*expr_idx, t);
        self.note_named_value(scope, t);
        return t;
      }
      Expr::Foreign {
        symbol,
        library,
        params,
        ret,
        ret_ty,
        through,
        ..
      } => {
        let through = through.then(|| self.infer_variable_ref(scope, "self"));
        let args: Vec<_> = params
          .iter()
          .map(|p| crate::typed_hir::ForeignArg {
            name: p.name.clone(),
            // (An `out` gives no value, nor does the `context` Duckstruct gives.)
            value: (p.mode != hir::ForeignMode::Out && p.c != hir::CType::Context)
              .then(|| self.infer_variable_ref(scope, &p.name)),
            c: p.c,
            mode: p.mode,
            type_name: p.type_name(),
            // (`context` names no type: Duckstruct gives it.)
            ty: if p.c == hir::CType::Context {
              Ty::Generic
            } else {
              self.resolve_type(&p.ty, module_map)
            },
          })
          .collect();
        let ret_ty = match ret_ty {
          Some(t) => self.resolve_type(t, module_map),
          None => Ty::Void,
        };
        let outs: Vec<Ty> = args
          .iter()
          .filter(|a| a.mode == hir::ForeignMode::Out)
          .map(|a| a.ty.clone())
          .collect();
        let ty = match (*ret, outs.len()) {
          (_, 0) => ret_ty.clone(),
          (hir::CType::Nothing, 1) => outs[0].clone(),
          (hir::CType::Nothing, _) => Ty::Tuple(outs),
          _ => Ty::Tuple(std::iter::once(ret_ty.clone()).chain(outs).collect()),
        };
        TypedExpr::Foreign {
          symbol: symbol.clone(),
          library: library.clone(),
          args,
          ret: *ret,
          ret_ty,
          ty,
          through,
        }
      }
      Expr::Unsafe { body, .. } => {
        let body = self.infer_expr(scope, body, module_map);
        let ty = self.ty_db.expr(&body).ty();
        TypedExpr::Unsafe { body, ty }
      }
      Expr::Number { n, ty, .. } => TypedExpr::Number {
        ty: *ty,
        val: Some(*n),
      },
      Expr::String { s, .. } => TypedExpr::String {
        val: Some(s.as_str().into()),
      },
      Expr::Bytes { bytes, .. } => TypedExpr::Bytes {
        val: Some(bytes.clone()),
      },
      Expr::Block { stmts, .. } => return self.infer_block(scope, stmts, module_map),
      Expr::Boolean { b, .. } => TypedExpr::Boolean { val: Some(*b) },
      Expr::Binary { op, lhs, rhs, ast } => {
        return self.infer_binary(scope, op, lhs, rhs, ast, module_map)
      }
      Expr::Unary { op, expr, ast } => return self.infer_unary(scope, op, expr, ast, module_map),
      Expr::Await { expr, ast } => return self.infer_await(scope, expr, ast, module_map),
      Expr::Sync { expr, ast } => return self.infer_sync(scope, expr, ast, module_map),
      Expr::Try { expr, ast } => return self.infer_try(scope, expr, ast, module_map),
      Expr::Break {
        value,
        problem,
        ast,
      } => return self.infer_break(scope, value.as_ref(), *problem, ast, module_map),
      Expr::Function {
        name,
        type_params,
        params,
        param_types,
        ret,
        body,
        ast,
        ..
      } => {
        let function = self.infer_function(
          scope,
          name,
          name.as_deref().map(|name| Later::own(name, None)),
          type_params,
          params,
          param_types,
          ret,
          body,
          ast,
          module_map,
        );
        self.note_function_value(function);
        return function;
      }
      Expr::FunctionCall { args, func, ast } => {
        if let Some(block) = self.hir_db.assert_block(*expr_idx) {
          // The built-in, and not something else of that name here.
          let called = self.infer_variable_ref(scope, "assert");
          let means = self.referent_of(scope, called).unwrap_or(called);
          if self.assert_builtin == Some(means) {
            return self.infer_expr(scope, &block, module_map);
          }
        }
        if matches!(self.hir_db.get_expr(func), Expr::VariableRef { var, .. } if var == hir::asserts::HERE)
        {
          return self.place_of(ast.span());
        }
        self.calling = Some(*expr_idx);
        return self.infer_function_call(scope, func, args, ast, module_map);
      }
      Expr::Array { vals, ast } => {
        let array = self.infer_array(scope, vals, module_map);
        let Some(wanted) = self.wanted_elements.get(expr_idx).cloned() else {
          return array;
        };
        let reported = self.diagnostics.bundle.items.len();
        let array = self.convert_to(array, &Ty::array_of(wanted), ast.span());
        // One of them doesn't fit, which is all there is to say of the set.
        if self.diagnostics.bundle.items.len() > reported {
          return self.ty_db.alloc(TypedExpr::Error);
        }
        return array;
      }
      Expr::Tuple { vals, .. } => return self.infer_tuple(scope, vals, module_map),
      Expr::TupleShape { read, arity, span } => {
        return self.infer_tuple_shape(scope, read, *arity, *span, module_map)
      }
      Expr::Map { entries, .. } => return self.infer_map(scope, entries, module_map),
      Expr::Conditional {
        condition,
        then_branch,
        else_branch,
        span,
        guard,
      } => {
        return self.infer_conditional(
          scope,
          condition,
          then_branch,
          else_branch,
          *span,
          guard.as_ref(),
          module_map,
        )
      }
      Expr::Is { subject, ty, ast } => return self.infer_is(scope, subject, ty, ast, module_map),
      Expr::Cast { value, ty, ast } => return self.infer_cast(scope, value, ty, ast, module_map),
      Expr::Match {
        subject,
        cases,
        head,
        guard,
        ..
      } => return self.infer_match(scope, subject, cases, *head, guard.as_ref(), module_map),
      Expr::Object { base, fields, .. } => {
        return self.infer_object(scope, base.as_ref(), fields, module_map)
      }
      Expr::Set {
        target,
        value,
        span,
      } => return self.infer_set(scope, target, value, *span, module_map),
      Expr::ObjectFieldAccess { object, field, ast } => {
        return self.infer_object_field_access(scope, object, field, ast, module_map)
      }
      Expr::Index { array, index, .. } => return self.infer_index(scope, array, index, module_map),
      Expr::Interpolated { pieces, .. } => {
        return self.infer_interpolated(scope, pieces, module_map)
      }
      Expr::Range {
        start,
        end,
        inclusive,
        ..
      } => return self.infer_range(scope, start, end, *inclusive, module_map),
      Expr::StructLiteral {
        type_expr,
        base,
        fields,
        ast,
      } => {
        if let Some(name) = self.tuple_struct(scope, type_expr) {
          self.push_braces_on_tuple_struct(&name, ast.span());
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let ast = &ast.as_call();
        return self.infer_struct_literal(scope, type_expr, base.as_ref(), fields, ast, module_map);
      }
      // A path whose problem was reported when the program was linked.
      Expr::PathRef { .. } if self.hir_db.already_reported(expr_idx) => {
        return self.ty_db.alloc(TypedExpr::Error);
      }
      Expr::PathRef { path, ast } => {
        let t = match self.enum_variant_value(path, ast.span()) {
          Some(variant) => variant,
          None => {
            let t = self.infer_path_ref(scope, path, module_map);
            // (A call reports what it calls.)
            let is_known = path.len() == 1 || !matches!(self.ty_db.expr(&t), TypedExpr::Error);
            if !self.called_access && !is_known {
              self.diagnostics.push_labeled(
                "type::undefined",
                format!("cannot find `{}` in this scope", path.join("::")),
                ast.span(),
                "not found in this scope".to_string(),
              );
            }
            if !self.called_access && !self.check_host_value(t, ast.span()) {
              return self.ty_db.alloc(TypedExpr::Error);
            }
            t
          }
        };
        self.note_use(*expr_idx, t);
        return t;
      }
      Expr::PatternRead { temp, steps, span } => {
        return self.infer_pattern_read(scope, temp, steps, *span, module_map)
      }
      Expr::BadPattern { span, problem } => {
        self.push_bad_pattern(*problem, *span);
        TypedExpr::Error
      }
      Expr::KnownAs {
        read,
        ty,
        problem,
        span,
      } => return self.infer_known_as(scope, read, ty, *problem, *span, module_map),
      // A missing expression: the `else` of an `if` that has none (or code the parser
      // couldn't read, already reported). It has no value, like a `print` statement.
      Expr::Missing => TypedExpr::Block {
        stmts: Vec::new(),
        ty: Ty::Void,
      },
      Expr::While {
        condition,
        state,
        body,
        ast,
      } => return self.infer_while(scope, condition, state.as_ref(), body, ast, module_map),
      Expr::Closing {
        body, close, value, ..
      } => return self.infer_closing(scope, body, close, *value, module_map),
      Expr::For {
        binding,
        iterable,
        where_clause,
        acc_init,
        fold_params,
        body,
        ast,
      } => {
        return self.infer_for(
          scope,
          binding,
          iterable,
          where_clause.as_ref(),
          acc_init.as_ref(),
          fold_params.as_ref(),
          body,
          ast,
          module_map,
        );
      }
    };
    self.ty_db.alloc(expr)
  }

  /// Name for diagnostics when an argument is an object (or wrapped in parens/unary); otherwise `"anonymous"`.
  fn argument_object_label(expr: &AstExpr) -> String {
    match expr {
      AstExpr::VariableRef(v) => v.name(),
      AstExpr::PathExpr(p) => {
        let s = p.segments().join("::");
        if s.is_empty() {
          "anonymous".to_string()
        } else {
          s
        }
      }
      AstExpr::ParenExpr(p) => p
        .expr()
        .as_ref()
        .map(Self::argument_object_label)
        .unwrap_or_else(|| "anonymous".to_string()),
      AstExpr::UnaryExpr(u) => u
        .expr()
        .as_ref()
        .map(Self::argument_object_label)
        .unwrap_or_else(|| "anonymous".to_string()),
      // `Point { ... }`: named by its struct, tagged so it isn't taken for a variable (only
      // `parameter_argument_constraint_message` reads the tag).
      AstExpr::StructLiteral(sl) => sl
        .type_expr()
        .as_ref()
        .map(Self::argument_object_label)
        .filter(|s| !s.is_empty() && s != "anonymous")
        .map(|name| format!("struct literal {}", name))
        .unwrap_or_else(|| "anonymous".to_string()),
      _ => "anonymous".to_string(),
    }
  }

  fn infer_function_call(
    &mut self,
    scope: &mut Scope,
    lhs: &DatabaseIdx,
    args: &[DatabaseIdx],
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let call_hir = self.calling.take();
    if let Some(name) = self.tuple_struct(scope, lhs) {
      return self.infer_tuple_struct(scope, &name, lhs, args, ast, module_map);
    }
    let source_name = match self.hir_db.get_expr(lhs) {
      Expr::VariableRef { var, .. } => Some(var.clone()),
      _ => None,
    };
    let callee_hir = *lhs;
    if self.prelude_code {
      if let Some(op) = c_memory_op(source_name.as_deref()) {
        let args = args
          .iter()
          .map(|arg| self.infer_value(scope, arg, module_map))
          .collect();
        return self.c_memory(op, args);
      }
    }
    // A callee whose problem was reported when the program was linked (`Shape::decode`
    // for a type JSON can't give): nothing more to say about the call.
    if self.hir_db.already_reported(lhs) {
      for arg in args {
        self.infer_value(scope, arg, module_map);
      }
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let lhs = match &source_name {
      Some(var) => {
        let t = self.infer_variable_ref(scope, var);
        self.note_use(*lhs, t);
        t
      }
      None => {
        self.called_access = matches!(
          self.hir_db.get_expr(lhs),
          Expr::ObjectFieldAccess { .. } | Expr::PathRef { .. }
        );
        let values = self.function_values.count();
        let callee = self.infer_expr(scope, lhs, module_map);
        self.called_access = false;
        // A function called by its name isn't a value for it.
        if matches!(self.hir_db.get_expr(lhs), Expr::VariableRef { .. }) {
          self.function_values.truncate(values);
        }
        callee
      }
    };
    if let Some(of) = self.read_pointer_of(&lhs) {
      self.diagnostics.push(
        Diagnostic::error(
          "ffi::read_pointer",
          format!("a `Ptr<{}>` can't be read", of),
          ast.span(),
        )
        .with_primary_label(
          "`text` and `bytes` read through a `Ptr<u8>` or a `Ptr<i8>`".to_string(),
        )
        .with_help(
          "declare the C function to give a `Ptr<u8>` where it gives bytes or text".to_string(),
        ),
      );
    }
    if let Some(of) = self.unsized_pointer_of(&lhs).filter(|_| !self.prelude_code) {
      self.diagnostics.push(
        Diagnostic::error(
          "ffi::unsized_pointer",
          format!("a `Ptr<{}>` can't be read, written or moved", of),
          ast.span(),
        )
        .with_primary_label(format!("C's layout doesn't say how big a `{}` is", of))
        .with_help(
          "`read`, `write` and `offset` are for a `Ptr` to a number, a `boolean`, a `struct` of an `extern` block, or a `Ptr`: a `type`'s memory is C's alone".to_string(),
        ),
      );
    }
    if self.reads_raw_memory(&lhs, source_name.as_deref())
      && !call_hir.is_some_and(|call| self.hir_db.is_in_unsafe(call))
    {
      let (message, label) = match self.ty_db.expr(&lhs) {
        TypedExpr::ObjectFieldAccess { field, .. } if field == "call" => (
          "calling through a C function pointer needs `unsafe`",
          "this calls the function at an address C gave",
        ),
        TypedExpr::ObjectFieldAccess { field, .. } if field == "write" => (
          "writing through a `Ptr` needs `unsafe`",
          "this reads memory C gave",
        ),
        TypedExpr::ObjectFieldAccess { field, .. } if field == "offset" => {
          ("moving a `Ptr` needs `unsafe`", "this reads memory C gave")
        }
        _ => (
          "reading through a `Ptr` needs `unsafe`",
          "this reads memory C gave",
        ),
      };
      self.diagnostics.push(
        Diagnostic::error("ffi::unsafe", message.to_string(), ast.span())
        .with_primary_label(label.to_string())
        .with_help(
          "write it in `unsafe { ... }`, where it's yours to know that the address is still good and what's there".to_string(),
        ),
      );
    }
    self.note_receiver(scope, &callee_hir, lhs);
    let arg_hirs = args;
    let wanted = self.want_arguments(scope, &callee_hir, lhs, args, ast, module_map);
    let args = args
      .iter()
      .map(|arg| self.infer_value(scope, arg, module_map))
      .collect::<Vec<_>>();
    self.unwant(wanted);
    let args = self.as_carried(scope, call_hir, lhs, arg_hirs, args, module_map);
    self.note_arguments(scope, arg_hirs, &args);
    // `print` writes text: bytes have none until the program says how (hex, or as UTF-8).
    // So do `os`'s `eprint` and `Writer`'s methods, through `__os_write`: its first argument
    // is what's written, and the error is at the call of them.
    let writes = match source_name.as_deref() {
      Some("print") => Some(("`print` doesn't write bytes", arg_hirs.len())),
      Some("__os_write") => Some(("`eprint`, `print` and `write` don't write bytes", 1)),
      _ => None,
    };
    if let Some((message, written)) = writes {
      for (hir, typed) in arg_hirs.iter().zip(&args).take(written) {
        let ty = self.ty_db.expr(typed).ty();
        if ty.each().iter().any(|m| matches!(m, Ty::Bytes(_))) {
          // (Of `os`'s, only a `Writer` has it, but a program with bytes to write can get one.)
          let also = match written == 1 && source_name.as_deref() == Some("__os_write") {
            true => ", or write them as they are with a `Writer`'s `write_bytes`",
            false => "",
          };
          self.diagnostics.push(
            Diagnostic::error(
              "type::print_bytes",
              message.to_string(),
              self.hir_db.get_expr(hir).span(),
            )
            .with_primary_label(format!("this is {}", crate::english::a(ty.written())))
            .with_help(format!(
              "print them as text with `.to_text_lossy()`, or as hex with `.to_hex()`{also}"
            )),
          );
        }
      }
    }
    // What a function given to a `Shared`'s `read` gives, which holds up those who'd change it.
    let is_read = matches!(self.ty_db.expr(&lhs), TypedExpr::ObjectFieldAccess { field, .. } if field == "__done_reading");
    let given = args.first().filter(|_| is_read);
    if given.is_some_and(|given| matches!(self.ty_db.expr(given).ty(), Ty::Task(_))) {
      self.diagnostics.push(
        Diagnostic::error(
          "type::shared_waits",
          "a function given to a `Shared`'s `read` can't wait".to_string(),
          ast.span(),
        )
        .with_primary_label("this is after it, and it gives a task".to_string())
        .with_help(
          "`get()` gives the value as it is now, to be used after waiting: `let value = shared.get()`"
            .to_string(),
        ),
      );
    }
    // `json`'s writer of any value: the value has to be one JSON can hold, all through.
    if source_name.as_deref() == Some("__json_text") {
      if let (Some(hir), Some(typed)) = (arg_hirs.first(), args.first()) {
        let ty = self.ty_db.expr(typed).ty();
        if let Some((what, at)) = self.not_json(&ty, String::new(), &mut Vec::new()) {
          let label = if at.is_empty() {
            format!("this is {}", what)
          } else {
            format!("this has {} at `{}`", what, at)
          };
          self.diagnostics.push(
            Diagnostic::error(
              "type::not_json",
              format!("`json::encode` and `json::to_json` can't write {}", what),
              self.hir_db.get_expr(hir).span(),
            )
            .with_primary_label(label)
            .with_help(
              "JSON holds numbers, strings, booleans, arrays, objects, `Option`s and maps with string keys".to_string(),
            ),
          );
        }
      }
    }
    let call = self.infer_matched_call(scope, &callee_hir, &lhs, &args, ast, module_map);
    self.check_shared_waits(&args, &call, ast.span());
    if source_name.as_deref() == Some(crate::BENCH_HIDDEN) {
      self.hide(call, &args);
    }
    if source_name.is_some_and(|name| crate::BENCH_CASES.contains(&name.as_str())) {
      self.warn_known_benchmark(arg_hirs, &args);
    }
    call
  }

  /// A benchmark's body, written there, that the checker has worked out already: the time would be
  /// that of making what it gives.
  fn warn_known_benchmark(&mut self, hirs: &[DatabaseIdx], args: &[TypedDatabaseIdx]) {
    let ([_, hir], [_, typed]) = (hirs, args) else {
      return;
    };
    let Expr::Function { body, .. } = self.hir_db.get_expr(hir) else {
      return;
    };
    let gives = match self.hir_db.get_expr(body) {
      Expr::Block { stmts, .. } => match stmts.last() {
        Some(Stmt::Expr(last)) => last,
        _ => return,
      },
      _ => body,
    };
    let span = self.hir_db.get_expr(gives).span();
    let TypedExpr::FunctionDef(def) = self.ty_db.expr(typed) else {
      return;
    };
    if !self.ty_db.expr(&def.body).ty().has_value() || !self.is_pure(&def.body) {
      return;
    }
    self.diagnostics.push(
      Diagnostic::warning(
        "bench::known",
        "what this benchmark gives is known before it runs, so there's no work to time".to_string(),
        span,
      )
      .with_primary_label("worked out by the compiler".to_string())
      .with_help(
        "put what it starts from in `hidden(...)`, which `use bench::{ hidden }` gives: `hidden([3, 1, 2]).sort()`"
          .to_string(),
      ),
    );
  }

  /// Has `call`, of the `bench` module's leaf, give its argument's type without what's known of
  /// the value.
  fn hide(&mut self, call: TypedDatabaseIdx, args: &[TypedDatabaseIdx]) {
    let Some(given) = args.first().map(|a| self.ty_db.expr(a).ty().deconst()) else {
      return;
    };
    // (Which of an enum's variants it is is known of the value too.)
    let given = self
      .of_whole_enums(&given)
      .unwrap_or_else(|| self.whole_enums(&given));
    // (What stands for the result is a reference to the leaf, whose fields the result's aren't.)
    let result = self.ty_db.alloc(TypedExpr::Unresolved);
    if let TypedExpr::FunctionCall { ty, ret, .. } = self.ty_db.expr_mut(&call) {
      *ty = given;
      *ret = result;
    }
  }

  /// The prelude's `__c_read(p)`, `__c_write(p, value)`, `__c_offset(p, n)` and
  /// `__c_size(value)`: memory C lays out, of the type a `Ptr` is to, or of a value's.
  fn c_memory(&mut self, op: CMemoryOp, args: Vec<TypedDatabaseIdx>) -> TypedDatabaseIdx {
    let first = args
      .first()
      .map(|a| self.ty_db.expr(a).ty())
      .unwrap_or(Ty::Error);
    let pointed = match &first {
      Ty::Instance(name, targs, _) if name.as_str() == "Ptr" || name.as_str() == "Buffer" => {
        targs.first().cloned().unwrap_or(Ty::Error)
      }
      _ => Ty::Error,
    };
    // The value's own type, not what's known of it: a `Buffer` of `0u8` holds `u8`s.
    let general = first.deconst();
    let (elem, ty) = match op {
      CMemoryOp::Read => (pointed.clone(), pointed),
      CMemoryOp::Write => (pointed, Ty::Void),
      CMemoryOp::Offset => (pointed, first),
      CMemoryOp::Size => (general, Ty::Number(NumTy::I64, None)),
      CMemoryOp::Buffer => (
        general.clone(),
        Ty::Instance("Buffer".into(), vec![general], None),
      ),
      CMemoryOp::Start => (
        pointed.clone(),
        Ty::Instance("Ptr".into(), vec![pointed], None),
      ),
    };
    self.ty_db.alloc(TypedExpr::CMemory { op, args, elem, ty })
  }

  /// Whether calling `callee` reads raw memory (docs/design/ffi.md): `text` or `bytes` of a
  /// `Ptr`, or the prelude's functions under them.
  fn reads_raw_memory(&self, callee: &TypedDatabaseIdx, name: Option<&str>) -> bool {
    if name.is_some_and(|n| n.starts_with("__ptr_")) {
      return true;
    }
    let TypedExpr::ObjectFieldAccess { object, field, .. } = self.ty_db.expr(callee) else {
      return false;
    };
    // A call through a C function pointer.
    if field == "call"
      && self.ty_db.expr(object).ty().each().iter().any(
        |t| matches!(t, Ty::Instance(name, _, _) if self.hir_db.c_function_type(name.as_str())),
      )
    {
      return true;
    }
    matches!(
      field.as_str(),
      "text" | "bytes" | "read" | "write" | "offset"
    ) && self
      .ty_db
      .expr(object)
      .ty()
      .each()
      .iter()
      .any(|t| matches!(t, Ty::Instance(name, _, _) if name.as_str() == "Ptr"))
  }

  /// For `read` or `write` of a `Ptr` to something C's layout doesn't say the size of (a
  /// `type`, or anything not a number, a C struct or a `Ptr`), what it's to.
  fn unsized_pointer_of(&self, callee: &TypedDatabaseIdx) -> Option<String> {
    let TypedExpr::ObjectFieldAccess { object, field, .. } = self.ty_db.expr(callee) else {
      return None;
    };
    if field != "read" && field != "write" && field != "offset" {
      return None;
    }
    let Ty::Instance(name, args, _) = self.ty_db.expr(object).ty() else {
      return None;
    };
    if name.as_str() != "Ptr" {
      return None;
    }
    let to = args.first()?;
    let laid_out = match to {
      Ty::Number(n, _) => !matches!(n, NumTy::Any | NumTy::F16 | NumTy::BF16),
      Ty::Boolean(_) => true,
      Ty::Instance(name, _, _) => {
        name.as_str() == "Ptr"
          || self.hir_db.c_struct(name.as_str()).is_some()
          || self.hir_db.c_function_type(name.as_str())
      }
      Ty::Union(_) => to.members().iter().all(|m| match m {
        Ty::Instance(name, args, _) if name.to_string().ends_with("::Some") => {
          matches!(args.first(), Some(Ty::Instance(p, _, _)) if p.as_str() == "Ptr")
        }
        Ty::Instance(name, _, _) => name.to_string().ends_with("::None"),
        _ => false,
      }),
      _ => false,
    };
    (!laid_out).then(|| to.written().to_string())
  }

  /// For `text` or `bytes` of a `Ptr` to something other than bytes, what it's to.
  fn read_pointer_of(&self, callee: &TypedDatabaseIdx) -> Option<String> {
    let TypedExpr::ObjectFieldAccess { object, field, .. } = self.ty_db.expr(callee) else {
      return None;
    };
    if field != "text" && field != "bytes" {
      return None;
    }
    let ty = self.ty_db.expr(object).ty();
    let Ty::Instance(name, args, _) = &ty else {
      return None;
    };
    if name.as_str() != "Ptr" {
      return None;
    }
    match args.first() {
      Some(Ty::Number(crate::typed_hir::NumTy::U8 | crate::typed_hir::NumTy::I8, _)) | None => None,
      Some(other) => Some(other.written().to_string()),
    }
  }

  /// What in a value of type `ty` JSON can't hold, and where (`.a[]`), if anything: a
  /// function, a task, bytes, a trait's value, or a map whose keys aren't strings. `seen`
  /// holds the structs being looked into, for one that holds itself.
  fn not_json(&self, ty: &Ty, at: String, seen: &mut Vec<String>) -> Option<(String, String)> {
    match ty {
      Ty::Function { .. } => Some(("a function".to_string(), at)),
      Ty::Void => Some(("nothing (what gives no value)".to_string(), at)),
      Ty::Task(_) => Some(("a task".to_string(), at)),
      Ty::Bytes(_) => Some(("bytes".to_string(), at)),
      Ty::Trait(name) => Some((format!("a `{}` (a trait's value)", name.as_str()), at)),
      Ty::Host(_) => Some((format!("a `{}` (the browser's)", ty.written()), at)),
      Ty::Map(k, v) => {
        if k
          .each()
          .iter()
          .any(|m| !matches!(m, Ty::String(_) | Ty::Generic | Ty::Param(_)))
        {
          return Some(("a map whose keys aren't strings".to_string(), at));
        }
        self.not_json(v, format!("{}[]", at), seen)
      }
      Ty::Array(arr) => self.not_json(&arr.element(), format!("{}[]", at), seen),
      Ty::Union(members) => members
        .iter()
        .find_map(|m| self.not_json(m, at.clone(), seen)),
      Ty::Object(Some(fields)) => fields
        .iter()
        .find_map(|(name, t)| self.not_json(t, format!("{}.{}", at, name), seen)),
      Ty::Instance(name, args, _) => {
        let name = name.as_str().to_string();
        if seen.contains(&name) {
          return None;
        }
        seen.push(name.clone());
        let found = match self.struct_fields.get(&name) {
          Some(fields) => fields
            .clone()
            .iter()
            .find_map(|(field, t)| self.not_json(t, format!("{}.{}", at, field), seen)),
          None => None,
        };
        seen.pop();
        // (What's in an opaque type isn't for others to know of.)
        let own = name.rsplit('/').next().unwrap_or(&name);
        let found = match self.is_opaque(&name) {
          true => found.map(|_| (crate::english::a(own), at.clone())),
          false => found,
        };
        found.or_else(|| args.iter().find_map(|t| self.not_json(t, at.clone(), seen)))
      }
      _ => None,
    }
  }

  /// A call of `callee`, as written at `callee_hir`, with `args` lined up with its
  /// parameters.
  fn infer_written_call(
    &mut self,
    scope: &mut Scope,
    callee_hir: &DatabaseIdx,
    callee: &TypedDatabaseIdx,
    args: &Vec<TypedDatabaseIdx>,
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let call = self.infer_function_call_impl(scope, callee, args, ast, module_map);
    // Call through a variable only where the source names it: a parameter stands for its
    // argument while a call is inlined (`g(x)` in `twice(inc)` reaches `inc`), but the
    // call is compiled where the parameter is in scope, not the argument's variable.
    let hir_db = Rc::clone(&self.hir_db);
    let named_here = match (self.ty_db.expr(callee), hir_db.get_expr(callee_hir)) {
      (TypedExpr::VariableRef { var, .. }, Expr::VariableRef { var: name, .. }) => {
        is_name_for(var, name)
      }
      _ => false,
    };
    if !named_here {
      self.calls_through_variables.remove(&call);
    }
    self.note_value_call(scope, *callee, call);
    // The function the call was followed to, where that isn't what's written.
    let followed = match self.ty_db.expr(&call) {
      TypedExpr::FunctionCall { def, .. } if def != callee => *def,
      _ => return call,
    };
    if !matches!(self.ty_db.expr(&followed), TypedExpr::FunctionDef(_)) {
      return call;
    }
    let written = match self.ty_db.expr(callee) {
      TypedExpr::VariableRef { .. } => named_here,
      // A function that's called gives the one to call, or a block does: it's made there,
      // with what it captures.
      TypedExpr::FunctionCall { .. } | TypedExpr::Block { .. } => {
        self.calls_through_variables.insert(call, *callee);
        true
      }
      // A function in an object, rather than a trait's method.
      TypedExpr::ObjectFieldAccess { .. } => !self.impl_method_sources.contains_key(&followed),
      _ => false,
    };
    if written {
      self.ty_db.set_callee(call, *callee);
    }
    call
  }

  /// Callee text for user-facing call errors, e.g. `foo` or `a::b`.
  /// For `Point::nope(...)`, what `Point`'s own functions are (`impl Point { .. }`), if it
  /// has any.
  fn type_functions_help(&self, called: &str) -> Option<String> {
    let (ty, _) = called.rsplit_once("::")?;
    let ty = ty.rsplit("::").next().unwrap_or(ty);
    let prefix = format!("{}::", ty);
    let mut functions: Vec<&str> =
      self
        .hir_db
        .defs_iter()
        .into_iter()
        .map(|(_, stmt)| stmt)
        .chain(self.hir_db.block_stmts())
        .filter_map(|stmt| match stmt {
          hir::Stmt::FunctionDef { name, .. } => hir::own_name(name).strip_prefix(prefix.as_str()),
          _ => None,
        })
        .chain(
          self.hir_db.left_out.iter().filter_map(|m| {
            (!m.takes_self && hir::own_name(&m.ty) == ty).then_some(m.name.as_str())
          }),
        )
        .filter(|f| !f.starts_with("__") && !f.contains('$'))
        .collect();
    if functions.is_empty() {
      return None;
    }
    functions.sort();
    functions.dedup();
    let listed: Vec<String> = functions.iter().map(|f| format!("`{}`", f)).collect();
    Some(format!("`{}` has the functions {}", ty, listed.join(", ")))
  }

  fn function_call_callee_display_name(ast: &ast::expr::FunctionCall) -> Option<String> {
    let f = ast.func()?;
    match f {
      AstExpr::VariableRef(v) => Some(v.name()),
      AstExpr::PathExpr(p) => {
        let segs = p.segments();
        if segs.is_empty() {
          None
        } else {
          Some(segs.join("::"))
        }
      }
      _ => None,
    }
  }

  /// Last path segment, for matching a `pub f name` export in a dependency.
  fn basename_for_module_lookup(callee_display: &str) -> &str {
    callee_display.rsplit("::").next().unwrap_or(callee_display)
  }

  /// "`pi` is in the `math` module: ...", for a name the standard library exports.
  fn stdlib_use_help(&self, name: &str) -> Option<String> {
    // Finding them reads every module. None exports a `__` name, and what's reported while
    // checking ahead isn't kept: a name defined further down is unknown there.
    if name.starts_with("__") || !self.checking_ahead.is_empty() {
      return None;
    }
    let module = (self.stdlib_exports?)(name)?;
    // (`Tensor::new` comes with `Tensor`.)
    let used = name.split("::").next().unwrap_or(name);
    Some(format!(
      "`{name}` is in the standard library's `{module}` module: add `use {module}::{{ {used} }}`"
    ))
  }

  /// If a dependency module exports a public function with this basename, return `mod::name`.
  fn suggest_module_path_for_function(
    module_map: Option<&ModuleMap<'_>>,
    function_basename: &str,
  ) -> Option<String> {
    let map = module_map?;
    let mut keys: Vec<String> = map.keys().cloned().collect();
    keys.sort();
    for mod_name in keys {
      let dep = map.get(&mod_name)?;
      if matches!(
        dep.ty_db.definition(function_basename),
        Some(TypedStmt::FunctionDef { pub_vis: true, .. })
      ) {
        return Some(format!("{mod_name}::{function_basename}"));
      }
    }
    None
  }

  /// Defines the structs that `stmts`, a block's or the program's, define: they can be used before
  /// that. What's wrong with one is reported when it's reached.
  pub(super) fn declare_structs(
    &mut self,
    scope: &mut Scope,
    stmts: &[Stmt],
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let reported = self.diagnostics.bundle.items.len();
    for stmt in stmts {
      if matches!(stmt, Stmt::StructDef { .. }) {
        self.infer_stmt(scope, Either::Left(stmt), module_map);
      }
    }
    self.diagnostics.bundle.items.truncate(reported);
  }

  /// The functions `stmts` define, in either form: `f name(...) { ... }`, and
  /// `let name = f(...) ...`, each with the values defined before it there.
  /// Function bodies in the block can call them before their definitions (see
  /// [`Scope::declare_pending`]).
  pub(super) fn function_definitions(&self, stmts: &[Stmt]) -> Vec<(String, PendingDef)> {
    let is_function = |stmt: &Stmt| match stmt {
      Stmt::FunctionDef { .. } => true,
      Stmt::VariableDef { value, .. } => {
        matches!(self.hir_db.get_expr(value), Expr::Function { .. })
      }
      _ => false,
    };
    // Most blocks have none.
    let Some(last) = stmts.iter().rposition(is_function) else {
      return Vec::new();
    };
    let mut before: Vec<Rc<Stmt>> = Vec::new();
    let pending = |stmt: &Stmt, before: &[Rc<Stmt>]| PendingDef {
      stmt: stmt.clone(),
      before: before.to_vec(),
    };
    let mut functions = Vec::new();
    for stmt in &stmts[..=last] {
      match stmt {
        Stmt::FunctionDef { name, .. } | Stmt::VariableDef { name, .. } if is_function(stmt) => {
          functions.push((name.clone(), pending(stmt, &before)))
        }
        Stmt::VariableDef { .. } => before.push(Rc::new(stmt.clone())),
        _ => {}
      }
    }
    functions
  }

  /// The type of a call to `function`, which the block `depth` deep defines further down,
  /// made from a function body above it: what the call gives when the definition, checked
  /// ahead in that block as it stands here, is called with `args`. Only the type: what it's worked
  /// out to be isn't known, as the call happens later. What's wrong with the call is reported, but
  /// the definition's own mistakes are when it's reached. `_` while that function is already being checked
  /// ahead (two that call each other).
  fn call_ahead(
    &mut self,
    scope: &Scope,
    function: &Later,
    depth: usize,
    args: &Vec<TypedDatabaseIdx>,
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Ty {
    // It depends on which functions are being checked ahead.
    self.repeats.note_one_off();
    let Some(pending) = &function.pending else {
      return Ty::Generic;
    };
    let (Stmt::FunctionDef { name, value, .. } | Stmt::VariableDef { name, value, .. }) =
      &pending.stmt
    else {
      return Ty::Generic;
    };
    let value = *value;
    if let Some(gives) = self.gives_as_written_ahead(&value, args, module_map) {
      return gives;
    }
    let arg_tys: Vec<Ty> = args.iter().map(|a| self.ty_db.expr(a).ty()).collect();
    let held: Vec<Option<Ty>> = args.iter().map(|a| self.may_hold(scope, *a)).collect();
    let call_key = (value, depth, format!("{:?} {:?}", arg_tys, held));
    if let Some(ty) = self.ahead_calls.get(&call_key) {
      return ty.clone();
    }
    if self.checking_ahead.contains(&value) {
      // A call met while checking it ahead (it calls itself): what it declares, if it does,
      // or what checking its definition found it gives.
      // Unknown, a `match` around the call would take only its other cases' type, and the
      // caller checked meanwhile would keep that.
      return self
        .ahead_defs
        .get(&(value, depth))
        .and_then(|def| {
          self
            .declared_call_ty(def)
            .or_else(|| self.recursive_results.get(def).cloned())
        })
        // (Or what it's written to, before its definition has been checked at all.)
        .or_else(|| self.written_result(&value, module_map))
        .unwrap_or(Ty::Generic);
    }
    self.checking_ahead.push(value);
    let reported = self.diagnostics.bundle.items.len();
    let shadows = self.local_shadows;
    let start = self.start_check();
    let def = match self.ahead_defs.get(&(value, depth)) {
      Some(def) => Some(*def),
      None => {
        let mut block = scope.up_to(depth);
        let errors = self.diagnostics.errors_found;
        // The values defined between here and it, which it may use, as they
        // will be when it's reached.
        for earlier in &pending.before {
          let defined = match &**earlier {
            Stmt::VariableDef { name, .. } => block.frame_def(name).is_some(),
            _ => true,
          };
          if !defined {
            self.infer_stmt(&mut block, Either::Left(earlier), module_map);
          }
        }
        self.infer_stmt(&mut block, Either::Left(&pending.stmt), module_map);
        let def = block.def(name);
        if let Some(def) = def {
          self.ahead_defs.insert((value, depth), def);
          self.ahead_log.push((value, depth, None));
        }
        match self.diagnostics.errors_found > errors {
          true => self.ahead_wrong.insert((value, depth)),
          false => self.ahead_wrong.remove(&(value, depth)),
        };
        def
      }
    };
    self.diagnostics.bundle.items.truncate(reported);
    let ty = match def {
      Some(def) => {
        let mut at_call = scope.clone();
        let call = self.infer_function_call_impl(&mut at_call, &def, args, ast, module_map);
        self.ty_db.expr(&call).ty().shape()
      }
      None => Ty::Generic,
    };
    // (Not its warnings, of what this call doesn't reach. Nor what's in a body that has mistakes
    // for any call, as those are the definition's.)
    let body_counts = !self.ahead_wrong.contains(&(value, depth));
    let mut at = 0;
    self.diagnostics.bundle.items.retain(|d| {
      at += 1;
      at <= reported || (d.is_error() && (body_counts || ast.span().contains_range(d.span)))
    });
    let is_wrong = self.diagnostics.bundle.items.len() > reported;
    self.local_shadows = shadows;
    self.checking_ahead.pop();
    // (Another call like it is as wrong, where it is.)
    if is_wrong {
      self.note_ahead(&start);
      return ty;
    }
    self
      .ahead_log
      .push((call_key.0, call_key.1, Some(call_key.2.clone())));
    self.ahead_calls.insert(call_key, ty.clone());
    self.note_ahead(&start);
    ty
  }

  /// What a call of the function `value` gives, as it's written, if that names no type parameter.
  fn written_result(
    &mut self,
    value: &DatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let Expr::Function {
      ret, type_params, ..
    } = self.hir_db.get_expr(value)
    else {
      return None;
    };
    let ret = ret.clone().filter(|_| type_params.is_empty())?;
    // (What's wrong with it is said where it's defined.)
    let reported = self.diagnostics.bundle.items.len();
    let ty = self.resolve_type(&ret, module_map);
    self.diagnostics.bundle.items.truncate(reported);
    (!matches!(ty, Ty::Error | Ty::Generic) && !Self::mentions_param(&ty)).then_some(ty)
  }

  /// What a call to the function `def` gives by what it declares, if it does (and not in
  /// terms of its type parameters, which a call that isn't followed doesn't work out): a
  /// `Task` of it for an async function.
  fn declared_call_ty(&self, def: &TypedDatabaseIdx) -> Option<Ty> {
    let declared = self.declared_ret_types.get(def)?;
    if Self::mentions_param(declared) {
      return None;
    }
    let is_async = match self.ty_db.expr(def) {
      TypedExpr::FunctionDef(FunctionDef { body, .. }) => self.ty_db.contains_await(body),
      _ => false,
    };
    Some(if is_async {
      Ty::Task(Box::new(declared.clone()))
    } else {
      declared.clone()
    })
  }

  /// Forgets what checking ahead found for functions of blocks `depth` frames deep or
  /// deeper (see `ahead_defs`), when such a block is left.
  pub(super) fn forget_ahead(&mut self, depth: usize) {
    self.ahead_defs.retain(|(_, d), _| *d < depth);
    self.ahead_calls.retain(|(_, d, _), _| *d < depth);
    self.ahead_log.retain(|(_, d, _)| *d < depth);
  }

  /// Forgets what checking ahead found since `ahead_log` was `logged` long.
  pub(super) fn forget_ahead_since(&mut self, logged: usize) {
    for (value, depth, args) in self.ahead_log.split_off(logged.min(self.ahead_log.len())) {
      match args {
        None => {
          self.ahead_defs.remove(&(value, depth));
        }
        Some(args) => {
          self.ahead_calls.remove(&(value, depth, args));
        }
      }
    }
  }

  /// `name`, a function defined further down, used by code that runs before it.
  fn push_used_before_definition(&mut self, name: &str, span: TextRange) {
    self.diagnostics.push(
      Diagnostic::error(
        "type::used_before_definition",
        format!("`{}` is used before its definition", name),
        span,
      )
      .with_primary_label(format!("`{}` is defined further down", name))
      .with_help(format!(
        "move this after `{}`'s definition: code runs in order, though function bodies can call functions defined anywhere in their block",
        name
      )),
    );
  }

  /// A `struct_name` literal that runs before the struct's definition and leaves out `field`, whose
  /// default is worked out by code written there.
  fn push_default_too_early(&mut self, struct_name: &str, field: &str, span: TextRange) {
    self.diagnostics.push(
      Diagnostic::error(
        "type::used_before_definition",
        format!("`{struct_name}`'s default for `{field}` is used before its definition"),
        span,
      )
      .with_primary_label(format!("`{struct_name}` is defined further down"))
      .with_help(format!(
        "move this after `{struct_name}`'s definition, or give it `{field}`: code runs in order, and a default can use what's defined before its struct"
      )),
    );
  }

  /// `what` takes `expected` arguments but was given `found`.
  fn push_arity(&mut self, what: &str, expected: usize, found: usize, span: TextRange) {
    let n = |k: usize| format!("{} argument{}", k, if k == 1 { "" } else { "s" });
    self.diagnostics.push_labeled(
      "type::arity",
      format!(
        "{} takes {} but {} {} given",
        what,
        n(expected),
        found,
        if found == 1 { "was" } else { "were" }
      ),
      span,
      format!("expected {}, found {}", n(expected), found),
    );
  }

  /// `what` takes between `min` and `max` arguments but was given `found`.
  pub(super) fn push_arity_between(
    &mut self,
    what: &str,
    min: usize,
    max: usize,
    found: usize,
    span: TextRange,
  ) {
    self.diagnostics.push_labeled(
      "type::arity",
      format!(
        "{} takes {} or {} arguments but {} {} given",
        what,
        min,
        max,
        found,
        if found == 1 { "was" } else { "were" }
      ),
      span,
      format!("expected {} or {} arguments, found {}", min, max, found),
    );
  }

  /// A label listing an object's fields, for "no such field/method" errors.
  fn fields_label<'k>(fields: impl Iterator<Item = &'k String>) -> String {
    let names: Vec<String> = fields.map(|f| format!("`{}`", f)).collect();
    match names.len() {
      0 => "this object has no fields".to_string(),
      1 => format!("its only field is {}", names[0]),
      _ => format!("its fields are {}", names.join(", ")),
    }
  }

  /// An expression whose value is a function only known at runtime, like an if/else whose
  /// branches are functions, or one taken out of a `Result` or a task.
  fn is_runtime_function_value(expr: &TypedExpr) -> bool {
    matches!(
      expr,
      TypedExpr::Conditional { ty, .. }
        | TypedExpr::DynamicMethodCall { ty, .. }
        | TypedExpr::Match { ty, .. }
        | TypedExpr::For { ty, .. }
        | TypedExpr::While { ty, .. }
        | TypedExpr::Closing { ty, .. }
        | TypedExpr::Try { ty, .. }
        | TypedExpr::Await { ty, .. }
        | TypedExpr::Sync { ty, .. }
        | TypedExpr::Unsafe { ty, .. }
        | TypedExpr::ArrayElement { ty, .. }
        | TypedExpr::ArrayElementFromEnd { ty, .. }
        | TypedExpr::Index { ty, .. }
        if matches!(ty, Ty::Function { .. } | Ty::Generic)
    )
  }

  /// A call of `callee`, a function value chosen when the program runs (`value_idx`
  /// gives it: a fold's result, an array element, ...). Its type, when that's a function
  /// type, checks the call's arity and gives its result; otherwise the result isn't known.
  /// When the checker sees every function it can be, the result is what they give with
  /// these arguments, as for a call by name: a function's type alone says what it gives
  /// for any argument, so less (`f(x) = x + 1` gives a string for a string).
  #[allow(clippy::too_many_arguments)]
  fn runtime_function_call(
    &mut self,
    scope: &Scope,
    callee: &TypedDatabaseIdx,
    value_idx: TypedDatabaseIdx,
    value: &TypedExpr,
    args: &[TypedDatabaseIdx],
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let Ty::Function { params, ret } = value.ty() else {
      return self.opaque_call(callee, args);
    };
    if params.len() != args.len() {
      self.push_arity("this function", params.len(), args.len(), ast.span());
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let arg_tys: Vec<Ty> = args.iter().map(|a| self.ty_db.expr(a).ty()).collect();
    let ret = match self.result_through(scope, value_idx, &arg_tys, module_map) {
      Some(ty) if !matches!(ty, Ty::Error) => Some(Box::new(ty)),
      Some(_) => {
        self.report_called(scope, value_idx, &arg_tys, module_map);
        ret
      }
      None => ret,
    };
    let call = self.opaque_call(callee, args);
    if let (Some(ret), TypedExpr::FunctionCall { ty, .. }) = (ret, self.ty_db.expr_mut(&call)) {
      *ty = *ret;
    }
    call
  }

  /// The function definitions value `idx` can be, when the checker can see every one: a
  /// definition, a name for one, an element of an array of them, either branch of an
  /// `if`. `None` when any may be something it can't see into (a parameter, a call's
  /// result).
  fn function_defs_of(
    &self,
    scope: &Scope,
    idx: TypedDatabaseIdx,
    depth: usize,
  ) -> Option<Vec<TypedDatabaseIdx>> {
    if depth > 8 {
      return None;
    }
    match self.ty_db.expr(&idx) {
      TypedExpr::FunctionDef(_) => Some(vec![idx]),
      TypedExpr::VariableRef { .. } => {
        let def = self.referent_of(scope, idx)?;
        if def == idx {
          return None;
        }
        self.function_defs_of(scope, def, depth + 1)
      }
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => {
        let mut defs = self.function_defs_of(scope, *then_branch, depth + 1)?;
        defs.extend(self.function_defs_of(scope, *else_branch, depth + 1)?);
        Some(defs)
      }
      // An element: the one at a known position, or any of them.
      TypedExpr::Index { array, index, .. } => {
        let at = match self.ty_db.expr(index).ty() {
          Ty::Number(_, Some(crate::typed_hir::Num::Int(n))) if n >= 0 => Some(n as usize),
          _ => None,
        };
        self.array_function_defs(scope, *array, at, depth + 1)
      }
      TypedExpr::ArrayElement { array, index, .. } => {
        self.array_function_defs(scope, *array, Some(*index), depth + 1)
      }
      TypedExpr::ArrayElementFromEnd { array, .. } => {
        self.array_function_defs(scope, *array, None, depth + 1)
      }
      _ => None,
    }
  }

  /// The function definitions the elements of array `idx` are (the one at `at`, if
  /// given), as [`TyCheck::function_defs_of`].
  fn array_function_defs(
    &self,
    scope: &Scope,
    idx: TypedDatabaseIdx,
    at: Option<usize>,
    depth: usize,
  ) -> Option<Vec<TypedDatabaseIdx>> {
    if depth > 8 {
      return None;
    }
    match self.ty_db.expr(&idx) {
      TypedExpr::Array {
        vals: Some(vals), ..
      } => match at {
        Some(k) => self.function_defs_of(scope, *vals.get(k)?, depth + 1),
        None => {
          let mut defs = Vec::new();
          for v in vals {
            defs.extend(self.function_defs_of(scope, *v, depth + 1)?);
          }
          Some(defs)
        }
      },
      TypedExpr::VariableRef { .. } => {
        let def = self.referent_of(scope, idx)?;
        if def == idx {
          return None;
        }
        self.array_function_defs(scope, def, at, depth + 1)
      }
      _ => None,
    }
  }

  /// As [`TyCheck::referent`], by the variable's name as code generators will see it.
  fn referent_of(&self, scope: &Scope, variable: TypedDatabaseIdx) -> Option<TypedDatabaseIdx> {
    match self.ty_db.expr(&variable) {
      TypedExpr::VariableRef { var, .. } if !self.refers.contains_key(&variable) => {
        scope.renamed_def(var).or_else(|| scope.plain_def(var))
      }
      _ => self.referent(scope, variable),
    }
  }

  /// What function definition `def` gives called with arguments of types `arg_tys`: its
  /// body checked with them, as a call checks it, but quietly (what goes wrong in there
  /// is the caller's to report, from the result). `None` where that can't be worked out
  /// here: a different number of arguments, a function already being checked (a
  /// recursive one), or the checking budget spent.
  fn result_for(
    &mut self,
    scope: &Scope,
    def: TypedDatabaseIdx,
    arg_tys: &[Ty],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let reported = self.diagnostics.bundle.items.len();
    let result = self.result_or_errors(scope, def, arg_tys, module_map);
    self.diagnostics.bundle.items.truncate(reported);
    result
  }

  /// [`TyCheck::result_for`], reporting what's wrong with the body.
  fn result_or_errors(
    &mut self,
    scope: &Scope,
    def: TypedDatabaseIdx,
    arg_tys: &[Ty],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let TypedExpr::FunctionDef(FunctionDef {
      params,
      body,
      body_hir,
      closure_scope,
      ..
    }) = self.ty_db.expr(&def).clone()
    else {
      return None;
    };
    if params.len() != arg_tys.len() {
      return None;
    }
    let depth = self.inlining.iter().filter(|f| **f == def).count();
    self.note_followed(def, true, depth);
    if depth > 0 || self.inlined_bodies >= MAX_INLINED_BODIES {
      return None;
    }
    let bindings: FxIndexMap<String, TypedDatabaseIdx> = params
      .iter()
      .zip(arg_tys)
      .map(|((name, param), ty)| {
        // An annotated parameter keeps its written type for an argument of unknown type.
        let arg = if matches!(ty, Ty::Generic) && self.annotated_params.contains(param) {
          *param
        } else {
          // (It stands for itself: another of its name may be what it's given to.)
          self.alloc_binding(name, ty.clone())
        };
        (name.clone(), arg)
      })
      .collect();
    let reported = self.diagnostics.bundle.items.len();
    let shadows = self.local_shadows;
    let (_, ty) =
      self.check_called_body(scope, def, &closure_scope, &bindings, &body_hir, module_map);
    let failed = self.diagnostics.bundle.items[reported..]
      .iter()
      .any(|d| d.is_error());
    self.local_shadows = shadows;
    if failed {
      return Some(Ty::Error);
    }
    let ty = match self.declared_open(&def) {
      Some(declared) => Self::with_declared_args(&ty, declared),
      None => ty,
    };
    Some(if self.ty_db.contains_await(&body) {
      Ty::Task(Box::new(ty))
    } else {
      ty
    })
  }

  /// The type function value `arg` (of type `actual`) has for a parameter of function
  /// type `required`: a function whose parameters it doesn't say (`f(x) = x + 1`), checked
  /// with the parameter's argument types, gives what it does with them (a string for a
  /// string), not what its type says it gives for any. Anything else, and one that
  /// can't take them, as it is.
  fn function_for(
    &mut self,
    scope: &Scope,
    arg: TypedDatabaseIdx,
    actual: Ty,
    required: &Ty,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Ty {
    let (
      Ty::Function {
        params: wanted,
        ret: Some(_),
      },
      Ty::Function { params: have, .. },
    ) = (required, &actual)
    else {
      return actual;
    };
    if wanted.len() != have.len()
      || !have.iter().any(|p| matches!(p, Ty::Generic))
      || wanted
        .iter()
        .any(|p| Self::mentions_param(p) || matches!(p, Ty::Generic))
    {
      return actual;
    }
    // One that can't take them (`f(x) = x * 2` for a string) as its type says, which
    // doesn't fit.
    match self.result_through(scope, arg, wanted, module_map) {
      Some(ret) if !matches!(ret, Ty::Error) => Ty::Function {
        params: wanted.clone(),
        ret: Some(Box::new(ret)),
      },
      _ => actual,
    }
  }

  /// What a call of `callee` with arguments of types `arg_tys` gives, from each function
  /// it can be, checked with those arguments (as [`TyCheck::result_for`]): `None` unless
  /// the checker sees every function it can be.
  fn result_through(
    &mut self,
    scope: &Scope,
    callee: TypedDatabaseIdx,
    arg_tys: &[Ty],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let defs = self.function_defs_of(scope, callee, 0)?;
    let mut results = Vec::with_capacity(defs.len());
    for def in defs {
      results.push(self.result_for(scope, def, arg_tys, module_map)?);
    }
    if results.iter().any(|t| matches!(t, Ty::Error)) {
      return Some(Ty::Error);
    }
    Some(match results.len() {
      1 => results.pop().expect("one result"),
      _ => Ty::union(results),
    })
  }

  /// A reference to `item_name`, another module's item `typed_stmt` in `dep`, with the
  /// item's type. Calls through it are typed from that type (see `imported_refs`).
  fn import_ref(
    &mut self,
    dep: &TyCheck,
    typed_stmt: &TypedStmt,
    item_name: &str,
  ) -> TypedDatabaseIdx {
    let mut ty = dep.ty_db.expr(typed_stmt.value()).ty().clone();
    // A function's result with its declared type arguments, as at a call.
    if let (Ty::Function { ret: Some(ret), .. }, Some(declared)) =
      (&mut ty, dep.declared_open(typed_stmt.value()))
    {
      **ret = Self::with_declared_args(ret, declared);
    }
    let idx = self.ty_db.alloc(TypedExpr::VariableRef {
      var: item_name.to_string(),
      ty,
    });
    self.imported_refs.insert(idx);
    idx
  }

  /// `simd`'s type `own`, as the module itself calls it: by the name it has in what's being checked, a program that the
  /// module is linked into, or the module by itself.
  fn simd_type(&self, own: String) -> Ty {
    let linked = format!("simd/{own}");
    let name = match self.struct_names.contains(&linked) {
      true => linked,
      false => own,
    };
    Ty::Instance(name.into(), vec![], None)
  }

  /// What argument `i` of a call of `name`, one of `simd`'s functions, has to be, where its parameter can't say:
  /// `mask.choose(a, b)` takes two vectors of one type, whichever it is, and `load` and `store` of `u8`s take an array or
  /// bytes. (Every argument is in `args`, the vector or mask it's called on as well.)
  fn vector_param(&self, name: Option<&str>, args: &[TypedDatabaseIdx], i: usize) -> Option<Ty> {
    use crate::vectors::{mask_of, vector_item, vector_of, vector_type};
    use ast::num::NUM_TYS;
    // (A method is known by its own name alone, and what isn't one by its type's as well.)
    let (of, method) = name?.rsplit_once("::").unwrap_or(("", name?));
    if !matches!(method, "choose" | "load" | "store" | "lookup") {
      return None;
    }
    let given = |i: usize| args.get(i).map(|a| self.ty_db.expr(a).ty());
    if let (Some(count), "choose") = (given(0).as_ref().and_then(mask_of), method) {
      let first = given(1)?;
      let is_one = vector_of(&first).is_some_and(|(_, n)| n == count);
      return match i {
        1 if is_one || matches!(first, Ty::Generic | Ty::Error) => None,
        1 => {
          let named = NUM_TYS.iter().map(|t| vector_item((*t, count)));
          let there = named.filter(|n| self.struct_names.contains(n));
          let types: Vec<Ty> = there
            .map(|n| Ty::Instance(n.into(), vec![], None))
            .collect();
          Some(Ty::union(types))
        }
        2 if is_one => Some(first),
        _ => None,
      };
    }
    if method == "lookup" {
      let is_table = matches!(given(0).as_ref().and_then(vector_of), Some((_, 16)));
      let places = given(1)?;
      let fits = matches!(vector_of(&places), Some((NumTy::U8, _)));
      if i != 1 || !is_table || fits || matches!(places, Ty::Generic | Ty::Error) {
        return None;
      }
      let named = [16, 32, 64].map(|n| vector_item((NumTy::U8, n)));
      let types = named.map(|n| Ty::Instance(n.into(), vec![], None));
      return Some(Ty::union(types.to_vec()));
    }
    let (place, of) = match method {
      "load" => (0, vector_type(of)),
      _ => (1, given(0).as_ref().and_then(vector_of)),
    };
    if i != place || !matches!(of, Some((NumTy::U8, _))) {
      return None;
    }
    let array = Ty::array_of(Ty::num(NumTy::U8));
    match given(i)? {
      Ty::Array(_) => Some(array),
      Ty::Generic | Ty::Error | Ty::Bytes(_) => None,
      _ => Some(Ty::union(vec![array, Ty::Bytes(None)])),
    }
  }

  /// What's wrong with the places that `swizzle` is given, if `name` called with `args` is that: they have to be known, as
  /// many as the vector has numbers, and there. What isn't an array is reported as any argument that doesn't fit is.
  fn swizzle_misfit(
    &self,
    name: Option<&str>,
    args: &[TypedDatabaseIdx],
    span: TextRange,
  ) -> Option<Diagnostic> {
    let method = name?.rsplit("::").next()?;
    let (true, [v, places]) = (method == "swizzle", args) else {
      return None;
    };
    let (num, count) = crate::vectors::vector_of(&self.ty_db.expr(v).ty())?;
    let places = self.ty_db.expr(places).ty();
    let Ty::Array(places_ty) = &places else {
      return None;
    };
    let error = |message: String, label: String| {
      let d = Diagnostic::error("type::argument", message, span);
      Some(d.with_primary_label(label))
    };
    if let ArrayTy::Elements(given) = places_ty {
      if given.len() != count as usize {
        return error(
          format!("`swizzle` takes {count} places, not {}", given.len()),
          format!("this array's length is {}", given.len()),
        );
      }
      // (One that isn't an integer is any argument that doesn't fit.)
      if given
        .iter()
        .any(|p| !matches!(p, Ty::Number(n, v) if n.is_int() || matches!(v, Some(crate::typed_hir::Num::Int(_)))))
      {
        return None;
      }
    }
    let Some(known) = crate::vectors::known_places(&places) else {
      return error(
        "`swizzle` needs places that are known when the program is compiled".to_string(),
        "these are only known when it runs".to_string(),
      )
      .map(|d| match (num.bits(), count) {
        (8, 16) => d.with_help("`lookup` takes a vector of places"),
        _ => d.with_help("write them out: `[1, 0, ...]`"),
      });
    };
    let past = known.iter().find(|p| !(0..count.into()).contains(*p))?;
    error(
      format!(
        "`swizzle` has no place {past}: they go from 0 to {}",
        count - 1
      ),
      format!("one of these is {past}"),
    )
  }

  /// What `simd`'s leaf `op` gives, of the type `of` or of what it's given.
  fn vector_leaf_ty(&self, of: Option<(NumTy, u32)>, op: &str, given: &[Ty]) -> Ty {
    use crate::vectors::{mask_name, own_mask, own_type, vector_name};
    if let Some(of) = of {
      return self.simd_type(vector_name(of));
    }
    // (The module calls its types by their own names, when it's checked by itself.)
    let name = |i: usize| match given.get(i) {
      Some(Ty::Instance(name, ..)) => name.strip_prefix("simd/").unwrap_or(name).to_string(),
      _ => String::new(),
    };
    if own_mask(&name(0)).is_some() {
      return match op {
        "at" | "any" | "all" => Ty::Boolean(None),
        "count" => Ty::i32(),
        "choose" => given[1].clone(),
        _ => Ty::Generic,
      };
    }
    let Some((num, count)) = own_type(&name(0)) else {
      return Ty::Generic;
    };
    match op {
      "at" | "sum" | "min_lane" | "max_lane" => Ty::num(num),
      "to_array" => Ty::array_of(Ty::num(num)),
      "store" => match &given[1] {
        Ty::Array(_) => Ty::array_of(Ty::num(num)),
        Ty::Bytes(_) => Ty::Bytes(None),
        _ => Ty::Generic,
      },
      "less" | "at_most" | "same" => self.simd_type(mask_name(count)),
      "low" | "high" => self.simd_type(vector_name((num, count / 2))),
      "join" | "interleave" => self.simd_type(vector_name((num, count * 2))),
      "dot4" | "dot2" => {
        let sums = num.bits() * count / NumTy::I32.bits();
        self.simd_type(vector_name((NumTy::I32, sums)))
      }
      // As many as there are places.
      "lookup" => match own_type(&name(1)) {
        Some((_, count)) => self.simd_type(vector_name((num, count))),
        None => Ty::Generic,
      },
      _ => given[0].clone(),
    }
  }

  /// A call of `callee`, a reference to a function whose body isn't followed here: typed
  /// from its function type.
  fn call_by_signature(
    &mut self,
    callee: &TypedDatabaseIdx,
    var: &str,
    args: &[TypedDatabaseIdx],
    ast: &ast::expr::FunctionCall,
  ) -> TypedDatabaseIdx {
    let (ret, params) = match self.ty_db.expr(callee).ty() {
      Ty::Function { ret, params, .. } => (ret, params),
      // Whatever a loop goes over, say, which may be functions.
      Ty::Generic => return self.opaque_call(callee, args),
      Ty::Error => return self.ty_db.alloc(TypedExpr::Error),
      ty => {
        let name = crate::scope::called_name(var);
        self.diagnostics.push_labeled(
          "type::not_callable",
          format!("`{}` is not a function", name),
          ast.span(),
          format!("`{}` is {}", name, crate::english::a(ty.written())),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
    };
    if args.len() != params.len() {
      self.push_arity("this function", params.len(), args.len(), ast.span());
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let mut ret_ty = ret.map(|t| *t).unwrap_or(Ty::Void);
    if matches!(var, "__own" | "__own_exp") {
      ret_ty = own_float(&self.ty_db.expr(&args[0]).ty());
    }
    if let Some((of, op)) = crate::vectors::vector_leaf(var) {
      let given: Vec<Ty> = args.iter().map(|a| self.ty_db.expr(a).ty()).collect();
      ret_ty = self.vector_leaf_ty(of, op, &given);
    }
    // A flexible number given for a parameter of a number type is that type.
    let spans: Vec<TextRange> = ast.args().map(|a| a.span()).collect();
    let args: Vec<TypedDatabaseIdx> = args
      .iter()
      .zip(&params)
      .enumerate()
      .map(|(i, (arg, param))| {
        let span = spans.get(i).copied().unwrap_or_else(|| ast.span());
        self.convert_to(*arg, param, span)
      })
      .collect();
    let args = &args[..];
    // What was worked out now stays so, as its own type.
    if let ("__own", Ty::Number(to, _), Ty::Number(_, Some(y))) = (
      var,
      &ret_ty,
      args.last().map_or(Ty::Error, |y| self.ty_db.expr(y).ty()),
    ) {
      if *to != NumTy::Any {
        let ty = Ty::Number(*to, Some(y.cast(*to)));
        return self.ty_db.alloc(TypedExpr::Cast { expr: args[1], ty });
      }
    }
    // A number leaf given known numbers (`__sqrt(2)`) is worked out now: its result
    // stands in for the body, so the call is pure and has a value, like any other
    // calculation on known numbers.
    let known: Option<Vec<f64>> = args
      .iter()
      .map(|a| match self.ty_db.expr(a).ty() {
        Ty::Number(_, Some(n)) => Some(n.as_f64()),
        _ => None,
      })
      .collect();
    if let Some(val) = known.and_then(|ns| number_leaf(var, &ns)) {
      let val = crate::typed_hir::Num::Float(val);
      let ret_idx = self.ty_db.alloc(TypedExpr::Number {
        ty: crate::typed_hir::NumTy::F64,
        val: Some(val),
      });
      return self.ty_db.alloc(TypedExpr::FunctionCall {
        args: args.to_vec(),
        def: *callee,
        ret: ret_idx,
        ty: Ty::Number(crate::typed_hir::NumTy::F64, Some(val)),
      });
    }
    let ret_idx = self.ty_db.alloc(TypedExpr::VariableRef {
      var: var.to_string(),
      ty: ret_ty.clone(),
    });
    self.ty_db.alloc(TypedExpr::FunctionCall {
      args: args.to_vec(),
      def: *callee,
      ret: ret_idx,
      ty: ret_ty,
    })
  }

  /// A call to `callee` whose target the checker can't follow into: kept as a call (so code
  /// generators emit it with its arguments) with an unknown result.
  fn opaque_call(
    &mut self,
    callee: &TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
  ) -> TypedDatabaseIdx {
    let ret = self.ty_db.alloc(TypedExpr::Unresolved);
    self.ty_db.alloc(TypedExpr::FunctionCall {
      args: args.to_vec(),
      def: *callee,
      ret,
      ty: Ty::Generic,
    })
  }

  fn infer_function_call_impl(
    &mut self,
    scope: &mut Scope,
    lhs: &TypedDatabaseIdx,
    args: &Vec<TypedDatabaseIdx>,
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    // Need to try to travel through the callee expression to find a function definition
    // to invoke. A function definition can be returned from a variable reference, the
    // result of a function call, the end of a block, or just the function definition itself.
    let lhs_expr = match self.ty_db.expr(lhs) {
      // Nearly every call comes to one of these, whose types can be large, and are only
      // looked at (where they are) below: they're left out of the copy.
      TypedExpr::FunctionDef(def) => TypedExpr::FunctionDef(FunctionDef {
        name: def.name.clone(),
        params: def.params.clone(),
        body: def.body,
        body_hir: def.body_hir,
        closure_scope: def.closure_scope.clone(),
        ty: Ty::Generic,
      }),
      TypedExpr::VariableRef { var, ty: _ } => TypedExpr::VariableRef {
        var: var.clone(),
        ty: Ty::Generic,
      },
      other => other.clone(),
    };
    match lhs_expr {
      // A parameter annotated with a function type (`h: f(string): Res`): the call is
      // checked against that type, and gives its declared result.
      TypedExpr::FunctionParameter {
        name,
        ty: Ty::Function {
          params,
          ret: Some(ret),
        },
      } if self.annotated_params.contains(lhs) => {
        if args.len() != params.len() {
          self.push_arity(&format!("`{}`", name), params.len(), args.len(), ast.span());
          return self.ty_db.alloc(TypedExpr::Error);
        }
        if !self.check_positional_args(scope, &name, &params, args, ast, module_map) {
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let call = self.opaque_call(lhs, args);
        if let TypedExpr::FunctionCall { ty, .. } = self.ty_db.expr_mut(&call) {
          *ty = *ret;
        }
        call
      }
      // One declared to be plain data can't be a function, whatever it's given. (Said here, as
      // a call that gives one like it is checked with the parameter itself.)
      TypedExpr::FunctionParameter { name, ty }
        if self.annotated_params.contains(lhs)
          && repeats::is_plain(&ty, true)
          && !matches!(ty, Ty::Trait(_)) =>
      {
        self.diagnostics.push(
          Diagnostic::error(
            "type::not_callable",
            format!("`{}` is not a function", name),
            ast.span(),
          )
          .with_primary_label(format!(
            "`{}` is {}",
            name,
            crate::english::a(ty.written())
          )),
        );
        self.ty_db.alloc(TypedExpr::Error)
      }
      // Calling a function value the checker can't see into (an unannotated parameter):
      // keep the call, with a result that isn't known yet.
      TypedExpr::FunctionParameter { name: _, ty: _ } => self.opaque_call(lhs, args),
      TypedExpr::StructConstructor { name } => {
        self.diagnostics.push(
          Diagnostic::error(
            "type::not_callable",
            format!("`{}` is a struct, not a function", name),
            ast.span(),
          )
          .with_primary_label("called like a function".to_string())
          .with_help(match self.positional.contains_key(name.as_str()) {
            // (By its own name, it's built.)
            true => format!("call `{}` by its own name", name),
            false => format!(
              "build {} with `{} {{ ... }}`",
              crate::english::a(name),
              name
            ),
          }),
        );
        self.ty_db.alloc(TypedExpr::Error)
      }
      TypedExpr::VariableRef { var, .. } if self.imported_refs.contains(lhs) => {
        self.call_by_signature(lhs, &var, args, ast)
      }
      TypedExpr::VariableRef { var, .. } => {
        // A recursive call from inside the function being inferred, or a call to one
        // defined further down: keep it a call so code generators still emit it with its
        // arguments. A recursive call's type isn't known yet; a later function's is
        // worked out by checking it ahead.
        let unfinished = match self.refers.get(lhs) {
          Some(Refers::Later(function)) => scope.unfinished(function),
          _ => None,
        };
        if let Some(Unfinished { function, block }) = unfinished {
          let ty = match block {
            Some(depth) => self.beside_checking(|checker| {
              checker.call_ahead(scope, &function, depth, args, ast, module_map)
            }),
            // Its own body (or one it calls) calling it: what it declares, if it does, or
            // the guess its body is being checked with (see `infer_function`). A check that
            // took a guess can't stand for another call.
            None => {
              self.repeats.note_one_off();
              self.note_call_inside(&function, args, module_map);
              function.called_inside().unwrap_or_else(|| {
                self.unguessed_calls += 1;
                Ty::Generic
              })
            }
          };
          if !self.tells_all(&ty) {
            self.note_unsure();
          }
          let ret_idx = self.ty_db.alloc(TypedExpr::VariableRef {
            var: var.clone(),
            ty: Ty::Generic,
          });
          let call = self.ty_db.alloc(TypedExpr::FunctionCall {
            args: args.clone(),
            def: *lhs,
            ret: ret_idx,
            ty,
          });
          if let Some(declared) = block.and_then(|depth| self.returns_ahead(&function, depth)) {
            self.held_as(call, &declared);
          }
          return call;
        }
        match self.referent_of(scope, *lhs) {
          // A reference that is its own definition (an imported item bound by `use`).
          Some(def) if def == *lhs => self.call_by_signature(lhs, &var, args, ast),
          // The variable holds a function chosen at runtime (an if/else of functions, say):
          // call it through the variable rather than following (and re-running) its
          // definition.
          Some(def) if Self::is_runtime_function_value(self.ty_db.expr(&def)) => {
            let value = self.ty_db.expr(&def).clone();
            self.runtime_function_call(scope, lhs, def, &value, args, ast, module_map)
          }
          Some(def) => {
            let call = self.infer_function_call_impl(scope, &def, args, ast, module_map);
            // A named function is called directly; a computed function value through the
            // variable holding it (see `calls_through_variables`).
            let named = matches!(
              self.ty_db.expr(&def),
              TypedExpr::FunctionDef(FunctionDef { name: Some(_), .. })
            );
            if !named && matches!(self.ty_db.expr(&call), TypedExpr::FunctionCall { .. }) {
              self.calls_through_variables.insert(call, *lhs);
            }
            call
          }
          None => {
            let mut d = Diagnostic::error(
              "type::undefined",
              format!("cannot find `{}` in this scope", var),
              ast.span(),
            )
            .with_primary_label("not found in this scope".to_string());
            if let Some(help) = self.stdlib_use_help(&var) {
              d = d.with_help(help);
            }
            self.diagnostics.push(d);
            self.ty_db.alloc(TypedExpr::Error)
          }
        }
      }
      // (One that goes by the types its function is written with gives no function: see `written.rs`.)
      TypedExpr::FunctionCall {
        args: these_args,
        def,
        ret,
        ty: _,
      } if !self.is_by_types(&def, &ret) => {
        if let TypedExpr::FunctionDef(func) = self.ty_db.expr(&def) {
          // Calling the result of a call (`f(a)(b)`). With an argument that isn't known yet,
          // the inner function can't be followed, so keep it as a call.
          if these_args
            .iter()
            .any(|arg| self.ty_db.expr(arg).ty() == Ty::Generic)
          {
            return self.opaque_call(lhs, args);
          }
          scope.push_frame();
          let mut params = FxIndexMap::default();
          for ((param, _), arg) in func.params.iter().zip(these_args.iter()) {
            params.insert(param.clone(), *arg);
          }
          scope.define_args(&params);
          let result = self.infer_function_call_impl(scope, &ret, args, ast, module_map);
          scope.pop_frame();
          result
        } else {
          // The outer call's target isn't a definition the checker followed (a parameter,
          // say), so neither is its result.
          self.opaque_call(lhs, args)
        }
      }
      TypedExpr::FunctionDef(FunctionDef {
        name,
        params,
        body: _,
        body_hir,
        ty: _,
        closure_scope,
      }) => {
        if args.len() != params.len() {
          let what = match &name {
            Some(n) => format!("`{}`", written_name(n)),
            None => "this function".to_string(),
          };
          self.push_arity(&what, params.len(), args.len(), ast.span());
          // Here it's a value (`let g = foo`, or an argument): its defaults aren't used.
          if self.param_defaults.contains_key(lhs) {
            if let Some(d) = self.diagnostics.bundle.items.last_mut() {
              d.help.push(format!(
                "{}'s defaults are only for calls of it by its own name: here it's a value, which is given all its arguments",
                what
              ));
            }
          }
          return self.ty_db.alloc(TypedExpr::Error);
        }

        // (For the check of this body, and of its version: see `held.rs`.)
        let given = self.take_given(args);
        // A method call (`obj.m(x)`) dispatched to a trait impl passes the receiver as the
        // first argument, which isn't among the call's written arguments: line the rest up
        // with what was written.
        let receivers = args.len().saturating_sub(ast.args().count());
        // A flexible number given to a parameter written with a number type (`2` for
        // `x: f64`) is that type, in the body and in the call.
        let arg_spans: Vec<TextRange> = ast.args().map(|a| a.span()).collect();
        let converted: Vec<TypedDatabaseIdx> = params
          .values()
          .zip(args.iter())
          .enumerate()
          .map(|(i, (param, arg))| {
            let required = match self.vector_param(name.as_deref(), args, i) {
              Some(required) => required,
              None if self.annotated_params.contains(param) => self.ty_db.expr(param).ty(),
              None => return *arg,
            };
            let span = i
              .checked_sub(receivers)
              .and_then(|i| arg_spans.get(i).copied())
              .unwrap_or_else(|| ast.span());
            self.convert_to(*arg, &required, span)
          })
          .collect();
        let args = &converted;
        // An argument that doesn't fit its parameter is reported here; checking the body
        // with it would only report the same mistake again from inside.
        let mut misfit = false;
        // The parameters given something whose type is still being learned.
        let mut learned: Vec<TypedDatabaseIdx> = Vec::new();
        for (place, (((param_name, formal_param_idx), arg_idx), arg_ast)) in params
          .iter()
          .zip(args.iter())
          .skip(receivers)
          .zip(ast.args())
          .enumerate()
        {
          // `f32x4::of([1, 2, 3])` stops the program whenever it's come to.
          let of = name.as_deref().and_then(|n| n.strip_suffix("::of"));
          if let (Some((_, count)), Ty::Array(ArrayTy::Elements(given))) = (
            of.and_then(crate::vectors::vector_type),
            self.ty_db.expr(arg_idx).ty(),
          ) {
            if given.len() != count as usize {
              misfit = true;
              let own = of.map(hir::own_name).unwrap_or_default();
              self.diagnostics.push(
                Diagnostic::error(
                  "type::argument",
                  format!("`{own}::of` takes {count} numbers, not {}", given.len()),
                  arg_ast.span(),
                )
                .with_primary_label(format!("this array's length is {}", given.len())),
              );
              continue;
            }
          }
          if let Some(d) = self.swizzle_misfit(name.as_deref(), args, arg_ast.span()) {
            misfit = true;
            self.diagnostics.push(d);
            continue;
          }
          let required = self
            .vector_param(name.as_deref(), args, receivers + place)
            .unwrap_or_else(|| self.ty_db.expr(formal_param_idx).ty());
          // A trait-typed parameter takes values whose type implements the trait.
          if Self::mentions_trait(&required) {
            let actual = self.ty_db.expr(arg_idx).ty();
            if !self.fits(&actual, &required) && !matches!(actual, Ty::Error) {
              misfit = true;
              let mut d = Diagnostic::error(
                "type::trait_bound",
                format!(
                  "`{}` doesn't implement `{}`",
                  actual.written(),
                  required.written()
                ),
                arg_ast.span(),
              )
              .with_primary_label(format!(
                "expected a value implementing `{}`, found `{}`",
                required.written(),
                actual.written()
              ));
              if let Ty::Trait(t) = &required {
                if matches!(
                  actual,
                  Ty::Number(..) | Ty::String(_) | Ty::Boolean(_) | Ty::Instance(..)
                ) {
                  d = d.with_help(format!(
                    "add `impl {} for {} {{ ... }}`, or pass a value whose type has one",
                    t,
                    actual.written()
                  ));
                }
              }
              self.diagnostics.push(d);
            }
            continue;
          }
          // A struct instance meets a shape (or learned duck type) through its fields, but
          // a struct-typed parameter by name.
          let actual = if matches!(required, Ty::Object(_)) {
            self.structural_view_as(&self.ty_db.expr(arg_idx).ty(), &required, module_map)
          } else {
            self.ty_db.expr(arg_idx).ty()
          };
          let actual = self.function_for(scope, *arg_idx, actual, &required, module_map);
          // Most arguments fit: how messages name things is only worked out for the rest.
          let has_trait = Self::mentions_trait_anywhere(&required);
          if Ty::assignable_from(&actual, &required) && !has_trait {
            // (What's given a function itself is followed below, or has looked into it.)
            let is_function = matches!(required, Ty::Function { .. });
            if !is_function && !self.stored_functions_do(scope, *arg_idx, &required, module_map) {
              misfit = true;
              self.diagnostics.push(
                Diagnostic::error(
                  "type::argument",
                  format!(
                    "a function in this doesn't fit the `{}` parameter",
                    param_name
                  ),
                  arg_ast.span(),
                )
                .with_primary_label(format!("expected `{}`", required.written())),
              );
            }
            continue;
          }
          // A parameter whose type is still being learned (`self` in an impl's method, after
          // `self.year`) has only the shape its uses so far gave it: what it really is is
          // checked at each call, against this parameter too.
          if matches!(actual, Ty::Object(_)) && self.is_learned_object(scope, arg_idx) {
            learned.push(*formal_param_idx);
            continue;
          }
          let object_label = Self::argument_object_label(&arg_ast);
          // The function by its name, or the name it's called by (`let moo = f(a) ...`).
          let called = match ast.func() {
            Some(AstExpr::VariableRef(v)) => Some(crate::scope::called_name(&v.name())),
            _ => None,
          };
          // (`Row::decode`'s is one the compiler made up.)
          let written = Self::function_call_callee_display_name(ast);
          let name = name.as_deref().map(crate::scope::called_name);
          let name = name
            .filter(|n| !n.contains(crate::scope::HIDDEN) && !n.ends_with('/'))
            .or(written);
          let param = match name.or(called) {
            Some(n) => format!("`{}`'s `{}` parameter", n, param_name),
            None => format!("this function's `{}` parameter", param_name),
          };
          // A number, string or boolean is told as what it is, not as the object of its trait
          // methods it meets a shape as.
          let own = self.ty_db.expr(arg_idx).ty();
          let shown = if matches!(own, Ty::Number(..) | Ty::String(_) | Ty::Boolean(_)) {
            &own
          } else {
            &actual
          };
          if let Some((title, label)) =
            Ty::parameter_argument_constraint_message(shown, &required, &object_label, Some(&param))
          {
            misfit = true;
            let mut d =
              Diagnostic::error("type::argument", title, arg_ast.span()).with_primary_label(label);
            // `sha256("abc")`: text where bytes are wanted.
            if matches!(actual, Ty::String(_)) && matches!(required, Ty::Bytes(_)) {
              d = d.with_help("`.to_bytes()` gives a string's UTF-8 bytes".to_string());
            }
            // A function whose parameter's type was learned from its uses, where one of a
            // struct is wanted (`group(f(g) { g.start(...) })`): say how to write it.
            if let Some(help) = self.annotate_parameter_help(arg_idx, &actual, &required) {
              d = d.with_help(help);
            }
            self.diagnostics.push(d);
          } else if has_trait {
            // It fits but for a trait inside the parameter's type (a function's error
            // type that must implement `Error`, say): checked against the impls.
            let actual = self.ty_db.expr(arg_idx).ty();
            if let Some((lacking, trait_name)) = self.trait_misfit(&actual, &required) {
              misfit = true;
              let who = if object_label == "anonymous" {
                "this argument".to_string()
              } else {
                format!("`{}`", object_label.trim_start_matches("struct literal "))
              };
              self.diagnostics.push(
                Diagnostic::error(
                  "type::trait_bound",
                  format!("{} doesn't fit {}", who, param),
                  arg_ast.span(),
                )
                .with_primary_label(format!(
                  "`{}` doesn't implement `{}`, which the parameter's type needs here",
                  lacking.written(),
                  trait_name
                ))
                .with_help(format!(
                  "use a type that implements `{}`, or add `impl {} for ...` to the type",
                  trait_name, trait_name
                )),
              );
            }
          }
        }
        if misfit {
          return self.ty_db.alloc(TypedExpr::Error);
        }
        // A generic function's type parameters must each stand for one type.
        let formals: Vec<TypedDatabaseIdx> = params.values().skip(receivers).copied().collect();
        let mut written_args: Vec<TypedDatabaseIdx> =
          args.iter().skip(receivers).copied().collect();
        self.literals_as_type_params(&formals, &mut written_args, ast);
        let args: Vec<TypedDatabaseIdx> = args
          .iter()
          .take(receivers)
          .copied()
          .chain(written_args.iter().copied())
          .collect();
        let args = args.as_slice();
        if !self.type_params_agree(&formals, &written_args, ast) {
          return self.ty_db.alloc(TypedExpr::Error);
        }

        // Re-inferring the body for each call inlines it. For a recursive function that only
        // terminates when its arguments are known values (`fact(5)`); with an unknown
        // argument the base case can never be decided and inlining would never stop. So
        // when this function is already being inlined further up, and either an argument is
        // unknown or the recursion is already deep, emit a call whose result is unknown. So too
        // where it may not be called at all (`if input.more { go(xs, n + 1) } else { n }`): nothing
        // says when it stops, and what it gives isn't known, as the other branch may be what counts. The
        // same goes for any call once this statement has inlined its budget of bodies.
        let depth = self.inlining.iter().filter(|idx| **idx == *lhs).count();
        let all_args_known = args.iter().all(|a| self.ty_db.expr(a).ty_ref().has_value());
        let over_budget = self.inlined_bodies >= MAX_INLINED_BODIES;
        self.note_followed(*lhs, !all_args_known, depth);
        let is_settled = all_args_known && !self.is_undecided_in(*lhs);
        if over_budget || (depth > 0 && (!is_settled || depth >= MAX_CONSTANT_INLINE_DEPTH)) {
          let ret_idx = self.ty_db.alloc(TypedExpr::Unresolved);
          let ty = self
            .declared_for(lhs, &formals, &written_args)
            .or_else(|| self.declared_call_ty(lhs))
            .or_else(|| self.recursive_results.get(lhs).cloned())
            .unwrap_or(Ty::Generic);
          let again = matches!(ty, Ty::Generic) && self.is_given_the_same(lhs, args);
          let unknown = matches!(ty, Ty::Generic);
          let call = self.ty_db.alloc(TypedExpr::FunctionCall {
            args: args.to_vec(),
            def: *lhs,
            ret: ret_idx,
            ty,
          });
          if over_budget {
            // Its body is still checked for what its arguments are, though not for their
            // values. That's done once for all calls with those types, so it isn't long.
            self.held.given = given;
            self.version_past_budget(scope, call, *lhs, args, unknown, module_map);
            self.held.given.clear();
          } else {
            self.held.given = given;
            self.number_version(scope, call, *lhs, args, module_map);
            self.held.given.clear();
          }
          if again {
            self.same_again.insert(call);
          }
          return call;
        }

        // An annotated parameter given an argument of unknown type, or an array of
        // unknown elements (a fold's that started from `[]`), keeps its written type in
        // the body, rather than becoming unknown. So does one given something that's only known
        // by the fields read of it so far.
        let bindings: FxIndexMap<String, TypedDatabaseIdx> = params
          .iter()
          .zip(args.iter().cloned())
          .enumerate()
          .map(|(at, ((name, param), arg))| {
            // Its type says it all, so the body is the same for all such calls.
            if self.is_only_its_type(scope, *param, arg, given.iter().any(|(i, _)| *i == at)) {
              return (name.clone(), *param);
            }
            let unknown = match &*self.ty_db.expr(&arg).ty_ref() {
              Ty::Generic => true,
              Ty::Array(ArrayTy::Of(elem)) => matches!(**elem, Ty::Generic),
              _ => learned.contains(param),
            };
            if unknown && self.annotated_params.contains(param) {
              (name.clone(), *param)
            } else {
              (name.clone(), arg)
            }
          })
          .collect();

        // A call from the program's own code into a module's: what goes wrong in there is
        // reported at this call.
        // A call within a module's code is on the way there.
        let entry_call = self.entry_call;
        let module_calls = self.module_calls.clone();
        match &self.origin {
          None if self.hir_db.module_of(body_hir).is_some() => self.entry_call = Some(ast.span()),
          // (Out of a module whose mistakes are looked for, as out of the program's.)
          Some(module) if self.owner.as_ref() == Some(module) => {
            let other = self.hir_db.module_of(body_hir).filter(|m| *m != &**module);
            if other.is_some() {
              self.entry_call = Some(ast.span());
            }
          }
          Some(module) => self.module_calls = module_calls.then(Rc::clone(module), ast.span()),
          None => {}
        }
        // Into the prelude, from outside it: what goes wrong in there is this call's. (And out
        // of it again, into a function it was given.)
        let prelude_call = self.diagnostics.prelude_call;
        self.diagnostics.prelude_call = self
          .hir_db
          .is_from_prelude(body_hir)
          .then(|| prelude_call.unwrap_or(ast.span()));
        self.held.given = given.clone();
        let (mut body, mut checked_body_ty) = self.check_called_body(
          scope,
          *lhs,
          &closure_scope,
          &bindings,
          &body_hir,
          module_map,
        );
        self.diagnostics.prelude_call = prelude_call;
        self.module_calls = module_calls;
        self.entry_call = entry_call;
        self.check_in(self.origin.clone());
        // A declared number result: a flexible number the body gives is that type.
        if let Some(declared) = self.declared_open(lhs).cloned() {
          let converted = self.convert_to(body, &declared, ast.span());
          if converted != body {
            body = converted;
            checked_body_ty = self.ty_db.expr(&body).ty();
          }
        }
        // Its declared result's type arguments, in what this call gives.
        let body_ty = match self.declared_open(lhs) {
          Some(declared) => Self::with_declared_args(&checked_body_ty, declared),
          None => checked_body_ty,
        };
        let callee_name = match self.ty_db.expr(lhs) {
          TypedExpr::FunctionDef(FunctionDef { name, .. }) => {
            name.as_deref().map(|n| written_name(n).to_string())
          }
          _ => None,
        };
        if !self.result_fits(
          lhs,
          callee_name.as_deref(),
          &formals,
          &written_args,
          &body_ty,
          ast.span(),
          module_map,
        ) {
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let body_ty = self.task_as_declared(lhs, &formals, &written_args, body_ty);
        let body_ty = self.told_by_arguments(lhs, &formals, &written_args, body_ty);
        // Whether it's async is the definition's to say: this call's version of the body
        // also holds its arguments, which may await (`show(read(p).await)`).
        let is_async = match self.ty_db.expr(lhs) {
          TypedExpr::FunctionDef(FunctionDef { body: def_body, .. }) => {
            self.ty_db.contains_await(def_body)
          }
          _ => self.ty_db.contains_await(&body),
        };
        let expr = TypedExpr::FunctionCall {
          args: args.to_vec(),
          ty: if is_async {
            Ty::Task(Box::new(body_ty))
          } else {
            body_ty
          },
          ret: body,
          def: *lhs,
        };
        let call = self.ty_db.alloc(expr);
        // The body checked for known values doesn't always say what calling itself gives
        // (`from(xs, 0)` calls `from(xs, i + 1)`). Checked for any of their type, it may.
        let unknown = match self.ty_db.expr(&call).ty_ref().as_ref() {
          Ty::Task(value) => is_async && matches!(**value, Ty::Generic),
          ty => matches!(ty, Ty::Generic),
        };
        if unknown || self.in_output() {
          self.held.given = given;
          self.number_version(scope, call, *lhs, args, module_map);
          self.held.given.clear();
          if self.inlining.is_empty() {
            self.report_endless(ast);
          }
        }
        if unknown {
          self.gives_as_its_version(call);
        }
        call
      }
      TypedExpr::Unresolved => self.opaque_call(lhs, args),
      TypedExpr::ObjectFieldAccess {
        object,
        field,
        ty: access_ty,
      } => {
        // Reading the method already failed, and was reported.
        if matches!(access_ty, Ty::Error) {
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let target = self.resolve_method(scope, object, &field, args.len(), module_map);
        self.call_method(scope, lhs, object, &field, target, args, ast, module_map)
      }
      TypedExpr::Block { stmts, ty: _ } => {
        match stmts.last().map(|s| self.ty_db.expr(s.value()).ty()) {
          Some(Ty::Function { .. }) => self.infer_function_call_impl(
            scope,
            stmts.last().unwrap().value(),
            args,
            ast,
            module_map,
          ),
          other => {
            let label = match other {
              Some(t) => format!("the block's value is {}", crate::english::a(t.written())),
              None => "the block has no value".to_string(),
            };
            self.diagnostics.push_labeled(
              "type::not_callable",
              "this block doesn't give a function".to_string(),
              ast.span(),
              label,
            );
            self.ty_db.alloc(TypedExpr::Error)
          }
        }
      }
      expr if Self::is_runtime_function_value(&expr) => {
        self.runtime_function_call(scope, lhs, *lhs, &expr, args, ast, module_map)
      }
      // Callee inferred to Error (e.g. undefined identifier): message names the callee from AST.
      TypedExpr::Error => {
        // The prelude's use of a built-in function, checked without knowing of any (the
        // built-ins it calls are its own, and the externals a program is checked with have
        // them).
        if let Some(name) = Self::function_call_callee_display_name(ast)
          .filter(|n| self.prelude_code && n.starts_with("__"))
        {
          // Called by its name, as the externals are.
          let callee = self.ty_db.alloc(TypedExpr::VariableRef {
            var: name,
            ty: Ty::Generic,
          });
          return self.opaque_call(&callee, args);
        }
        // A name that isn't defined; anything else in error was reported already.
        if let Some(name) =
          Self::function_call_callee_display_name(ast).filter(|name| scope.is_too_early(name))
        {
          self.push_used_before_definition(&name, ast.span());
          return self.ty_db.alloc(TypedExpr::Error);
        }
        if let Some(name) =
          Self::function_call_callee_display_name(ast).filter(|name| scope.def(name).is_none())
        {
          let mut d = Diagnostic::error(
            "type::undefined",
            format!("cannot find function `{}` in this scope", name),
            ast.span(),
          )
          .with_primary_label("not found in this scope".to_string());
          let base = Self::basename_for_module_lookup(&name);
          if let Some(suggested) = Self::suggest_module_path_for_function(module_map, base) {
            d = d.with_help(format!("did you mean `{}`?", suggested));
          } else if let Some(help) = self.stdlib_use_help(&name) {
            d = d.with_help(help);
          } else if let Some(help) = self.type_functions_help(&name) {
            d = d.with_help(help);
          }
          self.diagnostics.push(d);
        }
        self.ty_db.alloc(TypedExpr::Error)
      }
      other => {
        let found = other.ty();
        let (title, label) = match Self::function_call_callee_display_name(ast) {
          Some(name) => (
            format!("`{}` is not a function", name),
            format!("`{}` is {}", name, crate::english::a(found.written())),
          ),
          None => (
            "this is not a function".to_string(),
            format!("this is {}", crate::english::a(found.written())),
          ),
        };
        self
          .diagnostics
          .push_labeled("type::not_callable", title, ast.span(), label);
        self.ty_db.alloc(TypedExpr::Error)
      }
    }
  }
}

/// What the `math` module's number leaf `name` gives for `args`, when its result is the
/// same on every platform, so a call worked out when compiling gives what it would when
/// run: `__sqrt` and `__fma` are correctly rounded everywhere (IEEE 754 requires it), and rounding
/// and `__abs` are exact. `__exp`, `__ln` and the rest are each platform's own, and can
/// differ in the last digit: they're left for when the program runs.
fn number_leaf(name: &str, args: &[f64]) -> Option<f64> {
  match (name, args) {
    ("__sqrt", [x]) => Some(x.sqrt()),
    ("__floor", [x]) => Some(x.floor()),
    ("__ceil", [x]) => Some(x.ceil()),
    ("__trunc", [x]) => Some(x.trunc()),
    // Only given numbers that aren't negative, where halves up and halves away from zero
    // are the same.
    ("__round", [x]) => Some(x.round()),
    ("__abs", [x]) => Some(x.abs()),
    ("__round_even", [x]) => Some(x.round_ties_even()),
    ("__fma", [x, by, plus]) => Some(x.mul_add(*by, *plus)),
    _ => None,
  }
}

/// What `math`'s `__own(x, y)` gives, for an `x` of this type: a float of the same, an `f64` for an
/// integer, or any number where it may be any.
fn own_float(x: &Ty) -> Ty {
  let Ty::Number(ty, _) = x else {
    return Ty::num(NumTy::Any);
  };
  Ty::num(match crate::typed_hir::settled(*ty) {
    own @ (NumTy::Any | NumTy::F32 | NumTy::F16 | NumTy::BF16) => own,
    _ => NumTy::F64,
  })
}

/// The memory operation a prelude function of this name is, if it's one (`__c_read`).
fn c_memory_op(name: Option<&str>) -> Option<CMemoryOp> {
  match name? {
    "__c_read" => Some(CMemoryOp::Read),
    "__c_write" => Some(CMemoryOp::Write),
    "__c_offset" => Some(CMemoryOp::Offset),
    "__c_size" => Some(CMemoryOp::Size),
    "__c_buffer" => Some(CMemoryOp::Buffer),
    "__c_start" => Some(CMemoryOp::Start),
    _ => None,
  }
}

/// What a top-level definition of `name` goes by, after `earlier` others of it.
fn shadow_name(name: &str, earlier: usize) -> String {
  format!("{}__ds_shadow{}", name, earlier)
}
