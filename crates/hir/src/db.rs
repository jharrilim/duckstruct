use crate::ty::{StructField, TypeExpr};
use crate::{
  expr::{
    BinaryOp, BreakProblem, CType, CaseStep, Expr, ForeignMode, ForeignParam, Guard, GuardProblem,
    PatternProblem, PatternStep, Piece, UnaryOp,
  },
  pat::Pat,
  stmt::{ImplMethod, Stmt, TraitMethodSig},
  DatabaseIdx,
};
use data_structures::arena::{Arena, Idx};
use data_structures::FxIndexMap;
use rowan::TextSize;
use syntax::{SyntaxKind, TextRange};

/// A top-level statement of a program, or of a module linked into it.
#[derive(Debug, Clone)]
pub struct TopLevel {
  /// The name it defines (`""` for an expression, and for an `impl`).
  pub name: String,
  pub stmt: Stmt,
  /// Where in a linked module's file it's written, if it is in one.
  pub(crate) written: Option<Written>,
}

/// A statement of a linked module's file.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Written {
  /// Which of [`Database::linked`] the module is.
  pub module: usize,
  /// Which of the file's statements it is, its `use`s not counted. (`None` for the `let` of a
  /// regex literal, which goes before them all.)
  pub at: Option<usize>,
}

#[derive(Debug, Default)]
pub struct Database {
  pub(crate) exprs: Arena<Expr>,
  /// Top-level statements in source order, keyed by name (`""` for expression statements).
  pub(crate) stmts: Vec<TopLevel>,
  /// Index into `stmts` of each named definition, and of the last expression under `""`.
  pub(crate) defs: FxIndexMap<String, usize>,
  /// Use statements (path segments, optional alias). Processed by tycheck with module map.
  pub uses: Vec<(Vec<String>, Option<String>)>,
  /// Spans of variable and path reference expressions for IDE hover (HIR use sites).
  pub(crate) ref_expr_hir_idx_by_span: FxIndexMap<TextRange, DatabaseIdx>,
  /// Where the name bound to a value is written, by the value: a `let`'s, or a pattern's;
  /// and for a `match` case that names the whole value, by the case's body.
  name_spans: data_structures::FxHashMap<DatabaseIdx, TextRange>,
  /// Numbers the hidden variables destructuring `let`s are lowered through.
  destructure_count: usize,
  /// The prelude's definitions in this program (`lower_prelude`).
  prelude_names: data_structures::FxHashSet<String>,
  /// What the program's own items of the prelude's names do to the prelude's.
  pub(crate) redefined: crate::prelude::Redefined,
  /// The same, of each linked module, by its name.
  pub(crate) redefined_in: data_structures::FxHashMap<String, crate::prelude::Redefined>,
  /// Values written `let _ = value`: kept as expression statements, ignored on purpose.
  pub discarded: data_structures::FxHashSet<Idx<Expr>>,
  /// Where the expression being lowered is: in which loops' bodies or heads, and which
  /// functions. A `break`'s problem, if any, is decided from it.
  break_context: Vec<BreakContext>,
  /// Set while lowering a function whose body is a block, until that block takes it: a
  /// guard can be in that block's statements.
  function_body_next: bool,
  /// The modules linked into this program (`crate::link`), each with the run of
  /// expressions lowered from it, in the order they were linked.
  pub(crate) linked: Vec<(String, std::ops::Range<u32>)>,
  /// The functions and methods of the linked modules' types that weren't lowered.
  pub left_out: Vec<crate::link::LeftOut>,
  /// The linked modules' statements that aren't here, as nothing the program runs reaches them.
  pub(crate) unreached: crate::link::Unreached,
  /// Those kept whether or not anything reaches them (see `link_unreached`).
  pub(crate) kept: crate::link::Unreached,
  /// The linked modules that something was found wrong with (see [`Database::suspects`]).
  pub(crate) suspects: data_structures::FxHashSet<String>,
  /// For each linked module, the names in its code that are neither its own nor imported.
  pub(crate) unresolved: data_structures::FxHashMap<String, crate::link::Unresolved>,
  /// The blocks that define types, each named as a module would be: `__block1`, or
  /// `lib/shapes/__block1` in a module. Its types are called by that name too (`__block1/Point`),
  /// so that those of two functions aren't mixed up.
  pub(crate) blocks: Vec<String>,
  /// Where the prelude's expressions start: it's lowered after everything else.
  prelude_start: Option<u32>,
  /// The prelude's text as it was lowered (the prelude and the parts of the modules the
  /// program uses), which its expressions' spans are in.
  prelude_source: String,
  /// For each linked module (and `None`, the program), the linked items its `use`s
  /// import, by their qualified names.
  pub(crate) imported:
    data_structures::FxHashMap<Option<String>, data_structures::FxHashSet<String>>,
  /// Expressions whose problem linking reported (`Shape::decode` for a type JSON can't
  /// give), which the checker says nothing more about.
  pub(crate) reported: data_structures::FxHashSet<DatabaseIdx>,
  /// For each function being lowered, innermost last: whether its body has a `?` of its
  /// own (not one in a function inside it).
  tries_in: Vec<bool>,
  /// The bodies of functions written with a `?`, each with whether the function says it
  /// gives an `Option` (else it gives a `Result`).
  try_bodies: data_structures::FxHashMap<DatabaseIdx, bool>,
  /// The bodies of the functions that are tests' bodies (`test "name" { ... }`), when
  /// tests are run.
  test_bodies: data_structures::FxHashSet<DatabaseIdx>,
  /// Where a `use` is written inside a block: it can only be at a file's top level, so
  /// it's left out, and the checker reports it.
  misplaced_uses: Vec<TextRange>,
  /// What's wrong with `extern` blocks (docs/design/ffi.md), for the checker to report.
  pub(crate) foreign_problems: Vec<ForeignProblem>,
  /// The types defined twice in one place (see [`Database::twice_defined`]).
  twice_defined: Vec<TwiceDefined>,
  /// The functions C calls by their names (`export f`), in the order they're written.
  exports: Vec<ExportSig>,
  /// The types C holds as handles (`export type`), read before the file's statements.
  export_types: Vec<ExportTypeSig>,
  /// Where the file being lowered's own `exports` and `export_types` start: what's named
  /// twice in one file is reported here, and across files where they're linked.
  exports_from: usize,
  export_types_from: usize,
  /// The file's `export f`s, lowered once what its names mean in the linked program is
  /// known (`lower_pending_exports`).
  pending_exports: Vec<(ast::stmt::FunctionDef, String, DatabaseIdx, TextRange)>,
  /// What the file's names mean in the linked program (`Store` is `lib/db/Store`), and its
  /// module, while its exports are lowered.
  export_names: data_structures::FxHashMap<String, String>,
  export_module: Option<String>,
  /// The `type`s of the `extern` blocks of the file being lowered.
  foreign_types: data_structures::FxHashSet<String>,
  /// The same for their `struct`s, which C lays out.
  foreign_structs: data_structures::FxHashSet<String>,
  /// The same for their C function pointers' types (`type Name = f(...)`).
  foreign_pointers: data_structures::FxHashSet<String>,
  /// The signatures of the C function pointers (`extern f(...)`) the `extern` blocks take,
  /// numbered by `CType::Callback`.
  callbacks: Vec<crate::expr::CallbackSig>,
  /// It has an `extern` block: the prelude's part for them (`Ptr`) is added.
  pub(crate) has_extern: bool,
  /// Whether it has an `extern "js"` block, whose promises can fail as the browser's do.
  pub(crate) has_extern_js: bool,
  /// The prelude is being lowered: its `extern` block may use the runtime's functions.
  lowering_prelude: bool,
  /// The calls written inside an `unsafe` block, which may read raw memory.
  in_unsafe: data_structures::FxHashSet<DatabaseIdx>,
  /// How many `unsafe` blocks the expression being lowered is in.
  unsafe_depth: usize,
  /// How many calls that look like reads of raw memory (`p.text()`) are in them so far.
  raw_reads: usize,
  /// The word `unsafe` of each block with no such call in it.
  needless_unsafe: Vec<TextRange>,
  /// What's wrong in byte literals (a bad escape, a `${`), which the checker reports.
  byte_problems: Vec<ast::expr::ByteProblem>,
  /// What's wrong in strings' text (an escape a string doesn't have), which the checker
  /// reports.
  string_problems: Vec<ast::expr::StrProblem>,
  /// What's wrong in regex literals' patterns, each with the range of the character it's
  /// at, which the checker reports.
  regex_problems: Vec<(TextRange, crate::regex::RegexProblem)>,
  /// A `let` for each regex literal lowered and not yet given to its file: the literal
  /// names it, so its pattern is compiled once, as the program starts (see
  /// [`Database::take_regex_lets`]).
  regex_lets: Vec<Stmt>,
  /// How many regex literals have been lowered, for each `let`'s name.
  regex_count: usize,
  /// What's wrong in number literals (a suffix that isn't a type, a value too large for
  /// its type), with where, which the checker reports.
  num_problems: Vec<(TextRange, ast::num::NumProblem)>,
  /// Whether the code being lowered is a standard library module's, which may declare
  /// `opaque struct`s.
  pub(crate) standard_library: bool,
  /// The body of each function that gives a default, with what it's the default of.
  default_bodies: data_structures::FxHashMap<DatabaseIdx, DefaultOf>,
  /// The function about to be lowered is a definition (`f g(...)`), whose parameters may
  /// have defaults, or an impl's method, whose trait says them.
  function_is: FunctionIs,
  /// The parameter defaults that can't be, by the body of the function that gives the
  /// default or (on one that may not have them) of the function itself.
  default_problems: data_structures::FxHashMap<DatabaseIdx, Vec<DefaultProblem>>,
  /// What's wrong with a type's functions (`impl T { f g(...) }`), by the body of the one
  /// it's about.
  type_function_problems: data_structures::FxHashMap<DatabaseIdx, Vec<TypeFunctionProblem>>,
  /// The type functions lowered so far (`T::g`), to find one declared twice.
  type_functions: data_structures::FxHashSet<String>,
  /// How many `impl T { .. }` blocks with methods each type has had so far.
  own_traits: data_structures::FxHashMap<String, usize>,
  /// The name the function about to be lowered has, in place of its own: `T::g` for a
  /// type's function `g`.
  function_name: Option<String>,
  /// For each name that may mean a built-in where it isn't called, the function it then gives.
  pub(crate) built_ins_as_values: data_structures::FxHashMap<DatabaseIdx, DatabaseIdx>,
  /// For each call that may be of the built-in `assert`, what it then does (`crate::asserts`).
  pub(crate) asserts: data_structures::FxHashMap<DatabaseIdx, DatabaseIdx>,
  /// What becomes of the program's tests.
  pub(crate) tests: Tests,
  /// The conditions those test.
  pub(crate) asserted: data_structures::FxHashSet<DatabaseIdx>,
}

/// What becomes of a file's tests, `test "name" { ... }`, and its benchmarks, when it's lowered.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum Tests {
  /// They're left out: it's a program to run, or a module.
  #[default]
  LeftOut,
  /// They're kept, for an editor to check with the rest of the file.
  Checked,
  /// The tests are the program: its own statements that aren't definitions are left out, and
  /// its benchmarks. The file must end with [`Tests::ending`].
  Run,
  /// The benchmarks are, the same way, and its tests are left out.
  Benchmark,
}

impl Tests {
  /// Whether the file's tests or benchmarks are the program.
  pub fn is_run(self) -> bool {
    matches!(self, Self::Run | Self::Benchmark)
  }

  /// What the source of a file whose tests or benchmarks are run has after it: the parts of
  /// `testing` and `bench` they're lowered to, and the end of them.
  pub fn ending(self) -> &'static str {
    match self {
      Self::LeftOut | Self::Checked => "",
      Self::Run => "\nuse testing::{ __case, __begin, __with }\ntest __begin()\n",
      Self::Benchmark => {
        "\nuse testing::{ __begin, __with }\nuse bench::{ __case }\nbench __begin()\n"
      }
    }
  }
}

/// What a function that gives a default gives it to.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DefaultOf {
  /// A struct's field, by its name.
  Field(String),
  /// A function's parameter, by its name.
  Parameter(String),
}

impl DefaultOf {
  pub fn name(&self) -> &str {
    match self {
      Self::Field(name) | Self::Parameter(name) => name,
    }
  }
}

/// A parameter default that can't be, and where it is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DefaultProblem {
  /// `f g(a, b = a)`: `b`'s default uses the parameter `a`.
  UsesParameter {
    span: TextRange,
    of: String,
    uses: String,
  },
  /// On a function that's a value (`f (a = 1) = a`), which is called without its
  /// definition being known.
  OnValue { span: TextRange },
  /// On an impl's method: the trait's has them.
  InImpl { span: TextRange },
}

/// A type's function (`impl T { f g(...) }`) that can't be, and where its name is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeFunctionProblem {
  /// `f decode(...)`: a name the built-in conversions have.
  Reserved {
    span: TextRange,
    ty: String,
    name: String,
  },
  /// A second `T::g`.
  Twice {
    span: TextRange,
    ty: String,
    name: String,
  },
}

/// The names of the built-in conversions every struct and enum has, which a type's own
/// function can't have (`Point::decode(text)`).
pub const CONVERSIONS: [&str; 7] = [
  "decode",
  "encode",
  "from_json",
  "to_json",
  "from_row",
  "to_table",
  "from_table",
];

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
enum FunctionIs {
  #[default]
  Value,
  Definition,
  ImplMethod,
  /// A method of a type's own (`impl T { f g(self) }`): its defaults are its hidden
  /// trait's, so they're left out here, and right.
  OwnMethod,
}

/// A `match` case's pattern, lowered (`Database::lower_case_pattern`).
struct CasePattern {
  ty: Option<TypeExpr>,
  binding: Option<String>,
  steps: Vec<CaseStep>,
  min_len: Option<usize>,
  exact_len: bool,
  literals: Vec<DatabaseIdx>,
}

/// One level of what's around the expression being lowered, for `break`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum BreakContext {
  LoopBody,
  LoopHead,
  Function,
}

/// The function that gives the default of `field` in `struct_name`: a name no program can
/// write.
fn default_function(struct_name: &str, field: &str) -> String {
  format!("__ds_default${}${}", struct_name, field)
}

/// The name a trait's method goes by in `parameter_default`.
/// The hidden trait holding the methods of a type's `n`th `impl T { .. }` block with any:
/// `T::self`, then `T::self2`.
fn own_trait(ty: &str, n: usize) -> String {
  if n == 1 {
    format!("{}::{}", ty, OWN_TRAIT)
  } else {
    format!("{}::{}{}", ty, OWN_TRAIT, n)
  }
}

/// What a hidden trait of a type's own methods is named after its type (see [`own_trait`]).
const OWN_TRAIT: &str = "self";

/// The type whose own methods `trait_name` holds (`shapes/Point` for `shapes/Point::self`),
/// if it's such a trait.
pub fn own_trait_type(trait_name: &str) -> Option<&str> {
  let (ty, rest) = trait_name.rsplit_once("::")?;
  let n = rest.strip_prefix(OWN_TRAIT)?;
  (n.is_empty() || n.bytes().all(|b| b.is_ascii_digit())).then_some(ty)
}

fn method_function(trait_name: &str, method: &str) -> String {
  format!("{}${}", trait_name, method)
}

/// For each of a function's parameters, the function that gives its default, if it has one.
fn default_names(
  function: &str,
  defaults: &[Option<ast::ty::ParameterDefault>],
) -> Vec<Option<String>> {
  defaults
    .iter()
    .map(|d| d.as_ref().map(|d| parameter_default(function, &d.name)))
    .collect()
}

/// The function that gives the default of `parameter` of the function `function` (or of a
/// trait's method).
fn parameter_default(function: &str, parameter: &str) -> String {
  format!("__ds_default_arg${}${}", function, parameter)
}

/// A type with the name of something earlier in its block.
#[derive(Debug, Clone)]
pub struct TwiceDefined {
  pub name: String,
  pub first: TextRange,
  pub again: TextRange,
}

impl TopLevel {
  pub(crate) fn new(name: String, stmt: Stmt) -> Self {
    let written = None;
    Self {
      name,
      stmt,
      written,
    }
  }
}

impl Database {
  pub fn get_expr(&self, idx: &Idx<Expr>) -> &Expr {
    &self.exprs[*idx]
  }

  /// The definition named `name`. `""` gives the last top-level expression statement.
  pub fn get_def_by_name(&self, name: &str) -> Option<&Stmt> {
    self.defs.get(name).map(|&i| &self.stmts[i].stmt)
  }

  /// Every top-level statement in source order, expression statements included (named `""`).
  /// The fields of the `struct` of an `extern` block named `name`, in C's order, each with
  /// how C lays it out; `None` for any other name.
  /// Whether `name` is a C function pointer's type (`type Name = f(...)` in an `extern`
  /// block): an opaque struct of its `address`, with a `call` through it.
  pub fn c_function_type(&self, name: &str) -> bool {
    let is_pointer_struct = self.stmts.iter().any(|s| {
      s.name == name
        && matches!(&s.stmt, Stmt::StructDef { opaque: true, c_layout: None, fields, .. }
          if fields.len() == 1 && fields[0].name == "address")
    });
    is_pointer_struct
      && self.stmts.iter().any(|s| {
        matches!(&s.stmt, Stmt::ImplDef { for_type, methods, .. }
          if for_type == name && methods.iter().any(|m| m.name == "call" && self.calls_through(m.value)))
      })
  }

  /// The types that the program implements the trait `name` for, as it writes them, and the place of
  /// the file it does that in ([`Self::place_of`]): at its top level, and in blocks.
  pub fn implemented_for<'a>(&'a self, name: &'a str) -> impl Iterator<Item = (&'a str, usize)> {
    let in_blocks = self.exprs.iter().flat_map(|(_, expr)| match expr {
      Expr::Block { stmts, .. } => stmts.as_slice(),
      _ => &[],
    });
    let stmts = self.stmts.iter().map(|s| &s.stmt).chain(in_blocks);
    stmts.filter_map(move |stmt| match stmt {
      Stmt::ImplDef {
        trait_name,
        for_type,
        methods,
      } if trait_name == name => {
        let first = methods.first();
        let place = first.map_or(usize::MAX, |m| self.place_of(m.value));
        Some((for_type.as_str(), place))
      }
      _ => None,
    })
  }

  /// Whether the function `value` is a call through a C function pointer.
  fn calls_through(&self, value: DatabaseIdx) -> bool {
    match self.get_expr(&value) {
      Expr::Function { body, .. } => {
        matches!(self.get_expr(body), Expr::Foreign { through: true, .. })
      }
      _ => false,
    }
  }

  pub fn c_struct(&self, name: &str) -> Option<Vec<(String, crate::expr::CField)>> {
    let Stmt::StructDef {
      fields,
      c_layout: Some(lengths),
      ..
    } = self
      .stmts
      .iter()
      .find(|s| s.name == name && matches!(s.stmt, Stmt::StructDef { .. }))
      .map(|s| &s.stmt)?
    else {
      return None;
    };
    Some(
      fields
        .iter()
        .zip(lengths)
        .map(|(field, length)| {
          // A C function pointer's type is laid out as the address it is.
          let laid_out = match crate::expr::CField::of(&field.ty, *length) {
            crate::expr::CField::Struct(n) if self.c_function_type(&n) => crate::expr::CField::Ptr,
            other => other,
          };
          (field.name.clone(), laid_out)
        })
        .collect(),
    )
  }

  pub fn defs_iter(&self) -> Vec<(&String, &Stmt)> {
    self.stmts.iter().map(|s| (&s.name, &s.stmt)).collect()
  }

  /// Every top-level statement in source order, each with the linked module it's written in, if
  /// it's in one.
  pub fn top_level(&self) -> impl Iterator<Item = (&TopLevel, Option<&str>)> {
    let module = |w: Written| self.linked[w.module].0.as_str();
    self.stmts.iter().map(move |s| (s, s.written.map(module)))
  }

  /// The linked modules' statements that were left out, as nothing the program runs reaches them.
  pub fn unreached(&self) -> &crate::link::Unreached {
    &self.unreached
  }

  /// The linked modules that something was found wrong with while they were lowered and linked, or
  /// that name something only the program or a module after them has: whether that's a mistake is for
  /// a check of the module by itself to say, which has only those before it.
  pub fn suspects(&self) -> &data_structures::FxHashSet<String> {
    &self.suspects
  }

  /// The names of values in the code of `module`, a linked one, that are neither its own nor
  /// imported.
  pub fn unresolved(&self, module: &str) -> impl Iterator<Item = &str> {
    let names = self.unresolved.get(module);
    names
      .into_iter()
      .flat_map(|n| &n.values)
      .map(String::as_str)
  }

  /// How many of each kind of mistake there are so far that are told of by where they are in a file.
  pub(crate) fn mistakes(&self) -> [usize; 8] {
    [
      self.misplaced_uses.len(),
      self.foreign_problems.len(),
      self.twice_defined.len(),
      self.needless_unsafe.len(),
      self.byte_problems.len(),
      self.string_problems.len(),
      self.regex_problems.len(),
      self.num_problems.len(),
    ]
  }

  /// Leaves out the mistakes found since there were `before`, a linked module's: they're for its own
  /// check to report, and where they are would be taken to be in the program. Whether there were any.
  pub(crate) fn forget_mistakes(&mut self, before: [usize; 8]) -> bool {
    let any = self.mistakes() != before;
    let [uses, foreign, twice, needless, bytes, strings, regexes, nums] = before;
    self.misplaced_uses.truncate(uses);
    self.foreign_problems.truncate(foreign);
    self.twice_defined.truncate(twice);
    self.needless_unsafe.truncate(needless);
    self.byte_problems.truncate(bytes);
    self.string_problems.truncate(strings);
    self.regex_problems.truncate(regexes);
    self.num_problems.truncate(nums);
    any
  }

  /// The prelude's items, after the program's own definitions: one the program defines
  /// too is hidden from it, or replaced by it (`crate::prelude::Redefined`).
  /// `modules` are the modules the program uses: each standard library module among
  /// them adds its part (`MODULE_PRELUDES`).
  pub(crate) fn lower_prelude(&mut self, modules: &[String]) {
    self.prelude_start = Some(self.next_expr());
    // (The prelude's type functions aren't the program's: one of the program's own `Set`
    // hides the prelude's `Set` and its functions.)
    let program_type_functions = std::mem::take(&mut self.type_functions);
    let refs = self.ref_expr_hir_idx_by_span.clone();
    let mut source = crate::PRELUDE.to_string();
    for (module, part) in crate::MODULE_PRELUDES {
      if Self::uses_part(modules, module) {
        source.push_str(part);
      }
    }
    let root = crate::prelude::parsed(&source);
    self.prelude_source = source;
    self.foreign_types.clear();
    self.lowering_prelude = true;
    let Some(root) = root else {
      return;
    };
    let mut prelude: Vec<TopLevel> = Vec::new();
    for stmt in root.stmts() {
      let name = match &stmt {
        ast::Stmt::EnumDef(def) => def.name().map(|n| n.text().to_string()),
        ast::Stmt::StructDef(def) => def.name().map(|n| n.text().to_string()),
        ast::Stmt::TraitDef(def) => def.name().map(|n| n.text().to_string()),
        _ => None,
      };
      // The program's own, declared the same, takes its place: here, before the code of
      // the prelude and the modules that uses it.
      if let Some(name) = name.filter(|n| self.redefined.replaced.contains(n)) {
        let prefix = format!("{}::", name);
        let is_its = |n: &str| n == name || n.starts_with(&prefix);
        let (its, rest): (Vec<_>, Vec<_>) = std::mem::take(&mut self.stmts)
          .into_iter()
          .partition(|s| is_its(&s.name));
        self.stmts = rest;
        for stmt in its {
          self.prelude_names.insert(stmt.name.clone());
          prelude.push(stmt);
        }
        continue;
      }
      for lowered in self.lower_stmts(stmt) {
        let lowered = crate::link::rename_hidden(self, lowered);
        let name = match &lowered {
          Stmt::StructDef { name, .. } | Stmt::TraitDef { name, .. } => name.clone(),
          // What gives a trait method's parameter its default.
          Stmt::FunctionDef { name, .. } | Stmt::VariableDef { name, .. } => name.clone(),
          // An impl for one of the prelude's own types, or of one of its own traits (not
          // one the program defined): `impl Search for array`.
          Stmt::ImplDef {
            trait_name,
            for_type,
            ..
          } if self.prelude_names.contains(trait_name)
            || self.prelude_names.iter().any(|n| {
              n == for_type
                || n
                  .strip_prefix(for_type.as_str())
                  .is_some_and(|r| r.starts_with("::"))
            }) =>
          {
            prelude.push(TopLevel::new(String::new(), lowered));
            continue;
          }
          _ => continue,
        };
        self.prelude_names.insert(name.clone());
        prelude.push(TopLevel::new(name, lowered));
      }
    }
    // The prelude's references aren't the program's: hover and go to definition look up
    // the program's spans, which the prelude's would overlap.
    self.ref_expr_hir_idx_by_span = refs;
    // Before the program's own definitions, so they're in place when its code is checked.
    let own = std::mem::take(&mut self.stmts);
    self.defs.clear();
    for stmt in prelude.into_iter().chain(own) {
      if matches!(stmt.stmt, Stmt::ImplDef { .. }) {
        self.stmts.push(stmt);
      } else if stmt.name.is_empty() {
        // Expression statements: every one kept, in order.
        self.defs.insert(String::new(), self.stmts.len());
        self.stmts.push(stmt);
      } else {
        self.define(stmt);
      }
    }
    self.lowering_prelude = false;
    self.type_functions = program_type_functions;
    self.resolve_type_functions();
  }

  /// Whether a program that uses `modules` has the part of the prelude that's `module`'s.
  pub(crate) fn uses_part<S: AsRef<str>>(modules: &[S], module: &str) -> bool {
    // (In JavaScript, `websocket` doesn't use `net`, but has its errors.)
    let needs = |m: &str| m == module || (m == "websocket" && module == "net");
    modules.iter().any(|m| needs(m.as_ref()))
  }

  /// Each path `T::g` that names a type's function (`impl T { f g(..) }`, lowered as a
  /// function named `T::g`) made a reference to it: `Set::of`, `m::Set::of` (linked as
  /// `m/Set` and `of`) or the prelude's `f64::from_bits`.
  fn resolve_type_functions(&mut self) {
    let in_blocks: data_structures::FxHashSet<String> = self
      .block_stmts()
      .filter_map(|stmt| match stmt {
        Stmt::FunctionDef { name, .. } if name.contains("::") => Some(name.clone()),
        _ => None,
      })
      .collect();
    let is_function = |db: &Self, name: &str| {
      let at_top = db
        .defs
        .get(name)
        .and_then(|&at| db.stmts.get(at))
        .is_some_and(|s| matches!(s.stmt, Stmt::FunctionDef { .. } | Stmt::Host { .. }));
      at_top || in_blocks.contains(name)
    };
    let found: Vec<(DatabaseIdx, String)> = self
      .exprs
      .iter()
      .filter_map(|(idx, expr)| match expr {
        Expr::PathRef { path, .. } if path.len() > 1 => {
          let joined = path.join("::");
          is_function(self, &joined).then_some((idx, joined))
        }
        _ => None,
      })
      .collect();
    for (idx, name) in found {
      // (One that a file after this module's gives a type of this module's.)
      if let Some(module) = self.module_of(idx).map(str::to_string) {
        let given = self.defs.get(&name).map(|&at| &self.stmts[at].stmt);
        let is_later = matches!(given, Some(Stmt::FunctionDef { value, .. })
          if self.place_of(*value) > self.place_of(idx));
        if is_later {
          self.suspects.insert(module);
        }
      }
      if let Expr::PathRef { path, .. } = &mut self.exprs[idx] {
        *path = vec![name];
      }
    }
  }

  /// The statements of every block, which may define types and their functions.
  pub fn block_stmts(&self) -> impl Iterator<Item = &Stmt> {
    let blocks = self.exprs.iter().filter_map(|(_, expr)| match expr {
      Expr::Block { stmts, .. } => Some(stmts),
      _ => None,
    });
    blocks.flatten()
  }

  /// The modules linked into the program and the blocks that define types: what an item's
  /// name may start with that the program doesn't write.
  pub fn name_owners(&self) -> impl Iterator<Item = &str> {
    self
      .linked_modules()
      .chain(self.blocks.iter().map(String::as_str))
  }

  /// The module `idx` was lowered from, if it's from one linked into the program rather
  /// than from the program itself (or the prelude).
  pub fn module_of(&self, idx: DatabaseIdx) -> Option<&str> {
    let raw = u32::from(idx.into_raw());
    self
      .linked
      .iter()
      .find(|(_, run)| run.contains(&raw))
      .map(|(name, _)| name.as_str())
  }

  /// Each function's body, with the function it's the body of.
  pub fn functions_by_body(&self) -> std::collections::HashMap<DatabaseIdx, DatabaseIdx> {
    self
      .exprs
      .iter()
      .filter_map(|(idx, expr)| match expr {
        Expr::Function { body, .. } => Some((*body, idx)),
        _ => None,
      })
      .collect()
  }

  /// Whether `body` is a test's or a benchmark's body (`test "name" { ... }`), which the test runner calls.
  pub fn is_test_body(&self, body: DatabaseIdx) -> bool {
    self.test_bodies.contains(&body)
  }

  /// The prelude's text, which the spans of its expressions are in.
  pub fn prelude_source(&self) -> &str {
    &self.prelude_source
  }

  /// Whether `idx` was lowered from the prelude.
  pub fn is_from_prelude(&self, idx: DatabaseIdx) -> bool {
    self
      .prelude_start
      .is_some_and(|start| u32::from(idx.into_raw()) >= start)
  }

  /// For a function body written with a `?`, whether the function gives an `Option`
  /// (`Some(true)`) or a `Result` (`Some(false)`), as its declared result says. Its value
  /// is wrapped in `Option::Some` or `Result::Ok` even where no `?` in it is reached.
  pub fn try_body(&self, body: &DatabaseIdx) -> Option<bool> {
    self.try_bodies.get(body).copied()
  }

  /// For the body of a function that gives a default, what it's the default of.
  pub fn default_of(&self, body: &DatabaseIdx) -> Option<&DefaultOf> {
    self.default_bodies.get(body)
  }

  /// What's wrong with the parameter defaults of the function with this body, or with the
  /// default it gives.
  pub fn default_problems(&self, body: &DatabaseIdx) -> &[DefaultProblem] {
    self.default_problems.get(body).map_or(&[], Vec::as_slice)
  }

  /// What's wrong with the type function whose body is `body`.
  pub fn type_function_problems(&self, body: &DatabaseIdx) -> &[TypeFunctionProblem] {
    self
      .type_function_problems
      .get(body)
      .map_or(&[], Vec::as_slice)
  }

  /// What's wrong in the program's byte literals.
  pub fn byte_problems(&self) -> &[ast::expr::ByteProblem] {
    &self.byte_problems
  }

  /// What's wrong in the program's strings: a bad escape in each, at most.
  pub fn string_problems(&self) -> &[ast::expr::StrProblem] {
    &self.string_problems
  }

  /// What's wrong in the program's regex literals.
  pub fn regex_problems(&self) -> &[(TextRange, crate::regex::RegexProblem)] {
    &self.regex_problems
  }

  /// The `let`s of the regex literals lowered since the last call, which go at the start
  /// of the file they're in: each `re"..."` names one, compiled as the program starts.
  pub(crate) fn take_regex_lets(&mut self) -> Vec<Stmt> {
    std::mem::take(&mut self.regex_lets)
  }

  /// `re"..."`: a reference to a `let` of its compiled pattern, which
  /// [`Database::take_regex_lets`] gives its file. A pattern with a problem is reported,
  /// and stands for one that matches nothing.
  fn lower_regex(&mut self, ast: ast::expr::RegexLit) -> DatabaseIdx {
    let span = ast.span();
    let (pattern, spans) = ast.pattern();
    let pattern = match crate::regex::check(&pattern) {
      Ok(()) => pattern,
      Err(problem) => {
        let at = spans.get(problem.at).copied().unwrap_or(span);
        self.regex_problems.push((at, problem));
        "[^\\x{0}-\\x{10FFFF}]".to_string()
      }
    };
    let name = format!("__ds_regex{}", self.regex_count);
    self.regex_count += 1;
    let value = self.lower_as_if("regex::__literal(\"\")", span);
    let arg = match &self.exprs[value] {
      Expr::FunctionCall { args, .. } => args.first().copied(),
      _ => None,
    };
    if let Some(Expr::String { s, .. }) = arg.map(|a| &mut self.exprs[a]) {
      *s = pattern;
    }
    self.regex_lets.push(Stmt::VariableDef {
      name: name.clone(),
      value,
      pub_vis: false,
      ty: None,
    });
    self.lower_as_if(&name, span)
  }

  /// What's wrong in the program's number literals.
  pub fn num_problems(&self) -> &[(TextRange, ast::num::NumProblem)] {
    &self.num_problems
  }

  /// What's wrong in the `extern` blocks' declarations.
  /// The structs, enums and traits with the name of an earlier one in the same block, or at the
  /// top level, where one would also replace a value defined before it with its name.
  pub fn twice_defined(&self) -> &[TwiceDefined] {
    &self.twice_defined
  }

  pub fn foreign_problems(&self) -> &[ForeignProblem] {
    &self.foreign_problems
  }

  /// Whether the call `call` is written inside an `unsafe` block.
  pub fn is_in_unsafe(&self, call: DatabaseIdx) -> bool {
    self.in_unsafe.contains(&call)
  }

  /// The word `unsafe` of each block with nothing in it that reads raw memory.
  pub fn needless_unsafe(&self) -> &[TextRange] {
    &self.needless_unsafe
  }

  /// Each `use` written inside a block rather than at a file's top level.
  pub fn misplaced_uses(&self) -> &[TextRange] {
    &self.misplaced_uses
  }

  /// Whether linking reported a problem with `idx` already (see `reported`).
  pub fn already_reported(&self, idx: &DatabaseIdx) -> bool {
    self.reported.contains(idx)
  }

  /// Where the file that `idx` is from comes among those of the program: after the files it can use,
  /// so after the prelude and the modules linked before it. The program's own is the last.
  pub fn place_of(&self, idx: DatabaseIdx) -> usize {
    let raw = u32::from(idx.into_raw());
    match self.linked.iter().position(|(_, run)| run.contains(&raw)) {
      Some(at) => self.place_of_module(&self.linked[at].0),
      None if self.is_from_prelude(idx) => 0,
      None => usize::MAX,
    }
  }

  /// [`Self::place_of`] the code of the linked module `name`.
  pub fn place_of_module(&self, name: &str) -> usize {
    // (Functions written for its items come after them, as if it had a second file.)
    let at = self.linked_modules().position(|n| n == name);
    at.map_or(usize::MAX, |at| at + 1)
  }

  /// The names of the modules linked into this program, in the order they were linked.
  pub fn linked_modules(&self) -> impl Iterator<Item = &str> {
    self.linked.iter().map(|(name, _)| name.as_str())
  }

  /// The length of the expression arena: where the next expression will be.
  pub(crate) fn next_expr(&self) -> u32 {
    self.exprs.len() as u32
  }

  /// Whether the code of `module` (`None`: the program) can name the item called `name`
  /// in the linked program without a path: its own items, the prelude's, and what its
  /// `use`s import. This is what puts a trait's methods in scope.
  pub fn in_scope(&self, module: Option<&str>, name: &str) -> bool {
    if self.is_prelude(name) {
      return self.hides_trait(module, name).is_none();
    }
    let owner = crate::link::module_of_item(name);
    let own = match module {
      None => owner.is_none(),
      Some(m) => owner.is_some_and(|o| o == m.replace("::", "/")),
    };
    own
      || self
        .imported
        .get(&module.map(str::to_string))
        .is_some_and(|names| names.contains(name))
  }

  /// Whether any code but `module`'s own uses its item `name`.
  pub fn uses_item_of(&self, module: &str, name: &str) -> bool {
    let qualified = crate::link::qualified(module, name);
    self.exprs.iter().any(|(idx, e)| {
      let named = match e {
        Expr::VariableRef { var, .. } => *var == qualified,
        Expr::PathRef { path, .. } => path.len() == 1 && path[0] == qualified,
        _ => false,
      };
      named && self.module_of(idx) != Some(module)
    })
  }

  /// Whether `name` is the prelude's (not the program's).
  pub fn is_prelude(&self, name: &str) -> bool {
    self.prelude_names.contains(name)
  }

  /// What the prelude's item `name` is called in this program: another name when the
  /// program has its own `name`, which hides it.
  pub fn prelude_name<'a>(&'a self, name: &'a str) -> &'a str {
    self.redefined.hidden.get(name).map_or(name, String::as_str)
  }

  /// What the items of `module` (`None`: the program) do to the prelude's.
  fn redefined_by(&self, module: Option<&str>) -> Option<&crate::prelude::Redefined> {
    match module {
      None => Some(&self.redefined),
      Some(m) => self.redefined_in.get(m),
    }
  }

  /// The `Result` or `Option` (`name`) that a `?` or a loop without a starting value
  /// gives in the code of `module` (`None`: the program): the prelude's, or the file's own,
  /// if it has the same variants.
  pub fn compilers_enum(&self, module: Option<&str>, name: &str) -> String {
    let own = self
      .redefined_by(module)
      .is_some_and(|r| r.usable.contains(name));
    match module {
      None if own => name.to_string(),
      Some(m) if own => crate::link::qualified(m, name),
      _ => self.prelude_name(name).to_string(),
    }
  }

  /// Which of `Result` and `Option` the enum called `name` is to `?`: the prelude's, or a
  /// file's own with the same variants.
  pub fn tried_enum(&self, name: &str) -> Option<&'static str> {
    ["Result", "Option"].into_iter().find(|what| {
      let modules = self.redefined_in.keys().map(|m| Some(m.as_str()));
      name == self.prelude_name(what)
        || std::iter::once(None)
          .chain(modules)
          .any(|m| name == self.compilers_enum(m, what))
    })
  }

  /// When the prelude's trait `name` is out of the reach of `module` (`None`: the program),
  /// its own item that's why: one called the same, or one called what the trait's methods
  /// give.
  pub fn hides_trait(&self, module: Option<&str>, name: &str) -> Option<&str> {
    if !self.is_prelude(name) {
      return None;
    }
    self.redefined_by(module)?.keeps_from(name)
  }

  /// Adds a named definition. A `let` or a function that redefines a name is kept after everything
  /// before it, as it's written, and shadows the earlier definition from there on (which stays, for
  /// the code that uses it), as in a block. Redefining a name any other way replaces the earlier
  /// definition in place.
  pub(crate) fn define(&mut self, stmt: TopLevel) {
    match self.defs.get(&stmt.name) {
      Some(&i)
        if !matches!(
          stmt.stmt,
          Stmt::VariableDef { .. } | Stmt::FunctionDef { .. }
        ) =>
      {
        self.stmts[i] = stmt;
      }
      _ => {
        self.defs.insert(stmt.name.clone(), self.stmts.len());
        self.stmts.push(stmt);
      }
    }
  }

  /// Where the name bound to `value` is written, if one is (see `name_spans`).
  pub fn name_span(&self, value: &DatabaseIdx) -> Option<TextRange> {
    self.name_spans.get(value).copied()
  }

  /// Smallest registered variable/path reference span containing `byte_offset`, if any.
  pub fn ref_hir_idx_at_byte_offset(&self, byte_offset: usize) -> Option<DatabaseIdx> {
    let pos = TextSize::try_from(byte_offset).ok()?;
    self
      .ref_expr_hir_idx_by_span
      .iter()
      .filter(|(range, _)| range.start() <= pos && pos < range.end())
      .min_by_key(|(range, _)| u32::from(range.len()))
      .map(|(_, idx)| *idx)
  }

  pub fn lower(&mut self, ast: ast::Root) {
    self.check_foreign_names(&ast);
    #[allow(clippy::needless_collect)]
    // Suggestion doesn't work due to https://doc.rust-lang.org/error-index.html#E0501
    let stmts: Vec<Stmt> = ast
      .stmts()
      .flat_map(|stmt| self.lower_stmts(stmt))
      .collect();
    self.lower_pending_exports(None, Default::default());
    let regex_lets = self.take_regex_lets();
    for stmt in regex_lets.into_iter().chain(stmts) {
      let stmt = self.rename_block_types(stmt);
      match &stmt {
        Stmt::VariableDef { name, .. }
        | Stmt::FunctionDef { name, .. }
        | Stmt::StructDef { name, .. }
        | Stmt::TraitDef { name, .. }
        | Stmt::Host { name, .. } => {
          self.define(TopLevel::new(name.clone(), stmt));
        }
        // Keep every impl, in order, even a second one of the same trait for the same
        // type: the type checker reports that as a duplicate (replacing the first, as a
        // redefinition does, would hide it).
        Stmt::ImplDef { .. } => {
          self.stmts.push(TopLevel::new(String::new(), stmt));
        }
        Stmt::Expr(_) => {
          // Expression statements have no name: keep every one, in order.
          self.defs.insert(String::new(), self.stmts.len());
          self.stmts.push(TopLevel::new(String::new(), stmt));
        }
        Stmt::Use { path, items } => {
          for item in items {
            let use_path: Vec<String> = path
              .iter()
              .cloned()
              .chain(std::iter::once(item.clone()))
              .collect();
            self.uses.push((use_path, None));
          }
        }
      }
    }
  }

  /// A statement as HIR statements: usually one (none if it couldn't be lowered), but a
  /// destructuring `let` becomes several.
  pub(crate) fn lower_stmts(&mut self, ast: ast::Stmt) -> Vec<Stmt> {
    if let ast::Stmt::Test(test) = ast {
      return match self.tests {
        Tests::Checked | Tests::Run => self.lower_test(test),
        Tests::LeftOut | Tests::Benchmark => Vec::new(),
      };
    }
    if let ast::Stmt::Bench(bench) = ast {
      return match self.tests {
        Tests::Checked | Tests::Benchmark => self.lower_test(bench),
        Tests::LeftOut | Tests::Run => Vec::new(),
      };
    }
    if let ast::Stmt::Extern(block) = ast {
      if block.is_js() {
        self.has_extern_js = true;
        return self.lower_extern_js(block);
      }
      return self.lower_extern(block);
    }
    if let ast::Stmt::VariableDef(def) = &ast {
      if let Some((span, literal)) = def.case_pattern() {
        // Reported (but a tuple struct's, `Meters(x)`, only if the value may not be one); its
        // names are still bound, to the parts they'd read, so their uses aren't reported too.
        let problem = if literal {
          PatternProblem::ValueInLet
        } else {
          PatternProblem::CanFailInLet
        };
        let is_pub = def.is_pub();
        let def = def.as_let_else();
        let positional = matches!(def.destructure(), Some(ast::Pat::Tuple(_)));
        let pattern = self.lower_case_pattern(
          def.literals(),
          def.ty().map(Some),
          def.destructure(),
          def.binding(),
          span,
        );
        let value = self.lower_expr(def.value());
        let known = match (&pattern.binding, pattern.ty) {
          (Some(var), Some(ty)) if positional => Some(CaseStep::Is {
            var: var.clone(),
            ty,
            span,
            positional,
          }),
          _ => None,
        };
        let mut stmts = Vec::new();
        if known.is_none() {
          let bad = self.exprs.alloc(Expr::BadPattern { span, problem });
          stmts.push(Stmt::Expr(bad));
        }
        match pattern.binding {
          Some(name) => stmts.push(Stmt::VariableDef {
            name,
            value,
            pub_vis: false,
            ty: None,
          }),
          None => {
            self.discarded.insert(value);
            stmts.push(Stmt::Expr(value));
          }
        }
        if let Some(known) = known {
          stmts.push(self.untested(known, problem));
          for step in pattern.steps {
            let mut stmt = self.untested(step, PatternProblem::ValueInLet);
            if let Stmt::VariableDef { name, pub_vis, .. } = &mut stmt {
              *pub_vis = is_pub && !name.starts_with("__ds_");
            }
            stmts.push(stmt);
          }
          return stmts;
        }
        stmts.extend(pattern.steps.into_iter().filter_map(|step| match step {
          CaseStep::Let(stmt) => Some(stmt),
          _ => None,
        }));
        return stmts;
      }
      if def.name().is_none() {
        if let Some(pat) = def.pattern() {
          return self.lower_destructuring(def, pat);
        }
      }
    }
    // `impl T { f g(..) }`: a top-level function named `T::g` for each.
    if let ast::Stmt::ImplDef(def) = &ast {
      if def.trait_name().is_none() {
        return self.lower_type_functions(def);
      }
    }
    // `enum E { A { .. }, B }`: a struct per variant, named `E::A` and `E::B`. The type
    // checker groups them back into `E`, the union of its variants.
    if let ast::Stmt::EnumDef(def) = &ast {
      let Some(name) = def.name() else {
        return Vec::new();
      };
      return def
        .variants()
        .filter_map(|variant| {
          Some(Stmt::StructDef {
            name: format!("{}::{}", name.text(), variant.name()?.text()),
            pub_vis: def.is_pub(),
            opaque: false,
            type_params: def.type_params(),
            c_layout: None,
            fields: variant
              .fields()
              .filter_map(|field| {
                Some(StructField {
                  name: field.name()?,
                  ty: TypeExpr::lower(field.ty()),
                  default: None,
                })
              })
              .collect(),
          })
        })
        .collect();
    }
    // `struct S { a: number = 1 }`: a function for each default, right after the struct.
    // A literal that leaves the field out calls it, so the default is worked out each time,
    // and its names mean what they do where the struct is.
    let mut defaults = Vec::new();
    if let ast::Stmt::StructDef(def) = &ast {
      if let Some(name) = def.name() {
        let params: Vec<_> = def.type_params().into_iter().map(|p| (p, None)).collect();
        for field in def.fields().filter(|f| f.default().is_some()) {
          let Some(field_name) = field.name() else {
            continue;
          };
          let function = default_function(name.text(), &field_name);
          let ty = field.ty().map(|t| TypeExpr::lower(Some(t)));
          let of = DefaultOf::Field(field_name);
          let value = field.default();
          defaults.push(self.lower_default(function, of, &params, ty, value, field.as_function()));
        }
      }
    }
    // A parameter's default is the same, before the function, which may call itself.
    let mut before = Vec::new();
    match &ast {
      ast::Stmt::FunctionDef(def) => {
        if let Some(name) = def.name() {
          let types = def.param_types();
          let function = ast::expr::Function::from(def.clone());
          let (params, type_params) = (function.bound_names(), function.type_params());
          before = self.lower_parameter_defaults(
            name.text(),
            &type_params,
            params,
            types,
            def.param_defaults(),
          );
        }
      }
      ast::Stmt::TraitDef(def) => {
        for method in def.methods() {
          let (Some(name), Some(method_name)) = (def.name(), method.name()) else {
            continue;
          };
          before.extend(self.lower_parameter_defaults(
            &method_function(name.text(), method_name.text()),
            &[],
            method.params().map(|p| p.text().to_string()).collect(),
            method.param_types(),
            method.param_defaults(),
          ));
        }
      }
      _ => {}
    }
    before.extend(self.lower_stmt(ast));
    before.extend(defaults);
    before
  }

  /// `impl T { .. }`, without a trait (docs/design/type-functions.md):
  /// each function taking no `self` an ordinary top-level function named `T::g`, after the
  /// functions giving its defaults; the methods, which take `self`, a hidden trait of the
  /// type's own ([`own_trait`]) and an impl of it.
  fn lower_type_functions(&mut self, def: &ast::stmt::ImplDef) -> Vec<Stmt> {
    let Some(ty) = def.target_type() else {
      return Vec::new();
    };
    let ty = ty.text().to_string();
    let mut stmts = Vec::new();
    let mut methods = Vec::new();
    for method in def.methods() {
      let Some(function) = method.function_def() else {
        continue;
      };
      let Some(name) = function.name() else {
        continue;
      };
      let full = format!("{}::{}", ty, name.text());
      let span = name.text_range();
      let mut problems = Vec::new();
      if CONVERSIONS.contains(&name.text()) {
        problems.push(TypeFunctionProblem::Reserved {
          span,
          ty: ty.clone(),
          name: name.text().to_string(),
        });
      }
      // A method and a function of a type share their names: `T::g` is one or the other.
      if !self.type_functions.insert(full.clone()) {
        problems.push(TypeFunctionProblem::Twice {
          span,
          ty: ty.clone(),
          name: name.text().to_string(),
        });
      }
      if function.params().next().is_some_and(|p| p.text() == "self") {
        methods.push((function, problems));
        continue;
      }
      let as_function = ast::expr::Function::from(function.clone());
      let type_params = as_function.type_params();
      stmts.extend(self.lower_parameter_defaults(
        &full,
        &type_params,
        as_function.bound_names(),
        function.param_types(),
        function.param_defaults(),
      ));
      self.function_is = FunctionIs::Definition;
      self.function_name = Some(full.clone());
      let value = self.lower_function(function.into());
      self.note_problems(value, problems);
      stmts.push(Stmt::FunctionDef {
        name: full,
        value,
        pub_vis: true,
      });
    }
    if methods.is_empty() {
      return stmts;
    }
    // Each block's methods are a trait of their own, so two blocks don't implement one
    // trait twice.
    let blocks = self.own_traits.entry(ty.clone()).or_default();
    *blocks += 1;
    let trait_name = own_trait(&ty, *blocks);
    let mut sigs = Vec::new();
    let mut impl_methods = Vec::new();
    for (function, problems) in methods {
      let name = function
        .name()
        .map(|n| n.text().to_string())
        .unwrap_or_default();
      let params = function.param_names();
      let types = function.param_types();
      let defaults = function.param_defaults();
      stmts.extend(self.lower_parameter_defaults(
        &method_function(&trait_name, &name),
        &[],
        ast::expr::Function::from(function.clone()).bound_names(),
        types.clone(),
        defaults.clone(),
      ));
      sigs.push(TraitMethodSig {
        name: name.clone(),
        params,
        param_types: types
          .into_iter()
          .map(|t| t.map(|t| TypeExpr::lower(Some(t))))
          .collect(),
        defaults: default_names(&method_function(&trait_name, &name), &defaults),
        ret: function.return_type().map(|t| TypeExpr::lower(Some(t))),
      });
      self.function_is = FunctionIs::OwnMethod;
      let value = self.lower_function(function.into());
      self.note_problems(value, problems);
      impl_methods.push(ImplMethod { name, value });
    }
    stmts.push(Stmt::TraitDef {
      name: trait_name.clone(),
      methods: sigs,
      pub_vis: true,
    });
    stmts.push(Stmt::ImplDef {
      trait_name,
      for_type: ty,
      methods: impl_methods,
    });
    stmts
  }

  /// Keeps what's wrong with the function `value` for the checker to report.
  fn note_problems(&mut self, value: DatabaseIdx, problems: Vec<TypeFunctionProblem>) {
    if let Expr::Function { body, .. } = &self.exprs[value] {
      if !problems.is_empty() {
        self.type_function_problems.insert(*body, problems);
      }
    }
  }

  /// The functions that give a function's parameters' defaults. `params` is every name its parameters
  /// bind.
  fn lower_parameter_defaults(
    &mut self,
    function: &str,
    type_params: &[(String, Option<String>)],
    params: Vec<String>,
    types: Vec<Option<ast::ty::TypeExpr>>,
    defaults: Vec<Option<ast::ty::ParameterDefault>>,
  ) -> Vec<Stmt> {
    let mut stmts = Vec::new();
    for (ty, default) in types.into_iter().zip(defaults) {
      let Some(default) = default else {
        continue;
      };
      let problem = default
        .use_of(&params)
        .map(|(span, uses)| DefaultProblem::UsesParameter {
          span,
          of: default.name.clone(),
          uses,
        });
      let value = default.value().filter(|_| problem.is_none());
      let stmt = self.lower_default(
        parameter_default(function, &default.name),
        DefaultOf::Parameter(default.name.clone()),
        type_params,
        ty.map(|t| TypeExpr::lower(Some(t))),
        value,
        default.as_function(),
      );
      if let (Some(problem), Stmt::FunctionDef { value, .. }) = (problem, &stmt) {
        if let Expr::Function { body, .. } = &self.exprs[*value] {
          self.default_problems.insert(*body, vec![problem]);
        }
      }
      stmts.push(stmt);
    }
    stmts
  }

  /// The function `name`, which gives the default `value` of `of`, declared to return its
  /// type `ret`, which may use the type parameters of what it's in.
  fn lower_default(
    &mut self,
    name: String,
    of: DefaultOf,
    type_params: &[(String, Option<String>)],
    ret: Option<TypeExpr>,
    value: Option<ast::Expr>,
    ast: ast::expr::Function,
  ) -> Stmt {
    let body = self.lower_function_body(value, ret.as_ref(), Vec::new());
    self.default_bodies.insert(body, of);
    let value = self.exprs.alloc(Expr::Function {
      name: Some(name.clone()),
      type_params: type_params.to_vec(),
      params: Vec::new(),
      param_types: Vec::new(),
      defaults: Vec::new(),
      ret,
      body,
      ast,
    });
    Stmt::FunctionDef {
      name,
      value,
      pub_vis: false,
    }
  }

  /// `let <pattern>(: Type) = value` becomes a hidden `let` holding the value (with the
  /// annotation, which describes the whole value) and a `let` per name in the pattern,
  /// each reading its part of the hidden variable.
  fn lower_destructuring(&mut self, def: &ast::stmt::VariableDef, pat: ast::Pat) -> Vec<Stmt> {
    let temp = format!("__ds_destructure{}", self.destructure_count);
    self.destructure_count += 1;
    let mut stmts = vec![Stmt::VariableDef {
      name: temp.clone(),
      value: self.lower_expr(def.value()),
      pub_vis: false,
      ty: def.ty().map(|t| TypeExpr::lower(Some(t))),
    }];
    let mut steps = Vec::new();
    self.bind_pattern(
      &temp,
      Vec::new(),
      &pat,
      def.span(),
      def.is_pub(),
      &mut steps,
    );
    // A `let` has no next case to go to, so it can't test the value.
    for step in steps {
      stmts.push(self.untested(step, PatternProblem::ValueInLet));
    }
    stmts
  }

  /// A pattern's `step` as a statement, where there's no next case for a value that doesn't
  /// match: a test is the error `problem`, but a tuple struct's (`Meters(x)`), which the
  /// checker finds to always hold, or not.
  fn untested(&mut self, step: CaseStep, problem: PatternProblem) -> Stmt {
    let expr = match step {
      CaseStep::Let(stmt) => return stmt,
      CaseStep::Equals { read, .. } => Expr::BadPattern {
        span: self.exprs[read].span(),
        problem,
      },
      CaseStep::Is {
        var,
        ty,
        span,
        positional: true,
      } => {
        let read = self.exprs.alloc(Expr::PatternRead {
          temp: var,
          steps: Vec::new(),
          span,
        });
        Expr::KnownAs {
          read,
          ty,
          problem,
          span,
        }
      }
      CaseStep::Is { span, .. } => Expr::BadPattern { span, problem },
    };
    Stmt::Expr(self.exprs.alloc(expr))
  }

  fn bind_pattern(
    &mut self,
    temp: &str,
    steps: Vec<PatternStep>,
    pat: &ast::Pat,
    span: TextRange,
    pub_vis: bool,
    out: &mut Vec<CaseStep>,
  ) {
    match pat {
      ast::Pat::Ident(ident) if ident.name == "_" => {}
      ast::Pat::Ident(ident) => {
        let value = self.exprs.alloc(Expr::PatternRead {
          temp: temp.to_string(),
          steps,
          span,
        });
        self.name_spans.insert(value, ident.span);
        out.push(CaseStep::Let(Stmt::VariableDef {
          name: ident.name.clone(),
          value,
          pub_vis,
          ty: None,
        }));
      }
      ast::Pat::Object(object) => {
        for (field, sub) in &object.items {
          let mut steps = steps.clone();
          steps.push(PatternStep::Field(field.clone()));
          self.bind_pattern(temp, steps, sub, span, pub_vis, out);
        }
      }
      // Names before a `...rest` count from the start, names after it from the end, and
      // the rest is what's between.
      ast::Pat::Array(array) => {
        let items = &array.items;
        let rest_at = items.iter().position(|i| matches!(i, ast::Pat::Rest(_)));
        for (i, sub) in items.iter().enumerate() {
          let mut steps = steps.clone();
          match (sub, rest_at) {
            (ast::Pat::Rest(rest), Some(at)) if i == at => {
              steps.push(PatternStep::Rest {
                from: i,
                trailing: items.len() - i - 1,
              });
              // A bare `...` (or `..._`) binds nothing.
              if let Some(name) = &rest.name {
                let name = ast::Pat::Ident(name.clone());
                self.bind_pattern(temp, steps, &name, span, pub_vis, out);
              }
            }
            (ast::Pat::Rest(rest), _) => {
              let bad = self.exprs.alloc(Expr::BadPattern {
                span: rest.span,
                problem: PatternProblem::SecondRest,
              });
              out.push(CaseStep::Let(Stmt::Expr(bad)));
            }
            (_, Some(at)) if i > at => {
              steps.push(PatternStep::FromEnd {
                back: items.len() - i,
                needs: items.len() - 1,
              });
              self.bind_pattern(temp, steps, sub, span, pub_vis, out);
            }
            _ => {
              steps.push(PatternStep::Element(i));
              self.bind_pattern(temp, steps, sub, span, pub_vis, out);
            }
          }
        }
      }
      // Its parts are fields `0`, `1`, ..., and the value must be a tuple of that many: so
      // `match` coverage, which follows fields, sees them as it does a struct's.
      ast::Pat::Tuple(tuple) => {
        let read = self.exprs.alloc(Expr::PatternRead {
          temp: temp.to_string(),
          steps: steps.clone(),
          span,
        });
        let shape = self.exprs.alloc(Expr::TupleShape {
          read,
          arity: tuple.items.len(),
          span,
        });
        out.push(CaseStep::Let(Stmt::Expr(shape)));
        for (i, sub) in tuple.items.iter().enumerate() {
          let mut steps = steps.clone();
          steps.push(PatternStep::Field(i.to_string()));
          self.bind_pattern(temp, steps, sub, span, pub_vis, out);
        }
      }
      // Only meaningful inside an array pattern (above).
      ast::Pat::Rest(_) => {}
      ast::Pat::Literal(lit) => {
        let read = self.exprs.alloc(Expr::PatternRead {
          temp: temp.to_string(),
          steps,
          span: lit.span(),
        });
        let values = lit.values().map(|v| self.lower_expr(Some(v))).collect();
        out.push(CaseStep::Equals { read, values });
      }
      // The part is bound to a hidden name, tested, then taken apart as that type.
      ast::Pat::Typed(typed) => {
        let var = format!("__ds_match{}", self.destructure_count);
        self.destructure_count += 1;
        let value = self.exprs.alloc(Expr::PatternRead {
          temp: temp.to_string(),
          steps,
          span: typed.span(),
        });
        out.push(CaseStep::Let(Stmt::VariableDef {
          name: var.clone(),
          value,
          pub_vis: false,
          ty: None,
        }));
        out.push(CaseStep::Is {
          var: var.clone(),
          ty: TypeExpr::lower(typed.ty()),
          span: typed.span(),
          positional: matches!(typed.inner(), Some(ast::Pat::Tuple(_))),
        });
        if let Some(inner) = typed.inner() {
          self.bind_pattern(&var, Vec::new(), &inner, span, pub_vis, out);
        }
      }
    }
  }

  pub(crate) fn lower_stmt(&mut self, ast: ast::Stmt) -> Option<Stmt> {
    let result = match ast {
      // `let _ = value`: the value, ignored on purpose (any number of them).
      ast::Stmt::VariableDef(ast)
        if ast.ty().is_none() && ast.name().is_some_and(|n| n.text() == "_") =>
      {
        let value = self.lower_expr(ast.value());
        self.discarded.insert(value);
        Stmt::Expr(value)
      }
      ast::Stmt::VariableDef(ast) => {
        let name = ast.name()?;
        let value = self.lower_expr(ast.value());
        self.name_spans.insert(value, name.text_range());
        Stmt::VariableDef {
          name: name.text().to_string(),
          value,
          pub_vis: ast.is_pub(),
          ty: ast.ty().map(|t| TypeExpr::lower(Some(t))),
        }
      }
      ast::Stmt::FunctionDef(ast) => {
        let pub_vis = ast.is_pub();
        let name = ast.name()?.text().to_string();
        let export = ast.export().map(|span| (span, ast.clone()));
        self.function_is = FunctionIs::Definition;
        let value = self.lower_function(ast.into());
        if let Some((span, ast)) = export {
          self.pending_exports.push((ast, name.clone(), value, span));
        }
        Stmt::FunctionDef {
          name,
          value,
          pub_vis,
        }
      }
      ast::Stmt::Use(ast) => {
        let path = ast.path().map(|p| p.segments()).unwrap_or_default();
        let items = ast.items();
        Stmt::Use { path, items }
      }
      // Blocks take theirs apart (`lower_block_stmts`); one here is among a program's
      // top-level statements, which have no value to give.
      stmt @ (ast::Stmt::LetElse(_) | ast::Stmt::Guard(_)) => {
        let end = TextRange::default().end();
        Stmt::Expr(self.lower_guard(stmt, Some(GuardProblem::TopLevel), Vec::new(), false, end))
      }
      ast::Stmt::Set(ast) => {
        let target = self.lower_expr(ast.target());
        let value = self.lower_expr(ast.value());
        let span = ast.span();
        Stmt::Expr(self.exprs.alloc(Expr::Set {
          target,
          value,
          span,
        }))
      }
      // Only at the top level (`lower_stmts`).
      // (Tests and benchmarks are lowered before this, as several.)
      // An `export type` is read before (`check_foreign_names`): it defines nothing.
      ast::Stmt::EnumDef(_)
      | ast::Stmt::Test(_)
      | ast::Stmt::Bench(_)
      | ast::Stmt::Extern(_)
      | ast::Stmt::ExportType(_) => return None,
      ast::Stmt::StructDef(ast) => {
        let struct_name = ast.name()?;
        Stmt::StructDef {
          name: struct_name.text().to_string(),
          pub_vis: ast.is_pub(),
          opaque: ast.opaque().is_some(),
          type_params: ast.type_params(),
          c_layout: None,
          fields: ast
            .fields()
            .filter_map(|field| {
              let name = field.name()?;
              Some(StructField {
                default: field
                  .default()
                  .map(|_| default_function(struct_name.text(), &name)),
                name,
                ty: TypeExpr::lower(field.ty()),
              })
            })
            .collect(),
        }
      }
      ast::Stmt::TraitDef(ast) => {
        let trait_name = ast.name()?.text().to_string();
        Stmt::TraitDef {
          name: trait_name.clone(),
          methods: ast
            .methods()
            .map(|method| TraitMethodSig {
              name: method
                .name()
                .map(|token| token.text().to_string())
                .unwrap_or_default(),
              params: method
                .params()
                .map(|param| param.text().to_string())
                .collect(),
              param_types: method
                .param_types()
                .into_iter()
                .map(|t| t.map(|t| TypeExpr::lower(Some(t))))
                .collect(),
              defaults: default_names(
                &method_function(
                  &trait_name,
                  method.name().as_ref().map_or("", |token| token.text()),
                ),
                &method.param_defaults(),
              ),
              ret: method.return_type().map(|t| TypeExpr::lower(Some(t))),
            })
            .collect(),
          pub_vis: ast.is_pub(),
        }
      }
      ast::Stmt::ImplDef(ast) => Stmt::ImplDef {
        trait_name: ast.trait_name()?.text().to_string(),
        for_type: ast.target_type()?.text().to_string(),
        methods: ast
          .methods()
          .filter_map(|method| {
            let function = method.function_def()?;
            let name = function.name()?.text().to_string();
            self.function_is = FunctionIs::ImplMethod;
            let value = self.lower_function(function.into());
            Some(ImplMethod { name, value })
          })
          .collect(),
      },
      ast::Stmt::Expr(ast) => Stmt::Expr(self.lower_expr(Some(ast))),
    };

    Some(result)
  }

  pub(crate) fn lower_pat(&mut self, ast: Option<ast::Pat>) -> Pat {
    if let Some(ast) = ast {
      match ast {
        ast::Pat::Ident(ast) => Pat::Ident { name: ast.name },
        ast::Pat::Array(ast) => Pat::Array {
          items: ast
            .items
            .iter()
            .map(|p| self.lower_pat(Some(p.clone())))
            .collect(),
        },
        ast::Pat::Tuple(ast) => Pat::Object {
          items: ast
            .items
            .iter()
            .enumerate()
            .map(|(i, p)| (i.to_string(), self.lower_pat(Some(p.clone()))))
            .collect(),
        },
        ast::Pat::Object(ast) => Pat::Object {
          items: ast
            .items
            .iter()
            .map(|(k, p)| (k.clone(), self.lower_pat(Some(p.clone()))))
            .collect(),
        },
        ast::Pat::Rest(ast) => Pat::Rest {
          name: ast.name.map(|n| n.name).unwrap_or_default(),
        },
        ast::Pat::Literal(_) | ast::Pat::Typed(_) => Pat::None,
      }
    } else {
      Pat::None
    }
  }

  pub(crate) fn lower_expr(&mut self, ast: Option<ast::Expr>) -> DatabaseIdx {
    if let Some(ast) = ast {
      match ast {
        ast::Expr::NumberLit(ast) => {
          use ast::num::{Num, NumProblem, NumTy};
          let parsed = match ast.parse() {
            // `-128i8`: too large for its type alone, but the `-` in front makes it fit.
            Err(NumProblem::OutOfRange(t))
              if ast
                .negated_value()
                .is_some_and(|v| Num::Int(v).fit(t).is_some()) =>
            {
              Ok((Num::Int(-ast.negated_value().unwrap_or_default()), t))
            }
            parsed => parsed,
          };
          let (n, ty) = parsed.unwrap_or_else(|problem| {
            let ty = match &problem {
              NumProblem::OutOfRange(t)
              | NumProblem::IntSuffixOnDecimal(t)
              | NumProblem::TooLarge(t) => *t,
              NumProblem::UnknownSuffix(_) => NumTy::Float,
              NumProblem::BadRadix(_) => NumTy::Int,
            };
            self.num_problems.push((ast.span(), problem));
            let zero = if ty.is_int() {
              Num::Int(0)
            } else {
              Num::Float(0.0)
            };
            (zero, ty)
          });
          self.exprs.alloc(Expr::Number { n, ty, ast })
        }
        ast::Expr::Interpolated(ast) => {
          let (parts, problems) = ast.parts();
          self.string_problems.extend(problems);
          let pieces = parts
            .into_iter()
            .map(|part| match part {
              ast::expr::Part::Text(t) => Piece::Text(t),
              ast::expr::Part::Value(e) => Piece::Value(self.lower_expr(e)),
            })
            .collect();
          self.exprs.alloc(Expr::Interpolated {
            pieces,
            span: ast.span(),
          })
        }
        ast::Expr::StringLit(ast) => {
          let s = ast.parse().unwrap_or_else(|problem| {
            self.string_problems.push(problem);
            String::new()
          });
          self.exprs.alloc(Expr::String { s, ast })
        }
        ast::Expr::BytesLit(ast) => {
          let bytes = ast.parse().unwrap_or_else(|problem| {
            self.byte_problems.push(problem);
            Vec::new()
          });
          self.exprs.alloc(Expr::Bytes { bytes, ast })
        }
        ast::Expr::RegexLit(ast) => self.lower_regex(ast),
        ast::Expr::BooleanLit(ast) => self.exprs.alloc(Expr::Boolean {
          b: ast.parse(),
          ast,
        }),
        ast::Expr::VariableRef(ast) => {
          let idx = self.lower_reference(ast);
          self.lower_built_in_as_value(idx);
          idx
        }
        ast::Expr::PathExpr(ast) => {
          let span = ast.span();
          let idx = self.exprs.alloc(Expr::PathRef {
            path: ast.segments(),
            ast,
          });
          self.ref_expr_hir_idx_by_span.insert(span, idx);
          idx
        }
        ast::Expr::BinaryExpr(ast) => self.lower_binary(ast),
        ast::Expr::ParenExpr(ast) => self.lower_expr(ast.expr()),
        ast::Expr::UnaryExpr(ast) => self.lower_unary(ast),
        ast::Expr::Await(ast) => {
          let expr = self.lower_expr(ast.expr());
          self.exprs.alloc(Expr::Await { expr, ast })
        }
        ast::Expr::Sync(ast) => {
          let expr = self.lower_expr(ast.expr());
          self.exprs.alloc(Expr::Sync { expr, ast })
        }
        ast::Expr::Try(ast) => {
          if let Some(has) = self.tries_in.last_mut() {
            *has = true;
          }
          let expr = self.lower_expr(ast.expr());
          self.exprs.alloc(Expr::Try { expr, ast })
        }
        ast::Expr::Break(ast) => {
          let problem = self.break_problem();
          let value = ast.value().map(|v| self.lower_expr(Some(v)));
          self.exprs.alloc(Expr::Break {
            value,
            problem,
            ast,
          })
        }
        ast::Expr::Function(ast) => self.lower_function(ast),
        ast::Expr::FunctionCall(ast) => self.lower_function_call(ast),
        ast::Expr::Unsafe(ast) => {
          let reads = self.raw_reads;
          self.unsafe_depth += 1;
          let body = self.lower_expr(ast.body());
          self.unsafe_depth -= 1;
          if self.raw_reads == reads && !self.lowering_prelude {
            self.needless_unsafe.push(ast.word_span());
          }
          self.exprs.alloc(Expr::Unsafe {
            body,
            span: ast.span(),
          })
        }
        ast::Expr::Block(ast) => self.lower_block(ast),
        ast::Expr::Array(ast) => self.lower_array(ast),
        ast::Expr::Tuple(ast) => {
          let vals = ast
            .elements()
            .map(|val| self.lower_expr(Some(val)))
            .collect();
          self.exprs.alloc(Expr::Tuple { vals, ast })
        }
        ast::Expr::Map(ast) => self.lower_map(ast),
        ast::Expr::Conditional(ast) => self.lower_conditional(ast),
        ast::Expr::Object(ast) => self.lower_object(ast),
        ast::Expr::ObjectFieldAccess(ast) => self.lower_object_field_access(ast),
        ast::Expr::Range(ast) => {
          let start = self.lower_expr(ast.start());
          let end = self.lower_expr(ast.end());
          self.exprs.alloc(Expr::Range {
            start,
            end,
            inclusive: ast.inclusive(),
            span: ast.span(),
          })
        }
        ast::Expr::Index(ast) => {
          let array = self.lower_expr(ast.array());
          let index = self.lower_expr(ast.index());
          self.exprs.alloc(Expr::Index {
            array,
            index,
            span: ast.span(),
          })
        }
        ast::Expr::StructLiteral(sl) => self.lower_struct_literal(sl),
        ast::Expr::ForExpression(ast) => self.lower_for_expression(ast),
        ast::Expr::With(ast) => self.lower_with(ast),
        ast::Expr::While(ast) => {
          // A `break` belongs in the body, as in a `for`.
          self.break_context.push(BreakContext::LoopHead);
          let mut condition = self.lower_expr(ast.condition());
          let pattern = ast.state_pattern();
          let name = match &pattern {
            Some(_) => Some(self.state_name()),
            None => ast.state(),
          };
          // Without a name for it (reported when parsing), there's no state.
          let state = name.map(|name| (name, self.lower_expr(ast.init())));
          self.break_context.pop();
          self.break_context.push(BreakContext::LoopBody);
          let mut body = self.lower_expr(ast.body());
          self.break_context.pop();
          // The condition and the body each take the state apart.
          if let (Some((pat, span)), Some((temp, _))) = (&pattern, &state) {
            let test = PatternProblem::TestInState;
            condition = self.start_with_pattern_lets(temp, pat, *span, condition, test);
            body = self.start_with_pattern_lets(temp, pat, *span, body, test);
          }
          self.exprs.alloc(Expr::While {
            condition,
            state,
            body,
            ast,
          })
        }
        ast::Expr::Match(ast) => {
          let subject = self.lower_expr(ast.subject());
          let cases = ast
            .cases()
            .map(|case| {
              let pattern = self.lower_case_pattern(
                case.literals(),
                Some(case.ty()),
                case.destructure(),
                case.binding(),
                case.span(),
              );
              let guard = case.guard().map(|g| self.lower_expr(Some(g)));
              let body = self.lower_expr(case.body());
              if let Some(name) = case.binding() {
                self.name_spans.insert(body, name.text_range());
              }
              Self::match_case(pattern, guard, body, case.span())
            })
            .collect();
          self.exprs.alloc(Expr::Match {
            subject,
            cases,
            span: ast.span(),
            head: ast.head_span(),
            guard: None,
          })
        }
        ast::Expr::Is(ast) => {
          let subject = self.lower_expr(ast.subject());
          let ty = crate::ty::TypeExpr::lower(ast.ty());
          self.exprs.alloc(Expr::Is { subject, ty, ast })
        }
        ast::Expr::Cast(ast) => {
          let value = self.lower_expr(ast.value());
          let ty = crate::ty::TypeExpr::lower(ast.ty());
          self.exprs.alloc(Expr::Cast { value, ty, ast })
        }
      }
    } else {
      self.exprs.alloc(Expr::Missing)
    }
  }

  fn lower_for_expression(&mut self, ast: ast::expr::ForExpression) -> DatabaseIdx {
    // A `break` belongs in the body; one in the head is an error, not the outer loop's.
    self.break_context.push(BreakContext::LoopHead);
    let iterable = self.lower_expr(ast.iterable());
    let where_clause = ast.where_clause().map(|e| self.lower_expr(Some(e)));
    let acc_init = ast.acc_init().map(|e| self.lower_expr(Some(e)));
    self.break_context.pop();
    self.break_context.push(BreakContext::LoopBody);
    let mut body = self.lower_expr(ast.body());
    self.break_context.pop();
    let mut where_clause = where_clause;
    let binding = match ast.binding_pattern() {
      // `for { x, y } in ps`: each element is held in a hidden name, and the `where` and
      // the body each start with a `let` per name in the pattern, reading its part, as a
      // destructuring `let` does. They're checked as two copies, and a mistake in the
      // pattern is one error (diagnostics at one spot are reported once).
      Some(
        pat @ (ast::Pat::Object(_) | ast::Pat::Array(_) | ast::Pat::Tuple(_) | ast::Pat::Typed(_)),
      ) => {
        let temp = format!("__ds_for{}", self.destructure_count);
        self.destructure_count += 1;
        let span = ast.binding_span();
        if let Some(clause) = where_clause {
          where_clause = Some(self.start_with_pattern_lets(
            &temp,
            &pat,
            span,
            clause,
            PatternProblem::TestInFor,
          ));
        }
        body = self.start_with_pattern_lets(&temp, &pat, span, body, PatternProblem::TestInFor);
        Pat::Ident { name: temp }
      }
      pat => self.lower_pat(pat),
    };
    // `|(a, b)|` takes the accumulator apart at the start of the body.
    let fold_params = match ast.fold_pattern() {
      Some((pat, span)) => {
        let temp = self.state_name();
        body = self.start_with_pattern_lets(&temp, &pat, span, body, PatternProblem::TestInState);
        Some((temp, ast.fold_index()))
      }
      None => ast.fold_params(),
    };
    self.exprs.alloc(Expr::For {
      binding,
      iterable,
      body,
      where_clause,
      acc_init,
      fold_params,
      ast,
    })
  }

  /// A hidden name for a loop's state that's written as a pattern.
  fn state_name(&mut self) -> String {
    let name = format!("__ds_state{}", self.destructure_count);
    self.destructure_count += 1;
    name
  }

  /// `expr` as a block whose statements first bind the names in `pat` to the parts of
  /// `temp`, a `for` loop's element or a parameter. A part to test (a literal, a type) is the error `test`.
  fn start_with_pattern_lets(
    &mut self,
    temp: &str,
    pat: &ast::Pat,
    span: TextRange,
    expr: DatabaseIdx,
    test: PatternProblem,
  ) -> DatabaseIdx {
    let mut steps = Vec::new();
    self.bind_pattern(temp, Vec::new(), pat, span, false, &mut steps);
    let mut stmts = Vec::new();
    for step in steps {
      stmts.push(self.untested(step, test));
    }
    let expr_span = self.exprs[expr].span();
    stmts.push(Stmt::Expr(expr));
    self.exprs.alloc(Expr::Block {
      stmts,
      span: expr_span,
    })
  }

  /// `S { ...base, n: 1 }` where `base` isn't just the name of something becomes
  /// `{ let hidden = base; S { ...hidden, n: 1 } }`, as it's read once for each field.
  fn lower_struct_literal(&mut self, ast: ast::expr::StructLiteral) -> DatabaseIdx {
    let type_expr = self.lower_expr(ast.type_expr());
    let (base, hidden) = self.lower_literal_base(ast.base());
    let mut fields = FxIndexMap::default();
    for (k, v) in ast.fields() {
      fields.insert(k, self.lower_expr(v));
    }
    let span = ast.span();
    let literal = self.exprs.alloc(Expr::StructLiteral {
      type_expr,
      base,
      fields,
      ast,
    });
    self.after_hidden(hidden, literal, span)
  }

  /// What a literal's `...base` reads its fields from: `base` itself if it's a variable or a field of
  /// one, and otherwise a hidden name, so that it's worked out once. The name's `let` is given too.
  fn lower_literal_base(&mut self, base: Option<ast::Expr>) -> (Option<DatabaseIdx>, Option<Stmt>) {
    let Some(base) = base else {
      return (None, None);
    };
    let value = self.lower_expr(Some(base));
    if self.is_named(value) {
      return (Some(value), None);
    }
    let name = format!("__ds_destructure{}", self.destructure_count);
    self.destructure_count += 1;
    let span = self.exprs[value].span();
    let read = self.exprs.alloc(Expr::PatternRead {
      temp: name.clone(),
      steps: Vec::new(),
      span,
    });
    let hidden = Stmt::VariableDef {
      name,
      value,
      pub_vis: false,
      ty: None,
    };
    (Some(read), Some(hidden))
  }

  /// `literal`, after the `let` of its base's hidden name if it has one.
  fn after_hidden(
    &mut self,
    hidden: Option<Stmt>,
    literal: DatabaseIdx,
    span: TextRange,
  ) -> DatabaseIdx {
    match hidden {
      Some(hidden) => self.exprs.alloc(Expr::Block {
        stmts: vec![hidden, Stmt::Expr(literal)],
        span,
      }),
      None => literal,
    }
  }

  /// Whether `expr` is a variable, or a field of one: reading it again does nothing more.
  fn is_named(&self, expr: DatabaseIdx) -> bool {
    match &self.exprs[expr] {
      Expr::VariableRef { .. } | Expr::PathRef { .. } => true,
      Expr::ObjectFieldAccess { object, .. } => self.is_named(*object),
      _ => false,
    }
  }

  fn lower_object_field_access(&mut self, ast: ast::expr::ObjectFieldAccess) -> DatabaseIdx {
    let object = self.lower_expr(ast.object());
    self.exprs.alloc(Expr::ObjectFieldAccess {
      object,
      field: ast.field(),
      ast,
    })
  }

  fn lower_object(&mut self, ast: ast::expr::Object) -> DatabaseIdx {
    let (base, hidden) = self.lower_literal_base(ast.base());
    let mut fields = FxIndexMap::default();
    for (key, value) in ast.fields() {
      let value = self.lower_expr(value);
      fields.insert(key, value);
    }
    let span = ast.span();
    let object = self.exprs.alloc(Expr::Object { base, fields, ast });
    self.after_hidden(hidden, object, span)
  }

  fn lower_conditional(&mut self, ast: ast::expr::Conditional) -> DatabaseIdx {
    let condition = self.lower_expr(ast.predicate());
    let then_branch = self.lower_expr(ast.then_branch());
    let else_branch = self.lower_expr(ast.else_branch());
    self.exprs.alloc(Expr::Conditional {
      condition,
      then_branch,
      else_branch,
      span: ast.span(),
      guard: None,
    })
  }

  /// A `match` case's pattern: a literal (`0`), or a type (`written_ty`, `None` when there's
  /// no place for one, as in `let x = ... else`) with a name or a pattern taking the value
  /// apart (`number n`, `Option::Some(value)`). `_` and a literal have no type to test.
  fn lower_case_pattern(
    &mut self,
    literals: Vec<ast::Expr>,
    written_ty: Option<Option<ast::ty::TypeExpr>>,
    destructure: Option<ast::Pat>,
    binding: Option<syntax::SyntaxToken>,
    span: TextRange,
  ) -> CasePattern {
    let literals: Vec<_> = literals
      .into_iter()
      .map(|l| self.lower_expr(Some(l)))
      .collect();
    // An array pattern alone (`[first, ...rest]`) matches only an array.
    let array_only = matches!(
      (&written_ty, &destructure),
      (Some(None) | None, Some(ast::Pat::Array(_)))
    );
    // A tuple pattern alone (`(q, 0)`) has no type to test: its shape is checked when
    // compiling, and its parts by its steps.
    let tuple_only = matches!(
      (&written_ty, &destructure),
      (Some(None) | None, Some(ast::Pat::Tuple(_)))
    );
    let ty = if tuple_only {
      None
    } else if array_only {
      Some(TypeExpr::Named {
        path: vec!["array".to_string()],
        args: Vec::new(),
        span,
      })
    } else {
      written_ty.map(TypeExpr::lower).filter(|ty| {
        literals.is_empty()
          && !matches!(ty, TypeExpr::Named { path, .. } if path.len() == 1 && path[0] == "_")
      })
    };
    // A pattern binds the value to a hidden name and reads its parts from it, as a
    // destructuring `let` does.
    let (binding, steps, min_len, exact_len) = match destructure {
      Some(pat) => {
        let temp = format!("__ds_match{}", self.destructure_count);
        self.destructure_count += 1;
        let mut steps = Vec::new();
        self.bind_pattern(&temp, Vec::new(), &pat, span, false, &mut steps);
        // How many elements the pattern names (`...rest` can be empty).
        let min_len = match &pat {
          ast::Pat::Array(array) => Some(
            array
              .items
              .iter()
              .filter(|i| !matches!(i, ast::Pat::Rest(_)))
              .count(),
          ),
          _ => None,
        };
        // `[]` names nothing and has no `...`: it matches only the empty array (at least
        // none would be every array).
        let exact_len = matches!(&pat, ast::Pat::Array(array) if array.items.is_empty());
        (Some(temp), steps, min_len, exact_len)
      }
      None => (
        binding.map(|t| t.text().to_string()),
        Vec::new(),
        None,
        false,
      ),
    };
    CasePattern {
      ty,
      binding,
      steps,
      min_len,
      exact_len,
      literals,
    }
  }

  fn match_case(
    pattern: CasePattern,
    guard: Option<DatabaseIdx>,
    body: DatabaseIdx,
    span: TextRange,
  ) -> crate::expr::MatchCase {
    crate::expr::MatchCase {
      ty: pattern.ty,
      binding: pattern.binding,
      steps: pattern.steps,
      min_len: pattern.min_len,
      exact_len: pattern.exact_len,
      literals: pattern.literals,
      guard,
      body,
      span,
    }
  }

  fn lower_array(&mut self, ast: ast::expr::Array) -> DatabaseIdx {
    let vals = ast
      .elements()
      .map(|val| self.lower_expr(Some(val)))
      .collect::<Vec<_>>();
    self.exprs.alloc(Expr::Array { vals, ast })
  }

  fn lower_map(&mut self, ast: ast::expr::Map) -> DatabaseIdx {
    let entries = ast
      .entries()
      .map(|(key, value)| (self.lower_expr(key), self.lower_expr(value)))
      .collect::<Vec<_>>();
    self.exprs.alloc(Expr::Map { entries, ast })
  }

  /// `with let name = value { ... }`: a block of `let name = value`, then the body, with the
  /// call that closes `name` ([`Expr::Closing`]).
  fn lower_with(&mut self, ast: ast::expr::WithExpression) -> DatabaseIdx {
    let span = ast.span();
    let written = ast.value().map_or(span, |v| v.span());
    let value = self.lower_expr(ast.value());
    // Without a name or a block (reported when parsing), there's nothing to run.
    let (Some(name), Some(body)) = (ast.name_token(), ast.body()) else {
      return value;
    };
    let body = self.lower_block(body);
    let mut close = self.lower_close(&name);
    let mut opened = None;
    if self.tests.is_run() {
      // A test added inside it would find its value closed.
      opened = Some(Stmt::Expr(self.lower_as_if("__with(1)", name.text_range())));
      let closed = self.lower_as_if("__with(-1)", name.text_range());
      close = self.exprs.alloc(Expr::Block {
        stmts: vec![Stmt::Expr(closed), Stmt::Expr(close)],
        span,
      });
    }
    let closing = self.exprs.alloc(Expr::Closing {
      body,
      close,
      value: written,
      span,
    });
    self.name_spans.insert(value, name.text_range());
    let bound = Stmt::VariableDef {
      name: name.text().to_string(),
      value,
      pub_vis: false,
      ty: None,
    };
    let stmts = std::iter::once(bound)
      .chain(opened)
      .chain([Stmt::Expr(closing)])
      .collect();
    self.exprs.alloc(Expr::Block { stmts, span })
  }

  /// A test, or benchmark: what's called to add it.
  fn lower_test(&mut self, test: ast::stmt::TestStatement) -> Vec<Stmt> {
    if let Some(call) = test.call() {
      return vec![Stmt::Expr(self.lower_expr(Some(call)))];
    }
    let name = self.lower_expr(test.name());
    let body = self.lower_expr(test.body().map(ast::Expr::Function));
    if self.tests == Tests::Checked {
      return vec![Stmt::Expr(name), Stmt::Expr(body)];
    }
    if let Expr::Function { body, .. } = &self.exprs[body] {
      self.test_bodies.insert(*body);
    }
    let call = self.lower_as_if("__case(0, 0)", test.keyword_span());
    if let Expr::FunctionCall { args, .. } = &mut self.exprs[call] {
      *args = vec![name, body];
    }
    vec![Stmt::Expr(call)]
  }

  /// The call `name.close()`, as if written where `name` is.
  fn lower_close(&mut self, name: &syntax::SyntaxToken) -> DatabaseIdx {
    self.lower_as_if(&format!("{}.close()", name.text()), name.text_range())
  }

  /// `source`, an expression, lowered as if it were written from where `at` starts.
  fn lower_as_if(&mut self, source: &str, at: TextRange) -> DatabaseIdx {
    let source = format!("{}{}", " ".repeat(at.start().into()), source);
    let call = ast::Root::cast(parser::parse(&source).syntax())
      .and_then(|root| root.stmts().next())
      .and_then(|stmt| match stmt {
        ast::Stmt::Expr(e) => Some(e),
        _ => None,
      });
    // It isn't a use of the name that's in the source, to hover over or go from.
    let refs = self.ref_expr_hir_idx_by_span.clone();
    let close = self.lower_expr(call);
    self.ref_expr_hir_idx_by_span = refs;
    close
  }

  fn lower_block(&mut self, ast: ast::expr::Block) -> DatabaseIdx {
    let function_body = std::mem::take(&mut self.function_body_next);
    let span = ast.span();
    let stmts = self.lower_block_stmts(ast.stmts().collect(), function_body, span.end());
    self.exprs.alloc(Expr::Block { stmts, span })
  }

  /// A block's statements, up to one ending at `end`. A guard takes the statements after
  /// it as the case where it holds (docs/design/guards.md), so it's the block's last.
  fn lower_block_stmts(
    &mut self,
    stmts: Vec<ast::Stmt>,
    function_body: bool,
    end: syntax::TextSize,
  ) -> Vec<Stmt> {
    let types: Vec<String> = stmts
      .iter()
      .filter_map(|stmt| match stmt {
        ast::Stmt::StructDef(def) => def.name(),
        ast::Stmt::EnumDef(def) => def.name(),
        _ => None,
      })
      .map(|name| name.text().to_string())
      .collect();
    let outside = self.take_type_functions(&types);
    let out = self.lower_block_items(stmts, function_body, end);
    if !types.is_empty() {
      self.take_type_functions(&types);
      self.type_functions.extend(outside);
    }
    out
  }

  /// Forgets the functions that the types of the file before have: one of the same name in the next
  /// is another type.
  pub(crate) fn forget_type_functions(&mut self) {
    self.type_functions.clear();
  }

  /// Forgets the functions that the types called `types` have, and returns them.
  fn take_type_functions(&mut self, types: &[String]) -> Vec<String> {
    if types.is_empty() {
      return Vec::new();
    }
    let is_theirs = |name: &String| {
      let ty = name.split("::").next().unwrap_or(name);
      types.iter().any(|t| t == ty)
    };
    let all = std::mem::take(&mut self.type_functions);
    let (theirs, others) = all.into_iter().partition(is_theirs);
    self.type_functions = others;
    let theirs: data_structures::FxHashSet<String> = theirs;
    theirs.into_iter().collect()
  }

  fn lower_block_items(
    &mut self,
    stmts: Vec<ast::Stmt>,
    function_body: bool,
    end: syntax::TextSize,
  ) -> Vec<Stmt> {
    let mut out = Vec::new();
    let mut stmts = stmts.into_iter();
    while let Some(stmt) = stmts.next() {
      if let ast::Stmt::Use(u) = &stmt {
        self.misplaced_uses.push(u.span());
        continue;
      }
      if let ast::Stmt::Extern(block) = &stmt {
        self.foreign_problems.push(ForeignProblem {
          span: block.span(),
          message: "an `extern` block can only be at a file's top level".to_string(),
          label: "inside a block".to_string(),
        });
        continue;
      }
      if !matches!(stmt, ast::Stmt::LetElse(_) | ast::Stmt::Guard(_)) {
        out.extend(self.lower_stmts(stmt));
        continue;
      }
      let problem = (!function_body).then(|| match self.break_context.last() {
        Some(BreakContext::LoopBody) => GuardProblem::InLoop,
        _ => GuardProblem::InBlock,
      });
      let rest = stmts.collect::<Vec<_>>();
      out.push(Stmt::Expr(self.lower_guard(
        stmt,
        problem,
        rest,
        function_body,
        end,
      )));
      break;
    }
    out
  }

  /// A `let ... else` as `match value { pattern => { rest }, _ => else }`, or a
  /// `guard ... else` as `if condition { rest } else { else }`: `rest` is the statements
  /// after it, to `end` (none for one where it can't be, at the top level).
  fn lower_guard(
    &mut self,
    stmt: ast::Stmt,
    problem: Option<GuardProblem>,
    rest: Vec<ast::Stmt>,
    function_body: bool,
    end: syntax::TextSize,
  ) -> DatabaseIdx {
    match stmt {
      ast::Stmt::Guard(ast) => {
        let condition = self.lower_expr(ast.condition());
        let then_branch = self.lower_rest(rest, function_body, ast.span().end(), end);
        let (else_branch, else_span) = self.lower_else(ast.else_block(), ast.span());
        self.exprs.alloc(Expr::Conditional {
          condition,
          then_branch,
          else_branch,
          span: ast.head_span(),
          guard: Some(Guard {
            span: ast.head_span(),
            else_span,
            problem,
            annotation: None,
          }),
        })
      }
      ast::Stmt::LetElse(ast) => {
        let subject = self.lower_expr(ast.value());
        let pattern = self.lower_case_pattern(
          ast.literals(),
          ast.ty().map(Some),
          ast.destructure(),
          ast.binding(),
          ast.pattern_span(),
        );
        let body = self.lower_rest(rest, function_body, ast.span().end(), end);
        if let Some(name) = ast.binding() {
          self.name_spans.insert(body, name.text_range());
        }
        let (else_branch, else_span) = self.lower_else(ast.else_block(), ast.span());
        let otherwise = CasePattern {
          ty: None,
          binding: None,
          steps: Vec::new(),
          min_len: None,
          exact_len: false,
          literals: Vec::new(),
        };
        let cases = vec![
          Self::match_case(pattern, None, body, ast.pattern_span()),
          Self::match_case(otherwise, None, else_branch, else_span),
        ];
        self.exprs.alloc(Expr::Match {
          subject,
          cases,
          span: ast.head_span(),
          head: ast.head_span(),
          guard: Some(Guard {
            span: ast.head_span(),
            else_span,
            problem,
            annotation: ast.annotation(),
          }),
        })
      }
      _ => unreachable!("only guards are lowered as guards"),
    }
  }

  /// The statements after a guard, from `start` to `end`, as a block (nothing, like an
  /// `if`'s missing `else`, when there are none).
  fn lower_rest(
    &mut self,
    rest: Vec<ast::Stmt>,
    function_body: bool,
    start: syntax::TextSize,
    end: syntax::TextSize,
  ) -> DatabaseIdx {
    if rest.is_empty() {
      return self.exprs.alloc(Expr::Missing);
    }
    let stmts = self.lower_block_stmts(rest, function_body, end);
    self.exprs.alloc(Expr::Block {
      stmts,
      span: TextRange::new(start, end.max(start)),
    })
  }

  /// A guard's `else` block, and where it is (the guard, when it has none).
  fn lower_else(
    &mut self,
    block: Option<ast::expr::Block>,
    guard_span: TextRange,
  ) -> (DatabaseIdx, TextRange) {
    match block {
      Some(block) => {
        let span = block.span();
        (self.lower_block(block), span)
      }
      None => (self.exprs.alloc(Expr::Missing), guard_span),
    }
  }

  /// A use of a name.
  fn lower_reference(&mut self, ast: ast::expr::VariableRef) -> DatabaseIdx {
    let span = ast.span();
    let idx = self.exprs.alloc(Expr::VariableRef {
      var: ast.name(),
      ast,
    });
    self.ref_expr_hir_idx_by_span.insert(span, idx);
    idx
  }

  fn lower_function_call(&mut self, ast: ast::expr::FunctionCall) -> DatabaseIdx {
    let args = ast
      .args()
      .map(|arg| self.lower_expr(Some(arg)))
      .collect::<Vec<_>>();

    let func = ast.func();
    match func {
      Some(func) => {
        let func = match func {
          ast::Expr::VariableRef(ast) => self.lower_reference(ast),
          func => self.lower_expr(Some(func)),
        };
        let raw = match &self.exprs[func] {
          Expr::ObjectFieldAccess { field, .. } => {
            matches!(
              field.as_str(),
              "text" | "bytes" | "read" | "write" | "offset" | "call"
            )
          }
          Expr::VariableRef { var, .. } => var.starts_with("__ptr_"),
          _ => false,
        };
        let expr = Expr::FunctionCall { func, args, ast };
        let call = self.exprs.alloc(expr);
        if self.unsafe_depth > 0 {
          self.in_unsafe.insert(call);
          self.raw_reads += usize::from(raw);
        }
        self.lower_assert(call);
        call
      }
      None => todo!("Handle invalid function call in hir"),
    }
  }

  /// Why a `break` here can't be (`None` when it's in a loop's body).
  fn break_problem(&self) -> Option<BreakProblem> {
    match self.break_context.last() {
      Some(BreakContext::LoopBody) => None,
      Some(BreakContext::LoopHead) => Some(BreakProblem::InLoopHead),
      // In a function: a loop around the function is one it can't leave.
      Some(BreakContext::Function) if self.break_context.contains(&BreakContext::LoopBody) => {
        Some(BreakProblem::InFunction)
      }
      Some(BreakContext::Function) | None => Some(BreakProblem::OutsideLoop),
    }
  }

  fn lower_function(&mut self, ast: ast::expr::Function) -> DatabaseIdx {
    let name = self
      .function_name
      .take()
      .or_else(|| ast.name().map(|name| name.text().to_string()));
    let mut defaults = ast.param_defaults();
    let function_is = std::mem::take(&mut self.function_is);
    let mut problems = Vec::new();
    if function_is != FunctionIs::Definition {
      for default in defaults.iter_mut().filter_map(Option::take) {
        let span = default.span();
        problems.push(match function_is {
          FunctionIs::ImplMethod => DefaultProblem::InImpl { span },
          FunctionIs::OwnMethod => continue,
          _ => DefaultProblem::OnValue { span },
        });
      }
    }
    let mut ret = ast.return_type().map(|t| TypeExpr::lower(Some(t)));
    let mut params = ast.param_names();
    let patterns = ast.param_patterns();
    let mut param_types: Vec<Option<TypeExpr>> = ast
      .param_types()
      .into_iter()
      .map(|t| t.map(|t| TypeExpr::lower(Some(t))))
      .collect();
    // An exported function's `out`s (docs/design/ffi.md, phase 4b) aren't its parameters:
    // it gives each, after its result.
    let modes = ast.param_modes();
    let outs: Vec<(usize, TextRange)> = modes
      .iter()
      .enumerate()
      .filter_map(|(i, m)| match m {
        Some((m, span)) if m == "out" => Some((i, *span)),
        _ => None,
      })
      .collect();
    // `take`: what C gives an exported function to let go of (`export f close(db: take
    // Db)`). Only an export's.
    if !(ast.is_export() && function_is == FunctionIs::Definition) {
      for (m, span) in modes.iter().flatten() {
        if m == "take" {
          self.foreign_problems.push(ForeignProblem {
            span: *span,
            message: "only an exported function has `take` parameters".to_string(),
            label: "C gives back what it lets go of: `export f`".to_string(),
          });
        }
      }
    }
    if !outs.is_empty() {
      if ast.is_export() && function_is == FunctionIs::Definition {
        let out_types: Vec<TypeExpr> = outs
          .iter()
          .map(|(i, _)| {
            param_types
              .get(*i)
              .cloned()
              .flatten()
              .unwrap_or(TypeExpr::Missing)
          })
          .collect();
        for (i, _) in outs.iter().rev() {
          if *i < params.len() {
            params.remove(*i);
          }
          if *i < param_types.len() {
            param_types.remove(*i);
          }
          if *i < defaults.len() {
            defaults.remove(*i);
          }
        }
        let gives = |result: Option<TypeExpr>| match result {
          None if out_types.len() == 1 => out_types[0].clone(),
          None => TypeExpr::Tuple(out_types.clone()),
          Some(result) => {
            TypeExpr::Tuple(std::iter::once(result).chain(out_types.clone()).collect())
          }
        };
        ret = Some(match ret {
          Some(TypeExpr::Named {
            path,
            mut args,
            span,
          }) if path.len() == 1 && path[0] == "Task" && args.len() == 1 => {
            let inner = args.remove(0);
            TypeExpr::Named {
              path,
              args: vec![gives(Some(inner))],
              span,
            }
          }
          other => gives(other),
        });
      } else {
        for (_, span) in &outs {
          self.foreign_problems.push(ForeignProblem {
            span: *span,
            message: "only an exported function has `out` parameters".to_string(),
            label: "C reads an `out` through a pointer: `export f`".to_string(),
          });
        }
      }
    }
    let defaults = default_names(name.as_deref().unwrap_or_default(), &defaults);
    let body = self.lower_function_body(ast.body(), ret.as_ref(), patterns);
    if !problems.is_empty() {
      self.default_problems.insert(body, problems);
    }
    let expr = Expr::Function {
      body,
      name,
      type_params: ast.type_params(),
      params,
      param_types,
      defaults,
      ret,
      ast,
    };
    self.exprs.alloc(expr)
  }

  fn check_twice_defined(&mut self, root: &ast::Root) {
    // A type can't replace a value of its name at the top level, only hide it in a block.
    let mut first: data_structures::FxHashMap<(syntax::SyntaxNode, String), (TextRange, bool)> =
      Default::default();
    for node in root.syntax().descendants() {
      let Some(place) = node.parent() else {
        continue;
      };
      let (name, is_type) = match ast::Stmt::cast(node) {
        Some(ast::Stmt::StructDef(def)) => (def.name(), true),
        Some(ast::Stmt::EnumDef(def)) => (def.name(), true),
        Some(ast::Stmt::TraitDef(def)) => (def.name(), true),
        Some(ast::Stmt::VariableDef(def)) if place == root.syntax() => (def.name(), false),
        Some(ast::Stmt::FunctionDef(def)) if place == root.syntax() => (def.name(), false),
        _ => continue,
      };
      let Some(token) = name else {
        continue;
      };
      let (name, span) = (token.text().to_string(), token.text_range());
      let named = (place, name.clone());
      match first.get(&named) {
        Some(&(first, _)) if is_type => self.twice_defined.push(TwiceDefined {
          name,
          first,
          again: span,
        }),
        // (A type stays the first when a value hides it.)
        Some((_, true)) => {}
        _ => {
          first.insert(named, (span, is_type));
        }
      }
    }
  }

  /// A problem for each C function `root` declares twice, or under the name of a function it
  /// defines: which of them a call means would otherwise be whichever came last. Also the
  /// `type`s its `extern` blocks declare, which its C functions' types can name.
  pub(crate) fn check_foreign_names(&mut self, root: &ast::Root) {
    self.check_twice_defined(root);
    self.exports_from = self.exports.len();
    self.export_types_from = self.export_types.len();
    self.read_export_types(root);
    self.foreign_types.clear();
    self.foreign_structs.clear();
    self.foreign_pointers.clear();
    let mut foreign: data_structures::FxHashSet<String> = Default::default();
    let mut defined: Vec<(String, TextRange)> = Vec::new();
    for stmt in root.stmts() {
      match stmt {
        ast::Stmt::Extern(block) if !block.is_js() => {
          for ty in block.types() {
            if let Some(name) = ty.name() {
              match ty.signature() {
                Some(_) => self.foreign_pointers.insert(name.text().to_string()),
                None => self.foreign_types.insert(name.text().to_string()),
              };
            }
          }
          for def in block.structs() {
            if let Some(name) = def.name() {
              self.foreign_structs.insert(name.text().to_string());
            }
          }
          for item in block.functions() {
            let Some(name) = item.function().name() else {
              continue;
            };
            let (name, span) = (name.text().to_string(), name.text_range());
            if !foreign.insert(name.clone()) {
              self.foreign_problems.push(ForeignProblem {
                span,
                message: format!("the C function `{}` is declared twice", name),
                label: "declared again here".to_string(),
              });
            }
          }
        }
        ast::Stmt::FunctionDef(def) => {
          if let Some(name) = def.name() {
            defined.push((name.text().to_string(), name.text_range()));
          }
        }
        _ => {}
      }
    }
    // The types these are about, found in one go through the file.
    let types: Vec<syntax::SyntaxNode> = if may_have_foreign_types(root) {
      use syntax::SyntaxKind::{ArrayType, FunctionType};
      let types = root.syntax().descendants();
      types
        .filter(|n| matches!(n.kind(), FunctionType | ArrayType))
        .collect()
    } else {
      Vec::new()
    };
    // A C function pointer's type (`extern f(...)`) is a C function's parameter's alone.
    for node in &types {
      if node.kind() != syntax::SyntaxKind::FunctionType {
        continue;
      }
      let Some(ast::ty::TypeExpr::Function(function)) = ast::ty::TypeExpr::cast(node.clone())
      else {
        continue;
      };
      if !function.is_extern() {
        continue;
      }
      let parameter = node
        .parent()
        .filter(|p| p.kind() == syntax::SyntaxKind::TypeAnnotation)
        .and_then(|p| p.parent())
        .filter(|l| l.kind() == syntax::SyntaxKind::ArgumentList)
        .and_then(|l| l.parent())
        .is_some_and(|f| f.kind() == syntax::SyntaxKind::ExternFunction);
      if !parameter {
        self.foreign_problems.push(ForeignProblem {
          span: function.span(),
          message: "a C function pointer's type is only for a C function's parameter".to_string(),
          label: "`extern f(...)`, which C calls back".to_string(),
        });
      }
    }
    // A fixed length (`[u8; 16]`) is a C struct's field's alone.
    for node in &types {
      if node.kind() != syntax::SyntaxKind::ArrayType {
        continue;
      }
      let Some(ast::ty::TypeExpr::Array(array)) = ast::ty::TypeExpr::cast(node.clone()) else {
        continue;
      };
      let Some((_, span)) = array.length() else {
        continue;
      };
      let in_c_struct = node
        .ancestors()
        .find(|a| a.kind() == syntax::SyntaxKind::StructStatement)
        .and_then(|s| s.parent())
        .is_some_and(|p| p.kind() == syntax::SyntaxKind::ExternBlock);
      // A field's own type, not one inside it.
      let own = node
        .parent()
        .is_some_and(|p| p.kind() == syntax::SyntaxKind::TypeAnnotation);
      if !(in_c_struct && own) {
        self.foreign_problems.push(ForeignProblem {
          span,
          message: "an array's length is only written for a field of a C struct".to_string(),
          label: "a fixed length, which only C's struct layout has".to_string(),
        });
      }
    }
    for (name, span) in defined {
      if foreign.contains(&name) {
        self.foreign_problems.push(ForeignProblem {
          span,
          message: format!("`{}` is the name of a C function this file declares", name),
          label: "give one of them another name (a C function's can be `= \"symbol\"`)".to_string(),
        });
      }
    }
  }

  /// An `extern` block (docs/design/ffi.md): each `type` an opaque struct holding a handle's
  /// number, with `taken()`; each function one that isn't `pub` whose body is the call into
  /// C. What can't cross into C is reported, and its function left out.
  fn lower_extern(&mut self, block: ast::stmt::ExternBlock) -> Vec<Stmt> {
    if let Some((abi, span)) = block.abi() {
      if abi != "c" {
        self.foreign_problems.push(ForeignProblem {
          span,
          message: format!(
            "`{}` isn't a language Duckstruct knows: only `\"c\"` and `\"js\"` are",
            abi
          ),
          label: "not `\"c\"` or `\"js\"`".to_string(),
        });
        return Vec::new();
      }
    }
    self.has_extern = true;
    let library = block.library().map(|(name, _)| name);
    let mut stmts = Vec::new();
    for ty in block.types() {
      stmts.extend(self.lower_extern_type(ty, library.clone()));
    }
    for def in block.structs() {
      stmts.extend(self.lower_extern_struct(def));
    }
    for item in block.functions() {
      if let Some(stmt) = self.lower_extern_function(item, library.clone(), None) {
        stmts.push(stmt);
      }
    }
    stmts
  }

  /// `struct Name { ... }` in an `extern` block: a struct of its module's, which C lays out
  /// in the order of its fields, as it does. What a field can't be is reported, and the
  /// struct left out.
  fn lower_extern_struct(&mut self, def: ast::stmt::StructDef) -> Option<Stmt> {
    let struct_name = def.name()?;
    let name = struct_name.text().to_string();
    let problem = |this: &mut Self, span: TextRange, message: String, label: &str| {
      this.foreign_problems.push(ForeignProblem {
        span,
        message,
        label: label.to_string(),
      });
    };
    if !def.type_params().is_empty() {
      problem(
        self,
        struct_name.text_range(),
        format!("C struct `{}` has type parameters, which C's don't", name),
        "C lays out one struct of each name",
      );
      return None;
    }
    if let Some(field) = def.fields().find(|f| f.is_positional()) {
      problem(
        self,
        field.span(),
        format!("C struct `{}` has a field without a name", name),
        "C's fields have names: write it `name: Type`, in braces",
      );
      return None;
    }
    let mut fields = Vec::new();
    let mut lengths = Vec::new();
    let mut ok = true;
    for field in def.fields() {
      let Some(field_name) = field.name() else {
        continue;
      };
      let span = field.span();
      if field.default().is_some() {
        ok = false;
        problem(
          self,
          span,
          format!(
            "field `{}` of C struct `{}` has a default",
            field_name, name
          ),
          "a C struct's fields are each given, as C's are",
        );
        continue;
      }
      let written = field.ty();
      let ty = TypeExpr::lower(written.clone());
      let length = match &written {
        Some(ast::ty::TypeExpr::Array(array)) => match array.length() {
          Some((text, at)) => match text.parse::<u64>() {
            Ok(n) if n > 0 => Some(n),
            _ => {
              ok = false;
              problem(
                self,
                at,
                format!(
                  "field `{}` of C struct `{}` has a length that isn't a whole number above 0",
                  field_name, name
                ),
                "a fixed length, such as `16`",
              );
              continue;
            }
          },
          None => {
            ok = false;
            problem(
              self,
              array.span(),
              format!(
                "field `{}` of C struct `{}` is an array without a length",
                field_name, name
              ),
              "C's arrays in a struct have one: write it, as in `[u8; 16]`",
            );
            continue;
          }
        },
        _ => None,
      };
      if let Err(why) = self.c_field(&ty) {
        ok = false;
        problem(
          self,
          span,
          format!(
            "field `{}` of C struct `{}` can't be laid out as C's: {}",
            field_name, name, why
          ),
          "not a C type",
        );
        continue;
      }
      lengths.push(length);
      fields.push(StructField {
        name: field_name,
        ty,
        default: None,
      });
    }
    if !ok {
      return None;
    }
    Some(Stmt::StructDef {
      name,
      pub_vis: false,
      opaque: false,
      type_params: Vec::new(),
      fields,
      c_layout: Some(lengths),
    })
  }

  /// Why a field of type `ty` can't be in a C struct, if it can't.
  /// What a value of type `ty` crosses into C as (`going_in`), or comes back as, or why it
  /// can't: `CType::of` with the `extern` blocks' names in this file.
  fn c_type(&self, ty: &TypeExpr, going_in: bool) -> Result<CType, String> {
    CType::of(
      ty,
      going_in,
      &self.foreign_types,
      &self.foreign_structs,
      &self.foreign_pointers,
    )
  }

  fn c_field(&self, ty: &TypeExpr) -> Result<(), String> {
    match ty {
      TypeExpr::Array(element) => match &**element {
        TypeExpr::Named { path, args, .. } if path.len() == 1 && args.is_empty() => {
          match ast::num::NumTy::from_name(&path[0]) {
            Some(ast::num::NumTy::Any | ast::num::NumTy::F16 | ast::num::NumTy::BF16) | None => {
              Err("an array in a C struct is of a number type with a width (`[u8; 16]`)".to_string())
            }
            Some(_) => Ok(()),
          }
        }
        _ => Err("an array in a C struct is of a number type with a width (`[u8; 16]`)".to_string()),
      },
      TypeExpr::Named { path, args, .. } if path.len() == 1 && args.is_empty() && path[0] == "string" => Err(
        "C doesn't say who frees a string in a struct: make it an `Option<Ptr<u8>>`, and read it in `unsafe`".to_string(),
      ),
      TypeExpr::Named { path, args, .. } if path.len() == 1 && args.is_empty() && self.foreign_types.contains(&path[0]) => Err(
        "a handle can't be in a C struct: make it a `Ptr` to the `type`".to_string(),
      ),
      _ => match self.c_type(ty, false) {
        Ok(CType::Num(_) | CType::Bool | CType::Ptr | CType::OptionalPtr | CType::Struct) => Ok(()),
        Ok(_) => Err("only numbers, `boolean`s, `Ptr`s, `Option<Ptr>`s, arrays of numbers and other C structs are".to_string()),
        Err(why) => Err(why),
      },
    }
  }

  /// `type Name`: `opaque struct Name { handle: u64 }`, the number of a pointer in the
  /// runtime's table of handles, and `taken()`, whether a `take` has taken it.
  fn lower_extern_type(&mut self, ty: ast::stmt::ExternType, library: Option<String>) -> Vec<Stmt> {
    let Some(name) = ty.name().map(|n| n.text().to_string()) else {
      return Vec::new();
    };
    if let Some(signature) = ty.signature() {
      return self.lower_c_function_type(&name, signature, library, ty.span());
    }
    let span = ty.span();
    let named = |n: &str| TypeExpr::Named {
      path: vec![n.to_string()],
      args: Vec::new(),
      span,
    };
    let blocks = self.own_traits.entry(name.clone()).or_default();
    *blocks += 1;
    let trait_name = own_trait(&name, *blocks);
    let body = self.exprs.alloc(Expr::Foreign {
      symbol: "ds_ffi_taken".to_string(),
      library: None,
      params: vec![ForeignParam {
        name: "self".to_string(),
        c: CType::HandleId,
        mode: ForeignMode::In,
        ty: named(&name),
      }],
      ret: CType::Bool,
      ret_ty: Some(named("boolean")),
      through: false,
      span,
    });
    let taken = self.exprs.alloc(Expr::Function {
      name: Some("taken".to_string()),
      type_params: Vec::new(),
      params: vec!["self".to_string()],
      param_types: vec![None],
      defaults: Vec::new(),
      ret: Some(named("boolean")),
      body,
      ast: ty.as_function(),
    });
    vec![
      Stmt::StructDef {
        name: name.clone(),
        pub_vis: false,
        opaque: true,
        type_params: Vec::new(),
        c_layout: None,
        fields: vec![StructField {
          name: "handle".to_string(),
          ty: named("u64"),
          default: None,
        }],
      },
      Stmt::TraitDef {
        name: trait_name.clone(),
        methods: vec![TraitMethodSig {
          name: "taken".to_string(),
          params: vec!["self".to_string()],
          param_types: vec![None],
          defaults: Vec::new(),
          ret: Some(named("boolean")),
        }],
        pub_vis: true,
      },
      Stmt::ImplDef {
        trait_name,
        for_type: name,
        methods: vec![ImplMethod {
          name: "taken".to_string(),
          value: taken,
        }],
      },
    ]
  }

  /// `type Name = f(params): Type`: a C function pointer's type. `opaque struct Name {
  /// address: u64 }`, which only C gives, and `call(params)`, calling the function it points
  /// to as a C function of that signature is called, in `unsafe`.
  fn lower_c_function_type(
    &mut self,
    name: &str,
    signature: ast::stmt::ExternFunction,
    library: Option<String>,
    span: TextRange,
  ) -> Vec<Stmt> {
    let named = |n: &str| TypeExpr::Named {
      path: vec![n.to_string()],
      args: Vec::new(),
      span,
    };
    let Some(Stmt::FunctionDef { value, .. }) =
      self.lower_extern_function(signature, library, Some(name))
    else {
      return Vec::new();
    };
    let (params, param_types, ret) = match self.get_expr(&value) {
      Expr::Function {
        params,
        param_types,
        ret,
        ..
      } => (params.clone(), param_types.clone(), ret.clone()),
      _ => return Vec::new(),
    };
    let blocks = self.own_traits.entry(name.to_string()).or_default();
    *blocks += 1;
    let trait_name = own_trait(name, *blocks);
    vec![
      Stmt::StructDef {
        name: name.to_string(),
        pub_vis: false,
        opaque: true,
        type_params: Vec::new(),
        c_layout: None,
        fields: vec![StructField {
          name: "address".to_string(),
          ty: named("u64"),
          default: None,
        }],
      },
      Stmt::TraitDef {
        name: trait_name.clone(),
        methods: vec![TraitMethodSig {
          name: "call".to_string(),
          params,
          param_types,
          defaults: Vec::new(),
          ret,
        }],
        pub_vis: true,
      },
      Stmt::ImplDef {
        trait_name,
        for_type: name.to_string(),
        methods: vec![ImplMethod {
          name: "call".to_string(),
          value,
        }],
      },
    ]
  }

  /// `f name(params): Type` in an `extern` block: a function whose body is the call.
  ///
  /// With `pointer`, it's the signature of the C function pointer type of that name
  /// (`type Name = f(...)`): its `call` method is made instead, calling through `self`.
  fn lower_extern_function(
    &mut self,
    item: ast::stmt::ExternFunction,
    library: Option<String>,
    pointer: Option<&str>,
  ) -> Option<Stmt> {
    let ast = item.function();
    let name = match pointer {
      Some(name) => name.to_string(),
      None => ast.name().map(|n| n.text().to_string())?,
    };
    let params: Vec<String> = ast.params().map(|p| p.text().to_string()).collect();
    let param_types: Vec<Option<TypeExpr>> = ast
      .param_types()
      .into_iter()
      .map(|t| t.map(|t| TypeExpr::lower(Some(t))))
      .collect();
    let modes = item.modes();
    let ret = ast.return_type().map(|t| TypeExpr::lower(Some(t)));
    let mut ok = true;
    let mut foreign = Vec::new();
    let (mut own_params, mut own_types) = (Vec::new(), Vec::new());
    let mut contexts = Vec::new();
    for (i, (param, ty)) in params.iter().zip(&param_types).enumerate() {
      let written = modes.get(i).cloned().flatten();
      let mode = match &written {
        None => ForeignMode::In,
        Some((word, _)) if word == "out" => ForeignMode::Out,
        Some((word, _)) if word == "keep" => ForeignMode::In,
        Some(_) => ForeignMode::Take,
      };
      let keep = written.as_ref().is_some_and(|(word, _)| word == "keep");
      let Some(ty) = ty else {
        ok = false;
        self.foreign_problems.push(ForeignProblem {
          span: item.span(),
          message: format!(
            "parameter `{}` of `{}` needs a type, the C one it is",
            param, name
          ),
          label: "a C function's parameters are written with their types".to_string(),
        });
        continue;
      };
      let is_callback = matches!(ty, TypeExpr::CFunction { .. });
      // A mode that isn't for what it's on.
      let misplaced = match &written {
        Some((word, span)) if word == "keep" && !is_callback => Some((
          *span,
          format!(
            "`keep` on parameter `{}` of `{}`, which isn't a C function pointer",
            param, name
          ),
          "`keep` is for an `extern f(...)` that C holds on to after the call",
        )),
        Some((word, span)) if word != "keep" && (is_callback || ty.is_context()) => Some((
          *span,
          format!("`{}` on parameter `{}` of `{}`", word, param, name),
          if is_callback {
            "a C function pointer is given, not taken or filled in"
          } else {
            "`context` is given by Duckstruct, not taken or filled in"
          },
        )),
        Some((word, span)) if word == "keep" && ty.is_context() => Some((
          *span,
          format!("`keep` on parameter `{}` of `{}`", param, name),
          "`keep` goes on the `extern f(...)` that takes the `context`",
        )),
        _ => None,
      };
      if let Some((span, message, label)) = misplaced {
        ok = false;
        self.foreign_problems.push(ForeignProblem {
          span,
          message,
          label: label.to_string(),
        });
        continue;
      }
      // The pointer C hands back to a callback: Duckstruct gives it, not the caller.
      if ty.is_context() {
        contexts.push(ty.span().unwrap_or(item.span()));
        foreign.push(ForeignParam {
          name: param.clone(),
          c: CType::Context,
          mode,
          ty: ty.clone(),
        });
        continue;
      }
      if is_callback {
        match self.callback_sig(ty, keep, param, &name) {
          Ok(index) => {
            own_params.push(param.clone());
            own_types.push(ty.c_function_as_function());
            foreign.push(ForeignParam {
              name: param.clone(),
              c: CType::Callback(index),
              mode,
              ty: ty.clone(),
            });
          }
          Err((span, message, label)) => {
            ok = false;
            self.foreign_problems.push(ForeignProblem {
              span,
              message,
              label,
            });
          }
        }
        continue;
      }
      let c = match self.c_type(ty, mode != ForeignMode::Out) {
        Ok(c) => c,
        Err(why) => {
          ok = false;
          let message = match mode {
            ForeignMode::Out => format!(
              "`out` parameter `{}` of `{}` can't come back from C: {}",
              param, name, why
            ),
            _ => format!(
              "parameter `{}` of `{}` can't cross into C: {}",
              param, name, why
            ),
          };
          self.foreign_problems.push(ForeignProblem {
            span: ty.span().unwrap_or(item.span()),
            message,
            label: "not a C type".to_string(),
          });
          continue;
        }
      };
      let fits = match mode {
        ForeignMode::In => true,
        ForeignMode::Take => c == CType::Handle,
        ForeignMode::Out => matches!(
          c,
          CType::Num(_)
            | CType::Bool
            | CType::OptionalHandle
            | CType::OptionalPtr
            | CType::OptionalText
            | CType::Struct
        ),
      };
      if !fits {
        ok = false;
        let span = written.as_ref().map_or(item.span(), |(_, span)| *span);
        let (message, label) = match mode {
          ForeignMode::Take => (
            format!(
              "`take` on parameter `{}` of `{}`, which isn't a handle",
              param, name
            ),
            "`take` is for a `type` of an `extern` block, which the function frees or closes",
          ),
          _ => (
            format!("parameter `{}` of `{}` can't be an `out`", param, name),
            "an `out` is a number, a `boolean`, or an `Option` of a `type`, a `Ptr` or a `string`: C can leave it NULL",
          ),
        };
        self.foreign_problems.push(ForeignProblem {
          span,
          message,
          label: label.to_string(),
        });
        continue;
      }
      if mode != ForeignMode::Out {
        own_params.push(param.clone());
        own_types.push(Some(ty.clone()));
      }
      foreign.push(ForeignParam {
        name: param.clone(),
        c,
        mode,
        ty: ty.clone(),
      });
    }
    // A `context` is for one callback that takes it, and one that takes it needs one.
    let taking: Vec<&ForeignParam> = foreign
      .iter()
      .filter(|p| matches!(p.c, CType::Callback(i) if self.callbacks[i as usize].has_context()))
      .collect();
    let problem = match (contexts.as_slice(), taking.as_slice()) {
      ([_, second, ..], _) => Some((
        *second,
        format!("`{}` has two `context` parameters", name),
        "C hands one callback back its captures: one `context` is for it",
      )),
      ([_], [_, second, ..]) => Some((
        second.ty.span().unwrap_or(item.span()),
        format!(
          "`{}` has two C function pointers taking its one `context`",
          name
        ),
        "a `context` is one callback's captures",
      )),
      ([at], []) => Some((
        *at,
        format!(
          "`{}` has a `context` that no C function pointer of it takes",
          name
        ),
        "a `context` is for an `extern f(..., context)` parameter's captures",
      )),
      ([], [callback, ..]) => Some((
        callback.ty.span().unwrap_or(item.span()),
        format!(
          "parameter `{}` of `{}` takes a `context` the function doesn't",
          callback.name, name
        ),
        "the C function needs a `context` parameter too, for C to hand back",
      )),
      _ => None,
    };
    if let Some((span, message, label)) = problem {
      self.foreign_problems.push(ForeignProblem {
        span,
        message,
        label: label.to_string(),
      });
      return None;
    }
    let symbol = match item.symbol() {
      None => name.clone(),
      Some((symbol, span)) => {
        let mut chars = symbol.chars();
        let identifier = chars
          .next()
          .is_some_and(|c| c == '_' || c.is_ascii_alphabetic())
          && chars.all(|c| c == '_' || c.is_ascii_alphanumeric());
        if !identifier {
          self.foreign_problems.push(ForeignProblem {
            span,
            message: format!("`{}` isn't a C function's name", symbol),
            label: "a C name is letters, digits and `_`, not starting with a digit".to_string(),
          });
          return None;
        }
        symbol
      }
    };
    // The runtime's own functions are its business: declared differently, one could break
    // what it keeps.
    if symbol.starts_with("ds_") && !self.lowering_prelude {
      self.foreign_problems.push(ForeignProblem {
        span: item.symbol().map_or(item.span(), |(_, span)| span),
        message: format!("`{}` is a function of Duckstruct's runtime", symbol),
        label: "a C name starting `ds_` is the runtime's own".to_string(),
      });
      return None;
    }
    // A string or bytes the prelude's runtime functions make themselves.
    let made = match symbol.as_str() {
      "ds_ffi_text_n" if self.lowering_prelude => Some(CType::MadeText),
      "ds_ffi_bytes_n" | "ds_ffi_zeroed" if self.lowering_prelude => Some(CType::MadeBytes),
      _ => None,
    };
    let ret_c = match (&ret, made) {
      (_, Some(made)) => Some(made),
      (None, None) => Some(CType::Nothing),
      (Some(ty), None) => match self.c_type(ty, false) {
        Ok(CType::Struct) => {
          self.foreign_problems.push(ForeignProblem {
            span: ty.span().unwrap_or(item.span()),
            message: format!(
              "`{}` gives a C struct by value, which Duckstruct can't take",
              name
            ),
            label: "a struct C gives back by value".to_string(),
          });
          None
        }
        Ok(c) => Some(c),
        Err(why) => {
          self.foreign_problems.push(ForeignProblem {
            span: ty.span().unwrap_or(item.span()),
            message: format!("what `{}` gives can't come back from C: {}", name, why),
            label: "not a C type".to_string(),
          });
          None
        }
      },
    };
    let (true, Some(ret_c)) = (ok, ret_c) else {
      return None;
    };
    let outs = foreign.iter().any(|p| p.mode == ForeignMode::Out);
    // Through a pointer, the function's first parameter is the pointer: `self`.
    if pointer.is_some() {
      own_params.insert(0, "self".to_string());
      own_types.insert(0, None);
    }
    let body = self.exprs.alloc(Expr::Foreign {
      symbol,
      library,
      params: foreign,
      ret: ret_c,
      ret_ty: ret.clone(),
      through: pointer.is_some(),
      span: item.span(),
    });
    let name = match pointer {
      Some(_) => "call".to_string(),
      None => name,
    };
    let value = self.exprs.alloc(Expr::Function {
      name: Some(name.clone()),
      type_params: Vec::new(),
      params: own_params,
      param_types: own_types,
      defaults: Vec::new(),
      // With `out`s, what it gives is a tuple of the result and them.
      ret: if outs { None } else { ret },
      body,
      ast,
    });
    Some(Stmt::FunctionDef {
      name,
      value,
      pub_vis: false,
    })
  }

  /// The signature of `ty`, an `extern f(...)` type of parameter `param` of the C function
  /// `function`, registered for `CType::Callback`; or where and what's wrong with it.
  fn callback_sig(
    &mut self,
    ty: &TypeExpr,
    keep: bool,
    param: &str,
    function: &str,
  ) -> Result<u32, (TextRange, String, String)> {
    let TypeExpr::CFunction { params, ret, span } = ty else {
      return Err((
        ty.span().unwrap_or_default(),
        format!(
          "parameter `{}` of `{}` isn't a C function pointer",
          param, function
        ),
        "not an `extern f(...)`".to_string(),
      ));
    };
    let mut cs = Vec::with_capacity(params.len());
    for p in params {
      if p.is_context() {
        if cs.contains(&CType::Context) {
          return Err((
            p.span().unwrap_or(*span),
            format!("the C function pointer `{}` takes two `context`s", param),
            "C hands a callback back one".to_string(),
          ));
        }
        cs.push(CType::Context);
        continue;
      }
      let at = p.span().unwrap_or(*span);
      match self.c_type(p, false) {
        Ok(
          c @ (CType::Num(_)
          | CType::Bool
          | CType::Text
          | CType::OptionalText
          | CType::Ptr
          | CType::OptionalPtr
          | CType::Struct),
        ) => cs.push(c),
        Ok(CType::Handle | CType::OptionalHandle) => {
          return Err((
            at,
            format!(
              "the C function pointer `{}` is given a handle, which C would give again",
              param
            ),
            "take a `Ptr` to the `type` instead: the handle C gave first is the one to use"
              .to_string(),
          ))
        }
        Ok(_) => {
          return Err((
            at,
            format!("C can't give the callback `{}` this", param),
            "a callback is given numbers, `boolean`s, `string`s, `Ptr`s and C structs".to_string(),
          ))
        }
        Err(why) => {
          return Err((
            at,
            format!("C can't give the callback `{}` this: {}", param, why),
            "not a C type".to_string(),
          ))
        }
      }
    }
    let ret_c = match ret {
      None => CType::Nothing,
      Some(t) => {
        let at = t.span().unwrap_or(*span);
        match self.c_type(t, true) {
          Ok(c @ (CType::Num(_) | CType::Bool | CType::Ptr | CType::OptionalPtr)) => c,
          Ok(CType::Str) => {
            return Err((
              at,
              format!("the callback `{}` would give C a `string`", param),
              "it'd be gone when the callback returns: give a `Ptr<u8>` that C frees".to_string(),
            ))
          }
          Ok(_) => {
            return Err((
              at,
              format!("the callback `{}` can't give C this", param),
              "a callback gives a number, a `boolean` or a `Ptr`".to_string(),
            ))
          }
          Err(why) => {
            return Err((
              at,
              format!("the callback `{}` can't give C this: {}", param, why),
              "not a C type".to_string(),
            ))
          }
        }
      }
    };
    self.callbacks.push(crate::expr::CallbackSig {
      params: cs,
      param_types: params.clone(),
      ret: ret_c,
      ret_type: ret.as_deref().cloned(),
      keep,
    });
    Ok((self.callbacks.len() - 1) as u32)
  }

  /// The functions C calls by their names (`export f`).
  pub fn exports(&self) -> &[ExportSig] {
    &self.exports
  }

  /// `export f name(params): R`: a function C calls by `name`. Each parameter is what C
  /// gives, as a callback's is, and it gives C a number, a `boolean`, a `Ptr`, or a string
  /// C frees. What can't cross is reported, and the export left out (the function stays).
  fn lower_export(
    &mut self,
    ast: &ast::stmt::FunctionDef,
    name: &str,
    value: DatabaseIdx,
    span: TextRange,
  ) {
    let problem = |this: &mut Self, at: TextRange, message: String, label: &str| {
      this.foreign_problems.push(ForeignProblem {
        span: at,
        message,
        label: label.to_string(),
      });
    };
    if !ast.at_top_level() {
      problem(
        self,
        span,
        format!("`{}` is exported inside a block", name),
        "C can only call a function of a file's top level",
      );
      return;
    }
    if ast.has_type_params() {
      problem(
        self,
        ast.name_span(),
        format!("the exported function `{}` has type parameters", name),
        "C calls one function, with its types written",
      );
      return;
    }
    if name == "main" || name.starts_with("ds_") || name.starts_with("f_") {
      problem(
        self,
        ast.name_span(),
        format!("`{}` can't be exported by that name", name),
        "`main`, and names starting `ds_` or `f_`, are the program's own",
      );
      return;
    }
    if self.exports[self.exports_from..]
      .iter()
      .any(|e| e.name == name)
    {
      problem(
        self,
        ast.name_span(),
        format!("`{}` is exported twice", name),
        "C has one function of each name",
      );
      return;
    }
    // The types it takes have no `_free`: it can be called that.
    let takes: Vec<String> = taken_types(ast)
      .iter()
      .filter_map(|t| {
        let ty = TypeExpr::Named {
          path: vec![t.clone()],
          args: Vec::new(),
          span: TextRange::default(),
        };
        self.export_handle(&ty).map(|h| h.ty)
      })
      .collect();
    if self.export_types[self.export_types_from..]
      .iter()
      .any(|t| t.c_name == name || (t.free_name() == name && !takes.contains(&t.ty)))
    {
      problem(
        self,
        ast.name_span(),
        format!(
          "`{}` is already the name of an exported type's C function or type",
          name
        ),
        "C has one name for each",
      );
      return;
    }
    let mut params = Vec::new();
    let mut fine = true;
    let tokens: Vec<_> = ast.params().collect();
    let modes = ast.modes();
    for (i, ((param, token), ty)) in tokens
      .iter()
      .map(|t| t.text().to_string())
      .zip(&tokens)
      .zip(ast.param_types())
      .enumerate()
    {
      let out = matches!(modes.get(i), Some(Some((m, _))) if m == "out");
      let take = matches!(modes.get(i), Some(Some((m, _))) if m == "take");
      if token.kind() != syntax::SyntaxKind::Identifier {
        problem(
          self,
          token.text_range(),
          format!(
            "a parameter of the exported function `{}` is a pattern",
            name
          ),
          "C's header says its name: give it one, and take it apart in the body",
        );
        fine = false;
        continue;
      }
      let Some(ty) = ty.map(|t| TypeExpr::lower(Some(t))) else {
        problem(
          self,
          token.text_range(),
          format!(
            "parameter `{}` of the exported function `{}` has no type",
            param, name
          ),
          "C says what it gives: write its C type (`i32`, `string`, ...)",
        );
        fine = false;
        continue;
      };
      let at = ty.span().unwrap_or(token.text_range());
      // A Duckstruct value C holds (`export type`), in or out.
      if let Some(handle) = self.export_handle(&ty) {
        params.push(ExportParam {
          c: if handle.optional {
            CType::OptionalPtr
          } else {
            CType::Ptr
          },
          name: param,
          ty,
          out,
          handle: Some(handle),
          bytes: None,
          take,
        });
        continue;
      }
      // Only a handle, or a string the library gave, is given back to let go of.
      if take {
        match self.c_type(&ty, false) {
          Ok(c @ (CType::Text | CType::OptionalText)) => params.push(ExportParam {
            name: param,
            ty,
            c,
            out,
            handle: None,
            bytes: None,
            take,
          }),
          _ => {
            problem(
              self,
              at,
              format!(
                "`take` parameter `{}` of the exported function `{}`: C gives back only what it lets go of",
                param, name
              ),
              "take an exported type, or a `string` this library gave C",
            );
            fine = false;
          }
        }
        continue;
      }
      // Bytes (docs/design/ffi.md, phase 4d): a pointer and a length, copied.
      if let Some(optional) = export_bytes(&ty) {
        params.push(ExportParam {
          name: param,
          ty,
          c: CType::Bytes,
          out,
          handle: None,
          bytes: Some(optional),
          take,
        });
        continue;
      }
      if out {
        match self.export_result(&ty, name) {
          Ok(c) => params.push(ExportParam {
            name: param,
            ty,
            c,
            out,
            handle: None,
            bytes: None,
            take,
          }),
          Err((message, label)) => {
            problem(
              self,
              at,
              format!("`out` parameter `{}`: {}", param, message),
              &label,
            );
            fine = false;
          }
        }
        continue;
      }
      match self.c_type(&ty, false) {
        Ok(
          c @ (CType::Num(_)
          | CType::Bool
          | CType::Text
          | CType::OptionalText
          | CType::Ptr
          | CType::OptionalPtr
          | CType::Struct),
        ) => params.push(ExportParam {
          name: param,
          ty,
          c,
          out,
          handle: None,
          bytes: None,
          take,
        }),
        Ok(CType::Handle | CType::OptionalHandle) => {
          problem(
            self,
            at,
            format!(
              "parameter `{}` of the exported function `{}` is a handle, which C would give again",
              param, name
            ),
            "take a `Ptr` to the `type` instead: the handle C gave first is the one to use",
          );
          fine = false;
        }
        Ok(_) => {
          problem(
            self,
            at,
            format!("C can't give the exported function `{}` this", name),
            "an exported function is given numbers, `boolean`s, `string`s, `Ptr`s, C structs and exported types",
          );
          fine = false;
        }
        Err(why) => {
          problem(
            self,
            at,
            format!(
              "parameter `{}` of the exported function `{}` can't come from C: {}",
              param, name, why
            ),
            "not a C type",
          );
          fine = false;
        }
      }
    }
    // One that awaits gives a `Task<T>`; C's call is done once it is, and gets the `T`.
    let ret_type = ast
      .return_type()
      .map(|t| TypeExpr::lower(Some(t)))
      .map(|t| match t {
        TypeExpr::Named { path, mut args, .. }
          if path.len() == 1 && path[0] == "Task" && args.len() == 1 =>
        {
          args.remove(0)
        }
        other => other,
      });
    let mut ret_handle = None;
    let ret_bytes = ret_type.as_ref().and_then(export_bytes);
    let ret = match &ret_type {
      None => CType::Nothing,
      Some(_) if ret_bytes.is_some() => CType::Bytes,
      Some(ty) => match self.export_handle(ty) {
        Some(handle) => {
          let c = if handle.optional {
            CType::OptionalPtr
          } else {
            CType::Ptr
          };
          ret_handle = Some(handle);
          c
        }
        None => match self.export_result(ty, name) {
          Ok(c) => c,
          Err((message, label)) => {
            problem(self, ty.span().unwrap_or(ast.name_span()), message, &label);
            fine = false;
            CType::Nothing
          }
        },
      },
    };
    // Each length bytes add is a parameter of its own, which can't be one already there.
    let lengths = params
      .iter()
      .zip(&tokens)
      .filter(|(p, _)| p.bytes.is_some())
      .map(|(p, token)| {
        (
          format!("{}_len", p.name),
          p.name.clone(),
          token.text_range(),
        )
      })
      .chain(ret_bytes.map(|_| {
        let at = ret_type
          .as_ref()
          .and_then(TypeExpr::span)
          .unwrap_or(ast.name_span());
        (RESULT_LEN.to_string(), "the result".to_string(), at)
      }));
    let mut seen: Vec<String> = params.iter().map(|p| p.name.clone()).collect();
    for (length, of, at) in lengths.collect::<Vec<_>>() {
      if seen.contains(&length) {
        let message = if of == "the result" {
          format!(
            "`{}` gives C the length of its result through `{}`, which is already a parameter",
            name, length
          )
        } else {
          format!(
            "C gives `{}` the length of `{}` as `{}`, which is already a parameter",
            name, of, length
          )
        };
        problem(
          self,
          at,
          message,
          &format!("rename the parameter `{}`", length),
        );
        fine = false;
      }
      seen.push(length);
    }
    if fine {
      self.exports.push(ExportSig {
        name: name.to_string(),
        value,
        params,
        ret,
        ret_type,
        ret_handle,
        ret_bytes,
        span,
        module: self.export_module.clone(),
      });
    }
  }

  /// The file's `export f`s (docs/design/ffi.md, phase 4), lowered with `names`, what its
  /// own names mean in the linked program (empty for a file on its own), as the file's
  /// `extern` declarations still are. `module` is the file's, `None` for the program's.
  /// Its exported types are named as they're linked first, so a handle is one type
  /// wherever it's named.
  pub(crate) fn lower_pending_exports(
    &mut self,
    module: Option<&str>,
    names: data_structures::FxHashMap<String, String>,
  ) {
    for t in &mut self.export_types[self.export_types_from..] {
      if let Some(linked) = names.get(&t.ty) {
        t.ty = linked.clone();
      }
    }
    self.export_names = names;
    self.export_module = module.map(str::to_string);
    for (ast, name, value, span) in std::mem::take(&mut self.pending_exports) {
      self.lower_export(&ast, &name, value, span);
    }
    self.export_names.clear();
    self.export_module = None;
  }

  /// What `ty`, an exported function's result or `out`, gives C: a number, a `boolean`, a
  /// `Ptr`, or a string C frees (`Str`, or `OptionalText` when it may be NULL). Else why not.
  fn export_result(&self, ty: &TypeExpr, name: &str) -> Result<CType, (String, String)> {
    // A string it gives is a copy C frees: `Str` for `string`, `OptionalText` for
    // `Option<string>`, which may be NULL.
    if matches!(self.c_type(ty, false), Ok(CType::OptionalText)) {
      return Ok(CType::OptionalText);
    }
    match self.c_type(ty, true) {
      Ok(c @ (CType::Num(_) | CType::Bool | CType::Ptr | CType::OptionalPtr | CType::Str)) => Ok(c),
      Ok(CType::Handle | CType::OptionalHandle) => Err((
        format!("the exported function `{}` would give C a handle", name),
        "a handle is the program's own: give C a `Ptr` it can keep".to_string(),
      )),
      Ok(_) => Err((
        format!("the exported function `{}` can't give C this", name),
        "an exported function gives a number, a `boolean`, a `string`, a `Ptr` or an exported type"
          .to_string(),
      )),
      Err(why) => Err((
        format!(
          "what the exported function `{}` gives can't cross into C: {}",
          name, why
        ),
        "not a C type".to_string(),
      )),
    }
  }

  /// `ty` as a Duckstruct value C holds, when it's an exported type (`export type`) or an
  /// `Option` of one.
  fn export_handle(&self, ty: &TypeExpr) -> Option<ExportHandle> {
    let TypeExpr::Named { path, args, .. } = ty else {
      return None;
    };
    let (name, optional) = match (path.as_slice(), args.as_slice()) {
      ([name], []) => (name, false),
      ([option], [TypeExpr::Named { path, args, .. }])
        if option == "Option" && path.len() == 1 && args.is_empty() =>
      {
        (&path[0], true)
      }
      _ => return None,
    };
    let linked = self.export_names.get(name).unwrap_or(name);
    let exported = self.export_types.iter().find(|t| &t.ty == linked)?;
    Some(ExportHandle {
      c_name: exported.c_name.clone(),
      ty: exported.ty.clone(),
      optional,
    })
  }

  /// `export type c_name = Type` (docs/design/ffi.md, phase 4b): each a struct `root`
  /// defines, exported once, under a name nothing else C sees has. What's wrong is reported,
  /// and that one left out.
  fn read_export_types(&mut self, root: &ast::Root) {
    let mut structs: Vec<String> = Vec::new();
    let mut c_structs: Vec<String> = Vec::new();
    let mut functions: Vec<String> = Vec::new();
    // Structs an export of the file takes: those have no `_free`, so its name is free.
    let mut taken: Vec<String> = Vec::new();
    for stmt in root.stmts() {
      if let ast::Stmt::FunctionDef(def) = &stmt {
        if def.export().is_some() {
          taken.extend(taken_types(def));
        }
      }
      match stmt {
        ast::Stmt::StructDef(def) => structs.extend(def.name().map(|n| n.text().to_string())),
        ast::Stmt::Extern(block) => c_structs.extend(
          block
            .structs()
            .filter_map(|s| s.name().map(|n| n.text().to_string())),
        ),
        ast::Stmt::FunctionDef(def) if def.export().is_some() => {
          functions.extend(def.name().map(|n| n.text().to_string()))
        }
        _ => {}
      }
    }
    for stmt in root.stmts() {
      let ast::Stmt::ExportType(export) = stmt else {
        continue;
      };
      let Some(c_name) = export.name().map(|n| n.text().to_string()) else {
        continue;
      };
      let ty = export.ty().map(|t| TypeExpr::lower(Some(t)));
      let at = ty
        .as_ref()
        .and_then(TypeExpr::span)
        .unwrap_or(export.span());
      let mut problem = |message: String, label: &str| {
        self.foreign_problems.push(ForeignProblem {
          span: at,
          message,
          label: label.to_string(),
        });
      };
      let name = match &ty {
        Some(TypeExpr::Named { path, args, .. }) if path.len() == 1 && args.is_empty() => {
          path[0].clone()
        }
        _ => {
          problem(
            format!("`{}` isn't a struct C can hold", c_name),
            "export a struct of this file, by its name",
          );
          continue;
        }
      };
      if c_structs.contains(&name) {
        problem(
          format!("`{}` is a C struct: it crosses as itself", name),
          "export a Duckstruct struct, which C holds by a handle",
        );
        continue;
      }
      if !structs.contains(&name) {
        problem(
          format!("`{}` isn't a struct of this file", name),
          "export a struct this file defines",
        );
        continue;
      }
      let sig = ExportTypeSig {
        c_name: c_name.clone(),
        ty: name.clone(),
        span: export.span(),
      };
      if self.export_types[self.export_types_from..]
        .iter()
        .any(|t| t.ty == name)
      {
        problem(
          format!("`{}` is exported twice", name),
          "C holds a struct by one name",
        );
        continue;
      }
      let free = sig.free_name();
      let taken_here = |n: &String| taken.contains(n);
      let taken = |n: &String| {
        functions.contains(n)
          || self.export_types[self.export_types_from..]
            .iter()
            .any(|t| &t.c_name == n || &t.free_name() == n)
      };
      if taken(&c_name) || (!taken_here(&name) && taken(&free)) {
        problem(
          format!("`{}` or `{}` is already a name C sees", c_name, free),
          "C has one name for each",
        );
        continue;
      }
      if c_name.starts_with("ds_") || c_name.starts_with("f_") || c_name == "main" {
        problem(
          format!("`{}` can't be exported by that name", c_name),
          "`main`, and names starting `ds_` or `f_`, are the program's own",
        );
        continue;
      }
      self.export_types.push(sig);
    }
  }

  /// The types C holds as handles (`export type`), in the order they're written.
  pub fn export_types(&self) -> &[ExportTypeSig] {
    &self.export_types
  }

  /// The exports that take a handle of the exported type `ty` (as it's linked): how C lets
  /// go of one. None, and the type has its `_free`.
  pub fn takers_of(&self, ty: &str) -> Vec<&str> {
    self
      .exports
      .iter()
      .filter(|e| {
        e.params
          .iter()
          .any(|p| p.take && p.handle.as_ref().is_some_and(|h| h.ty == ty))
      })
      .map(|e| e.name.as_str())
      .collect()
  }

  /// The exported types with a generated `_free`: those no export takes.
  pub fn freed_types(&self) -> Vec<&ExportTypeSig> {
    self
      .export_types
      .iter()
      .filter(|t| self.takers_of(&t.ty).is_empty())
      .collect()
  }

  /// The function C lets go of a handle of the exported type `ty` with: the first export
  /// that takes one, else its `_free`.
  pub fn letting_go_of(&self, ty: &ExportTypeSig) -> String {
    match self.takers_of(&ty.ty).first() {
      Some(taker) => taker.to_string(),
      None => ty.free_name(),
    }
  }

  /// The export that frees a string this library gave C (`take string`), if there's one.
  pub fn string_taker(&self) -> Option<&str> {
    self
      .exports
      .iter()
      .find(|e| e.params.iter().any(|p| p.take && p.handle.is_none()))
      .map(|e| e.name.as_str())
  }

  /// The signature of the C function pointer `CType::Callback(index)` is.
  pub fn callback(&self, index: u32) -> &crate::expr::CallbackSig {
    &self.callbacks[index as usize]
  }

  /// `body`, as the body of a function declared to return `ret`.
  fn lower_function_body(
    &mut self,
    body: Option<ast::Expr>,
    ret: Option<&TypeExpr>,
    patterns: Vec<(String, ast::Pat, TextRange)>,
  ) -> DatabaseIdx {
    self.break_context.push(BreakContext::Function);
    self.tries_in.push(false);
    self.function_body_next = matches!(body, Some(ast::Expr::Block(_)));
    let mut body = self.lower_expr(body);
    self.function_body_next = false;
    // The names of a parameter that's a pattern are the body's first `let`s.
    for (name, pattern, span) in patterns.into_iter().rev() {
      body =
        self.start_with_pattern_lets(&name, &pattern, span, body, PatternProblem::TestInParameter);
    }
    self.break_context.pop();
    if self.tries_in.pop() == Some(true) {
      let option = matches!(ret, Some(TypeExpr::Named { path, .. }) if path.last().is_some_and(|s| s == "Option"));
      self.try_bodies.insert(body, option);
    }
    body
  }

  fn lower_binary(&mut self, ast: ast::expr::BinaryExpr) -> DatabaseIdx {
    let op = match ast.op().unwrap().kind() {
      SyntaxKind::Plus => BinaryOp::Add,
      SyntaxKind::Minus => BinaryOp::Sub,
      SyntaxKind::Asterisk => BinaryOp::Mul,
      SyntaxKind::ForwardSlash => BinaryOp::Div,
      SyntaxKind::Percent => BinaryOp::Rem,
      SyntaxKind::Ampersand => BinaryOp::BitAnd,
      SyntaxKind::Pipe => BinaryOp::BitOr,
      SyntaxKind::Caret => BinaryOp::BitXor,
      SyntaxKind::ShiftLeft => BinaryOp::Shl,
      SyntaxKind::ShiftRight => BinaryOp::Shr,
      SyntaxKind::DoubleEquals => BinaryOp::Eq,
      SyntaxKind::NotEquals => BinaryOp::Neq,
      SyntaxKind::LessThan => BinaryOp::Lt,
      SyntaxKind::LessThanOrEqual => BinaryOp::Lte,
      SyntaxKind::GreaterThan => BinaryOp::Gt,
      SyntaxKind::GreaterThanOrEqual => BinaryOp::Gte,
      SyntaxKind::And => BinaryOp::And,
      SyntaxKind::Or => BinaryOp::Or,
      _ => unreachable!(),
    };
    let lhs = self.lower_expr(ast.lhs());
    let rhs = self.lower_expr(ast.rhs());
    let expr = Expr::Binary { op, lhs, rhs, ast };
    self.exprs.alloc(expr)
  }

  fn lower_unary(&mut self, ast: ast::expr::UnaryExpr) -> DatabaseIdx {
    let op = match ast.op().unwrap().kind() {
      SyntaxKind::Minus => UnaryOp::Neg,
      SyntaxKind::Bang => UnaryOp::Not,
      SyntaxKind::Tilde => UnaryOp::BitNot,
      SyntaxKind::Ellipsis => UnaryOp::Spread,
      _ => unreachable!(),
    };

    let expr = Expr::Unary {
      op,
      expr: self.lower_expr(ast.expr()),
      ast,
    };
    self.exprs.alloc(expr)
  }
}

/// `export f name(params): R` (docs/design/ffi.md, phase 4): a function C calls by `name`.
#[derive(Debug, Clone, PartialEq)]
pub struct ExportSig {
  pub name: String,
  /// The function itself.
  pub value: DatabaseIdx,
  /// Its parameters as C sees them, `out`s among them.
  pub params: Vec<ExportParam>,
  /// What it gives C: a number, a `boolean`, a `Ptr` (perhaps NULL), `Nothing`, a string
  /// C frees (`Str`, or `OptionalText` when it may be NULL), or a handle (`ret_handle`).
  pub ret: CType,
  pub ret_type: Option<TypeExpr>,
  pub ret_handle: Option<ExportHandle>,
  /// Bytes it gives (`ret` is `Bytes`), with whether they're an `Option`: a copy C frees,
  /// their length written where C's last parameter, `result_len`, says.
  pub ret_bytes: Option<bool>,
  /// `export`'s.
  pub span: TextRange,
  /// The module it's in (`lib::db`), or `None` for the entry file: where its types are
  /// named as written.
  pub module: Option<String>,
}

impl ExportSig {
  /// The C types of its parameters, as C passes them: an `out`, or a handle, is an address.
  /// Bytes are two: the address of the first, and how many (`size_t`; for an `out`, or the
  /// result's, last, where to write it).
  pub fn c_params(&self) -> Vec<CType> {
    let size = CType::Num(ast::num::NumTy::U64);
    let mut out = Vec::new();
    for p in &self.params {
      match (p.bytes, p.out) {
        (Some(_), false) => out.extend([CType::Ptr, size]),
        (Some(_), true) => out.extend([CType::Ptr, CType::Ptr]),
        (None, _) if p.out || p.handle.is_some() => out.push(CType::Ptr),
        (None, _) => out.push(p.c),
      }
    }
    if self.ret_bytes.is_some() {
      out.push(CType::Ptr);
    }
    out
  }
}

/// A parameter of an exported function.
#[derive(Debug, Clone, PartialEq)]
pub struct ExportParam {
  pub name: String,
  pub ty: TypeExpr,
  /// What C gives (as a callback's parameter is); for an `out`, what it's given back (as an
  /// export's result is). A handle's is `Ptr`, or `OptionalPtr` for an `Option` of one.
  pub c: CType,
  /// `out`: C gives where to write it, and the function gives it after its result.
  pub out: bool,
  /// A Duckstruct value C holds (`export type`).
  pub handle: Option<ExportHandle>,
  /// `bytes` (`c` is `Bytes`), with whether it's an `Option` of them: C gives a pointer and
  /// the length `name_len`, or for an `out`, where to write each.
  pub bytes: Option<bool>,
  /// `take`: C gives it back to let go of. A handle's reference C held is let go of once
  /// the function returns; a string (one this library gave C) is freed.
  pub take: bool,
}

/// The types, by the names `def` writes (`Db` for `db: take Db` or `take Option<Db>`), its
/// `take` parameters are of: an exported type C lets go of through it, which then has no
/// `_free` of its own.
pub fn taken_types(def: &ast::stmt::FunctionDef) -> Vec<String> {
  def
    .modes()
    .into_iter()
    .zip(def.param_types())
    .filter(|(m, _)| matches!(m, Some((m, _)) if m == "take"))
    .filter_map(|(_, ty)| match TypeExpr::lower(ty) {
      TypeExpr::Named { path, args, .. } => match (path.as_slice(), args.as_slice()) {
        ([name], []) => Some(name.clone()),
        ([option], [TypeExpr::Named { path, .. }]) if option == "Option" && path.len() == 1 => {
          Some(path[0].clone())
        }
        _ => None,
      },
      _ => None,
    })
    .collect()
}

/// What an exported function giving bytes calls the parameter C gives for their length.
pub const RESULT_LEN: &str = "result_len";

/// `Some(optional)` for `bytes`, and `Option<bytes>`.
fn export_bytes(ty: &TypeExpr) -> Option<bool> {
  let TypeExpr::Named { path, args, .. } = ty else {
    return None;
  };
  match (path.as_slice(), args.as_slice()) {
    ([b], []) if b == "bytes" => Some(false),
    ([o], [TypeExpr::Named { path, args, .. }])
      if o == "Option" && args.is_empty() && path.len() == 1 && path[0] == "bytes" =>
    {
      Some(true)
    }
    _ => None,
  }
}

/// A Duckstruct value C holds as a handle: of the exported type C knows as `c_name`, which
/// is `ty`, perhaps NULL (`Option<ty>`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExportHandle {
  pub c_name: String,
  pub ty: String,
  pub optional: bool,
}

/// `export type c_name = ty`: the struct `ty`, which C holds as a `c_name *` and lets go of
/// with `c_name_free`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExportTypeSig {
  pub c_name: String,
  /// The struct, as it's named in the linked program (`lib/db/Store`).
  pub ty: String,
  pub span: TextRange,
}

impl ExportTypeSig {
  /// The C function that lets go of one: `c_name_free`.
  pub fn free_name(&self) -> String {
    format!("{}_free", self.c_name)
  }
}

/// Something wrong with an `extern` block or one of its functions (docs/design/ffi.md).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ForeignProblem {
  pub span: TextRange,
  pub message: String,
  pub label: String,
}

/// Whether `root` may have a type only a C function or struct can: `extern f(..)`, or an
/// array with a length. Few files do, so it's looked for without making the tree's nodes.
fn may_have_foreign_types(root: &ast::Root) -> bool {
  use rowan::Language;
  use syntax::SyntaxKind::{ArrayType, FunctionType, Number};
  fn any(node: &rowan::GreenNodeData) -> bool {
    let mut children = node.children();
    let here = match syntax::Duckstruct::kind_from_raw(node.kind()) {
      FunctionType => node.to_string().trim_start().starts_with("extern"),
      ArrayType => children
        .filter_map(|c| c.into_token())
        .any(|t| syntax::Duckstruct::kind_from_raw(t.kind()) == Number),
      _ => return children.any(|c| c.into_node().is_some_and(any)),
    };
    here || node.children().any(|c| c.into_node().is_some_and(any))
  }
  any(&root.syntax().green())
}
