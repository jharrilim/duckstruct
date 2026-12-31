//! Generate LLVM IR from the typed HIR, through the mid-level IR (`mir`): lowering decides
//! every value's kind, which function versions exist and what folds to a constant;
//! emission translates the result to LLVM. See docs/design/mid-level-ir.md.
//!
//! Values are `f64` numbers, `i1` booleans, NUL-terminated strings, arrays (`{ ptr, i64 }`
//! on the heap), and objects and function values (LLVM structs of their fields or
//! captures). Functions get one LLVM version per combination of argument kinds, and calls
//! through function values are direct calls.

use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::path::Path;

use data_structures::{FxHashMap, FxIndexSet};
use inkwell::context::Context;
use inkwell::module::Module;
use tycheck::TyCheck;

pub use mir::WideLoops;

use crate::CodeGenerator;

mod array;
pub mod audio;
pub mod backtrace;
pub mod big;
pub mod builtins;
mod bytes_methods;
pub mod channels;
pub mod compress;
pub mod cpu;
pub mod crypto;
mod debug;
mod dot;
mod exp;
mod fetch;
pub mod ffi;
mod functions;
mod io;
mod kinds;
mod map_paths;
pub mod maps;
pub mod mbedtls;
mod mir;
mod module;
mod names;
pub mod net;
mod number_bytes;
mod parts;
mod pieces;
pub mod printers;
mod rc;
pub(crate) mod runtime;
pub mod sort;
pub mod sqlite;
mod string_methods;
pub(crate) mod strings;
pub mod tasks;
pub mod tensor;
pub mod threads;
mod unions;
mod units;
mod updates;
mod values;
pub(crate) mod vectors;
pub mod window;

pub(crate) use kinds::{FuncShape, Kind, Shape};

/// How a program is made in units (see `LlvmGenerator::with_units`).
pub struct Units {
  /// Where they're kept.
  pub cache: std::path::PathBuf,
  /// The names of the library modules it uses: the others are its own.
  pub libraries: std::collections::HashSet<String>,
  /// How many instructions an optimized program has for this, or else it's optimized whole: `None` for
  /// the usual. One that isn't optimized always is made in units.
  pub least: Option<usize>,
}

/// What a compiled program needs to be linked with, that its modules don't say.
pub struct Needs {
  /// It can make a TLS connection (`mbedtls`), rather than only use the `net` module.
  pub tls: bool,
  /// It hashes (`crypto.c`, over `mbedtls`).
  pub crypto: bool,
  /// It compresses or decompresses, or takes a checksum (`compress.c`, over zlib): not
  /// every program using `compress` does, as tar needs none of it.
  pub compress: bool,
  /// It runs a statement of SQLite's (`sqlite.c`): not every program with the `sqlite` module does, as
  /// `dataframe` has it for its rows.
  pub sqlite: bool,
  /// It uses big integers (`big.c`).
  pub big: bool,
  /// It opens windows (`window.c`), rather than only use `window`'s types.
  pub window: bool,
  /// It plays sounds (`audio.c`), rather than only read or write them.
  pub audio: bool,
  /// It hashes passwords, on `crypto.c`'s helper thread (with `net.c`).
  pub crypto_jobs: bool,
  /// It makes SHA-1s that look for collision attacks (`crypto.c`, over `sha1dc`).
  pub crypto_checked: bool,
  /// It runs functions on threads (`thread.c`, with `net.c`).
  pub threads: bool,
  /// It asks how many processors there are (`processors.c`), as `thread.c` does.
  pub processors: bool,
  /// It can cancel tasks (`cancel.c`).
  pub cancel: bool,
  /// It uses maps (`map.c`).
  pub maps: bool,
  /// It makes channels (`channel.c`).
  pub channels: bool,
  /// It sorts (`sort.c`).
  pub sort: bool,
  /// It multiplies matrices, or lays out tensors (`tensor.c`).
  pub tensor: bool,
  /// It writes floats as text, or reads JSON's (`number.c`).
  pub numbers: bool,
  /// It asks which processor it's on (`cpu.c`).
  pub cpu: bool,
  /// It runs tests (`testing.c`).
  pub testing: bool,
  /// It can start other programs (`process.c`).
  pub process: bool,
  /// It catches, ignores or sends signals (`signals.c`).
  pub signals: bool,
  /// It can open a WebSocket (`websocket.c`).
  pub websocket: bool,
  /// It uses the `file` module's folders and paths (`files.c`).
  pub files: bool,
  /// Whether it calls `hid.c`'s functions, for the `hid` module.
  pub hid: bool,
  /// And `usb.c`'s, for the `usb` module.
  pub usb: bool,
  /// It asks about the system or the user (`system.c`).
  pub system: bool,
  /// It asks the terminal for raw mode or its size (`term.c`).
  pub term: bool,
  /// It waits on sockets or timers: the `net` runtime (`net.c`), which calls back into the
  /// program, which then defines what it calls. A program can use a module that uses
  /// `net` (`http`'s `text`) without either.
  pub net: bool,
  /// It can fail at run time, and print a backtrace (`backtrace.c`).
  pub backtrace: bool,
  /// It takes text from a C function it declares (`ffi.c`).
  pub ffi: bool,
  /// It's built with debug info, which the C it's linked with is to have too.
  pub debug_info: bool,
  /// What it's instrumented for, which the C it's linked with is to be too: `clang`'s name for the
  /// sanitizer.
  pub sanitizer: Option<&'static str>,
  /// The objects its functions are in, when they're kept apart from the program's own
  /// object (see `pieces` and `parts`): to link ahead of it, in this order.
  pub objects: Vec<std::path::PathBuf>,
  /// Those of `objects` that are this build's alone, to remove once it's linked. The others are
  /// in the function cache.
  pub own_objects: Vec<std::path::PathBuf>,
}

pub struct LlvmGenerator<'tycheck> {
  tycheck: &'tycheck TyCheck,
  /// External (stdlib) function names -> param count. These get declared, not defined.
  external_functions: HashMap<String, usize>,
  /// Object layouts seen so far; `Kind::Object(i)` refers to `shapes[i]`.
  shapes: RefCell<FxIndexSet<Shape>>,
  /// Function values seen so far; `Kind::Func(i)` refers to `func_shapes[i]`.
  func_shapes: RefCell<FxIndexSet<FuncShape>>,
  /// Array element kinds seen so far; `Kind::Array(i)` holds `arrays[i]`, `None` for an
  /// empty array whose element kind isn't known (`[]`).
  arrays: RefCell<FxIndexSet<Option<Kind>>>,
  /// The kinds of maps' keys and values seen so far; `Kind::Map(i)` holds `maps[i]`, `None`
  /// for an empty map whose kinds aren't known (`[:]`).
  maps: RefCell<FxIndexSet<Option<(Kind, Kind)>>>,
  /// Unions seen so far; `Kind::Union(i)` has the member kinds `unions[i]`.
  unions: RefCell<FxIndexSet<Vec<Kind>>>,
  /// What `Kind::Union(i)` has after its tag, for those that were asked about.
  union_slots: RefCell<HashMap<usize, Vec<unions::Slot>>>,
  /// Task result kinds seen so far; `Kind::Task(i)` gives a `tasks[i]`.
  tasks: RefCell<FxIndexSet<Kind>>,
  /// What channels carry, seen so far; `Kind::Channel(i)` carries `channels[i]`.
  channels: RefCell<FxIndexSet<Option<Kind>>>,
  /// The kinds of struct types that were asked about, by [`kinds::instance_name`]: a program asks about the
  /// same ones again and again, and each is worked out from all the structs in it.
  instance_kinds: RefCell<FxHashMap<String, Kind>>,
  /// The structs `kind_from_ty` is in the middle of, to stop at one that holds itself.
  resolving: RefCell<Vec<String>>,
  /// The kinds the type parameters of the function being lowered stand for in the version
  /// that's being made of it.
  type_params: RefCell<HashMap<String, Kind>>,
  /// The structs whose boxes' values are being worked out, innermost last.
  boxing: RefCell<Vec<String>>,
  /// Boxes (`Kind::Boxed`): each struct instance type that holds itself, by name and type
  /// arguments, and its value's kind inside (`None` while it's being worked out, then
  /// `Some(None)` if the backend can't tell it).
  boxes: RefCell<Vec<(String, Option<Option<Kind>>)>>,
  /// The structs that hold themselves through their fields, worked out once.
  holders: RefCell<Option<std::collections::HashSet<String>>>,
  /// The prelude's `Ptr<T>`s, a shape for each `T`, with the kind of what each is to
  /// (`None` when that can't be told): what a body given one reads and writes there.
  pointers: RefCell<HashMap<usize, Option<Kind>>>,
  /// The C structs a `Ptr`'s kind is being worked out for, innermost last: a `Ptr` to one
  /// of them again (a struct holding a `Ptr` to its own kind) is that `Ptr`.
  pointing: RefCell<Vec<String>>,
  /// Each kind's code, for names (see `names`).
  codes: RefCell<names::Codes<Kind>>,
  /// The processors that what's being emitted is for, if not any.
  written_for: Cell<Option<mir::Wide>>,
  /// Whether functions with vectors are only made for any processor (see `build_module`).
  one_version: Cell<bool>,
  /// What tells each function body apart from others of its name (see `site_label`).
  site_labels: RefCell<names::Codes<tycheck::typed_db::TypedDatabaseIdx>>,
  /// Each function's body in the HIR, with the function it's the body of.
  functions_by_body: std::cell::OnceCell<HashMap<hir::DatabaseIdx, hir::DatabaseIdx>>,
  /// Whether the program can cancel tasks, found out by lowering it once as if it couldn't
  /// (see `lower`).
  cancels: Cell<bool>,
  /// Whether the program starts threads, which then share values (`threads.rs`).
  threads: Cell<bool>,
  /// Count allocations and print them at exit (see `runtime`).
  memory_report: bool,
  /// Build a shared library C loads (see `with_library`).
  library: bool,
  /// Instrument object files for AddressSanitizer (see `with_address_sanitizer`).
  address_sanitizer: bool,
  /// Instrument them for ThreadSanitizer (see `with_thread_sanitizer`).
  thread_sanitizer: bool,
  /// Ask for large pages for large blocks (see `with_large_pages`).
  large_pages: bool,
  /// Keep memory the program is done with, for what it needs next (see `with_kept_memory`).
  kept_memory: bool,
  /// How much LLVM optimizes the program (see `with_opt_level`).
  opt_level: crate::OptLevel,
  /// Which loops are made for wider processors too (see `with_wide_loops`).
  wide_loops: WideLoops,
  /// Which processor the program takes it that it's on (see `with_processor`).
  processor: Option<u32>,
  /// Whether, and where, to make the program in units (see `with_units`).
  units: Option<Units>,
  /// Whether the object file can be made in parts, and about how many instructions are in each
  /// if not the usual (see `with_parts`).
  parts: Option<Option<usize>>,
  /// Write DWARF line tables, with the sources that aren't files written to this
  /// directory (see `with_debug_info`).
  debug_info: Option<std::path::PathBuf>,
  /// With debug info, describe variables and their types too (see `with_debug_variables`).
  debug_variables: bool,
  /// The source files places are in, as they're met (see `place_of`).
  debug_files: RefCell<debug::Files>,
}

impl<'tycheck> CodeGenerator for LlvmGenerator<'tycheck> {
  fn generate(&self) -> String {
    self
      .generate_llvm()
      .unwrap_or_else(|e| panic!("LLVM codegen: {}", e))
  }
}

#[cfg(test)]
mod tests;

impl<'tycheck> LlvmGenerator<'tycheck> {
  pub fn new(tycheck: &'tycheck TyCheck) -> Self {
    Self {
      tycheck,
      external_functions: HashMap::new(),
      shapes: RefCell::default(),
      func_shapes: RefCell::default(),
      arrays: RefCell::default(),
      maps: RefCell::default(),
      unions: RefCell::default(),
      union_slots: RefCell::new(HashMap::new()),
      tasks: RefCell::default(),
      channels: RefCell::default(),
      instance_kinds: RefCell::default(),
      resolving: RefCell::new(Vec::new()),
      type_params: RefCell::new(HashMap::new()),
      boxing: RefCell::new(Vec::new()),
      boxes: RefCell::new(Vec::new()),
      holders: RefCell::new(None),
      pointers: RefCell::new(HashMap::new()),
      pointing: RefCell::new(Vec::new()),
      codes: RefCell::new(names::Codes::default()),
      written_for: Cell::new(None),
      one_version: Cell::new(false),
      site_labels: RefCell::new(names::Codes::default()),
      functions_by_body: std::cell::OnceCell::new(),
      cancels: Cell::new(false),
      threads: Cell::new(false),
      memory_report: false,
      library: false,
      address_sanitizer: false,
      thread_sanitizer: false,
      large_pages: runtime::LARGE_PAGES,
      kept_memory: runtime::KEEPS_MEMORY,
      opt_level: crate::OptLevel::Full,
      wide_loops: WideLoops::default(),
      processor: None,
      units: None,
      parts: None,
      debug_info: None,
      debug_variables: false,
      debug_files: RefCell::new(debug::Files::default()),
    }
  }

  /// Write DWARF line tables into the object file: where each function and each piece of
  /// it is written, for debuggers, profilers and backtraces (see `debug`). The standard
  /// library's modules and the prelude aren't files of their own: their text is written to
  /// `sources` (as `std/json.ds` and `prelude.ds`) for debuggers to show. Off by default.
  pub fn with_debug_info(mut self, sources: Option<std::path::PathBuf>) -> Self {
    self.debug_info = sources;
    self
  }

  /// With debug info, describe the program's variables and their types too, for debuggers
  /// to show their values (`debug = "full"`), rather than only where code is.
  pub fn with_debug_variables(mut self, on: bool) -> Self {
    self.debug_variables = on;
    self
  }

  /// Whether variables are described (with debug info).
  pub(crate) fn debug_variables(&self) -> bool {
    self.debug_variables && self.debug_info.is_some()
  }

  /// Where the expression `idx` is written, if it's written somewhere: for debug info, and
  /// for where a failure is.
  pub(crate) fn place_of(&self, idx: &tycheck::typed_db::TypedDatabaseIdx) -> Option<mir::Place> {
    let (file, span) = self.tycheck.written_at(idx)?;
    self
      .debug_files
      .borrow_mut()
      .place(self.tycheck, file, usize::from(span.start()))
  }

  /// Where `at` is, as the program's messages say it (`src/main.ds:3:5`), if it's in the
  /// program's own code: its files, not the standard library's or the prelude.
  pub(crate) fn own_place(&self, at: mir::Place) -> Option<String> {
    let label = self.debug_files.borrow().own_label(at.file)?;
    Some(format!("{}:{}:{}", label, at.line, at.column))
  }

  /// The paths of the source files places are in, by their number, writing out those that
  /// aren't files (empty unless debug info is being written).
  pub(crate) fn debug_file_paths(&self) -> Result<Vec<std::path::PathBuf>, String> {
    match &self.debug_info {
      Some(sources) => self.debug_files.borrow().paths(sources),
      None => Ok(Vec::new()),
    }
  }

  /// What a backtrace calls each source file, by its path in the line tables: none without
  /// debug info (see `backtrace::add_table`).
  fn backtrace_files(&self) -> Vec<(String, String)> {
    match &self.debug_info {
      Some(sources) => self.debug_files.borrow().labels(sources),
      None => Vec::new(),
    }
  }

  /// The number of the program's own file among them, if it has code.
  pub(crate) fn debug_program_file(&self) -> Option<u32> {
    self.debug_files.borrow().program()
  }

  /// How much LLVM optimizes the program before compiling it to an object file:
  /// `OptLevel::Full` (the default) or `OptLevel::None`, which compiles several times
  /// faster to a slower program. Whatever the level, a program does the same: only
  /// backtraces (fuller at `None`, where nothing is inlined) and the size of async
  /// functions' frames differ.
  pub fn with_opt_level(mut self, opt_level: crate::OptLevel) -> Self {
    self.opt_level = opt_level;
    self
  }

  /// Which loops of an optimized program are made a second time, for processors that can do
  /// more at once than all can (see `mir/wide.rs`). Whichever they are, a program does the
  /// same. For tests: by default it's those that gain from it.
  pub fn with_wide_loops(mut self, wide_loops: WideLoops) -> Self {
    self.wide_loops = wide_loops;
    self
  }

  /// Has the program take it that it's on a processor of a kind, by its number in `cpu.c`, in place of asking. For
  /// tests: it does the same on any that has what those of that kind do.
  pub fn with_processor(mut self, processor: Option<u32>) -> Self {
    self.processor = processor;
    self
  }

  /// Make the program in units that are kept, so that it's quick to make again (see `units`): the object
  /// file given to `compile_to_files` is then to be linked after those of `Needs::objects`. If it's
  /// optimized, only a large one is, which may then be a little slower. As with `with_parts`, names can clash.
  pub fn with_units(mut self, units: Option<Units>) -> Self {
    self.units = units;
    self
  }

  /// Make the object file of a large optimized program in several parts at once (see `parts`): the
  /// one given to `compile_to_files` is then to be linked after those of `Needs::objects`. `size`
  /// is about how many instructions to put in each, for tests: by default, as many as pay off.
  ///
  /// The names of the program's functions can then clash with those of what it's linked with, so
  /// it's not for a program with C libraries of its own.
  pub fn with_parts(mut self, size: Option<usize>) -> Self {
    self.parts = Some(size);
    self
  }

  /// Instrument object files for AddressSanitizer, so reading freed memory or freeing twice
  /// stops the program with a report. Link with `-fsanitize=address` (`Needs::sanitizer`). For
  /// tests of memory management.
  pub fn with_address_sanitizer(mut self, address_sanitizer: bool) -> Self {
    self.address_sanitizer = address_sanitizer;
    self
  }

  /// Instrument object files for ThreadSanitizer: two threads that use the same memory, one of
  /// them writing, with nothing to say which is first, stops the program with a report. Link with
  /// `-fsanitize=thread`, as the C runtimes are to be compiled (`Needs::sanitizer`). For
  /// tests of what threads share.
  pub fn with_thread_sanitizer(mut self, thread_sanitizer: bool) -> Self {
    self.thread_sanitizer = thread_sanitizer;
    self
  }

  /// Whether the program asks the system for large pages for its large blocks (see `runtime`):
  /// it does by default where that's known to be worth it. For tests of what's generated, which
  /// is then the same everywhere.
  pub fn with_large_pages(mut self, large_pages: bool) -> Self {
    self.large_pages = large_pages;
    self
  }

  /// Make the program count its allocations and frees and print the counts to stderr
  /// when it exits: `ds-memory: live=... allocations=... bytes=...` (see `runtime`). For
  /// tests and debugging memory use.
  pub fn with_memory_report(mut self, memory_report: bool) -> Self {
    self.memory_report = memory_report;
    self
  }

  /// Build a shared library C loads, whose `export f` functions C calls (docs/design/ffi.md,
  /// phase 4): the top level runs once, as the library is loaded, and there's no `main`.
  pub fn with_library(mut self, library: bool) -> Self {
    self.library = library;
    self
  }

  pub(crate) fn library(&self) -> bool {
    self.library
  }

  pub(crate) fn memory_report(&self) -> bool {
    self.memory_report
  }

  /// Whether the program keeps some of the memory it's done with, rather than give it back to the
  /// system (see `runtime`): it does by default where the C library can be told to. For tests of
  /// what's generated, which is then the same everywhere.
  pub fn with_kept_memory(mut self, kept_memory: bool) -> Self {
    self.kept_memory = kept_memory;
    self
  }

  /// (A library leaves that to the program that loads it.)
  pub(crate) fn kept_memory(&self) -> bool {
    self.kept_memory && !self.library
  }

  pub(crate) fn large_pages(&self) -> bool {
    self.large_pages
  }

  pub(crate) fn address_sanitizer(&self) -> bool {
    self.address_sanitizer
  }

  /// What instruments the program, if anything does.
  fn sanitizer(&self) -> Option<&'static module::Sanitizer> {
    if self.address_sanitizer {
      Some(&module::ADDRESS_SANITIZER)
    } else if self.thread_sanitizer {
      Some(&module::THREAD_SANITIZER)
    } else {
      None
    }
  }

  /// The program lowered to MIR, with reference counting inserted, printed (for tests and
  /// debugging).
  pub fn mir_text(&self) -> Result<String, String> {
    let mut program = self.lower()?;
    mir::insert_rc_program(&mut program, self);
    Ok(program.to_string())
  }

  /// The program lowered to MIR. One that can come to cancel a task is lowered again, with
  /// what that takes at each `await`; any other has none of it.
  fn lower(&self) -> Result<mir::Program, String> {
    let mut program = mir::lower_program(self)?;
    if !self.cancels.get() && program.can_cancel() {
      self.cancels.set(true);
      program = mir::lower_program(self)?;
    }
    self.threads.set(program.starts_threads());
    // (However it's built: a server that's only being tried is to run as long.)
    mir::loop_awaits(&mut program);
    if self.opt_level != crate::OptLevel::None {
      // (Not with variables described: a total would show as more than it is.)
      if !self.debug_variables() {
        mir::pass_totals(&mut program);
      }
      mir::loop_recursion(&mut program);
      mir::merge_loops(&mut program, self.debug_variables());
      mir::stream_splits(&mut program, self.debug_variables());
      mir::keep_last(&mut program);
      // (Not with variables described: the array would show with elements it doesn't have yet.)
      if !self.debug_variables() {
        mir::make_room(&mut program);
      }
      mir::check_ahead(&mut program);
      mir::check_after(&mut program);
      mir::choose_arms(&mut program);
      // (Not with variables described: a loop that's gone elsewhere has none to show.)
      if cpu::MAY_HAVE_WIDE && !self.debug_variables() {
        let narrow = match self.wide_loops {
          WideLoops::None => Default::default(),
          _ if self.one_version.get() => Default::default(),
          _ => mir::make_versions(&mut program, self),
        };
        mir::widen_loops(&mut program, self, self.wide_loops, &narrow);
      }
      if cpu::MAY_HAVE_PRODUCTS && !self.debug_variables() && self.wide_loops != WideLoops::None {
        mir::make_versions(&mut program, self);
      }
    }
    mir::share_lookups(&mut program);
    Ok(program)
  }

  /// Whether the program can cancel tasks.
  pub(crate) fn cancels(&self) -> bool {
    self.cancels.get()
  }

  /// Whether the program starts threads.
  pub(crate) fn threads(&self) -> bool {
    self.threads.get()
  }

  /// Lower the program to MIR, check it, and emit it as an LLVM module. Also gives the
  /// source names of its functions, for backtraces (`backtrace::add_table`).
  fn build_module<'ctx>(
    &self,
    context: &'ctx Context,
  ) -> Result<(Module<'ctx>, HashMap<String, String>), String> {
    let mut program = self.lower()?;
    mir::insert_rc_program(&mut program, self);
    if self.opt_level != crate::OptLevel::None {
      mir::ask_once(&mut program);
    }
    mir::verify_program(&program, self)?;
    let module = mir::build_module(self, context, &program)?;
    if let Some(processor) = self.processor {
      cpu::take_as(context, &module, processor);
    }
    // (Where all processors have the same registers, there are none to disagree on.)
    let mixed = cpu::MAY_HAVE_WIDE.then(|| vectors::mixes_kinds(&module));
    if let Some(call) = mixed.flatten() {
      // (Better one that's slower than one that's wrong.)
      debug_assert!(false, "{call}");
      if self.one_version.replace(true) {
        return Err(format!("LLVM backend: {call}"));
      }
      return self.build_module(context);
    }
    Ok((module, program.source_names))
  }

  /// Register external (e.g. stdlib) functions that should be declared in the module
  /// (name -> number of f64 params). Call sites will call these; implementations must be linked.
  pub fn with_external_functions(
    mut self,
    name_to_param_count: impl IntoIterator<Item = (String, usize)>,
  ) -> Self {
    self.external_functions = name_to_param_count.into_iter().collect();
    self
  }

  pub(crate) fn tycheck(&self) -> &'tycheck TyCheck {
    self.tycheck
  }

  pub(crate) fn external_functions(&self) -> &HashMap<String, usize> {
    &self.external_functions
  }

  /// The generated LLVM IR, before LLVM's optimizations (which `compile_to_object_file`
  /// and `compile_to_files` run).
  pub fn generate_llvm(&self) -> Result<String, String> {
    let context = Context::create();
    let (module, _) = self.build_module(&context)?;
    Ok(module.print_to_string().to_string())
  }

  /// Compile the program to an optimized native object file at `path`.
  pub fn compile_to_object_file(&self, path: &Path) -> Result<(), String> {
    let context = Context::create();
    let (module, source_names) = self.build_module(&context)?;
    if self.library {
      module::load_as_library(&context, &module)?;
    }
    module::optimize(&module, self.opt_level, self.sanitizer())?;
    backtrace::add_table(&module, &source_names, &self.backtrace_files());
    module::emit_object_file(&module, self.opt_level, path)
  }

  /// The parts of the object file ahead of `obj_path`, the last, or `None` when it's to be made whole:
  /// unless `with_parts` was asked for, without optimizing, and with a sanitizer or debug info (whose
  /// tables are of the whole program).
  fn parts(
    &self,
    module: &Module,
    obj_path: &Path,
  ) -> Result<Option<Vec<std::path::PathBuf>>, String> {
    match self.parts {
      Some(size)
        if self.opt_level == crate::OptLevel::Full
          && self.sanitizer().is_none()
          && self.debug_info.is_none()
          && !self.library =>
      {
        parts::emit(module, obj_path, size)
      }
      _ => Ok(None),
    }
  }

  /// The program made in units, its object files but the last, which is `obj_path`; `ir_path` then has its
  /// IR as it was before it was cut and optimized. `None` when it's to be made whole: unless `with_units`
  /// was asked for, for a small program to optimize, for a library, and with a sanitizer or debug info
  /// (which functions share).
  fn in_units(
    &self,
    module: &Module,
    source_names: &HashMap<String, String>,
    ir_path: &Path,
    obj_path: &Path,
  ) -> Result<Option<Vec<std::path::PathBuf>>, String> {
    let Some(units) = &self.units else {
      return Ok(None);
    };
    if self.sanitizer().is_some() || self.debug_info.is_some() || self.library {
      return Ok(None);
    }
    module::without_unused(module, self.opt_level)?;
    let optimized = self.opt_level == crate::OptLevel::Full;
    if optimized && units::instructions(module) < units.least.unwrap_or(units::LEAST) {
      return Ok(None);
    }
    let how = units::How {
      cache: &units.cache,
      libraries: &units.libraries,
      source_names,
      level: self.opt_level,
    };
    units::objects(module, &how, ir_path, obj_path)
  }

  /// Compile the program once, optimize it, and write both the optimized LLVM IR
  /// (`ir_path`) and the native object file compiled from it (`obj_path`). Gives what the
  /// object must be linked with, besides what the modules it uses need.
  pub fn compile_to_files(&self, ir_path: &Path, obj_path: &Path) -> Result<Needs, String> {
    let context = Context::create();
    let (module, source_names) = self.build_module(&context)?;
    if self.library {
      module::load_as_library(&context, &module)?;
    }
    if let Some(objects) = self.in_units(&module, &source_names, ir_path, obj_path)? {
      return Ok(self.needs(&module, objects, Vec::new()));
    }
    module::optimize(&module, self.opt_level, self.sanitizer())?;
    backtrace::add_table(&module, &source_names, &self.backtrace_files());
    let ir = module.print_to_string().to_string();
    std::fs::write(ir_path, &ir).map_err(|e| format!("Failed to write IR: {}", e))?;
    let objects = match self.parts(&module, obj_path)? {
      Some(objects) => objects,
      None => {
        module::emit_object_file(&module, self.opt_level, obj_path)?;
        Vec::new()
      }
    };
    Ok(self.needs(&module, objects.clone(), objects))
  }

  /// What `module` is to be linked with, besides its object files.
  fn needs(
    &self,
    module: &Module,
    objects: Vec<std::path::PathBuf>,
    own_objects: Vec<std::path::PathBuf>,
  ) -> Needs {
    Needs {
      objects,
      own_objects,
      debug_info: self.debug_info.is_some(),
      sanitizer: self.sanitizer().map(|s| s.name),
      tls: [
        mir::NetOp::ConnectTls,
        mir::NetOp::StartTls,
        mir::NetOp::Secure,
      ]
      .iter()
      .any(|op| module::uses(module, &format!("ds_net_{}", op.name()))),
      crypto: crypto::functions().any(|f| module::uses(module, &f)),
      compress: compress::functions().any(|f| module::uses(module, &f)),
      sqlite: sqlite::is_used(module),
      big: big::functions().any(|f| module::uses(module, &f)),
      window: module.get_function(window::BLOCK).is_some(),
      audio: module.get_function(audio::BLOCK).is_some(),
      crypto_jobs: module::uses(module, crypto::JOBS),
      crypto_checked: module::uses(module, crypto::CHECKED),
      threads: module::uses(module, threads::START),
      processors: module::uses(module, threads::PROCESSORS),
      cancel: module::uses(module, tasks::CANCELS),
      maps: maps::FUNCTIONS.iter().any(|f| module::uses(module, f)),
      channels: channels::FUNCTIONS.iter().any(|f| module::uses(module, f)),
      cpu: module::uses(module, cpu::ASK),
      sort: sort::FUNCTIONS.iter().any(|f| module::uses(module, f)),
      tensor: tensor::FUNCTIONS.iter().any(|f| module::uses(module, f)),
      numbers: module::uses(module, crate::stdlib::NUMBER_TEXT)
        || module::uses(module, crate::stdlib::NUMBER_SCALED),
      process: module::uses(module, &format!("ds_net_{}", mir::NetOp::Spawn.name())),
      signals: [
        mir::NetOp::SignalSet,
        mir::NetOp::SignalDone,
        mir::NetOp::SignalChild,
        mir::NetOp::ExitBy,
      ]
      .iter()
      .any(|op| module::uses(module, &format!("ds_net_{}", op.name()))),
      websocket: module::uses(module, &format!("ds_net_{}", mir::NetOp::WsOpen.name())),
      files: module::uses(module, &format!("ds_net_{}", mir::NetOp::Fs.name())),
      hid: [mir::NetOp::Hid, mir::NetOp::HidNow]
        .iter()
        .any(|op| module::uses(module, &format!("ds_net_{}", op.name()))),
      usb: [mir::NetOp::Usb, mir::NetOp::UsbNow]
        .iter()
        .any(|op| module::uses(module, &format!("ds_net_{}", op.name()))),
      system: string_methods::SYSTEM_FUNCTIONS
        .iter()
        .any(|f| module::uses(module, f)),
      term: module::uses(module, string_methods::TERM_FUNCTION),
      testing: module::uses(module, &format!("ds_net_{}", mir::NetOp::Turn.name())),
      net: module.get_function(net::FINISH).is_some(),
      backtrace: module::uses(module, backtrace::WALK),
      ffi: ffi::FUNCTIONS.iter().any(|f| module::uses(module, f)),
    }
  }
}
