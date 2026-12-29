//! Backtraces: a program that fails at run time prints its message, then the functions it
//! was in, innermost first:
//!
//! ```text
//! index 3 is out of range for an array of 3
//!   at src/main.ds:4:5
//! backtrace:
//!   in third
//!   in total
//!   in the top level
//! ```
//!
//! Every function that calls another keeps a frame pointer (`optimize` asks LLVM for them),
//! so the frames form a chain up the stack. The walk is in C, `backtrace.c`, linked into a
//! program that can fail: `ds_backtrace` follows the chain and names each frame from
//! `ds_frames`, a table of where each function's code starts and its name in the source.
//! The table is added once LLVM has optimized the program (`add_table`), so that it holds
//! only the functions that are left, and doesn't keep LLVM from inlining or dropping any.
//!
//! A function inlined into another has no frame of its own, so it shows as the one it was
//! inlined into. The function that failed always shows, inlined or not: it gives its name to
//! what stops the program (`failed_in`, `Rc::fail`). A call that ends a function can reuse that function's frame, which then
//! doesn't show. A failure at the top level prints no backtrace: there's nothing to add.
//!
//! With debug info, each frame says where it was too, and the functions inlined into it get
//! frames of their own: the program reads its own DWARF as it fails, with the help of two
//! more tables (`add_debug_tables`). See docs/design/debug-info.md.
//!
//! A test (`ds test`) is called by the `testing` module's runner, whose functions are the top
//! of the test as `main` is of a program: the walk stops at them, and doesn't name them. So
//! does the test's own body, which O2 inlines into the runner but an unoptimized build
//! (`OptLevel::None`) keeps as a function of its own. A test that fails in its own body
//! prints only its message.

use std::collections::HashMap;

use inkwell::module::{Linkage, Module};
use inkwell::values::{BasicValue, FunctionValue, PointerValue};
use inkwell::AddressSpace;

use super::names::{short, stable_hash};

/// The C source, compiled and linked into each program that can fail.
pub const RUNTIME_C: &str = include_str!("backtrace.c");

/// Prints the backtrace, given the name of the function that failed, or null:
/// `ds_backtrace(failed_in)`.
pub(crate) const WALK: &str = "ds_backtrace";

/// What `backtrace.c` reads: the functions, and how many there are.
const TABLE: &str = "ds_frames";
const TABLE_LEN: &str = "ds_frames_len";

/// In a row in place of whether it's the top: its address is another table's, a unit's.
const IS_TABLE: u64 = 2;

/// The name of the program's top level, `main`.
const TOP_LEVEL: &str = "the top level";

/// What the source names of the test runner's functions start with: the top of a test, or of a
/// benchmark.
const TEST_RUNNER: [&str; 2] = ["testing/", "bench/"];

fn is_runner(source: &str) -> bool {
  TEST_RUNNER.iter().any(|module| source.starts_with(module))
}

/// The source name of a test's body, which is the top of the test too.
pub(crate) const TEST_BODY: &str = "testing/a test";

/// `ds_backtrace`, declared.
pub(crate) fn walk<'ctx>(module: &Module<'ctx>) -> FunctionValue<'ctx> {
  module.get_function(WALK).unwrap_or_else(|| {
    let context = module.get_context();
    let name = context.ptr_type(AddressSpace::default());
    let ty = context.void_type().fn_type(&[name.into()], false);
    let f = module.add_function(WALK, ty, None);
    f.set_linkage(Linkage::External);
    f
  })
}

/// The name a function whose source name is `source` gives as it fails: null for the program's
/// top level (no name), and for the top of a test, which backtraces don't name.
pub(crate) fn failed_in<'ctx>(
  module: &Module<'ctx>,
  source: Option<&str>,
) -> Result<PointerValue<'ctx>, String> {
  match source.filter(|name| !is_runner(name)) {
    Some(name) => {
      let global = format!("ds_failed_in_{}", short(stable_hash(&[name.as_bytes()])));
      Ok(super::strings::c_string(module, &global, name)?.as_pointer_value())
    }
    None => {
      let ptr_t = module.get_context().ptr_type(AddressSpace::default());
      Ok(ptr_t.const_null())
    }
  }
}

/// Add the table `ds_backtrace` names frames from, if the optimized `module` still calls
/// it. `source_names` are the source names of the functions, by LLVM name.
///
/// With debug info, `files` gives what to call each file in the line tables, by its path
/// there: `ds_backtrace` then reads the program's DWARF as it fails, for where each frame
/// was and the functions inlined into it (see `backtrace.c`). It's empty without.
///
/// Every function the module defines is in it, in the order of the module, which is the
/// order of their code: a function without a name in the source (one of the runtime's)
/// marks where the one before ends. So does one added last, which marks the end of the
/// program's code: what comes after it is the C runtimes' and the system's.
pub(crate) fn add_table(
  module: &Module,
  source_names: &HashMap<String, String>,
  files: &[(String, String)],
) {
  if !super::module::uses(module, WALK) {
    return;
  }
  add_debug_tables(module, source_names, files);
  add_end(module);
  let names = source_names
    .iter()
    .map(|(llvm, source)| (llvm.as_str(), source.as_str()))
    .collect();
  let entries = rows(module, &names);
  add_frames(module, &entries);
}

/// Adds the function that marks the end of the program's code.
fn add_end(module: &Module) {
  let context = module.get_context();
  let end = module.add_function(
    "ds_frames_end",
    context.void_type().fn_type(&[], false),
    None,
  );
  end.set_linkage(Linkage::Internal);
  let builder = context.create_builder();
  builder.position_at_end(context.append_basic_block(end, "entry"));
  let _ = builder.build_return(None);
}

/// The source name of the function `llvm_name`, by `names`, which has those of the program's. LLVM names the parts it splits
/// a function into after it, `f_fetch.resume`, as the backend does its loops, `f_fetch.wide1`.
pub(crate) fn source_name<T>(llvm_name: &str, names: impl Fn(&str) -> Option<T>) -> Option<T> {
  let mut name = llvm_name;
  loop {
    if let Some(source) = names(name) {
      return Some(source);
    }
    name = name.rsplit_once('.')?.0;
  }
}

/// A row for each function `module` has code for.
fn rows<'ctx>(
  module: &Module<'ctx>,
  source_names: &HashMap<&str, &str>,
) -> Vec<inkwell::values::StructValue<'ctx>> {
  let context = module.get_context();
  let ptr_t = context.ptr_type(AddressSpace::default());
  let null = ptr_t.const_null();
  // One string for each name, however many versions have it.
  let mut names: HashMap<&str, PointerValue> = HashMap::new();
  let mut entries = Vec::new();
  // A function in a comdat (AddressSanitizer's constructor) can be left out of the link,
  // so the table can't point at it: it isn't the program's anyway.
  // (Those copied to several units are in one too, but the linker keeps one of each.)
  let kept = |f: &FunctionValue| {
    f.as_global_value().get_comdat().is_none() || f.get_linkage() == Linkage::LinkOnceODR
  };
  for f in module
    .get_functions()
    .filter(|f| f.count_basic_blocks() > 0 && kept(f))
  {
    let llvm_name = f.get_name().to_string_lossy().into_owned();
    let (source, top) = match llvm_name.split('.').next() {
      Some("main") => (Some(TOP_LEVEL), true),
      _ => match source_name(&llvm_name, |name| source_names.get(name).copied()) {
        Some(runner) if is_runner(runner) => (None, true),
        source => (source, false),
      },
    };
    let name = match source {
      Some(source) => *names.entry(source).or_insert_with(|| {
        let text = context.const_string(source.as_bytes(), true);
        let global = module.add_global(text.get_type(), None, "ds_frame_name");
        global.set_initializer(&text);
        global.set_constant(true);
        global.set_linkage(Linkage::Private);
        global.as_pointer_value()
      }),
      None => null,
    };
    let start = f.as_global_value().as_pointer_value();
    let top = context.i64_type().const_int(u64::from(top), false);
    entries.push(context.const_struct(&[start.into(), name.into(), top.into()], false));
  }
  entries
}

/// Adds the table of `rows`, as `ds_backtrace` reads it.
fn add_frames<'ctx>(module: &Module<'ctx>, entries: &[inkwell::values::StructValue<'ctx>]) {
  let context = module.get_context();
  let table = row_type(&context).const_array(entries);
  let global = module.add_global(table.get_type(), None, TABLE);
  global.set_initializer(&table);
  global.set_constant(true);
  let len_t = context.i64_type();
  let len = module.add_global(len_t, None, TABLE_LEN);
  len.set_initializer(
    &len_t
      .const_int(entries.len() as u64, false)
      .as_basic_value_enum(),
  );
  len.set_constant(true);
}

/// What a row of the table is: where a function's code starts, its name, and whether it's the top.
fn row_type<'ctx>(
  context: &inkwell::context::ContextRef<'ctx>,
) -> inkwell::types::StructType<'ctx> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  context.struct_type(
    &[ptr_t.into(), ptr_t.into(), context.i64_type().into()],
    false,
  )
}

/// Adds the table `name` of the functions a unit has code for, once it's optimized (see `units`): how many
/// there are, and then a row for each. `source_names` are theirs in the source, by LLVM name.
pub(crate) fn add_unit_table(module: &Module, source_names: &HashMap<&str, &str>, name: &str) {
  let context = module.get_context();
  let (row_t, null) = (
    row_type(&context),
    context.ptr_type(AddressSpace::default()).const_null(),
  );
  let mut entries = rows(module, source_names);
  let len = context.i64_type().const_int(entries.len() as u64, false);
  let first = context.const_struct(&[null.into(), null.into(), len.into()], false);
  entries.insert(0, first);
  let table = row_t.const_array(&entries);
  let global = module.add_global(table.get_type(), None, name);
  global.set_initializer(&table);
  global.set_constant(true);
  global.set_visibility(inkwell::GlobalVisibility::Hidden);
}

/// Adds what `ds_backtrace` reads to the last object of a program made in units: a row for the table of
/// each unit (`tables`, by name), and one for where the program's code ends, which is there.
pub(crate) fn add_table_of_tables(module: &Module, tables: &[String]) {
  let source_names = HashMap::new();
  add_debug_tables(module, &source_names, &[]);
  add_end(module);
  let context = module.get_context();
  let row_t = row_type(&context);
  let null = context.ptr_type(AddressSpace::default()).const_null();
  let mut entries = rows(module, &HashMap::new());
  for name in tables {
    let table = module.add_global(row_t, None, name);
    table.set_visibility(inkwell::GlobalVisibility::Hidden);
    table.set_constant(true);
    let is_table = context.i64_type().const_int(IS_TABLE, false);
    entries.push(context.const_struct(
      &[
        table.as_pointer_value().into(),
        null.into(),
        is_table.into(),
      ],
      false,
    ));
  }
  add_frames(module, &entries);
}

/// A constant C string in `module`, private to it.
fn c_text<'ctx>(module: &Module<'ctx>, text: &str) -> PointerValue<'ctx> {
  let context = module.get_context();
  let value = context.const_string(text.as_bytes(), true);
  let global = module.add_global(value.get_type(), None, "ds_debug_text");
  global.set_initializer(&value);
  global.set_constant(true);
  global.set_linkage(Linkage::Private);
  global.as_pointer_value()
}

/// A constant table of `rows` named `name`, with its length as `<name>_len`.
fn add_rows<'ctx>(
  module: &Module<'ctx>,
  name: &str,
  row_t: inkwell::types::StructType<'ctx>,
  rows: Vec<inkwell::values::StructValue<'ctx>>,
) {
  let context = module.get_context();
  let table = row_t.const_array(&rows);
  let global = module.add_global(table.get_type(), None, name);
  global.set_initializer(&table);
  global.set_constant(true);
  let len_t = context.i64_type();
  let len = module.add_global(len_t, None, &format!("{}_len", name));
  len.set_initializer(
    &len_t
      .const_int(rows.len() as u64, false)
      .as_basic_value_enum(),
  );
  len.set_constant(true);
}

/// The tables `backtrace.c` reads debug info with, empty without it (no `files`):
/// - `ds_debug_files`: each source file's path as the line tables spell it, and what a
///   backtrace calls it;
/// - `ds_debug_names`: each function's name in the debug info, and its name in backtraces
///   (null for none) and whether it's the top of what failed, as `ds_frames` has them. A
///   function inlined into another is known in the debug info only by the first.
fn add_debug_tables(
  module: &Module,
  source_names: &HashMap<String, String>,
  files: &[(String, String)],
) {
  let context = module.get_context();
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i64_t = context.i64_type();
  let file_t = context.struct_type(&[ptr_t.into(), ptr_t.into()], false);
  let name_t = context.struct_type(&[ptr_t.into(), ptr_t.into(), i64_t.into()], false);
  let file_rows = files
    .iter()
    .map(|(path, label)| {
      context.const_struct(
        &[c_text(module, path).into(), c_text(module, label).into()],
        false,
      )
    })
    .collect();
  let mut name_rows = Vec::new();
  if !files.is_empty() {
    let mut texts: HashMap<String, PointerValue> = HashMap::new();
    let mut text = |t: &str| {
      *texts
        .entry(t.to_string())
        .or_insert_with(|| c_text(module, t))
    };
    let mut sorted: Vec<_> = source_names.iter().collect();
    sorted.sort();
    let main = ("main".to_string(), TOP_LEVEL.to_string());
    for (llvm_name, source) in sorted.into_iter().chain([(&main.0, &main.1)]) {
      let is_main = llvm_name == "main";
      let debug_name = super::debug::subprogram_name(llvm_name, Some(source), is_main);
      let (name, top) = match is_runner(source) {
        true => (ptr_t.const_null(), true),
        false => (text(source), is_main),
      };
      name_rows.push(context.const_struct(
        &[
          text(&debug_name).into(),
          name.into(),
          i64_t.const_int(u64::from(top), false).into(),
        ],
        false,
      ));
    }
  }
  add_rows(module, "ds_debug_files", file_t, file_rows);
  add_rows(module, "ds_debug_names", name_t, name_rows);
}
