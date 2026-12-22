//! Backtraces: a program that fails at run time prints its message, then the functions it
//! was in, innermost first:
//!
//! ```text
//! index 3 is out of range for an array of 3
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

/// The name of the program's top level, `main`.
const TOP_LEVEL: &str = "the top level";

/// What the source names of the test runner's functions start with: the top of a test.
const TEST_RUNNER: &str = "testing/";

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
  match source.filter(|name| !name.starts_with(TEST_RUNNER)) {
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
/// Every function the module defines is in it, in the order of the module, which is the
/// order of their code: a function without a name in the source (one of the runtime's)
/// marks where the one before ends. So does one added last, which marks the end of the
/// program's code: what comes after it is the C runtimes' and the system's.
pub(crate) fn add_table(module: &Module, source_names: &HashMap<String, String>) {
  if !super::module::uses(module, WALK) {
    return;
  }
  let context = module.get_context();
  let ptr_t = context.ptr_type(AddressSpace::default());
  let null = ptr_t.const_null();
  let end = module.add_function(
    "ds_frames_end",
    context.void_type().fn_type(&[], false),
    None,
  );
  end.set_linkage(Linkage::Internal);
  let builder = context.create_builder();
  builder.position_at_end(context.append_basic_block(end, "entry"));
  let _ = builder.build_return(None);

  // One string for each name, however many versions have it.
  let mut names: HashMap<&str, PointerValue> = HashMap::new();
  let mut entries = Vec::new();
  // A function in a comdat (AddressSanitizer's constructor) can be left out of the link,
  // so the table can't point at it: it isn't the program's anyway.
  for f in module
    .get_functions()
    .filter(|f| f.count_basic_blocks() > 0 && f.as_global_value().get_comdat().is_none())
  {
    let llvm_name = f.get_name().to_string_lossy().into_owned();
    // LLVM names the parts it splits a function into after it: `f_fetch.resume`.
    let base = llvm_name.split('.').next().unwrap_or_default();
    let (source, top) = match base {
      "main" => (Some(TOP_LEVEL), true),
      _ => match source_names.get(base).map(String::as_str) {
        Some(runner) if runner.starts_with(TEST_RUNNER) => (None, true),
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
  let entry_t = context.struct_type(
    &[ptr_t.into(), ptr_t.into(), context.i64_type().into()],
    false,
  );
  let table = entry_t.const_array(&entries);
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
