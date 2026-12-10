//! The memory runtime, generated as LLVM IR into every module (see the decisions in
//! docs/design/mid-level-ir.md): every allocation goes through `ds_alloc`, and every free
//! will go through `ds_free`.
//!
//! Normally both are thin private wrappers around `malloc`/`free`, which LLVM inlines away.
//! With the memory report on (`LlvmGenerator::with_memory_report`), they also count, and
//! `main` ends by printing the counts to stderr:
//!
//! ```text
//! ds-memory: live=3 allocations=5 bytes=120
//! ```
//!
//! `live` is allocations not yet freed, `allocations` and `bytes` are totals over the run.
//! Tests use it to measure leaks (`live` should reach 0 once memory management frees
//! everything) and how much a program copies (`bytes`).

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::values::{BasicMetadataValueEnum, FunctionValue, GlobalValue, IntValue, ValueKind};
use inkwell::AddressSpace;

/// The runtime's allocation function: `ds_alloc(i64 size) -> ptr`.
pub(crate) const ALLOC: &str = "ds_alloc";
/// The runtime's free function: `ds_free(ptr)`, which ignores a null pointer.
pub(crate) const FREE: &str = "ds_free";
/// With the memory report on, `main` calls this last: `ds_memory_report()`.
pub(crate) const REPORT: &str = "ds_memory_report";

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

fn libc<'ctx>(
  module: &Module<'ctx>,
  name: &str,
  ty: inkwell::types::FunctionType<'ctx>,
) -> FunctionValue<'ctx> {
  module.get_function(name).unwrap_or_else(|| {
    let f = module.add_function(name, ty, None);
    f.set_linkage(Linkage::External);
    f
  })
}

/// A private `i64` counter starting at 0.
fn counter<'ctx>(context: &'ctx Context, module: &Module<'ctx>, name: &str) -> GlobalValue<'ctx> {
  let g = module.add_global(context.i64_type(), None, name);
  g.set_initializer(&context.i64_type().const_zero());
  g.set_linkage(Linkage::Private);
  g
}

/// `*global += amount`.
fn add_to<'ctx>(
  context: &'ctx Context,
  builder: &Builder<'ctx>,
  global: GlobalValue<'ctx>,
  amount: IntValue<'ctx>,
) -> Result<(), String> {
  let ptr = global.as_pointer_value();
  let old = e(builder.build_load(context.i64_type(), ptr, ""))?.into_int_value();
  let new = e(builder.build_int_add(old, amount, ""))?;
  e(builder.build_store(ptr, new))?;
  Ok(())
}

/// Define `ds_alloc` and `ds_free` (and, with `report`, the counters and
/// `ds_memory_report`). Leaves the builder unpositioned.
pub(crate) fn define<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  report: bool,
) -> Result<(), String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i64_t = context.i64_type();
  let i32_t = context.i32_type();
  let void_t = context.void_type();
  let malloc = libc(module, "malloc", ptr_t.fn_type(&[i64_t.into()], false));
  let free = libc(module, "free", void_t.fn_type(&[ptr_t.into()], false));
  let counters = report.then(|| {
    (
      counter(context, module, "ds_live"),
      counter(context, module, "ds_allocations"),
      counter(context, module, "ds_bytes"),
    )
  });

  // ds_alloc(size): count, then malloc.
  let alloc = module.add_function(ALLOC, ptr_t.fn_type(&[i64_t.into()], false), None);
  alloc.set_linkage(Linkage::Private);
  builder.position_at_end(context.append_basic_block(alloc, "entry"));
  let size = alloc.get_nth_param(0).expect("size").into_int_value();
  if let Some((live, allocations, bytes)) = counters {
    let one = i64_t.const_int(1, false);
    add_to(context, builder, live, one)?;
    add_to(context, builder, allocations, one)?;
    add_to(context, builder, bytes, size)?;
  }
  let call = e(builder.build_call(malloc, &[BasicMetadataValueEnum::from(size)], "mem"))?;
  let ValueKind::Basic(mem) = call.try_as_basic_value() else {
    return Err("malloc returned no value".to_string());
  };
  e(builder.build_return(Some(&mem)))?;

  // ds_free(ptr): nothing for null; otherwise count, then free.
  let free_fn = module.add_function(FREE, void_t.fn_type(&[ptr_t.into()], false), None);
  free_fn.set_linkage(Linkage::Private);
  let entry = context.append_basic_block(free_fn, "entry");
  let release = context.append_basic_block(free_fn, "release");
  let done = context.append_basic_block(free_fn, "done");
  builder.position_at_end(entry);
  let ptr = free_fn.get_nth_param(0).expect("ptr").into_pointer_value();
  let is_null = e(builder.build_is_null(ptr, "is_null"))?;
  e(builder.build_conditional_branch(is_null, done, release))?;
  builder.position_at_end(release);
  if let Some((live, _, _)) = counters {
    add_to(context, builder, live, i64_t.const_all_ones())?;
  }
  e(builder.build_call(free, &[ptr.into()], ""))?;
  e(builder.build_unconditional_branch(done))?;
  builder.position_at_end(done);
  e(builder.build_return(None))?;

  // ds_memory_report(): the counts, on stderr (file descriptor 2).
  if let Some((live, allocations, bytes)) = counters {
    let dprintf = libc(
      module,
      "dprintf",
      i32_t.fn_type(&[i32_t.into(), ptr_t.into()], true),
    );
    let report_fn = module.add_function(REPORT, void_t.fn_type(&[], false), None);
    report_fn.set_linkage(Linkage::Private);
    builder.position_at_end(context.append_basic_block(report_fn, "entry"));
    let fmt = e(builder.build_global_string_ptr(
      "ds-memory: live=%lld allocations=%lld bytes=%lld\n",
      "ds_memory_fmt",
    ))?;
    let load = |g: GlobalValue<'ctx>| {
      e(builder.build_load(i64_t, g.as_pointer_value(), "")).map(|v| v.into_int_value())
    };
    let args: Vec<BasicMetadataValueEnum> = vec![
      i32_t.const_int(2, false).into(),
      fmt.as_pointer_value().into(),
      load(live)?.into(),
      load(allocations)?.into(),
      load(bytes)?.into(),
    ];
    e(builder.build_call(dprintf, &args, ""))?;
    e(builder.build_return(None))?;
  }
  builder.clear_insertion_position();
  Ok(())
}
