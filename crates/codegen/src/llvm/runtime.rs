//! The memory runtime, generated as LLVM IR into every module (see the decisions in
//! docs/design/mid-level-ir.md): every allocation goes through `ds_alloc`, and every free
//! through `ds_free`. Strings and array buffers are counted blocks from `ds_alloc_rc`:
//! a `{ count, length, capacity }` header, then the payload (see `rc` for `dup`/`drop`).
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
/// Grows a block, moving it if needed: `ds_realloc(ptr block, i64 old_size, i64 new_size)
/// -> ptr`. The memory report counts the growth in `bytes`; it stays one allocation.
pub(crate) const REALLOC: &str = "ds_realloc";
/// With the memory report on, `main` calls this last: `ds_memory_report()`.
pub(crate) const REPORT: &str = "ds_memory_report";
/// Allocates a counted block (a string or an array buffer) with a header:
/// `ds_alloc_rc(i64 payload_bytes, i64 length, i64 capacity) -> ptr`, returning a pointer
/// just past the header with the count at 1.
pub(crate) const ALLOC_RC: &str = "ds_alloc_rc";

/// Bytes before a counted block's payload: `{ i64 count, i64 length, i64 capacity }`.
/// Values point at the payload, so strings stay C strings. (See
/// docs/design/memory-management.md.)
pub(crate) const HEADER_BYTES: u64 = 24;
/// The count of a static block (a string literal), which `dup` and `drop` leave alone.
pub(crate) const STATIC_COUNT: i64 = i64::MIN;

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

/// `*global += amount`, atomically: the file helper thread (`llvm::io`) allocates too.
fn add_to<'ctx>(
  _context: &'ctx Context,
  builder: &Builder<'ctx>,
  global: GlobalValue<'ctx>,
  amount: IntValue<'ctx>,
) -> Result<(), String> {
  e(builder.build_atomicrmw(
    inkwell::AtomicRMWBinOp::Add,
    global.as_pointer_value(),
    amount,
    inkwell::AtomicOrdering::Monotonic,
  ))?;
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

  // ds_alloc_rc(payload, length, capacity): a header, then the payload.
  let alloc_rc = module.add_function(
    ALLOC_RC,
    ptr_t.fn_type(&[i64_t.into(), i64_t.into(), i64_t.into()], false),
    None,
  );
  alloc_rc.set_linkage(Linkage::Private);
  builder.position_at_end(context.append_basic_block(alloc_rc, "entry"));
  let param = |i| {
    alloc_rc
      .get_nth_param(i)
      .expect("parameter")
      .into_int_value()
  };
  let (payload, length, capacity) = (param(0), param(1), param(2));
  let header_bytes = i64_t.const_int(HEADER_BYTES, false);
  let total = e(builder.build_int_add(header_bytes, payload, "total"))?;
  let call = e(builder.build_call(alloc, &[total.into()], "block"))?;
  let ValueKind::Basic(block) = call.try_as_basic_value() else {
    return Err("ds_alloc returned no value".to_string());
  };
  let block = block.into_pointer_value();
  for (i, v) in [i64_t.const_int(1, false), length, capacity]
    .into_iter()
    .enumerate()
  {
    let field =
      unsafe { e(builder.build_gep(i64_t, block, &[i64_t.const_int(i as u64, false)], "header"))? };
    e(builder.build_store(field, v))?;
  }
  let data = unsafe { e(builder.build_gep(context.i8_type(), block, &[header_bytes], "data"))? };
  e(builder.build_return(Some(&data)))?;

  // ds_realloc(block, old_size, new_size): grow a block (moving it if needed). Counted as
  // `new_size - old_size` more bytes; it's still one allocation.
  let realloc = libc(
    module,
    "realloc",
    ptr_t.fn_type(&[ptr_t.into(), i64_t.into()], false),
  );
  let realloc_fn = module.add_function(
    REALLOC,
    ptr_t.fn_type(&[ptr_t.into(), i64_t.into(), i64_t.into()], false),
    None,
  );
  realloc_fn.set_linkage(Linkage::Private);
  builder.position_at_end(context.append_basic_block(realloc_fn, "entry"));
  let block = realloc_fn
    .get_nth_param(0)
    .expect("block")
    .into_pointer_value();
  let old_size = realloc_fn
    .get_nth_param(1)
    .expect("old size")
    .into_int_value();
  let new_size = realloc_fn
    .get_nth_param(2)
    .expect("new size")
    .into_int_value();
  if let Some((_, _, bytes)) = counters {
    let grown = e(builder.build_int_sub(new_size, old_size, "grown"))?;
    add_to(context, builder, bytes, grown)?;
  }
  let call = e(builder.build_call(realloc, &[block.into(), new_size.into()], "moved"))?;
  let ValueKind::Basic(moved) = call.try_as_basic_value() else {
    return Err("realloc returned no value".to_string());
  };
  e(builder.build_return(Some(&moved)))?;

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
