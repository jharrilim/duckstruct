//! The memory runtime, generated as LLVM IR into every module (see the decisions in
//! docs/design/mid-level-ir.md): every allocation goes through `ds_alloc`, and every free
//! through `ds_free`. Strings and array buffers are counted blocks from `ds_alloc_rc`:
//! a `{ count, length, capacity }` header, then the payload (see `rc` for `dup`/`drop`).
//!
//! Blocks of up to `SMALL_LIMIT` bytes come from the runtime's own pool (see
//! `define_pool`): a block freed is kept on a list of free blocks of its size, for the next
//! allocation of that size to take, which is a few loads and stores where `malloc` takes a
//! hundred or more instructions. Bigger ones are `malloc`'s, and the payload of a counted one
//! starts at a cache line (docs/design/aligned-arrays.md). The pool is left out under
//! AddressSanitizer, which finds memory used after it's freed only in what `malloc` gives.
//! For the biggest, Linux is asked for large pages (see `define_large_pages`).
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

/// The same for a map, whose pairs are what's to be in as few cache lines as can be, and come after its `Table`: the
/// payload is 8 past a multiple of 16, whatever its size (docs/design/map-layout.md).
pub(crate) const ALLOC_MAP: &str = "ds_alloc_map";

/// Bytes before a counted block's payload: `{ i64 count, i64 length, i64 capacity }`.
/// Values point at the payload, so strings stay C strings. (See
/// docs/design/memory-management.md.)
pub(crate) const HEADER_BYTES: u64 = 24;
/// The class (`define_pool`) of a counted block that's a file mapped into memory (`files.c`, which makes
/// them): where the mapping starts and how many bytes it is are in the 16 before the tag. It's unmapped when
/// it's freed.
pub(crate) const MAPPED: i64 = i64::MIN;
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

/// Counts a block that `ds_alloc` hasn't given, in a program with the memory report on: one more that's
/// live, of no bytes, as how many a file has is the machine's to say.
pub(crate) fn count_one<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
) -> Result<(), String> {
  for name in ["ds_live", "ds_allocations"] {
    if let Some(counter) = module.get_global(name) {
      let one = context.i64_type().const_int(1, false);
      add_to(context, builder, counter, one)?;
    }
  }
  Ok(())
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

/// Define `ds_out_of_memory()`, which stops the program when the system gives it none.
fn define_out_of_memory<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
) -> Result<FunctionValue<'ctx>, String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let (i32_t, i64_t) = (context.i32_type(), context.i64_type());
  let void_t = context.void_type();
  let f = module.add_function("ds_out_of_memory", void_t.fn_type(&[], false), None);
  f.set_linkage(Linkage::Private);
  for kind in ["cold", "noinline", "noreturn"] {
    let id = inkwell::attributes::Attribute::get_named_enum_kind_id(kind);
    f.add_attribute(
      inkwell::attributes::AttributeLoc::Function,
      context.create_enum_attribute(id, 0),
    );
  }
  let fflush = libc(module, "fflush", i32_t.fn_type(&[ptr_t.into()], false));
  let write_t = i64_t.fn_type(&[i32_t.into(), ptr_t.into(), i64_t.into()], false);
  let write = libc(module, "write", write_t);
  let exit = libc(module, "_exit", void_t.fn_type(&[i32_t.into()], false));
  builder.position_at_end(context.append_basic_block(f, "entry"));
  let text = "out of memory\n";
  let message = crate::llvm::strings::c_string(module, "ds_out_of_memory_text", text)?;
  e(builder.build_call(fflush, &[ptr_t.const_null().into()], ""))?;
  let args = [
    i32_t.const_int(2, false).into(),
    message.as_pointer_value().into(),
    i64_t.const_int(text.len() as u64, false).into(),
  ];
  e(builder.build_call(write, &args, ""))?;
  e(builder.build_call(exit, &[i32_t.const_int(1, false).into()], ""))?;
  e(builder.build_unreachable())?;
  Ok(f)
}

/// Goes on in a new block of `f` if `mem` isn't null, and stops the program if it is.
fn must_have<'ctx>(
  context: &'ctx Context,
  builder: &Builder<'ctx>,
  f: FunctionValue<'ctx>,
  mem: inkwell::values::PointerValue<'ctx>,
  out_of_memory: FunctionValue<'ctx>,
) -> Result<(), String> {
  let [none, given] = ["no_memory", "given"].map(|n| context.append_basic_block(f, n));
  let refused = e(builder.build_is_null(mem, "refused"))?;
  e(builder.build_conditional_branch(refused, none, given))?;
  builder.position_at_end(none);
  e(builder.build_call(out_of_memory, &[], ""))?;
  e(builder.build_unreachable())?;
  builder.position_at_end(given);
  Ok(())
}

/// Define `ds_alloc` and `ds_free` (and, with `report`, the counters and
/// `ds_memory_report`). Leaves the builder unpositioned.
pub(crate) fn define<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  report: bool,
  pooled: bool,
  large_pages: bool,
) -> Result<(), String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i64_t = context.i64_type();
  let i32_t = context.i32_type();
  let void_t = context.void_type();
  let malloc = libc(module, "malloc", ptr_t.fn_type(&[i64_t.into()], false));
  let free = libc(module, "free", void_t.fn_type(&[ptr_t.into()], false));
  let realloc = libc(
    module,
    "realloc",
    ptr_t.fn_type(&[ptr_t.into(), i64_t.into()], false),
  );
  let out_of_memory = define_out_of_memory(context, module, builder)?;
  let raw = if pooled {
    define_pool(context, module, builder, large_pages, out_of_memory)?
  } else {
    Raw {
      alloc: malloc,
      alloc_rc: malloc,
      free,
      realloc: None,
    }
  };
  let counters = report.then(|| {
    (
      counter(context, module, "ds_live"),
      counter(context, module, "ds_allocations"),
      counter(context, module, "ds_bytes"),
    )
  });

  // Counts a block of `size` bytes, and gets it from `raw`.
  let counted = |f: FunctionValue<'ctx>, raw: FunctionValue<'ctx>, size: IntValue<'ctx>| {
    if let Some((live, allocations, bytes)) = counters {
      let one = i64_t.const_int(1, false);
      add_to(context, builder, live, one)?;
      add_to(context, builder, allocations, one)?;
      add_to(context, builder, bytes, size)?;
    }
    let call = e(builder.build_call(raw, &[BasicMetadataValueEnum::from(size)], "mem"))?;
    let ValueKind::Basic(mem) = call.try_as_basic_value() else {
      return Err("malloc returned no value".to_string());
    };
    let mem = mem.into_pointer_value();
    // (The pool asks for itself, only where it asks the system.)
    if !pooled {
      must_have(context, builder, f, mem, out_of_memory)?;
    }
    Ok(mem)
  };

  // ds_alloc(size): count, then malloc.
  let alloc = module.add_function(ALLOC, ptr_t.fn_type(&[i64_t.into()], false), None);
  alloc.set_linkage(Linkage::Private);
  builder.position_at_end(context.append_basic_block(alloc, "entry"));
  let size = alloc.get_nth_param(0).expect("size").into_int_value();
  let mem = counted(alloc, raw.alloc, size)?;
  e(builder.build_return(Some(&mem)))?;

  // ds_alloc_rc(payload, length, capacity): a header, then the payload. `ds_alloc_map` does the same.
  for (name, raw) in [(ALLOC_RC, raw.alloc_rc), (ALLOC_MAP, raw.alloc)] {
    let alloc_rc = module.add_function(
      name,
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
    let block = counted(alloc_rc, raw, total)?;
    for (i, v) in [i64_t.const_int(1, false), length, capacity]
      .into_iter()
      .enumerate()
    {
      let field = unsafe {
        e(builder.build_gep(i64_t, block, &[i64_t.const_int(i as u64, false)], "header"))?
      };
      e(builder.build_store(field, v))?;
    }
    let data = unsafe { e(builder.build_gep(context.i8_type(), block, &[header_bytes], "data"))? };
    e(builder.build_return(Some(&data)))?;
  }

  // ds_realloc(block, old_size, new_size): grow a block (moving it if needed). Counted as
  // `new_size - old_size` more bytes; it's still one allocation.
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
  let call = match raw.realloc {
    Some(pool_realloc) => e(builder.build_call(
      pool_realloc,
      &[block.into(), old_size.into(), new_size.into()],
      "moved",
    ))?,
    None => e(builder.build_call(realloc, &[block.into(), new_size.into()], "moved"))?,
  };
  let ValueKind::Basic(moved) = call.try_as_basic_value() else {
    return Err("realloc returned no value".to_string());
  };
  if raw.realloc.is_none() {
    must_have(
      context,
      builder,
      realloc_fn,
      moved.into_pointer_value(),
      out_of_memory,
    )?;
  }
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
  e(builder.build_call(raw.free, &[ptr.into()], ""))?;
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
    let fmt = crate::llvm::strings::c_string(
      module,
      "ds_memory_fmt",
      "ds-memory: live=%lld allocations=%lld bytes=%lld\n",
    )?;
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

/// The functions under `ds_alloc`, `ds_free` and `ds_realloc`, which count: `malloc`'s, or
/// the pool's. `realloc` takes the old size too (`block, old_size, new_size`); `None` is
/// libc's `realloc`.
struct Raw<'ctx> {
  alloc: FunctionValue<'ctx>,
  /// For counted blocks, whose header comes first (but for maps).
  alloc_rc: FunctionValue<'ctx>,
  free: FunctionValue<'ctx>,
  realloc: Option<FunctionValue<'ctx>>,
}

/// The biggest block the pool gives; bigger ones are `malloc`'s.
const SMALL_LIMIT: u64 = 1024;
/// Blocks come in sizes of multiples of this, which is also their alignment, as `malloc`'s.
const GRAIN: u64 = 16;
/// Where the payload of a counted block of `malloc`'s starts: a multiple of a cache line, and of the longest vector
/// there is, so that reading one doesn't take two lines (docs/design/aligned-arrays.md).
const LINE: u64 = 64;
/// The most there can be before such a block, which starts `HEADER_BYTES` before that: the tag's 8, and then up to a
/// line's worth in steps of `malloc`'s alignment.
const BEFORE_ALIGNED: u64 = 8 + LINE - GRAIN;
/// What Linux's C library keeps before each block. It cuts them one after another, so where all the large ones and it
/// take whole lines, each is as far into one as the last, and `realloc` seldom puts one anywhere else.
const MALLOCS: u64 = 8;
/// The bytes the pool takes from `malloc` at a time, to cut blocks from.
const CHUNK_BYTES: u64 = 64 * 1024 - MALLOCS;
/// How far past the last block cut the chunk is always written to: the most a C library reads
/// at once (a 64-byte vector). `memcmp` and the like read past what they're given, with a mask
/// for what they mustn't. Where that's a page nothing has been written to yet, processors take
/// tens of times as long over it (90 ns rather than 1), for each string compared in that block.
const PAST_BYTES: u64 = 64;

/// Whether large pages are asked for unless a test says otherwise: on Linux, for x86-64, where they're 2 MB. macOS has nothing
/// to ask with, and on ARM they may be 512 MB. (`ds` compiles for what it runs on.)
pub(crate) const LARGE_PAGES: bool = cfg!(all(target_os = "linux", target_arch = "x86_64"));
/// The smallest block they're asked for. It has a whole one in it wherever it starts, and what's
/// given for room that's never used, up to 2 MB, is no more than half of it.
const LARGE_FROM: u64 = 4 * 1024 * 1024;
/// The variable that turns them off when it's `0`, as the program runs.
const LARGE_PAGES_VAR: &str = "DUCKSTRUCT_LARGE_PAGES";

/// Define `ds_large_pages(ptr mem, i64 total)`, which asks Linux for large pages (2 MB, not 4 KB)
/// for a block of `malloc`'s, if it's to be asked: large blocks are then given in far fewer
/// goes, and found quicker (docs/design/large-pages.md).
///
/// All the pages the block is in are marked, not only the parts that can be large. `realloc`
/// moves a block's pages without copying them only while they're all marked alike.
fn define_large_pages<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
) -> Result<FunctionValue<'ctx>, String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let (i8_t, i32_t, i64_t) = (context.i8_type(), context.i32_type(), context.i64_type());
  let ty = context
    .void_type()
    .fn_type(&[ptr_t.into(), i64_t.into()], false);
  let f = module.add_function("ds_large_pages", ty, None);
  f.set_linkage(Linkage::Private);
  for kind in ["noinline", "cold"] {
    let id = inkwell::attributes::Attribute::get_named_enum_kind_id(kind);
    f.add_attribute(
      inkwell::attributes::AttributeLoc::Function,
      context.create_enum_attribute(id, 0),
    );
  }
  let int = |n: u64| i64_t.const_int(n, false);
  let basic = |site: inkwell::values::CallSiteValue<'ctx>| match site.try_as_basic_value() {
    ValueKind::Basic(v) => Ok(v),
    _ => Err("LLVM backend: a C function gave no value".to_string()),
  };
  let eq = inkwell::IntPredicate::EQ;
  let [entry, given, ask, done] =
    ["entry", "given", "ask", "done"].map(|n| context.append_basic_block(f, n));
  builder.position_at_end(entry);
  let name = e(builder.build_global_string_ptr(LARGE_PAGES_VAR, "large_pages_var"))?;
  let getenv = libc(module, "getenv", ptr_t.fn_type(&[ptr_t.into()], false));
  let set = e(builder.build_call(getenv, &[name.as_pointer_value().into()], "set"))?;
  let set = basic(set)?.into_pointer_value();
  let unset = e(builder.build_is_null(set, "unset"))?;
  e(builder.build_conditional_branch(unset, ask, given))?;
  builder.position_at_end(given);
  let first = e(builder.build_load(i8_t, set, "first"))?.into_int_value();
  let zero = i8_t.const_int(b'0'.into(), false);
  let off = e(builder.build_int_compare(eq, first, zero, "off"))?;
  e(builder.build_conditional_branch(off, done, ask))?;
  builder.position_at_end(ask);
  let mem = f.get_nth_param(0).expect("mem").into_pointer_value();
  let total = f.get_nth_param(1).expect("total").into_int_value();
  // From the start of its first small page. `madvise` takes the last one whole.
  let start = e(builder.build_ptr_to_int(mem, i64_t, "start"))?;
  let past = e(builder.build_and(start, int(4095), "past"))?;
  let page = e(builder.build_int_sub(start, past, "page"))?;
  let page = e(builder.build_int_to_ptr(page, ptr_t, "page"))?;
  let bytes = e(builder.build_int_add(total, past, "bytes"))?;
  let madvise_t = i32_t.fn_type(&[ptr_t.into(), i64_t.into(), i32_t.into()], false);
  let madvise = libc(module, "madvise", madvise_t);
  // `MADV_HUGEPAGE`. Whether it did anything makes no difference to the program.
  let advice = i32_t.const_int(14, false);
  let args = [page.into(), bytes.into(), advice.into()];
  e(builder.build_call(madvise, &args, ""))?;
  e(builder.build_unconditional_branch(done))?;
  builder.position_at_end(done);
  e(builder.build_return(None))?;
  Ok(f)
}

/// Whether the C library is one that `keep_memory` says something to: glibc.
pub(crate) const KEEPS_MEMORY: bool = cfg!(all(target_os = "linux", target_env = "gnu"));

/// The size of the block that `main` starts with giving back.
const KEPT: u64 = 4 << 20;

/// Has a program that allocates keep up to 8 MB that it's done with, for what it allocates next. Linux's
/// C library gives back all but 128 kB at a time, to then ask for it again, until a program frees a block
/// of its own size: from then on it keeps twice as much. So `main` frees one first.
pub(crate) fn keep_memory<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  main: FunctionValue<'ctx>,
) -> Result<(), String> {
  let Some(malloc) = module.get_function("malloc") else {
    return Ok(());
  };
  let ptr_t = context.ptr_type(AddressSpace::default());
  let void_t = context.void_type();
  let free = libc(module, "free", void_t.fn_type(&[ptr_t.into()], false));
  let f = module.add_function("ds_keep_memory", void_t.fn_type(&[], false), None);
  f.set_linkage(Linkage::Private);
  let [entry, made, done] = ["entry", "made", "done"].map(|n| context.append_basic_block(f, n));
  let b = context.create_builder();
  b.position_at_end(entry);
  let size = context.i64_type().const_int(KEPT, false);
  let block = e(b.build_call(malloc, &[size.into()], "block"))?;
  let ValueKind::Basic(block) = block.try_as_basic_value() else {
    return Err("malloc gave no value".to_string());
  };
  let block = block.into_pointer_value();
  let none = e(b.build_is_null(block, "none"))?;
  e(b.build_conditional_branch(none, done, made))?;
  b.position_at_end(made);
  // (LLVM leaves out a block that nothing is written to.)
  let write = e(b.build_store(block, context.i8_type().const_zero()))?;
  write.set_volatile(true).map_err(|x| x.to_string())?;
  e(b.build_call(free, &[block.into()], ""))?;
  e(b.build_unconditional_branch(done))?;
  b.position_at_end(done);
  e(b.build_return(None))?;

  let entry = main.get_first_basic_block().ok_or("`main` has no body")?;
  match entry.get_first_instruction() {
    Some(first) => b.position_before(&first),
    None => b.position_at_end(entry),
  }
  e(b.build_call(f, &[], ""))?;
  Ok(())
}

/// The global that holds `thread.c`'s function for free blocks of other threads.
const POOL_MORE: &str = "ds_pool_more";
pub(crate) const POOL_LISTS: &str = "ds_pool_lists";
pub(crate) const POOL_ASK: &str = "ds_pool_ask";

/// Lets `thread.c` move free blocks between threads: `ds_pool_ask(ptr f)` has the pool ask `f` for
/// a block before it makes one, and `ds_pool_lists() -> ptr` gives the running thread's lists (null
/// where there's no pool).
pub(crate) fn share_pool<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
) -> Result<(), String> {
  if module.get_function(POOL_LISTS).is_some() {
    return Ok(());
  }
  let ptr_t = context.ptr_type(AddressSpace::default());
  let f = module.add_function(POOL_LISTS, ptr_t.fn_type(&[], false), None);
  let b = context.create_builder();
  b.position_at_end(context.append_basic_block(f, "entry"));
  let lists = match module.get_global("ds_free_blocks") {
    Some(lists) => {
      let here = super::tasks::intrinsic(module, "llvm.threadlocal.address", &[ptr_t.into()])?;
      let site = e(b.build_call(here, &[lists.as_pointer_value().into()], "here"))?;
      match site.try_as_basic_value() {
        ValueKind::Basic(v) => v.into_pointer_value(),
        _ => return Err("llvm.threadlocal.address gave no value".to_string()),
      }
    }
    None => ptr_t.const_null(),
  };
  e(b.build_return(Some(&lists)))?;
  let void_t = context.void_type();
  let ask = module.add_function(POOL_ASK, void_t.fn_type(&[ptr_t.into()], false), None);
  b.position_at_end(context.append_basic_block(ask, "entry"));
  if let Some(more) = module.get_global(POOL_MORE) {
    let f = ask.get_nth_param(0).expect("function");
    e(b.build_store(more.as_pointer_value(), f))?;
  }
  e(b.build_return(None))?;
  Ok(())
}

/// Define the pool: `ds_pool_alloc(i64 size) -> ptr`, `ds_pool_free(ptr)` (not null) and
/// `ds_pool_realloc(ptr, i64 old_size, i64 new_size) -> ptr`.
///
/// Every block has 8 bytes before it that say what it is: its size class `c` (it has room for
/// `c * GRAIN` bytes), or for a block of `malloc`'s, how far from it that starts, which is
/// below 0. Those of a class have `GRAIN` bytes before them, as have `malloc`'s, but for
/// counted ones (`ds_pool_alloc_rc`), which start where their payload is at a multiple of
/// `LINE`. Only those may grow. A free block of class `c` is on the list `ds_free_blocks[c]`,
/// linked through its first 8 bytes. Blocks are cut, in order, from a chunk the pool takes
/// from `malloc` (`ds_pool_cut`), when the list for their size is empty; chunks and blocks
/// are never given back to `malloc`, but freed blocks are used again.
///
/// The lists and the chunk being cut are each thread's own (thread-local), so a thread
/// that allocates (the file helper, `llvm::io`) needs no lock. A block freed on another
/// thread than the one it came from goes on that thread's list, and from there to those that
/// need one, in a program that starts threads (`share_pool`).
fn define_pool<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  large_pages: bool,
  out_of_memory: FunctionValue<'ctx>,
) -> Result<Raw<'ctx>, String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i64_t = context.i64_type();
  let i8_t = context.i8_type();
  let void_t = context.void_type();
  let malloc = libc(module, "malloc", ptr_t.fn_type(&[i64_t.into()], false));
  let free = libc(module, "free", void_t.fn_type(&[ptr_t.into()], false));
  let realloc = libc(
    module,
    "realloc",
    ptr_t.fn_type(&[ptr_t.into(), i64_t.into()], false),
  );
  let classes = (SMALL_LIMIT / GRAIN + 1) as u32;
  let lists_t = ptr_t.array_type(classes);
  // A thread-local's address is taken through `llvm.threadlocal.address` where it's used,
  // so it isn't worked out once and kept (in a coroutine's frame, past a wait).
  let tls_address = super::tasks::intrinsic(module, "llvm.threadlocal.address", &[ptr_t.into()])?;
  let here = |g: GlobalValue<'ctx>| -> Result<inkwell::values::PointerValue<'ctx>, String> {
    let site = e(builder.build_call(tls_address, &[g.as_pointer_value().into()], "here"))?;
    match site.try_as_basic_value() {
      ValueKind::Basic(v) => Ok(v.into_pointer_value()),
      _ => Err("llvm.threadlocal.address gave no value".to_string()),
    }
  };
  let thread_global = |name: &str, ty: inkwell::types::BasicTypeEnum<'ctx>| {
    let g = module.add_global(ty, None, name);
    g.set_initializer(&ty.const_zero());
    g.set_linkage(Linkage::Private);
    g.set_thread_local_mode(Some(inkwell::ThreadLocalMode::LocalExecTLSModel));
    g
  };
  let lists = thread_global("ds_free_blocks", lists_t.into());
  let next_cut = thread_global("ds_pool_next", ptr_t.into());
  let chunk_end = thread_global("ds_pool_end", ptr_t.into());
  // What `thread.c` gives blocks that other threads freed with, in a program that has threads
  // (`share_pool`). In any other nothing sets it, so it goes.
  let more = module.add_global(ptr_t, None, POOL_MORE);
  more.set_initializer(&ptr_t.const_null());
  more.set_linkage(Linkage::Private);
  let int = |n: u64| i64_t.const_int(n, false);
  let at = |base, offset| unsafe { e(builder.build_gep(i8_t, base, &[offset], "at")) };
  let call = |f: FunctionValue<'ctx>, args: &[BasicMetadataValueEnum<'ctx>], name: &str| {
    let site = e(builder.build_call(f, args, name))?;
    match site.try_as_basic_value() {
      ValueKind::Basic(v) => Ok(v.into_pointer_value()),
      _ => Err(format!("{} gave no value", name)),
    }
  };
  let large_pages = match large_pages {
    true => Some(define_large_pages(context, module, builder)?),
    false => None,
  };
  // Asks for large pages for `mem`, of `total` bytes, if it's one to. Goes on in a new block.
  let ask_large = |f, mem: inkwell::values::PointerValue<'ctx>, total: IntValue<'ctx>| {
    let Some(ask) = large_pages else {
      return Ok::<_, String>(());
    };
    let [huge, on] = ["huge", "on"].map(|n| context.append_basic_block(f, n));
    let uge = inkwell::IntPredicate::UGE;
    let is_huge = e(builder.build_int_compare(uge, total, int(LARGE_FROM), "is_huge"))?;
    e(builder.build_conditional_branch(is_huge, huge, on))?;
    builder.position_at_end(huge);
    e(builder.build_call(ask, &[mem.into(), total.into()], ""))?;
    e(builder.build_unconditional_branch(on))?;
    builder.position_at_end(on);
    Ok(())
  };
  let list_of = |class| -> Result<inkwell::values::PointerValue<'ctx>, String> {
    unsafe { e(builder.build_gep(lists_t, here(lists)?, &[int(0), class], "list")) }
  };

  // ds_pool_cut(class): one that another thread freed if there is one, or else a new block of
  // `class`, cut from this thread's chunk, or from a new one when what's left of it is too
  // small. Not on the way of most allocations.
  let cut = module.add_function("ds_pool_cut", ptr_t.fn_type(&[i64_t.into()], false), None);
  cut.set_linkage(Linkage::Private);
  for kind in ["noinline", "cold"] {
    let id = inkwell::attributes::Attribute::get_named_enum_kind_id(kind);
    cut.add_attribute(
      inkwell::attributes::AttributeLoc::Function,
      context.create_enum_attribute(id, 0),
    );
  }
  let [start, ask, asked, entry, fresh, take] =
    ["start", "ask", "asked", "cut", "fresh", "take"].map(|n| context.append_basic_block(cut, n));
  builder.position_at_end(start);
  let class = cut.get_nth_param(0).expect("class").into_int_value();
  let asks = e(builder.build_load(ptr_t, more.as_pointer_value(), "more"))?.into_pointer_value();
  let alone = e(builder.build_is_null(asks, "alone"))?;
  e(builder.build_conditional_branch(alone, entry, ask))?;
  builder.position_at_end(ask);
  let more_t = ptr_t.fn_type(&[i64_t.into()], false);
  let site = e(builder.build_indirect_call(more_t, asks, &[class.into()], "freed"))?;
  let ValueKind::Basic(freed) = site.try_as_basic_value() else {
    return Err("ds_pool_more gave no value".to_string());
  };
  let none = e(builder.build_is_null(freed.into_pointer_value(), "none"))?;
  e(builder.build_conditional_branch(none, entry, asked))?;
  builder.position_at_end(asked);
  e(builder.build_return(Some(&freed)))?;
  builder.position_at_end(entry);
  let block_bytes = e(builder.build_int_mul(class, int(GRAIN), "bytes"))?;
  let slot = e(builder.build_int_add(block_bytes, int(GRAIN), "slot"))?;
  let (next_at, end_at) = (here(next_cut)?, here(chunk_end)?);
  let next = e(builder.build_load(ptr_t, next_at, "next"))?.into_pointer_value();
  let end = e(builder.build_load(ptr_t, end_at, "end"))?.into_pointer_value();
  let next_n = e(builder.build_ptr_to_int(next, i64_t, "next_n"))?;
  let end_n = e(builder.build_ptr_to_int(end, i64_t, "end_n"))?;
  let left = e(builder.build_int_sub(end_n, next_n, "left"))?;
  // A null chunk has nothing left (`end - next` is 0).
  let wanted = e(builder.build_int_add(slot, int(PAST_BYTES), "wanted"))?;
  let fits = e(builder.build_int_compare(inkwell::IntPredicate::UGE, left, wanted, "fits"))?;
  e(builder.build_conditional_branch(fits, take, fresh))?;
  builder.position_at_end(fresh);
  let chunk = call(malloc, &[int(CHUNK_BYTES).into()], "chunk")?;
  must_have(context, builder, cut, chunk, out_of_memory)?;
  let given = builder.get_insert_block().expect("a block");
  let chunk_end_v = at(chunk, int(CHUNK_BYTES))?;
  e(builder.build_store(end_at, chunk_end_v))?;
  e(builder.build_unconditional_branch(take))?;
  builder.position_at_end(take);
  let from = e(builder.build_phi(ptr_t, "from"))?;
  from.add_incoming(&[(&next, entry), (&chunk, given)]);
  let from = from.as_basic_value().into_pointer_value();
  let after = at(from, slot)?;
  e(builder.build_store(next_at, after))?;
  let past = at(after, int(PAST_BYTES - 1))?;
  e(builder.build_store(past, i8_t.const_zero()))?;
  let tag = at(from, int(GRAIN - 8))?;
  e(builder.build_store(tag, class))?;
  let block = at(from, int(GRAIN))?;
  e(builder.build_return(Some(&block)))?;

  // ds_pool_alloc(size): a free block of its class, else a new one; `malloc`'s above
  // `SMALL_LIMIT`.
  let alloc = module.add_function("ds_pool_alloc", ptr_t.fn_type(&[i64_t.into()], false), None);
  alloc.set_linkage(Linkage::Private);
  let [entry, small, reuse, new, large] =
    ["entry", "small", "reuse", "new", "large"].map(|n| context.append_basic_block(alloc, n));
  builder.position_at_end(entry);
  let size = alloc.get_nth_param(0).expect("size").into_int_value();
  let is_small = e(builder.build_int_compare(
    inkwell::IntPredicate::ULE,
    size,
    int(SMALL_LIMIT),
    "is_small",
  ))?;
  e(builder.build_conditional_branch(is_small, small, large))?;
  builder.position_at_end(small);
  // (There's no class 0, so a block of no bytes is of class 1.)
  let empty = e(builder.build_int_compare(inkwell::IntPredicate::EQ, size, int(0), "empty"))?;
  let size1 = e(builder.build_select(empty, int(1), size, "size1"))?.into_int_value();
  let rounded = e(builder.build_int_add(size1, int(GRAIN - 1), "rounded"))?;
  let class =
    e(builder.build_right_shift(rounded, int(GRAIN.trailing_zeros() as u64), false, "class"))?;
  let list = list_of(class)?;
  let head = e(builder.build_load(ptr_t, list, "head"))?.into_pointer_value();
  let none = e(builder.build_is_null(head, "none"))?;
  e(builder.build_conditional_branch(none, new, reuse))?;
  builder.position_at_end(reuse);
  let rest = e(builder.build_load(ptr_t, head, "rest"))?;
  e(builder.build_store(list, rest))?;
  e(builder.build_return(Some(&head)))?;
  builder.position_at_end(new);
  let made = call(cut, &[class.into()], "made")?;
  e(builder.build_return(Some(&made)))?;
  builder.position_at_end(large);
  let total = e(builder.build_int_add(size, int(GRAIN), "total"))?;
  let mem = call(malloc, &[total.into()], "mem")?;
  must_have(context, builder, alloc, mem, out_of_memory)?;
  ask_large(alloc, mem, total)?;
  let tag = at(mem, int(GRAIN - 8))?;
  let back = i64_t.const_int((-(GRAIN as i64)) as u64, true);
  e(builder.build_store(tag, back))?;
  let block = at(mem, int(GRAIN))?;
  e(builder.build_return(Some(&block)))?;

  // How far into `mem`, which `malloc` gave, a counted block starts: the first place with room for the
  // tag before it where what's after its header is at a multiple of `LINE`.
  let aligned = |mem: inkwell::values::PointerValue<'ctx>| -> Result<IntValue<'ctx>, String> {
    let start = e(builder.build_ptr_to_int(mem, i64_t, "start"))?;
    let past = e(builder.build_int_sub(int(LINE - HEADER_BYTES - 8), start, ""))?;
    let past = e(builder.build_and(past, int(LINE - 1), "past"))?;
    e(builder.build_int_add(past, int(8), "before"))
  };
  // What to ask `malloc` for, for a counted block of `size` bytes (see `MALLOCS`).
  let with_room = |size: IntValue<'ctx>| -> Result<IntValue<'ctx>, String> {
    let most = int(BEFORE_ALIGNED + MALLOCS + LINE - 1);
    let most = e(builder.build_int_add(size, most, "most"))?;
    let lines = e(builder.build_and(most, int(!(LINE - 1)), "lines"))?;
    e(builder.build_int_sub(lines, int(MALLOCS), "total"))
  };
  // The block `before` bytes into `mem`, which now says so.
  let tagged = |mem, before: IntValue<'ctx>| {
    let block = at(mem, before)?;
    let tag = at(block, i64_t.const_int((-8i64) as u64, true))?;
    e(builder.build_store(tag, e(builder.build_int_neg(before, "back"))?))?;
    Ok::<_, String>(block)
  };

  // ds_pool_alloc_rc(size): the same for a counted block, of `size` bytes with its header.
  let alloc_rc = module.add_function(
    "ds_pool_alloc_rc",
    ptr_t.fn_type(&[i64_t.into()], false),
    None,
  );
  alloc_rc.set_linkage(Linkage::Private);
  let [entry, small, large] =
    ["entry", "small", "large"].map(|n| context.append_basic_block(alloc_rc, n));
  builder.position_at_end(entry);
  let size = alloc_rc.get_nth_param(0).expect("size").into_int_value();
  let is_small = e(builder.build_int_compare(
    inkwell::IntPredicate::ULE,
    size,
    int(SMALL_LIMIT),
    "is_small",
  ))?;
  e(builder.build_conditional_branch(is_small, small, large))?;
  builder.position_at_end(small);
  let block = call(alloc, &[size.into()], "block")?;
  e(builder.build_return(Some(&block)))?;
  builder.position_at_end(large);
  let total = with_room(size)?;
  let mem = call(malloc, &[total.into()], "mem")?;
  must_have(context, builder, alloc_rc, mem, out_of_memory)?;
  ask_large(alloc_rc, mem, total)?;
  let block = tagged(mem, aligned(mem)?)?;
  e(builder.build_return(Some(&block)))?;

  // The class a block says it is, or how far from it `malloc`'s starts.
  let class_of = |block| -> Result<IntValue<'ctx>, String> {
    let tag = at(block, i64_t.const_int((-8i64) as u64, true))?;
    Ok(e(builder.build_load(i64_t, tag, "class"))?.into_int_value())
  };

  let is_mapped = |class| {
    let tag = i64_t.const_int(MAPPED as u64, true);
    e(builder.build_int_compare(inkwell::IntPredicate::EQ, class, tag, "mapped"))
  };

  // ds_pool_free(block): onto the list of its class, or back to `malloc`, or the system if it's a file.
  let free_fn = module.add_function("ds_pool_free", void_t.fn_type(&[ptr_t.into()], false), None);
  free_fn.set_linkage(Linkage::Private);
  let [entry, keep, large, give, unmap] =
    ["entry", "keep", "large", "give", "unmap"].map(|n| context.append_basic_block(free_fn, n));
  builder.position_at_end(entry);
  let block = free_fn
    .get_nth_param(0)
    .expect("block")
    .into_pointer_value();
  let class = class_of(block)?;
  let mallocs = e(builder.build_int_compare(inkwell::IntPredicate::SLT, class, int(0), "mallocs"))?;
  e(builder.build_conditional_branch(mallocs, large, keep))?;
  builder.position_at_end(keep);
  let list = list_of(class)?;
  let head = e(builder.build_load(ptr_t, list, "head"))?;
  e(builder.build_store(block, head))?;
  e(builder.build_store(list, block))?;
  e(builder.build_return(None))?;
  builder.position_at_end(large);
  let mapped = is_mapped(class)?;
  e(builder.build_conditional_branch(mapped, unmap, give))?;
  builder.position_at_end(unmap);
  let back = |n: i64| at(block, i64_t.const_int(-n as u64, true));
  let base = e(builder.build_load(ptr_t, back(24)?, "base"))?;
  let bytes = e(builder.build_load(i64_t, back(16)?, "bytes"))?;
  let munmap_t = context
    .i32_type()
    .fn_type(&[ptr_t.into(), i64_t.into()], false);
  let munmap = libc(module, "munmap", munmap_t);
  e(builder.build_call(munmap, &[base.into(), bytes.into()], ""))?;
  e(builder.build_return(None))?;
  builder.position_at_end(give);
  let start = at(block, class)?;
  e(builder.build_call(free, &[start.into()], ""))?;
  e(builder.build_return(None))?;

  // ds_pool_realloc(block, old_size, new_size): a counted block itself while it has room; else
  // a new one, with what it held. `malloc`'s stay `malloc`'s, and what's in one is moved along if
  // `realloc` has put it where its payload isn't at a multiple of `LINE` (never one of whole pages). A
  // mapped file is copied to a new one.
  let realloc_fn = module.add_function(
    "ds_pool_realloc",
    ptr_t.fn_type(&[ptr_t.into(), i64_t.into(), i64_t.into()], false),
    None,
  );
  realloc_fn.set_linkage(Linkage::Private);
  let [entry, pooled, same, moved, large, along, done, own] = [
    "entry", "pooled", "same", "moved", "large", "along", "done", "own",
  ]
  .map(|n| context.append_basic_block(realloc_fn, n));
  builder.position_at_end(entry);
  let param = |i| realloc_fn.get_nth_param(i).expect("parameter");
  let block = param(0).into_pointer_value();
  let old_size = param(1).into_int_value();
  let new_size = param(2).into_int_value();
  let class = class_of(block)?;
  let mallocs = e(builder.build_int_compare(inkwell::IntPredicate::SLT, class, int(0), "mallocs"))?;
  e(builder.build_conditional_branch(mallocs, large, pooled))?;
  builder.position_at_end(pooled);
  let room = e(builder.build_int_mul(class, int(GRAIN), "room"))?;
  let fits = e(builder.build_int_compare(inkwell::IntPredicate::ULE, new_size, room, "fits"))?;
  e(builder.build_conditional_branch(fits, same, moved))?;
  builder.position_at_end(same);
  e(builder.build_return(Some(&block)))?;
  builder.position_at_end(moved);
  let to = call(alloc_rc, &[new_size.into()], "to")?;
  e(builder.build_memcpy(to, 8, block, GRAIN as u32, old_size))?;
  e(builder.build_call(free_fn, &[block.into()], ""))?;
  e(builder.build_return(Some(&to)))?;
  builder.position_at_end(large);
  let mapped = is_mapped(class)?;
  e(builder.build_conditional_branch(mapped, moved, own))?;
  builder.position_at_end(own);
  let start = at(block, class)?;
  let total = with_room(new_size)?;
  let mem = call(realloc, &[start.into(), total.into()], "mem")?;
  must_have(context, builder, realloc_fn, mem, out_of_memory)?;
  ask_large(realloc_fn, mem, total)?;
  let before = aligned(mem)?;
  let was = e(builder.build_int_neg(class, "was"))?;
  let stays = e(builder.build_int_compare(inkwell::IntPredicate::EQ, before, was, "stays"))?;
  e(builder.build_conditional_branch(stays, done, along))?;
  builder.position_at_end(along);
  let (to, from) = (at(mem, before)?, at(mem, was)?);
  e(builder.build_memmove(to, 8, from, 8, old_size))?;
  e(builder.build_unconditional_branch(done))?;
  builder.position_at_end(done);
  let to = tagged(mem, before)?;
  e(builder.build_return(Some(&to)))?;

  builder.clear_insertion_position();
  Ok(Raw {
    alloc,
    alloc_rc,
    free: free_fn,
    realloc: Some(realloc_fn),
  })
}
