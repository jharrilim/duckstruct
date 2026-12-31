//! The runtime every module declares (memory, the stdlib externals), optimization, and
//! object-file emission.

use std::collections::HashMap;
use std::path::Path;
use tycheck::asserts::{HERE, STOP, WRITTEN};

use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::passes::PassBuilderOptions;
use inkwell::targets::{
  CodeModel, FileType, InitializationConfig, RelocMode, Target, TargetMachine,
};
use inkwell::values::{BasicValue, FunctionValue};
use inkwell::AddressSpace;
use inkwell::OptimizationLevel;

use super::LlvmGenerator;
use crate::OptLevel;

/// Has LLVM start each innermost loop at a multiple of 64 bytes, a cache line, where it makes
/// optimized code for x86-64. It starts them at multiples of 16 otherwise, so a short loop may
/// be in one line or across two, by what's before it, and take 5 to 10% longer for it. Outer
/// loops go round less, and aligning them too gives nothing more.
///
/// The setting is LLVM's own, and for all it does in this process. There's none for one target
/// machine in its C interface. LLVM ends the process if it doesn't know the setting, so tests
/// say so if a later version drops it.
fn align_loops() {
  #[cfg(target_arch = "x86_64")]
  {
    static SET: std::sync::Once = std::sync::Once::new();
    SET.call_once(|| {
      let arguments = [
        c"ds".as_ptr(),
        c"-x86-experimental-pref-innermost-loop-alignment=6".as_ptr(),
      ];
      // SAFETY: the arguments are C strings that live as long as the process, and as many as
      // it's told. It's done once, before this function's first caller makes any code.
      unsafe {
        inkwell::llvm_sys::support::LLVMParseCommandLineOptions(
          arguments.len() as i32,
          arguments.as_ptr(),
          std::ptr::null(),
        )
      }
    });
  }
}

/// A target machine for the host's system and architecture, which both optimization and
/// object emission use. It's for any processor of that architecture, not this one with
/// its extensions: programs are copied to other machines (a container built here and run
/// on a server), where an instruction the processor lacks would kill them. (Some loops are made
/// for wider ones too, which are only gone to on one: see `mir/wide.rs`.) The code can be
/// loaded at any address, as the executables systems' C compilers link by default are.
///
/// At `OptLevel::None` it selects instructions with LLVM's fast selector, which is what
/// makes unoptimized IR quick to compile: the default one spends longer on it than on
/// optimized IR, there being more of it.
pub(crate) fn host_target_machine(level: OptLevel) -> Result<TargetMachine, String> {
  Target::initialize_native(&InitializationConfig::default())
    .map_err(|e| format!("Failed to initialize native target: {}", e))?;
  align_loops();

  let triple = TargetMachine::get_default_triple();
  let target =
    Target::from_triple(&triple).map_err(|e| format!("Failed to get target for triple: {}", e))?;

  target
    .create_target_machine(
      &triple,
      "generic",
      "",
      match level {
        OptLevel::None => OptimizationLevel::None,
        OptLevel::Full => OptimizationLevel::Default,
      },
      RelocMode::PIC,
      CodeModel::Default,
    )
    .ok_or_else(|| "Failed to create target machine".to_string())
}

/// What's called from outside the module: `main` by the system, and the rest by the C
/// runtimes (`net.c`, `sqlite.c`, `window.c`, `audio.c`, `crypto.c`, `compress.c`, `big.c`, `thread.c`) linked with it.
pub(super) const CALLED_FROM_OUTSIDE: [&str; 14] = [
  "main",
  super::net::FINISH,
  super::net::BLOCK,
  super::net::MAPPED,
  super::sqlite::BLOCK,
  super::window::BLOCK,
  super::audio::BLOCK,
  super::tasks::READY_PUSH_NODE,
  super::crypto::BLOCK,
  super::compress::BLOCK,
  super::big::BLOCK,
  super::ffi::BLOCK,
  super::runtime::POOL_LISTS,
  super::runtime::POOL_ASK,
];

/// What a shared library runs as it's loaded (`kind = "library"`): the top level, `main`
/// renamed so that it's the library's own (C's program has its own `main`), run by the
/// loader as a constructor.
pub(crate) const LIBRARY_LOAD: &str = "ds_library_load";

/// What a shared library runs as it's unloaded, when it has anything to: the memory report.
pub(crate) const LIBRARY_UNLOAD: &str = "ds_library_unload";

/// Makes `module` a shared library's: its `main` is run as the library is loaded, and isn't
/// the library's `main`. A top level that awaits is refused: nothing waits as it loads.
pub(crate) fn load_as_library<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
) -> Result<(), String> {
  if module
    .get_function("ds_top")
    .is_some_and(|f| f.count_basic_blocks() > 0)
  {
    return Err(
      "a library's top level awaits, but it runs as C loads the library, which waits for nothing: await in an exported function instead"
        .to_string(),
    );
  }
  // Each thread's own globals, found as a library's are: a program's are at a fixed place
  // from the thread's, which a library `dlopen` loads can't count on.
  for g in module.get_globals() {
    if g.get_thread_local_mode().is_some() {
      g.set_thread_local_mode(Some(inkwell::ThreadLocalMode::LocalDynamicTLSModel));
    }
  }
  let Some(main) = module.get_function("main") else {
    return Ok(());
  };
  main.as_global_value().set_name(LIBRARY_LOAD);
  main.set_linkage(Linkage::Internal);
  // Its address in the loader's list of what to run (not `llvm.global_ctors`, which LLVM
  // puts in `.ctors` here, which today's loaders don't run), kept by `llvm.used`.
  let ptr = context.ptr_type(AddressSpace::default());
  let listed = |name: &str, f: FunctionValue<'ctx>, section: &str| {
    let g = module.add_global(ptr, None, name);
    g.set_linkage(Linkage::Private);
    g.set_initializer(&f.as_global_value().as_pointer_value());
    g.set_section(Some(section));
    g.as_pointer_value()
  };
  let mut kept = vec![listed(
    "ds_library_loads",
    main,
    if cfg!(target_os = "macos") {
      "__DATA,__mod_init_func,mod_init_funcs"
    } else {
      ".init_array"
    },
  )];
  if let Some(unload) = module.get_function(LIBRARY_UNLOAD) {
    kept.push(listed(
      "ds_library_unloads",
      unload,
      if cfg!(target_os = "macos") {
        "__DATA,__mod_term_func,mod_term_funcs"
      } else {
        ".fini_array"
      },
    ));
  }
  let used = module.add_global(ptr.array_type(kept.len() as u32), None, "llvm.used");
  used.set_linkage(Linkage::Appending);
  used.set_section(Some("llvm.metadata"));
  used.set_initializer(&ptr.const_array(&kept));
  Ok(())
}

/// The attribute of a function C calls by its name (`export f`), which stays outside's.
pub(crate) const EXPORTED: &str = "ds-export";

/// Makes every other function and global the module defines its own, so that LLVM drops
/// those nothing uses. A linked module is lowered whole: without this, a program that only
/// takes one function from `http` would carry all of its client and server.
fn keep_to_itself(module: &Module) {
  for f in module.get_functions() {
    let called = f
      .get_name()
      .to_str()
      .is_ok_and(|name| CALLED_FROM_OUTSIDE.contains(&name))
      || f
        .get_string_attribute(inkwell::attributes::AttributeLoc::Function, EXPORTED)
        .is_some();
    if f.count_basic_blocks() > 0 && !called {
      f.set_linkage(Linkage::Internal);
    }
  }
  for g in module.get_globals() {
    if g.get_initializer().is_some() && g.get_linkage() == Linkage::External {
      g.set_linkage(Linkage::Internal);
    }
  }
}

/// Checks `module` with LLVM's verifier, and makes it ready to be optimized for this machine.
fn ready(module: &Module, level: OptLevel) -> Result<TargetMachine, String> {
  module
    .verify()
    .map_err(|e| format!("LLVM backend produced invalid IR: {}", e.to_string_lossy()))?;
  let machine = host_target_machine(level)?;
  // Optimize for the machine the object is compiled for: without its data layout, LLVM
  // assumes a default one (where, for one, 64-bit integers are only 4-byte aligned).
  module.set_triple(&machine.get_triple());
  module.set_data_layout(&machine.get_target_data().get_data_layout());
  keep_to_itself(module);
  // Frame pointers in every function that calls another, for backtraces to follow.
  let frame_pointer = module
    .get_context()
    .create_string_attribute("frame-pointer", "non-leaf");
  for f in module
    .get_functions()
    .filter(|f| f.count_basic_blocks() > 0)
  {
    f.add_attribute(AttributeLoc::Function, frame_pointer);
  }
  Ok(machine)
}

/// `ready`, and without what the program never uses: how a module is cut into units (see `units`),
/// each then optimized by itself.
pub(crate) fn without_unused(module: &Module, level: OptLevel) -> Result<(), String> {
  let machine = ready(module, level)?;
  module
    .run_passes("globaldce", &machine, PassBuilderOptions::create())
    .map_err(|e| format!("LLVM optimization failed: {}", e.to_string_lossy()))
}

/// LLVM's standard passes at `level`. At `OptLevel::None` they optimize nothing but still lower
/// coroutines (async functions), which LLVM's coroutine passes must do at every level.
pub(crate) fn pipeline(level: OptLevel) -> &'static str {
  match level {
    OptLevel::None => "default<O0>",
    OptLevel::Full => "default<O2>",
  }
}

/// What finds a program's mistakes with memory as it runs, for tests.
pub(crate) struct Sanitizer {
  /// `clang`'s name for it, in `-fsanitize`.
  pub name: &'static str,
  /// The LLVM pass that instruments a program for it.
  pass: &'static str,
  /// The attribute of the functions that the pass is for.
  attribute: &'static str,
}

pub(crate) const ADDRESS_SANITIZER: Sanitizer = Sanitizer {
  name: "address",
  pass: "asan",
  attribute: "sanitize_address",
};

pub(crate) const THREAD_SANITIZER: Sanitizer = Sanitizer {
  name: "thread",
  pass: "tsan-module,function(tsan)",
  attribute: "sanitize_thread",
};

/// Check `module` with LLVM's verifier, then run LLVM's standard optimization pipeline
/// (`default<O2>`: inlining, constant propagation, dead code removal, ...) over it, once
/// what the program never uses is dropped (at `OptLevel::Full`: see `pipeline`). The
/// `OptimizationLevel` of the target machine only affects machine-code generation, so
/// without this the generated IR would be compiled as is.
///
/// With a `sanitizer`, every defined function is also instrumented for it, so the object must be
/// linked with its `-fsanitize`.
pub(crate) fn optimize(
  module: &Module,
  level: OptLevel,
  sanitizer: Option<&Sanitizer>,
) -> Result<(), String> {
  let machine = ready(module, level)?;
  // What's never used goes first, so that no time goes into optimizing it.
  let mut passes = format!("globaldce,{}", pipeline(level));
  if let Some(Sanitizer {
    pass, attribute, ..
  }) = sanitizer
  {
    let kind = Attribute::get_named_enum_kind_id(attribute);
    let attribute = module.get_context().create_enum_attribute(kind, 0);
    for f in module
      .get_functions()
      .filter(|f| f.count_basic_blocks() > 0)
    {
      f.add_attribute(AttributeLoc::Function, attribute);
    }
    passes.push(',');
    passes.push_str(pass);
  }
  module
    .run_passes(&passes, &machine, PassBuilderOptions::create())
    .map_err(|e| format!("LLVM optimization failed: {}", e.to_string_lossy()))?;
  still_valid(module)
}

/// Checks with LLVM's verifier, in a debug build of the compiler, that what LLVM's passes made of `module`
/// is valid. What isn't is their mistake, but the program is the one to crash, or LLVM as it makes code of
/// it, or neither does.
pub(crate) fn still_valid(module: &Module) -> Result<(), String> {
  if !cfg!(debug_assertions) {
    return Ok(());
  }
  module
    .verify()
    .map_err(|e| format!("LLVM made invalid IR: {}", e.to_string_lossy()))
}

/// Whether `module` uses the outside function `name`: once it's optimized, whether the
/// program can reach it.
pub(crate) fn uses(module: &Module, name: &str) -> bool {
  module.get_function(name).is_some_and(|f| {
    f.as_global_value()
      .as_pointer_value()
      .get_first_use()
      .is_some()
  })
}

pub(crate) fn emit_object_file(
  module: &Module,
  level: OptLevel,
  path: &Path,
) -> Result<(), String> {
  host_target_machine(level)?
    .write_to_file(module, FileType::Object, path)
    .map_err(|e| format!("Failed to write object file: {}", e))
}

/// Define the memory runtime (`ds_alloc`, `ds_free`) and declare the external (stdlib)
/// functions, defining the ones implemented in the module (`print`, `read`, `write`). Returns the externals by source name.
pub(crate) fn declare_runtime<'ctx>(
  generator: &LlvmGenerator<'_>,
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &inkwell::builder::Builder<'ctx>,
  number_text: bool,
) -> Result<HashMap<String, FunctionValue<'ctx>>, String> {
  let external_functions = generator.external_functions();
  let f64_type = context.f64_type();
  let i8_ptr_ty = context.ptr_type(AddressSpace::default());
  // Every allocation goes through the runtime's `ds_alloc`.
  // AddressSanitizer finds memory used after it's freed only in what `malloc` gives: blocks
  // kept for reuse would hide that.
  let pooled = !generator.address_sanitizer();
  let (report, large_pages) = (generator.memory_report(), generator.large_pages());
  super::runtime::define(context, module, builder, report, pooled, large_pages)?;
  let mut functions: HashMap<String, FunctionValue> = HashMap::new();

  // By name, so the module's declarations come in the same order every time.
  let mut external_names: Vec<(&String, &usize)> = external_functions.iter().collect();
  external_names.sort();
  for (name, param_count) in external_names {
    // `assert`, what it's written with, and the leaves lowered inline (`json`'s writer, `log`'s
    // stderr and environment, code points, `to_fixed`) are generated where they're called.
    if matches!(
      name.as_str(),
      "assert"
        | WRITTEN
        | STOP
        | HERE
        | "__json_text"
        | "__log_write"
        | "__log_env"
        | "__code_of"
        | "__from_code"
        | "__fixed"
        | "__artifact"
        | "__scaled"
        | "__f64_bits"
        | "__f32_bits"
        | "__f64_of_bits"
        | "__f32_of_bits"
        | "__f16_bits"
        | "__bf16_bits"
        | "__f16_of_bits"
        | "__bf16_of_bits"
    ) {
      continue;
    }
    let fn_name = format!("f_{}", name.replace(['-', '/'], "_"));
    match name.as_str() {
      "file/read" => {
        let fn_type = i8_ptr_ty.fn_type(&[i8_ptr_ty.into()], false);
        let decl = module.add_function(&fn_name, fn_type, None);
        functions.insert(name.clone(), decl);
      }
      "file/__write" => {
        let fn_type = f64_type.fn_type(&[i8_ptr_ty.into(), i8_ptr_ty.into()], false);
        let decl = module.add_function(&fn_name, fn_type, None);
        functions.insert(name.clone(), decl);
      }
      _ => {
        let param_tys: Vec<_> = (0..*param_count).map(|_| f64_type.into()).collect();
        let fn_type = f64_type.fn_type(param_tys.as_slice(), false);
        let decl = module.add_function(&fn_name, fn_type, None);
        if name != "print" {
          decl.set_linkage(Linkage::External);
        }
        functions.insert(name.clone(), decl);
      }
    }
  }

  // `"count: " + n`.
  if number_text {
    crate::stdlib::add_number_formatting(context, module, builder, f64_type)?;
  }
  let prints = external_functions.get("print") == Some(&1);
  if prints {
    let print_fn = functions
      .get("print")
      .copied()
      .expect("print in external_functions");
    crate::stdlib::add_print_implementation(context, module, builder, print_fn, f64_type)?;
  }
  if external_functions.contains_key("file/read") {
    let read_fn = functions
      .get("file/read")
      .copied()
      .expect("read in external_functions");
    crate::stdlib::add_file_read_implementation(context, module, builder, read_fn)?;
  }
  if external_functions.contains_key("file/__write") {
    let write_fn = functions
      .get("file/__write")
      .copied()
      .expect("write in external_functions");
    crate::stdlib::add_file_write_implementation(context, module, builder, write_fn, f64_type)?;
  }
  Ok(functions)
}

#[cfg(test)]
mod tests {
  use super::CALLED_FROM_OUTSIDE;

  /// A function a C runtime calls must be kept, or a program using it wouldn't link.
  #[test]
  fn what_the_c_runtimes_call_is_kept() {
    let runtimes = [
      crate::llvm::net::RUNTIME_C,
      crate::llvm::sqlite::RUNTIME_C,
      crate::llvm::window::RUNTIME_C,
      crate::llvm::audio::RUNTIME_C,
      crate::llvm::tasks::CANCEL_C,
      crate::llvm::crypto::RUNTIME_C,
      crate::llvm::compress::RUNTIME_C,
      crate::llvm::big::RUNTIME_C,
      crate::llvm::ffi::RUNTIME_C,
      crate::llvm::threads::RUNTIME_C,
    ];
    let mut called = vec!["main"];
    for line in runtimes.iter().flat_map(|c| c.lines()) {
      if let Some(declared) = line.strip_prefix("extern ") {
        let (before, _) = declared.split_once('(').expect("a function");
        called.push(before.rsplit([' ', '*']).next().expect("a name"));
      }
    }
    assert_eq!(called, CALLED_FROM_OUTSIDE);
  }
}
