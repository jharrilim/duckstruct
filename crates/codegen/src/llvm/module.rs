//! The runtime every module declares (memory, the stdlib externals), optimization, and
//! object-file emission.

use std::collections::HashMap;
use std::path::Path;

use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::passes::PassBuilderOptions;
use inkwell::targets::{
  CodeModel, FileType, InitializationConfig, RelocMode, Target, TargetMachine,
};
use inkwell::values::FunctionValue;
use inkwell::AddressSpace;
use inkwell::OptimizationLevel;

use super::LlvmGenerator;

/// A target machine for the host's system and architecture, which both optimization and
/// object emission use. It's for any processor of that architecture, not this one with
/// its extensions: programs are copied to other machines (a container built here and run
/// on a server), where an instruction the processor lacks would kill them. The code can be
/// loaded at any address, as the executables systems' C compilers link by default are.
fn host_target_machine() -> Result<TargetMachine, String> {
  Target::initialize_native(&InitializationConfig::default())
    .map_err(|e| format!("Failed to initialize native target: {}", e))?;

  let triple = TargetMachine::get_default_triple();
  let target =
    Target::from_triple(&triple).map_err(|e| format!("Failed to get target for triple: {}", e))?;

  target
    .create_target_machine(
      &triple,
      "generic",
      "",
      OptimizationLevel::Default,
      RelocMode::PIC,
      CodeModel::Default,
    )
    .ok_or_else(|| "Failed to create target machine".to_string())
}

/// Check `module` with LLVM's verifier, then run LLVM's standard optimization pipeline
/// (`default<O2>`: inlining, constant propagation, dead code removal, ...) over it. The
/// `OptimizationLevel` of the target machine only affects machine-code generation, so
/// without this the generated IR would be compiled as is.
///
/// With `address_sanitizer`, every defined function is also instrumented for
/// AddressSanitizer (the `asan` pass), so the object must be linked with
/// `-fsanitize=address`.
pub(crate) fn optimize(module: &Module, address_sanitizer: bool) -> Result<(), String> {
  module
    .verify()
    .map_err(|e| format!("LLVM backend produced invalid IR: {}", e.to_string_lossy()))?;
  let machine = host_target_machine()?;
  // Optimize for the machine the object is compiled for: without its data layout, LLVM
  // assumes a default one (where, for one, 64-bit integers are only 4-byte aligned).
  module.set_triple(&machine.get_triple());
  module.set_data_layout(&machine.get_target_data().get_data_layout());
  let mut passes = "default<O2>".to_string();
  if address_sanitizer {
    let kind = Attribute::get_named_enum_kind_id("sanitize_address");
    let attribute = module.get_context().create_enum_attribute(kind, 0);
    for f in module
      .get_functions()
      .filter(|f| f.count_basic_blocks() > 0)
    {
      f.add_attribute(AttributeLoc::Function, attribute);
    }
    passes.push_str(",asan");
  }
  module
    .run_passes(&passes, &machine, PassBuilderOptions::create())
    .map_err(|e| format!("LLVM optimization failed: {}", e.to_string_lossy()))
}

pub(crate) fn emit_object_file(module: &Module, path: &Path) -> Result<(), String> {
  host_target_machine()?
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
  super::runtime::define(context, module, builder, generator.memory_report())?;
  let mut functions: HashMap<String, FunctionValue> = HashMap::new();

  for (name, param_count) in external_functions.iter() {
    let fn_name = format!("f_{}", name.replace("-", "_"));
    match name.as_str() {
      "read" => {
        let fn_type = i8_ptr_ty.fn_type(&[i8_ptr_ty.into()], false);
        let decl = module.add_function(&fn_name, fn_type, None);
        functions.insert(name.clone(), decl);
      }
      "write" => {
        let fn_type = f64_type.fn_type(&[i8_ptr_ty.into(), i8_ptr_ty.into()], false);
        let decl = module.add_function(&fn_name, fn_type, None);
        functions.insert(name.clone(), decl);
      }
      _ => {
        let param_tys: Vec<_> = (0..*param_count).map(|_| f64_type.into()).collect();
        let fn_type = f64_type.fn_type(param_tys.as_slice(), false);
        let decl = module.add_function(&fn_name, fn_type, None);
        if name != "print" {
          decl.set_linkage(inkwell::module::Linkage::External);
        }
        functions.insert(name.clone(), decl);
      }
    }
  }

  // Numbers as text: for `print`, and for `"count: " + n` (`number_text`).
  let prints = external_functions.get("print") == Some(&1);
  if prints || number_text {
    crate::stdlib::add_number_formatting(context, module, builder, f64_type, number_text)?;
  }
  if prints {
    let print_fn = functions
      .get("print")
      .copied()
      .expect("print in external_functions");
    crate::stdlib::add_print_implementation(context, module, builder, print_fn, f64_type)?;
  }
  if external_functions.contains_key("read") {
    let read_fn = functions
      .get("read")
      .copied()
      .expect("read in external_functions");
    crate::stdlib::add_file_read_implementation(context, module, builder, read_fn)?;
  }
  if external_functions.contains_key("write") {
    let write_fn = functions
      .get("write")
      .copied()
      .expect("write in external_functions");
    crate::stdlib::add_file_write_implementation(context, module, builder, write_fn, f64_type)?;
  }
  Ok(functions)
}
