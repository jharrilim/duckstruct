//! The runtime every module declares (`malloc`, the stdlib externals), and object-file
//! emission.

use std::collections::HashMap;
use std::path::Path;

use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::targets::{CodeModel, FileType, InitializationConfig, RelocMode, Target};
use inkwell::values::FunctionValue;
use inkwell::AddressSpace;
use inkwell::OptimizationLevel;

use super::LlvmGenerator;

pub(crate) fn emit_object_file(module: &Module, path: &Path) -> Result<(), String> {
  Target::initialize_native(&InitializationConfig::default())
    .map_err(|e| format!("Failed to initialize native target: {}", e))?;

  let triple = inkwell::targets::TargetMachine::get_default_triple();
  let target =
    Target::from_triple(&triple).map_err(|e| format!("Failed to get target for triple: {}", e))?;

  let cpu = inkwell::targets::TargetMachine::get_host_cpu_name();
  let cpu_str = cpu
    .to_str()
    .map_err(|e| format!("Invalid host CPU name: {:?}", e))?;
  let features = inkwell::targets::TargetMachine::get_host_cpu_features();
  let features_str = features
    .to_str()
    .map_err(|e| format!("Invalid host CPU features: {:?}", e))?;

  let target_machine = target
    .create_target_machine(
      &triple,
      cpu_str,
      features_str,
      OptimizationLevel::Default,
      RelocMode::Default,
      CodeModel::Default,
    )
    .ok_or_else(|| "Failed to create target machine".to_string())?;

  target_machine
    .write_to_file(module, FileType::Object, path)
    .map_err(|e| format!("Failed to write object file: {}", e))?;
  Ok(())
}

/// Declare `malloc` and the external (stdlib) functions, defining the ones implemented in
/// the module (`print`, `read`, `write`). Returns the externals by source name.
pub(crate) fn declare_runtime<'ctx>(
  generator: &LlvmGenerator<'_>,
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &inkwell::builder::Builder<'ctx>,
) -> Result<HashMap<String, FunctionValue<'ctx>>, String> {
  let external_functions = generator.external_functions();
  let f64_type = context.f64_type();
  let i64_type = context.i64_type();
  // malloc — used for `.push` results (see `array::llvm_array_append`).
  let i8_ptr_ty = context.ptr_type(AddressSpace::default());
  let malloc_fn_ty = i8_ptr_ty.fn_type(&[i64_type.into()], false);
  let malloc_fn = module.add_function("malloc", malloc_fn_ty, None);
  malloc_fn.set_linkage(inkwell::module::Linkage::External);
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

  if external_functions.get("print") == Some(&1) {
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
