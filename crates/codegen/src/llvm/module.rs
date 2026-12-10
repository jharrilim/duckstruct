//! LLVM `Module` construction: globals, externals, `main`, and object-file emission.

use std::collections::HashMap;
use std::path::Path;

use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::targets::{CodeModel, FileType, InitializationConfig, RelocMode, Target};
use inkwell::values::{BasicValueEnum, FunctionValue, PointerValue};
use inkwell::AddressSpace;
use inkwell::OptimizationLevel;
use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{FunctionDef, Ty, TypedExpr, TypedStmt},
  TyCheck,
};

use super::array::CompiledVal;
use super::Kind;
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

/// Build the LLVM module (IR) from the typed HIR. Used by both IR emission and object compilation.
pub(crate) fn build_module<'tycheck, 'ctx>(
  generator: &LlvmGenerator<'tycheck>,
  context: &'ctx Context,
) -> Result<Module<'ctx>, String> {
  let tycheck: &TyCheck = generator.tycheck();
  let external_functions = generator.external_functions();

  let module = context.create_module("main");
  let builder = context.create_builder();

  let f64_type = context.f64_type();
  let i32_type = context.i32_type();
  let i64_type = context.i64_type();
  // malloc — used for `.push` results (see `array::llvm_array_append`).
  let i8_ptr_ty = context.i8_type().ptr_type(AddressSpace::default());
  let malloc_fn_ty = i8_ptr_ty.fn_type(&[i64_type.into()], false);
  let malloc_fn = module.add_function("malloc", malloc_fn_ty, None);
  malloc_fn.set_linkage(inkwell::module::Linkage::External);

  // Number and boolean globals: the slot and the LLVM type stored in it.
  let mut global_ptrs: HashMap<String, (PointerValue, Kind)> = HashMap::new();
  let mut global_string_ptrs: HashMap<String, PointerValue> = HashMap::new();
  let mut global_arrays: HashMap<String, (PointerValue, usize)> = HashMap::new();
  let mut functions: HashMap<String, FunctionValue> = HashMap::new();
  // What `main` runs, in source order: computed global initializers (`Some(name)`) and
  // top-level expression statements (`None`).
  let mut main_steps: Vec<(Option<String>, TypedDatabaseIdx)> = Vec::new();
  let mut eager_functions: Vec<(String, TypedDatabaseIdx, Vec<Kind>)> = Vec::new();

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
    crate::stdlib::add_print_implementation(context, &module, &builder, print_fn, f64_type)?;
  }

  if external_functions.contains_key("read") {
    let read_fn = functions
      .get("read")
      .copied()
      .expect("read in external_functions");
    crate::stdlib::add_file_read_implementation(context, &module, &builder, read_fn)?;
  }
  if external_functions.contains_key("write") {
    let write_fn = functions
      .get("write")
      .copied()
      .expect("write in external_functions");
    crate::stdlib::add_file_write_implementation(context, &module, &builder, write_fn, f64_type)?;
  }

  for (name, stmt) in tycheck.ty_db.defs_iter() {
    match stmt {
      TypedStmt::VariableDef { value, .. } => {
        if external_functions.contains_key(name) {
          continue;
        }
        let global_name = format!("g_{}", name.replace("-", "_"));
        let expr_node = tycheck.ty_db.expr(value);
        // `let f = f(x) = ...` defines a function: references to `f` become function values
        // and calls to it call it directly, so it needs no global.
        if matches!(expr_node, TypedExpr::FunctionDef(_)) {
          continue;
        }
        if let Some(elem_vals) = super::array::const_f64_array_contents(tycheck, expr_node) {
          let n = elem_vals.len();
          let arr_ty = f64_type.array_type(n as u32);
          let global = module.add_global(arr_ty, None, &global_name);
          let init_elems: Vec<_> = elem_vals.iter().map(|x| f64_type.const_float(*x)).collect();
          global.set_initializer(&f64_type.const_array(&init_elems));
          global_arrays.insert(name.clone(), (global.as_pointer_value(), n));
          continue;
        }
        if matches!(expr_node.ty(), Ty::String(_)) {
          let global = module.add_global(i8_ptr_ty, None, &global_name);
          global.set_initializer(&i8_ptr_ty.const_null());
          global_string_ptrs.insert(name.clone(), global.as_pointer_value());
          main_steps.push((Some(name.clone()), *value));
          continue;
        }
        // Numbers, booleans and objects. Literals initialize the global directly; anything
        // else starts zeroed and is computed at the start of `main`.
        let bool_type = context.bool_type();
        let (kind, init_const, needs_runtime_init): (Kind, Option<BasicValueEnum>, bool) =
          match expr_node {
            TypedExpr::Number { val: Some(v) } => {
              (Kind::Number, Some(f64_type.const_float(*v).into()), false)
            }
            TypedExpr::Boolean { val: Some(b) } => (
              Kind::Bool,
              Some(bool_type.const_int(u64::from(*b), false).into()),
              false,
            ),
            _ => (
              generator
                .kind_from_ty(&expr_node.ty())
                .unwrap_or(Kind::Number),
              None,
              true,
            ),
          };
        let slot_ty = generator.kind_type(kind, context);
        let global = module.add_global(slot_ty, None, &global_name);
        global.set_initializer(&init_const.unwrap_or_else(|| slot_ty.const_zero()));
        global_ptrs.insert(name.clone(), (global.as_pointer_value(), kind));
        if needs_runtime_init {
          main_steps.push((Some(name.clone()), *value));
        }
      }
      TypedStmt::StructDef { .. } => {}
      TypedStmt::TraitDef { .. } => {}
      TypedStmt::ImplDef { .. } => {}
      TypedStmt::FunctionDef { value, .. } => {
        if external_functions.contains_key(name) {
          // Externals (e.g. stdlib builtins like read/write/print) are declared
          // and, when needed, defined separately. Do not emit a second body.
          continue;
        }
        // Functions whose parameter types are all known are compiled up front. The rest
        // (e.g. a parameter used only as `print(x)`) get a version per argument type the
        // first time they are called.
        if let TypedExpr::FunctionDef(FunctionDef { params, .. }) = tycheck.ty_db.expr(value) {
          let kinds: Option<Vec<Kind>> = params
            .values()
            .map(|p| generator.kind_from_ty(&tycheck.ty_db.expr(p).ty()))
            .collect();
          if let Some(kinds) = kinds {
            eager_functions.push((name.clone(), *value, kinds));
          }
        }
      }
      TypedStmt::Expr(expr) => {
        main_steps.push((None, *expr));
      }
    }
  }

  for (name, value, kinds) in &eager_functions {
    if let TypedExpr::FunctionDef(def) = tycheck.ty_db.expr(value) {
      let ret_ty = match &def.ty {
        Ty::Function { ret: Some(ret), .. } => (**ret).clone(),
        _ => Ty::Void,
      };
      generator.user_function(
        name,
        def,
        None,
        kinds,
        &ret_ty,
        context,
        &module,
        &builder,
        &global_ptrs,
        &global_string_ptrs,
        &global_arrays,
        &functions,
      )?;
    }
  }

  let main_type = i32_type.fn_type(&[], false);
  let main_fn = module.add_function("main", main_type, None);
  let entry = context.append_basic_block(main_fn, "entry");
  builder.position_at_end(entry);
  let empty_locals: HashMap<String, CompiledVal> = HashMap::new();
  for (name, value_idx) in main_steps {
    let val = generator.compile_expr_with_locals(
      &value_idx,
      context,
      &module,
      &builder,
      &global_ptrs,
      &global_string_ptrs,
      &global_arrays,
      &functions,
      &empty_locals,
      None,
    )?;
    let Some(name) = name else {
      // An expression statement: run for its effects, result discarded.
      continue;
    };
    if let Some((ptr, kind)) = global_ptrs.get(&name) {
      let slot_ty = generator.kind_type(*kind, context);
      let bv = match val.as_basic() {
        Some(bv) if bv.get_type() == slot_ty => bv,
        _ => {
          return Err(format!(
            "LLVM backend: global `{}` has the wrong value type",
            name
          ))
        }
      };
      builder.build_store(*ptr, bv).map_err(|e| e.to_string())?;
    } else if let Some(sptr) = global_string_ptrs.get(&name) {
      let s = val.into_string()?;
      builder.build_store(*sptr, s).map_err(|e| e.to_string())?;
    } else {
      return Err(format!("global init slot for `{}` not found", name));
    }
  }
  builder
    .build_return(Some(&i32_type.const_int(0, false)))
    .map_err(|e| e.to_string())?;

  Ok(module)
}
