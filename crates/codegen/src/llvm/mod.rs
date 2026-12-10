//! Generate LLVM IR from the typed HIR.
//! Supports a subset: numbers, booleans, strings, functions, arithmetic, comparisons,
//! conditionals, blocks, and fixed-size arrays of numbers with `.length()` / `.push()`
//! (duckstruct semantics: `push` returns the new array). Values are `f64` numbers, `i1`
//! booleans, `i8*` strings or array blobs (`pointer + length`). Comparisons and `!`
//! produce booleans, and `if` branches only run the branch that is taken. Function
//! parameters are always `f64`; returning or passing arrays from user functions is rejected.

use std::cell::RefCell;
use std::collections::HashMap;
use std::path::Path;

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::values::{
  AggregateValueEnum, BasicMetadataValueEnum, BasicValueEnum, FunctionValue, PointerValue,
  ValueKind,
};
use inkwell::AddressSpace;
use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{BinaryOp, FunctionDef, Ty, TypedExpr, TypedStmt, UnaryOp},
  TyCheck,
};

use crate::CodeGenerator;

mod array;
mod expr;
mod functions;
mod kinds;
mod mir;
mod module;
mod strings;

pub(crate) use kinds::{FuncShape, Kind, Shape};
use strings::llvm_nul_terminated_string_literal;

use array::CompiledVal;

pub struct LlvmGenerator<'tycheck> {
  tycheck: &'tycheck TyCheck,
  /// External (stdlib) function names -> param count. These get declared, not defined.
  external_functions: HashMap<String, usize>,
  /// Object layouts seen so far; `Kind::Object(i)` refers to `shapes[i]`.
  shapes: RefCell<Vec<Shape>>,
  /// The return kind of each compiled user function version, by LLVM name.
  ret_kinds: RefCell<HashMap<String, Kind>>,
  /// Versions whose return kind is being worked out by compiling a throwaway copy.
  probing: RefCell<Vec<String>>,
  /// Function values seen so far; `Kind::Func(i)` refers to `func_shapes[i]`.
  func_shapes: RefCell<Vec<FuncShape>>,
  /// Array element kinds seen so far; `Kind::Array(i)` holds `arrays[i]`, `None` for an
  /// empty array whose element kind isn't known (`[]`).
  arrays: RefCell<Vec<Option<Kind>>>,
  /// Generate through the mid-level IR (lowering, then emission) instead of directly.
  /// See docs/design/mid-level-ir.md; this is the side-by-side stage of the migration.
  use_mir: bool,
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

/// What every part of code generation for one module shares: the LLVM context, module and
/// builder, the module's globals, and its declared (stdlib) functions.
#[derive(Clone, Copy)]
pub(crate) struct Cx<'a, 'ctx> {
  pub(crate) context: &'ctx Context,
  pub(crate) module: &'a Module<'ctx>,
  pub(crate) builder: &'a Builder<'ctx>,
  pub(crate) global_ptrs: &'a HashMap<String, (PointerValue<'ctx>, Kind)>,
  pub(crate) global_string_ptrs: &'a HashMap<String, PointerValue<'ctx>>,
  pub(crate) functions: &'a HashMap<String, FunctionValue<'ctx>>,
}

impl<'tycheck> LlvmGenerator<'tycheck> {
  pub fn new(tycheck: &'tycheck TyCheck) -> Self {
    Self {
      tycheck,
      external_functions: HashMap::new(),
      shapes: RefCell::new(Vec::new()),
      ret_kinds: RefCell::new(HashMap::new()),
      probing: RefCell::new(Vec::new()),
      func_shapes: RefCell::new(Vec::new()),
      arrays: RefCell::new(Vec::new()),
      use_mir: false,
    }
  }

  /// Generate through the mid-level IR instead of directly.
  pub fn with_mir(mut self, use_mir: bool) -> Self {
    self.use_mir = use_mir;
    self
  }

  /// The program lowered to MIR, printed (for tests and debugging).
  pub fn mir_text(&self) -> Result<String, String> {
    let program = mir::lower_program(self)?;
    Ok(program.to_string())
  }

  fn build_module<'ctx>(&self, context: &'ctx Context) -> Result<Module<'ctx>, String> {
    if !self.use_mir {
      return module::build_module(self, context);
    }
    let program = mir::lower_program(self)?;
    for f in program.functions.iter().chain([&program.main]) {
      if let Err(errors) = mir::verify(f) {
        return Err(format!(
          "MIR for {} is malformed:\n{}\n{}",
          f.name,
          errors.join("\n"),
          f
        ));
      }
    }
    mir::build_module(self, context, &program)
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

  pub fn generate_llvm(&self) -> Result<String, String> {
    let context = Context::create();
    let module = self.build_module(&context)?;
    Ok(module.print_to_string().to_string())
  }

  /// Compile the program to a native object file using LLVM's backend.
  /// Initializes the native target and writes `.o` to the given path.
  pub fn compile_to_object_file(&self, path: &Path) -> Result<(), String> {
    let context = Context::create();
    let module = self.build_module(&context)?;
    module::emit_object_file(&module, path)
  }

  /// Emit LLVM IR to `ir_path` and compile to native object file at `obj_path` in one pass.
  /// Builds the module once and runs LLVM's backend for the object file.
  pub fn compile_to_files(&self, ir_path: &Path, obj_path: &Path) -> Result<(), String> {
    let context = Context::create();
    let module = self.build_module(&context)?;
    std::fs::write(ir_path, module.print_to_string().to_string())
      .map_err(|e| format!("Failed to write IR: {}", e))?;
    module::emit_object_file(&module, obj_path)
  }

  #[allow(clippy::too_many_arguments)]
  #[allow(clippy::only_used_in_recursion)]
  pub(crate) fn compile_expr<'ctx>(
    &self,
    expr: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let Cx {
      context,
      module,
      builder,
      global_ptrs,
      global_string_ptrs,
      ..
    } = *cx;
    let expr_node = self.tycheck.ty_db.expr(expr);
    // Some arms bind a field named `expr`; keep this node's own index reachable.
    let expr_idx = expr;

    match expr_node {
      TypedExpr::Number { val: Some(v) } => {
        Ok(CompiledVal::Float(context.f64_type().const_float(*v)))
      }
      TypedExpr::Number { val: None } => {
        Ok(CompiledVal::Float(context.f64_type().const_float(0.0)))
      }
      TypedExpr::VariableRef { var, ty } => {
        // A reference doesn't re-run the definition, so a known number is safe to inline.
        if let Ty::Number(Some(v)) = ty {
          return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
        }
        if let Some(l) = locals.get(var) {
          return Ok(*l);
        }
        if let Some((ptr, kind)) = global_ptrs.get(var) {
          let loaded = builder
            .build_load(self.kind_type(*kind, context), *ptr, var)
            .map_err(|e| e.to_string())?;
          return CompiledVal::from_basic_kind(loaded, *kind);
        }
        if let Some(sptr) = global_string_ptrs.get(var) {
          let i8_ptr_ty = context.i8_type().ptr_type(AddressSpace::default());
          let loaded = builder
            .build_load(i8_ptr_ty, *sptr, var)
            .map_err(|e| e.to_string())?;
          return Ok(CompiledVal::String(loaded.into_pointer_value()));
        }
        // A top-level function (or `let f = f(x) = ...`) used as a value: it captures
        // nothing, so the value is an empty struct naming it.
        if let Some(stmt) = self.tycheck.ty_db.definition(var) {
          if let TypedExpr::FunctionDef(_) = self.tycheck.ty_db.expr(stmt.value()) {
            let shape = self.intern_func(FuncShape {
              def: *stmt.value(),
              name: Some(var.clone()),
              captures: Vec::new(),
            })?;
            return self.function_value(shape, &[], context, builder);
          }
        }
        Err(format!("unknown variable: {}", var))
      }
      TypedExpr::Binary { .. } => self.compile_binary(expr_node, expr_idx, cx, locals),
      TypedExpr::Unary { .. } => self.compile_unary(expr_node, expr_idx, cx, locals),
      TypedExpr::Block { .. } => self.compile_block(expr_node, expr_idx, cx, locals),
      TypedExpr::Conditional { .. } => self.compile_conditional(expr_node, expr_idx, cx, locals),
      TypedExpr::FunctionCall { .. } => self.compile_call(expr_node, expr_idx, cx, locals),
      TypedExpr::StructInstance { .. } => {
        self.compile_struct_instance(expr_node, expr_idx, cx, locals)
      }
      TypedExpr::ArrayElement { .. } => self.compile_array_element(expr_node, expr_idx, cx, locals),
      TypedExpr::StructConstructor { name } => Err(format!(
        "LLVM backend: `{}` is a struct type, not a value; construct it with `new {} {{ }}`",
        name, name
      )),
      TypedExpr::FunctionDef(_) => self.compile_lambda(expr_node, expr_idx, cx, locals),
      TypedExpr::FunctionParameter { name, .. } => locals
        .get(name)
        .copied()
        .ok_or_else(|| format!("LLVM backend: parameter `{}` is not in scope", name)),
      TypedExpr::String { val, .. } => {
        let s = val.as_deref().unwrap_or("");
        llvm_nul_terminated_string_literal(context, module, builder, s)
      }
      TypedExpr::Boolean { val: Some(b) } => Ok(CompiledVal::Bool(
        context.bool_type().const_int(u64::from(*b), false),
      )),
      TypedExpr::Boolean { val: None } => {
        Err("LLVM backend: boolean literal without a value".to_string())
      }
      TypedExpr::Array { vals: Some(_), .. } => {
        self.compile_array_literal(expr_node, expr_idx, cx, locals)
      }
      TypedExpr::Array { vals: None, .. } => {
        Err("LLVM backend: incomplete array literal".to_string())
      }
      TypedExpr::Object { .. } => self.compile_object(expr_node, expr_idx, cx, locals),
      TypedExpr::ObjectFieldAccess { .. } => {
        self.compile_field_access(expr_node, expr_idx, cx, locals)
      }
      TypedExpr::DynamicMethodCall { .. } => {
        self.compile_dynamic_method_call(expr_node, expr_idx, cx, locals)
      }
      TypedExpr::For { .. } => self.compile_for(expr_node, expr_idx, cx, locals),
      TypedExpr::Unresolved => Err("LLVM backend: unresolved expression".to_string()),
      TypedExpr::Error => Err("LLVM backend: typed expression error".to_string()),
    }
  }
}
