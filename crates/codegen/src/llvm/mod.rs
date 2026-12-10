//! Generate LLVM IR from the typed HIR.
//! Supports a subset: numbers, booleans, strings, functions, arithmetic, comparisons,
//! conditionals, blocks, and fixed-size arrays of numbers with `.length()` / `.push()`
//! (duckstruct semantics: `push` returns the new array). Values are `f64` numbers, `i1`
//! booleans, `i8*` strings or array blobs (`pointer + length`). Comparisons and `!`
//! produce booleans, and `if` branches only run the branch that is taken. Function
//! parameters are always `f64`; returning or passing arrays from user functions is rejected.

use std::collections::HashMap;
use std::path::Path;
use std::sync::atomic::{AtomicUsize, Ordering};

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum};
use inkwell::AddressSpace;
use inkwell::values::{
  BasicMetadataValueEnum, FunctionValue, PointerValue, ValueKind,
};
use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{BinaryOp, FunctionDef, Ty, TypedExpr, TypedStmt, UnaryOp},
  TyCheck,
};

use crate::CodeGenerator;

mod array;
mod module;
mod strings;

use array::CompiledVal;

static STRLIT_SEQ: AtomicUsize = AtomicUsize::new(0);

fn llvm_nul_terminated_string_literal<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  text: &str,
) -> Result<CompiledVal<'ctx>, String> {
  let i8_t = context.i8_type();
  let i64_t = context.i64_type();
  let mut elems: Vec<_> = text
    .as_bytes()
    .iter()
    .map(|b| i8_t.const_int(*b as u64, false))
    .collect();
  elems.push(i8_t.const_int(0, false));
  let n = elems.len() as u32;
  let arr_ty = i8_t.array_type(n);
  let arr = i8_t.const_array(&elems);
  let id = STRLIT_SEQ.fetch_add(1, Ordering::SeqCst);
  let name = format!("strlit_{id}");
  let global = module.add_global(arr_ty, None, &name);
  global.set_initializer(&arr);
  global.set_linkage(inkwell::module::Linkage::Private);
  let z = i64_t.const_zero();
  let ptr = unsafe {
    builder.build_gep(
      arr_ty,
      global.as_pointer_value(),
      &[z, z],
      "cstr",
    )
  }
  .map_err(|e| e.to_string())?;
  Ok(CompiledVal::String(ptr))
}

/// The LLVM type of a scalar value. User functions get one LLVM function per combination
/// of argument kinds (`f_greet__s` for a string argument); all-number versions keep the
/// plain name (`f_greet`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ScalarKind {
  Number,
  Bool,
  Str,
}

impl ScalarKind {
  pub(crate) fn of(val: &CompiledVal<'_>) -> Result<Self, String> {
    match val {
      CompiledVal::Float(_) => Ok(ScalarKind::Number),
      CompiledVal::Bool(_) => Ok(ScalarKind::Bool),
      CompiledVal::String(_) => Ok(ScalarKind::Str),
      CompiledVal::Array { .. } => {
        Err("LLVM backend: arrays can't be passed to functions yet".to_string())
      }
    }
  }

  /// The kind for a type the checker has pinned down, if it is a scalar.
  pub(crate) fn from_ty(ty: &Ty) -> Option<Self> {
    match ty {
      Ty::Number(_) => Some(ScalarKind::Number),
      Ty::Boolean(_) => Some(ScalarKind::Bool),
      Ty::String(_) => Some(ScalarKind::Str),
      _ => None,
    }
  }

  pub(crate) fn llvm_type<'ctx>(self, context: &'ctx Context) -> BasicTypeEnum<'ctx> {
    match self {
      ScalarKind::Number => context.f64_type().into(),
      ScalarKind::Bool => context.bool_type().into(),
      ScalarKind::Str => context.ptr_type(AddressSpace::default()).into(),
    }
  }

  fn code(self) -> char {
    match self {
      ScalarKind::Number => 'n',
      ScalarKind::Bool => 'b',
      ScalarKind::Str => 's',
    }
  }
}

pub struct LlvmGenerator<'tycheck> {
  tycheck: &'tycheck TyCheck,
  /// External (stdlib) function names -> param count. These get declared, not defined.
  external_functions: HashMap<String, usize>,
}

impl<'tycheck> CodeGenerator for LlvmGenerator<'tycheck> {
  fn generate(&self) -> String {
    self.generate_llvm().unwrap_or_else(|e| panic!("LLVM codegen: {}", e))
  }
}

#[cfg(test)]
mod tests {
  use super::LlvmGenerator;

  use ast::Root;
  use hir::lower;
  use insta::assert_snapshot;
  use parser::parse;
  use tempfile::NamedTempFile;
  use tycheck::TyCheck;

  fn llvm_for(source: &str) -> String {
    let parse = parse(source);
    assert!(
      parse.errors.is_empty(),
      "parse errors: {:?}",
      parse.errors
    );
    let ast = Root::cast(parse.syntax()).expect("cast root");
    let hir = lower(ast);
    let mut tycheck = TyCheck::new(hir);
    tycheck.infer_with_modules(
      None,
      None,
      None,
      Some(duckstruct_std::PRIMITIVE_METHODS),
    );
    assert!(
      !tycheck.diagnostics.has_errors(),
      "tycheck errors: {:?}",
      tycheck.diagnostics.items()
    );
    LlvmGenerator::new(&tycheck)
      .generate_llvm()
      .expect("llvm generation")
  }

  /// Make snapshots stable across small formatter/whitespace shifts.
  fn normalize_llvm_ir(ir: &str) -> String {
    let mut out = String::new();
    for line in ir.lines() {
      out.push_str(line.trim_end());
      out.push('\n');
    }
    out
  }

  fn llvm_ir_with_file_module(source: &str) -> String {
    use std::collections::HashMap;

    use duckstruct_std::{
      external_functions_for_backend, external_signatures_for_backend, globals_for_backend,
      Backend,
    };

    let parse = parse(source);
    assert!(
      parse.errors.is_empty(),
      "parse errors: {:?}",
      parse.errors
    );
    let ast = Root::cast(parse.syntax()).expect("cast root");
    let hir = lower(ast);
    let prelude = globals_for_backend(Backend::Llvm);
    let ext_sigs = external_signatures_for_backend(Backend::Llvm);
    let mut tycheck = TyCheck::new(hir);
    tycheck.infer_with_modules(
      None,
      Some(&prelude),
      Some(&ext_sigs),
      Some(duckstruct_std::PRIMITIVE_METHODS),
    );
    assert!(
      !tycheck.diagnostics.has_errors(),
      "tycheck errors: {:?}",
      tycheck.diagnostics.items()
    );

    let mut ext: HashMap<String, usize> =
      external_functions_for_backend(Backend::Llvm).into_iter().collect();
    ext.insert("read".to_string(), 1);
    ext.insert("write".to_string(), 2);
    LlvmGenerator::new(&tycheck)
      .with_external_functions(ext)
      .generate_llvm()
      .expect("llvm generation")
  }

  #[test]
  fn llvm_ir_contains_main_and_user_function() {
    let ir = llvm_for("f forty_two() { 40 + 2 }\nforty_two()");
    assert!(ir.contains("define i32 @main()"), "ir:\n{}", ir);
    assert!(ir.contains("define double @f_forty_two()"), "ir:\n{}", ir);
  }

  #[test]
  fn llvm_ir_array_push_length_has_malloc_declaration() {
    // `wrap(2)` folds to 2 at compile time, so only the malloc declaration remains.
    let ir = llvm_for("f wrap(x) { let ys = [x].push(1); ys.length() }\nwrap(2)");
    assert!(ir.contains("@malloc"), "ir:\n{}", ir);
  }

  #[test]
  fn llvm_can_emit_object_file_smoke() {
    let parse = parse("40 + 2");
    assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
    let ast = Root::cast(parse.syntax()).expect("cast root");
    let hir = lower(ast);
    let mut tycheck = TyCheck::new(hir);
    tycheck.infer_with_modules(
      None,
      None,
      None,
      Some(duckstruct_std::PRIMITIVE_METHODS),
    );
    assert!(
      !tycheck.diagnostics.has_errors(),
      "tycheck errors: {:?}",
      tycheck.diagnostics.items()
    );
    let file = NamedTempFile::new().expect("tmp file");
    LlvmGenerator::new(&tycheck)
      .compile_to_object_file(file.path())
      .expect("emit object");
    let md = std::fs::metadata(file.path()).expect("metadata");
    assert!(md.len() > 0, "object file is empty");
  }

  #[test]
  fn llvm_ir_snapshot_constant_add() {
    let ir = llvm_for("let v = 1 + 2\nv");
    assert_snapshot!("llvm_ir_constant_add", normalize_llvm_ir(&ir));
  }

  #[test]
  fn llvm_ir_snapshot_array_push_length_path() {
    let ir = llvm_for("f wrap(x) { let ys = [x].push(1); ys.length() }\nwrap(2)");
    assert_snapshot!("llvm_ir_array_push_length_path", normalize_llvm_ir(&ir));
  }

  #[test]
  fn llvm_ir_file_module_defines_read_write_and_libc() {
    let ir = llvm_ir_with_file_module("40 + 2");
    assert!(ir.contains("define ptr @f_read"), "ir:\n{}", ir);
    assert!(ir.contains("define double @f_write"), "ir:\n{}", ir);
    assert!(ir.contains("declare ptr @fopen"), "ir:\n{}", ir);
    assert!(ir.contains("declare i64 @fread"), "ir:\n{}", ir);
  }

  #[test]
  fn llvm_ir_snapshot_print_string_literal() {
    use duckstruct_std::{
      external_functions_for_backend, external_signatures_for_backend, globals_for_backend,
      Backend,
    };

    let parse = parse("print(\"ab\")");
    assert!(
      parse.errors.is_empty(),
      "parse errors: {:?}",
      parse.errors
    );
    let ast = Root::cast(parse.syntax()).expect("cast root");
    let hir = lower(ast);
    let prelude = globals_for_backend(Backend::Llvm);
    let ext_sigs = external_signatures_for_backend(Backend::Llvm);
    let mut tycheck = TyCheck::new(hir);
    tycheck.infer_with_modules(
      None,
      Some(&prelude),
      Some(&ext_sigs),
      Some(duckstruct_std::PRIMITIVE_METHODS),
    );
    assert!(
      !tycheck.diagnostics.has_errors(),
      "tycheck errors: {:?}",
      tycheck.diagnostics.items()
    );
    let ext: std::collections::HashMap<String, usize> =
      external_functions_for_backend(Backend::Llvm).into_iter().collect();
    let ir = LlvmGenerator::new(&tycheck)
      .with_external_functions(ext)
      .generate_llvm()
      .expect("llvm generation");
    assert_snapshot!(
      "llvm_ir_print_string_literal",
      normalize_llvm_ir(&ir)
    );
  }

  /// Type-check `source` with the LLVM prelude (so `print` is available) and return a
  /// generator configured with the prelude's external functions.
  fn with_prelude_generator<R>(source: &str, f: impl FnOnce(LlvmGenerator) -> R) -> R {
    use duckstruct_std::{
      external_functions_for_backend, external_signatures_for_backend, globals_for_backend,
      Backend,
    };

    let parse = parse(source);
    assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
    let ast = Root::cast(parse.syntax()).expect("cast root");
    let hir = lower(ast);
    let prelude = globals_for_backend(Backend::Llvm);
    let ext_sigs = external_signatures_for_backend(Backend::Llvm);
    let mut tycheck = TyCheck::new(hir);
    tycheck.infer_with_modules(
      None,
      Some(&prelude),
      Some(&ext_sigs),
      Some(duckstruct_std::PRIMITIVE_METHODS),
    );
    assert!(
      !tycheck.diagnostics.has_errors(),
      "tycheck errors: {:?}",
      tycheck.diagnostics.items()
    );
    let ext: std::collections::HashMap<String, usize> =
      external_functions_for_backend(Backend::Llvm).into_iter().collect();
    f(LlvmGenerator::new(&tycheck).with_external_functions(ext))
  }

  fn llvm_ir_with_prelude(source: &str) -> String {
    with_prelude_generator(source, |g| g.generate_llvm().expect("llvm generation"))
  }

  /// Compile `source` to an object file, link it with the system C compiler and run it,
  /// returning what it printed.
  fn run_program(source: &str) -> String {
    let dir = tempfile::tempdir().expect("temp dir");
    let obj = dir.path().join("prog.o");
    let exe = dir.path().join("prog");
    with_prelude_generator(source, |g| g.compile_to_object_file(&obj).expect("emit object"));
    let link = std::process::Command::new("cc")
      .arg(&obj)
      .arg("-o")
      .arg(&exe)
      .output()
      .expect("run cc");
    assert!(
      link.status.success(),
      "link failed: {}",
      String::from_utf8_lossy(&link.stderr)
    );
    let run = std::process::Command::new(&exe).output().expect("run program");
    assert!(run.status.success(), "program failed: {:?}", run.status);
    String::from_utf8(run.stdout).expect("utf-8 output")
  }

  #[test]
  fn llvm_ir_snapshot_print_booleans() {
    let ir = llvm_ir_with_prelude("f show(n) { print(n < 2) }\nshow(1)");
    assert_snapshot!("llvm_ir_print_booleans", normalize_llvm_ir(&ir));
  }

  #[test]
  fn llvm_ir_snapshot_conditional_branches() {
    // Called through `show` so `sign` runs at runtime instead of folding to a constant.
    let ir = llvm_ir_with_prelude(
      "f sign(n) { if n < 0 { 0 - 1 } else { 1 } }\nf show(n) { print(sign(n)) }\nshow(2)",
    );
    assert_snapshot!("llvm_ir_conditional_branches", normalize_llvm_ir(&ir));
  }

  #[test]
  fn llvm_ir_recursive_function_calls_itself() {
    let ir = llvm_ir_with_prelude(
      "f fact(n) { if n <= 1 { 1 } else { n * fact(n - 1) } }\nf show(n) { print(fact(n)) }\nshow(5)",
    );
    assert!(ir.contains("define double @f_fact(double"), "ir:\n{}", ir);
    assert!(ir.contains("call double @f_fact("), "ir:\n{}", ir);
  }

  #[test]
  fn llvm_ir_boolean_function_returns_i1() {
    let ir = llvm_for("f is_big(n) { n > 2 }\nis_big(3)");
    assert!(ir.contains("define i1 @f_is_big(double"), "ir:\n{}", ir);
  }

  #[test]
  fn llvm_run_prints_boolean_literals_and_comparisons() {
    assert_eq!(run_program("print(true)"), "true\n");
    assert_eq!(run_program("let flag = false\nprint(flag)"), "false\n");
    assert_eq!(run_program("f show(n) { print(n > 2) }\nshow(3)"), "true\n");
    assert_eq!(run_program("f show(n) { print(!(n > 2)) }\nshow(3)"), "false\n");
    assert_eq!(run_program("f show(n) { print((n > 2) == true) }\nshow(1)"), "false\n");
  }

  #[test]
  fn llvm_run_only_takes_one_branch() {
    let source = "f show(n) { if n > 2 { print(\"big\") } else { print(\"small\") } }\nshow(3)";
    assert_eq!(run_program(source), "big\n");
  }

  #[test]
  fn llvm_run_recursive_factorial() {
    let direct = "f fact(n) { if n <= 1 { 1 } else { n * fact(n - 1) } }\nprint(fact(5))";
    assert_eq!(run_program(direct), "120.000000\n");
    // Through another function, so `fact` is called with an unknown argument at runtime.
    let indirect = "f fact(n) { if n == 1 { 1 } else { fact(n - 1) * n } }\n\
                    f show(n) { print(fact(n)) }\n\
                    show(10)";
    assert_eq!(run_program(indirect), "3628800.000000\n");
  }

  #[test]
  fn llvm_run_string_and_boolean_parameters() {
    assert_eq!(run_program("f greet(name) { print(name) }\ngreet(\"Ada\")"), "Ada\n");
    assert_eq!(run_program("f show(flag) { print(!flag) }\nshow(true)"), "false\n");
  }

  #[test]
  fn llvm_run_one_function_called_with_different_argument_types() {
    let source = "f show(x) { print(x) }\nf run(n) { show(n); show(\"hi\"); show(n > 0) }\nrun(1)";
    assert_eq!(run_program(source), "1.000000\nhi\ntrue\n");
  }

  #[test]
  fn llvm_ir_versions_functions_by_argument_type() {
    let ir = llvm_ir_with_prelude("f show(x) { print(x) }\nf run(n) { show(n); show(\"hi\") }\nrun(1)");
    assert!(ir.contains("define double @f_show(double"), "ir:\n{}", ir);
    assert!(ir.contains("define double @f_show__s(ptr"), "ir:\n{}", ir);
  }

  #[test]
  fn llvm_run_string_comparisons() {
    let source = "f show(a, b) { print(a == b); print(a != b); print(a < b) }\nshow(\"apple\", \"banana\")";
    assert_eq!(run_program(source), "false\ntrue\ntrue\n");
    let same = "f show(a, b) { print(a == b) }\nshow(\"ok\", \"ok\")";
    assert_eq!(run_program(same), "true\n");
  }

  #[test]
  fn llvm_run_string_concatenation() {
    let source = "f greet(name) { print(\"Hello, \" + name + \"!\") }\ngreet(\"Ada\")";
    assert_eq!(run_program(source), "Hello, Ada!\n");
  }

  #[test]
  fn llvm_run_and_or() {
    let source = "f check(a, b) { a > 1 && b == 2 || a == 0 }\n\
                  f show(a, b) { print(check(a, b)); print(!check(a, b) || a > 100) }\n\
                  show(5, 2)";
    assert_eq!(run_program(source), "true\nfalse\n");
  }

  #[test]
  fn llvm_run_and_or_short_circuit() {
    // The right side must not run when the left side decides the result.
    let source = "f loud(x) { print(\"ran\"); x }\n\
                  f show(a) { print(a > 1 && loud(a > 2)); print(a > 1 || loud(a > 2)) }\n\
                  show(0)";
    assert_eq!(run_program(source), "false\nran\nfalse\n");
  }

  #[test]
  fn llvm_run_for_loops() {
    // Last body value, a fold with `|init| |acc, i|`, and a `where` filter. Each is called
    // through `show(n)` so the loop runs at runtime instead of folding to a constant.
    let last = "f show(n) { print(for x in [1, 2, 3] x * n) }\nshow(10)";
    assert_eq!(run_program(last), "30.000000\n");
    let sum = "f show(n) { print(for x in [1, 2, 3, 4] |0| |acc, i| acc + x * n + i) }\nshow(2)";
    assert_eq!(run_program(sum), "26.000000\n");
    let filtered = "f show(n) { print(for x in [1, 2, 3, 4] where x < n |0| |acc, i| acc + x) }\nshow(3)";
    assert_eq!(run_program(filtered), "3.000000\n");
  }

  #[test]
  fn llvm_run_for_loop_body_side_effects() {
    let source = "f show(n) { for x in [1, 2, 3] where x != n print(x) }\nshow(2)";
    assert_eq!(run_program(source), "1.000000\n3.000000\n");
  }

  #[test]
  fn llvm_run_local_let_in_function_body() {
    let source = "f calc(x) { let y = x * 2; let z = y + 1; z }\n\
                  f show(x) { print(calc(x)) }\n\
                  show(4)";
    assert_eq!(run_program(source), "9.000000\n");
  }

  #[test]
  fn llvm_run_boolean_returning_function() {
    let source = "f is_big(n) { n > 2 }\nf show(n) { print(is_big(n)) }\nshow(3)";
    assert_eq!(run_program(source), "true\n");
  }
}

impl<'tycheck> LlvmGenerator<'tycheck> {
  pub fn new(tycheck: &'tycheck TyCheck) -> Self {
    Self {
      tycheck,
      external_functions: HashMap::new(),
    }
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
    let module = module::build_module(self, &context)?;
    Ok(module.print_to_string().to_string())
  }

  /// Compile the program to a native object file using LLVM's backend.
  /// Initializes the native target and writes `.o` to the given path.
  pub fn compile_to_object_file(&self, path: &Path) -> Result<(), String> {
    let context = Context::create();
    let module = module::build_module(self, &context)?;
    module::emit_object_file(&module, path)
  }

  /// Emit LLVM IR to `ir_path` and compile to native object file at `obj_path` in one pass.
  /// Builds the module once and runs LLVM's backend for the object file.
  pub fn compile_to_files(&self, ir_path: &Path, obj_path: &Path) -> Result<(), String> {
    let context = Context::create();
    let module = module::build_module(self, &context)?;
    std::fs::write(ir_path, module.print_to_string().to_string())
      .map_err(|e| format!("Failed to write IR: {}", e))?;
    module::emit_object_file(&module, obj_path)
  }

  /// The LLVM function for user function `name` called with arguments of `arg_kinds`,
  /// compiling it on first use. `ret_ty` is the call's type from the type checker, which
  /// decides the LLVM return type (`Void` and unknown types return a number).
  #[allow(clippy::too_many_arguments)]
  pub(crate) fn user_function<'ctx>(
    &self,
    name: &str,
    def: &FunctionDef,
    arg_kinds: &[ScalarKind],
    ret_ty: &Ty,
    context: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    global_ptrs: &HashMap<String, (PointerValue<'ctx>, BasicTypeEnum<'ctx>)>,
    global_string_ptrs: &HashMap<String, PointerValue<'ctx>>,
    global_arrays: &HashMap<String, (PointerValue<'ctx>, usize)>,
    functions: &HashMap<String, FunctionValue<'ctx>>,
  ) -> Result<FunctionValue<'ctx>, String> {
    if arg_kinds.len() != def.params.len() {
      return Err(format!(
        "LLVM backend: `{}` takes {} arguments but got {}",
        name,
        def.params.len(),
        arg_kinds.len()
      ));
    }
    let base = format!("f_{}", name.replace('-', "_"));
    let llvm_name = if arg_kinds.iter().all(|k| *k == ScalarKind::Number) {
      base
    } else {
      format!("{}__{}", base, arg_kinds.iter().map(|k| k.code()).collect::<String>())
    };
    // Already compiled, or being compiled further up (a recursive call).
    if let Some(f) = module.get_function(&llvm_name) {
      return Ok(f);
    }

    let ret_kind = match ret_ty {
      Ty::Array(_) => {
        return Err("LLVM backend: functions cannot return arrays (only numbers)".to_string())
      }
      other => ScalarKind::from_ty(other).unwrap_or(ScalarKind::Number),
    };
    let ret_llvm = ret_kind.llvm_type(context);
    let param_tys: Vec<BasicMetadataTypeEnum> =
      arg_kinds.iter().map(|k| k.llvm_type(context).into()).collect();
    let func = module.add_function(&llvm_name, ret_llvm.fn_type(&param_tys, false), None);

    let saved_block = builder.get_insert_block();
    let entry = context.append_basic_block(func, "entry");
    builder.position_at_end(entry);
    let mut fn_locals: HashMap<String, CompiledVal<'ctx>> = HashMap::new();
    for (i, (param_name, _)) in def.params.iter().enumerate() {
      let param = func.get_nth_param(i as u32).expect("declared parameter");
      fn_locals.insert(param_name.clone(), CompiledVal::from_basic(param)?);
    }
    let body = self.compile_expr_with_locals(
      &def.body,
      context,
      module,
      builder,
      global_ptrs,
      global_string_ptrs,
      global_arrays,
      functions,
      &fn_locals,
      Some(func),
    );
    let result = body.and_then(|val| match val.as_basic() {
      Some(bv) if bv.get_type() == ret_llvm => {
        builder.build_return(Some(&bv)).map_err(|e| e.to_string())?;
        Ok(())
      }
      Some(_) => Err(format!(
        "LLVM backend: body of `{}` does not produce its declared return type",
        name
      )),
      None => Err("LLVM backend: function body produced an array value".to_string()),
    });
    if let Some(bb) = saved_block {
      builder.position_at_end(bb);
    }
    result.map(|()| func)
  }

  #[allow(clippy::too_many_arguments)]
  #[allow(clippy::only_used_in_recursion)]
  pub(crate) fn compile_expr_with_locals<'ctx>(
    &self,
    expr: &TypedDatabaseIdx,
    context: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    global_ptrs: &HashMap<String, (PointerValue<'ctx>, BasicTypeEnum<'ctx>)>,
    global_string_ptrs: &HashMap<String, PointerValue<'ctx>>,
    global_arrays: &HashMap<String, (PointerValue<'ctx>, usize)>,
    functions: &HashMap<String, FunctionValue<'ctx>>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
    _current_fn: Option<FunctionValue<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let expr_node = self.tycheck.ty_db.expr(expr);

    match expr_node {
      TypedExpr::Number { val: Some(v) } => Ok(CompiledVal::Float(context.f64_type().const_float(*v))),
      TypedExpr::Number { val: None } => Ok(CompiledVal::Float(context.f64_type().const_float(0.0))),
      TypedExpr::VariableRef { var, .. } => {
        if let Some(l) = locals.get(var) {
          return Ok(*l);
        }
        if let Some((storage_ptr, n)) = global_arrays.get(var) {
          let data = array::ge_ptr_to_first_double(
            builder,
            context.f64_type(),
            context.i32_type(),
            *storage_ptr,
            *n,
          )?;
          return Ok(CompiledVal::Array {
            data_ptr: data,
            len: *n,
          });
        }
        if let Some((ptr, slot_ty)) = global_ptrs.get(var) {
          let loaded = builder
            .build_load(*slot_ty, *ptr, var)
            .map_err(|e| e.to_string())?;
          return CompiledVal::from_basic(loaded);
        }
        if let Some(sptr) = global_string_ptrs.get(var) {
          let i8_ptr_ty = context.i8_type().ptr_type(AddressSpace::default());
          let loaded = builder
            .build_load(i8_ptr_ty, *sptr, var)
            .map_err(|e| e.to_string())?;
          return Ok(CompiledVal::String(loaded.into_pointer_value()));
        }
        Err(format!("unknown variable: {}", var))
      }
      TypedExpr::Binary { op, lhs, rhs, ty } => {
        if ty.has_value() {
          if let Ty::Number(Some(v)) = ty {
            return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
          }
        }
        if matches!(op, BinaryOp::And | BinaryOp::Or) {
          // Short-circuit: only evaluate the right side when the left doesn't decide it.
          let is_and = matches!(op, BinaryOp::And);
          let lhs_b = self
            .compile_expr_with_locals(
              lhs,
              context,
              module,
              builder,
              global_ptrs,
              global_string_ptrs,
              global_arrays,
              functions,
              locals,
              _current_fn,
            )?
            .into_bool()?;
          let lhs_end = builder.get_insert_block().expect("builder is positioned");
          let func = lhs_end
            .get_parent()
            .ok_or_else(|| "LLVM backend: `&&`/`||` outside of a function".to_string())?;
          let rhs_bb = context.append_basic_block(func, "logic_rhs");
          let merge_bb = context.append_basic_block(func, "logic_end");
          let (on_true, on_false) = if is_and { (rhs_bb, merge_bb) } else { (merge_bb, rhs_bb) };
          builder
            .build_conditional_branch(lhs_b, on_true, on_false)
            .map_err(|e| e.to_string())?;

          builder.position_at_end(rhs_bb);
          let rhs_b = self
            .compile_expr_with_locals(
              rhs,
              context,
              module,
              builder,
              global_ptrs,
              global_string_ptrs,
              global_arrays,
              functions,
              locals,
              _current_fn,
            )?
            .into_bool()?;
          let rhs_end = builder.get_insert_block().expect("builder is positioned");
          builder
            .build_unconditional_branch(merge_bb)
            .map_err(|e| e.to_string())?;

          builder.position_at_end(merge_bb);
          let phi = builder
            .build_phi(context.bool_type(), "logic")
            .map_err(|e| e.to_string())?;
          // Skipping the right side means the left decided it: false for &&, true for ||.
          let decided = context.bool_type().const_int(u64::from(!is_and), false);
          phi.add_incoming(&[(&decided, lhs_end), (&rhs_b, rhs_end)]);
          return Ok(CompiledVal::Bool(phi.as_basic_value().into_int_value()));
        }
        let lhs_val = self.compile_expr_with_locals(
          lhs,
          context,
          module,
          builder,
        global_ptrs,
        global_string_ptrs,
        global_arrays,
        functions,
        locals,
        _current_fn,
        )?;
        let rhs_val = self.compile_expr_with_locals(
          rhs,
          context,
          module,
          builder,
        global_ptrs,
        global_string_ptrs,
        global_arrays,
        functions,
        locals,
        _current_fn,
        )?;
        if let (CompiledVal::String(l), CompiledVal::String(r)) = (lhs_val, rhs_val) {
          return strings::compile_string_binary(context, module, builder, op, l, r);
        }
        if let (CompiledVal::Bool(l), CompiledVal::Bool(r)) = (lhs_val, rhs_val) {
          let pred = match op {
            BinaryOp::Eq => inkwell::IntPredicate::EQ,
            BinaryOp::Neq => inkwell::IntPredicate::NE,
            _ => {
              return Err(format!(
                "LLVM backend: `{}` does not work on booleans (only == and != do)",
                op
              ))
            }
          };
          let cmp = builder
            .build_int_compare(pred, l, r, "bool_cmp")
            .map_err(|e| e.to_string())?;
          return Ok(CompiledVal::Bool(cmp));
        }
        let lhs_f = lhs_val.into_float()?;
        let rhs_f = rhs_val.into_float()?;
        let arith = |r: Result<inkwell::values::FloatValue<'ctx>, inkwell::builder::BuilderError>| {
          r.map(CompiledVal::Float).map_err(|e| e.to_string())
        };
        let compare = |pred: inkwell::FloatPredicate, name: &str| {
          builder
            .build_float_compare(pred, lhs_f, rhs_f, name)
            .map(CompiledVal::Bool)
            .map_err(|e| e.to_string())
        };
        match op {
          BinaryOp::Add => arith(builder.build_float_add(lhs_f, rhs_f, "add")),
          BinaryOp::Sub => arith(builder.build_float_sub(lhs_f, rhs_f, "sub")),
          BinaryOp::Mul => arith(builder.build_float_mul(lhs_f, rhs_f, "mul")),
          BinaryOp::Div => arith(builder.build_float_div(lhs_f, rhs_f, "div")),
          BinaryOp::Eq => compare(inkwell::FloatPredicate::OEQ, "eq"),
          BinaryOp::Neq => compare(inkwell::FloatPredicate::ONE, "neq"),
          BinaryOp::Lt => compare(inkwell::FloatPredicate::OLT, "lt"),
          BinaryOp::Lte => compare(inkwell::FloatPredicate::OLE, "le"),
          BinaryOp::Gt => compare(inkwell::FloatPredicate::OGT, "gt"),
          BinaryOp::Gte => compare(inkwell::FloatPredicate::OGE, "ge"),
          BinaryOp::And | BinaryOp::Or => unreachable!("handled above"),
        }
      }
      TypedExpr::Unary { op, expr, ty } => {
        if ty.has_value() {
          if let Ty::Number(Some(v)) = ty {
            return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
          }
        }
        let inner = self.compile_expr_with_locals(
          expr,
          context,
          module,
          builder,
        global_ptrs,
        global_string_ptrs,
        global_arrays,
        functions,
        locals,
        _current_fn,
        )?;
        match (op, inner) {
          (UnaryOp::Neg, inner) => {
            let f = builder
              .build_float_neg(inner.into_float()?, "neg")
              .map_err(|e| e.to_string())?;
            Ok(CompiledVal::Float(f))
          }
          (UnaryOp::Not, CompiledVal::Bool(b)) => {
            let not = builder.build_not(b, "not").map_err(|e| e.to_string())?;
            Ok(CompiledVal::Bool(not))
          }
          // `!n` on a number is true exactly when `n` is zero.
          (UnaryOp::Not, inner) => {
            let zero = context.f64_type().const_float(0.0);
            let cmp = builder
              .build_float_compare(inkwell::FloatPredicate::OEQ, inner.into_float()?, zero, "not")
              .map_err(|e| e.to_string())?;
            Ok(CompiledVal::Bool(cmp))
          }
        }
      }
      TypedExpr::Block { stmts, ty } => {
        if ty.has_value() {
          if let Ty::Number(Some(v)) = ty {
            return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
          }
        }
        // `let`s are visible to the statements after them in this block only.
        let mut scope = locals.clone();
        let mut last: Option<CompiledVal<'ctx>> = None;
        for stmt in stmts {
          match stmt {
            TypedStmt::Expr(e) => {
              last = Some(self.compile_expr_with_locals(
                e,
                context,
                module,
                builder,
                global_ptrs,
                global_string_ptrs,
                global_arrays,
                functions,
                &scope,
                _current_fn,
              )?);
            }
            TypedStmt::VariableDef { name, value, .. } => {
              let v = self.compile_expr_with_locals(
                value,
                context,
                module,
                builder,
                global_ptrs,
                global_string_ptrs,
                global_arrays,
                functions,
                &scope,
                _current_fn,
              )?;
              scope.insert(name.clone(), v);
              last = None;
            }
            TypedStmt::FunctionDef { name, .. } => {
              return Err(format!(
                "LLVM backend: functions defined inside a block (`{}`) are not supported yet",
                name
              ));
            }
            TypedStmt::StructDef { .. } | TypedStmt::TraitDef { .. } | TypedStmt::ImplDef { .. } => {}
          }
        }
        // A block that ends in a `let` (or has nothing) has no value; like `print`, it
        // produces 0.
        Ok(last.unwrap_or(CompiledVal::Float(context.f64_type().const_float(0.0))))
      }
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ty,
      } => {
        if matches!(ty, Ty::Array(_)) {
          return Err(
            "LLVM backend: conditional expressions cannot yield arrays".to_string(),
          );
        }
        if ty.has_value() {
          if let Ty::Number(Some(v)) = ty {
            return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
          }
        }
        let cond_val = self.compile_expr_with_locals(
          condition,
          context,
          module,
          builder,
        global_ptrs,
        global_string_ptrs,
        global_arrays,
        functions,
        locals,
        _current_fn,
        )?;
        let cond_bool = cond_val.into_bool()?;

        // Only the branch that is taken runs: branch to `then` or `else`, and join the
        // two results with a phi in `ifcont`.
        let func = builder
          .get_insert_block()
          .and_then(|bb| bb.get_parent())
          .ok_or_else(|| "LLVM backend: conditional outside of a function".to_string())?;
        let then_bb = context.append_basic_block(func, "then");
        let else_bb = context.append_basic_block(func, "else");
        let merge_bb = context.append_basic_block(func, "ifcont");
        builder
          .build_conditional_branch(cond_bool, then_bb, else_bb)
          .map_err(|e| e.to_string())?;

        builder.position_at_end(then_bb);
        let then_val = self.compile_expr_with_locals(
          then_branch,
          context,
          module,
          builder,
        global_ptrs,
        global_string_ptrs,
        global_arrays,
        functions,
        locals,
        _current_fn,
        )?;
        // A nested conditional moves the builder on, so the phi's incoming block is
        // wherever the branch ended, not necessarily `then_bb` / `else_bb`.
        let then_end = builder.get_insert_block().expect("builder is positioned");
        builder
          .build_unconditional_branch(merge_bb)
          .map_err(|e| e.to_string())?;

        builder.position_at_end(else_bb);
        let else_val = self.compile_expr_with_locals(
          else_branch,
          context,
          module,
          builder,
        global_ptrs,
        global_string_ptrs,
        global_arrays,
        functions,
        locals,
        _current_fn,
        )?;
        let else_end = builder.get_insert_block().expect("builder is positioned");
        builder
          .build_unconditional_branch(merge_bb)
          .map_err(|e| e.to_string())?;

        builder.position_at_end(merge_bb);
        let (then_bv, else_bv) = match (then_val.as_basic(), else_val.as_basic()) {
          (Some(t), Some(e)) if t.get_type() == e.get_type() => (t, e),
          _ => {
            return Err(
              "LLVM backend: conditional branches must both produce a number, both a boolean or both a string"
                .to_string(),
            )
          }
        };
        let phi = builder
          .build_phi(then_bv.get_type(), "iftmp")
          .map_err(|e| e.to_string())?;
        phi.add_incoming(&[(&then_bv, then_end), (&else_bv, else_end)]);
        CompiledVal::from_basic(phi.as_basic_value())
      }
      TypedExpr::FunctionCall { def, args, ty, .. } => {
        if ty.has_value() {
          if let Ty::Number(Some(v)) = ty {
            return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
          }
          if let Ty::String(Some(s)) = ty {
            return llvm_nul_terminated_string_literal(context, module, builder, s);
          }
        }
        if let Ty::Array(Some(elems)) = ty {
          if elems
            .iter()
            .all(|e| matches!(e, Ty::Number(Some(_))))
          {
            let vals: Vec<f64> = elems
              .iter()
              .map(|e| {
                if let Ty::Number(Some(n)) = e {
                  *n
                } else {
                  0.0
                }
              })
              .collect();
            return array::build_stack_array_from_f64s(context, builder, &vals);
          }
        }
        if let TypedExpr::VariableRef { var, .. } = self.tycheck.ty_db.expr(def) {
          let f64_type = context.f64_type();
          if var == "print" && args.len() == 1 {
            let arg_v = self.compile_expr_with_locals(
              &args[0],
              context,
              module,
              builder,
              global_ptrs,
              global_string_ptrs,
              global_arrays,
              functions,
              locals,
              _current_fn,
            )?;
            match arg_v {
              CompiledVal::Float(fv) => {
                let print_fn = functions
                  .get("print")
                  .copied()
                  .ok_or_else(|| "LLVM backend: print builtin missing".to_string())?;
                let _ = builder
                  .build_call(
                    print_fn,
                    &[BasicMetadataValueEnum::FloatValue(fv)],
                    "print_f",
                  )
                  .map_err(|e| e.to_string())?;
                return Ok(CompiledVal::Float(f64_type.const_float(0.0)));
              }
              CompiledVal::String(sp) => {
                let printf_fn = module.get_function("printf").ok_or_else(|| {
                  "LLVM backend: printf not declared (include print in externals)".to_string()
                })?;
                let fmt = builder
                  .build_global_string_ptr("%s\n", "printf_s_fmt")
                  .map_err(|e| e.to_string())?;
                let fmt_ptr = fmt.as_pointer_value();
                let call_args: Vec<BasicMetadataValueEnum> =
                  vec![fmt_ptr.into(), sp.into()];
                let _ = builder
                  .build_call(printf_fn, &call_args, "printf_s")
                  .map_err(|e| e.to_string())?;
                return Ok(CompiledVal::Float(f64_type.const_float(0.0)));
              }
              CompiledVal::Bool(b) => {
                let printf_fn = module.get_function("printf").ok_or_else(|| {
                  "LLVM backend: printf not declared (include print in externals)".to_string()
                })?;
                let fmt = builder
                  .build_global_string_ptr("%s\n", "printf_s_fmt")
                  .map_err(|e| e.to_string())?;
                let true_str = builder
                  .build_global_string_ptr("true", "bool_true")
                  .map_err(|e| e.to_string())?;
                let false_str = builder
                  .build_global_string_ptr("false", "bool_false")
                  .map_err(|e| e.to_string())?;
                let text = builder
                  .build_select(
                    b,
                    true_str.as_pointer_value(),
                    false_str.as_pointer_value(),
                    "bool_str",
                  )
                  .map_err(|e| e.to_string())?;
                let call_args: Vec<BasicMetadataValueEnum> =
                  vec![fmt.as_pointer_value().into(), text.into()];
                let _ = builder
                  .build_call(printf_fn, &call_args, "printf_b")
                  .map_err(|e| e.to_string())?;
                return Ok(CompiledVal::Float(f64_type.const_float(0.0)));
              }
              CompiledVal::Array { .. } => {
                return Err(
                  "LLVM backend: print expects a number, boolean or string argument".to_string(),
                );
              }
            }
          }
          if var == "read" && args.len() == 1 {
            let path = self
              .compile_expr_with_locals(
                &args[0],
                context,
                module,
                builder,
                global_ptrs,
                global_string_ptrs,
                global_arrays,
                functions,
                locals,
                _current_fn,
              )?
              .into_string()?;
            let read_fn = functions
              .get("read")
              .copied()
              .ok_or_else(|| "LLVM backend: read builtin missing".to_string())?;
            let call = builder
              .build_call(read_fn, &[path.into()], "read_call")
              .map_err(|e| e.to_string())?;
            let pv = match call.try_as_basic_value() {
              ValueKind::Basic(bv) => bv.into_pointer_value(),
              _ => return Err("LLVM backend: read returned no value".to_string()),
            };
            return Ok(CompiledVal::String(pv));
          }
          if var == "write" && args.len() == 2 {
            let p = self
              .compile_expr_with_locals(
                &args[0],
                context,
                module,
                builder,
                global_ptrs,
                global_string_ptrs,
                global_arrays,
                functions,
                locals,
                _current_fn,
              )?
              .into_string()?;
            let c = self
              .compile_expr_with_locals(
                &args[1],
                context,
                module,
                builder,
                global_ptrs,
                global_string_ptrs,
                global_arrays,
                functions,
                locals,
                _current_fn,
              )?
              .into_string()?;
            let write_fn = functions
              .get("write")
              .copied()
              .ok_or_else(|| "LLVM backend: write builtin missing".to_string())?;
            let call = builder
              .build_call(write_fn, &[p.into(), c.into()], "write_call")
              .map_err(|e| e.to_string())?;
            let fv = match call.try_as_basic_value() {
              ValueKind::Basic(bv) => bv.into_float_value(),
              _ => return Err("LLVM backend: write returned no value".to_string()),
            };
            return Ok(CompiledVal::Float(fv));
          }
        }
        if let TypedExpr::ObjectFieldAccess { object, field, .. } = self.tycheck.ty_db.expr(def) {
          if field == "length" && args.is_empty() {
            let arr = self.compile_expr_with_locals(
              object,
              context,
              module,
              builder,
              global_ptrs,
              global_string_ptrs,
              global_arrays,
              functions,
              locals,
              _current_fn,
            )?;
            return match arr {
              CompiledVal::Array { len, .. } => Ok(CompiledVal::Float(
                context.f64_type().const_float(len as f64),
              )),
              _ => Err("LLVM backend: `.length` requires an array receiver".to_string()),
            };
          }
          if field == "push" && args.len() == 1 {
            let arr = self.compile_expr_with_locals(
              object,
              context,
              module,
              builder,
              global_ptrs,
              global_string_ptrs,
              global_arrays,
              functions,
              locals,
              _current_fn,
            )?;
            let arg = self
              .compile_expr_with_locals(
                &args[0],
                context,
                module,
                builder,
                global_ptrs,
                global_string_ptrs,
                global_arrays,
                functions,
                locals,
                _current_fn,
              )?
              .into_float()?;
            return match arr {
              CompiledVal::Array { data_ptr, len } => {
                array::llvm_array_append(context, module, builder, data_ptr, len, arg)
              }
              _ => Err("LLVM backend: `.push` requires an array receiver".to_string()),
            };
          }
        }
        let mut arg_vals = Vec::with_capacity(args.len());
        for a in args {
          arg_vals.push(self.compile_expr_with_locals(
            a,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
            global_arrays,
            functions,
            locals,
            _current_fn,
          )?);
        }
        // Externals (stdlib builtins) take numbers. User functions get a version per
        // combination of argument types, compiled the first time it is called.
        let external = match self.tycheck.ty_db.expr(def) {
          TypedExpr::VariableRef { var, .. } => functions.get(var.as_str()).copied(),
          _ => None,
        };
        let callee = match external {
          Some(f) => f,
          None => {
            let (name, fn_def) = match self.tycheck.ty_db.expr(def) {
              TypedExpr::FunctionDef(fd @ FunctionDef { name: Some(n), .. }) => (n.as_str(), fd),
              TypedExpr::VariableRef { var, .. } => match self.tycheck.ty_db.definition_expr(var) {
                Some(TypedExpr::FunctionDef(fd)) => (var.as_str(), fd),
                _ => return Err(format!("unknown function: {}", var)),
              },
              _ => return Err("call target must be a named function".to_string()),
            };
            let kinds = arg_vals
              .iter()
              .map(ScalarKind::of)
              .collect::<Result<Vec<_>, _>>()?;
            self.user_function(
              name,
              fn_def,
              &kinds,
              ty,
              context,
              module,
              builder,
              global_ptrs,
              global_string_ptrs,
              global_arrays,
              functions,
            )?
          }
        };
        let args_meta: Vec<BasicMetadataValueEnum> = match external {
          Some(_) => arg_vals
            .into_iter()
            .map(|v| v.into_float().map(BasicMetadataValueEnum::FloatValue))
            .collect::<Result<_, _>>()?,
          None => arg_vals
            .iter()
            .map(|v| v.as_basic().expect("scalar argument").into())
            .collect(),
        };
        let call_site = builder
          .build_call(callee, &args_meta, "call")
          .map_err(|e| e.to_string())?;
        let result = match call_site.try_as_basic_value() {
          ValueKind::Basic(bv) => bv,
          _ => return Err("call must return a value".to_string()),
        };
        CompiledVal::from_basic(result)
      }
      TypedExpr::StructConstructor { .. } | TypedExpr::StructInstance { .. } => {
        Err("LLVM backend: struct types not yet supported".to_string())
      }
      TypedExpr::FunctionDef(_) => Err("nested function definitions not supported in LLVM backend".to_string()),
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
      TypedExpr::Array { vals: Some(idxs), .. } => {
        let mut elems = Vec::with_capacity(idxs.len());
        for idx in idxs {
          let v = self.compile_expr_with_locals(
            idx,
            context,
            module,
            builder,
        global_ptrs,
        global_string_ptrs,
        global_arrays,
        functions,
        locals,
        _current_fn,
          )?;
          elems.push(v.into_float()?);
        }
        array::build_stack_array_from_float_vals(context, builder, &elems)
      }
      TypedExpr::Array { vals: None, .. } => {
        Err("LLVM backend: incomplete array literal".to_string())
      }
      TypedExpr::Object { .. } => Err("LLVM backend: objects not yet supported".to_string()),
      TypedExpr::ObjectFieldAccess { .. } => Err("LLVM backend: object field access not yet supported".to_string()),
      TypedExpr::DynamicMethodCall { .. } => {
        Err("LLVM backend: dynamic method dispatch not yet supported".to_string())
      }
      TypedExpr::For {
        binding,
        iterable,
        where_clause,
        acc_init,
        fold_acc,
        fold_index,
        body,
        ty,
      } => {
        // `for x in xs [where c] [|init|] [|acc, i|] body` evaluates to the last body value,
        // or with `|acc, i|` to the accumulator, which each iteration replaces with the
        // body's value. Lowered to a counted loop over the (fixed-length) array, with the
        // result kept in a stack slot.
        let (data_ptr, len) = match self.compile_expr_with_locals(
          iterable,
          context,
          module,
          builder,
          global_ptrs,
          global_string_ptrs,
          global_arrays,
          functions,
          locals,
          _current_fn,
        )? {
          CompiledVal::Array { data_ptr, len } => (data_ptr, len),
          other => {
            return Err(format!(
              "LLVM backend: `for` needs an array to loop over, but got {:?}",
              ScalarKind::of(&other)
            ))
          }
        };
        let init = match acc_init {
          Some(i) => self.compile_expr_with_locals(
            i,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
            global_arrays,
            functions,
            locals,
            _current_fn,
          )?,
          None => match ty {
            Ty::Boolean(_) => CompiledVal::Bool(context.bool_type().const_zero()),
            Ty::String(_) => llvm_nul_terminated_string_literal(context, module, builder, "")?,
            Ty::Number(_) | Ty::Void => CompiledVal::Float(context.f64_type().const_zero()),
            other => {
              return Err(format!(
                "LLVM backend: `for` loops producing `{}` are not supported",
                other
              ))
            }
          },
        };
        let result_ty = ScalarKind::of(&init)?.llvm_type(context);
        let i64_t = context.i64_type();
        let f64_t = context.f64_type();
        let result_slot = builder
          .build_alloca(result_ty, "for_result")
          .map_err(|e| e.to_string())?;
        builder
          .build_store(result_slot, init.as_basic().expect("scalar"))
          .map_err(|e| e.to_string())?;
        let idx_slot = builder.build_alloca(i64_t, "for_idx").map_err(|e| e.to_string())?;
        builder
          .build_store(idx_slot, i64_t.const_zero())
          .map_err(|e| e.to_string())?;

        let func = builder
          .get_insert_block()
          .and_then(|bb| bb.get_parent())
          .ok_or_else(|| "LLVM backend: `for` outside of a function".to_string())?;
        let cond_bb = context.append_basic_block(func, "for_cond");
        let body_bb = context.append_basic_block(func, "for_body");
        let step_bb = context.append_basic_block(func, "for_step");
        let end_bb = context.append_basic_block(func, "for_end");
        builder.build_unconditional_branch(cond_bb).map_err(|e| e.to_string())?;

        builder.position_at_end(cond_bb);
        let idx = builder
          .build_load(i64_t, idx_slot, "i")
          .map_err(|e| e.to_string())?
          .into_int_value();
        let more = builder
          .build_int_compare(
            inkwell::IntPredicate::ULT,
            idx,
            i64_t.const_int(len as u64, false),
            "more",
          )
          .map_err(|e| e.to_string())?;
        builder
          .build_conditional_branch(more, body_bb, end_bb)
          .map_err(|e| e.to_string())?;

        builder.position_at_end(body_bb);
        let elem_ptr = unsafe { builder.build_gep(f64_t, data_ptr, &[idx], "elem_ptr") }
          .map_err(|e| e.to_string())?;
        let elem = builder
          .build_load(f64_t, elem_ptr, binding)
          .map_err(|e| e.to_string())?
          .into_float_value();
        let mut scope = locals.clone();
        scope.insert(binding.clone(), CompiledVal::Float(elem));
        if let Some(acc_name) = fold_acc {
          let acc = builder
            .build_load(result_ty, result_slot, acc_name)
            .map_err(|e| e.to_string())?;
          scope.insert(acc_name.clone(), CompiledVal::from_basic(acc)?);
        }
        if let Some(idx_name) = fold_index {
          let as_number = builder
            .build_unsigned_int_to_float(idx, f64_t, idx_name)
            .map_err(|e| e.to_string())?;
          scope.insert(idx_name.clone(), CompiledVal::Float(as_number));
        }
        if let Some(w) = where_clause {
          let keep = self
            .compile_expr_with_locals(
              w,
              context,
              module,
              builder,
              global_ptrs,
              global_string_ptrs,
              global_arrays,
              functions,
              &scope,
              _current_fn,
            )?
            .into_bool()?;
          let kept_bb = context.append_basic_block(func, "for_kept");
          builder
            .build_conditional_branch(keep, kept_bb, step_bb)
            .map_err(|e| e.to_string())?;
          builder.position_at_end(kept_bb);
        }
        let value = self.compile_expr_with_locals(
          body,
          context,
          module,
          builder,
          global_ptrs,
          global_string_ptrs,
          global_arrays,
          functions,
          &scope,
          _current_fn,
        )?;
        match value.as_basic() {
          Some(bv) if bv.get_type() == result_ty => {
            builder.build_store(result_slot, bv).map_err(|e| e.to_string())?;
          }
          _ => {
            return Err(
              "LLVM backend: `for` body must produce the same kind of value as its initializer"
                .to_string(),
            )
          }
        }
        builder.build_unconditional_branch(step_bb).map_err(|e| e.to_string())?;

        builder.position_at_end(step_bb);
        let next = builder
          .build_int_add(idx, i64_t.const_int(1, false), "next")
          .map_err(|e| e.to_string())?;
        builder.build_store(idx_slot, next).map_err(|e| e.to_string())?;
        builder.build_unconditional_branch(cond_bb).map_err(|e| e.to_string())?;

        builder.position_at_end(end_bb);
        let result = builder
          .build_load(result_ty, result_slot, "for_value")
          .map_err(|e| e.to_string())?;
        CompiledVal::from_basic(result)
      }
      TypedExpr::Unresolved => Err("LLVM backend: unresolved expression".to_string()),
      TypedExpr::Error => Err("LLVM backend: typed expression error".to_string()),
    }
  }
}
