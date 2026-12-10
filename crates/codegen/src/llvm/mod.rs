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
use std::sync::atomic::{AtomicUsize, Ordering};

use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum};
use inkwell::values::{
  AggregateValueEnum, BasicMetadataValueEnum, BasicValue, BasicValueEnum, FunctionValue,
  PointerValue, ValueKind,
};
use inkwell::AddressSpace;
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
  let ptr = unsafe { builder.build_gep(arr_ty, global.as_pointer_value(), &[z, z], "cstr") }
    .map_err(|e| e.to_string())?;
  Ok(CompiledVal::String(ptr))
}

/// What a value is at the LLVM level. User functions get one LLVM function per combination
/// of argument kinds (`f_greet__s` for a string argument); all-number versions keep the
/// plain name (`f_greet`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Kind {
  Number,
  Bool,
  Str,
  /// An object or struct instance: index into the generator's shape registry.
  Object(usize),
  /// A function value: index into the generator's function-shape registry, which says
  /// which definition it is and what it captured.
  Func(usize),
  /// An array: index into the generator's array registry, which records the element kind.
  Array(usize),
}

impl Kind {
  pub(crate) fn of(val: &CompiledVal<'_>) -> Result<Self, String> {
    match val {
      CompiledVal::Float(_) => Ok(Kind::Number),
      CompiledVal::Bool(_) => Ok(Kind::Bool),
      CompiledVal::String(_) => Ok(Kind::Str),
      CompiledVal::Object { shape, .. } => Ok(Kind::Object(*shape)),
      CompiledVal::Func { shape, .. } => Ok(Kind::Func(*shape)),
      CompiledVal::Array { arr, .. } => Ok(Kind::Array(*arr)),
    }
  }

  fn code(self) -> String {
    match self {
      Kind::Number => "n".to_string(),
      Kind::Bool => "b".to_string(),
      Kind::Str => "s".to_string(),
      Kind::Object(id) => format!("o{}", id),
      Kind::Func(id) => format!("c{}", id),
      Kind::Array(id) => format!("a{}", id),
    }
  }
}

/// The layout of an object: its fields sorted by name (so `{ a, b }` and `{ b, a }` share
/// one layout), plus the struct name for `new Name { }` instances. Lowered to an LLVM
/// struct with the fields in this order.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Shape {
  pub(crate) name: Option<String>,
  pub(crate) fields: Vec<(String, Kind)>,
}

/// A function value's identity: the definition it runs (`def`, a `TypedExpr::FunctionDef`),
/// its name if it has one, and the variables it captured, sorted by name. At runtime the
/// value is just an LLVM struct of the captured values; which code to run is known at
/// compile time, so calls through function values are direct calls.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct FuncShape {
  pub(crate) def: TypedDatabaseIdx,
  pub(crate) name: Option<String>,
  pub(crate) captures: Vec<(String, Kind)>,
}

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
}

impl<'tycheck> CodeGenerator for LlvmGenerator<'tycheck> {
  fn generate(&self) -> String {
    self
      .generate_llvm()
      .unwrap_or_else(|e| panic!("LLVM codegen: {}", e))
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
    assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
    let ast = Root::cast(parse.syntax()).expect("cast root");
    let hir = lower(ast);
    let mut tycheck = TyCheck::new(hir);
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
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
      external_functions_for_backend, external_signatures_for_backend, globals_for_backend, Backend,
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

    let mut ext: HashMap<String, usize> = external_functions_for_backend(Backend::Llvm)
      .into_iter()
      .collect();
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
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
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
      external_functions_for_backend, external_signatures_for_backend, globals_for_backend, Backend,
    };

    let parse = parse("print(\"ab\")");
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
      external_functions_for_backend(Backend::Llvm)
        .into_iter()
        .collect();
    let ir = LlvmGenerator::new(&tycheck)
      .with_external_functions(ext)
      .generate_llvm()
      .expect("llvm generation");
    assert_snapshot!("llvm_ir_print_string_literal", normalize_llvm_ir(&ir));
  }

  /// Type-check `source` with the LLVM prelude (so `print` is available) and return a
  /// generator configured with the prelude's external functions.
  fn with_prelude_generator<R>(source: &str, f: impl FnOnce(LlvmGenerator) -> R) -> R {
    use duckstruct_std::{
      external_functions_for_backend, external_signatures_for_backend, globals_for_backend, Backend,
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
      external_functions_for_backend(Backend::Llvm)
        .into_iter()
        .collect();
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
    with_prelude_generator(source, |g| {
      g.compile_to_object_file(&obj).expect("emit object")
    });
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
    let run = std::process::Command::new(&exe)
      .output()
      .expect("run program");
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
    assert_eq!(
      run_program("f show(n) { print(!(n > 2)) }\nshow(3)"),
      "false\n"
    );
    assert_eq!(
      run_program("f show(n) { print((n > 2) == true) }\nshow(1)"),
      "false\n"
    );
  }

  #[test]
  fn llvm_run_prints_decimal_literals() {
    // Compare values rather than text so this holds however `print` formats numbers.
    let out = run_program("print(0.5)\nprint(12.75)\nlet a = 0.1 + 0.2\nprint(a > 0.3)");
    let lines: Vec<&str> = out.lines().collect();
    assert_eq!(lines.len(), 3, "output:\n{}", out);
    assert_eq!(lines[0].parse::<f64>().unwrap(), 0.5, "output:\n{}", out);
    assert_eq!(lines[1].parse::<f64>().unwrap(), 12.75, "output:\n{}", out);
    assert_eq!(lines[2], "true", "output:\n{}", out);
  }

  #[test]
  fn llvm_run_only_takes_one_branch() {
    let source = "f show(n) { if n > 2 { print(\"big\") } else { print(\"small\") } }\nshow(3)";
    assert_eq!(run_program(source), "big\n");
  }

  #[test]
  fn llvm_run_recursive_factorial() {
    let direct = "f fact(n) { if n <= 1 { 1 } else { n * fact(n - 1) } }\nprint(fact(5))";
    assert_eq!(run_program(direct), "120\n");
    // Through another function, so `fact` is called with an unknown argument at runtime.
    let indirect = "f fact(n) { if n == 1 { 1 } else { fact(n - 1) * n } }\n\
                    f show(n) { print(fact(n)) }\n\
                    show(10)";
    assert_eq!(run_program(indirect), "3628800\n");
  }

  #[test]
  fn llvm_run_string_and_boolean_parameters() {
    assert_eq!(
      run_program("f greet(name) { print(name) }\ngreet(\"Ada\")"),
      "Ada\n"
    );
    assert_eq!(
      run_program("f show(flag) { print(!flag) }\nshow(true)"),
      "false\n"
    );
  }

  #[test]
  fn llvm_run_one_function_called_with_different_argument_types() {
    let source = "f show(x) { print(x) }\nf run(n) { show(n); show(\"hi\"); show(n > 0) }\nrun(1)";
    assert_eq!(run_program(source), "1\nhi\ntrue\n");
  }

  #[test]
  fn llvm_ir_versions_functions_by_argument_type() {
    let ir =
      llvm_ir_with_prelude("f show(x) { print(x) }\nf run(n) { show(n); show(\"hi\") }\nrun(1)");
    assert!(ir.contains("define double @f_show(double"), "ir:\n{}", ir);
    assert!(ir.contains("define double @f_show__s(ptr"), "ir:\n{}", ir);
  }

  #[test]
  fn llvm_run_string_comparisons() {
    let source =
      "f show(a, b) { print(a == b); print(a != b); print(a < b) }\nshow(\"apple\", \"banana\")";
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
    assert_eq!(run_program(last), "30\n");
    let sum = "f show(n) { print(for x in [1, 2, 3, 4] |0| |acc, i| acc + x * n + i) }\nshow(2)";
    assert_eq!(run_program(sum), "26\n");
    let filtered =
      "f show(n) { print(for x in [1, 2, 3, 4] where x < n |0| |acc, i| acc + x) }\nshow(3)";
    assert_eq!(run_program(filtered), "3\n");
  }

  #[test]
  fn llvm_run_for_loop_body_side_effects() {
    let source = "f show(n) { for x in [1, 2, 3] where x != n print(x) }\nshow(2)";
    assert_eq!(run_program(source), "1\n3\n");
  }

  #[test]
  fn llvm_run_object_literal_and_fields() {
    let source = "f show(n) { let p = new { x: n, y: n * 2, name: \"pt\" }; print(p.y); print(p.name) }\nshow(3)";
    assert_eq!(run_program(source), "6\npt\n");
  }

  #[test]
  fn llvm_run_duck_typed_object_parameter() {
    // `area` gets one version per object layout; field order in the literal doesn't matter.
    let source = "f area(s) { s.w * s.h }\n\
                  f show(n) { print(area(new { w: n, h: 2 })); print(area(new { h: 3, label: \"x\", w: n })) }\n\
                  show(5)";
    assert_eq!(run_program(source), "10\n15\n");
  }

  #[test]
  fn llvm_run_function_returning_object() {
    let source = "f make(n) { let p = new { x: n, y: n + 1 }; p }\n\
                  f show(n) { let p = make(n); print(p.x + p.y) }\n\
                  show(4)";
    assert_eq!(run_program(source), "9\n");
  }

  #[test]
  fn llvm_run_nested_objects_and_globals() {
    let source = "let origin = new { x: 1, y: 2 }\n\
                  f show(n) { let line = new { from: origin, to: new { x: n, y: n } }; print(line.to.x - line.from.x) }\n\
                  show(10)";
    assert_eq!(run_program(source), "9\n");
  }

  #[test]
  fn llvm_run_struct_instance_with_trait_method() {
    let source = "trait Speak {\n  f speak(x);\n}\n\
                  struct Dog { }\n\
                  impl Speak for Dog {\n  f speak(x) { print(\"woof\") }\n}\n\
                  f show(n) { let d = new Dog { }; d.speak() }\n\
                  show(1)";
    assert_eq!(run_program(source), "woof\n");
  }

  #[test]
  fn llvm_run_keeps_side_effects_of_calls_with_known_results() {
    let source = "f noisy() { print(\"hi\"); 1 }\nprint(noisy())";
    assert_eq!(run_program(source), "hi\n1\n");
  }

  #[test]
  fn llvm_ir_still_folds_pure_expressions() {
    let ir = llvm_ir_with_prelude("f double(x) { x * 2 }\nprint(double(3) + 1)");
    assert!(ir.contains("@f_print(double 7.000000e+00)"), "ir:\n{}", ir);
  }

  #[test]
  fn llvm_run_prints_numbers_like_javascript() {
    let source = "f show(n) {\n\
                  print(n * 120); print(n / 3); print(n / 10 + n / 5); print(0 - n * 5 / 2)\n\
                  print(n / 0); print(0 - n / 0); print((n - n) / (n - n)); print(0 * (0 - n))\n\
                  print(n * 1000000000000000000000); print(n * 100000000000000000000)\n\
                  }\nshow(1)";
    assert_eq!(
      run_program(source),
      "120\n0.3333333333333333\n0.30000000000000004\n-2.5\n\
       Infinity\n-Infinity\nNaN\n0\n\
       1e+21\n100000000000000000000\n"
    );
  }

  #[test]
  fn llvm_run_lambda_passed_to_higher_order_function() {
    let source = "f apply(g, x) { g(x) }\nf show(k) { print(apply(f(y) = y * 2, k)) }\nshow(5)";
    assert_eq!(run_program(source), "10\n");
  }

  #[test]
  fn llvm_run_closure_captures_variables() {
    let source = "f apply(g, x) { g(x) }\n\
                  f make_adder(n) { f(x) = x + n }\n\
                  f show(k) { let add = make_adder(k); print(add(10)); print(apply(add, 1)) }\n\
                  show(5)";
    assert_eq!(run_program(source), "15\n6\n");
  }

  #[test]
  fn llvm_run_named_function_as_value() {
    let source = "f apply(g, x) { g(x) }\nf double(x) { x * 2 }\nf show(k) { print(apply(double, k)) }\nshow(5)";
    assert_eq!(run_program(source), "10\n");
  }

  #[test]
  fn llvm_run_lambda_calculus_booleans() {
    let source = "let TRUE = f(x) = f(y) = x\n\
                  let FALSE = f(x) = f(y) = y\n\
                  let IF = f(cond) = f(x) = f(y) = cond(x)(y)\n\
                  f show(c) { print(IF(c)(\"yes\")(\"no\")) }\n\
                  show(TRUE)\n\
                  show(FALSE)";
    assert_eq!(run_program(source), "yes\nno\n");
  }

  #[test]
  fn llvm_run_closure_returning_closure() {
    let source = "f twice(g) { f(x) = g(g(x)) }\n\
                  f show(k) { let inc = f(y) = y + 1; print(twice(inc)(k)); print(twice(twice(inc))(k)) }\n\
                  show(10)";
    assert_eq!(run_program(source), "12\n14\n");
  }

  #[test]
  fn llvm_run_function_in_object_field() {
    let source =
      "f show(k) { let o = new { scale: f(x) = x * k, label: \"x\" }; print(o.scale(3)) }\nshow(2)";
    assert_eq!(run_program(source), "6\n");
  }

  #[test]
  fn llvm_rejects_choosing_between_functions_at_runtime() {
    let err = with_prelude_generator(
      "f inc(x) { x + 1 }\nf dec(x) { x - 1 }\nf show(c) { let g = if c { inc } else { dec }; print(g(1)) }\nshow(true)",
      |g| g.generate_llvm(),
    )
    .expect_err("must not silently pick one function");
    assert!(err.contains("same function"), "{}", err);
  }

  #[test]
  fn llvm_run_duck_typed_method_calls() {
    // `speak` gets a version per object layout; each calls its own `sound` method, and a
    // method can capture variables from where the object was built.
    let source = "f speak(a, times) { a.sound(times) }\n\
                  f show(n) {\n\
                  print(speak(new { sound: f(t) = t * 2 }, n));\n\
                  print(speak(new { legs: 4, sound: f(t) = t + n }, n))\n\
                  }\nshow(3)";
    assert_eq!(run_program(source), "6\n6\n");
  }

  #[test]
  fn llvm_run_arrays_passed_and_returned() {
    let source = "f total(xs) { for x in xs |0| |acc, i| acc + x }\n\
                  f make(n) { [n, n * 2, n * 3] }\n\
                  f show(n) { let xs = make(n); print(total(xs)); print(xs.length()); print(total(xs.push(100))) }\n\
                  show(2)";
    assert_eq!(run_program(source), "12\n3\n112\n");
  }

  #[test]
  fn llvm_run_array_built_at_runtime() {
    // Starts from `[]` (element kind unknown) and pushes numbers in a loop.
    let source = "f scaled(n) { for x in [1, 2, 3, 4] |[]| |acc, i| acc.push(x * n) }\n\
                  f show(n) { let ys = scaled(n); print(ys.length()); for y in ys print(y) }\n\
                  show(10)";
    assert_eq!(run_program(source), "4\n10\n20\n30\n40\n");
  }

  #[test]
  fn llvm_run_arrays_of_strings_and_objects() {
    let source = "f show(n) {\n\
                  for s in [\"a\", \"b\"] print(s + \"!\");\n\
                  print(for p in [new { w: 1 }, new { w: n }] |0| |acc, i| acc + p.w)\n\
                  }\nshow(5)";
    assert_eq!(run_program(source), "a!\nb!\n6\n");
  }

  #[test]
  fn llvm_run_arrays_in_objects_closures_and_globals() {
    let source = "let base = [1, 2, 3]\n\
                  f show(n) {\n\
                  let o = new { xs: base.push(n) };\n\
                  let count = f() = o.xs.length() * n;\n\
                  print(o.xs.length()); print(count());\n\
                  print(for x in base |0| |acc, i| acc + x * n)\n\
                  }\nshow(2)";
    assert_eq!(run_program(source), "4\n8\n12\n");
  }

  #[test]
  fn llvm_run_empty_arrays() {
    let source = "f show(n) { let e = []; print(e.length()); print(e.push(n).length()); print(for x in e |7| |acc, i| acc + x) }\nshow(3)";
    assert_eq!(run_program(source), "0\n1\n7\n");
  }

  #[test]
  fn llvm_rejects_arrays_of_mixed_kinds() {
    let err = with_prelude_generator(
      "f show(n) { let xs = [n, \"a\"]; print(xs.length()) }\nshow(1)",
      |g| g.generate_llvm(),
    )
    .expect_err("mixed arrays aren't supported");
    assert!(err.contains("one kind"), "{}", err);
  }

  #[test]
  fn llvm_ir_destructured_array_elements_are_bounds_checked() {
    // `xs` is only known at runtime here, so a too-short array must stop the program
    // instead of reading past its end.
    let ir = llvm_ir_with_prelude(
      "f second(xs) { let [a, b] = xs; b }\nf show(n) { print(second([n, n + 1])) }\nshow(1)",
    );
    assert!(ir.contains("call void @abort()"), "ir:\n{}", ir);
  }

  #[test]
  fn llvm_run_let_definition_runs_once() {
    let source = "f noisy(k) { print(\"ran\"); k }\nf show(k) { let a = noisy(k); print(a); print(a) }\nshow(5)";
    assert_eq!(run_program(source), "ran\n5\n5\n");
  }

  #[test]
  fn llvm_run_local_let_in_function_body() {
    let source = "f calc(x) { let y = x * 2; let z = y + 1; z }\n\
                  f show(x) { print(calc(x)) }\n\
                  show(4)";
    assert_eq!(run_program(source), "9\n");
  }

  #[test]
  fn llvm_run_boolean_returning_function() {
    let source = "f is_big(n) { n > 2 }\nf show(n) { print(is_big(n)) }\nshow(3)";
    assert_eq!(run_program(source), "true\n");
  }

  #[test]
  fn llvm_run_every_top_level_expression_in_order() {
    assert_eq!(run_program("print(1)\nprint(2)"), "1\n2\n");
    // Expressions run interleaved with computed globals, so each sees the lets before it.
    let source = "f twice(s) { s + s }\n\
                  let a = twice(\"a\")\n\
                  print(a)\n\
                  let b = twice(a)\n\
                  print(b)\n\
                  print(\"end\")";
    assert_eq!(run_program(source), "aa\naaaa\nend\n");
  }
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

  /// The id of `shape`, registering it the first time it is seen.
  pub(crate) fn intern_shape(&self, shape: Shape) -> usize {
    let mut shapes = self.shapes.borrow_mut();
    if let Some(i) = shapes.iter().position(|s| *s == shape) {
      return i;
    }
    shapes.push(shape);
    shapes.len() - 1
  }

  pub(crate) fn shape(&self, id: usize) -> Shape {
    self.shapes.borrow()[id].clone()
  }

  /// The id of `shape`, registering it the first time it is seen. Fails past a generous
  /// limit, which only a function that builds ever-deeper closures of itself reaches.
  pub(crate) fn intern_func(&self, shape: FuncShape) -> Result<usize, String> {
    let mut shapes = self.func_shapes.borrow_mut();
    if let Some(i) = shapes.iter().position(|s| *s == shape) {
      return Ok(i);
    }
    if shapes.len() >= 10_000 {
      return Err(
        "LLVM backend: too many distinct function values (closures nesting without end?)"
          .to_string(),
      );
    }
    shapes.push(shape);
    Ok(shapes.len() - 1)
  }

  pub(crate) fn func_shape(&self, id: usize) -> FuncShape {
    self.func_shapes.borrow()[id].clone()
  }

  /// The id of arrays whose elements are `elem` (`None`: no elements, kind unknown).
  pub(crate) fn intern_array(&self, elem: Option<Kind>) -> usize {
    let mut arrays = self.arrays.borrow_mut();
    if let Some(i) = arrays.iter().position(|e| *e == elem) {
      return i;
    }
    arrays.push(elem);
    arrays.len() - 1
  }

  pub(crate) fn array_elem(&self, id: usize) -> Option<Kind> {
    self.arrays.borrow()[id]
  }

  /// The kind two values joining (if/else branches, loop iterations, a function's
  /// returns) can share: equal kinds, or an empty array of unknown element kind (`[]`)
  /// with any other array, which have the same LLVM type. `None` if they can't join.
  fn join_kinds(&self, a: Kind, b: Kind) -> Option<Kind> {
    match (a, b) {
      _ if a == b => Some(a),
      (Kind::Array(x), Kind::Array(y)) => match (self.array_elem(x), self.array_elem(y)) {
        (None, _) => Some(b),
        (_, None) => Some(a),
        _ => None,
      },
      _ => None,
    }
  }

  /// The array kind for elements `elems`, which must all be of one kind.
  fn array_kind_of(&self, elems: &[CompiledVal<'_>]) -> Result<usize, String> {
    let mut elem: Option<Kind> = None;
    for v in elems {
      let k = Kind::of(v)?;
      match elem {
        None => elem = Some(k),
        Some(e) if e == k => {}
        Some(_) => {
          return Err(
            "LLVM backend: arrays must hold one kind of value (all numbers, all strings, ...)"
              .to_string(),
          )
        }
      }
    }
    Ok(self.intern_array(elem))
  }

  /// Names a function body refers to (variables, parameters), including inside nested
  /// lambdas. A lambda captures the ones that are locals where it is created.
  fn referenced_names(&self, idx: &TypedDatabaseIdx, out: &mut std::collections::HashSet<String>) {
    let mut visit = |i: &TypedDatabaseIdx| self.referenced_names(i, out);
    match self.tycheck.ty_db.expr(idx) {
      TypedExpr::VariableRef { var, .. } => {
        out.insert(var.clone());
      }
      TypedExpr::FunctionParameter { name, .. } => {
        out.insert(name.clone());
      }
      TypedExpr::Array { vals, .. } => vals.iter().flatten().for_each(visit),
      TypedExpr::Binary { lhs, rhs, .. } => {
        visit(lhs);
        visit(rhs);
      }
      TypedExpr::Unary { expr, .. } => visit(expr),
      TypedExpr::Block { stmts, .. } => {
        for st in stmts {
          match st {
            TypedStmt::Expr(e) | TypedStmt::VariableDef { value: e, .. } => visit(e),
            _ => {}
          }
        }
      }
      TypedExpr::FunctionDef(fd) => visit(&fd.body),
      TypedExpr::FunctionCall { def, args, .. } => {
        visit(def);
        args.iter().for_each(visit);
      }
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        visit(condition);
        visit(then_branch);
        visit(else_branch);
      }
      TypedExpr::Object { fields, .. } => fields.values().for_each(visit),
      TypedExpr::ObjectFieldAccess { object, .. } => visit(object),
      TypedExpr::ArrayElement { array, .. } => visit(array),
      TypedExpr::DynamicMethodCall { receiver, args, .. } => {
        visit(receiver);
        args.iter().for_each(visit);
      }
      TypedExpr::For {
        iterable,
        where_clause,
        acc_init,
        body,
        ..
      } => {
        visit(iterable);
        where_clause.iter().for_each(&mut visit);
        acc_init.iter().for_each(&mut visit);
        visit(body);
      }
      _ => {}
    }
  }

  /// The kind for a type the checker has pinned down, if the backend can represent it.
  pub(crate) fn kind_from_ty(&self, ty: &Ty) -> Option<Kind> {
    match ty {
      Ty::Number(_) => Some(Kind::Number),
      Ty::Boolean(_) => Some(Kind::Bool),
      Ty::String(_) => Some(Kind::Str),
      Ty::Object(Some(fields)) => {
        let mut kinds = fields
          .iter()
          .map(|(name, t)| self.kind_from_ty(t).map(|k| (name.clone(), k)))
          .collect::<Option<Vec<_>>>()?;
        kinds.sort_by(|a, b| a.0.cmp(&b.0));
        Some(Kind::Object(self.intern_shape(Shape {
          name: None,
          fields: kinds,
        })))
      }
      Ty::Array(Some(elems)) => {
        let mut kinds = elems.iter().map(|t| self.kind_from_ty(t));
        let first = match kinds.next() {
          None => return Some(Kind::Array(self.intern_array(None))),
          Some(k) => k?,
        };
        for k in kinds {
          if k? != first {
            return None;
          }
        }
        Some(Kind::Array(self.intern_array(Some(first))))
      }
      // A struct instance: its declared fields, sorted like an object literal's.
      Ty::Instance(name) => {
        let declared = self
          .tycheck
          .struct_fields
          .get(name)
          .cloned()
          .unwrap_or_default();
        let mut fields = declared
          .iter()
          .map(|(n, t)| self.kind_from_ty(t).map(|k| (n.clone(), k)))
          .collect::<Option<Vec<_>>>()?;
        fields.sort_by(|a, b| a.0.cmp(&b.0));
        Some(Kind::Object(self.intern_shape(Shape {
          name: Some(name.clone()),
          fields,
        })))
      }
      _ => None,
    }
  }

  pub(crate) fn kind_type<'ctx>(&self, kind: Kind, context: &'ctx Context) -> BasicTypeEnum<'ctx> {
    match kind {
      Kind::Number => context.f64_type().into(),
      Kind::Bool => context.bool_type().into(),
      Kind::Str => context.ptr_type(AddressSpace::default()).into(),
      Kind::Object(id) => {
        let fields: Vec<BasicTypeEnum> = self
          .shape(id)
          .fields
          .iter()
          .map(|(_, k)| self.kind_type(*k, context))
          .collect();
        context.struct_type(&fields, false).into()
      }
      Kind::Array(_) => array::array_type(context).into(),
      Kind::Func(id) => {
        let fields: Vec<BasicTypeEnum> = self
          .func_shape(id)
          .captures
          .iter()
          .map(|(_, k)| self.kind_type(*k, context))
          .collect();
        context.struct_type(&fields, false).into()
      }
    }
  }

  /// The LLVM function for user function `name` called with arguments of `arg_kinds`,
  /// compiling it on first use. `ret_ty` is the call's type from the type checker, which
  /// decides the LLVM return type (`Void` and unknown types return a number).
  #[allow(clippy::too_many_arguments)]
  pub(crate) fn user_function<'ctx>(
    &self,
    name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    ret_ty: &Ty,
    context: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    global_ptrs: &HashMap<String, (PointerValue<'ctx>, Kind)>,
    global_string_ptrs: &HashMap<String, PointerValue<'ctx>>,
    functions: &HashMap<String, FunctionValue<'ctx>>,
  ) -> Result<(FunctionValue<'ctx>, Kind), String> {
    if arg_kinds.len() != def.params.len() {
      return Err(format!(
        "LLVM backend: `{}` takes {} arguments but got {}",
        name,
        def.params.len(),
        arg_kinds.len()
      ));
    }
    let mut base = format!("f_{}", name.replace('-', "_"));
    // Trait impl methods aren't top-level definitions and can share a name with one (or
    // with each other), so tell them apart by where they are defined.
    let is_top_level = matches!(
      self.tycheck.ty_db.definition_expr(name),
      Some(TypedExpr::FunctionDef(top)) if std::ptr::eq(top, def)
    );
    if !is_top_level {
      base = format!("{}_impl{}", base, u32::from(def.body.into_raw()));
    }
    // A closure's version also depends on what it captured; its captures arrive as one
    // struct, the first LLVM parameter.
    let captures = closure
      .map(|id| self.func_shape(id).captures)
      .filter(|c| !c.is_empty());
    let closure = closure.filter(|_| captures.is_some());
    if let Some(id) = closure {
      base = format!("{}__k{}", base, id);
    }
    let llvm_name = if arg_kinds.iter().all(|k| *k == Kind::Number) {
      base
    } else {
      format!(
        "{}__{}",
        base,
        arg_kinds.iter().map(|k| k.code()).collect::<String>()
      )
    };
    // Already compiled, or being compiled further up (a recursive call).
    if let Some(f) = module.get_function(&llvm_name) {
      let kind = self
        .ret_kinds
        .borrow()
        .get(&llvm_name)
        .copied()
        .unwrap_or(Kind::Number);
      return Ok((f, kind));
    }

    let ret_kind = match ret_ty {
      other => match self.kind_from_ty(other) {
        Some(kind) => kind,
        // The type checker couldn't pin the result down (e.g. an object whose fields
        // depend on a parameter, or a `print` body): compile the body once in a throwaway
        // function to see what it produces. A recursive call while doing so falls back to
        // a number.
        None if self.probing.borrow().contains(&llvm_name) => Kind::Number,
        None => {
          self.probing.borrow_mut().push(llvm_name.clone());
          let globals_before: Vec<String> = module
            .get_globals()
            .map(|g| g.get_name().to_string_lossy().into_owned())
            .collect();
          let probe = module.add_function(
            &format!("{}.probe", llvm_name),
            context.void_type().fn_type(
              &self.version_param_types(closure, arg_kinds, context),
              false,
            ),
            None,
          );
          let probed = self.compile_body_into(
            probe,
            def,
            closure,
            arg_kinds,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
            functions,
          );
          self.probing.borrow_mut().pop();
          // SAFETY: nothing refers to the probe; it was only built to learn the body's kind.
          unsafe { probe.delete() };
          // Drop constants (string literals, printf formats) only the probe used, so the
          // real compile doesn't leave unused copies behind.
          let mut global = module.get_first_global();
          while let Some(g) = global {
            global = g.get_next_global();
            if !globals_before.contains(&g.get_name().to_string_lossy().into_owned())
              && g.as_pointer_value().get_first_use().is_none()
            {
              // SAFETY: the global has no uses left.
              unsafe { g.delete() };
            }
          }
          Kind::of(&probed?.0)?
        }
      },
    };
    let ret_llvm = self.kind_type(ret_kind, context);
    let param_tys = self.version_param_types(closure, arg_kinds, context);
    let func = module.add_function(&llvm_name, ret_llvm.fn_type(&param_tys, false), None);
    self
      .ret_kinds
      .borrow_mut()
      .insert(llvm_name.clone(), ret_kind);

    let (val, body_end) = self.compile_body_into(
      func,
      def,
      closure,
      arg_kinds,
      context,
      module,
      builder,
      global_ptrs,
      global_string_ptrs,
      functions,
    )?;
    match val.as_basic() {
      Some(bv)
        if Kind::of(&val)
          .ok()
          .and_then(|k| self.join_kinds(ret_kind, k))
          .is_some() =>
      {
        // A function declared to return `[]` may return an array with elements.
        let ret_kind = self
          .join_kinds(ret_kind, Kind::of(&val)?)
          .expect("kinds joined");
        self
          .ret_kinds
          .borrow_mut()
          .insert(llvm_name.clone(), ret_kind);
        // `compile_body_into` restored the caller's position; return from where the body
        // ended.
        let saved_block = builder.get_insert_block();
        builder.position_at_end(body_end);
        builder.build_return(Some(&bv)).map_err(|e| e.to_string())?;
        if let Some(bb) = saved_block {
          builder.position_at_end(bb);
        }
        Ok((func, ret_kind))
      }
      Some(_) => Err(format!(
        "LLVM backend: body of `{}` does not produce its declared return type",
        name
      )),
      None => Err("LLVM backend: function body produced an array value".to_string()),
    }
  }

  /// Call function value `value` with `args`: a direct call to the version of its function
  /// for what it captured and the argument kinds.
  #[allow(clippy::too_many_arguments)]
  fn call_function_value<'ctx>(
    &self,
    value: CompiledVal<'ctx>,
    args: Vec<CompiledVal<'ctx>>,
    ret_ty: &Ty,
    context: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    global_ptrs: &HashMap<String, (PointerValue<'ctx>, Kind)>,
    global_string_ptrs: &HashMap<String, PointerValue<'ctx>>,
    functions: &HashMap<String, FunctionValue<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let (env, shape_id) = match value {
      CompiledVal::Func { env, shape } => (env, shape),
      other => {
        return Err(format!(
          "LLVM backend: can't call {:?}; it is not a function",
          Kind::of(&other)
        ))
      }
    };
    let shape = self.func_shape(shape_id);
    let fn_def = match self.tycheck.ty_db.expr(&shape.def) {
      TypedExpr::FunctionDef(fd) => fd,
      _ => return Err("LLVM backend: function value without a definition".to_string()),
    };
    let kinds = args.iter().map(Kind::of).collect::<Result<Vec<_>, _>>()?;
    let name = shape.name.as_deref().unwrap_or("lambda");
    let (func, ret_kind) = self.user_function(
      name,
      fn_def,
      Some(shape_id),
      &kinds,
      ret_ty,
      context,
      module,
      builder,
      global_ptrs,
      global_string_ptrs,
      functions,
    )?;
    let mut call_args: Vec<BasicMetadataValueEnum> = Vec::with_capacity(args.len() + 1);
    if !shape.captures.is_empty() {
      call_args.push(env.into());
    }
    call_args.extend(
      args
        .iter()
        .map(|v| -> BasicMetadataValueEnum { v.as_basic().expect("scalar argument").into() }),
    );
    let call = builder
      .build_call(func, &call_args, "call")
      .map_err(|e| e.to_string())?;
    match call.try_as_basic_value() {
      ValueKind::Basic(bv) => CompiledVal::from_basic_kind(bv, ret_kind),
      _ => Err("call must return a value".to_string()),
    }
  }

  /// A function value for `shape`, packing `captured` (in the shape's order) into its struct.
  fn function_value<'ctx>(
    &self,
    shape: usize,
    captured: &[CompiledVal<'ctx>],
    context: &'ctx Context,
    builder: &Builder<'ctx>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let st = self
      .kind_type(Kind::Func(shape), context)
      .into_struct_type();
    let mut agg: AggregateValueEnum = st.get_undef().into();
    for (i, v) in captured.iter().enumerate() {
      agg = builder
        .build_insert_value(
          agg,
          v.as_basic().expect("captured scalar"),
          i as u32,
          "capture",
        )
        .map_err(|e| e.to_string())?;
    }
    Ok(CompiledVal::Func {
      env: agg.into_struct_value(),
      shape,
    })
  }

  /// LLVM parameter types of a function version: the closure's captures struct (if it
  /// captured anything) followed by the arguments.
  fn version_param_types<'ctx>(
    &self,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    context: &'ctx Context,
  ) -> Vec<BasicMetadataTypeEnum<'ctx>> {
    closure
      .map(|id| self.kind_type(Kind::Func(id), context))
      .into_iter()
      .chain(arg_kinds.iter().map(|k| self.kind_type(*k, context)))
      .map(|t| t.into())
      .collect()
  }

  /// Compile `def`'s body into `func`'s new entry block with its parameters bound by
  /// `arg_kinds`, returning the body's value and the block it ended in. Leaves the builder
  /// where it was.
  #[allow(clippy::too_many_arguments)]
  fn compile_body_into<'ctx>(
    &self,
    func: FunctionValue<'ctx>,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    context: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    global_ptrs: &HashMap<String, (PointerValue<'ctx>, Kind)>,
    global_string_ptrs: &HashMap<String, PointerValue<'ctx>>,
    functions: &HashMap<String, FunctionValue<'ctx>>,
  ) -> Result<(CompiledVal<'ctx>, BasicBlock<'ctx>), String> {
    let saved_block = builder.get_insert_block();
    let entry = context.append_basic_block(func, "entry");
    builder.position_at_end(entry);
    let mut fn_locals: HashMap<String, CompiledVal<'ctx>> = HashMap::new();
    // A closure's captures come first, as one struct; unpack them into locals.
    let first_arg = if let Some(id) = closure {
      let env = func
        .get_nth_param(0)
        .expect("captures parameter")
        .into_struct_value();
      for (i, (cap_name, cap_kind)) in self.func_shape(id).captures.iter().enumerate() {
        let v = builder
          .build_extract_value(env, i as u32, cap_name)
          .map_err(|e| e.to_string())?;
        fn_locals.insert(
          cap_name.clone(),
          CompiledVal::from_basic_kind(v, *cap_kind)?,
        );
      }
      1
    } else {
      0
    };
    for (i, (param_name, _)) in def.params.iter().enumerate() {
      let param = func
        .get_nth_param(first_arg + i as u32)
        .expect("declared parameter");
      fn_locals.insert(
        param_name.clone(),
        CompiledVal::from_basic_kind(param, arg_kinds[i])?,
      );
    }
    let body = self.compile_expr_with_locals(
      &def.body,
      context,
      module,
      builder,
      global_ptrs,
      global_string_ptrs,
      functions,
      &fn_locals,
      Some(func),
    );
    let end = builder.get_insert_block().expect("builder is positioned");
    if let Some(bb) = saved_block {
      builder.position_at_end(bb);
    }
    body.map(|v| (v, end))
  }

  #[allow(clippy::too_many_arguments)]
  #[allow(clippy::only_used_in_recursion)]
  pub(crate) fn compile_expr_with_locals<'ctx>(
    &self,
    expr: &TypedDatabaseIdx,
    context: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    global_ptrs: &HashMap<String, (PointerValue<'ctx>, Kind)>,
    global_string_ptrs: &HashMap<String, PointerValue<'ctx>>,
    functions: &HashMap<String, FunctionValue<'ctx>>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
    _current_fn: Option<FunctionValue<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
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
      TypedExpr::Binary { op, lhs, rhs, ty } => {
        // Replace with the compile-time value only when evaluating it does nothing else.
        if ty.has_value() && self.tycheck.is_pure(expr_idx) {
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
          let (on_true, on_false) = if is_and {
            (rhs_bb, merge_bb)
          } else {
            (merge_bb, rhs_bb)
          };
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
        let arith = |r: Result<
          inkwell::values::FloatValue<'ctx>,
          inkwell::builder::BuilderError,
        >| { r.map(CompiledVal::Float).map_err(|e| e.to_string()) };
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
        // Replace with the compile-time value only when evaluating it does nothing else.
        if ty.has_value() && self.tycheck.is_pure(expr_idx) {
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
              .build_float_compare(
                inkwell::FloatPredicate::OEQ,
                inner.into_float()?,
                zero,
                "not",
              )
              .map_err(|e| e.to_string())?;
            Ok(CompiledVal::Bool(cmp))
          }
        }
      }
      TypedExpr::Block { stmts, ty } => {
        // Replace with the compile-time value only when evaluating it does nothing else.
        if ty.has_value() && self.tycheck.is_pure(expr_idx) {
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
            TypedStmt::StructDef { .. }
            | TypedStmt::TraitDef { .. }
            | TypedStmt::ImplDef { .. } => {}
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
        // Replace with the compile-time value only when evaluating it does nothing else.
        if ty.has_value() && self.tycheck.is_pure(expr_idx) {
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
          functions,
          locals,
          _current_fn,
        )?;
        let else_end = builder.get_insert_block().expect("builder is positioned");
        builder
          .build_unconditional_branch(merge_bb)
          .map_err(|e| e.to_string())?;

        builder.position_at_end(merge_bb);
        // Compare kinds, not just LLVM types: two different functions (or object layouts)
        // can share an LLVM type, and a function value's kind is what says which code a
        // later call runs.
        let joined = match (Kind::of(&then_val), Kind::of(&else_val)) {
          (Ok(a), Ok(b)) => self.join_kinds(a, b),
          _ => None,
        };
        let same_kind = joined.is_some();
        let (then_bv, else_bv) = match (then_val.as_basic(), else_val.as_basic()) {
          (Some(t), Some(e)) if same_kind => (t, e),
          _ if matches!(then_val, CompiledVal::Func { .. }) => {
            return Err(
              "LLVM backend: both branches of a conditional must produce the same function; choosing between different functions at runtime isn't supported yet"
                .to_string(),
            )
          }
          _ => {
            return Err(
              "LLVM backend: conditional branches must both produce the same kind of value"
                .to_string(),
            )
          }
        };
        let phi = builder
          .build_phi(then_bv.get_type(), "iftmp")
          .map_err(|e| e.to_string())?;
        phi.add_incoming(&[(&then_bv, then_end), (&else_bv, else_end)]);
        CompiledVal::from_basic_kind(phi.as_basic_value(), joined.expect("kinds joined"))
      }
      TypedExpr::FunctionCall { def, args, ty, .. } => {
        // Replace with the compile-time value only when evaluating it does nothing else.
        if ty.has_value() && self.tycheck.is_pure(expr_idx) {
          if let Ty::Number(Some(v)) = ty {
            return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
          }
          if let Ty::String(Some(s)) = ty {
            return llvm_nul_terminated_string_literal(context, module, builder, s);
          }
        }
        if let Ty::Array(Some(elems)) = ty {
          if self.tycheck.is_pure(expr_idx)
            && elems.iter().all(|e| matches!(e, Ty::Number(Some(_))))
          {
            let f64_t = context.f64_type();
            let vals: Vec<BasicValueEnum> = elems
              .iter()
              .map(|e| {
                f64_t
                  .const_float(if let Ty::Number(Some(n)) = e { *n } else { 0.0 })
                  .into()
              })
              .collect();
            let value = array::build_array(context, module, builder, Some(f64_t.into()), &vals)?;
            let arr = self.intern_array(if vals.is_empty() {
              None
            } else {
              Some(Kind::Number)
            });
            return Ok(CompiledVal::Array { value, arr });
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
                let call_args: Vec<BasicMetadataValueEnum> = vec![fmt_ptr.into(), sp.into()];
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
              CompiledVal::Array { .. } | CompiledVal::Object { .. } | CompiledVal::Func { .. } => {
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
              functions,
              locals,
              _current_fn,
            )?;
            return match arr {
              CompiledVal::Array { value, .. } => {
                let (_, len) = array::array_parts(builder, value)?;
                let n = builder
                  .build_unsigned_int_to_float(len, context.f64_type(), "length")
                  .map_err(|e| e.to_string())?;
                Ok(CompiledVal::Float(n))
              }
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
              functions,
              locals,
              _current_fn,
            )?;
            let arg = self.compile_expr_with_locals(
              &args[0],
              context,
              module,
              builder,
              global_ptrs,
              global_string_ptrs,
              functions,
              locals,
              _current_fn,
            )?;
            return match arr {
              CompiledVal::Array { value, arr } => {
                // Pushing onto `[]` decides the element kind; otherwise it must match.
                let arg_kind = Kind::of(&arg)?;
                match self.array_elem(arr) {
                  Some(elem) if elem != arg_kind => {
                    return Err(
                      "LLVM backend: arrays must hold one kind of value (all numbers, all strings, ...)"
                        .to_string(),
                    )
                  }
                  _ => {}
                }
                let elem_ty = self.kind_type(arg_kind, context);
                let pushed = array::array_push(
                  context,
                  module,
                  builder,
                  value,
                  elem_ty,
                  arg.as_basic().expect("array element"),
                )?;
                Ok(CompiledVal::Array {
                  value: pushed,
                  arr: self.intern_array(Some(arg_kind)),
                })
              }
              _ => Err("LLVM backend: `.push` requires an array receiver".to_string()),
            };
          }
        }
        // Is the callee a function *value* (a parameter, a local holding a closure, a call
        // returning one, an object field, a lambda written in place)? Evaluate it first, as
        // JavaScript does. Named functions are called directly below instead.
        let callee_value = match self.tycheck.ty_db.expr(def) {
          TypedExpr::FunctionParameter { name, .. } => Some(
            *locals
              .get(name)
              .ok_or_else(|| format!("LLVM backend: parameter `{}` is not in scope", name))?,
          ),
          TypedExpr::VariableRef { var, .. }
            if locals.contains_key(var) || global_ptrs.contains_key(var) =>
          {
            Some(self.compile_expr_with_locals(
              def,
              context,
              module,
              builder,
              global_ptrs,
              global_string_ptrs,
              functions,
              locals,
              _current_fn,
            )?)
          }
          TypedExpr::FunctionDef(FunctionDef { name: None, .. })
          | TypedExpr::FunctionCall { .. }
          | TypedExpr::Block { .. }
          | TypedExpr::Conditional { .. }
          | TypedExpr::ObjectFieldAccess { .. } => Some(self.compile_expr_with_locals(
            def,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
            functions,
            locals,
            _current_fn,
          )?),
          _ => None,
        };
        let mut arg_vals = Vec::with_capacity(args.len());
        for a in args {
          arg_vals.push(self.compile_expr_with_locals(
            a,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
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
        if let Some(value) = callee_value {
          return self.call_function_value(
            value,
            arg_vals,
            ty,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
            functions,
          );
        }
        let (callee, ret_kind) = match external {
          Some(f) => (f, None),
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
              .map(Kind::of)
              .collect::<Result<Vec<_>, _>>()?;
            self
              .user_function(
                name,
                fn_def,
                None,
                &kinds,
                ty,
                context,
                module,
                builder,
                global_ptrs,
                global_string_ptrs,
                functions,
              )
              .map(|(f, k)| (f, Some(k)))?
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
        match ret_kind {
          Some(kind) => CompiledVal::from_basic_kind(result, kind),
          None => CompiledVal::from_basic(result),
        }
      }
      // `new Name { }`: structs have no fields yet, so an instance is an empty struct whose
      // layout carries the name (trait methods are resolved statically on it).
      // `new Name { field: value, ... }`: an object whose layout carries the struct's name
      // (so trait methods and function versions can tell structs apart), with the fields
      // sorted like any object's.
      TypedExpr::StructInstance { name, fields } => {
        let mut vals = Vec::with_capacity(fields.len());
        for (field_name, field_idx) in fields {
          let v = self.compile_expr_with_locals(
            field_idx,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
            functions,
            locals,
            _current_fn,
          )?;
          vals.push((field_name.clone(), v));
        }
        vals.sort_by(|a, b| a.0.cmp(&b.0));
        let kinds = vals
          .iter()
          .map(|(n, v)| {
            Kind::of(v).map(|k| (n.clone(), k)).map_err(|_| {
              format!(
                "LLVM backend: struct field `{}` can't hold {:?} values yet",
                n, v
              )
            })
          })
          .collect::<Result<Vec<_>, _>>()?;
        let shape = self.intern_shape(Shape {
          name: Some(name.clone()),
          fields: kinds,
        });
        let st = self
          .kind_type(Kind::Object(shape), context)
          .into_struct_type();
        let mut agg: AggregateValueEnum = st.get_undef().into();
        for (i, (field_name, v)) in vals.iter().enumerate() {
          agg = builder
            .build_insert_value(
              agg,
              v.as_basic().expect("field value"),
              i as u32,
              field_name,
            )
            .map_err(|e| e.to_string())?;
        }
        Ok(CompiledVal::Object {
          value: agg.into_struct_value(),
          shape,
        })
      }
      // Element `index` of an array (destructuring `let [a, b] = xs`), checked against the
      // runtime length: a short array aborts the program.
      TypedExpr::ArrayElement { array, index, .. } => {
        let (value, arr) = match self.compile_expr_with_locals(
          array,
          context,
          module,
          builder,
          global_ptrs,
          global_string_ptrs,
          functions,
          locals,
          _current_fn,
        )? {
          CompiledVal::Array { value, arr } => (value, arr),
          other => {
            return Err(format!(
              "LLVM backend: can't destructure {:?} as an array",
              Kind::of(&other)
            ))
          }
        };
        let elem_kind = self
          .array_elem(arr)
          .ok_or_else(|| "LLVM backend: can't destructure an empty array".to_string())?;
        let elem_ty = self.kind_type(elem_kind, context);
        let (data, len) = array::array_parts(builder, value)?;
        let i64_t = context.i64_type();
        let idx = i64_t.const_int(*index as u64, false);
        let in_bounds = builder
          .build_int_compare(inkwell::IntPredicate::ULT, idx, len, "in_bounds")
          .map_err(|e| e.to_string())?;
        let func = builder
          .get_insert_block()
          .and_then(|bb| bb.get_parent())
          .ok_or_else(|| "LLVM backend: array element outside of a function".to_string())?;
        let ok_bb = context.append_basic_block(func, "elem_ok");
        let short_bb = context.append_basic_block(func, "elem_short");
        builder
          .build_conditional_branch(in_bounds, ok_bb, short_bb)
          .map_err(|e| e.to_string())?;
        builder.position_at_end(short_bb);
        let abort = module.get_function("abort").unwrap_or_else(|| {
          let f = module.add_function("abort", context.void_type().fn_type(&[], false), None);
          f.set_linkage(inkwell::module::Linkage::External);
          f
        });
        builder
          .build_call(abort, &[], "")
          .map_err(|e| e.to_string())?;
        builder.build_unreachable().map_err(|e| e.to_string())?;
        builder.position_at_end(ok_bb);
        let elem = array::load_element(builder, elem_ty, data, idx)?;
        CompiledVal::from_basic_kind(elem, elem_kind)
      }
      TypedExpr::StructConstructor { name } => Err(format!(
        "LLVM backend: `{}` is a struct type, not a value; construct it with `new {} {{ }}`",
        name, name
      )),
      // A lambda: capture the locals its body refers to (other than its own parameters).
      TypedExpr::FunctionDef(fd) => {
        let mut names = std::collections::HashSet::new();
        self.referenced_names(&fd.body, &mut names);
        let mut captured: Vec<(String, CompiledVal<'ctx>)> = names
          .into_iter()
          .filter(|n| !fd.params.contains_key(n))
          .filter_map(|n| locals.get(&n).map(|v| (n, *v)))
          .collect();
        captured.sort_by(|a, b| a.0.cmp(&b.0));
        let captures = captured
          .iter()
          .map(|(n, v)| {
            Kind::of(v)
              .map(|k| (n.clone(), k))
              .map_err(|_| format!("LLVM backend: closures can't capture `{}` ({:?}) yet", n, v))
          })
          .collect::<Result<Vec<_>, _>>()?;
        let shape = self.intern_func(FuncShape {
          def: *expr_idx,
          name: fd.name.clone(),
          captures,
        })?;
        let values: Vec<CompiledVal<'ctx>> = captured.into_iter().map(|(_, v)| v).collect();
        self.function_value(shape, &values, context, builder)
      }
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
      TypedExpr::Array {
        vals: Some(idxs), ..
      } => {
        let mut elems = Vec::with_capacity(idxs.len());
        for idx in idxs {
          let v = self.compile_expr_with_locals(
            idx,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
            functions,
            locals,
            _current_fn,
          )?;
          elems.push(v);
        }
        let arr = self.array_kind_of(&elems)?;
        let elem_ty = self.array_elem(arr).map(|k| self.kind_type(k, context));
        let vals: Vec<BasicValueEnum> = elems
          .iter()
          .map(|v| v.as_basic().expect("array element"))
          .collect();
        let value = array::build_array(context, module, builder, elem_ty, &vals)?;
        Ok(CompiledVal::Array { value, arr })
      }
      TypedExpr::Array { vals: None, .. } => {
        Err("LLVM backend: incomplete array literal".to_string())
      }
      TypedExpr::Object { fields, .. } => {
        let mut vals = Vec::with_capacity(fields.len());
        for (field_name, field_idx) in fields {
          let v = self.compile_expr_with_locals(
            field_idx,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
            functions,
            locals,
            _current_fn,
          )?;
          vals.push((field_name.clone(), v));
        }
        // Same field order as the shape, so equal layouts get equal LLVM types.
        vals.sort_by(|a, b| a.0.cmp(&b.0));
        let kinds = vals
          .iter()
          .map(|(n, v)| {
            Kind::of(v).map(|k| (n.clone(), k)).map_err(|_| {
              format!(
                "LLVM backend: object field `{}` can't hold {:?} values yet",
                n, v
              )
            })
          })
          .collect::<Result<Vec<_>, _>>()?;
        let shape = self.intern_shape(Shape {
          name: None,
          fields: kinds,
        });
        let st = self
          .kind_type(Kind::Object(shape), context)
          .into_struct_type();
        let mut agg: AggregateValueEnum = st.get_undef().into();
        for (i, (field_name, v)) in vals.iter().enumerate() {
          agg = builder
            .build_insert_value(
              agg,
              v.as_basic().expect("scalar field"),
              i as u32,
              field_name,
            )
            .map_err(|e| e.to_string())?;
        }
        Ok(CompiledVal::Object {
          value: agg.into_struct_value(),
          shape,
        })
      }
      TypedExpr::ObjectFieldAccess { object, field, .. } => {
        let obj = self.compile_expr_with_locals(
          object,
          context,
          module,
          builder,
          global_ptrs,
          global_string_ptrs,
          functions,
          locals,
          _current_fn,
        )?;
        let (value, shape) = match obj {
          CompiledVal::Object { value, shape } => (value, self.shape(shape)),
          other => {
            return Err(format!(
              "LLVM backend: can't read field `{}` of {:?}",
              field, other
            ))
          }
        };
        let (index, kind) = shape
          .fields
          .iter()
          .enumerate()
          .find(|(_, (name, _))| name == field)
          .map(|(i, (_, k))| (i, *k))
          .ok_or_else(|| format!("LLVM backend: object has no field `{}`", field))?;
        let v = builder
          .build_extract_value(value, index as u32, field)
          .map_err(|e| e.to_string())?;
        CompiledVal::from_basic_kind(v, kind)
      }
      // `receiver.method(args)` where the checker didn't know the receiver's type (a
      // parameter, say). In this version of the function the receiver's layout is known,
      // so this is: read the field, then call the function value in it.
      TypedExpr::DynamicMethodCall {
        receiver,
        method,
        args,
        ty,
      } => {
        let recv = self.compile_expr_with_locals(
          receiver,
          context,
          module,
          builder,
          global_ptrs,
          global_string_ptrs,
          functions,
          locals,
          _current_fn,
        )?;
        let (value, shape) = match recv {
          CompiledVal::Object { value, shape } => (value, self.shape(shape)),
          other => {
            return Err(format!(
              "LLVM backend: can't call method `{}` on {:?}",
              method,
              Kind::of(&other)
            ))
          }
        };
        let (index, kind) = shape
          .fields
          .iter()
          .enumerate()
          .find(|(_, (name, _))| name == method)
          .map(|(i, (_, k))| (i, *k))
          .ok_or_else(|| format!("LLVM backend: object has no method `{}`", method))?;
        let field = builder
          .build_extract_value(value, index as u32, method)
          .map_err(|e| e.to_string())?;
        let callee = CompiledVal::from_basic_kind(field, kind)?;
        let mut arg_vals = Vec::with_capacity(args.len());
        for a in args {
          arg_vals.push(self.compile_expr_with_locals(
            a,
            context,
            module,
            builder,
            global_ptrs,
            global_string_ptrs,
            functions,
            locals,
            _current_fn,
          )?);
        }
        self.call_function_value(
          callee,
          arg_vals,
          ty,
          context,
          module,
          builder,
          global_ptrs,
          global_string_ptrs,
          functions,
        )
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
        let (array_value, arr) = match self.compile_expr_with_locals(
          iterable,
          context,
          module,
          builder,
          global_ptrs,
          global_string_ptrs,
          functions,
          locals,
          _current_fn,
        )? {
          CompiledVal::Array { value, arr } => (value, arr),
          other => {
            return Err(format!(
              "LLVM backend: `for` needs an array to loop over, but got {:?}",
              Kind::of(&other)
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
            functions,
            locals,
            _current_fn,
          )?,
          // Without `|init|`, the loop's value starts as a zero value of its kind (the
          // result of a loop that never runs).
          None => match ty {
            Ty::String(_) => llvm_nul_terminated_string_literal(context, module, builder, "")?,
            Ty::Void => CompiledVal::Float(context.f64_type().const_zero()),
            other => match self.kind_from_ty(other) {
              Some(kind) => {
                CompiledVal::from_basic_kind(self.kind_type(kind, context).const_zero(), kind)?
              }
              None => {
                return Err(format!(
                  "LLVM backend: `for` loops producing `{}` are not supported",
                  other
                ))
              }
            },
          },
        };
        // An empty array whose element kind isn't known never runs the body.
        let elem_kind = match self.array_elem(arr) {
          Some(k) => k,
          None => return Ok(init),
        };
        let elem_ty = self.kind_type(elem_kind, context);
        let (data_ptr, len) = array::array_parts(builder, array_value)?;
        let result_kind = Kind::of(&init)?;
        let mut final_kind = result_kind;
        let result_ty = self.kind_type(result_kind, context);
        let i64_t = context.i64_type();
        let f64_t = context.f64_type();
        let result_slot = builder
          .build_alloca(result_ty, "for_result")
          .map_err(|e| e.to_string())?;
        builder
          .build_store(result_slot, init.as_basic().expect("scalar"))
          .map_err(|e| e.to_string())?;
        let idx_slot = builder
          .build_alloca(i64_t, "for_idx")
          .map_err(|e| e.to_string())?;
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
        builder
          .build_unconditional_branch(cond_bb)
          .map_err(|e| e.to_string())?;

        builder.position_at_end(cond_bb);
        let idx = builder
          .build_load(i64_t, idx_slot, "i")
          .map_err(|e| e.to_string())?
          .into_int_value();
        let more = builder
          .build_int_compare(inkwell::IntPredicate::ULT, idx, len, "more")
          .map_err(|e| e.to_string())?;
        builder
          .build_conditional_branch(more, body_bb, end_bb)
          .map_err(|e| e.to_string())?;

        builder.position_at_end(body_bb);
        let elem = array::load_element(builder, elem_ty, data_ptr, idx)?;
        let mut scope = locals.clone();
        scope.insert(
          binding.clone(),
          CompiledVal::from_basic_kind(elem, elem_kind)?,
        );
        if let Some(acc_name) = fold_acc {
          let acc = builder
            .build_load(result_ty, result_slot, acc_name)
            .map_err(|e| e.to_string())?;
          scope.insert(
            acc_name.clone(),
            CompiledVal::from_basic_kind(acc, result_kind)?,
          );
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
          functions,
          &scope,
          _current_fn,
        )?;
        match value.as_basic() {
          Some(bv)
            if Kind::of(&value)
              .ok()
              .and_then(|k| self.join_kinds(result_kind, k))
              .is_some() =>
          {
            // `|[]| |acc, i| acc.push(x)`: the loop's value takes the kind the body builds.
            final_kind = self
              .join_kinds(result_kind, Kind::of(&value)?)
              .expect("kinds joined");
            builder
              .build_store(result_slot, bv)
              .map_err(|e| e.to_string())?;
          }
          _ => {
            return Err(
              "LLVM backend: `for` body must produce the same kind of value as its initializer"
                .to_string(),
            )
          }
        }
        builder
          .build_unconditional_branch(step_bb)
          .map_err(|e| e.to_string())?;

        builder.position_at_end(step_bb);
        let next = builder
          .build_int_add(idx, i64_t.const_int(1, false), "next")
          .map_err(|e| e.to_string())?;
        builder
          .build_store(idx_slot, next)
          .map_err(|e| e.to_string())?;
        builder
          .build_unconditional_branch(cond_bb)
          .map_err(|e| e.to_string())?;

        builder.position_at_end(end_bb);
        let result = builder
          .build_load(result_ty, result_slot, "for_value")
          .map_err(|e| e.to_string())?;
        CompiledVal::from_basic_kind(result, final_kind)
      }
      TypedExpr::Unresolved => Err("LLVM backend: unresolved expression".to_string()),
      TypedExpr::Error => Err("LLVM backend: typed expression error".to_string()),
    }
  }
}
