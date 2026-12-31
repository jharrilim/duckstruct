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
    .with_large_pages(false)
    .with_kept_memory(false)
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
  ext.insert("file/read".to_string(), 1);
  ext.insert("file/__write".to_string(), 2);
  LlvmGenerator::new(&tycheck)
    .with_external_functions(ext)
    .generate_llvm()
    .expect("llvm generation")
}

#[test]
fn llvm_ir_contains_main_and_user_function() {
  let ir = llvm_for("f forty_two() { 40 + 2 }\nforty_two()");
  assert!(ir.contains("define i32 @main()"), "ir:\n{}", ir);
  assert!(ir.contains("define i32 @f_forty_two()"), "ir:\n{}", ir);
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
fn llvm_object_files_are_optimized() {
  // `show(21)` stays a call (printing isn't pure, so the type checker leaves it). LLVM's
  // O2 pipeline inlines it into `main` and folds `21 * 2`; the IR written next to the
  // object file is the optimized IR the object was compiled from.
  let dir = tempfile::tempdir().expect("temp dir");
  let (ir_path, obj_path) = (dir.path().join("prog.ll"), dir.path().join("prog.o"));
  let source = "f show(n) { print(n * 2) }\nshow(21)";
  let unoptimized = with_prelude_generator(source, |g| {
    g.compile_to_files(&ir_path, &obj_path).expect("compile");
    g.generate_llvm().expect("llvm generation")
  });
  let main_of = |ir: &str| {
    // Optimizing adds attributes: `define noundef i32 @main() local_unnamed_addr ...`.
    let at = ir.find("@main()").expect("main is defined");
    let start = ir[..at].rfind("define").expect("main is defined");
    let end = ir[start..].find("\n}").expect("main ends") + start;
    ir[start..end].to_string()
  };
  assert!(
    main_of(&unoptimized).contains("@f_show"),
    "before optimizing, main calls show:\n{}",
    unoptimized
  );
  let optimized = std::fs::read_to_string(&ir_path).expect("read IR");
  let main = main_of(&optimized);
  assert!(
    !main.contains("@f_show"),
    "show is inlined into main:\n{}",
    main
  );
  assert!(main.contains("i64 42"), "21 * 2 is folded:\n{}", main);
  assert_eq!(run_program(source), "42\n");
}

#[test]
fn llvm_drops_functions_nothing_calls() {
  let dir = tempfile::tempdir().expect("temp dir");
  let (ir_path, obj_path) = (dir.path().join("prog.ll"), dir.path().join("prog.o"));
  let source = "f used(n: number) = n + 1\nf unused(n: number) = print(n)\nprint(used(1))";
  let before = with_prelude_generator(source, |g| {
    g.compile_to_files(&ir_path, &obj_path).expect("compile");
    g.generate_llvm().expect("llvm generation")
  });
  assert!(before.contains("@f_unused"), "lowered:\n{}", before);
  let ir = std::fs::read_to_string(&ir_path).expect("read IR");
  assert!(!ir.contains("@f_unused"), "dropped:\n{}", ir);
  assert!(ir.contains("@main()"), "ir:\n{}", ir);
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
  assert!(ir.contains("define ptr @f_file_read"), "ir:\n{}", ir);
  assert!(ir.contains("define double @f_file___write"), "ir:\n{}", ir);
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
  let ext: std::collections::HashMap<String, usize> = external_functions_for_backend(Backend::Llvm)
    .into_iter()
    .collect();
  let ir = LlvmGenerator::new(&tycheck)
    .with_external_functions(ext)
    .with_large_pages(false)
    .with_kept_memory(false)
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
  let ext: std::collections::HashMap<String, usize> = external_functions_for_backend(Backend::Llvm)
    .into_iter()
    .collect();
  f(LlvmGenerator::new(&tycheck).with_external_functions(ext))
}

fn llvm_ir_with_prelude(source: &str) -> String {
  with_prelude_generator(source, |g| {
    let g = g.with_large_pages(false).with_kept_memory(false);
    g.generate_llvm().expect("llvm generation")
  })
}

/// Compile `source` to an object file, link it with the system C compiler and run it,
/// returning what it printed. Also checks it freed everything it allocated (globals are
/// released before the check).
fn run_program(source: &str) -> String {
  let (stdout, counts) = run_program_with_memory_report(source);
  assert!(
    counts.starts_with("live=0 "),
    "memory still in use at exit ({}) for:\n{}",
    counts,
    source
  );
  stdout
}

/// Like `run_program`, with the memory report on: also returns the report's counts
/// (`live=... allocations=... bytes=...`).
fn run_program_with_memory_report(source: &str) -> (String, String) {
  let (stdout, stderr) = run_program_reporting(source, true, super::cpu::RUNTIME_C);
  let counts = stderr
    .lines()
    .find_map(|l| l.strip_prefix("ds-memory: "))
    .unwrap_or_else(|| panic!("no memory report on stderr:\n{}", stderr))
    .to_string();
  (stdout, counts)
}

/// `cpu` is the C that says which processor it's on.
fn run_program_reporting(source: &str, memory_report: bool, cpu: &str) -> (String, String) {
  let dir = tempfile::tempdir().expect("temp dir");
  let obj = dir.path().join("prog.o");
  let exe = dir.path().join("prog");
  // Under AddressSanitizer where it's available (the Docker test image has clang-22), so
  // reading freed memory or freeing twice fails the test with a report.
  let sanitize = sanitizer_linker().is_some();
  let mut needs = None;
  with_prelude_generator(source, |g| {
    needs = Some(
      g.with_memory_report(memory_report)
        .with_address_sanitizer(sanitize)
        .compile_to_files(&dir.path().join("prog.ll"), &obj)
        .unwrap_or_else(|e| panic!("emit object: {}", e)),
    )
  });
  let mut link = match sanitizer_linker() {
    Some(clang) => {
      let mut c = std::process::Command::new(clang);
      c.arg("-fsanitize=address");
      c
    }
    None => std::process::Command::new("cc"),
  };
  let runtimes = needs.map(|n| {
    [
      (n.maps, "map.c", super::maps::RUNTIME_C),
      (n.sort, "sort.c", super::sort::RUNTIME_C),
      (n.tensor, "tensor.c", super::tensor::RUNTIME_C),
      (n.backtrace, "backtrace.c", super::backtrace::RUNTIME_C),
      (n.ffi, "ffi.c", super::ffi::RUNTIME_C),
      (n.cpu, "cpu.c", cpu),
      (n.numbers, "number.c", crate::stdlib::NUMBER_C),
    ]
  });
  for (_, name, source) in runtimes.into_iter().flatten().filter(|(used, ..)| *used) {
    let runtime = dir.path().join(name);
    std::fs::write(&runtime, source).expect("write the runtime");
    link.arg(&runtime);
  }
  let link = link
    .arg(&obj)
    .arg("-o")
    .arg(&exe)
    .output()
    .expect("run the linker");
  assert!(
    link.status.success(),
    "link failed: {}",
    String::from_utf8_lossy(&link.stderr)
  );
  // Leaks are counted by the memory report instead (objects don't free what they hold
  // yet), so LeakSanitizer stays off.
  let run = std::process::Command::new(&exe)
    .env("ASAN_OPTIONS", "detect_leaks=0")
    .output()
    .expect("run program");
  assert!(
    run.status.success(),
    "program failed: {:?}\nstderr:\n{}",
    run.status,
    String::from_utf8_lossy(&run.stderr)
  );
  (
    String::from_utf8(run.stdout).expect("utf-8 output"),
    String::from_utf8(run.stderr).expect("utf-8 output"),
  )
}

/// A compiler that links AddressSanitizer programs, if one is installed.
fn sanitizer_linker() -> Option<&'static str> {
  static LINKER: std::sync::OnceLock<Option<&'static str>> = std::sync::OnceLock::new();
  *LINKER.get_or_init(|| {
    std::process::Command::new("clang-22")
      .arg("--version")
      .output()
      .ok()
      .filter(|o| o.status.success())
      .map(|_| "clang-22")
  })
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
  // `n` is an `i32`; what a recursive call gives isn't known while it's worked out, so
  // the result is any number (an f64).
  assert!(ir.contains("define double @f_fact__i32(i32"), "ir:\n{}", ir);
  assert!(ir.contains("call double @f_fact__i32("), "ir:\n{}", ir);
}

#[test]
fn llvm_ir_boolean_function_returns_i1() {
  // Called through `show` so `is_big` runs at runtime instead of folding to a constant.
  let ir = llvm_ir_with_prelude("f is_big(n) { n > 2 }\nf show(n) { print(is_big(n)) }\nshow(3)");
  assert!(ir.contains("define i1 @f_is_big__i32(i32"), "ir:\n{}", ir);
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
  assert!(ir.contains("define double @f_show__i32(i32"), "ir:\n{}", ir);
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
  // An array of the body's values, a fold with `|init| |acc, i|`, and a `where` filter.
  // Each is called through `show(n)` so the loop runs at runtime instead of folding to a
  // constant.
  let mapped = "f show(n) { for y in (for x in [1, 2, 3] x * n) print(y) }\nshow(10)";
  assert_eq!(run_program(mapped), "10\n20\n30\n");
  let until = "f show(n) { let ys = for x in [1, 2, 30, 4] { if x > n { break } else { \"x\" + x } }; print(ys.length()); for y in ys print(y) }\nshow(10)";
  assert_eq!(run_program(until), "2\nx1\nx2\n");
  // A loop whose value nothing uses builds no array, though its body makes strings.
  let unused = "f show(n) { for x in [1, 2] \"x\" + n; print(\"done\") }\nshow(1)";
  assert_eq!(run_program(unused), "done\n");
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
  let source =
    "f show(n) { let p = { x: n, y: n * 2, name: \"pt\" }; print(p.y); print(p.name) }\nshow(3)";
  assert_eq!(run_program(source), "6\npt\n");
}

#[test]
fn llvm_run_duck_typed_object_parameter() {
  // `area` gets one version per object layout; field order in the literal doesn't matter.
  let source = "f area(s) { s.w * s.h }\n\
                f show(n) { print(area({ w: n, h: 2 })); print(area({ h: 3, label: \"x\", w: n })) }\n\
                show(5)";
  assert_eq!(run_program(source), "10\n15\n");
}

#[test]
fn llvm_run_function_returning_object() {
  let source = "f make(n) { let p = { x: n, y: n + 1 }; p }\n\
                f show(n) { let p = make(n); print(p.x + p.y) }\n\
                show(4)";
  assert_eq!(run_program(source), "9\n");
}

#[test]
fn llvm_run_nested_objects_and_globals() {
  let source = "let origin = { x: 1, y: 2 }\n\
                f show(n) { let line = { from: origin, to: { x: n, y: n } }; print(line.to.x - line.from.x) }\n\
                show(10)";
  assert_eq!(run_program(source), "9\n");
}

#[test]
fn llvm_run_struct_instance_with_trait_method() {
  let source = "trait Speak {\n  f speak(x);\n}\n\
                struct Dog { }\n\
                impl Speak for Dog {\n  f speak(x) { print(\"woof\") }\n}\n\
                f show(n) { let d = Dog { }; d.speak() }\n\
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
  // The sum is known, so what is printed is the text `7`.
  assert!(ir.contains("c\"7\\00\""), "ir:\n{}", ir);
}

#[test]
fn llvm_run_prints_numbers_like_javascript() {
  let source = "f show(n) {\n\
                print(n * 120); print(n / 3); print(n / 10 + n / 5); print(0 - n * 5 / 2)\n\
                print(n / 0); print(0 - n / 0); print((n - n) / (n - n)); print(0 * (0 - n))\n\
                print(n * 1000000000000000000000.0); print(n * 100000000000000000000.0)\n\
                }\nshow(1.0)";
  assert_eq!(
    run_program(source),
    "120\n0.3333333333333333\n0.30000000000000004\n-2.5\n\
     Infinity\n-Infinity\nNaN\n-0\n\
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
  let source =
    "f apply(g, x) { g(x) }\nf double(x) { x * 2 }\nf show(k) { print(apply(double, k)) }\nshow(5)";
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
    "f show(k) { let o = { scale: f(x) = x * k, label: \"x\" }; print(o.scale(3)) }\nshow(2)";
  assert_eq!(run_program(source), "6\n");
}

/// A value that may be one of several functions, chosen at runtime, is a union: calling it
/// switches on which one it holds.
#[test]
fn llvm_run_functions_chosen_at_runtime() {
  let programs = [
    (
      "f inc(x) { x + 1 }\nf dec(x) { x - 1 }\nf show(c) { let g = if c { inc } else { dec }; print(g(1)) }\nshow(true)\nshow(false)",
      "2\n0\n",
    ),
    // Closures with different captures, one holding a string.
    (
      "f show(c, s) { let t = s + \"#\"; let g = if c { f(x) = s + \"?\" } else { f(x) = t + \"!\" }; print(g(1)) }\nshow(true, \"hi\" + \"\")\nshow(false, \"hi\" + \"\")",
      "hi?\nhi#!\n",
    ),
    // Stored in an object and passed to a function.
    (
      "f inc(x) { x + 1 }\nf dec(x) { x - 1 }\nf apply(o, n) { o.op(n) }\nf show(c) { print(apply({ op: if c { inc } else { dec } }, 10)) }\nshow(true)\nshow(false)",
      "11\n9\n",
    ),
    // Returned from a function.
    (
      "f inc(x) { x + 1 }\nf dec(x) { x - 1 }\nf pick(c) { if c { inc } else { dec } }\nf show(c) { let g = pick(c); print(g(5)) }\nshow(true)\nshow(false)",
      "6\n4\n",
    ),
    // Three choices: a union of two widened to a union of three.
    (
      "f inc(x) { x + 1 }\nf dec(x) { x - 1 }\nf sq(x) { x * x }\nf show(n) { let g = if n < 1 { inc } else { if n < 2 { dec } else { sq } }; print(g(3)) }\nshow(0)\nshow(1)\nshow(2)",
      "4\n2\n9\n",
    ),
  ];
  for (source, expected) in programs {
    assert_eq!(run_program(source), expected, "output of:\n{}", source);
  }
}

#[test]
fn llvm_run_duck_typed_method_calls() {
  // `speak` gets a version per object layout; each calls its own `sound` method, and a
  // method can capture variables from where the object was built.
  let source = "f speak(a, times) { a.sound(times) }\n\
                f show(n) {\n\
                print(speak({ sound: f(t) = t * 2 }, n));\n\
                print(speak({ legs: 4, sound: f(t) = t + n }, n))\n\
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
                print(for p in [{ w: 1 }, { w: n }] |0| |acc, i| acc + p.w)\n\
                }\nshow(5)";
  assert_eq!(run_program(source), "a!\nb!\n6\n");
}

#[test]
fn llvm_run_arrays_in_objects_closures_and_globals() {
  let source = "let base = [1, 2, 3]\n\
                f show(n) {\n\
                let o = { xs: base.push(n) };\n\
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

/// Arrays may mix kinds of value: the elements are a union, and operations on them switch
/// on which kind each one is.
#[test]
fn llvm_run_mixed_arrays() {
  let programs = [
    // Printed and compared; different kinds are never equal.
    (
      "f show(n) { for x in [n, \"a\", true] print(x); for x in [n, \"a\"] print(x != \"a\") }\nshow(2)",
      "2\na\ntrue\ntrue\nfalse\n",
    ),
    // `x + x` is a number or a string, depending on the element.
    (
      "f show(n) { for x in [n, \"ab\"] print(x + x) }\nshow(3)",
      "6\nabab\n",
    ),
    // Pushing values of its kinds, and destructuring.
    (
      "f show(n) { let xs = [n, \"a\"].push(n * 2).push(\"b\"); print(xs.length()); let [a, b, c, d] = xs; print(b); print(c); print(d) }\nshow(5)",
      "4\na\n10\nb\n",
    ),
    // Objects of different shapes, read through the field they share.
    (
      "f show(n) { for p in [{ w: n }, { w: 2, label: \"x\" }] print(p.w) }\nshow(1)",
      "1\n2\n",
    ),
    // A mixed array as a global, passed to a function.
    (
      "let items = [1, \"two\", false]\nf count(xs) { xs.length() }\nf show(n) { print(count(items) + n); for x in items print(x) }\nshow(0)",
      "3\n1\ntwo\nfalse\n",
    ),
  ];
  for (source, expected) in programs {
    assert_eq!(run_program(source), expected, "output of:\n{}", source);
  }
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
  let source =
    "f noisy(k) { print(\"ran\"); k }\nf show(k) { let a = noisy(k); print(a); print(a) }\nshow(5)";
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

#[test]
fn llvm_push_loop_grows_in_place() {
  // `.push` returns a new array, but the loop's accumulator is the only reference to its
  // buffer, so each push writes in place, doubling the buffer when it's full: one
  // allocation however long the loop, and bytes linear in n (the final buffer plus the
  // literal looped over). Copying each time would be 8 * n(n + 1) / 2 bytes. (A round may push
  // nothing here, or there'd be room for all of them from the start.)
  let rows: Vec<String> = [100, 200, 400]
    .iter()
    .map(|n| {
      let ones = vec!["1"; *n].join(", ");
      let source = format!(
        "f grow(xs) {{ let ys = for x in xs |[]| |acc, i| if x > 0 {{ acc.push(x) }} else {{ acc }}; print(ys.length()) }}\ngrow([{}])",
        ones
      );
      let (stdout, counts) = run_program_with_memory_report(&source);
      assert_eq!(stdout, format!("{}\n", n));
      format!("n={}: {}", n, counts)
    })
    .collect();
  assert_snapshot!(rows.join("\n"));
}

#[test]
fn llvm_push_of_a_number_lowered_as_another_grows_in_place() {
  // `code` declares an `i32` but its body gives an `f64`: pushed onto an `[i32]`, the
  // value is converted, not the array (which, in a loop, copied it at every push, twice).
  // The bytes allocated are linear in the text's length, not quadratic.
  let bytes = |n: usize| {
    let source = format!(
      "f codes(s: string) = for c in s.chars() |[]| |acc| acc.push(c.code()).push(0)\n\
       print(codes(\"{}\").length())",
      "a".repeat(n)
    );
    let (stdout, counts) = run_program_with_memory_report(&source);
    assert_eq!(stdout, format!("{}\n", 2 * n));
    let bytes = counts
      .split_whitespace()
      .find_map(|c| c.strip_prefix("bytes="));
    bytes
      .expect("a byte count")
      .parse::<u64>()
      .expect("a number")
  };
  let (small, large) = (bytes(200), bytes(800));
  assert!(
    large < 5 * small,
    "200 characters: {small} bytes; 800: {large}"
  );
}

/// How many allocations a program makes shows whether a loop builds what it's over, or
/// grows what it gives.
#[test]
fn llvm_loops_of_known_length_allocate_once() {
  let counts = |source: &str| run_program_with_memory_report(source).1;
  // A range that's looped over isn't an array.
  let sum = "f sum(n) = for i in 0..n |0| |acc| acc + i\nprint(sum(1000))";
  assert_eq!(counts(sum), "live=0 allocations=0 bytes=0");
  // What a plain loop gives is made its whole size: 1,000 `i32`s and a header.
  let squares = "f squares(n) = for i in 0..n { i * i }\nprint(squares(1000).length())";
  assert_eq!(counts(squares), "live=0 allocations=1 bytes=4024");
  // Nothing, for none.
  let none = "f squares(n) = for i in 0..n { i * i }\nprint(squares(-1000).length())";
  assert_eq!(counts(none), "live=0 allocations=0 bytes=0");
}

#[test]
fn llvm_loops_left_partway_free_what_they_made() {
  // The array is made its whole size, and released with only some of its strings written.
  let source = "f checked(i: number): Result<string, string> =\n\
                  if i == 3 { Result::Err(\"no \" + i) } else { Result::Ok(\"ok \" + i) }\n\
                f all(n: number): Result<[string], string> {\n\
                  let got = for i in 0..n { checked(i)? }\n\
                  got\n\
                }\n\
                f told(n: number) = match all(n) { Result::Ok(value) => value.join(\" \"), Result::Err(error) => error }\n\
                f show(n: number) { print(told(n)); print(told(n - 100)) }\n\
                show(103)";
  assert_eq!(run_program(source), "no 3\nok 0 ok 1 ok 2\n");
}

/// A short loop is as quick wherever it lands: it starts a cache line (see `align_loops`).
#[test]
#[cfg(target_arch = "x86_64")]
fn llvm_innermost_loops_start_a_cache_line() {
  use inkwell::targets::FileType;
  let assembly = |level| {
    let context = inkwell::context::Context::create();
    let ir = "define double @total(ptr %from, i64 %n) {
        start:
          br label %round
        round:
          %i = phi i64 [ 0, %start ], [ %next, %round ]
          %sum = phi double [ 0.0, %start ], [ %more, %round ]
          %place = getelementptr double, ptr %from, i64 %i
          %x = load double, ptr %place
          %more = fadd double %sum, %x
          %next = add i64 %i, 1
          %last = icmp eq i64 %next, %n
          br i1 %last, label %end, label %round
        end:
          ret double %more
        }";
    let buffer =
      inkwell::memory_buffer::MemoryBuffer::create_from_memory_range_copy(ir.as_bytes(), "loop");
    let module = context.create_module_from_ir(buffer).expect("parse IR");
    let machine = super::module::host_target_machine(level).expect("target machine");
    let made = machine
      .write_to_memory_buffer(&module, FileType::Assembly)
      .expect("assembly");
    String::from_utf8_lossy(made.as_slice()).into_owned()
  };
  let optimized = assembly(crate::OptLevel::Full);
  assert_eq!(optimized.matches(".p2align\t6").count(), 1, "{}", optimized);
  // Not worth the room in a program built to be debugged.
  let plain = assembly(crate::OptLevel::None);
  assert!(!plain.contains(".p2align\t6"), "{}", plain);
}

#[test]
fn llvm_address_sanitizer_instruments_objects() {
  // The memory tests rely on it: without instrumentation, a use after free goes unnoticed.
  let dir = tempfile::tempdir().expect("temp dir");
  let (ir_path, obj_path) = (dir.path().join("prog.ll"), dir.path().join("prog.o"));
  with_prelude_generator("f show(s) { print(s + \"!\") }\nshow(\"hi\")", |g| {
    g.with_address_sanitizer(true)
      .compile_to_files(&ir_path, &obj_path)
      .expect("compile")
  });
  let ir = std::fs::read_to_string(&ir_path).expect("read IR");
  assert!(ir.contains("__asan"), "no AddressSanitizer checks:\n{}", ir);
}

/// Strings and arrays are freed once nothing uses them: these programs end with no
/// allocation live. Each runs under AddressSanitizer where available, so freeing too early
/// fails too.
#[test]
fn llvm_strings_and_arrays_are_freed() {
  let programs = [
    // A string built and printed, then dropped; one passed on and returned.
    (
      "f greet(name) { \"hello \" + name }\n\
       f show(name) { let g = greet(name); print(g); print(g + \"!\") }\n\
       show(\"duck\")",
      "hello duck\nhello duck!\n",
    ),
    // Branches: each side drops what the other uses.
    (
      "f pick(c, a, b) { if c { a + \"?\" } else { b + \"!\" } }\n\
       f show(c) { print(pick(c, \"yes\" + \"\", \"no\" + \"\")) }\n\
       show(true)\nshow(false)",
      "yes?\nno!\n",
    ),
    // `&&` and `||` skip their right side.
    (
      "f both(a, b) { a == \"x\" && b == \"y\" }\n\
       f show(a) { print(both(a + \"\", \"y\" + \"\")); print(a == \"z\" || a + \"\" == \"x\") }\n\
       show(\"x\")\nshow(\"q\")",
      "true\ntrue\nfalse\nfalse\n",
    ),
    // Loops: elements are borrowed from the array, accumulators move through iterations,
    // and `where` drops what it skips.
    (
      "f show(n) {\n\
         let words = [\"a\" + \"\", \"bb\" + \"\", \"ccc\" + \"\"];\n\
         print(for w in words where w != \"bb\" |\"\"| |acc, i| acc + w);\n\
         let lens = for w in words |[]| |acc, i| acc.push(n);\n\
         print(lens.length())\n\
       }\n\
       show(1)",
      "accc\n3\n",
    ),
    // Arrays of strings and of arrays: dropping the outer array drops what it holds.
    (
      "f show(s) { let xs = [[s + \"1\"], [s + \"2\", s + \"3\"]]; print(xs.length()); for x in xs print(x.length()) }\n\
       show(\"v\")",
      "2\n1\n2\n",
    ),
    // Destructuring arrays.
    (
      "f show(s) { let [a, b] = [s + \"a\", s + \"b\"]; print(b + a) }\nshow(\"x\")",
      "xbxa\n",
    ),
  ];
  for (source, expected) in programs {
    let (stdout, counts) = run_program_with_memory_report(source);
    assert_eq!(stdout, expected, "output of:\n{}", source);
    assert!(
      counts.starts_with("live=0 "),
      "memory still in use at exit ({}) for:\n{}",
      counts,
      source
    );
  }
}

/// Operators on a program's own types, which hold text and lists: where the type is known, where it's
/// one of several, and where a type's operator uses itself.
#[test]
fn llvm_operators_on_own_types_free_what_they_hold() {
  let source = "struct Path { parts: [string] }\n\
    impl Div for Path { f div(self, part: string) = Path { parts: self.parts.push(part) } }\n\
    impl Compare for Path { f compare(self, other: Path) = self.parts.length() - other.parts.length() }\n\
    struct Text { text: string }\n\
    impl Div for Text { f div(self, part: string) = Text { text: self.text + part } }\n\
    enum List { Nil, Cons { head: string, tail: List } }\n\
    impl Add for List { f add(self, other: List): List = match self {\n\
      List::Nil => other, List::Cons { head, tail } => List::Cons { head: head, tail: tail + other } } }\n\
    f path(n: i32) = Path { parts: [\"a${n}\"] }\n\
    f either(n: i32) = if n % 2 == 0 { path(n) } else { Text { text: \"t${n}\" } }\n\
    f made(n: i32): List = for i in 0..n |List::Nil| |l| List::Cons { head: \"n${i}\", tail: l }\n\
    f most(xs) = for x in xs |xs[0]| |most| if most < x { x } else { most }\n\
    f h(n: i32) {\n\
      let p = path(n)\n\
      print(p / \"b\" / \"c${n}\")\n\
      print(p)\n\
      print(most([p, p / \"b\", path(n + 1)]))\n\
      for i in 0..2 { print(either(n + i) / \"!\") }\n\
      let l = made(n)\n\
      print(l + l)\n\
    }\nh(2)";
  let (stdout, counts) = run_program_with_memory_report(source);
  let cons = |heads: &[&str]| {
    heads
      .iter()
      .rev()
      .fold("List::Nil".to_string(), |tail, head| {
        format!("List::Cons {{ head: \"{head}\", tail: {tail} }}")
      })
  };
  let expected = format!(
    "Path {{ parts: [\"a2\", \"b\", \"c2\"] }}\n\
     Path {{ parts: [\"a2\"] }}\n\
     Path {{ parts: [\"a2\", \"b\"] }}\n\
     Path {{ parts: [\"a2\", \"!\"] }}\n\
     Text {{ text: \"t3!\" }}\n\
     {}\n",
    cons(&["n1", "n0", "n1", "n0"])
  );
  assert_eq!(stdout, expected);
  assert!(counts.starts_with("live=0 "), "{}", counts);
}

/// What's read out of a borrowed parameter isn't counted (`ownership.rs`). These read such values
/// while something else is freed, take one out to change it, and go round a loop with one.
#[test]
fn llvm_values_that_are_lent_are_kept() {
  let list = "enum List { Nil, Cons { head: string, tail: List } }\n\
    f made(n: i32): List = for i in 0..n |List::Nil| |l| List::Cons { head: \"n${i}\", tail: l }\n";
  let programs = [
    // `r` is this function's own, so its array has to be counted, whatever `xs` is.
    (
      "struct R { items: [string], n: i32 }\n\
       f mk(n: i32): R = R { items: [\"a${n}\", \"b${n}\"], n: n }\n\
       f g(xs: [string], n: i32) { let r = mk(n + xs.length()); let ys = r.items\n\
         let k = [\"zz${n}\", \"c${n}\"]\n\
         print(k.length()); print(ys.join(\"-\")); print(ys.length() + xs.length()) }\n\
       f h(n: i32) { let xs = [\"q${n}\", \"s\"]; g(xs, n); g(xs, n + 1) }\nh(3)"
        .to_string(),
      "2\na5-b5\n4\n2\na6-b6\n4\n",
    ),
    // A last call that's a loop, of a list that's used again, and one that isn't.
    (
      format!(
        "{list}f size(l: List): i32 = match l {{ List::Nil => 0, List::Cons {{ head, tail }} => head.length() + size(tail) }}\n\
         f h(n: i32) {{ let l = made(n); print(size(l)); print(size(l)); print(size(made(n + 1))) }}\nh(3)"
      ),
      "6\n6\n8\n",
    ),
    // One that starts as what's lent, and goes on as something new.
    (
      format!(
        "{list}f last(l: List, n: i32): string {{ let end = for i in 0..n |l| |at| match at {{ List::Nil => made(i), List::Cons {{ head, tail }} => tail }}; top(end) }}\n\
         f top(l: List): string = match l {{ List::Nil => \"-\", List::Cons {{ head, tail }} => head + \"!\" }}\n\
         f h(n: i32) {{ let l = made(n); print(last(l, 1)); print(last(l, 3)); print(last(l, 5)); print(top(l)) }}\nh(3)"
      ),
      "n1!\n-\nn1!\nn2!\n",
    ),
    // What's taken out is kept, or changed, and the list it came from is still whole.
    (
      "enum Rows { End, Row { cells: [string], rest: Rows } }\n\
       f made(n: i32): Rows = for i in 0..n |Rows::End| |r| Rows::Row { cells: [\"c${i}\"], rest: r }\n\
       f wide(r: Rows): i32 = match r { Rows::End => 0, Rows::Row { cells, rest } => cells.push(\"x\").push(\"y\").length() + wide(rest) }\n\
       f h(n: i32) { let r = made(n); print(wide(r)); print(wide(r)) }\nh(3)"
        .to_string(),
      "9\n9\n",
    ),
  ];
  for (source, expected) in programs {
    let (stdout, counts) = run_program_with_memory_report(&source);
    assert_eq!(stdout, expected, "output of:\n{}", source);
    assert!(counts.starts_with("live=0 "), "{} for:\n{}", counts, source);
  }
}

/// Enums whose variants have different things in the same place keep them, and free what they hold
/// and nothing else, under AddressSanitizer.
#[test]
fn llvm_enums_share_their_room() {
  // (There's no `decode` here. What the loops go over isn't known either way.)
  let source = include_str!("../../../../tests/programs/enum_layout.ds");
  let decoded = r#"Input::decode("{\"one\": 1}")?"#;
  assert!(source.contains(decoded));
  let source = source.replace(decoded, "Input { one: 1 }");
  let (stdout, counts) = run_program_with_memory_report(&source);
  assert_eq!(
    stdout,
    include_str!("../../../../tests/programs/enum_layout.out")
  );
  assert!(counts.starts_with("live=0 "), "{}", counts);
}

/// Large values, which functions are given by pointer, are still there when they're read, whatever
/// becomes of what they were in, under AddressSanitizer.
#[test]
fn llvm_large_values_are_there_while_they_are_read() {
  // (There's no `time` or `decode` here.)
  let source = include_str!("../../../../tests/programs/large_values.ds");
  let source = source
    .split("// Across an `await`")
    .next()
    .expect("the part without tasks")
    .replace("use time::{ sleep }\n", "")
    .replace(r#"Input::decode("{\"one\": 1}")?"#, "Input { one: 1 }");
  let (stdout, counts) = run_program_with_memory_report(&source);
  let expected = include_str!("../../../../tests/programs/large_values.out");
  assert!(stdout.lines().count() >= 10);
  assert!(expected.starts_with(&stdout), "{}", stdout);
  assert!(counts.starts_with("live=0 "), "{}", counts);
}

/// Functions that each end by calling the other take no more stack each time, also when what they
/// pass is large and another one each time.
#[test]
fn llvm_large_values_leave_last_calls_the_last() {
  let source = "struct R { a: i64, b: i64, c: i64, d: i64, e: i64, g: string }\n\
    f ping(r: R, n: i32): i64 = if n == 0 { r.a } else { pong(R { a: r.b, b: r.a + 1, c: r.d, d: r.c, e: r.e, g: r.g }, n - 1) }\n\
    f pong(r: R, n: i32): i64 = if n == 0 { r.b } else { ping(R { a: r.b, b: r.a, c: r.d, d: r.c, e: r.e, g: r.g }, n - 1) }\n\
    f go(n: i32) { print(ping(R { a: 1, b: 1, c: 1, d: 1, e: 1, g: \"g${n}\" }, n)) }\n\
    go(3000000)";
  assert_eq!(run_program(source), "1500001\n");
}

/// A list is freed by a loop, and so is one whose elements are of two kinds that hold each other,
/// so neither runs out of stack. Nor does counting one, if it's a last call that's added to.
#[test]
fn llvm_long_lists_are_freed_without_running_out_of_stack() {
  let source = "enum List { Nil, Cons { head: i32, tail: List } }\n\
    enum Odd { End, More { name: string, rest: Even } }\n\
    enum Even { Stop, On { rest: Odd, value: [i32] } }\n\
    f made(n: i32): List = for i in 0..n |List::Nil| |l| List::Cons { head: i, tail: l }\n\
    f length(l: List): i32 = match l { List::Nil => 0, List::Cons { head, tail } => 1 + length(tail) }\n\
    f both(n: i32): Odd = for i in 0..n |Odd::End| |l| Odd::More { name: \"n${i}\", rest: Even::On { rest: l, value: [i] } }\n\
    f first(l: Odd): string = match l { Odd::End => \"\", Odd::More { name, rest } => name }\n\
    f show(n: i32) { let l = made(n); print(length(l)); print(length(l) + length(made(n / 2))); print(first(both(n / 2))) }\n\
    show(400000)";
  let (stdout, counts) = run_program_with_memory_report(source);
  assert_eq!(stdout, "400000\n600000\nn199999\n");
  assert!(counts.starts_with("live=0 "), "{}", counts);
}

/// Objects and closures release what they hold: these keep strings and arrays in fields
/// and captures, copy them, pass them around and return them, and end with nothing live
/// (`run_program` checks).
#[test]
fn llvm_objects_and_closures_release_what_they_hold() {
  let programs = [
    // A closure capturing a string, called several times, then dropped.
    (
      "f show(s) { let greet = f(n) = s + \"!\"; print(greet(1)); print(greet(2)) }\nshow(\"hi\" + \"\")",
      "hi!\nhi!\n",
    ),
    // An object holding a string and an array, read twice and passed on.
    (
      "f label(o) { o.name + \"#\" }\n\
       f show(s) { let o = { name: s + \"\", tags: [s, s + \"2\"] }; print(label(o)); print(o.tags.length()); print(o.name) }\n\
       show(\"x\")",
      "x#\n2\nx\n",
    ),
    // Arrays of objects holding strings, built in a loop.
    (
      "f show(s) {\n\
         let people = for n in [1, 2, 3] |[]| |acc, i| acc.push({ name: s + \"\", n: n });\n\
         print(for p in people |\"\"| |acc, i| acc + p.name)\n\
       }\n\
       show(\"ab\")",
      "ababab\n",
    ),
    // An object holding a closure that holds a string.
    (
      "f show(s) { let o = { ask: f() = s + \"?\", n: 1 }; print(o.ask()); print(o.ask()) }\n\
       show(\"q\" + \"\")",
      "q?\nq?\n",
    ),
  ];
  for (source, expected) in programs {
    assert_eq!(run_program(source), expected, "output of:\n{}", source);
  }
}

/// Updating in place must never change a value someone else still holds: when the array
/// or string is shared, `.push` and `+` copy.
#[test]
fn llvm_updates_leave_shared_values_alone() {
  let programs = [
    // `xs` is used after pushing onto it, so the push copies.
    (
      "f show(n) { let xs = [n, n]; let ys = xs.push(3); print(xs.length()); print(ys.length()) }\nshow(1)",
      "2\n3\n",
    ),
    // Two pushes onto the same array, each its own result.
    (
      "f show(n) { let xs = [n]; let a = xs.push(2); let b = xs.push(3); print(a.length() + b.length()); print(xs.length()) }\nshow(1)",
      "4\n1\n",
    ),
    // An array held by an object, pushed onto through a field read.
    (
      "f show(n) { let o = { xs: [n] }; let ys = o.xs.push(5); print(ys.length()); print(o.xs.length()) }\nshow(1)",
      "2\n1\n",
    ),
    // Several fields updated, on some ways only, and the object used whole after.
    (
      "struct O { a: [i32], b: [string], c: string }
f step(o: O, i: i32, s: string): O {
  let a = if i % 2 == 0 { o.a.push(i) } else { o.a }
  let next = O { a: a, b: o.b.push(o.c), c: o.c + s }
  if i % 3 == 0 { o } else { next }
}
f show(n: i32, s: string) {
  let first = O { a: [n], b: [s + \"!\"], c: s + \"\" }
  let last = for i in 0..10 |first| |o| step(o, i, s)
  print(last.a.length()); print(last.b.length()); print(last.c)
  print(first.a.length()); print(first.b.length()); print(first.c)
}
show(1, \"s\" + \"\")",
      "4\n7\nsssssss\n1\n1\ns\n",
    ),
    // Strings: the left side is still used, so `+` copies.
    (
      "f show(s) { let a = s + \"x\"; let b = a + \"y\"; print(a); print(b) }\nshow(\"s\" + \"\")",
      "sx\nsxy\n",
    ),
    // A string appended to itself.
    (
      "f show(s) { let a = s + \"\"; print(a + a); print(a) }\nshow(\"ab\")",
      "abab\nab\n",
    ),
    // A literal is never updated in place.
    (
      "f show(n) { let a = \"lit\" + \"!\"; let b = \"lit\" + \"?\"; print(a); print(b) }\nshow(1)",
      "lit!\nlit?\n",
    ),
    // An unshared string grows in place across a loop.
    (
      "f show(n) { print(for w in [\"a\", \"b\", \"c\", \"d\", \"e\"] |\"\" + \"\"| |acc, i| acc + w) }\nshow(1)",
      "abcde\n",
    ),
  ];
  for (source, expected) in programs {
    assert_eq!(run_program(source), expected, "output of:\n{}", source);
  }
}

/// Loops that change the elements of what they go through: in place where nothing else has them, and in a
/// copy otherwise.
#[test]
fn llvm_loops_take_only_what_nothing_else_reads() {
  let made = "f made(n: i32): [[i32]] = for i in 0..n { for j in 0..2 { i + j } }
f more(xs: [[i32]]): [[i32]] = for x in xs { x.push(9) }
struct Row { cells: [i32], name: string }
f rows(n: i32): [Row] = for x in made(n) { Row { cells: x, name: \"r${n}\" } }
f count(xs: [[i32]]): i32 = for x in xs |0| |acc| acc * 10 + x.length() as i32
";
  let programs = [
    ("print(count(more(more(made(n)))))", "444\n"),
    // Left in the middle, so the array's dropped with some of them in it.
    (
      "print(count(for x in made(n) { if x[0] == 1 { break }; x.push(1) }))",
      "3\n",
    ),
    ("print(count(for x in made(n) where x[0] > 0 { x }))", "22\n"),
    // Used after, in the loop, and by the same loop again.
    (
      "let xs = made(n); print(count(more(xs))); print(count(xs)); print(count(more(xs)))",
      "333\n222\n333\n",
    ),
    (
      "let xs = made(n); print(count(for x in xs { x.push(xs[1][1]) }))",
      "333\n",
    ),
    (
      "let xs = made(n); for i in 0..2 { print(count(for x in xs { x.push(i) })) }",
      "333\n333\n",
    ),
    // The same one several times in an array.
    (
      "let x = made(n)[1]; print(count(more([x, x]))); print(x.length())",
      "33\n2\n",
    ),
    // One field changed, and another let go of.
    (
      "for r in (for r in rows(n) { Row { ...r, cells: r.cells.push(1) } }) { print(r.name + \"!\") }
print(count(for r in rows(n) { r.cells.push(1) }))",
      "r3!\nr3!\nr3!\n333\n",
    ),
    // A map's, moved to an array and not.
    (
      "let m = for x in made(n) |[:]| |m| m.set(\"k${x[0]}\", x)
print(count(for { value } in m { value.push(1) })); print(count(m.values()))
let last = m.set(\"z\", [])
print(count(for x in last.values() { x.push(1) }))",
      "333\n222\n3331\n",
    ),
  ];
  for (body, expected) in programs {
    let source = format!("{made}f show(n: i32) {{\n{body}\n}}\nshow(3)");
    assert_eq!(run_program(&source), expected, "output of:\n{source}");
  }
}

/// Calling a variable that holds a computed function value calls that value, built where
/// its captures exist, rather than the function the type checker found by following the
/// variable's definition.
#[test]
fn llvm_run_calls_through_variables_holding_closures() {
  let programs = [
    // A closure returned from a function, capturing that function's local.
    (
      "f maker(s) { let o = { s: s }; f() = o.s + \"?\" }\n\
       f show(s) { let m = maker(s + \"\"); print(m()); print(m()) }\n\
       show(\"q\")",
      "q?\nq?\n",
    ),
    // Curried: each step returns a closure over the arguments so far.
    (
      "f adder(a) { f(b) = f(c) = a + b + c }\n\
       f show(n) { let add1 = adder(n); let add3 = add1(2); print(add3(3)) }\n\
       show(1)",
      "6\n",
    ),
    // A let-bound lambda called twice.
    (
      "f show(s) { let greet = f(n) = s + \"!\"; print(greet(1)); print(greet(2)) }\nshow(\"hi\" + \"\")",
      "hi!\nhi!\n",
    ),
  ];
  for (source, expected) in programs {
    assert_eq!(run_program(source), expected, "output of:\n{}", source);
  }
}

/// Globals whose type has no kind (function values, objects holding them) get the kind of
/// the value they're computed to.
#[test]
fn llvm_run_globals_holding_functions() {
  let programs = [
    // An object with a function field.
    (
      "let o = { double: f(x) = x * 2, label: \"d\" }\nf show(n) { print(o.double(n)); print(o.label) }\nshow(21)",
      "42\nd\n",
    ),
    // A closure computed at the top level, capturing a value.
    (
      "f adder(a) { f(b) = a + b }\nlet add5 = adder(5)\nf show(n) { print(add5(n)) }\nshow(1)\nshow(2)",
      "6\n7\n",
    ),
    // A closure capturing a string, stored in a global and released at exit.
    (
      "f greeter(s) { f(name) = s + name }\nlet hello = greeter(\"hello \" + \"\")\nf show(n) { print(hello(n)) }\nshow(\"duck\")",
      "hello duck\n",
    ),
  ];
  for (source, expected) in programs {
    assert_eq!(run_program(source), expected, "output of:\n{}", source);
  }
}

/// Sorting under AddressSanitizer: around where short runs end and merging begins, with
/// counted elements, some the same one, and the array used after.
#[test]
fn llvm_sorting_reads_and_writes_only_its_own() {
  let out = run_program(
    r#"
struct Duck { name: string, n: number }
f ordered(xs: [number]): boolean = for i in 1..xs.length() |true| |ok| ok && xs[i - 1] <= xs[i]
f run(sizes: [number]) {
  for n in sizes {
    let ducks = for i in 0..n { Duck { name: "d" + (i * 7) % 11, n: (i * 13) % 17 } }
    let up = ducks.sort_by(f(d) = d.n)
    let names = (for d in ducks { d.name }).sort(descending=true)
    let twice = ducks.sort_by(f(d) = d.name).sort_by(f(d) = d.n).slice(0, 2).reverse()
    let ns = for d in up { d.n }
    print("${n} ${up.length()} ${names.length()} ${ordered(ns)} ${(for d in twice { d.name }).join(",")} ${ducks.length()}")
  }
}
run([0, 1, 2, 8, 9, 16, 17, 33, 100])
"#,
  );
  assert_eq!(
    out.lines().collect::<Vec<_>>(),
    [
      "0 0 0 true  0",
      "1 1 1 true d0 1",
      "2 2 2 true d7,d0 2",
      "8 8 8 true d6,d0 8",
      "9 9 9 true d6,d0 9",
      "16 16 16 true d6,d0 16",
      "17 17 17 true d6,d0 17",
      "33 33 33 true d9,d0 33",
      "100 100 100 true d1,d0 100",
    ]
  );
}

/// Maps under AddressSanitizer: changed in place and copied, with counted keys and values,
/// growing, with gaps, and their values taken out and put back.
#[test]
fn llvm_maps_are_freed_and_keep_what_they_hold() {
  let out = run_program(
    r#"
enum Name { None, First { name: string }, Full { first: Name, last: string } }
f full(i: number): Name = if i % 3 == 0 { Name::None } else if i % 3 == 1 { Name::First { name: "n" + i } }
  else { Name::Full { first: Name::First { name: "n" + i }, last: "l" + i } }
f join(m) = (for { key, value } in m "${key}=${value}").join(" ")
f run(n: number) {
  let names = for i in 0..n |[:]| |acc| acc.set("k" + i, "v" + i)
  let kept = for i in 0..n where i % 7 != 0 |names| |acc| acc.remove("k" + i)
  print(join(kept))
  print(names.length())
  let again = for i in 0..n |kept| |acc| if i % 7 == 0 { acc.set("k" + i, "w" + i) } else { acc.set("x" + i, "").remove("x" + i) }
  print(join(again))
  let groups = for i in 0..n |[:]| |acc| acc.update(i % 3, [], f(xs) = xs.push("${i}"))
  let more = groups.update(0, [], f(xs) = xs.push("!"))
  print(groups[0].length() + " " + more[0].length())
  print(more[1].join(","))
  print(groups == more)
  print(groups == more.set(0, groups[0]))
  let mixed = [1: "a", "1": "b", true: "c", "x".to_bytes(): "d"].set(n, "e")
  print(mixed[1] + mixed["1"] + mixed[true] + mixed[b"x"] + mixed[n])
  let nested = for i in 0..n |[:]| |acc| acc.set(i % 2, acc.get_or(i % 2, [:]).set("${i}", [i]))
  print(nested[1].length() + " " + nested[0].keys().join(","))
  let named = for i in 0..n |[:]| |acc| acc.set(full(i), acc.get_or(full(i), "") + i)
  let fewer = for i in 0..n where i % 2 == 0 |named| |acc| acc.remove(full(i))
  print(named.length() + " " + fewer.length() + " " + named[Name::None] + " " + fewer[full(5)])
}
run(30)
"#,
  );
  assert_eq!(
    out.lines().collect::<Vec<_>>(),
    [
      "k0=v0 k7=v7 k14=v14 k21=v21 k28=v28",
      "30",
      "k0=w0 k7=w7 k14=w14 k21=w21 k28=w28",
      "10 11",
      "1,4,7,10,13,16,19,22,25,28",
      "false",
      "true",
      "abcde",
      "15 0,2,4,6,8,10,12,14,16,18,20,22,24,26,28",
      "21 10 0369121518212427 5",
    ]
  );
}

/// Elements of each kind sorted, enough that numbers go by a radix sort: under AddressSanitizer
/// here, and against what's right in the program set (`number_sort.ds`).
#[test]
fn llvm_sorts_free_what_they_use() {
  let out = run_program(
    r#"
f run(n: number) {
  let floats = for i in 0..n { (i * 37 % 101 - 50) / 4 }
  let small = for i in 0..n { (i * 37 % 101) as u8 }
  let singles = for i in 0..n { (i * 37 % 101) as f32 / 4 }
  let texts = for i in 0..n { "t" + i * 37 % 101 }
  let pairs = for i in 0..n { (i * 37 % 3, "p" + i) }
  print(floats.sort()[0] + " " + floats.sort(descending=true)[0])
  print(small.sort()[n - 1] + " " + small.sort(descending=true)[n - 1] + " " + singles.sort()[n - 1])
  print(texts.sort()[0] + " " + texts.sort(descending=true)[0] + " " + texts[1])
  let (_, first) = pairs.sort()[0]
  let (_, last) = pairs.sort_by(f(p) = {
    let (key, _) = p
    key
  }, descending=true)[0]
  print(first + " " + last)
  print(floats.slice(0, 0).sort().length() + " " + texts.slice(0, 0).sort().length())
}
run(300)
run(5)
"#,
  );
  assert_eq!(
    out.lines().collect::<Vec<_>>(),
    [
      "-12.5 12.5",
      "100 0 25",
      "t0 t99 t37",
      "p0 p2",
      "0 0",
      "-12.5 6",
      "74 0 18.5",
      "t0 t74 t37",
      "p0 p2",
      "0 0",
    ]
  );
}

/// `map.c` against lists of pairs, by random changes to several versions of a map
/// (`map_test.c`): with what this processor compares tags with, and with what any does.
#[test]
fn llvm_maps_match_lists_of_pairs() {
  let sources = [
    ("map.c", super::maps::RUNTIME_C),
    ("map_test.c", include_str!("map_test.c")),
  ];
  run_c_test(&sources, "address", &[&[], &["-DDS_MAP_WORDS"]]);
}

/// `sort.c` against the C library's `qsort` (`sort_test.c`): as it is, and with few elements going
/// the way that many do, both with this processor's own writes and with what any has.
#[test]
fn llvm_sorts_match_qsort() {
  let sources = [
    ("sort.c", super::sort::RUNTIME_C),
    ("sort_test.c", include_str!("sort_test.c")),
  ];
  let ways: [&[&str]; 3] = [
    &[],
    &["-DGATHER_FROM=0"],
    &["-DGATHER_FROM=0", "-DDS_SORT_COPIES"],
  ];
  run_c_test(&sources, "address", &ways);
}

/// `number.c` against the C library, asked for one digit more until it reads back the same, and what
/// JavaScript writes (`number_test.c`).
#[test]
fn llvm_numbers_are_as_short_as_can_be() {
  let sources = [
    ("number.c", crate::stdlib::NUMBER_C),
    ("number_test.c", include_str!("number_test.c")),
  ];
  run_c_test(
    &sources,
    "address,undefined",
    &[&["-fno-sanitize-recover=all"]],
  );
}

/// `big.c` against what has to hold of numbers (`big_test.c`): with the usual size to multiply
/// Karatsuba's way from, and with a small one.
#[test]
fn llvm_big_integers_add_up() {
  let sources = [
    ("big.c", super::big::RUNTIME_C),
    ("big_test.c", include_str!("big_test.c")),
  ];
  let ways: [&[&str]; 2] = [
    &["-fno-sanitize-recover=all"],
    &["-fno-sanitize-recover=all", "-DKARATSUBA=4"],
  ];
  run_c_test(&sources, "address,undefined", &ways);
}

/// What `net.c`, `files.c` and `channel.c` keep for a loop is its thread's alone, and what comes to
/// one is what it asked for (`loop_test.c`): six loops at once, with ThreadSanitizer.
#[test]
fn llvm_loops_keep_to_themselves() {
  let sources = [
    ("net.c", super::net::RUNTIME_C),
    ("files.c", super::net::FILES_C),
    ("channel.c", super::channels::RUNTIME_C),
    ("loop_test.c", include_str!("loop_test.c")),
  ];
  let threaded = [
    "-DDS_THREADS",
    "-DDS_FILES",
    "-DDS_CHANNELS",
    "-pthread",
    "net.c",
    "files.c",
    "channel.c",
  ];
  run_c_test(&sources, "thread", &[&threaded]);
}

/// Builds the last of `sources`, each a name and its text, with each of the `ways` (flags, and what
/// it's linked with), and runs it: under `sanitizer`, if there's a compiler here that has it.
fn run_c_test(sources: &[(&str, &str)], sanitizer: &str, ways: &[&[&str]]) {
  let dir = tempfile::tempdir().expect("a folder");
  for (name, text) in sources {
    std::fs::write(dir.path().join(name), text).expect("write a source");
  }
  let exe = dir.path().join("test");
  for flags in ways {
    let mut build = std::process::Command::new(sanitizer_linker().unwrap_or("cc"));
    if sanitizer_linker().is_some() {
      build.arg(format!("-fsanitize={sanitizer}"));
    }
    let build = build.arg("-O1").args(*flags).arg("-o").arg(&exe);
    let (test, _) = sources.last().expect("a test");
    let build = build.arg(test).arg("-lm").current_dir(dir.path()).output();
    let build = build.expect("run the compiler");
    let said = String::from_utf8_lossy(&build.stderr);
    assert!(build.status.success(), "{flags:?}: {said}");
    let run = std::process::Command::new(&exe)
      .current_dir(dir.path())
      .output()
      .expect("run it");
    let said = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{flags:?}: {said}");
  }
}

/// `dot` as each kind of processor does it, of those that this one can be: of whole numbers, which
/// are added exactly in any order, for every length up to where all have done several rounds, and with
/// every element counted once.
#[cfg(target_arch = "x86_64")]
#[test]
fn llvm_dot_is_right_on_every_processor() {
  let source = r#"
f of32(n: i32, from: i32): [f32] = for i in 0..n { ((i * 7 + from) % 23 - 9) as f32 }
f of64(n: i32, from: i32): [f64] = for i in 0..n { ((i * 7 + from) % 23 - 9) as f64 }
f by_hand(n: i32): f64 = for i in 0..n |0f64| |sum|
  sum + ((((i * 7 + 1) % 23 - 9) * ((i * 7 + 5) % 23 - 9)) as f64)
f wrong(n: number): i32 = for i in 0..(n as i32) |0i32| |wrong| {
  let sum = by_hand(i)
  if of32(i, 1).dot(of32(i, 5)) as f64 == sum && of64(i, 1).dot(of64(i, 5)) == sum { wrong } else { wrong + 1 }
}
f sevenths(n: i32): [f32] = for i in 0..n { (i as f32) / 7 }
f show(n: number, m: number) {
  print(wrong(n))
  print(for i in 290..(m as i32) { sevenths(i).dot(sevenths(i)) })
}
show(700, 300)
"#;
  let has = [
    true,
    is_x86_feature_detected!("avx2") && is_x86_feature_detected!("fma"),
    // (AVX-VNNI is nothing to these.)
    false,
    is_x86_feature_detected!("avx512f") && is_x86_feature_detected!("avx512vl"),
  ];
  let mut sums = vec![];
  for processor in (1..=4).filter(|p| has[p - 1]) {
    let cpu = format!("int ds_ask_wide(void) {{ return {processor}; }}");
    let (out, _) = run_program_reporting(source, false, &cpu);
    let (wrong, sevenths) = out.trim_end().split_once('\n').expect("two lines");
    assert_eq!(wrong, "0", "on processor {processor}");
    let of = |n: f64| (n - 1.0) * n * (2.0 * n - 1.0) / 6.0 / 49.0;
    let given = sevenths.trim_matches(['[', ']']).split(", ");
    for (n, sum) in (290..300).zip(given) {
      let sum: f64 = sum.parse().expect("a number");
      assert!((sum / of(n as f64) - 1.0).abs() < 1e-6, "{n}: {sum}");
    }
    sums.push(sevenths.to_string());
  }
  // They do go different ways: each rounds in its own.
  if sums.len() > 1 {
    assert_ne!(sums[0], sums[1]);
  }
}

/// What `cpu.c` says of this processor is what Rust's library does.
#[cfg(target_arch = "aarch64")]
#[test]
fn llvm_programs_know_their_processor() {
  use std::arch::is_aarch64_feature_detected;
  let kind = match (
    is_aarch64_feature_detected!("dotprod"),
    is_aarch64_feature_detected!("i8mm"),
  ) {
    (false, _) => 1,
    (true, false) => 2,
    (true, true) => 3,
  };
  let main =
    "#include <assert.h>\n#include \"cpu.c\"\nint main(void) { assert(ds_ask_wide() == KIND); }";
  let main = main.replace("KIND", &kind.to_string());
  let sources = [("cpu.c", super::cpu::RUNTIME_C), ("main.c", &main)];
  run_c_test(&sources, "undefined", &[&["-O2"]]);
}

/// What `cpu.c` says of this processor is what Rust's library does.
#[cfg(target_arch = "x86_64")]
#[test]
fn llvm_programs_know_their_processor() {
  let avx2 = is_x86_feature_detected!("avx2")
    && is_x86_feature_detected!("fma")
    && is_x86_feature_detected!("popcnt");
  let avx512 = is_x86_feature_detected!("avx512f")
    && is_x86_feature_detected!("avx512dq")
    && is_x86_feature_detected!("avx512bw")
    && is_x86_feature_detected!("avx512vl")
    && is_x86_feature_detected!("avx512vbmi")
    && is_x86_feature_detected!("avx512vbmi2")
    && is_x86_feature_detected!("avx512vnni");
  let kind = |avx512: bool| match (avx2, avx512, is_x86_feature_detected!("avxvnni")) {
    (false, ..) => 1,
    (_, true, _) => 4,
    (.., true) => 3,
    _ => 2,
  };
  let main =
    "#include <assert.h>\n#include \"cpu.c\"\nint main(void) { assert(ds_ask_wide() == KIND); }";
  // And what it'd say with no AVX-512.
  let without = super::cpu::RUNTIME_C.replace("return 4;", ";");
  assert_ne!(without, super::cpu::RUNTIME_C);
  for (source, avx512) in [(super::cpu::RUNTIME_C, avx512), (without.as_str(), false)] {
    let main = main.replace("KIND", &kind(avx512).to_string());
    run_c_test(
      &[("cpu.c", source), ("main.c", &main)],
      "undefined",
      &[&["-O2"]],
    );
  }
}

/// What the `tensor` module's C works out, against plain loops: matrices of random sizes, on each kind
/// of processor of those that this one can be, and tensors laid out in random ways.
#[test]
fn llvm_tensors_are_as_plain_loops_have_them() {
  let sources = [
    ("cpu.c", super::cpu::RUNTIME_C),
    ("tensor.c", super::tensor::RUNTIME_C),
    ("tensor_test.c", include_str!("tensor_test.c")),
  ];
  run_c_test(&sources, "address,undefined", &[&["-O2"]]);
}

/// Keys looked up and then set, in maps something else holds and in ones nothing does: a copy
/// has each key where it was found, after removed ones too.
#[test]
fn llvm_maps_set_where_a_key_was_found() {
  let out = run_program(
    r#"
f show(m) = (for { key, value } in m "${key}=${value}").join(" ")
f lines(m) = (for { key, value } in m "${key}=${value.join("+")}").join(" ")
f add(m, key, text) = m.set(key, m.get_or(key, "") + text)
f push(m, key, text) = m.update(key, [], f(xs) = xs.push(text + m.length()))
f run(n: number) {
  let all = for i in 0..n |[:]| |m| m.set("k" + i, "v" + i)
  let gaps = all.remove("k0").remove("k1")
  print(show(add(gaps, "k3", "!")) + ", " + show(add(gaps, "k9", "?")))
  print(show(add(add(gaps, "k2", "a"), "k2", "b")) + ", " + show(gaps))
  let lists = for i in 0..n * 2 |[:]| |m| m.update("k" + i % n, [], f(xs) = xs.push("${i}"))
  let fewer = lists.remove("k0")
  print(lines(push(fewer, "k2", "x")) + ", " + lines(push(fewer, "k9", "y")))
  print(lines(fewer) + ", " + lines(lists))
}
run(4)
"#,
  );
  assert_eq!(
    out.lines().collect::<Vec<_>>(),
    [
      "k2=v2 k3=v3!, k2=v2 k3=v3 k9=?",
      "k2=v2ab k3=v3, k2=v2 k3=v3",
      "k1=1+5 k2=2+6+x3 k3=3+7, k1=1+5 k2=2+6 k3=3+7 k9=y3",
      "k1=1+5 k2=2+6 k3=3+7, k0=0+4 k1=1+5 k2=2+6 k3=3+7",
    ]
  );
}

/// Each function's definition in `ir`, by its name, leaving out `main` and the top level,
/// whose code is the program's own statements.
fn definitions(ir: &str) -> std::collections::BTreeMap<String, String> {
  let mut out = std::collections::BTreeMap::new();
  let mut current: Option<(String, String)> = None;
  for line in ir.lines() {
    if let Some((name, mut body)) = current.take() {
      body.push_str(line);
      body.push('\n');
      if line == "}" {
        out.insert(name, body);
      } else {
        current = Some((name, body));
      }
    } else if line.starts_with("define ") {
      let name = line
        .split('@')
        .nth(1)
        .and_then(|rest| rest.split('(').next())
        .unwrap_or_default()
        .to_string();
      current = Some((name, format!("{}\n", line)));
    }
  }
  out.retain(|name, _| name != "main" && name != "ds_top");
  out
}

#[test]
fn llvm_names_do_not_depend_on_other_functions() {
  // `label`'s objects, arrays, closure and text, after a function that brings kinds,
  // closures and texts of its own ahead of them: each of `label`'s functions comes out
  // the same, so a cache of compiled functions finds them.
  let label = r#"
f label(p: { name: string, n: number }): string {
  let prefix = "name: "
  let show = f(q) = prefix + q.name
  [show(p), "n"].join(", ")
}
print(label({ name: "a", n: 1 }))
"#;
  let other = r#"
f other(o: { id: number, tag: string }): string {
  let before = "other: "
  let show = f(x) = before + x.tag
  [show(o), "id"].join("; ")
}
print(other({ id: 2, tag: "b" }))
"#;
  let alone = definitions(&llvm_ir_with_file_module(label));
  let after = definitions(&llvm_ir_with_file_module(&format!("{}{}", other, label)));
  assert!(
    alone.keys().any(|name| name.starts_with("f_label")),
    "{:?}",
    alone.keys()
  );
  for (name, body) in &alone {
    assert_eq!(after.get(name), Some(body), "`{}` changed", name);
  }
}

#[test]
fn llvm_functions_are_compiled_once() {
  let program = |factor: u32| {
    format!(
      "f scale(n) {{ print(n * {factor}) }}\n\
       f label(n) {{ print(\"n: \" + n) }}\n\
       scale(21)\nlabel(4)\n"
    )
  };
  let cache = tempfile::tempdir().expect("temp dir");
  let function_objects =
    |source: &str| unit_objects(source, cache.path(), crate::OptLevel::None, None);
  let first = function_objects(&program(2));
  assert!(first.len() > 2, "{:?}", first);
  // The same program again: every function from the cache, none made again. (Were one to be, it wouldn't
  // be what's put there.)
  std::fs::write(&first[0], "kept").expect("write");
  assert_eq!(function_objects(&program(2)), first);
  assert_eq!(std::fs::read(&first[0]).expect("an object"), b"kept");
  // With one function changed, the others are still from the cache.
  let changed = function_objects(&program(3));
  assert_eq!(changed.len(), first.len());
  let new: Vec<_> = changed.iter().filter(|p| !first.contains(p)).collect();
  assert_eq!(new.len(), 1, "{:?}", new);
  // Optimized ones are others.
  let optimized = unit_objects(&program(2), cache.path(), crate::OptLevel::Full, Some(0));
  assert!(optimized.iter().all(|p| !first.contains(p)));
}

/// The objects of `source` made in units kept in `cache`, without the last, or none if it's made whole:
/// optimized, with fewer than `least` instructions.
fn unit_objects(
  source: &str,
  cache: &std::path::Path,
  level: crate::OptLevel,
  least: Option<usize>,
) -> Vec<std::path::PathBuf> {
  let dir = tempfile::tempdir().expect("temp dir");
  let needs = with_prelude_generator(source, |g| {
    g.with_opt_level(level)
      .with_units(Some(crate::llvm::Units {
        cache: cache.to_path_buf(),
        libraries: Default::default(),
        least,
      }))
      .compile_to_files(&dir.path().join("prog.ll"), &dir.path().join("prog.o"))
      .expect("compile")
  });
  assert!(dir.path().join("prog.o").is_file());
  assert!(needs.own_objects.is_empty(), "they stay in the cache");
  needs.objects
}

#[test]
fn llvm_units_are_made_once() {
  let program = |word: &str| {
    format!(
      "f shown(xs: [string], i: i32): string = xs[i] + \"{word}\"\n\
       for i in 0..3 {{ print(shown([\"a\" + \"${{i}}\", \"b\", \"c\"], i)) }}\n"
    )
  };
  let cache = tempfile::tempdir().expect("temp dir");
  let unit_objects =
    |source: &str, least| unit_objects(source, cache.path(), crate::OptLevel::Full, least);
  let first = unit_objects(&program("!"), Some(0));
  assert!(first.len() > 2, "{:?}", first);
  assert_eq!(unit_objects(&program("!"), Some(0)), first);
  // The program's own code is one of them.
  let edited = unit_objects(&program("?"), Some(0));
  let new = edited.iter().filter(|p| !first.contains(p)).count();
  assert_eq!((edited.len(), new), (first.len(), 1));
  // A small program is optimized whole.
  assert!(unit_objects(&program("!"), None).is_empty());
}

/// The object files of `source` optimized, made in parts of `size` instructions: those to link first,
/// and the last.
fn part_objects(source: &str, size: Option<usize>) -> Vec<Vec<u8>> {
  let dir = tempfile::tempdir().expect("temp dir");
  let obj = dir.path().join("prog.o");
  let needs = with_prelude_generator(source, |g| {
    g.with_parts(size)
      .compile_to_files(&dir.path().join("prog.ll"), &obj)
      .expect("compile")
  });
  assert_eq!(needs.objects, needs.own_objects);
  let read = |p: &std::path::PathBuf| std::fs::read(p).expect("an object");
  needs.objects.iter().chain([&obj]).map(read).collect()
}

#[test]
fn llvm_large_programs_are_made_in_parts() {
  let source = r#"
f named(xs: [number], name: string): string = for x in xs |name + ":"| |acc, _i| acc + " ${x}"
for i in 1..4 { print(named([i, i + 1], ["a", "b", "c"][i - 1])) }
"#;
  assert_eq!(part_objects(source, None).len(), 1, "too small to cut");
  let parts = part_objects(source, Some(50));
  assert!(parts.len() > 2, "{} parts", parts.len());
  // However many are made at once, which is for the machine to say, they're the same.
  assert!(parts == part_objects(source, Some(50)));
}

/// What happens at the last reference is never copied to where a value is let go of, and the count
/// is.
#[test]
fn llvm_only_the_count_is_inlined_where_values_are_let_go() {
  let source = r#"
f shown(xs: [string], i: i32): string = xs[i] + "!"
for i in 0..3 { print(shown(["a" + "${i}", "b", "c"], i)) }
"#;
  let dir = tempfile::tempdir().expect("temp dir");
  let ir_path = dir.path().join("prog.ll");
  with_prelude_generator(source, |g| {
    g.compile_to_files(&ir_path, &dir.path().join("prog.o"))
      .expect("compile")
  });
  let ir = std::fs::read_to_string(&ir_path).expect("IR");
  let calls = |name: &str| {
    ir.lines()
      .filter(|l| l.contains(" call ") && l.contains(name))
      .count()
  };
  assert!(calls("@ds_drop_s_last(") > 1, "{}", ir);
  assert_eq!(calls("@ds_drop_s("), 0, "{}", ir);
}

/// A callback's captures, boxed for the `context` C hands back, are freed after the call
/// they're lent to; kept ones (`keep`) when the program ends. glibc's `qsort_r` takes the
/// context last (macOS's takes it first).
#[cfg(target_os = "linux")]
#[test]
fn callbacks_captures_are_released() {
  let source = r#"
extern "c" {
  f qsort_r(base: Buffer<i32>, count: u64, size: u64, compare: extern f(Ptr<i32>, Ptr<i32>, context): i32, data: context)
}
extern "c" {
  f kept_sort(base: Buffer<i32>, count: u64, size: u64, compare: keep extern f(Ptr<i32>, Ptr<i32>, context): i32, data: context) = "qsort_r"
}
f sort(values: Buffer<i32>, label: string, sign: i32, keeping: boolean) {
  let compare = f(a: Ptr<i32>, b: Ptr<i32>) = if label.length() > 0 { sign * unsafe { a.read() - b.read() } } else { 0i32 }
  if keeping { kept_sort(values, values.length() as u64, 4, compare) } else { qsort_r(values, values.length() as u64, 4, compare) }
}
let values = Buffer::filled(0i32, 4)
for (i, v) in [3, 1, 4, 2].enumerate() { values.set(i as i64, v) }
sort(values, "up" + "!", 1, false)
print(values.to_array())
sort(values, "down" + "!", -1, true)
print(values.to_array())
"#;
  assert_eq!(run_program(source), "[1, 2, 3, 4]\n[4, 3, 2, 1]\n");
}

/// Each use of such a channel would otherwise go by what it puts in it or takes itself, and read
/// what's in it as something it isn't.
#[test]
fn llvm_a_channel_of_what_has_no_layout_is_an_error() {
  use duckstruct_std::{globals_for_backend, module_external_signatures, Backend};

  let parse =
    parse("let c: Channel<f(i32): i32> = __task_channel()\nc.send(f(x: i32): i32 = x + 1)");
  assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
  let mut tycheck = TyCheck::new(lower(Root::cast(parse.syntax()).expect("cast root")));
  let leaves = module_external_signatures("task");
  tycheck.infer_with_modules(
    None,
    Some(&globals_for_backend(Backend::Llvm)),
    Some(&leaves),
    Some(duckstruct_std::PRIMITIVE_METHODS),
  );
  assert!(
    !tycheck.diagnostics.has_errors(),
    "tycheck errors: {:?}",
    tycheck.diagnostics.items()
  );
  let leaves: std::collections::HashMap<String, usize> =
    leaves.iter().map(|(name, _)| (name.clone(), 0)).collect();
  let error = LlvmGenerator::new(&tycheck)
    .with_external_functions(leaves)
    .generate_llvm()
    .expect_err("a function has no layout of its own");
  assert!(
    error.contains("a `Channel<f(i32): i32>` can't be made"),
    "{}",
    error
  );
}
