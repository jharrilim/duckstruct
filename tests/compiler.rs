use std::fs;
use std::path::{Path, PathBuf};

use compile::{resolve_entry_and_project_root, target_from_manifest_dir, Compiler, TargetLang};
use serde::Serialize;

pub fn codestub(path: &str) -> PathBuf {
  let root = env!("CARGO_MANIFEST_DIR");
  Path::new(root).join("tests/codestubs").join(path)
}

#[derive(Serialize)]
struct DebugInfo {
  file: &'static str,
}

macro_rules! code_snapshot {
  ($file:expr) => {
    let file_path = codestub($file);
    let debug_info = DebugInfo {
      file: $file,
    };
    let code = std::fs::read_to_string(file_path).unwrap();
    let output = Compiler::new().compile_js(&code);
    assert!(output.is_ok());
    let output = output.unwrap();
    insta::with_settings!({
      info => &debug_info,
    }, {
      insta::assert_snapshot!(&output);
    });
  };
}

#[test]
pub fn compile_simple1() {
  code_snapshot!("simple1.ds");
}

#[test]
pub fn compile_factorial() {
  code_snapshot!("factorial.ds");
}

#[test]
pub fn compile_multiple_top_level_expressions() {
  // Compiled as a file so the stdlib (`print`) is in scope.
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("multiple_top_level_exprs.ds");
  fs::copy(codestub("multiple_top_level_exprs.ds"), &entry).expect("copy codestub");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let js = fs::read_to_string(dir.path().join("multiple_top_level_exprs.js")).expect("read output");
  insta::with_settings!({
    info => &DebugInfo { file: "multiple_top_level_exprs.ds" },
  }, {
    insta::assert_snapshot!(js);
  });
}

#[test]
pub fn compile_lambda_calculus() {
  code_snapshot!("lambda_calculus.ds");
}

#[test]
pub fn compile_with_use_bundles_deps() {
  let dir = tempfile::tempdir().expect("temp dir");
  let root = dir.path();
  // (A call of known numbers is worked out, and leaves the function unused.)
  let main = fs::read_to_string(codestub("main_use.ds")).unwrap();
  fs::write(
    root.join("main_use.ds"),
    format!("{main}\nf doubled(n: number) = double(n)\n"),
  )
  .expect("write main_use.ds");
  fs::write(
    root.join("helper.ds"),
    fs::read_to_string(codestub("helper.ds")).unwrap(),
  )
  .expect("write helper.ds");
  let entry = root.join("main_use.ds");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let js = fs::read_to_string(root.join("main_use.js")).expect("read output");
  // The module's items are linked into the program, by their qualified names.
  assert!(
    js.contains("helper$ONE"),
    "linked output should contain the module's value: {}",
    js
  );
  assert!(
    js.contains("helper$double"),
    "linked output should contain the module's function: {}",
    js
  );
}

#[test]
fn compile_project_with_manifest_and_root_import() {
  let root = codestub("project_with_manifest");
  let (entry_path, project_root) =
    resolve_entry_and_project_root(&root).expect("resolve entry and root");
  assert_eq!(entry_path, root.join("src").join("main.ds"));
  assert_eq!(project_root, Some(root.clone()));

  let result = Compiler::new().compile_file(entry_path, project_root, TargetLang::Javascript);
  assert!(result.is_ok(), "compile failed: {:?}", result.err());
  let js_path = root.join("output").join("js").join("index.js");
  let js = fs::read_to_string(&js_path).expect("read output");
  assert!(
    js.contains("__root__lib__util__VAL") || js.contains("VAL"),
    "bundled output should reference VAL: {}",
    js
  );
}

#[test]
fn compile_project_uses_custom_output_dir_from_manifest() {
  let dir = tempfile::tempdir().expect("temp dir");
  let root = dir.path();
  fs::write(
    root.join("duckstruct.toml"),
    r#"entrypoint = "src/main.ds"
output = "dist"
"#,
  )
  .expect("write manifest");
  fs::create_dir_all(root.join("src")).expect("create src");
  fs::write(root.join("src").join("main.ds"), "let x = 1; x").expect("write main.ds");

  let (entry_path, project_root) = resolve_entry_and_project_root(root).expect("resolve");
  let result = Compiler::new().compile_file(entry_path, project_root, TargetLang::Javascript);
  assert!(result.is_ok(), "compile failed: {:?}", result.err());
  let js_path = root.join("dist").join("js").join("index.js");
  assert!(js_path.is_file(), "output should be at dist/js/index.js");
}

#[test]
fn compile_project_with_manifest_backend_js_explicit() {
  let dir = tempfile::tempdir().expect("temp dir");
  let root = dir.path();
  fs::write(
    root.join("duckstruct.toml"),
    r#"entrypoint = "src/main.ds"

[target]
backend = "js"
"#,
  )
  .expect("write manifest");
  fs::create_dir_all(root.join("src")).expect("create src");
  fs::write(root.join("src").join("main.ds"), "let x = 1; x").expect("write main.ds");

  let target = target_from_manifest_dir(root).expect("load manifest");
  assert!(matches!(target, TargetLang::Javascript));
  let (entry_path, project_root) = resolve_entry_and_project_root(root).expect("resolve");
  let result = Compiler::new().compile_file(entry_path, project_root, target);
  assert!(result.is_ok(), "compile failed: {:?}", result.err());
  let js_path = root.join("output").join("js").join("index.js");
  assert!(js_path.is_file(), "output should be at output/js/index.js");
}

#[test]
fn compile_project_with_manifest_backend_llvm() {
  let dir = tempfile::tempdir().expect("temp dir");
  let root = dir.path();
  fs::write(
    root.join("duckstruct.toml"),
    r#"entrypoint = "src/main.ds"

[target]
backend = "llvm"
"#,
  )
  .expect("write manifest");
  fs::create_dir_all(root.join("src")).expect("create src");
  fs::write(root.join("src").join("main.ds"), "let x = 1 + 2; x").expect("write main.ds");

  let target = target_from_manifest_dir(root).expect("load manifest");
  assert!(matches!(target, TargetLang::Llvm));
  let (entry_path, project_root) = resolve_entry_and_project_root(root).expect("resolve");
  let result = Compiler::new().compile_file(entry_path, project_root, target);

  #[cfg(feature = "llvm")]
  {
    assert!(result.is_ok(), "compile failed: {:?}", result.err());
    let ll_path = root.join("output").join("llvm").join("index.ll");
    assert!(
      ll_path.is_file(),
      "output should be at output/llvm/index.ll"
    );
    let ir = fs::read_to_string(&ll_path).expect("read LLVM IR");
    assert!(
      ir.contains("define") || ir.contains("declare"),
      "LLVM IR should contain define or declare: {}",
      ir
    );
  }

  #[cfg(not(feature = "llvm"))]
  {
    let err = result.expect_err("without llvm feature, compile_file should fail");
    assert!(
      err.contains("LLVM backend requires"),
      "error should mention LLVM backend requirement: {}",
      err
    );
  }
}

#[test]
pub fn compile_keeps_side_effects_of_calls_with_known_results() {
  // `noisy()` always returns 1, but replacing the call with 1 would drop the print.
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("noisy.ds");
  fs::write(&entry, "f noisy() { print(\"hi\"); 1 }\nprint(noisy())").expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = fs::read_to_string(dir.path().join("noisy.js")).expect("read output");
  assert!(
    output.contains("console.log(noisy())"),
    "output:\n{}",
    output
  );
  assert!(output.contains("console.log('hi')"), "output:\n{}", output);
}

#[test]
pub fn compile_keeps_calls_through_function_values() {
  // `g(x)` calls a parameter; the checker can't see which function it is, but the call
  // must stay (it used to compile to `return g;`).
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("apply.ds");
  fs::write(
    &entry,
    "f apply(g, x) { g(x) }\nf twice(g) { f(x) = g(g(x)) }\nf show(k) { print(apply(f(y) = y * 2, k)) }\nshow(5)",
  )
  .expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = fs::read_to_string(dir.path().join("apply.js")).expect("read output");
  assert!(output.contains("return (g)(x);"), "output:\n{}", output);
  assert!(output.contains("(g)((g)(x))"), "output:\n{}", output);
}

#[test]
pub fn compile_let_references_do_not_rerun_the_definition() {
  // `a` must refer to the binding; re-emitting `noisy(k)` at each use ran it three times.
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("lets.ds");
  fs::write(
    &entry,
    "f noisy(k) { print(\"ran\"); k }\nf show(k) { let a = noisy(k); print(a); print(a) }\nshow(5)",
  )
  .expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = fs::read_to_string(dir.path().join("lets.js")).expect("read output");
  assert!(
    output.contains("const a = noisy(k);"),
    "output:\n{}",
    output
  );
  assert!(!output.contains("printed(noisy"), "output:\n{}", output);
  assert_eq!(
    output
      .matches("console.log(Duckstruct.Lib.Values.printed(a))")
      .count(),
    2,
    "output:\n{}",
    output
  );
}

#[test]
pub fn compile_loop_accumulator_is_not_folded_to_its_initial_value() {
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("loop.ds");
  fs::write(
    &entry,
    "f show(n) { print(for x in [1, 2, 3, 4] |0| |acc, i| acc + x * n + i) }\nshow(2)",
  )
  .expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = fs::read_to_string(dir.path().join("loop.js")).expect("read output");
  assert!(output.contains("acc + (x * n)"), "output:\n{}", output);
}

#[test]
pub fn compile_calls_a_function_chosen_at_runtime() {
  // `if c` on a parameter, an if/else of functions, and a call through the variable
  // holding it: each was rejected by the type checker.
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("choose.ds");
  fs::write(
    &entry,
    "f inc(x) { x + 1 }\nf dec(x) { x - 1 }\nf show(c) { let g = if c { inc } else { dec }; print(g(1)) }\nshow(true)",
  )
  .expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = fs::read_to_string(dir.path().join("choose.js")).expect("read output");
  assert!(output.contains("const g = c ?"), "output:\n{}", output);
  // Its version for an `i32`, which `1` is.
  assert!(output.contains("((g.__n1 || g)(1))"), "output:\n{}", output);
}

/// A function that's a value has versions only for what it's called with, and only where
/// they do something else.
#[test]
pub fn compile_gives_function_values_the_versions_they_need() {
  let compiled = |rest: &str| {
    let dir = tempfile::tempdir().expect("temp dir");
    let entry = dir.path().join("values.ds");
    let source = format!(
      "struct Input {{ n: i32, x: number }}\n\
       let input = Input::decode(\"{{}}\")?\n\
       f half(a) = a / 2\n\
       {rest}\n"
    );
    fs::write(&entry, source).expect("write source");
    let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
    assert!(result.is_ok(), "{:?}", result.err());
    fs::read_to_string(dir.path().join("values.js")).expect("read output")
  };
  let has = |output: &str, part: &str| assert!(output.contains(part), "output:\n{}", output);
  // An `f64` is what a function as it's written is for.
  let output = compiled(
    "f call(by, a) = by(a)\nprint(call(half, input.x))\nprint(call(f(a) = a / 2, input.x))",
  );
  has(&output, "(a => a / 2, input.x)");
  assert!(!output.contains("half.__n"), "output:\n{}", output);
  // An `i32` isn't, but not all functions do anything else with one.
  let output = compiled("f go(by: f(i32): i32) = by(input.n)\nf same(a) = a\nprint(go(half))\nprint(go(same))\nprint(go(f(a) = a))\nprint(go(f(a) = a / 3))");
  has(&output, "Object.assign(half, { __n1: half__n1 });");
  has(&output, "go(a => a)");
  has(&output, "go(Object.assign(a => a / 3, { __n1: a => ");
  assert!(
    !output.contains("Object.assign(same"),
    "output:\n{}",
    output
  );
}

/// A function in a function in a function has versions for what they're all called with
/// together: up to a limit, as that would be tens of thousands here.
#[test]
pub fn compile_limits_the_versions_of_nested_functions() {
  let types = ["i32", "i64", "f32", "u8", "u16", "u32", "u64", "i8"];
  let calls = types.map(|t| format!("f call_{t}(by, a: {t}) = by(a)\n"));
  let source = format!(
    "{}let nested = f(a) = f(b) = f(c) = f(d) = f(e) = a(b)(c)(d)(e)\nprint(1)\n",
    calls.concat()
  );
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("nested.ds");
  fs::write(&entry, source).expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = fs::read_to_string(dir.path().join("nested.js")).expect("read output");
  assert!(output.len() < 300_000, "{} bytes", output.len());
}

#[test]
pub fn compile_field_access_on_elements_of_mixed_objects() {
  // The elements' joined type is an object with unknown fields; reading one used to hit a
  // todo!() in the type checker.
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("objarr.ds");
  fs::write(
    &entry,
    "f show(n) { print(for p in [{ w: 1 }, { w: n }] |0| |acc, i| acc + p.w) }\nshow(5)",
  )
  .expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = fs::read_to_string(dir.path().join("objarr.js")).expect("read output");
  assert!(output.contains("acc + p.w"), "output:\n{}", output);
}

#[test]
fn compile_decodes_json_into_a_type_from_another_module() {
  // The decoder reads the type as its module names it: `Point` here, `shapes/Point` in
  // the linked program, and `Size` only `shapes` names.
  let dir = tempfile::tempdir().expect("temp dir");
  fs::write(
    dir.path().join("shapes.ds"),
    "struct Size { w: number }\npub struct Point { x: number, size: Size }",
  )
  .expect("write module");
  let entry = dir.path().join("main.ds");
  fs::write(
    &entry,
    "use shapes::{ Point }\nmatch Point::decode(\"{ \\\"x\\\": 1, \\\"size\\\": { \\\"w\\\": 4 } }\") {\n  Result::Ok { value } => print(value.size.w),\n  Result::Err { error } => print(error.message()),\n}",
  )
  .expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = std::process::Command::new("node")
    .arg(dir.path().join("main.js"))
    .output()
    .expect("run node");
  assert_eq!(String::from_utf8_lossy(&output.stdout), "4\n");
}

/// The program has a `Map` of its own; `Map` in a module it uses, and in the functions
/// written for its types, is still the built-in one.
#[test]
fn compile_keeps_a_modules_map_apart_from_the_programs_own() {
  let dir = tempfile::tempdir().expect("temp dir");
  fs::write(
    dir.path().join("plans.ds"),
    "pub struct Plan { by: Map<string, number> }\npub f make(): Map<string, number> = [\"a\": 1]\ntrait Sized { f size(self): number; }\nimpl Sized for Map { f size(self) = self.length() }\npub f size(m: Map<string, number>): number = m.size() + m.get_or(\"a\", 0)",
  )
  .expect("write module");
  let entry = dir.path().join("main.ds");
  fs::write(
    &entry,
    "use plans::{ Plan, make, size }\nstruct Map { n: number }\nf n(m: Map) = m.n\nprint(n(Map { n: 3 }))\nprint(size(make()))\nprint(Plan::encode(Plan { by: make() }))",
  )
  .expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = std::process::Command::new("node")
    .arg(dir.path().join("main.js"))
    .output()
    .expect("run node");
  assert_eq!(
    String::from_utf8_lossy(&output.stdout),
    "3\n2\n{\"by\":{\"a\":1}}\n"
  );
}

#[test]
fn compile_reports_a_map_json_cant_give() {
  for (ty, why) in [
    (
      "Map<number, string>",
      "field `m` of `S` is a map whose keys aren't strings",
    ),
    (
      "Map<string, f(number): number>",
      "field `m` of `S` is a function",
    ),
    (
      "Map<string, number> | Map<string, string>",
      "field `m` of `S` is a union of maps",
    ),
  ] {
    let dir = tempfile::tempdir().expect("temp dir");
    let entry = dir.path().join("main.ds");
    let source = format!("struct S {{ m: {} }}\nf text(s: S) = S::encode(s)", ty);
    fs::write(&entry, source).expect("write source");
    let err = Compiler::new()
      .compile_file(entry, None, TargetLang::Javascript)
      .expect_err("JSON has no form for it");
    assert!(err.contains(why), "{}: {}", ty, err);
  }
}

#[test]
fn compile_reports_a_type_json_cant_give() {
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("main.ds");
  fs::write(
    &entry,
    "struct Shape { name: string, draw: f(number): number }\nlet s = Shape::decode(\"{}\")",
  )
  .expect("write source");
  let err = Compiler::new()
    .compile_file(entry, None, TargetLang::Javascript)
    .expect_err("a function can't be read from JSON");
  assert!(err.contains("`Shape` can't be read from JSON"), "{}", err);
  assert!(
    err.contains("field `draw` of `Shape` is a function"),
    "{}",
    err
  );
}

#[test]
fn compile_reports_a_type_json_cant_hold_when_writing() {
  for (source, reason) in [
    (
      "struct Shape { name: string, draw: f(number): number }\nlet s = Shape::encode(Shape { name: \"a\", draw: f(x) = x })",
      "field `draw` of `Shape` is a function",
    ),
    // Written, a value's member of the union is found by its type: two array types
    // can't be told apart. Read, the first that fits is taken, so that's fine.
    (
      "struct Row { cells: [number] | [string] }\nlet s = Row::encode(Row { cells: [1] })",
      "field `cells` of `Row` is a union of arrays",
    ),
  ] {
    let dir = tempfile::tempdir().expect("temp dir");
    let entry = dir.path().join("main.ds");
    fs::write(&entry, source).expect("write source");
    let err = Compiler::new()
      .compile_file(entry, None, TargetLang::Javascript)
      .expect_err("JSON can't hold it");
    assert!(err.contains("can't be written as JSON"), "{}", err);
    assert!(err.contains(reason), "{}", err);
  }
}

/// A module's type functions (`impl Point { .. }`) go with its type: `Point::origin()` after
/// `use shapes::{ Point }`, `shapes::Point::diagonal(2)` after `use shapes`, and a private
/// type's only inside its module.
#[test]
fn compile_calls_a_modules_type_functions_and_methods() {
  let dir = tempfile::tempdir().expect("temp dir");
  fs::write(
    dir.path().join("shapes.ds"),
    "pub struct Point { x: number, y: number }\nimpl Point {\n  f origin() = Point { x: 0, y: 0 }\n  f diagonal(n: number) = Point { x: n, y: n }\n  f sum(self) = self.x + self.y\n}\nstruct Hidden { n: number }\nimpl Hidden { f make() = Hidden { n: 7 } }\npub f made() = Hidden::make().n",
  )
  .expect("write module");
  let entry = dir.path().join("main.ds");
  fs::write(
    &entry,
    "use shapes::{ Point, made }\nuse shapes\nprint(Point::origin().x)\nprint(shapes::Point::diagonal(2).y)\nprint(made())\nprint(Point::diagonal(3).sum())",
  )
  .expect("write source");
  let result = Compiler::new().compile_file(entry, None, TargetLang::Javascript);
  assert!(result.is_ok(), "{:?}", result.err());
  let output = std::process::Command::new("node")
    .arg(dir.path().join("main.js"))
    .output()
    .expect("run node");
  assert_eq!(String::from_utf8_lossy(&output.stdout), "0\n2\n7\n6\n");

  let private = dir.path().join("private.ds");
  fs::write(&private, "use shapes\nprint(shapes::Hidden::make().n)").expect("write source");
  let result = Compiler::new().compile_file(private, None, TargetLang::Javascript);
  assert!(
    result.is_err(),
    "a private type's functions stay in its module"
  );
}
