//! How the type checker's errors read, rendered as the CLI shows them (without colors):
//! one snapshot covering the common mistakes, so a change to any message shows up in
//! review. See docs/design/diagnostics.md for the rules these follow.

use ast::Root;
use diagnostics::{emit_human_string, HumanEmitConfig};
use duckstruct_std::{external_signatures_for_backend, globals_for_backend, Backend};
use parser::parse;
use tycheck::TyCheck;

/// Each mistake, named, with a program that makes it.
const MISTAKES: &[(&str, &str)] = &[
  // Values and operators.
  ("undefined variable", "print(undefinedName)"),
  ("unary minus on a string", "print(-\"a\")"),
  ("unary not on void", "!print(1)"),
  ("void used as a value", "let x = print(1) + 1"),
  ("&& on a number", "print(1 && true)"),
  ("condition not a boolean", "if 1 { 2 } else { 3 }"),
  // Calls.
  ("too few arguments", "f g(a, b) { a }\nprint(g(1))"),
  ("calling a number", "let x = 5\nx(1)"),
  ("calling a block", "{ 1 }(2)"),
  (
    "struct called like a function",
    "struct P { x: number }\nP(1)",
  ),
  (
    "argument missing a field the function reads",
    "f g(v) { v.x }\nprint(g(1))",
  ),
  (
    "argument with a field of the wrong type",
    "f g(o) { o.name() }\ng(new { name: 1 })",
  ),
  (
    "argument without a method the function calls",
    "f g(o) { o.moo() }\ng(new { bark: 1 })",
  ),
  // Fields and methods.
  ("method on a string", "let s = \"abc\"\nprint(s.length())"),
  ("unknown array method", "print([1, 2].nope())"),
  ("array field read", "f g(xs) { xs.size }\nprint(g([1]))"),
  ("array method arity", "print([1, 2].push())"),
  // Structs.
  (
    "struct field of the wrong type",
    "struct P { x: number }\nnew P { x: \"a\" }",
  ),
  ("struct field missing", "struct P { x: number }\nnew P { }"),
  (
    "unknown struct field written",
    "struct P { x: number }\nnew P { x: 1, y: 2 }",
  ),
  (
    "unknown struct field read",
    "struct P { x: number }\nlet p = new P { x: 1 }\nprint(p.y)",
  ),
  (
    "struct declares a field twice",
    "struct P { x: number, x: string }",
  ),
  ("struct contains itself", "struct P { inner: P }"),
  (
    "new on something that isn't a struct",
    "let n = 1\nnew n { }",
  ),
  // Annotations.
  ("let annotation mismatch", "let n: string = 1"),
  ("return annotation mismatch", "f g(x: number): string { x }"),
  ("unknown type name", "let n: Nope = 1"),
  (
    "annotated parameter without the field read",
    "f g(p: { x: number }) { p.y }",
  ),
  (
    "annotated parameter without the method called",
    "f g(n: number) { n.nope() }",
  ),
  // Loops and destructuring.
  (
    "where clause not a boolean",
    "for x in [1, 2] where x print(x)",
  ),
  ("destructuring too many elements", "let [a, b, c] = [1, 2]"),
  ("destructuring a missing field", "let { y } = new { x: 1 }"),
  ("destructuring a number as an array", "let [a] = 1"),
  // Type tests and match.
  ("is with an untestable type", "f g(x) { x is [number] }"),
  (
    "match missing a case",
    "f g(v: number | string | boolean) { match v { number => 1, string => 2 } }",
  ),
  (
    "match case that never matches",
    "f g(v: number | string) { match v { number => 1, boolean => 2, string => 3 } }",
  ),
  (
    "match case after a catch-all",
    "f g(v: number | string) { match v { _ => 1, number => 2 } }",
  ),
  // Traits.
  (
    "impl missing a method",
    "trait T { f t(v); }\nimpl T for number { f u(n) { 1 } }",
  ),
  (
    "impl of an unknown trait",
    "impl Nope for number { f t(n) { 1 } }",
  ),
  (
    "impl method with the wrong parameter count",
    "trait T { f t(v); }\nimpl T for number { f t(n, m) { 1 } }",
  ),
  (
    "duplicate impl",
    "trait T { f t(v); }\nimpl T for number { f t(n) { 1 } }\nimpl T for number { f t(n) { 2 } }",
  ),
  (
    "value without the trait",
    "trait Area { f area(s): number; }\nf total(s: Area) { s.area() }\ntotal(1)",
  ),
];

fn render(code: &str) -> String {
  let root = Root::cast(parse(code).syntax()).unwrap();
  let mut tycheck = TyCheck::new(hir::lower(root));
  // What the compiler gives a JavaScript program: `print` and the other built-ins.
  tycheck.infer_with_modules(
    None,
    Some(&globals_for_backend(Backend::Js)),
    Some(&external_signatures_for_backend(Backend::Js)),
    Some(duckstruct_std::PRIMITIVE_METHODS),
  );
  emit_human_string(
    code,
    &tycheck.diagnostics.bundle,
    &HumanEmitConfig {
      colors: false,
      file_label: "main.ds".into(),
      summary: true,
    },
  )
}

#[test]
fn error_messages() {
  let mut out = String::new();
  for (name, code) in MISTAKES {
    out.push_str(&format!("==== {}\n{}\n\n", name, render(code)));
  }
  insta::assert_snapshot!(out);
}
