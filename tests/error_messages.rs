//! How the type checker's errors read, rendered as the CLI shows them (without colors):
//! one snapshot covering the common mistakes, so a change to any message shows up in
//! review. See docs/design/diagnostics.md for the rules these follow.

use ast::Root;
use diagnostics::{bundle_from_parse_errors, emit_human_string, HumanEmitConfig};
use duckstruct_std::{external_signatures_for_backend, globals_for_backend, Backend};
use parser::parse;
use tycheck::TyCheck;

/// Each mistake, named, with a program that makes it.
const MISTAKES: &[(&str, &str)] = &[
  // Values and operators.
  ("undefined variable", "print(undefinedName)"),
  (
    "calling a function before its definition",
    "print(a())\nf a() { 1 }",
  ),
  (
    "a struct's default before its definition",
    "print(P {})\nstruct P { x: number = 1 }",
  ),
  (
    "two structs with one name",
    "struct P { x: number }\nf a() { 1 }\nstruct P { y: number }",
  ),
  (
    "two structs with one name in a function",
    "f a() { struct P { x: number }; enum P { A }; 1 }",
  ),
  (
    "a function's struct outside it",
    "f a() { struct P { x: number }; P { x: 1 } }\nlet p: P = a()",
  ),
  (
    "a function's enum outside it",
    "f a() { enum E { A, B }; E::A }\na()\nprint(E::A)",
  ),
  (
    "a missing variant of a function's enum",
    "f a() { enum E { A, B { n: i32 } }; print(E::B); E::C }",
  ),
  (
    "two types with one name",
    "f a() { struct P { x: number }; P { x: 1 } }\nstruct P { x: number }\nf g(p: P) = p.x\nprint(g(a()))",
  ),
  ("a path to nothing", "let x = Nope::A"),
  (
    "pushing something else onto an enum's variants",
    "enum E { A, B }\nprint([E::A].push(1))",
  ),
  (
    "a struct with the name of a `let`",
    "let P = 1\nstruct P { x: number }",
  ),
  ("a number too large for its type", "print(1e39f32)\nprint(1e400)"),
  ("a whole number with an exponent", "print(1e3i32)"),
  (
    "a type of a module that isn't used",
    "print(Rows::new(3).length())",
  ),
  (
    "a value in a parameter's pattern",
    "f a((x, 1)) = x\nprint(a((2, 1)))",
  ),
  (
    "an argument a parameter's pattern doesn't fit",
    "f a((x, y)) = x + y\nprint(a(1))",
  ),
  (
    "an argument that isn't a pattern's type",
    "f a(n, (x, y): (number, number)) = x + y\nprint(a(1, (2, \"b\")))",
  ),
  (
    "nothing given for a pattern",
    "f a((x, y), n) = x + y\nprint(a(n=1))",
  ),
  (
    "one name in two parameters' patterns",
    "f a((x, y), (x, z)) = x\nprint(a((1, 2), (3, 4)))",
  ),
  (
    "a default using a name from a pattern",
    "f a((x, y), n = x) = n\nprint(a((1, 2), 3))",
  ),
  (
    "an exported function with a pattern",
    "export f a((x, y): (i32, i32)): i32 = x",
  ),
  ("unary minus on a string", "print(-\"a\")"),
  ("unary not on void", "!print(1)"),
  ("void used as a value", "let x = print(1) + 1"),
  ("&& on a number", "print(1 && true)"),
  ("condition not a boolean", "if 1 { 2 } else { 3 }"),
  ("subtracting a string", "print(1 - \"a\")"),
  ("remainder of a string", "print(\"a\" % 2)"),
  ("index past the end", "let xs = [1, 2]\nprint(xs[2])"),
  ("index not a whole number", "print([1, 2][0.5])"),
  ("index of a string", "print([1, 2][\"a\"])"),
  ("indexing a string", "print(\"abc\"[0])"),
  ("standard library constant without its use", "print(pi * 2)"),
  ("standard library function without its use", "print(read(\"notes.txt\"))"),
  (
    "a set's literal its declared type can't hold",
    "let s: Set<u8> = [300, 1].to_set()",
  ),
  ("range of strings", "for c in \"a\"..\"z\" { print(c) }"),
  ("array in a string", "let xs = [1, 2]\nprint(\"xs: ${xs}\")"),
  ("bytes in a string", "let data = b\"abc\"\nprint(\"data: ${data}\")"),
  ("printing bytes", "print(b\"abc\")"),
  ("comparing bytes with a string by order", "print(b\"a\" < \"b\")"),
  ("adding a string to bytes", "print(b\"a\" + \"b\")"),
  ("byte index past the end", "print(b\"ab\"[2])"),
  ("byte literal with an unknown escape", "let a = b\"\\q\""),
  ("byte literal with a short hex escape", "let a = b\"\\x4\""),
  ("value in a byte literal", "let id = 1\nlet a = b\"id=${id}\""),
  ("string with an unknown escape", "let a = \"C:\\data\""),
  (
    "unknown escape in a string with a value",
    "let n = 1\nlet a = \"${n} \\q\"",
  ),
  ("string with a short hex escape", "let a = \"\\x4\""),
  ("string with a hex escape past ASCII", "let a = \"caf\\xe9\""),
  ("string with a bad unicode escape", "let a = \"\\u00e9\""),
  ("string with a surrogate unicode escape", "let a = \"\\u{d800}\""),
  ("adding a boolean", "print(1 + true)"),
  (
    "subtracting a string from a parameter",
    "f g(a) { a - \"a\" }\nprint(g(2))",
  ),
  ("comparing a number with a string", "print(1 < \"a\")"),
  ("equality that's always false", "print(1 == \"a\")"),
  ("no value as an argument", "print(print(1))"),
  ("no value in a let", "let x = print(1)"),
  ("looping over a number", "for x in 5 print(x)"),
  ("`with let` on something with no `close()`", "with let x = 5 { print(x) }"),
  (
    "`with let` on something whose `close()` waits",
    "struct Door { name: string }\ntrait Closes { f close(self); }\nf wait(t: Task<number> | number) = t.await\nimpl Closes for Door { f close(self) = wait(1) }\nf open() = Door { name: \"d\" }\nwith let d = open() { print(d.name) }",
  ),
  ("`break` outside a loop", "let x = break 1"),
  (
    "`break` in a function inside a loop",
    "let x = for n in [1, 2] { let stop = f() = break n; n }",
  ),
  (
    "`break` in a loop's array",
    "let x = for n in [1, 2] { for m in (break [3]) { m } }",
  ),
  // Array methods.
  (
    "a search's test that doesn't give a boolean",
    "f inc(x) = x + 1\nf g(xs: [number]) = xs.find(inc)\nprint(g([1, 2]))",
  ),
  // Guards.
  (
    "guard in a block",
    "f g(x) {\n  if x > 0 {\n    guard x > 5 else { 0 }\n    1\n  } else { 2 }\n}\nprint(g(1))",
  ),
  (
    "guard in a loop",
    "f g(xs) = for x in xs |0| |acc, i| {\n  guard x > 0 else { acc }\n  acc + x\n}\nprint(g([1]))",
  ),
  ("guard at the top level", "guard 1 > 0 else { 3 }"),
  (
    "guard condition not a boolean",
    "f g(x) {\n  guard \"no\" else { 0 }\n  x\n}\nprint(g(1))",
  ),
  (
    "let-else that always matches",
    "f g(n: number) {\n  let number m = n else { 0 }\n  m\n}\nprint(g(1))",
  ),
  (
    "let-else with a type annotation",
    "f g(x) {\n  let y: number = x else { 0 }\n  y\n}\nprint(g(1))",
  ),
  (
    "plain let with a variant pattern",
    "f g(x) {\n  let Option::Some(value) = x\n  value\n}\nprint(g(Option::Some(1)))",
  ),
  (
    "unknown field on an object literal",
    "let p = { x: 1 }\nprint(p.y)",
  ),
  (
    "unknown method on a string literal",
    "print(\"abc\".size())",
  ),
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
    "argument missing a field the function only divides",
    "f slope(c) { c.x / c.y }\nprint(slope({ x: 10 }))",
  ),
  (
    "struct argument missing a field the function reads",
    "struct P { x: number }\nf needs_z(o) { o.z }\nprint(needs_z(P { x: 1 }))",
  ),
  (
    "argument with a field of the wrong type",
    "f g(o) { o.name() }\ng({ name: 1 })",
  ),
  (
    "argument without a method the function calls",
    "f g(o) { o.moo() }\ng({ bark: 1 })",
  ),
  // Fields and methods.
  (
    "unknown method on a string",
    "let s = \"abc\"\nprint(s.size())",
  ),
  ("unknown array method", "print([1, 2].nope())"),
  ("sorting what has no order", "print([true, false].sort().length())"),
  ("sorting numbers with strings", "print([1, \"a\"].sort().length())"),
  (
    "sorting by what has no order",
    "struct Duck { name: string }\nlet ducks = [Duck { name: \"Dot\" }]\nprint(ducks.sort_by(f(d) = d.name == \"Dot\").length())",
  ),
  (
    "a number type's own method",
    "impl f64 { f half(self) = self / 2.0 }\nprint(1)",
  ),
  (
    "a type's method and function of one name",
    "struct Point { x: number }\nimpl Point {\n  f norm(self) = self.x\n  f norm() = 0\n}\nprint(Point { x: 1 }.norm())",
  ),
  (
    "a type's function named as a conversion",
    "struct Point { x: number }\nimpl Point { f decode(t) = t }\nprint(Point { x: 1 }.x)",
  ),
  (
    "a type's function declared twice",
    "struct Point { x: number }\nimpl Point { f origin() = Point { x: 0 } }\nimpl Point { f origin() = Point { x: 1 } }\nprint(Point::origin().x)",
  ),
  (
    "a type's function that isn't there",
    "struct Point { x: number }\nimpl Point { f origin() = Point { x: 0 } }\nprint(Point::nope().x)",
  ),
  (
    "sorting by tuples whose parts don't line up",
    "print([(1, \"a\"), (\"b\", 2)].sort().length())",
  ),
  (
    "sorting by tuples of different lengths",
    "print([(1, 2), (1, 2, 3)].sort().length())",
  ),
  (
    "a prelude method given a function that can't take an element",
    "struct Duck { name: string }\nlet ducks = [Duck { name: \"Dot\" }]\n\nprint(ducks.any(f(d) = d.age > 1))",
  ),
  ("array field read", "f g(xs) { xs.size }\nprint(g([1]))"),
  ("array method arity", "print([1, 2].push())"),
  // Structs.
  (
    "struct field of the wrong type",
    "struct P { x: number }\nP { x: \"a\" }",
  ),
  ("struct field missing", "struct P { x: number }\nP { }"),
  (
    "struct field missing beside one with a default",
    "struct P { x: number, y: number = 0 }\nP { }",
  ),
  (
    "default of the wrong type",
    "struct P { x: number = \"a\" }\nP { }",
  ),
  (
    "default that awaits",
    "f g(later: Task<number>) {\n  struct P { x: number = later.await }\n  P {}\n}",
  ),
  (
    "default using another field",
    "struct P { x: number = 1, y: number = x }",
  ),
  (
    "unknown struct field written",
    "struct P { x: number }\nP { x: 1, y: 2 }",
  ),
  (
    "unknown struct field read",
    "struct P { x: number }\nlet p = P { x: 1 }\nprint(p.y)",
  ),
  (
    "struct declares a field twice",
    "struct P { x: number, x: string }",
  ),
  ("struct contains itself", "struct P { inner: P }"),
  (
    "function names a parameter twice",
    "f g(a: number, a: number) = a\nprint(g(1, 2))",
  ),
  (
    "anonymous function names a parameter twice",
    "let h = f(x, y, x) = x\nprint(h(1, 2, 3))",
  ),
  ("new on something that isn't a struct", "let n = 1\nn { }"),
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
  ("destructuring a missing field", "let { y } = { x: 1 }"),
  (
    "a struct made from another struct",
    "struct P { x: number }\nstruct Q { x: number }\nlet q = Q { x: 1 }\nlet p = P { ...q }",
  ),
  (
    "a variant made from one that may be another",
    "enum E { A { n: number }, B { n: number } }\nf go(e: E): E = E::A { ...e }",
  ),
  ("destructuring a number as an array", "let [a] = 1"),
  ("for pattern missing a field", "for { x, z } in [{ x: 1 }] where z > 0 { x }"),
  ("for pattern testing a value", "for { x: 1, y } in [{ x: 1, y: 2 }] { y }"),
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
    "two rests in one array pattern",
    "let [a, ...b, ...c] = [1, 2, 3]",
  ),
  (
    "array too short for the names around a rest",
    "let [a, ..., y, z] = [1, 2]",
  ),
  ("value in a let pattern", "let [0, y] = [0, 1]"),
  (
    "method missing on a field's value",
    "enum E { A, B }\nstruct H { e: E }\nlet h = H { e: E::A }\nprint(h.e.trim())",
  ),
  (
    "wrong argument to a struct's function field",
    "struct R { handle: f(string): string }\nlet r = R { handle: f (s: string) = s }\nprint(r.handle(1))",
  ),
  (
    "too many arguments to a struct's function field",
    "struct R { handle: f(string): string }\nlet r = R { handle: f (s: string) = s }\nprint(r.handle(\"a\", \"b\"))",
  ),
  (
    "wrong argument to a function-typed parameter",
    "f run(h: f(string): number) = h(1)",
  ),
  (
    "too many arguments to a function-typed parameter",
    "f run(h: f(string): number) = h(\"a\", \"b\")",
  ),
  (
    "calling an array element that isn't a function",
    "let xs = [1, 2]\nprint(xs[0](3))",
  ),
  (
    "too many arguments to a function from an array",
    "let hs = [f (n: number) = n]\nprint(hs[0](1, 2))",
  ),
  (
    "too many arguments to an array element's function field",
    "let rs = [{ path: \"/\", handle: f (s: string) = s }]\nlet r = rs[0]\nprint(r.handle(\"a\", \"b\"))",
  ),
  (
    "struct without the method called",
    "struct R { path: string }\nlet r = R { path: \"/\" }\nprint(r.handle(1))",
  ),
  (
    "method missing on a call's value",
    "f g(n: number) = if n > 0 { 1 } else { \"one\" }\nf h(n: number) = g(n).trim()",
  ),
  (
    "whole enum in a mismatch",
    "enum E { A, B }\nf g(n: number): Result<number, E> = if n > 0 { Result::Ok(n) } else { Result::Err(E::A) }\nf h(n: number) {\n  let x: number = g(n)\n  x\n}",
  ),
  (
    "match missing a variant inside a field",
    "enum E { A, B }\nf g(r: Result<number, E>) = match r {\n  Result::Ok(value) => value,\n  Result::Err(E::A) => 0,\n}",
  ),
  (
    "typed part in a let pattern",
    "enum S { A { n: number }, B }\nlet [S::A { n }] = [S::A { n: 1 }]",
  ),
  ("type parameter with two types", "f same<T>(a: T, b: T) = [a, b]\nsame(1, \"x\")"),
  (
    "argument without its type parameter's bound",
    "trait Describe { f describe(self): string; }\nimpl Describe for number { f describe(self) = \"n\" }\nf show<T: Describe>(x: T) = x.describe()\nshow(true)",
  ),
  ("bound that isn't a trait", "f g<T: Nope>(x: T) = x"),
  (
    "generic function returning the wrong type",
    "struct Pair<A, B> { first: A, second: B }\nf swap<A, B>(p: Pair<A, B>): Pair<B, A> = p\nswap(Pair { first: 1, second: \"a\" })",
  ),
  ("async function annotated with its value's type", "f slow(x): string = await x"),
  ("task where a value is needed", "f g(t: Task<number>) = t\ng(5)"),
  (
    "question mark on a value that isn't a Result",
    "f g(n: number) = n?",
  ),
  ("question mark on a parameter of unknown type", "f g(r) = r?"),
  (
    "question mark on a task",
    "f load(p): Task<Result<string, string>> = await p\nf g(p) = load(p)?",
  ),
  (
    "question marks on a Result and an Option in one function",
    "f r(n: number): Result<number, string> = Result::Ok(n)\nf o(n: number): Option<number> = Option::Some(n)\nf g(n: number) = r(n)? + o(n)?",
  ),
  (
    "question mark on an Option at the top level",
    "f o(n: number): Option<number> = Option::Some(n)\nprint(o(1)?)",
  ),
  (
    "question mark at the top level on an error without a message",
    "struct Oops { why: string }\nf r(n: number): Result<number, Oops> = Result::Ok(n)\nprint(r(1)?)",
  ),
  (
    "a prelude method that gives what the program's own `Option` hides",
    "enum Option { Tea, Coffee }\nprint([1].get(0))",
  ),
  (
    "a method of a prelude trait the program's own hides",
    "trait Search { f find(self); }\nimpl Search for array { f find(self) = 7 }\nprint([1].any(f(x) = true))",
  ),
  (
    "a prelude method that leaves out a defaulted argument, its trait hidden",
    "struct Sort { n: number }\nprint([2, 1].sort())",
  ),
  (
    "an `Ok` around what a function with `?` gives",
    "f half(n: i32): Result<i32, string> = if n % 2 == 0 { Result::Ok(n / 2) } else { Result::Err(\"odd\") }\n\
     f quarter(n: i32): Result<i32, string> {\n  let h = half(n)?\n  half(h)\n}\n\
     f first(xs: [i32]): Option<i32> {\n  let x = xs.find(f(x) = x > 0)?\n  Option::Some(x)\n}",
  ),
  (
    "`?` at the top level with an `Error` of the program's own",
    "trait Error { f message(self): string; f code(self): number; }\nstruct Oops { why: string }\nimpl Error for Oops { f message(self) = self.why f code(self) = 1 }\nf r(n: number): Result<number, Oops> = Result::Ok(n)\nprint(r(1)?)",
  ),
  (
    "ignored Result",
    "f r(n: number): Result<number, string> = Result::Ok(n)\nr(1)\nlet _ = r(2)",
  ),
  ("wrong number of type arguments", "struct Pair<A, B> { first: A, second: B }\nf g(p: Pair<number>) = p"),
  ("type arguments on a struct without parameters", "struct Point { x: number }\nf h(p: Point<number>) = p"),
  (
    "generic struct with the wrong type argument",
    "struct Pair<A, B> { first: A, second: B }\nf k(p: Pair<number, string>) = p.first\nk(Pair { first: \"no\", second: \"s\" })",
  ),
  (
    "match missing an enum variant",
    "enum FileError { NotFound { path: string }, Denied }\nf g(e: FileError) = match e { FileError::Denied => 1 }",
  ),
  ("unknown enum variant", "enum FileError { NotFound { path: string }, Denied }\nlet x = FileError::Missing"),
  ("enum variant used without its fields", "enum FileError { NotFound { path: string }, Denied }\nlet x = FileError::NotFound"),
  (
    "task used for its value",
    "f later(x) = await x\nlet n = later(1) + 2",
  ),
  (
    "method on a task",
    "f later(s) = await s\nlet n = later(\"a\").length()",
  ),
  ("await on something that isn't a task", "let n = await 5"),
  (
    "sync on something that isn't a call",
    "let n = 3\nlet m = sync n",
  ),
  (
    "sync on a call that isn't async",
    "f g(x) = x + 1\nlet n = sync g(1)",
  ),
  (
    "pattern value that never matches",
    "f g(p: [number]) { match p { [\"a\", y] => y, _ => 0 } }",
  ),
  (
    "one of a pattern's values that never matches",
    "f g(n: i32) { match n { 1 | \"x\" => 1, 2 | 2 => 2, _ => 0 } }",
  ),
  (
    "pattern value that isn't a literal",
    "f g(p: [number], n: number) { match p { [1 + n, y] => y, _ => 0 } }",
  ),
  (
    "match guard that isn't a boolean",
    "f g(n: number) { match n { number m where m => 1, _ => 2 } }",
  ),
  (
    "match literal case of the wrong type",
    "f g(n: number) { match n { \"x\" => 1, _ => 2 } }",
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
  (
    "two traits giving a type the same method",
    "trait A { f go(self); }\ntrait B { f go(self); }\nimpl A for number { f go(self) = 1 }\nimpl B for number { f go(self) = 2 }\nprint((3).go())",
  ),
  (
    "a field only some of an enum's variants have",
    "enum Shape { Circle { r: number }, Square { side: number } }\nf r_of(s: Shape) = s.r\nprint(r_of(Shape::Circle { r: 1 }))",
  ),
  // `while` loops.
  ("while condition not a boolean", "while 1 { print(1) }"),
  (
    "while body giving another type than its state",
    "let s = while n < 3 |0| |n| \"more\"",
  ),
  (
    "while without a state breaking with a value",
    "while true { break 1 }",
  ),
  // `use` only at a file's top level.
  (
    "use inside a function body",
    "f g() {\n  use json::{ parse }\n  1\n}\nprint(g())",
  ),
  // Maps.
  ("map with a key twice", "let m = [\"a\": 1, \"b\": 2, \"a\": 3]"),
  ("map key that can't be one", "let m = [[1, 2]: 3]"),
  // Tuples.
  ("tuple element past its end", "let t = (1, \"a\")\nprint(t.2)"),
  ("tuple element by name", "let t = (1, \"a\")\nprint(t.x)"),
  ("tuple pattern of another length", "let (a, b, c) = (1, 2)"),
  ("tuple pattern for an array", "let (a, b) = [1, 2]"),
  ("tuple of the wrong types", "let t: (i32, string) = (\"a\", 1)"),
  (
    "match on two values missing a case",
    "f g(a: Option<i32>, b: boolean): string = match (a, b) {\n  (Option::Some(value), true) => \"x\",\n  (Option::None, _) => \"y\",\n}",
  ),
  // Tuple structs.
  (
    "tuple struct of the wrong type",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nlet m = Meters(\"no\")\nlet p = Pair(\"a\", \"b\")",
  ),
  (
    "tuple struct with too many values",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nlet m = Meters(1, 2)",
  ),
  (
    "tuple struct built with braces",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nlet m = Meters { value: 1 }",
  ),
  (
    "tuple struct's value given by name",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nlet m = Meters(value=1)",
  ),
  (
    "tuple struct's constructor kept",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nlet make = Meters\nprint(make(2))",
  ),
  (
    "tuple struct's pattern of another length",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nlet Meters(a, b) = Meters(1)",
  ),
  (
    "tuple struct's pattern for another struct",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nlet Pair(a, b) = Meters(1)",
  ),
  (
    "tuple struct's pattern that may not match",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nf g(o: Out) {\n  let Out::Good(n) = o\n  n\n}",
  ),
  (
    "tuple pattern for a struct with named fields",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nstruct P { x: number }\nlet (a) = P { x: 1 }",
  ),
  (
    "variant without its value",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nlet o = Out::Good",
  ),
  (
    "match missing a variant with a value",
    "struct Meters(f64)\nstruct Pair(string, number)\nenum Out { Good(number), Bad, Odd { n: number } }\nf g(o: Out) = match o { Out::Bad => 0, Out::Odd { n } => n }",
  ),
  ("tuple key with an array in it", "let m = [(1, [2]): 3]"),
  (
    "map key type that can't be one",
    "f g(m: Map<[number], string>) = m.length()",
  ),
  (
    "map key with a field that can't be in one",
    "struct Shape { name: string, points: [number] }\nlet m = [Shape { name: \"a\", points: [] }: 1]",
  ),
  ("map read with another type of key", "let m = [\"a\": 1]\nprint(m[1])"),
  (
    "map given a key that can't be one",
    "let m = [:].set(f(x) = x, 1)",
  ),
  (
    "map given another type of value",
    "let m = [\"a\": 1].set(\"b\", \"c\")",
  ),
  (
    "dot product of integers",
    "f score(a: [i32], b: [i32]) = a.dot(b)",
  ),
  (
    "dot product of arrays of two lengths",
    "print([1.5, 2.5].dot([1.5]))",
  ),
  ("map with one type argument", "let m: Map<string> = [:]"),
  ("map method that isn't", "let m = [\"a\": 1]\nm.add(\"b\", 2)"),
  ("asserting a number", "assert(1)"),
  (
    "asserting a comparison that can't hold",
    "f n() = 1\nassert(n() == \"1\")",
  ),
  ("assert without a condition", "assert()"),
  ("map in a string", "print(\"${[\"a\": 1]}\")"),
  ("adding maps", "let m = [\"a\": 1] + [\"b\": 2]"),
  // Operators on a program's own types.
  (
    "a type without the operator",
    "struct V { x: f64 }\nlet v = V { x: 1 }\nprint(v + v)\nprint(-v)\nprint(v < v)",
  ),
  (
    "an enum without the operator",
    "enum E { A, B { x: f64 } }\nprint(E::A * 2)",
  ),
  (
    "an operator before its impl",
    "struct V { x: f64 }\nprint(V { x: 1 } * 2)\nimpl Mul for V { f mul(self, by: f64) = V { x: self.x * by } }",
  ),
  (
    "an operator's sides swapped",
    "struct V { x: f64 }\nimpl Mul for V { f mul(self, by: f64) = V { x: self.x * by } }\nprint(2 * V { x: 1 })",
  ),
  (
    "an operator's right side of another type",
    "struct V { x: f64 }\nimpl Mul for V { f mul(self, by: f64) = V { x: self.x * by } }\nprint(V { x: 1 } * \"a\")",
  ),
  (
    "an operator of some of the types it may be",
    "struct V { x: f64 }\nstruct W { x: f64 }\nimpl Add for V { f add(self, by: f64) = V { x: self.x + by } }\nf g(v: V | W) = v + 1",
  ),
  (
    "a type in a string",
    "struct V { x: f64 }\nenum E { A, B }\nprint(\"${V { x: 1 }}\")\nprint(\"${E::A}\")\nprint(\"${[1]}\")",
  ),
  (
    "one of the types in a string",
    "struct V { x: f64 }\nstruct W { x: f64 }\nimpl ToString for W { f to_string(self) = \"w\" }\nf g(v: V | W) = \"${v}\"",
  ),
  (
    "a to_string that doesn't give a string",
    "struct V { x: f64 }\nimpl ToString for V { f to_string(self) = self.x }",
  ),
  (
    "a mistake in a to_string",
    "struct V { x: f64 }\nimpl ToString for V { f to_string(self) = \"${self.y}\" }\nprint(V { x: 1 })",
  ),
  (
    "a to_string for a built-in type",
    "impl ToString for array { f to_string(self) = \"\" }",
  ),
  (
    "a ToString of the file's own",
    "struct V { x: f64 }\ntrait ToString { f to_string(self): string; }\nimpl ToString for V { f to_string(self) = \"v\" }\nprint(\"${V { x: 1 }}\")",
  ),
  (
    "a method of some of the types it may be",
    "trait Halve { f half(self); }\nstruct A { n: i32 }\nstruct B { n: i32 }\nimpl Halve for A { f half(self) = self.n / 2 }\nf g(x: A | B) = [x].flat_map(f(y) = [y.half()])",
  ),
  (
    "an operator for a built-in type",
    "struct V { x: f64 }\nimpl Add for number { f add(self, other: V) = other }",
  ),
  (
    "an operator's trait of the file's own",
    "trait Add { f add(self); }\nstruct V { x: f64 }\nimpl Add for V { f add(self) = self }\nprint(V { x: 1 } + 2)",
  ),
  (
    "a comparison that doesn't give a number",
    "struct V { x: f64 }\nimpl Compare for V { f compare(self, other: V) = self.x < other.x }\nprint(V { x: 1 } < V { x: 2 })",
  ),
  (
    "a type without the operator a parameter asks for",
    "struct V { x: f64 }\nf twice<T: Add>(x: T) = x + x\nprint(twice(1))\nprint(twice(V { x: 1 }))",
  ),
  (
    "string where bytes are wanted",
    "f digest(data: bytes) = data.length()\nlet n = digest(\"abc\")",
  ),
  ("bitwise operator on floats", "let a = 1.5 & 2.0"),
  ("bitwise operator on any number", "f g(x: number) = x | 1"),
  ("bitwise operator on strings", "let a = \"a\" ^ \"b\""),
  ("flipping the bits of a string", "let a = ~\"x\""),
  ("shifting too far", "let a = 1u8 << 8"),
  ("shifting by a negative amount", "f g(x: i32) = x >> -1"),
  ("binary literal with a digit it doesn't have", "let a = 0b102"),
  // C functions (docs/design/ffi.md).
  (
    "C function parameter without a type",
    "extern \"c\" {\n  f abs(n): i32\n}",
  ),
  (
    "C function taking a number with no width",
    "extern \"c\" {\n  f abs(n: number): number\n}",
  ),
  (
    "C function giving an array",
    "extern \"c\" {\n  f values(): [i32]\n}",
  ),
  (
    "C function taking an Option",
    "extern \"c\" {\n  f abs(n: Option<i32>): i32\n}",
  ),
  (
    "unknown calling convention",
    "extern \"rust\" {\n  f abs(n: i32): i32\n}",
  ),
  (
    "extern block inside a function",
    "f g() {\n  extern \"c\" { f abs(n: i32): i32 }\n  1\n}",
  ),
  (
    "C function declared twice",
    "extern \"c\" {\n  f abs(n: i32): i32\n  f abs(n: i64): i64\n}",
  ),
  (
    "function with a C function's name",
    "extern \"c\" {\n  f abs(n: i32): i32\n}\nf abs(n: i32): i32 = n",
  ),
  (
    "C symbol that isn't a name",
    "extern \"c\" {\n  f abs(n: i32): i32 = \"abs()\"\n}",
  ),
  (
    "take on a parameter that isn't a handle",
    "extern \"c\" {\n  f close(fd: take i32): i32\n}",
  ),
  (
    "out parameter that C can leave NULL",
    "extern \"c\" {\n  type Db\n  f db_open(path: string, db: out Db): i32\n}",
  ),
  (
    "Ptr to a type C doesn't have",
    "extern \"c\" {\n  f name(): Ptr<string>\n}",
  ),
  (
    "C function of the runtime's",
    "extern \"c\" {\n  f grow(n: u64): u64 = \"ds_alloc_rc\"\n}",
  ),
  (
    "reading through a Ptr outside unsafe",
    "extern \"c\" {\n  f strdup(text: string): Ptr<u8>\n}\nlet p = strdup(\"a\")\nprint(p.text())",
  ),
  (
    "reading through a Ptr to something other than bytes",
    "extern \"c\" {\n  f values(): Ptr<i32>\n}\nlet p = values()\nprint(unsafe { p.text() })",
  ),
  (
    "unsafe around nothing unsafe",
    "let n = unsafe { 1 + 1 }",
  ),
  (
    "making a Ptr",
    "extern \"c\" {\n  f free(p: Ptr<u8>)\n}\nfree(Ptr { address: 4096 })",
  ),
  (
    "C function given the wrong type",
    "extern \"c\" {\n  f strlen(s: string): u64\n}\nprint(strlen(5))",
  ),
  // C structs and memory (docs/design/ffi.md, phase 2).
  (
    "a C struct given by value",
    "extern \"c\" {\n  struct Div { quot: i32, rem: i32 }\n  f div(a: i32, b: i32): Div\n}",
  ),
  (
    "a string field in a C struct",
    "extern \"c\" {\n  struct Person { age: i32, name: string }\n}",
  ),
  (
    "an array field without a length in a C struct",
    "extern \"c\" {\n  struct Row { values: [i32] }\n}",
  ),
  (
    "an array's length outside a C struct",
    "let a: [u8; 4] = [1, 2, 3, 4]",
  ),
  (
    "reading through a `Ptr` outside `unsafe`",
    "extern \"c\" {\n  f calloc(count: u64, size: u64): Ptr<i32>\n}\nlet p = calloc(1, 4)\nprint(p.read())",
  ),
  (
    "reading through a `Ptr` to a `type`",
    "extern \"c\" {\n  type CFile\n  f tmpfile(): Ptr<CFile>\n}\nlet file = tmpfile()\nprint(unsafe { file.read() })",
  ),
  (
    "a `Buffer` C gives",
    "extern \"c\" {\n  f make(): Buffer<u8>\n}",
  ),
  // Callbacks: C calling Duckstruct (docs/design/ffi.md, phase 3).
  (
    "`keep` on what isn't a C function pointer",
    "extern \"c\" {\n  f watch(n: keep i32)\n}",
  ),
  (
    "`out` on a C function pointer",
    "extern \"c\" {\n  f watch(listener: out extern f(i32))\n}",
  ),
  (
    "a `context` no callback takes",
    "extern \"c\" {\n  f watch(listener: extern f(i32), data: context)\n}",
  ),
  (
    "a callback taking a `context` its function doesn't have",
    "extern \"c\" {\n  f watch(listener: extern f(context, i32))\n}",
  ),
  (
    "a callback giving C a string",
    "extern \"c\" {\n  f name_with(namer: extern f(i32): string)\n}",
  ),
  (
    "a callback given a handle",
    "extern \"c\" {\n  type File\n  f each_file(visit: extern f(File))\n}",
  ),
  (
    "a C function pointer's type outside a C function's parameter",
    "let callback: extern f(i32) = f(n: i32) = print(n)",
  ),
  // Functions C calls by their names (docs/design/ffi.md, phase 4).
  (
    "an exported function's parameter without a type",
    "export f duck_sum(a: i32, b) = a + b",
  ),
  (
    "an exported function's parameter with no width in C",
    "export f duck_half(n: number): f64 = n / 2",
  ),
  (
    "an exported function giving C an array",
    "export f duck_all(): [i32] = [1, 2]",
  ),
  (
    "an exported function inside a block",
    "f outer() = {\n  export f duck_inner(): i32 = 1\n  duck_inner()\n}",
  ),
  (
    "an exported function with a name of the program's own",
    "export f ds_start(): i32 = 1",
  ),
  (
    "a function exported twice",
    "export f duck_one(): i32 = 1\nexport f duck_one(): i32 = 2",
  ),
  (
    "an exported function with type parameters",
    "export f duck_same<T>(x: T): T = x",
  ),
  // Duckstruct values C holds, and `out`s (docs/design/ffi.md, phase 4b).
  (
    "an exported type that isn't a struct of the file",
    "export type duck_n = number",
  ),
  (
    "an exported type that's a C struct",
    "extern \"c\" {\n  struct Point { x: i32, y: i32 }\n}\nexport type duck_point = Point",
  ),
  (
    "a struct exported twice",
    "struct Db { path: string }\nexport type duck_db = Db\nexport type duck_other = Db",
  ),
  (
    "an exported type named as an exported function",
    "struct Db { path: string }\nexport type duck_db = Db\nexport f duck_db_free(): i32 = 1",
  ),
  (
    "an `out` parameter of a function that isn't exported",
    "f parts(n: i32, first: out string): i32 = n",
  ),
  (
    "an `out` parameter C can't be given",
    "export f duck_all(n: i32, all: out [i32]): i32 = (n, [n])",
  ),
  (
    "an exported function giving the wrong `out`",
    "export f duck_parts(n: i32, first: out string): i32 = (n, n)",
  ),
  // Bytes across an export (docs/design/ffi.md, phase 4d).
  (
    "an exported function's bytes with a length named as a parameter",
    "export f duck_sum(data: bytes, data_len: i32): i32 = data_len",
  ),
  (
    "an exported function giving bytes with a parameter named `result_len`",
    "export f duck_copy(result_len: i32): bytes = \"duck\".to_bytes()",
  ),
  // What C gives an export back to let go of (`take`).
  (
    "a `take` parameter of a function that isn't exported",
    "f close(n: take string): i32 = 1",
  ),
  (
    "a `take` parameter C can't give back",
    "export f duck_close(n: take i32): i32 = n",
  ),
  // Calling through C function pointers (docs/design/ffi.md, phase 3b).
  (
    "a C function pointer called outside `unsafe`",
    "extern \"c\" {\n  type Library\n  type Abs = f(n: i32): i32\n  f abs_in(library: Library, name: string): Abs = \"dlsym\"\n}\nf absolute(library: Library, n: i32) = abs_in(library, \"abs\").call(n)",
  ),
  (
    "a C function pointer made up",
    "extern \"c\" {\n  type Abs = f(n: i32): i32\n}\nlet abs = Abs { address: 4096 }",
  ),
  (
    "a C function pointer's type taking what can't cross",
    "extern \"c\" {\n  type Sum = f(values: number): number\n}",
  ),
  // Mistakes that used to compile, and went wrong when the program ran.
  (
    "field of a field missing from an argument",
    "f city(user) = user.address.city\nprint(city({ address: { town: \"Pond\" } }))",
  ),
  (
    "field of a field missing from an object",
    "let user = { address: { town: \"Pond\" } }\nprint(user.address.city)",
  ),
  (
    "field of a recursive function's result",
    "f walk(n) { if n == 0 { \"done\" } else { walk(n - 1) } }\nf g(n: number) {\n  let a = walk(n)\n  a.size\n}",
  ),
  (
    "field only one branch's object has",
    "f g(n: number) {\n  let order = if n > 0 { { price: 1, qty: 2 } } else { { price: 3 } }\n  order.qty\n}",
  ),
  (
    "dividing a union with a string in it",
    "f g(n: number) {\n  let v = if n > 0 { 1 } else { \"one\" }\n  v / 2\n}",
  ),
  (
    "field only one struct of a union has",
    "struct Circle { radius: number }\nstruct Square { side: number }\nf g(n: number) {\n  let shape = if n > 0 { Circle { radius: 1 } } else { Square { side: 2 } }\n  shape.radius\n}",
  ),
  (
    "error in an expression with a comment after it",
    "f a(x: i32) = x.foo\n\n// Another function.\nf b(xs: [i32]) = xs.all(1) /* why */\n",
  ),
  (
    "empty map and an array for one type parameter",
    "f pick<T>(a: T, b: T): T = a\npick([:], [1])",
  ),
  ("a number as an object's base", "let q = { ...5, x: 1 }"),
  (
    "a map as an object's base",
    "let m = [\"a\": 1]\nlet q = { ...m, x: 1 }",
  ),
  (
    "an object's base that's one of two",
    "enum E { A { n: number }, B { m: number } }\nf go(e: E) = { ...e, x: 1 }",
  ),
  (
    "a field that an object's base doesn't have",
    "f go(p) = { ...p, x: 1 }\nlet z = go({ y: 2 }).z",
  ),
  (
    "a declared result that a call doesn't give",
    "f go(p): { x: number } = { ...p, y: 1 }\nlet q = go({ x: \"s\" })",
  ),
  (
    "method read as a field",
    "struct Duck { name: string }\nimpl Duck { f age(self): i32 = 3 }\nlet duck = Duck { name: \"Daisy\" }\nprint(duck.age)",
  ),
  (
    "method taken out as a field",
    "struct Duck { name: string }\nimpl Duck { f age(self): i32 = 3 }\nlet { name, age } = Duck { name: \"Daisy\" }\nprint(age)",
  ),
  (
    "trait's method read as a field",
    "trait Loud { f shout(self): string }\nf told(one: Loud) = one.shout\nprint(1)",
  ),
  (
    "built-in method read as a field",
    "print(\"quack\".length)",
  ),
  (
    "method read as a field in a match",
    "struct Duck { name: string }\nimpl Duck { f age(self): i32 = 3 }\nf of(duck: Option<Duck>) = match duck { Option::Some(one) => one.age, Option::None => 0 }\nprint(1)",
  ),
];

fn render(code: &str) -> String {
  let root = Root::cast(parse(code).syntax()).unwrap();
  let mut tycheck = TyCheck::new(hir::lower(root));
  tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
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
      files: Default::default(),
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

/// Syntax mistakes, named, with a program that makes each.
const SYNTAX_MISTAKES: &[(&str, &str)] = &[
  ("tuple struct without a type", "struct Unit()\nprint(1)"),
  (
    "tuple struct with a named field",
    "struct Meters(x: number)\nprint(1)",
  ),
  (
    "`|` between two patterns",
    "match s { S::A { x } | S::B { x } => x, _ => 0 }",
  ),
  ("let with no value", "let x ="),
  ("let with no name", "let = 5"),
  ("stray closing parenthesis", "let x = )"),
  ("extra closing parenthesis", "print(1))"),
  ("unclosed call", "print(1, 2"),
  ("unclosed array", "let xs = [1, 2"),
  ("unclosed index", "let x = xs[1"),
  ("unclosed block", "if true { 1 } else { 2"),
  ("else with nothing after it", "if true { 1 } else"),
  ("two values in a row", "let x = 1 2"),
  ("two statements on one line", "let x = 1 print(x)"),
  (
    "two statements on one line, separated",
    "let x = 1; print(x)",
  ),
  ("missing comma between parameters", "f g(a b) { a }"),
  (
    "missing comma between fields",
    "struct P { x: number }\nP { x: 1 y: 2 }",
  ),
  ("missing colon in a struct field", "struct P { x number }"),
  ("missing => in a match case", "match v { number 1 }"),
  (
    "array pattern with a type",
    "f g(xs: [number]) = match xs { array [a, ...rest] => a, _ => 0 }",
  ),
  (
    "while with a starting value but no state",
    "let n = while x < 3 |0| { x + 1 }",
  ),
  ("`with let` with no block", "with let x = open()\nprint(1)"),
  ("trait method without a semicolon", "trait T { f t(v) }"),
  ("two trait methods on one line", "trait T { f t(v) f u(v) }"),
  ("unterminated string", "let s = \"abc"),
  ("unknown character", "let x = 1 @ 2"),
  (
    "`new` before a struct literal",
    "struct P { x: number }\nlet p = new P { x: 1 }",
  ),
  (
    "a struct literal's base after a field",
    "let q = P { x: 1, ...p }",
  ),
  ("a struct literal's base with no value", "let q = P { ... }"),
  ("an object's base after a field", "let q = { x: 1, ...p }"),
  (
    "struct literal in an if header",
    "struct P { x: number }\nlet p = P { x: 1 }\nif p == P { x: 1 } { print(1) }",
  ),
  (
    "let-else value ending in a block",
    "f g(c) {\n  let x = if c { 1 } else { 2 } else { 3 }\n  x\n}",
  ),
  ("empty value in a string", "print(\"a ${} b\")"),
  ("unclosed value in a string", "print(\"a ${1 c\")"),
  (
    "unterminated string after a value",
    "print(\"a ${1} b)\nprint(2)",
  ),
  ("unterminated byte literal", "let a = b\"GET\nprint(1)"),
  ("map entry without a value", "let m = [\"a\": 1, \"b\"]"),
  ("map entry with nothing after its colon", "let m = [\"a\":]"),
  ("map entry after an element", "let m = [1, \"b\": 2]"),
  ("map entries without a comma", "let m = [\"a\": 1 \"b\": 2]"),
  ("test without a block", "test \"adds\"\nprint(1)"),
  ("bench without a block", "bench \"adds\"\nprint(1)"),
  (
    "bench inside a function",
    "f g() {\n  bench \"adds\" { 1 }\n}",
  ),
  (
    "test inside a function",
    "f g() {\n  test \"adds\" { 1 }\n}",
  ),
  (
    "keyword as a parameter's name",
    "let all = [true].count(f(is) = is)\nf g(let: i32, match = 1) { 1 }\nprint(1)",
  ),
  ("keyword as a name", "let match = 1"),
  ("unterminated comment", "/* outer /* inner */\nprint(1)"),
  ("comment end with no comment open", "let a = 1 */ 2"),
];

#[test]
fn syntax_error_messages() {
  let mut out = String::new();
  for (name, code) in SYNTAX_MISTAKES {
    let bundle = bundle_from_parse_errors(&parse(code).errors);
    let rendered = emit_human_string(
      code,
      &bundle,
      &HumanEmitConfig {
        colors: false,
        file_label: "main.ds".into(),
        summary: true,
        files: Default::default(),
      },
    );
    out.push_str(&format!("==== {}\n{}\n\n", name, rendered));
  }
  insta::assert_snapshot!(out);
}

/// Mistakes with browser objects (docs/design/browser.md): after [`BROWSER`].
const BROWSER_MISTAKES: &[(&str, &str)] = &[
  ("a browser's name", "el.querySelector(\"p\")"),
  ("a browser's name, set", "el.textContent = \"x\""),
  ("a misspelled property", "el.text_contnet = \"x\""),
  ("a member that isn't there", "el.wobble"),
  ("a property that's only read", "el.tag_name = \"x\""),
  ("a property of another type", "el.text_content = 5"),
  (
    "a property that isn't an Option",
    "el.title = Option::Some(\"x\")",
  ),
  ("too few arguments", "el.set_attribute(\"a\")"),
  (
    "too many arguments",
    "el.set_attribute(\"a\", \"b\", \"c\")",
  ),
  ("an argument of another type", "el.set_attribute(\"a\", 1)"),
  ("one of any number of arguments", "el.append(el, 5)"),
  (
    "an argument by name",
    "document.create_element(local_name = \"p\")",
  ),
  ("a sibling type", "let b: HTMLButtonElement = el"),
  ("what isn't a browser object", "let e: Element = 5"),
  ("a method as a value", "let g = el.query_selector"),
  ("a function of a type as a value", "let e = Event::new"),
  (
    "a member an event doesn't have",
    "el.add_event_listener(\"click\", f(e) = print(e.key))",
  ),
  (
    "a handler for another event",
    "el.add_event_listener(\"keydown\", f(e: MouseEvent) = print(e.client_x))",
  ),
  (
    "a handler that takes more",
    "el.add_event_listener(\"click\", f(a, b) = a)",
  ),
  (
    "a handler that isn't a function",
    "el.add_event_listener(\"click\", 5)",
  ),
  (
    "a member an event doesn't have, in a handler set",
    "el.onclick = f(e) = print(e.key)",
  ),
  (
    "a handler set that takes more",
    "el.onkeydown = f(a, b) = print(a.key)",
  ),
  ("a handler set that isn't a function", "el.onclick = 5"),
  (
    "an Option used as what's in it",
    "el.query_selector(\"p\").text_content",
  ),
  ("a name given another value", "let x = 1\nx = 2"),
  (
    "a field of a struct set",
    "struct P { x: number }\nlet p = P { x: 1 }\np.x = 2",
  ),
  (
    "a field set through a parameter",
    "f go(v) { v.id = \"1\" }\ngo(el)\ngo({ id: \"2\" })",
  ),
  ("an element of an array set", "let xs = [1, 2]\nxs[0] = 5"),
  ("arithmetic", "el + 1"),
  ("an order", "el < el"),
  (
    "options with a name that isn't one",
    "el.scroll_to({ top: 5, behaviour: \"smooth\" })",
  ),
  (
    "options with a browser's name",
    "KeyboardEvent::new(\"keydown\", { ctrlKey: true })",
  ),
  (
    "options without one they need",
    "el.attach_shadow({ delegates_focus: true })",
  ),
  (
    "options with one of another type",
    "el.scroll_to({ top: \"5\" })",
  ),
  (
    "options that aren't an object",
    "KeyboardEvent::new(\"keydown\", 5)",
  ),
  (
    "a string that isn't one of those it takes",
    "el.scroll_to({ behavior: \"smoth\" })",
  ),
  (
    "a string that isn't one of those, as an argument",
    "document.create_element(\"canvas\").to_blob(f(b) = b)\nel.attach_shadow({ mode: \"opened\" })",
  ),
  (
    "what none of a function's signatures take",
    "el.scroll_to(\"5\", 5)",
  ),
  (
    "a list as each of what a function takes by itself",
    "let xs = [1, 2]\nel.scroll_to(...xs)\nprint(...xs)",
  ),
  (
    "a function for an element that wants what none makes",
    "window.custom_elements.define(\"x-a\", { connected: f(el, kept) = print(kept) })",
  ),
  (
    "a function for an element that's called with something else",
    "window.custom_elements.define(\"x-a\", { attribute_changed: f(el, name: i32) = print(name) })",
  ),
  (
    "what a processor keeps, as another type",
    "use browser::{ audio_worklet }\naudio_worklet.register_processor(\"a\", { start: f() = 0, process: f(a, b, c, n) = { state: \"${n}\" } })",
  ),
  (
    "a processor that gives what isn't sound",
    "use browser::{ audio_worklet }\naudio_worklet.register_processor(\"a\", { process: f(a) = { outputs: a[0] } })",
  ),
  (
    "a number of arguments none of its signatures take",
    "el.scroll_to(1, 2, 3)",
  ),
  (
    "a promise used as what it comes to",
    "print(window.fetch(\"/a\").status)",
  ),
  (
    "a promise's Result used as what's in it",
    "print(window.fetch(\"/a\").await.status)",
  ),
  (
    "any value used as one of a type",
    "let v = Response::new(\"5\").json().await?\nprint(v + 1)\nprint(v.a)",
  ),
  (
    "a test for a type of options",
    "use browser::{ ScrollToOptions }\nprint(el is ScrollToOptions)",
  ),
  ("a constant that isn't there", "print(Element::NODE)"),
  ("a loop over what has no list", "for a in el { print(a) }"),
  (
    "`attempt` with what isn't a function",
    "attempt(URL::new(\"/\"))",
  ),
  ("numbers that don't fit a buffer", "DOMMatrix::new([\"a\"])"),
  (
    "a trait for a browser type",
    "trait Shown { f shown(self); }\nimpl Shown for Element { f shown(self) = 1 }",
  ),
];

const BROWSER: &str = "use browser::{ document, Element, Event, HTMLButtonElement, MouseEvent, KeyboardEvent, Response, URL, DOMMatrix, window, attempt }\nlet el = document.create_element(\"p\")\n";

/// And in what an `extern "js"` block says.
const DECLARATION_MISTAKES: &[(&str, &str)] = &[
  (
    "none: a parameter with a keyword's name",
    "extern \"js\" {\n  f go(root: string, type: string): string\n}\nlet a = go(\"a\", \"b\")",
  ),
  (
    "no such type",
    "extern \"js\" {\n  type A: B { let a: C }\n}",
  ),
  (
    "a parameter without a type",
    "extern \"js\" {\n  type A { f go(self, b) }\n}",
  ),
  (
    "any number, before the last",
    "extern \"js\" {\n  f go(a: ...string, b: string)\n}",
  ),
  (
    "a package, in a file without a project",
    "extern \"js\" from \"pond\" {\n  let depth: i32\n}\nprint(depth)",
  ),
  ("`self` outside a type", "extern \"js\" {\n  f go(self)\n}"),
  (
    "two with one name",
    "extern \"js\" {\n  let a: string\n  let a: number\n}",
  ),
  (
    "a type that inherits from itself",
    "extern \"js\" {\n  type A: B { let a: string }\n  type B: A { let b: string }\n}",
  ),
  (
    "a member twice",
    "extern \"js\" {\n  type A { let a: string; f a(self); f new(): A }\n}",
  ),
  (
    "none: a function with several signatures",
    "extern \"js\" {\n  type A { f go(self); f go(self, b: [Option<string>]); f new(): A; f new(b: string): A }\n}",
  ),
  (
    "options with a method",
    "extern \"js\" {\n  type A = { a?: string; f go(self) }\n}",
  ),
  (
    "`?` in a type that isn't options",
    "extern \"js\" {\n  type A { a?: string }\n}",
  ),
  (
    "strings and a type",
    "extern \"js\" {\n  type A = \"a\" | string\n}",
  ),
  (
    "options in place of a type's parent",
    "extern \"js\" {\n  type A { let a: string }\n  type B: A = { b?: string }\n}",
  ),
  (
    "what a function fills that isn't its parameter",
    "extern \"js\" {\n  type A { f go(self, a: string): Filled<b> }\n}",
  ),
  (
    "a type for a loop with a parameter",
    "extern \"js\" {\n  type A { f for(self, a: string): [string] }\n}",
  ),
];

#[test]
fn browser_error_messages() {
  let config = HumanEmitConfig {
    colors: false,
    file_label: "main.ds".into(),
    summary: true,
    files: Default::default(),
  };
  let mut out = String::new();
  let programs = BROWSER_MISTAKES
    .iter()
    .map(|(name, code)| (name, format!("{BROWSER}{code}\n")))
    .chain(
      DECLARATION_MISTAKES
        .iter()
        .map(|(name, code)| (name, code.to_string())),
    );
  for (name, code) in programs {
    let rendered = match compile::Compiler::new().compile_js_source(&code, &config) {
      Ok(_) => "(compiles)".to_string(),
      Err(errors) => errors,
    };
    out.push_str(&format!("==== {}\n{}\n\n", name, rendered));
  }
  insta::assert_snapshot!(out);
}
