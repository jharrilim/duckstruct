//! MIR built by hand: printed (snapshots) and verified. Lowering will produce these
//! shapes from real programs.

use insta::assert_snapshot;

use super::{ArithOp, CmpOp, FunctionBuilder, Kind, Op, Terminator};

/// `f area(s) { s.w * s.h }` for an object `{ h, w }` (fields sorted by name).
fn area() -> super::Function {
  let mut b = FunctionBuilder::new("f_area__o0", Kind::Number);
  let s = b.param(Kind::Object(0), Some("s"));
  let h = b.emit(Kind::Number, Op::Field(s, 0));
  let w = b.emit(Kind::Number, Op::Field(s, 1));
  let area = b.emit(Kind::Number, Op::Arith(ArithOp::Mul, w, h));
  b.ret(area);
  b.finish()
}

/// `f abs(x) { if x < 0 { 0 - x } else { x } }`: the branches pass their result to a
/// join block's parameter.
fn abs() -> super::Function {
  let mut b = FunctionBuilder::new("f_abs", Kind::Number);
  let x = b.param(Kind::Number, Some("x"));
  let zero = b.emit(Kind::Number, Op::Number(0.0));
  let negative = b.emit(Kind::Bool, Op::Compare(CmpOp::Lt, x, zero));
  let then_bb = b.block();
  let else_bb = b.block();
  let join = b.block();
  let result = b.block_param(join, Kind::Number, None);
  b.branch(negative, (then_bb, vec![]), (else_bb, vec![]));
  b.switch_to(then_bb);
  let flipped = b.emit(Kind::Number, Op::Arith(ArithOp::Sub, zero, x));
  b.jump(join, vec![flipped]);
  b.switch_to(else_bb);
  b.jump(join, vec![x]);
  b.switch_to(join);
  b.ret(result);
  b.finish()
}

/// `f sum(xs) { for x in xs |0| |acc, i| acc + x }`: the loop header takes the index and
/// the accumulator as block parameters.
fn sum() -> super::Function {
  let mut b = FunctionBuilder::new("f_sum__a0", Kind::Number);
  let xs = b.param(Kind::Array(0), Some("xs"));
  let len = b.emit(Kind::Int, Op::ArrayLen(xs));
  let start = b.emit(Kind::Int, Op::Int(0));
  let init = b.emit(Kind::Number, Op::Number(0.0));
  let header = b.block();
  let body = b.block();
  let exit = b.block();
  let i = b.block_param(header, Kind::Int, Some("i"));
  let acc = b.block_param(header, Kind::Number, Some("acc"));
  let result = b.block_param(exit, Kind::Number, None);
  b.jump(header, vec![start, init]);

  b.switch_to(header);
  let more = b.emit(Kind::Bool, Op::IntLt(i, len));
  b.branch(more, (body, vec![]), (exit, vec![acc]));

  b.switch_to(body);
  let x = b.emit(Kind::Number, Op::ArrayGet(xs, i));
  b.name(x, "x");
  let next_acc = b.emit(Kind::Number, Op::Arith(ArithOp::Add, acc, x));
  let one = b.emit(Kind::Int, Op::Int(1));
  let next_i = b.emit(Kind::Int, Op::IntAdd(i, one));
  b.jump(header, vec![next_i, next_acc]);

  b.switch_to(exit);
  b.ret(result);
  b.finish()
}

#[test]
fn print_field_reads() {
  let f = area();
  assert_eq!(super::verify(&f), Ok(()));
  assert_snapshot!(f.to_string());
}

#[test]
fn print_branches_joining_through_a_block_parameter() {
  let f = abs();
  assert_eq!(super::verify(&f), Ok(()));
  assert_snapshot!(f.to_string());
}

#[test]
fn print_a_loop() {
  let f = sum();
  assert_eq!(super::verify(&f), Ok(()));
  assert_snapshot!(f.to_string());
}

fn errors_of(f: &super::Function) -> Vec<String> {
  super::verify(f).expect_err("expected verification errors")
}

fn assert_error(f: &super::Function, expected: &str) {
  let errs = errors_of(f);
  assert!(
    errs.iter().any(|e| e.contains(expected)),
    "expected an error containing {:?}, got {:?}\n{}",
    expected,
    errs,
    f
  );
}

#[test]
fn verify_catches_an_unterminated_block() {
  let mut b = FunctionBuilder::new("f", Kind::Number);
  b.emit(Kind::Number, Op::Number(1.0));
  assert_error(&b.finish(), "bb0 has no terminator");
}

#[test]
fn verify_catches_a_use_its_definition_does_not_dominate() {
  // `y` is defined only on the `then` side but used after the join.
  let mut b = FunctionBuilder::new("f", Kind::Number);
  let c = b.param(Kind::Bool, Some("c"));
  let then_bb = b.block();
  let join = b.block();
  b.branch(c, (then_bb, vec![]), (join, vec![]));
  b.switch_to(then_bb);
  let y = b.emit(Kind::Number, Op::Number(1.0));
  b.jump(join, vec![]);
  b.switch_to(join);
  b.ret(y);
  assert_error(&b.finish(), "doesn't dominate");
}

#[test]
fn verify_catches_wrong_block_arguments() {
  let mut b = FunctionBuilder::new("f", Kind::Number);
  let s = b.emit(Kind::Str, Op::Str("x".to_string()));
  let join = b.block();
  let result = b.block_param(join, Kind::Number, None);
  b.jump(join, vec![s]);
  b.switch_to(join);
  b.ret(result);
  let f = b.finish();
  assert_error(&f, "passes v0 (string) to bb1's v1 (number)");

  let mut b = FunctionBuilder::new("f", Kind::Number);
  let join = b.block();
  let result = b.block_param(join, Kind::Number, None);
  b.jump(join, vec![]);
  b.switch_to(join);
  b.ret(result);
  assert_error(&b.finish(), "passes 0 values to bb1, which takes 1");
}

#[test]
fn verify_catches_operand_kinds() {
  let mut b = FunctionBuilder::new("f", Kind::Number);
  let s = b.emit(Kind::Str, Op::Str("x".to_string()));
  let n = b.emit(Kind::Number, Op::Arith(ArithOp::Add, s, s));
  b.ret(n);
  assert_error(&b.finish(), "needs a number");

  let mut b = FunctionBuilder::new("f", Kind::Number);
  let n = b.emit(Kind::Number, Op::Number(1.0));
  b.terminate(Terminator::Branch {
    cond: n,
    then: super::Target {
      block: super::BlockId(0),
      args: vec![],
    },
    otherwise: super::Target {
      block: super::BlockId(0),
      args: vec![],
    },
  });
  let errs = errors_of(&b.finish());
  assert!(
    errs.iter().any(|e| e.contains("isn't a bool")),
    "{:?}",
    errs
  );
  assert!(
    errs.iter().any(|e| e.contains("jumps to the entry block")),
    "{:?}",
    errs
  );
}

#[test]
fn verify_catches_values_of_another_layout() {
  // To LLVM every array is a pointer and a length, and every task a pointer, whatever they
  // hold: only the kinds say that these aren't what they're used as.
  let mut tycheck = tycheck::TyCheck::new(hir::lower(
    ast::Root::cast(parser::parse("1").syntax()).expect("cast root"),
  ));
  tycheck.infer_with_modules(None, None, None, None);
  let generator = crate::llvm::LlvmGenerator::new(&tycheck);
  let numbers = generator.intern_array(Some(Kind::Number));
  let strings = Kind::Array(generator.intern_array(Some(Kind::Str)));
  let nothing = Kind::Array(generator.intern_array(None));
  let task = Kind::Task(generator.intern_task(Kind::Str));
  let errors = |ret: Kind, build: &dyn Fn(&mut FunctionBuilder) -> super::Var| {
    let mut b = FunctionBuilder::new("main", ret);
    let v = build(&mut b);
    b.ret(v);
    let program = super::Program {
      lent: Default::default(),
      globals: Vec::new(),
      functions: Vec::new(),
      main: b.finish(),
      source_names: Default::default(),
      c_functions: Default::default(),
      exported: Default::default(),
      files: Vec::new(),
      main_file: None,
    };
    super::verify_program(&program, &generator)
  };

  let pushed = errors(Kind::Array(numbers), &|b| {
    let xs = b.emit(Kind::Array(numbers), Op::Zero);
    let s = b.emit(Kind::Str, Op::Str("a".to_string()));
    b.emit(Kind::Array(numbers), Op::ArrayPush(xs, s))
  });
  assert!(pushed.is_err_and(|e| e.contains("for element")));
  let returned = errors(Kind::Array(numbers), &|b| b.emit(strings, Op::Zero));
  assert!(returned.is_err_and(|e| e.contains("from a function returning")));
  let awaited = errors(Kind::Number, &|b| {
    let t = b.emit(task, Op::Zero);
    b.emit(Kind::Number, Op::AwaitBlocking(t))
  });
  assert!(awaited.is_err_and(|e| e.contains("for the result")));
  // `[]` goes where any array does.
  assert_eq!(
    errors(Kind::Array(numbers), &|b| b.emit(nothing, Op::Zero)),
    Ok(())
  );
}

/// `source` lowered to MIR, with the stdlib's externals (`print`, ...) available.
fn mir_for(source: &str) -> String {
  use duckstruct_std::{
    external_functions_for_backend, external_signatures_for_backend, globals_for_backend, Backend,
  };

  let parse = parser::parse(source);
  assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
  let ast = ast::Root::cast(parse.syntax()).expect("cast root");
  let mut tycheck = tycheck::TyCheck::new(hir::lower(ast));
  tycheck.infer_with_modules(
    None,
    Some(&globals_for_backend(Backend::Llvm)),
    Some(&external_signatures_for_backend(Backend::Llvm)),
    Some(duckstruct_std::PRIMITIVE_METHODS),
  );
  assert!(
    !tycheck.diagnostics.has_errors(),
    "tycheck errors: {:?}",
    tycheck.diagnostics.items()
  );
  let generator = crate::llvm::LlvmGenerator::new(&tycheck)
    .with_external_functions(external_functions_for_backend(Backend::Llvm));
  let program = super::lower_program(&generator).expect("lowering");
  super::verify_program(&program, &generator).expect("verifying");
  program.to_string()
}

#[test]
fn lower_recursion_with_a_version_per_argument_kind() {
  // Annotated parameters keep these from being evaluated at compile time. `fib(n - 1)`
  // inside `fib` calls the version being lowered; `show` gets a version per argument kind.
  assert_snapshot!(mir_for(
    "f fib(n: number) { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }
f show(x) { print(x) }
show(fib(10))
show(\"duck\")"
  ));
}

#[test]
fn lower_short_circuits_and_globals() {
  // `limit` is a literal global; `label` is computed in `main`, from a loop that isn't worked
  // out while compiling. `&&` only evaluates its right side when the left is true: the join
  // block takes whichever decided it.
  assert_snapshot!(mir_for(
    "let limit = 10
let label = \"n=\" + (while false |1| |n| n + 1)
f check(n: number) { n > 0 && n < limit }
print(check(5))
print(label)"
  ));
}

#[test]
fn lower_a_recursive_string_function() {
  // The recursive call is to the string version being lowered. (The call in `main` is
  // evaluated at compile time.)
  assert_snapshot!(mir_for(
    "f repeat(s: string, n: number) { if n < 1 { \"\" } else { s + repeat(s, n - 1) } }
print(repeat(\"ab\", 3))"
  ));
}

#[test]
fn lower_objects_arrays_and_a_loop() {
  // The loop keeps its index and accumulator as block parameters; `where` skips to the step
  // block with the accumulator unchanged. Object fields are laid out sorted by name, in
  // `corner_at`, as `p` is known and so never made.
  assert_snapshot!(mir_for(
    "f total(xs: [number]) { for x in xs where x > 1 |0| |acc, i| acc + x }
f corner(p: { x: number, y: number }) { p.x + p.y }
f corner_at(y: number) { corner({ y, x: 1 }) }
let p = { y: 2, x: 1 }
print(total([1, 2, 3].push(4)))
print(corner(p))"
  ));
}

#[test]
fn lower_a_loop_over_a_range() {
  // The range is counted, not made into an array; the counter stays an integer where it's an
  // index; and the array the loop gives is made its whole size, then written in place.
  assert_snapshot!(mir_for(
    "f differences(xs) { for i in 1..xs.length() { xs[i] - xs[i - 1] } }\n\
     f show(n) { print(differences([n, n * 2, n * 4]).length()) }\n\
     show(1)"
  ));
}

#[test]
fn lower_a_closure() {
  // `add` captures `n`: the function value holds it, and the closure's version takes it as
  // a first parameter and reads it back out.
  assert_snapshot!(mir_for(
    "f apply(g, x: number) { g(x) }
f show(n: number) { let add = f(x) = x + n; print(apply(add, 1)) }"
  ));
}

/// `source` lowered to MIR with lookups shared and reference counting inserted, every function
/// verified.
fn mir_rc_for(source: &str) -> String {
  with_mir(source, |program, generator| {
    super::loop_recursion(program);
    super::merge_loops(program, false);
    super::stream_splits(program, false);
    super::keep_last(program);
    super::make_room(program);
    super::check_ahead(program);
    super::check_after(program);
    super::choose_arms(program);
    super::share_lookups(program);
    super::insert_rc_program(program, generator);
    super::verify_program(program, generator).expect("verifying");
    program.to_string()
  })
}

/// What `then` gives for `source` lowered to MIR.
fn with_mir<T>(
  source: &str,
  then: impl FnOnce(&mut super::Program, &crate::llvm::LlvmGenerator) -> T,
) -> T {
  use duckstruct_std::{
    external_functions_for_backend, external_signatures_for_backend, globals_for_backend, Backend,
  };
  let parse = parser::parse(source);
  let ast = ast::Root::cast(parse.syntax()).expect("cast root");
  let mut tycheck = tycheck::TyCheck::new(hir::lower(ast));
  tycheck.infer_with_modules(
    None,
    Some(&globals_for_backend(Backend::Llvm)),
    Some(&external_signatures_for_backend(Backend::Llvm)),
    Some(duckstruct_std::PRIMITIVE_METHODS),
  );
  let generator = crate::llvm::LlvmGenerator::new(&tycheck)
    .with_external_functions(external_functions_for_backend(Backend::Llvm));
  let mut program = super::lower_program(&generator).expect("lowering");
  then(&mut program, &generator)
}

#[test]
fn ownership_moves_last_uses_and_drops_borrowed_ones() {
  // `greet` only reads `name` (the right side of `+`), so it borrows it, and so does
  // `show`, which only passes it to `greet`: neither drops it, its caller does. `g` is
  // moved into the second `+` (its left side, updated in place); the strings `+` builds
  // are dropped once printed.
  assert_snapshot!(mir_rc_for(
    "f greet(name: string) { \"hello \" + name }
f show(name: string) { let g = greet(name); print(g); print(g + \"!\") }"
  ));
}

#[test]
fn ownership_infers_borrowed_parameters() {
  // `count` only reads `xs` and passes it to itself, so it borrows it (the recursion is
  // settled by a fixpoint). `keep` returns `s` and `grow` pushes onto `xs`, so they own
  // theirs. `show` borrows `xs` for `count` and moves it into `grow` (its last use),
  // so it owns `xs`; it moves `s` into `keep`, so it owns `s` too.
  assert_snapshot!(mir_rc_for(
    "f count(xs, n) { if n == 0 { 0 } else { xs.length() + count(xs, n - 1) } }
f keep(s: string) { s }
f grow(xs) { xs.push(\"!\") }
f show(s: string, xs: [string], n: number) { print(count(xs, n)); print(keep(s)); print(grow(xs).length()) }"
  ));
}

#[test]
fn ownership_reads_the_fields_an_update_takes_first() {
  // Both arrays are read out of `m`, which is then dropped, before either is pushed to, so
  // each push has the only reference. `n`, read after them, doesn't keep `m` either.
  assert_snapshot!(mir_rc_for(
    "struct Made { a: [i32], b: [i32], n: i32 }
f go(n: i32) = for i in 0..n |Made { a: [], b: [], n: 0 }| |m| {
  Made { a: m.a.push(i), b: m.b.push(i), n: m.n }
}
f show(n: i32) { print(go(n).a.length()) }"
  ));
}

#[test]
fn ownership_reads_fields_first_only_where_they_are_needed() {
  // Read in both branches of the inner `if`, `a` is read once, ahead of it, and not where
  // `m` is given back whole. It's `dup`ed for the push, as its length is asked for after.
  assert_snapshot!(mir_rc_for(
    "struct Made { a: [i32], b: [i32] }
f step(m: Made, whole: boolean, i: i32): Made {
  if whole { m } else {
    let a = if i == 0 { m.a.push(i) } else { m.a }
    Made { a: a, b: m.b.push(m.a.length() as i32) }
  }
}
f show(xs: [i32], whole: boolean, i: i32) { print(step(Made { a: xs, b: xs }, whole, i).a.length()) }"
  ));
}

#[test]
fn ownership_leaves_an_object_whose_fields_are_only_read() {
  // Nothing is updated, so there's nothing to gain: `m` stays borrowed.
  assert_snapshot!(mir_rc_for(
    "struct Made { a: [i32], b: [i32] }
f total(m: Made) { m.a.length() + m.b.length() + m.a.length() }
f show(xs: [i32]) { print(total(Made { a: xs, b: xs })) }"
  ));
}

#[test]
fn ownership_drops_on_the_branch_that_does_not_use_a_value() {
  // `a` is only used when `c` is true and `b` only when it's false: each is dropped at the
  // start of the other branch.
  assert_snapshot!(mir_rc_for(
    "f pick(c: boolean, a: string, b: string) { if c { a } else { b } }"
  ));
}

#[test]
fn ownership_in_a_loop() {
  // `join` only reads its array, so the parameter is borrowed: `show` keeps the array and
  // drops it after the call. Inside, each element read
  // out of it is dup'ed; `+` only reads the accumulator and the element, so both are
  // dropped after it and the new string moves on to the next iteration; the side of
  // `where` that skips (a block of its own) drops the element.
  assert_snapshot!(mir_rc_for(
    "f join(words) { for w in words where w != \"b\" |\"\"| |acc, i| acc + w }
f show(s: string) { print(join([s, \"b\"])) }"
  ));
}

#[test]
fn ownership_of_a_closure_holding_a_string() {
  // The closure is built once, moving `s` into it; each call goes through `greet`
  // (the type checker records calls through variables holding computed function values).
  // The closure's version takes the captures as its first parameter and only reads them, so it borrows them. Nothing
  // else is done with the closure, so it doesn't own `s`: `show` only borrows that from its caller too.
  assert_snapshot!(mir_rc_for(
    "f show(s: string) { let greet = f(n) = s + \"!\"; print(greet(1)); print(greet(2)) }"
  ));
}

#[test]
fn a_function_value_only_owns_what_it_captured_if_its_kept() {
  // What's counted up or down in `g`, which makes a function that has `xs`.
  let counted = |g: &str| {
    let mir = mir_rc_for(&format!(
      "f all(xs: [string], test: f(string): boolean): boolean = for x in xs |true| |ok| ok && test(x)
f twice(n: i32, h: f(i32): i32): i32 = h(h(n))
f more(xs: [string], h: f(): i32): i32 = xs.push(\"x\").length() as i32 + h()
{g}"
    ));
    let from = mir.find("fn f_g__").expect("a version of `g`");
    let of_g = &mir[from..from + mir[from..].find("\n}").expect("its end")];
    let counts = of_g.lines().map(str::trim);
    let counts = counts.filter(|l| l.starts_with("dup") || l.starts_with("drop"));
    counts.collect::<Vec<_>>().join(", ")
  };
  let taking = |body: &str| counted(&format!("f g(xs: [string], n: i32) = {body}"));
  // Given to a function that only calls it, by itself or in another.
  assert_eq!(taking("all(xs, f(x) = x == xs[n])"), "");
  assert_eq!(
    taking("{ let h = f(i: i32) = i + xs.length() as i32; twice(n, f(i) = h(i) + h(n)) }"),
    ""
  );
  // An array of its own is held until the function's been called.
  assert_eq!(
    taking("{ let ys = [\"${n}\"]; all(xs, f(x) = x == ys[0]) }"),
    "drop v3"
  );
  // What's changed while the function has it is copied, so it's counted for that.
  assert_eq!(
    taking("more(xs, f() = xs.length() as i32)"),
    "dup v0, drop v0"
  );
  // Kept: given back, or put in an array.
  assert_eq!(taking("(f(i: i32) = xs[i + n])"), "");
  let kept = taking("{ let h = f(i: i32) = xs[i + n]; let hs = [h, h]; hs[n](n) }");
  assert!(kept.starts_with("dup v2, "), "{kept}");
}

#[test]
fn lower_a_call_to_a_function_chosen_at_runtime() {
  // `g` is a union of `inc` and `dec`: each side of the `if` is put into it, and calling it
  // switches on the tag, with a direct call to each function's version.
  assert_snapshot!(mir_rc_for(
    "f inc(x) { x + 1 }
f dec(x) { x - 1 }
f show(c: boolean) { let g = if c { inc } else { dec }; print(g(1)) }"
  ));
}

#[test]
fn lower_known_values_to_constants() {
  // Everything here is worked out while compiling, so `main` only prints constants.
  assert_snapshot!(mir_for(
    "let name = \"duck\"
let n = 7
print(\"hello, \" + name)
print(\"${n} ${name}s\")
print(name.to_uppercase())
print(n == 7)
let doubled = for x in [1, 2, 3] x * 2
print(doubled[1])
let o = { tag: name + \"!\" }
print(o.tag)"
  ));
}

#[test]
fn lower_keeps_what_a_known_value_does_on_the_way() {
  // The results are known, but `side()` prints.
  assert_snapshot!(mir_for(
    "f side() { print(\"side\"); \"lit\" }
print(side() + \"!\")
print(if side() == \"lit\" { \"yes\" } else { \"no\" })"
  ));
}

#[test]
fn lower_no_global_that_nothing_reads() {
  // Every use of `words` is replaced by what it's known to be: its value isn't made. Making
  // `noisy`'s prints, so it's made all the same, though nothing reads it either.
  let mir = mir_for(
    "let words = \"a b c\".split(\" \")
let noisy = { print(\"made\"); [1] }
print(words.length())",
  );
  assert!(!mir.contains("words"), "{}", mir);
  assert!(mir.contains("store_global noisy"), "{}", mir);
}

/// The map operations in the function of `source` whose name has `name` in it, in the order of
/// its blocks, which isn't always the one they run in.
fn map_operations(source: &str, name: &str) -> Vec<String> {
  let text = mir_rc_for(source);
  let start = text
    .lines()
    .position(|l| l.contains(name) && l.contains('(') && !l.starts_with(' '))
    .unwrap_or_else(|| panic!("no function {} in\n{}", name, text));
  let body = text.lines().skip(start + 1).take_while(|l| *l != "}");
  body
    .filter_map(|l| l.split_once("map."))
    .map(|(_, op)| op.split(' ').next().unwrap_or(op).to_string())
    .collect()
}

#[test]
fn a_key_looked_up_and_set_is_found_once() {
  assert_snapshot!(mir_rc_for(
    "f count(m: Map<string, i32>, key: string) = m.set(key, m.get_or(key, 0) + 1)"
  ));
}

#[test]
fn a_key_is_found_once_through_a_field_and_in_an_update() {
  let field = "struct Held { counts: Map<i64, i32>, seen: i32 }
f hold(h: Held, i: i64) =
  Held { counts: h.counts.set(i % 10, h.counts.get_or(i % 10, 0) + 1), seen: h.seen + 1 }";
  assert_eq!(
    map_operations(field, "hold"),
    ["hash", "find_hashed", "value_at", "set_at"]
  );
  let update = "f add(m: Map<string, [i32]>, key: string, x: i32) =
  m.update(key, [], f(xs) = xs.push(x))";
  assert_snapshot!(mir_rc_for(update));
}

#[test]
fn lookups_that_may_differ_are_kept() {
  // Another key, a map changed since, and one looked up on only one of the ways there.
  let other = "f put(m: Map<string, i32>, a: string, b: string) = m.set(b, m.get_or(a, 0))";
  assert_eq!(map_operations(other, "put"), ["find", "value_at", "set"]);
  let changed = "f put(m: Map<string, i32>, a: string, b: string) = {
  let had = m.get_or(a, 0)
  m.remove(b).set(a, had)
}";
  assert_eq!(
    map_operations(changed, "put"),
    ["find", "value_at", "remove", "set"]
  );
  let sometimes = "f put(m: Map<string, i32>, a: string, look: boolean) = {
  let had = if look { m.get_or(a, 100) } else { 1 }
  m.set(a, had)
}";
  assert_eq!(
    map_operations(sometimes, "put"),
    ["find", "set", "value_at"]
  );
}

/// How many calls of itself `source`'s function `sum` is left with.
fn calls_of_sum(source: &str) -> usize {
  let text = mir_rc_for(source);
  let body = text
    .split("fn f_sum__")
    .nth(1)
    .unwrap_or_else(|| panic!("no `sum` in {}", text));
  let body = body.split("\n}").next().expect("its end");
  // (Not those made before stopping for a total that overflows.)
  let blocks = body.split("\nbb").filter(|b| !b.contains("fail "));
  blocks.map(|b| b.matches("call f_sum__").count()).sum()
}

#[test]
fn recursion_that_adds_up_is_a_loop() {
  for (left, source) in [
    (
      1,
      "f sum(n: i32): i64 = if n < 2 { n as i64 } else { sum(n - 1) + sum(n - 2) }",
    ),
    (
      0,
      "f sum(n: i32): i32 = if n == 0 { 0 } else { sum(n - 1) + 1 }",
    ),
    (
      0,
      "f sum(n: u8): u8 = if n == 0 { 0u8 } else { n + sum(n - 1) }",
    ),
  ] {
    let source = format!(
      "{}\nf g(n: i32) {{ sum(n as {}) }}",
      source,
      if source.contains("n: u8") {
        "u8"
      } else {
        "i32"
      }
    );
    assert_eq!(calls_of_sum(&source), left, "{}", source);
  }
}

/// An async function that ends by waiting for itself starts again, and one that has something left
/// to do after that doesn't.
#[test]
fn an_async_function_that_ends_with_itself_is_a_loop() {
  let calls_itself = |body: &str| {
    let source = format!("f go(n: number, most: number, one: Task<number>): Task<number> = {body}");
    with_mir(&source, |program, _| {
      super::loop_awaits(program);
      let go = |f: &&super::Function| f.name.starts_with("f_go") && f.coroutine;
      let go = program.functions.iter().find(go).expect("go");
      let insts = go.blocks.iter().flat_map(|b| &b.insts);
      insts
        .filter(|i| matches!(&i.op, Op::Call { func, .. } if *func == go.name))
        .count()
    })
  };
  let table = [
    ("if n > most { n } else { go(n + one.await, most, one).await }", 0),
    ("{ let m = one.await; if m > most { m } else if m == 2 { go(m + 2, most, one).await } else { go(m + 1, most, one).await } }", 0),
    ("if n > most { n } else { 1 + go(n + one.await, most, one).await }", 1),
    ("if n > most { n } else { let m = go(n + one.await, most, one).await; print(m); m }", 1),
    ("if n > most { n } else { go(go(n + one.await, most, one).await, most, one).await }", 1),
  ];
  for (body, calls) in table {
    assert_eq!(calls_itself(body), calls, "{body}");
  }
}

/// (Nor is it one if it might overflow at two places: the programs `recursion_overflow_branches`
/// and `recursion_overflow_twice`, as there are no places here.)
#[test]
fn recursion_that_may_add_less_than_0_is_left() {
  for (left, source) in [
    // What's added, and what the last call gives.
    (
      1,
      "f sum(n: i32): i32 = if n == 0 { 0 } else { n + sum(n - 1) }",
    ),
    (
      1,
      "f sum(n: i32): i32 = if n == 0 { -1 } else { 1 + sum(n - 1) }",
    ),
    // Not a sum with the call's result, or not only one.
    (
      1,
      "f sum(n: i32): i32 = if n == 0 { 9 } else { sum(n - 1) - 1 }",
    ),
    (
      1,
      "f sum(n: i32): i32 = if n == 0 { 1 } else { let r = sum(n - 1); r + r }",
    ),
    (
      1,
      "f sum(n: i32): i32 = if n == 0 { 1 } else { let r = sum(n - 1); print(r); 1 + r }",
    ),
  ] {
    let source = format!("{}\nf g(n: i32) {{ sum(n) }}", source);
    assert_eq!(calls_of_sum(&source), left, "{}", source);
  }
}

/// Loops over the pieces of a string: whether the array of them is still made (`split`), and
/// whether they're counted first (`count`).
#[test]
fn pieces_one_loop_reads_are_cut_as_it_comes_to_them() {
  for (split, count, body) in [
    (
      false,
      false,
      r#"for p in t.split(",") |0| |acc| acc + p.length()"#,
    ),
    (
      false,
      false,
      r#"{ let ps = t.split("ab"); for p in ps |0| |acc, i| acc + p.length() * i }"#,
    ),
    // An array's made with room for one of each, and here how many there are is asked.
    (false, true, r#"for p in t.split(",") { p.length() }"#),
    (
      false,
      true,
      r#"{ let ps = t.split(","); for p in ps |ps.length()| |acc| acc + p.length() }"#,
    ),
    // Characters, and what isn't known not to be.
    (
      true,
      false,
      r#"for p in t.split("") |0| |acc| acc + p.length()"#,
    ),
    (
      true,
      false,
      r#"for p in t.split(t) |0| |acc| acc + p.length()"#,
    ),
    // Read twice, by two loops, or by one that's run again.
    (
      true,
      false,
      r#"{ let ps = t.split(","); for p in ps |ps[0].length()| |acc| acc + p.length() }"#,
    ),
    (
      true,
      false,
      r#"{ let ps = t.split(","); let n = for p in ps |0| |acc| acc + p.length(); for p in ps |n| |acc| acc + p.length() }"#,
    ),
    (
      true,
      false,
      r#"{ let ps = t.split(","); for i in 0..n |0| |all| for p in ps |all| |acc| acc + p.length() }"#,
    ),
    // Kept.
    (
      true,
      false,
      r#"{ let ps = t.split(","); let n = for p in ps |0| |acc| acc + p.length(); ps }"#,
    ),
  ] {
    let source = format!(
      "f go(t: string, n: i32) = {}\nf g(t: string, n: i32) {{ go(t, n) }}",
      body
    );
    let text = mir_rc_for(&source);
    assert!(text.contains("fn f_go__"), "no `go` in {}", text);
    assert_eq!(text.contains("str.split"), split, "{}\n{}", body, text);
    assert_eq!(text.contains("split_piece"), !split, "{}\n{}", body, text);
    assert_eq!(text.contains("split_count"), count, "{}\n{}", body, text);
  }
}

/// Loops, each reading the array that the one before makes: how many arrays are left.
#[test]
fn a_loop_that_feeds_another_is_one_with_it() {
  for (arrays, body) in [
    // Neither can print or stop.
    (0, "{ let ys = for x in xs { x * 2.0 }; for y in ys |0.0| |a| a + y }"),
    (0, "for y in (for x in xs { x * 2.0 }) |0.0| |a| a + y"),
    (0, "{ let ys = for x in xs { x * 2.0 }; let zs = for y in ys { y + 1.0 }; for z in zs |0.0| |a| a + z }"),
    (1, "{ let ys = for x in xs { x * 2.0 }; for y in ys { y + 1.0 } }"),
    (0, "{ let ys = for x in xs { x * 2.0 }; for y in ys |0.0| |a| a + y / ys.length() as f64 }"),
    // The second stops, prints or leaves early, with the first doing nothing but make elements.
    (0, "{ let ys = for x in xs { x * 2.0 }; for y in ys |n| |a| a + 1 }"),
    (0, "{ let ys = for x in xs { x * 2.0 }; for y in ys { print(y) } 0 }"),
    (0, "{ let ys = for x in xs { x * 2.0 }; for y in ys |0| |a| if y > 3.0 { break a } else { 1 } }"),
    (0, "{ let ys = for x in xs { x * 2.0 }; print(n); for y in ys |0.0| |a| a + y }"),
    // The first may stop, and the second does nothing that shows.
    (0, "{ let ys = for x in xs { n + 1 }; for y in ys |0| |a| if a > y { a } else { y } }"),
    // The second may stop or leave before it, and runs the rest of the first if it does.
    (0, "{ let ys = for x in xs { n + 1 }; for y in ys |0| |a| a + y }"),
    (0, "{ let ys = for x in xs { print(x); n }; for y in ys |0| |a| a + y }"),
    (0, "{ let ys = for x in xs { n + 1 }; for y in ys |0| |a| if y > 3 { break a } else { y } }"),
    // It would print before it, or stop in a function it calls.
    (1, "{ let ys = for x in xs { n + 1 }; for y in ys { print(y) } 0 }"),
    (1, "{ let ys = for x in xs { n + 1 }; for y in ys |0| |a| twice(a) }"),
    (1, "{ let ys = for x in xs { n + 1 }; print(n); for y in ys |0| |a| if a > y { a } else { y } }"),
    // The first prints.
    (0, "{ let ys = for x in xs { print(x); x }; for y in ys |0.0| |a| a + y }"),
    (1, "{ let ys = for x in xs { print(x); x }; for y in ys { print(y) } 0 }"),
    // The first may never end.
    (1, "{ let ys = for x in xs { while s > 1.0 |x| |s| s / 2.0 }; for y in ys { print(y) } 0 }"),
    // Read twice, by two loops, by one that's run again, or kept.
    (1, "{ let ys = for x in xs { x * 2.0 }; for y in ys |ys[0]| |a| a + y }"),
    (1, "{ let ys = for x in xs { x * 2.0 }; let b = for y in ys |0.0| |a| a + y; for y in ys |b| |a| a + y }"),
    (1, "{ let ys = for x in xs { x * 2.0 }; for i in 0..n |0.0| |all| for y in ys |all| |a| a + y }"),
    (1, "{ let ys = for x in xs { x * 2.0 }; let b = for y in ys |0.0| |a| a + y; ys }"),
    // How long an array for a range is isn't always where it ends.
    (0, "{ let ys = for i in 0..n { i as f64 }; for y in ys |0.0| |a| a + y }"),
    (1, "{ let ys = for i in 0..n { i as f64 }; for y in ys |0.0| |a| a + y / ys.length() as f64 }"),
    // The first chooses which it makes one for, written either way.
    (0, "{ let ys = for x in xs where x > 1.0 { x * 2.0 }; for y in ys |0.0| |a| a + y }"),
    (0, "for y in (for x in xs |[]| |all| if x > 1.0 { all.push(x) } else { all }) |0.0| |a| a + y"),
    (0, "{ let ys = for x in xs where x > 1.0 { n + 1 }; for y in ys |0| |a| a + y }"),
    (0, "{ let ys = for x in xs where x > 1.0 { x }; let zs = for y in ys { y * 2.0 }; for z in zs |0.0| |a| a + z }"),
    (1, "{ let ys = for x in xs where x > 1.0 { x }; for y in ys { y * 2.0 } }"),
    // How many it chose is known once the second's done, and not before.
    (0, "{ let ys = for x in xs where x > 1.0 { x }; let t = for y in ys |0.0| |a| a + y; t / ys.length() as f64 }"),
    (0, "{ let ys = for x in xs where x > 1.0 { x }; for y in ys |0.0| |a, i| a + y / i as f64 }"),
    (1, "{ let ys = for x in xs where x > 1.0 { x }; for y in ys |0.0| |a| a + y / ys.length() as f64 }"),
    (1, "{ let ys = for x in xs where x > 1.0 { x }; let t = for y in ys |0.0| |a| if y > 9.0 { break a } else { y }; t / ys.length() as f64 }"),
    // Read by a loop with nothing between what it does and going round again.
    (0, "(for x in xs where x > 1.0 { n }).to_bytes()"),
    // It may put in two, or be left early.
    (1, "for y in (for x in xs |[]| |all| all.push(x).push(x)) |0.0| |a| a + y"),
    (1, "{ let ys = for x in xs { if x > 9.0 { break } x }; for y in ys |0.0| |a| a + y }"),
  ] {
    let source = format!(
      "f twice(n: i32) {{ n * 2 }}\nf go(xs: [f64], n: i32) = {}\nf g(xs: [f64], n: i32) {{ go(xs, n) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    // (Lowering leaves an empty one that nothing reads for a `|[]|`.)
    let empty = go.lines().filter(|l| l.ends_with(" []")).filter(|l| {
      let name = l.trim().split(&[':', ' '][..]).next().unwrap_or_default();
      let used = go.lines().filter(|l| !l.trim().starts_with("drop "));
      let words = used.flat_map(|l| l.split(|c: char| !c.is_alphanumeric()));
      words.filter(|w| *w == name).count() > 1
    });
    let made = go.matches("= reserve ").count() + empty.count();
    assert_eq!(made, arrays, "{}\n{}", body, go);
  }
}

/// Loops with a counter: whether each is made twice, one of them with no overflow checks.
#[test]
fn a_counter_is_asked_about_ahead_of_its_loop() {
  let mut later = Vec::new();
  for (twice, body) in [
    // Passed on, or with a constant added, either way round, and more than once.
    (true, "for x in xs |0| |c| if x > 1.0 { c + 1 } else { c }"),
    (true, "for x in xs |n| |c| if x > 1.0 { 3 + c } else { c }"),
    (true, "for x in xs |n| |c| if x > 1.0 { c + 1 + 2 } else { c }"),
    (true, "for i in n..50 |0| |c| if i > 7 { c + 1 } else { c }"),
    (true, "for x in xs |0i64| |c| c + 1i64"),
    // Set to something from before the loop, or a constant.
    (true, "for x in xs |0| |c| if x > 1.0 { c + 1 } else { 0 }"),
    (true, "for x in xs |0| |c| if x > 1.0 { c + 1 } else { n }"),
    // In an object, and one from another.
    (true, "{ let e = for x in xs |{ a: n, b: 0 }| |s| if x > 1.0 { { a: s.a + 1, b: s.b } } else { { a: s.a, b: s.b + 1 } }; e.a }"),
    (true, "{ let e = for x in xs |{ a: n, b: 0 }| |s| { a: s.b + 1, b: s.a + 2 }; e.a }"),
    (true, "{ let e = for x in xs |{ it: { a: n }, b: 0.0 }| |s| { it: { a: s.it.a + 1 }, b: x }; e.it.a }"),
    // Left early, or stopped by something else.
    (true, "for x in xs |0| |c| if x > 9.0 { break c } else { c + 1 }"),
    (true, "for x in xs |0| |c| if xs[c] > 9.0 { c + 1 } else { c }"),
    // Less, by something that isn't known, by more each time, or by what's most of an `i32`.
    (false, "for x in xs |0| |c| c - 1"),
    (false, "for x in xs |0| |c| c + -1"),
    (false, "for x in xs |0| |c| c + n"),
    (false, "for x in xs |1| |c| c + c"),
    (false, "for x in xs |0| |c| c + 2000000000"),
    // Another check is left.
    (false, "for x in xs |{ a: 0, b: 1 }| |s| { a: s.a + 1, b: s.b * n }"),
    // It has no rounds to know of, or makes a string each time.
    (false, "{ let e = while s.x < 9.0 |{ x: xs[0], c: 0 }| |s| { x: s.x * 2.0, c: s.c + 1 }; e.c }"),
    (false, "{ let e = for x in xs |{ t: \"\", c: 0 }| |s| { t: s.t + x, c: s.c + 1 }; e.c }"),
    // No checks to take out.
    (false, "for x in xs |0.0| |c| c + x"),
  ] {
    let source = format!(
      "f go(xs: [f64], n: i32) = {}\nf g(xs: [f64], n: i32) {{ go(xs, n) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    // (One that's asked about after, in place of that, has a loop around it too.)
    if go.contains("= int 1024") {
      assert!(!twice, "{}\n{}", body, go);
      later.push(body);
      continue;
    }
    let loops = go.matches("= int_lt ").count();
    let made = if body.contains("while") { 0 } else { 1 };
    assert_eq!(loops, made + twice as usize, "{}\n{}", body, go);
    if twice {
      // As many checks as before, in the loop that has them.
      let sums = go.matches("= add ").count();
      assert_eq!(sums, 2 * go.matches("add_ok ").count(), "{}\n{}", body, go);
    }
  }
  let sums = ["c - 1", "c + -1", "c + n", "c + 2000000000"];
  assert_eq!(later, sums.map(|s| format!("for x in xs |0| |c| {}", s)));
}

/// Loops that call a function: whether each is made twice, with what the function does in place of the
/// call in one of them. A function that calls others is looked into, if those are small too.
#[test]
fn small_functions_that_call_others_go_in_a_loops_place() {
  let functions = "f half(x: f64): f64 = x / 2.0
    f quarter(x: f64): f64 = half(half(x))
    f bent(x: f64): f64 = if x > 1.0 { quarter(x) } else { half(x) }
    f deepest(x: f64): f64 = bent(quarter(x))
    f above(x: f64): boolean = quarter(x) > 1.0
    f down(x: f64): f64 = if x > 1.0 { down(half(x)) } else { x }
    f written(x: f64): f64 = { print(x); half(x) }
    f onward(x: f64): f64 = written(x) + 1.0";
  for (twice, body) in [
    (true, "for i in 0..n { half(xs[i + m]) }"),
    (true, "for i in 0..n { quarter(xs[i + m]) }"),
    (true, "for i in 0..n { deepest(xs[i + m]) }"),
    (true, "for x in xs |0| |c| if above(x) { c + 1 } else { c }"),
    // It calls itself, or does something else.
    (false, "for i in 0..n { down(xs[i + m]) }"),
    (false, "for i in 0..n { half(down(xs[i + m])) }"),
    (false, "for i in 0..n { onward(xs[i + m]) }"),
  ] {
    let source = format!(
      "{functions}\nf go(xs: [f64], n: i32, m: i32) = {body}\nf g(xs: [f64], n: i32, m: i32) {{ go(xs, n, m) }}"
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    // (A loop starts with a block given an `int` that asks if it's below the limit.)
    let lines: Vec<&str> = go.lines().collect();
    let starts =
      |w: &&[&str]| w[0].starts_with("bb") && w[0].contains(": int") && w[1].contains("= int_lt ");
    let loops = lines.windows(2).filter(starts).count();
    assert_eq!(loops, 1 + twice as usize, "{}\n{}", body, go);
    // Only the loop there was calls it.
    let calls = go.matches("= call f_").count();
    let in_loop = body.matches("half(").count() + body.matches("down(").count();
    assert_eq!(calls, in_loop.max(1), "{}\n{}", body, go);
  }
}

/// Loops with sums of the index: whether each is made twice, one of them with no overflow checks.
#[test]
fn a_sum_of_the_index_is_asked_about_ahead_of_its_loop() {
  let mut later = Vec::new();
  for (twice, body) in [
    (true, "for i in 0..n |0.0| |c| c + xs[i + n]"),
    (true, "for i in n..90 |0.0| |c| c + xs[i * n + 3]"),
    (true, "for i in 0..n |0.0| |c| c + xs[(i * i) / 2 + 1]"),
    // One that only goes down, and one in only some rounds.
    (true, "for i in 0..n |0.0| |c| c + xs[n - i - 1]"),
    (
      true,
      "for i in 0..n |0.0| |c| if i > 0 { c + xs[i - 1] } else { c }",
    ),
    // Made an `i64` first, or an `i8`.
    (true, "for i in 0..n |0i64| |c| c ^ ((i as i64) * 5i64)"),
    (true, "for i in 0..n |0i8| |c| c ^ ((i as i8) + 5i8)"),
    // In a small function, one that calls another, and one that chooses.
    (true, "for i in 0..n |0.0| |c| c + xs[at(i, n)]"),
    (true, "for i in 0..n |0.0| |c| c + xs[at(i, 2) + at(n, i)]"),
    (true, "for i in 0..n |0.0| |c| c + xs[low(i, n)]"),
    // With a counter.
    (
      true,
      "for i in 0..n |0| |c| if xs[i + n] > 1.0 { c + 1 } else { c }",
    ),
    // It may go either way, or isn't a sum of the index.
    (false, "for i in 0..n |0.0| |c| c + xs[i * (n - i)]"),
    (false, "for i in 0..n |0.0| |c| c + xs[i % 7 + n]"),
    (false, "for i in 0..n |0.0| |c| c + xs[ns[i] + 1]"),
    (false, "for i in 0..n |0| |c| c + i"),
    // One that isn't small, stops by itself, or calls itself.
    (false, "for i in 0..n |0.0| |c| c + xs[i + 1] + loops(xs)"),
    (false, "for i in 0..n |0| |c| c ^ over(i + 1, n)"),
    (false, "for i in 0..n |0| |c| c ^ again(i + 1)"),
  ] {
    let source = format!(
      "f at(a: i32, b: i32): i32 = a * 3 + b
       f low(a: i32, b: i32): i32 = if a < b {{ a + 1 }} else {{ b }}
       f loops(xs: [f64]): f64 = for x in xs |0.0| |c| c + x
       f over(a: i32, b: i32): i32 = a / b
       f again(a: i32): i32 = if a > 9 {{ a }} else {{ again(a + 1) + 1 }}
       f go(xs: [f64], ns: [i32], n: i32) = {}
       f g(xs: [f64], ns: [i32], n: i32) {{ go(xs, ns, n) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    // (A loop's own question is the first thing where it starts, which is given its index.)
    let lines: Vec<&str> = go.lines().collect();
    let starts =
      |w: &&[&str]| w[0].starts_with("bb") && w[0].contains(": int") && w[1].contains("= int_lt ");
    if go.contains("= int 1024") {
      assert!(!twice, "{}\n{}", body, go);
      later.push(body);
      continue;
    }
    let loops = lines.windows(2).filter(starts).count();
    assert_eq!(loops, 1 + twice as usize, "{}\n{}", body, go);
  }
  assert_eq!(later, ["for i in 0..n |0| |c| c + i"]);
}

/// `x * by + more` for every `by` and `more` near 0, of the smallest integers: `more` is checked if
/// there's an `x` that `x * by` fits for and all of it doesn't, and otherwise isn't.
#[test]
fn what_is_added_to_a_product_is_checked_if_it_may_not_fit() {
  let mut unchecked = 0;
  for (ty, all) in [("i8", -128..=127), ("u8", 0..=255)] {
    for by in 0i32..=20 {
      let adds: Vec<i32> = (-20..=20).collect();
      let mut source = String::new();
      for (i, more) in adds.iter().enumerate() {
        let sum = match more {
          0.. if i % 2 == 0 => format!("x * {}{} + {}{}", by, ty, more, ty),
          0.. => format!("{}{} + {}{} * x", more, ty, by, ty),
          _ => format!("x * {}{} - {}{}", by, ty, -more, ty),
        };
        source += &format!("f go{}(x: {}): {} = {}\n", i, ty, ty, sum);
      }
      let calls: Vec<String> = (0..adds.len())
        .map(|i| format!("print(go{}(x))", i))
        .collect();
      source += &format!("f g(x: {}) {{ {} }}", ty, calls.join("; "));
      let text = mir_for(&source);
      for (i, more) in adds.iter().enumerate() {
        let go = text
          .split(&format!("fn f_go{}__", i))
          .nth(1)
          .expect("a `go`");
        let go = go.split("\n}").next().expect("its end");
        let products = all.clone().map(|x| x * by).filter(|p| all.contains(p));
        let may_fail = products.map(|p| p + more).any(|sum| !all.contains(&sum));
        let checks = go.matches("add_ok ").count() + go.matches("sub_ok ").count();
        // (By 0, it may be left as it is.)
        assert!(
          checks == may_fail as usize || (by == 0 && checks == 1),
          "{} * {} + {}: {}\n{}",
          ty,
          by,
          more,
          may_fail,
          go
        );
        unchecked += (checks == 0) as usize;
      }
    }
  }
  assert!(unchecked > 200, "{}", unchecked);
}

/// Loops that read other arrays at their index: whether each is made twice, and how many index
/// checks there are then, those of the loop as it was with them. (That of the array it goes over
/// is in both: LLVM knows that it holds.)
#[test]
fn another_arrays_length_is_asked_about_ahead_of_its_loop() {
  for (twice, checks, body) in [
    (
      true,
      3,
      "for i in 0..xs.length() |0.0| |c| c + xs[i] * ys[i]",
    ),
    // Twice from one array, from two others, and up to something else.
    (
      true,
      2,
      "for i in 0..xs.length() |0.0| |c| c + ys[i] * ys[i]",
    ),
    (
      true,
      4,
      "for i in 0..xs.length() |0.0| |c| c + ys[i] * xs[i] + zs[i]",
    ),
    (true, 1, "for i in 0..n |0.0| |c| c + xs[i]"),
    // In only some rounds, or left early.
    (
      true,
      1,
      "for i in 0..n |0.0| |c| if i > 5 { c + xs[i] } else { c }",
    ),
    (
      true,
      1,
      "for i in 0..n |0.0| |c| if c > 9.0 { break c } else { c + xs[i] }",
    ),
    // From one that may be below 0, and with the float in an object.
    (true, 1, "for i in n..90 |0.0| |c| c + xs[i]"),
    (
      true,
      1,
      "{ let e = for i in 0..n |{ a: 0.0, b: 0.0 }| |s| { a: s.b, b: s.a + xs[i] }; e.a }",
    ),
    // Only the array it goes over.
    (false, 1, "for i in 0..xs.length() |0.0| |c| c + xs[i]"),
    // Not at the loop's index, or not of an array from before the loop.
    (false, 2, "for i in 0..n |0.0| |c| c + xs[ns[0]]"),
    (false, 2, "for i in 0..n |0.0| |c| c + rows[0][i]"),
    // No running float: LLVM does several rounds at a time as it is.
    (false, 1, "for i in 0..n |0| |c| c ^ ns[i]"),
    (false, 1, "for i in 0..n { xs[i] + 1.0 }"),
  ] {
    let source = format!(
      "f go(xs: [f64], ys: [f64], zs: [f64], ns: [i32], rows: [[f64]], n: i32) = {}
       f g(xs: [f64], ys: [f64], zs: [f64], ns: [i32], rows: [[f64]], n: i32) {{ go(xs, ys, zs, ns, rows, n) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    // (A loop's own question is the first thing where it starts, which is given its index.)
    let lines: Vec<&str> = go.lines().collect();
    let starts =
      |w: &&[&str]| w[0].starts_with("bb") && w[0].contains(": int") && w[1].contains("= int_lt ");
    let loops = lines.windows(2).filter(starts).count();
    assert_eq!(loops, 1 + twice as usize, "{}\n{}", body, go);
    let found = go.matches("= int_within ").count();
    assert_eq!(found, checks, "{}\n{}", body, go);
  }
}

/// Loops that read an array at an index worked out from the loop's: how many checks of one are left
/// in the quicker of the two loops made of it, or `None` if there's only the one.
#[test]
fn an_index_worked_out_from_the_loops_is_asked_about_ahead_of_it() {
  let eight: Vec<String> = (0..8)
    .map(|k| format!("xs[r * 8 + {k}] * ys[r * 8 + {k}]"))
    .collect();
  let eight = format!(
    "for r in 0..xs.length() / 8 |0.0| |c| c + {}",
    eight.join(" + ")
  );
  for (left, body) in [
    (Some(0), "for i in 0..n |0.0| |c| c + xs[i * 4]"),
    (Some(0), "for i in 0..n |0.0| |c| c + xs[m * n + i]"),
    (
      Some(0),
      "for i in 0..n |0.0| |c| c + xs[n - i - 1] * ys[i / 2]",
    ),
    (Some(0), "for i in 0..n |0| |c| c ^ ns[m * n + i]"),
    // A round of 8, which is longer than a loop with fewer checks may be.
    (Some(0), &eight),
    // Nothing in it can overflow.
    (
      Some(0),
      "for i in 0..xs.length() / 2 |0.0| |c| c + ys[i / 2]",
    ),
    // One reads at what the other gave, or at what goes up and down.
    (Some(1), "for i in 0..n |0| |c| c ^ ns[ns[i * 4]]"),
    (None, "for i in 0..n |0.0| |c| c + xs[i % 7]"),
    (Some(1), "for i in 0..n |0.0| |c| c + xs[i * 4] + ys[i % 7]"),
    // Only in some rounds: it mayn't be in the array in the others.
    (
      Some(1),
      "for i in 0..n |0.0| |c| if i > 0 { c + xs[i - 1] } else { c }",
    ),
    (
      Some(1),
      "for i in 0..n |0.0| |c| if c > 9.0 { c } else { c + xs[i * 4] }",
    ),
    // Of an array that's another one each round.
    (Some(2), "for i in 0..n |0.0| |c| c + rows[0][i * 4]"),
  ] {
    let source = format!(
      "f go(xs: [f64], ys: [f64], ns: [i32], rows: [[f64]], n: i32, m: i32) = {}
       f g(xs: [f64], ys: [f64], ns: [i32], rows: [[f64]], n: i32, m: i32) {{ go(xs, ys, ns, rows, n, m) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    // (As the tests above find where a loop starts. The quicker one is made last.)
    let lines: Vec<&str> = go.lines().collect();
    let starts =
      |w: &[&str]| w[0].starts_with("bb") && w[0].contains(": int") && w[1].contains("= int_lt ");
    let starts: Vec<usize> = (1..lines.len())
      .filter(|i| starts(&lines[i - 1..=*i]))
      .collect();
    let found = (starts.len() == 2).then(|| {
      // (All that's come to from it: none of that is the other's.)
      let label = |l: &str| l.split(['(', ':']).next().unwrap().to_string();
      let mut inside = vec![label(lines[starts[1] - 1])];
      let (mut at, mut checks) = (0, 0);
      while let Some(name) = inside.get(at).cloned() {
        at += 1;
        let from = lines
          .iter()
          .position(|l| l.starts_with("bb") && label(l) == name);
        let block = lines[from.unwrap() + 1..].iter();
        for line in block.take_while(|l| !l.starts_with("bb")) {
          checks += line.contains("= int_within ") as usize;
          for to in line.split(' ').filter(|w| w.starts_with("bb")).map(label) {
            if !inside.contains(&to) {
              inside.push(to);
            }
          }
        }
      }
      checks
    });
    assert_eq!(found, left, "{}\n{}", body, go);
  }
}

/// What's asked about ahead fits, so in the loop without checks an index is worked out in 64 bits: how many steps of
/// each are. (None of these has an `i64` otherwise.)
#[test]
fn an_index_that_fits_is_worked_out_in_64_bits() {
  for (steps, body) in [
    (1, "for i in 0..n |0.0| |c| c + xs[i * 4]"),
    // `m * n` is the same in every round.
    (1, "for i in 0..n |0.0| |c| c + xs[m * n + i]"),
    (3, "for i in 0..n |0.0| |c| c + xs[(i + m) * 3 / 2]"),
    (1, "for i in 0..n |0.0| |c| c + xs[(i as u8 * 4) as i32]"),
    (2, "for i in 0..n |0.0| |c| c + xs[i * 4] * xs[i * 5]"),
    // As it is, one that isn't only up or down, one that's checked in some rounds, and one that isn't an index.
    (0, "for i in 0..n |0.0| |c| c + xs[i]"),
    (0, "for i in 0..n |0.0| |c| c + xs[i * i % 7]"),
    (
      0,
      "for i in 0..n |0.0| |c| if c > 9.0 { c + xs[n % 7] } else { c }",
    ),
    (0, "for i in 0..n |0| |c| c ^ (i * 4)"),
  ] {
    let source = format!(
      "f go(xs: [f64], n: i32, m: i32) = {body}\nf g(xs: [f64], n: i32, m: i32) {{ go(xs, n, m) }}"
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    let is_step = |l: &&str| {
      let made = l.split(": i64 = ").nth(1);
      made.is_some_and(|op| {
        ["add ", "sub ", "mul ", "div "]
          .iter()
          .any(|o| op.starts_with(o))
      })
    };
    assert_eq!(go.lines().filter(is_step).count(), steps, "{body}\n{go}");
  }
}

/// `if`s on whether a number is odd or even: how many values are chosen with no branch, and
/// whether a division is made a shift.
#[test]
fn an_arm_is_chosen_where_a_running_number_is_odd_or_even() {
  // What a round makes of `x`, from what it was.
  let rounds = [
    (1, true, "if x % 2 == 0 { x / 2 } else { x * 3 + 1 }"),
    (1, true, "if 1 & x != 0 { x * 3 + 1 } else { x / 2 }"),
    (1, true, "if (x & 1) == 1 { x * 3 + 1 } else { x / 2 }"),
    (1, false, "if x % 2 == 0 { x + n } else { x }"),
    // One that isn't 1 may be -1, and so odd. Or it's another that's halved, or by another.
    (1, false, "if x % 2 == 1 { x + n } else { x / 2 }"),
    (1, false, "if x % 2 == 0 { m / 2 } else { x + n }"),
    (1, false, "if x % 2 == 0 { x / 4 } else { x + n }"),
    (1, false, "if x % 2 == 0 { x + n } else { x / 2 }"),
    // Not a condition on that.
    (0, false, "if x % 3 == 0 { x / 2 } else { x + n }"),
    (0, false, "if x < 0 { x / 2 } else { x + n }"),
    (0, false, "if i % 2 == 0 { x ^ (i + m * m) } else { x / 3 }"),
    (0, false, "if n % 2 == 0 { x * 3 + 1 } else { x / 2 }"),
    // Even every other time.
    (0, false, "if x % 2 == 0 { x + 1 } else { x + 3 }"),
    // Not from what it was.
    (0, false, "if x % 2 == 0 { i + m } else { n - i }"),
    // Nothing that may stop, something that may stop otherwise, or takes long.
    (0, false, "if x % 2 == 0 { x ^ m } else { x / 3 }"),
    (0, false, "if x % 2 == 0 { x + n } else { x / m }"),
    (0, false, "if x % 2 == 0 { x + n } else { xs[x] }"),
    (0, false, "if x % 2 == 0 { x + n } else { go(xs, m, x) }"),
    (
      0,
      false,
      "if x % 2 == 0 { x + n } else { x + m + n + m + n + m + n + m + n + m }",
    ),
    (
      0,
      false,
      "if x % 2 == 0 { x + n } else { if m > 3 { x } else { m } }",
    ),
  ];
  let rounds = rounds.map(|(c, s, round)| (c, s, format!("for i in 0..m |n| |x| {}", round)));
  let others = [
    // In an object, where each field is chosen by itself, but one that's the same.
    (2, true, "{ let e = for i in 0..m |{ a: n, b: m, c: m }| |s| if s.a % 2 == 0 { { a: s.a / 2, b: m, c: s.c } } else { { a: s.a * 3, b: m, c: s.c + s.a } }; e.a ^ e.c }"),
    // The one that's asked about is a running value, but not the one that isn't.
    (0, false, "{ let e = for i in 0..m |{ a: n, b: 0 }| |s| if s.b % 2 == 0 { { a: s.a * 3, b: i } } else { { a: s.a + s.b, b: n } }; e.a }"),
    // Changed in some rounds only, or by the loop around it.
    (1, false, "for i in 0..m |n| |x| { let y = if x % 2 == 0 { x + n } else { x }; if i > 9 { y * 3 } else { x } }"),
    (0, false, "for i in 0..m |n| |x| x * 3 + (for j in 0..n |0| |c| if x % 2 == 0 { c ^ (x + j) } else { c })"),
    // In an array, which may be all of one, or in no loop.
    (0, false, "for x in xs |0| |c| if x % 2 == 0 { c ^ (x / n) } else { c ^ (x + n) }"),
    (0, false, "for x in xs |1| |c| if x % 2 == 0 { c * 3 } else { c + n }"),
    (0, false, "if n % 2 == 0 { n / 2 } else { n * 3 + 1 }"),
    (0, false, "{ let e = for i in 0..m |n| |x| x * 3; if e % 2 == 0 { e / 2 } else { e + n } }"),
  ];
  let others = others.map(|(c, s, body)| (c, s, body.to_string()));
  for (chosen, shifts, body) in rounds.into_iter().chain(others) {
    let source = format!(
      "f go(xs: [i32], n: i32, m: i32): i32 = {}\nf g(xs: [i32], n: i32, m: i32) {{ go(xs, n, m) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    let choices = go.lines().filter(|l| l.contains(": i32 = choose ")).count();
    assert_eq!(choices, chosen, "{}\n{}", body, go);
    assert_eq!(go.contains(" = shr "), shifts, "{}\n{}", body, go);
  }
}

/// Loops that are asked about after each block of rounds: whether each is, and how many numbers
/// the size of is noted, in each way that it is.
#[test]
fn a_loop_over_an_arrays_numbers_is_asked_about_after() {
  for (noted, body) in [
    (Some(1), "for x in xs |0| |a| a + x"),
    (Some(1), "for x in xs |n| |a| if x > n { a - x } else { a }"),
    (Some(1), "for x in xs |0| |a| if x > n { x * 2 + a } else { a + 1 }"),
    (Some(1), "for x in xs |0| |a| if x > n { a + x + n } else { a - x / 3 }"),
    (Some(1), "for i in 0..xs.length() |0| |a| a + xs[i] * n"),
    (Some(1), "for x in xs where x > n |0| |a| a + x"),
    (Some(4), "for i in 0..xs.length() |0| |a| a + xs[i] * ps[i].x"),
    // In objects.
    (Some(1), "{ let e = for x in xs |{ a: n, b: 0 }| |s| { a: s.a + x, b: s.b + 1 }; e.a }"),
    (Some(1), "{ let e = for x in xs |{ it: { a: n }, b: 0 }| |s| if x > n { { it: { a: s.it.a + x }, b: s.b } } else { s }; e.it.a }"),
    (Some(4), "for p in ps |0| |a| a + p.x * p.y"),
    // No sum of rounds, but each is asked about.
    (Some(1), "for x in xs |0| |a| a ^ (x * 3 + n)"),
    (Some(1), "for x in xs |0| |a| a ^ (if x % 2 == 0 { x + n } else { x * 3 + 1 })"),
    // A new array, with or without a sum.
    (Some(1), "(for x in xs { x + n }).length()"),
    (Some(1), "(for x in xs { if x % 2 == 0 { x + n } else { x * 3 + 1 } }).length()"),
    (Some(2), "(for i in 0..xs.length() { xs[i] + ps[i].x }).length()"),
    (Some(1), "(for x in xs { P { x: x + n, y: x } }).length()"),
    (Some(1), "(for x in xs { ((x + n) as f64) / 2.0 }).length()"),
    (Some(1), "(for x in xs { (x as i64) + 1i64 + ((x + n) as i64) }).length()"),
    // Any that are this small fit, or are the same each time.
    (Some(0), "(for x in xs |0i64| |a| a + (x as i64)) as i32"),
    (Some(1), "(for x in xs |0i64| |a| a + (x as i64) * 3i64) as i32"),
    (Some(1), "(for x in xs |0i64| |a| a + (x as i64) * (x as i64)) as i32"),
    (Some(0), "for i in 0..xs.length() |0| |a| a ^ (n * i + (i * i) % 7)"),
    // Asked about ahead.
    (None, "for x in xs |0| |a| if x > n { a + 1 } else { a }"),
    // A round that needs the one before.
    (None, "for x in xs |1| |a| a * x"),
    (None, "for x in xs |0| |a| if a > n { a - x } else { a + x }"),
    (None, "{ let e = for x in xs |{ a: 1, b: 2 }| |s| { a: s.b, b: s.a + x }; e.a }"),
    (None, "for x in xs |0| |a| (a ^ n) + x"),
    (None, "(for x in xs |0.0| |a| a + ((x + 1) as f64)) as i32"),
    // Another way to stop, or that's left early, or that makes something.
    (None, "for x in xs |0| |a| a + n / x"),
    (None, "for x in xs |0| |a| a + xs[x]"),
    (None, "for i in n..99 |0| |a| a + xs[i]"),
    (None, "for i in 1..xs.length() |0| |a| a + xs[i - 1]"),
    (None, "for x in xs |0| |a| if x > n { break a } else { a + x }"),
    (None, "(for x in xs { [x + n] }).length()"),
    // Arrays that aren't written in the same places again, or with what may be counted.
    (None, "(for x in xs where x > n { x + n }).length()"),
    (None, "(for s in ss { if s.x + n > 3 { s } else { ss[0] } }).length()"),
    (None, "(for s in ss { S { x: s.x + n, y: s.y } }).length()"),
    // Objects with 64 bits each.
    (None, "(for x in xs { { a: (x as i64) * 5i64 + (n as i64), b: x } }).length()"),
    // Seen in only some rounds.
    (None, "for x in xs |0| |a| if x > n { a + (x ^ n) } else { a }"),
  ] {
    let source = format!(
      "struct P {{ x: i32, y: i32 }}
       struct S {{ x: i32, y: string }}
       f go(xs: [i32], ps: [P], ss: [S], n: i32): i32 = {}
       f g(xs: [i32], ps: [P], ss: [S], n: i32) {{ go(xs, ps, ss, n) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    // (Another is for each top bit that's found.)
    let count = |s: &str| go.matches(s).count();
    let found = go
      .contains("= int 1024")
      .then(|| count(" = or ") - count(" = top_bit "));
    assert_eq!(found, noted, "{}\n{}", body, go);
  }
}

/// Which of those have products of two numbers that are looked at, by how many of what's multiplied
/// is cut to what a processor multiplies in one instruction, and how many loops there are then.
#[test]
fn products_of_an_arrays_numbers_are_tried_as_small_ones() {
  for (cut, loops, body) in [
    (2, 3, "for p in ps |n| |a| a + p.x * p.y"),
    (2, 3, "for x in xs |n| |a| a + x * x"),
    (
      2,
      3,
      "(for i in 0..xs.length() { xs[i] * ps[i].x + n }).length()",
    ),
    (4, 3, "for p in ps |n| |a| a + p.x * p.y - p.x * p.x"),
    (2, 3, "(for u in us |3u32| |a| a + u * u) as i32"),
    // Of 64 bits, where that's the only way that's quicker.
    (
      2,
      2,
      "(for p in ps |0i64| |a| a + (p.x as i64) * (p.y as i64)) as i32",
    ),
    // By something else, or of what's worked out, or of so few bits that all are small.
    (0, 2, "for x in xs |n| |a| a + x * n"),
    (0, 2, "for x in xs |n| |a| a + x * 3"),
    (0, 2, "for p in ps |n| |a| a + p.x * (p.y + 1)"),
    (0, 2, "(for b in bs |0i16| |a| a + b * b) as i32"),
  ] {
    let source = format!(
      "struct P {{ x: i32, y: i32 }}
       f go(xs: [i32], ps: [P], us: [u32], bs: [i16], n: i32): i32 = {}
       f g(xs: [i32], ps: [P], us: [u32], bs: [i16], n: i32) {{ go(xs, ps, us, bs, n) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    // (Each is one round after another, and there's one more around all but the last.)
    let rounds = go.matches(" = int 1024").count() + 1;
    let found = (go.matches(" = and ").count(), rounds);
    assert_eq!(found, (cut, loops), "{}\n{}", body, go);
  }
}

/// For which of those room is made for the numbers ahead, by how many are added to a running value
/// with it: that takes one instruction less.
#[test]
fn room_for_an_arrays_numbers_is_made_ahead() {
  for (added, body) in [
    (Some(1), "for x in xs |0| |a| a + x"),
    (Some(1), "for x in xs |n| |a| x + a"),
    (Some(1), "for x in xs |n| |a| a - x + n"),
    (Some(2), "for x in xs |n| |a| a + x + x"),
    // Not in every round, or not that number itself, or one in an object.
    (Some(0), "for x in xs |n| |a| if x > n { a + x } else { a }"),
    (Some(0), "for x in xs |n| |a| a + x * 3"),
    (
      Some(0),
      "{ let e = for x in xs |{ a: n, b: 0 }| |s| { a: s.a + x, b: s.b + 1 }; e.a }",
    ),
    (Some(0), "(for x in xs { x * 3 + n }).length()"),
    (Some(0), "for p in ps |n| |a| a + (p.x + p.y) * 2"),
    // How much for each of two that are multiplied, or that aren't below 0.
    (None, "for p in ps |n| |a| a + p.x * p.y"),
    (None, "(for u in us |3u32| |a| a + u) as i32"),
  ] {
    let source = format!(
      "struct P {{ x: i32, y: i32 }}
       f go(xs: [i32], ps: [P], us: [u32], n: i32): i32 = {}
       f g(xs: [i32], ps: [P], us: [u32], n: i32) {{ go(xs, ps, us, n) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    assert!(go.contains("= int 1024"), "{}\n{}", body, go);
    // Each is taken off ahead, as a product of how many rounds there are. (The body's own
    // products are there twice, in either loop.)
    let products = go.matches(": i32 = mul ").count() - 2 * body.matches('*').count();
    let has_room = go.contains(" = top_bit ");
    assert_eq!(has_room.then_some(products), added, "{}\n{}", body, go);
  }
}

/// Which of the loops that nothing stops are made as functions for wider processors too: what each
/// is given (first what the loop is, then what it reads), and what it gives back.
#[test]
fn loops_that_nothing_stops_are_functions_for_wider_processors() {
  use crate::llvm::WideLoops;
  for (wide, body) in [
    // The index, the total and what was seen, and then the array, where the rounds end, and the
    // room for a number.
    (
      Some("int i32 i32 array int i32 -> object"),
      "for x in xs |0| |a| a + x",
    ),
    // With the limit, too.
    (
      Some("int i32 i32 array i32 int i32 -> object"),
      "for x in xs |0| |a| if x > n { a + x } else { a }",
    ),
    // The array it fills is given, and stays the same, so only what was seen is given back.
    (
      Some("int array i32 array i32 int i32 -> i32"),
      "(for x in xs { x * 3 + n }).length()",
    ),
    // Asked about ahead: nothing's seen.
    (
      Some("int i32 int -> i32"),
      "for i in 0..n |0| |a| if i % 3 == 0 { a + 1 } else { a }",
    ),
    // With no check to begin with.
    (
      Some("int i32 array int -> i32"),
      "for x in xs |0| |a| if x > a { x } else { a }",
    ),
    (
      Some("int array array int -> bool"),
      "(for x in xs { (x as f64) * 0.5 }).length()",
    ),
    (
      Some("int array array i32 int -> bool"),
      "(for x in xs { { a: x ^ n, b: x & 15 } }).length()",
    ),
    // Elements that are put together first: booleans, and numbers that aren't all as big.
    (None, "(for x in xs { x > n }).length()"),
    (None, "(for x in xs { { a: x ^ n, b: 0.5 } }).length()"),
    // One that adds up floats, and one with strings.
    (
      None,
      "(for i in 0..n |{ a: 0.5, b: 0 }| |s| { a: s.a + 0.1, b: s.b + 1 }).b",
    ),
    (
      None,
      "(for i in 0..ws.length() |{ w: \"\", b: 0 }| |s| { w: ws[i], b: s.b + 1 }).b",
    ),
  ] {
    let source = format!(
      "f go(xs: [i32], ws: [string], n: i32): i32 = {}
       f g(xs: [i32], ws: [string], n: i32) {{ go(xs, ws, n) }}",
      body
    );
    let text = |which: WideLoops| {
      with_mir(&source, |program, generator| {
        super::merge_loops(program, false);
        super::check_ahead(program);
        super::check_after(program);
        super::choose_arms(program);
        super::widen_loops(program, generator, which, &Default::default());
        super::insert_rc_program(program, generator);
        super::verify_program(program, generator).expect("verifying");
        program.to_string()
      })
    };
    let long = text(WideLoops::Long);
    let loops: Vec<&str> = long.split("fn ").filter(|f| f.contains(".wide")).collect();
    let made = loops
      .iter()
      .find(|f| f.split('(').next().unwrap().contains(".wide1"));
    let made = made.map(|f| {
      // `f_go__x.wide1(v0: int, v5: array#0) -> i32 {`
      let first = f.lines().next().unwrap();
      let kinds = first.split(": ").skip(1).map(|k| {
        let end = k.find([',', ')', '#']).unwrap_or(k.len());
        k[..end].to_string()
      });
      let gives = first.rsplit("-> ").next().unwrap();
      let gives = gives.split(['#', ' ']).next().unwrap();
      assert!(!f.contains(" dup ") && !f.contains(" drop "), "{f}");
      format!("{} -> {}", kinds.collect::<Vec<_>>().join(" "), gives)
    });
    assert_eq!(made.as_deref(), wide, "{}\n{}", body, long);
    // Each is there for either kind, and called only where the processor was asked about.
    let names = loops.iter().filter_map(|f| f.split('(').next());
    let names: Vec<&str> = names.filter(|n| n.contains(".wide")).collect();
    let widest = names.iter().filter(|n| n.ends_with(".widest")).count();
    assert_eq!(names.len(), widest * 2);
    for bits in ["256", "512"] {
      assert_eq!(long.contains(&format!("has_wide {bits}")), wide.is_some());
    }
    let none = text(WideLoops::None);
    assert!(!none.contains(".wide") && !none.contains("has_wide"));
  }
}

/// The facts of `go`, in a program with `print` and the recursive and looping `deep` and
/// `spin`: `a`cts, `r`eads, `s`tops, and `e`ndless.
#[test]
fn functions_are_told_apart_by_what_else_they_do() {
  for (facts, body) in [
    ("", "x + 1.5"),
    ("", "\"a\" + n"),
    ("", "for y in xs |0.0| |a| a + y"),
    ("", "for i in 0..n { [i] }"),
    ("", "n / 2"),
    ("", "limit + x"),
    ("s", "n + 1"),
    ("s", "xs[n]"),
    ("s", "10 / n"),
    ("s", "for i in 0..n { i + n }"),
    ("a", "print(n)"),
    ("e", "while s > 1.0 |x| |s| s / 2.0"),
    ("e", "deep(x)"),
    ("e", "calls_deep(x)"),
    ("ae", "even(x)"),
    ("as", "{ print(n + 1) }"),
    // Those of what it calls, passed as an argument or not.
    ("a", "says(n)"),
    ("a", "apply(says, n)"),
    ("", "apply(f(m) = m / 2, n)"),
    ("s", "apply(f(m) = m * 2, n)"),
  ] {
    let source = format!(
      "let limit = while s < 7.5 |0.5| |s| s + 1.0
f says(n: i32) {{ print(n); n }}
f apply(g, n: i32) {{ g(n) }}
f deep(x: f64): f64 = if x < 1.0 {{ x }} else {{ deep(x / 2.0) + 1.0 }}
f calls_deep(x: f64) {{ deep(x) + 1.0 }}
f even(x: f64): boolean = if x < 1.0 {{ true }} else {{ odd(x - 1.0) }}
f odd(x: f64): boolean = if x < 1.0 {{ print(x); false }} else {{ even(x - 1.0) }}
f go(xs: [f64], x: f64, n: i32) = {}
f g(xs: [f64], x: f64, n: i32) {{ go(xs, x, n) }}",
      body
    );
    let found = with_mir(&source, |program, _| {
      let effects = super::effects::Effects::of(program);
      let mut functions = program.functions.iter();
      let go = functions.find(|f| f.name.starts_with("f_go__"));
      let facts = effects.of_op(&Op::Call {
        func: go.expect("a `go`").name.clone(),
        args: Vec::new(),
      });
      let letters = [
        (facts.acts, 'a'),
        (facts.reads, 'r'),
        (facts.stops, 's'),
        (facts.endless, 'e'),
      ];
      let had = letters.into_iter().filter(|(has, _)| *has);
      had.map(|(_, letter)| letter).collect::<String>()
    });
    assert_eq!(found, facts, "{}", body);
  }
}

/// What a string's operations do, those that are only written as one among them.
#[test]
fn asking_the_system_is_not_a_strings_method() {
  use crate::llvm::string_methods::StrMethod;
  let program = with_mir("print(1)", |program, _| program.clone());
  let effects = super::effects::Effects::of(&program);
  let of = |method| {
    let args = Vec::new();
    effects.of_op(&Op::StrMethod { method, args })
  };
  assert!(of(StrMethod::Trim).is_quiet());
  assert!(of(StrMethod::Arg).is_quiet());
  for method in [
    StrMethod::Monotonic,
    StrMethod::RandomU32,
    StrMethod::EnvGet,
  ] {
    assert!(of(method).reads && !of(method).acts, "{:?}", method);
  }
  assert!(of(StrMethod::Chdir).acts);
  // Nor is hiding a value nothing, or it would be moved out of a loop.
  assert!(effects.of_op(&Op::Hidden(super::Var(0))).acts);
}

/// How many of the `set`s in a function ask whether anything else holds the array, how many don't,
/// and how many loops have it asked ahead of them.
#[test]
fn whether_an_array_is_shared_is_asked_once() {
  for (asks, sure, ahead, body) in [
    // Alone, and of what a `set` or a `push` gives.
    (1, 0, 0, "xs.set(n, 1)"),
    (1, 2, 0, "xs.set(n, 1).set(0, n).set(1, n)"),
    (0, 1, 0, "xs.push(n).set(n, 1)"),
    // What a loop makes.
    (0, 1, 0, "(for x in xs { x ^ n }).set(n, 1)"),
    // Something else holds it.
    (
      2,
      0,
      0,
      "{ let a = xs.set(n, 1); let b = a.set(0, 2); b.push(a[0]) }",
    ),
    // A loop that sets in every round, and what it gives.
    (0, 1, 1, "for i in 0..n |xs| |a| a.set(i, n)"),
    (
      0,
      2,
      1,
      "for i in 0..n |xs| |a| { let x = a[i]; a.set(i, n).set(0, x) }",
    ),
    (1, 1, 1, "(for i in 0..n |xs| |a| a.set(i, n)).set(0, 1)"),
    // Reading what was there after the first `set` takes a copy each round.
    (1, 1, 0, "for i in 0..n |xs| |a| a.set(i, n).set(0, a[i])"),
    // The inner loop's, for each round of the outer: the outer's rounds may set nothing.
    (
      0,
      1,
      1,
      "for i in 0..n |xs| |a| for j in i..n |a| |b| b.set(j, i)",
    ),
    (
      0,
      2,
      1,
      "for i in 0..n |xs| |a| for j in i..n |a.set(i, 0)| |b| b.set(j, i)",
    ),
    // From one that's just been made, there's nothing to ask.
    (
      0,
      1,
      0,
      "for i in 0..n |for x in xs { x ^ n }| |a| if i > 3 { a.set(i, n) } else { a }",
    ),
    // Rounds that may not set anything, and one that's left before it does.
    (
      1,
      0,
      0,
      "for i in 0..n |xs| |a| if i > 3 { a.set(i, n) } else { a }",
    ),
    (
      1,
      0,
      0,
      "for i in 0..n |xs| |a| { if i > 3 { break a } else { a.set(i, n) } }",
    ),
    // A round that keeps the array elsewhere, or starts from another.
    (
      1,
      0,
      0,
      "(for i in 0..n |{ a: xs, b: xs }| |s| { a: s.a.set(i, n), b: s.a }).a",
    ),
    (
      1,
      0,
      0,
      "for i in 0..n |xs| |a| if i > 3 { xs } else { a.set(i, n) }",
    ),
  ] {
    let source = format!(
      "f go(xs: [i32], n: i32): [i32] = {}
       f g(xs: [i32], n: i32) {{ go(xs, n) }}",
      body
    );
    let text = with_mir(&source, |program, generator| {
      super::insert_rc_program(program, generator);
      super::ask_once(program);
      super::verify_program(program, generator).expect("verifying");
      program.to_string()
    });
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    let count = |op: &str| go.matches(op).count();
    assert_eq!(
      (count("= set "), count("= put "), count("= own ")),
      (asks, sure, ahead),
      "{}\n{}",
      body,
      go
    );
  }
}

/// Which loops that set elements of an array are made to write in place, with nothing in them that stops the program:
/// how many sums they note, and how many numbers are asked not to be below 0. `None` for those that are left as they were.
#[test]
fn elements_set_one_after_another_are_written_in_place() {
  for (found, body) in [
    // Of what's there, in every round, and only in some.
    (
      Some((1, 0)),
      "for i in 0..n |xs| |a| a.set(i, a[i] + ys[i])",
    ),
    (
      Some((0, 0)),
      "for i in 0..n |xs| |a| a.set(i, a[i] ^ ys[i])",
    ),
    (
      Some((0, 0)),
      "for i in 0..n |xs| |a| if ys[i] > a[i] { a.set(i, ys[i]) } else { a }",
    ),
    (
      Some((0, 0)),
      "for i in 0..n |xs| |a| if ys[i] > a[i] { a } else { a.set(i, w) }",
    ),
    // What was there is read first, if nothing has.
    (
      Some((0, 0)),
      "for i in 0..n |xs| |a| if ys[i] > w { a.set(i, 0) } else { a }",
    ),
    // One `if` in another, either of which may leave it as it was.
    (
      Some((0, 0)),
      "for i in 0..n |xs| |a| if ys[i] > w { if a[i] > w { a.set(i, w) } else { a } } else { a }",
    ),
    // Down, from what's before, which is so if `w` isn't below 0. And up, from what's after.
    (
      Some((1, 1)),
      "for k in 0..n |xs| |a| { let i = n - k; a.set(i, a[i - w] + 1) }",
    ),
    (Some((0, 1)), "for i in 0..n |xs| |a| a.set(i, a[i + w])"),
    (Some((0, 0)), "for i in 0..n |xs| |a| a.set(i, a[i + 1])"),
    // From what a round before may have set: LLVM asks how far apart they are.
    (
      Some((1, 0)),
      "for i in w..n |xs| |a| a.set(i, a[i - w] + 1)",
    ),
    // Two sums, neither of which has a place here that it would say. (See `tables_two_places.ds` for some that do.)
    (
      Some((2, 0)),
      "for i in 0..n |xs| |a| a.set(i, a[i] + ys[i] + w)",
    ),
    // Each needs what the one before it set.
    (None, "for i in 1..n |xs| |a| a.set(i, a[i - 1] ^ ys[i])"),
    // What a product comes to isn't noted.
    (None, "for i in 0..n |xs| |a| a.set(i, a[i] * ys[i])"),
    // Not one after another, and at places that are read.
    (None, "for i in 0..n |xs| |a| a.set(i * 2, 0)"),
    (None, "for i in 0..n |xs| |a| a.set(w, a[w] ^ i)"),
    (None, "for i in 0..n |xs| |a| a.set(ys[i], i)"),
    (None, "for i in 0..n |xs| |a| a.set(i, a[ys[i]])"),
    // It's read again once an element's set, or two are, or it's done early.
    (
      None,
      "for i in 0..n |xs| |a| { let b = a.set(i, 0); if b[0] > w { b } else { b } }",
    ),
    (None, "for i in 0..n |xs| |a| a.set(i, 0).set(i + 1, 1)"),
    (
      None,
      "for i in 0..n |xs| |a| if ys[i] > w { break a } else { a.set(i, 0) }",
    ),
    // It goes on as another.
    (
      None,
      "for i in 0..n |xs| |a| if ys[i] > w { ys } else { a.set(i, 0) }",
    ),
  ] {
    let source = format!(
      "f go(xs: [i32], ys: [i32], n: i32, w: i32): [i32] = {body}
       f g(xs: [i32], ys: [i32], n: i32, w: i32) {{ go(xs, ys, n, w) }}"
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    let count = |op: &str| go.matches(op).count();
    let is_found = count(": bool = lone ") > 0;
    assert_eq!(is_found, count("  init ") > 0, "{body}\n{go}");
    // (Each sum that's noted is added to what is, and only what isn't to be below 0 is made a `u32`.)
    let made = is_found.then(|| {
      let low = go.lines().filter(|l| l.contains(": u32 = convert "));
      let low: std::collections::HashSet<&str> = low.filter_map(|l| l.rsplit(' ').next()).collect();
      (count(": i32 = or "), low.len())
    });
    assert_eq!(made, found, "{body}\n{go}");
    // The one that writes in place doesn't count the array.
    if is_found {
      let writes = go.split("\nbb").filter(|b| b.contains("  init "));
      assert!(writes.clone().count() == 1);
      assert!(
        !writes
          .clone()
          .any(|b| b.contains("dup ") || b.contains("drop ")),
        "{body}\n{go}"
      );
    }
  }
}

/// Which loops have the total passed to the calls whose results they add up, and why the others don't.
#[test]
fn totals_are_passed_along() {
  for (passed, body) in [
    // Alone, in an object, and from more than one call.
    (true, "if n < 2 { 1 } else { for i in 1..n |0| |a| a + go(i, xs, u) }"),
    (true, "if n < 2 { 1 } else { for i in 1..n |0| |a| go(i, xs, u) + a }"),
    (
      true,
      "if n < 2 { 1 } else { (for i in 1..n |{ a: 0, b: 1 }| |s| { a: s.a + go(i, xs, u), b: s.b ^ i }).a }",
    ),
    (true, "for x in xs |0| |a| if x > n { a + go(x, [], u) } else { a }"),
    // It starts as something else, or is done early.
    (true, "for i in 0..n |1| |a| a + go(i, xs, u)"),
    (true, "for i in 0..n |0| |a| if i > 5 { break a } else { a + go(i, xs, u) }"),
    // A loop in the loop.
    (true, "if n < 2 { 1 } else { for x in xs |0| |a| for i in 1..n |a| |b| b + go(i, xs, u) }"),
    // `~u + 1` always fits where `u` isn't 0.
    (
      true,
      "if n < 2 { 1 } else { (while s.u != 0 |{ u: u, a: 0 }| |s| { u: s.u ^ (s.u & (~s.u + 1)), a: s.a + go(3, xs, u) }).a }",
    ),
    // Not in a loop, nor added.
    (false, "if n < 2 { 1 } else { go(n / 2, xs, u) + go(n / 3, xs, u) }"),
    (false, "if n < 2 { 1 } else { for i in 1..n |0| |a| a ^ go(i, xs, u) }"),
    // It may be below 0: what it starts as, what's given, or what's added.
    (false, "if n < 2 { n } else { for i in 1..n |0| |a| a + go(i - 3, xs, u) }"),
    (false, "if n < 2 { 1 } else { for i in 1..n |0| |a| a + (go(i, xs, u) - 5) }"),
    (false, "for i in 0..n |-1| |a| a + go(i, xs, u)"),
    // Something else reads it.
    (false, "if n < 2 { 1 } else { for i in 1..n |0| |a| if a > 100 { a } else { a + go(i, xs, u) } }"),
    (false, "if n < 2 { 1 } else { (for i in 1..n |0| |a| a + go(i, xs, u)) / 2 }"),
    // What's added may be thrown away: a new start, or the total from before it, by any name.
    (false, "if n < 2 { 1 } else { for i in 1..n |0| |a| if i == 5 { 0 } else { a + go(i, xs, u) } }"),
    (false, "if n < 2 { 1 } else { let t = for i in 1..n |0| |a| a + go(i, xs, u); if n == 7 { 0 } else { t } }"),
    (
      false,
      "if n < 2 { 1 } else { for i in 1..n |0| |a| { let r = go(i, xs, u); if i == 5 { a } else { a + r } } }",
    ),
    (
      false,
      "if n < 2 { 1 } else { for i in 1..n |0| |a| { let c = if i > 9 { a } else { a }; let r = go(i, xs, u); if i == 5 { a } else { c + r } } }",
    ),
    // Another way to stop, which came first.
    (false, "if n < 2 { 1 } else { for i in 1..n |0| |a| a + go(xs[i], xs, u) }"),
    (false, "if n < 2 { 1 } else { for i in 1..n |0| |a| { print(i); a + go(i, xs, u) } }"),
  ] {
    let source = format!(
      "f go(n: i32, xs: [i32], u: u32): i32 = {}
       f g(n: i32, xs: [i32], u: u32) {{ go(n, xs, u) }}",
      body
    );
    let text = with_mir(&source, |program, generator| {
      super::pass_totals(program);
      super::insert_rc_program(program, generator);
      super::verify_program(program, generator).expect("verifying");
      program.to_string()
    });
    assert_eq!(text.contains(".total("), passed, "{}\n{}", body, text);
  }
}

/// How many counts go up and down in a function that's given a tree.
#[test]
fn what_is_only_read_is_not_counted() {
  for (dups, drops, body) in [
    // Read, at any depth, by this or by what it's given to.
    (0, 0, "match t { Tree::Leaf => 0, Tree::Node { left, name, right } => name.length() + xs[0].length() }"),
    (0, 0, "match t { Tree::Leaf => 1, Tree::Node { left, name, right } => go(left, xs) + go(right, xs) + 1 }"),
    // The last call here is a loop.
    (0, 0, "match t { Tree::Leaf => 1, Tree::Node { left, name, right } => 1 + go(left, xs) + go(right, xs) }"),
    (0, 0, "(for x in xs |0| |n| if x == xs[0] { n } else { n + x.length() })"),
    // A name that's kept: the function owns the tree it's from, and counts all that it reads.
    (2, 6, "match t { Tree::Leaf => 1, Tree::Node { left, name, right } => [name, \"a\"].join(\"\").length() }"),
  ] {
    let source = format!(
      "enum Tree {{ Leaf, Node {{ left: Tree, name: string, right: Tree }} }}
       f go(t: Tree, xs: [string]): i32 = {}
       f g(n: i32) {{ let t = if n > 1 {{ Tree::Leaf }} else {{ Tree::Node {{ left: Tree::Leaf, name: \"a${{n}}\", right: Tree::Leaf }} }}
         let xs = [\"b${{n}}\"]
         go(t, xs) + go(t, xs) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    let count = |op: &str| go.matches(op).count();
    assert_eq!((count("  dup "), count("  drop ")), (dups, drops), "{}\n{}", body, go);
  }
}

/// How many counts go up in a function that reads what the program's top level has.
#[test]
fn what_the_program_holds_is_not_counted() {
  for (dups, body) in [
    // Read, or read out of it, by this or by what it's given to.
    (0, "names[n].length() + names.length()"),
    (0, "count(names) + count(both.b)"),
    (0, "(for x in names |0| |acc| acc + x.length())"),
    (0, "counts.get_or(names[n], 0)"),
    // What's kept is counted, and what it's from isn't.
    (1, "[names[n], \"a\"].join(\"\").length()"),
    (1, "names.push(\"a\").length()"),
    (1, "both.a.push(\"a\").length()"),
    // One that's set again may be let go of while it's read.
    (1, "again[n].length()"),
  ] {
    let source = format!(
      "struct Both {{ a: [string], b: [string] }}
       f made(n: i32): [string] = for i in 0..n {{ \"n${{i}}\" }}
       f count(xs: [string]): i32 = for x in xs |0| |acc| acc + x.length()
       let size = (while false |3| |n| n + 1) as i32
       let names = made(size)
       let both = Both {{ a: made(size), b: made(size) }}
       let again = made(size)
       let counts = for x in names |[:]| |m| m.set(x, 1)
       f go(n: i32): i32 = {}
       print(go(size - 1))",
      body
    );
    let text = with_mir(&source, |program, generator| {
      // (Nothing but a test's `with let` does this to a name of the program's.)
      let store = program.main.blocks.iter_mut().find_map(|b| {
        let is_it = |i: &super::Inst| matches!(&i.op, Op::StoreGlobal(name, _) if name == "again");
        let at = b.insts.iter().position(is_it)?;
        Some((b, at))
      });
      if let Some((block, at)) = store {
        let Op::StoreGlobal(name, v) = block.insts[at].op.clone() else {
          unreachable!()
        };
        block.insts[at].op = Op::ReplaceGlobal(name, v);
      }
      super::insert_rc_program(program, generator);
      program.to_string()
    });
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    assert_eq!(go.matches("  dup ").count(), dups, "{}\n{}", body, go);
  }
}

/// How many counts go up and down in a function that's given a struct and doesn't give it back.
#[test]
fn fields_are_taken_from_what_is_dropped() {
  for (dups, drops, body) in [
    // Each field is taken, and the ones that aren't read are dropped.
    (0, 0, "Made { a: m.a.push(n), b: m.b.push(n), c: m.c }"),
    (0, 1, "Made { a: m.a.push(n), b: m.b, c: xs }"),
    (1, 2, "Made { a: m.a.push(n), b: xs, c: xs }"),
    // It's used again, so it holds them still.
    (
      4,
      3,
      "{ let to = Made { a: m.a.push(n), b: m.b, c: m.c }; if n > m.a.length() { to } else { m } }",
    ),
    // One field twice: it's taken once.
    (1, 1, "Made { a: m.a.push(n), b: m.a, c: m.c }"),
    (
      1,
      4,
      "{ let o = made(n); let a = o.a; let b = o.a; Made { a: [a.length() as i32, b.length() as i32], b: [n], c: [n] } }",
    ),
  ] {
    let source = format!(
      "struct Made {{ a: [i32], b: [i32], c: [i32] }}
       f made(n: i32): Made = Made {{ a: [n], b: [n], c: [n] }}
       f go(m: Made, n: i32, xs: [i32]): Made = {}
       f show(xs: [i32], n: i32) {{ print(go(Made {{ a: xs, b: xs, c: xs }}, n, xs).a.length()) }}",
      body
    );
    let text = mir_rc_for(&source);
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    let count = |op: &str| go.matches(op).count();
    assert_eq!(
      (count("  dup "), count("  drop ")),
      (dups, drops),
      "{}\n{}",
      body,
      go
    );
  }
}

/// A field isn't taken from an object that's dropped later on, after an update: that would find it held
/// once, and change what the object still has.
#[test]
fn what_a_match_takes_apart_is_taken() {
  // `name` is given back, out of a variant in a variant in a task: each was `dup`ed, and then what it was in dropped.
  let mir = mir_rc_for(
    "f given(n: i32): Task<i32> = if n < 0 { given(n + 1).await } else { n }
enum Found { At { name: string }, Nowhere }
f found(n: i32): Task<Result<Found, string>> {
  let n = given(n).await
  if n == 1 { Result::Err(\"no\")? }
  if n == 2 { Found::Nowhere } else { Found::At { name: \"a${n}\" } }
}
f name_of(n: i32): Task<string> = match found(n).await {
  Result::Ok(Found::At { name }) => name,
  _ => \"\",
}
print(name_of(3).await)",
  );
  let start = mir.find("f_name_of").expect("the function");
  let body = &mir[start..];
  let body = &body[..body.find("\n}").expect("its end")];
  assert!(body.contains("take_result"), "{body}");
  assert!(!body.contains("dup "), "{body}");
}

#[test]
fn a_field_is_only_taken_just_before() {
  for (between, dups) in [(false, 0), (true, 1)] {
    let mut b = FunctionBuilder::new("f_go", Kind::Array(0));
    let m = b.param(Kind::Object(0), Some("m"));
    let n = b.param(Kind::Number, Some("n"));
    let a = b.emit(Kind::Array(0), Op::Field(m, 0));
    b.emit_void(Op::Dup(a));
    if !between {
      b.emit_void(Op::Drop(m));
    }
    let to = b.emit(Kind::Array(0), Op::ArrayPush(a, n));
    if between {
      b.emit_void(Op::Drop(m));
    }
    b.ret(to);
    let mut f = b.finish();
    super::fields::take_fields(&mut f, |_| vec![(0, Kind::Array(0))]);
    let insts = &f.blocks[0].insts;
    let counted = insts.iter().filter(|i| matches!(i.op, Op::Dup(_)));
    assert_eq!(counted.count(), dups, "{:?}", insts);
    let dropped = insts.iter().filter(|i| matches!(i.op, Op::Drop(_)));
    assert_eq!(dropped.count(), dups, "{:?}", insts);
  }
}

/// Which large values a function points to where they are to pass them, and which it copies.
#[test]
fn large_values_are_pointed_to_while_they_are_held() {
  use super::by_pointer::ByPointer;
  for (in_place, copied, body) in [
    // Its own parameter, whole and a part of it, and what's in an array or a box that it's lent.
    (1, 0, "take(r)"),
    (1, 0, "take(b.r)"),
    (1, 0, "take(rs[0])"),
    (2, 0, "match e { E::End => 0, E::In { r, more } => take(r) + take(b.r) + go(r, rs, b, more) }"),
    (1, 0, "for x in rs |0| |n| n + take(x)"),
    // An array of its own that's used after, unlike for the second, or is let go of when the loop is done.
    (1, 1, "(let own = [made(r.a), made(r.b)]; let n = take(own[r.b]); n + take(own[r.a]))"),
    (1, 0, "(let own = [made(r.a), made(r.b)]; for x in own |0| |n| n + take(x))"),
    // One that's let go of once it's read, or that's changed.
    (0, 1, "(let own = [made(r.a), made(r.b)]; take(own[r.a]))"),
    (0, 1, "(let own = [made(r.a), made(r.b)]; let x = own[r.a]; let next = own.set(0, made(r.a)); take(x) + next.length() as i32)"),
    // Something that isn't in memory yet.
    (0, 1, "take(made(r.a))"),
    (0, 1, "(let x = made(r.a); take(x) + x.a)"),
    // Too small to be passed by pointer.
    (0, 0, "small(S { a: r.a, b: r.b, c: 1, d: 2 })"),
  ] {
    let body = body.strip_prefix('(').filter(|b| b.starts_with("let ")).map_or(
      format!("= {body}"),
      |b| format!("{{ {} }}", b.strip_suffix(')').expect("its end")),
    );
    let source = format!(
      "struct R {{ a: i32, b: i32, c: string, d: i32, e: i32 }}
       struct S {{ a: i32, b: i32, c: i32, d: i32 }}
       struct B {{ n: i32, r: R }}
       enum E {{ End, In {{ r: R, more: E }} }}
       f made(n: i32): R = R {{ a: n, b: n, c: \"c${{n}}\", d: n, e: n }}
       f take(r: R): i32 = r.a + r.c.length()
       f small(s: S): i32 = s.a + s.d
       f go(r: R, rs: [R], b: B, e: E): i32 {body}
       f g(n: i32) {{ let r = made(n)
         let e = if n > 1 {{ E::End }} else {{ E::In {{ r: r, more: E::End }} }}
         go(r, [r, made(n + 1)], B {{ n: n, r: r }}, e) }}"
    );
    let found = with_mir(&source, |program, generator| {
      super::insert_rc_program(program, generator);
      let by_pointer = ByPointer::of(program, |k| generator.is_large(k), |_| false);
      let go = program.functions.iter().find(|f| f.name.starts_with("f_go__"));
      let go = go.expect("a `go`");
      let mut found = (0, 0);
      for i in go.blocks.iter().flat_map(|b| &b.insts) {
        let Op::Call { func, args } = &i.op else {
          continue;
        };
        // (`go` is given more than what's asked about.)
        let asked = if *func == go.name { 0 } else { args.len() };
        for n in (0..asked).filter(|n| by_pointer.param(func, *n)) {
          if by_pointer.in_place(&go.name, i.dest, n) {
            found.0 += 1;
          } else {
            found.1 += 1;
          }
        }
      }
      found
    });
    assert_eq!(found, (in_place, copied), "{}", body);
  }
}

/// How many elements each still reads, and how many it has already as they were the last ones made.
#[test]
fn what_was_pushed_last_is_not_read_back() {
  for (reads, kept, body) in [
    // Where it is by the array's length, by the loop's index, and by a range of the program's.
    (
      0,
      1,
      "for i in 0..n |[0]| |a| a.push(a[a.length() - 1] + i)",
    ),
    (0, 1, "for i in 0..n |[0]| |a| a.push(a[i] + 1)"),
    (1, 1, "for x in xs |[0]| |a, i| a.push(a[i] + x)"),
    (0, 1, "for i in 3..n |[0]| |a| a.push(a[i - 3] + 1)"),
    (0, 1, "for i in 0..n |[0, 1]| |a| a.push(a[i + 1] + 1)"),
    // It's one before the last here.
    (1, 0, "for i in 0..n |[0, 1]| |a| a.push(a[i] + 1)"),
    (1, 1, "for i in 0..n |[0, 1]| |a| a.push(a[i] + a[i + 1])"),
    (1, 0, "for i in 1..n |[0]| |a| a.push(a[i] + 1)"),
    (
      1,
      0,
      "for i in 0..n |[0, 1]| |a| a.push(a[a.length() - 2] + 1)",
    ),
    (
      1,
      1,
      "{ let a = xs.push(n); [a[a.length() - 2] + a[a.length() - 1]] }",
    ),
    // Two for each round.
    (
      0,
      1,
      "for i in 0..n |[0]| |a| a.push(a[a.length() - 1]).push(i)",
    ),
    (1, 0, "for i in 0..n |[0]| |a| a.push(a[i]).push(i)"),
    // Rounds that may push nothing: it's the last by the length, and maybe not by the index.
    (
      0,
      1,
      "for i in 0..n |[0]| |a| if i % 3 == 0 { a.push(a[a.length() - 1] + i) } else { a }",
    ),
    (
      1,
      0,
      "for i in 0..n |[0]| |a| if i % 3 == 0 { a.push(a[i] + i) } else { a }",
    ),
    (
      0,
      2,
      "for i in 0..n |[0]| |a| if i % 3 == 0 { a.push(a[i] + i) } else { a.push(a[i]) }",
    ),
    // Set, at the end and elsewhere.
    (
      0,
      1,
      "for i in 0..n |[0]| |a| a.push(i).set(a.length(), a[a.length() - 1] + i)",
    ),
    (1, 0, "for i in 0..n |[0]| |a| a.push(a[i] + 1).set(0, i)"),
    // From an array whose last isn't known, or that may have none.
    (1, 0, "for i in 0..n |xs| |a| a.push(a[a.length() - 1] + i)"),
    (
      1,
      0,
      "for i in 0..n |[]| |a| if i == 0 { a.push(1) } else { a.push(a[i - 1]) }",
    ),
    // After its loop, and without one.
    (
      0,
      1,
      "{ let a = for i in 0..n |[0]| |a| a.push(i); [a[a.length() - 1]] }",
    ),
    // (`n` may be less than 0.)
    (1, 0, "[(for i in 0..n |[0]| |a| a.push(i))[n]]"),
    (0, 1, "{ let a = xs.push(n); [a[a.length() - 1]] }"),
    // Of 32 bits, a count may be another number.
    (
      1,
      0,
      "for i in 0..n |[0]| |a| a.push(a[((((a.length() - 5) as u32) as i64) + 4) as i32])",
    ),
    // Something that's counted.
    (
      1,
      0,
      "{ let a = for i in 0..n |[\"a\"]| |a| a.push(a[i]); [a.length()] }",
    ),
  ] {
    let source = format!(
      "f go(xs: [i32], n: i32): [i32] = {}
       f g(xs: [i32], n: i32) {{ go(xs, n) }}",
      body
    );
    let text = with_mir(&source, |program, generator| {
      super::keep_last(program);
      super::insert_rc_program(program, generator);
      super::verify_program(program, generator).expect("verifying");
      program.to_string()
    });
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    let found = (
      go.matches(" = get ").count(),
      go.matches(" = same_bits ").count(),
    );
    assert_eq!(found, (reads, kept), "{}\n{}", body, go);
  }
}

/// A function that reads the last element of an array has a version that's given that, for where
/// it's known.
#[test]
fn a_function_is_given_the_last_element_it_reads() {
  let text = mir_rc_for(
    "f newest(a: [i32]): i32 = if a.length() > 0 { a[a.length() - 1] } else { 0 }
     f go(n: i32): [i32] = for i in 0..n |[0]| |a| a.push(newest(a) + i)
     f other(xs: [i32]): i32 = newest(xs)
     f g(xs: [i32], n: i32) { go(n).push(other(xs)) }",
  );
  let function = |name: &str| {
    let found = text.split("\n}").find(|f| {
      let start = f.trim_start().lines().next().unwrap_or("");
      start.starts_with(&format!("fn f_{name}__")) || start.contains(&format!("fn f_{name}__"))
    });
    found.unwrap_or_else(|| panic!("no `{name}` in {text}"))
  };
  assert!(function("go").contains(".last("), "{text}");
  assert!(!function("other").contains(".last("), "{text}");
  assert_eq!(text.matches("fn f_newest__").count(), 2, "{text}");
  assert_eq!(text.matches(" = get ").count(), 1, "{text}");
}

/// The same source is the same program each time: nothing goes by the order of a hash set.
#[test]
fn a_program_is_lowered_the_same_way_each_time() {
  for body in [
    "for x in xs |n| |a| a + x * x + n",
    "for i in 0..n |0| |a| a + xs[i] * ys[i] + xs[i]",
    "for i in 0..n |{ a: 0, b: 1 }| |s| { a: s.a + i * n + 3, b: s.b + i * 2 + n }",
    "(for i in 0..n { xs[i] + ys[i + 1] * n }).length()",
    "for i in 0..n |0.5| |a| a + fs[i] * gs[i] * hs[i + n]",
  ] {
    let source = format!(
      "f go(xs: [i32], ys: [i32], fs: [f64], gs: [f64], hs: [f64], n: i32) = {}
       f g(xs: [i32], ys: [i32], fs: [f64], gs: [f64], hs: [f64], n: i32) {{ go(xs, ys, fs, gs, hs, n) }}",
      body
    );
    let first = mir_rc_for(&source);
    for _ in 0..20 {
      assert_eq!(mir_rc_for(&source), first, "{}", body);
    }
  }
}

/// Whether the array each gives is made with room for all of its elements, and how many `push`es
/// are left.
#[test]
fn a_loop_that_pushes_each_round_makes_room_first() {
  for (rooms, pushes, body) in [
    // From nothing, and from some.
    (1, 0, "for x in xs |[0]| |a| a.push(x)"),
    (1, 1, "for i in 0..n |[0, n]| |a| a.push(a[i] + a[a.length() - 1])"),
    (1, 1, "for i in 3..n |[0]| |a| a.push(a.length() + i)"),
    (1, 1, "for i in n..5 |[0]| |a| a.push(i)"),
    // (Those are of any length, so there's the loop as it was too. These aren't.)
    (1, 0, "for i in 0..100 |[0]| |a| a.push(a[i] + n)"),
    (1, 1, "for i in 0..100000000 |[0]| |a| a.push(a[i] + n)"),
    (1, 0, "for i in 2..xs.length() |[0]| |a| a.push(xs[i - 1])"),
    (1, 0, "for i in 0..(xs.length() - 1) |[0]| |a| a.push(xs[i + 1])"),
    (1, 1, "for i in 0..(xs.length() - -100000000) |[0]| |a| a.push(i)"),
    (0, 1, "for i in 0..n |[0]| |a| a.push(for y in xs |0| |s| s + y * i)"),
    (1, 0, "for x in xs |[0]| |a| if x > n { a.push(x) } else { a.push(n) }"),
    (
      1,
      0,
      "for x in xs |[0]| |a| { let b = a.push(x); if b[b.length() - 1] > n { b } else { b } }",
    ),
    // One for each round of the outer loop, by what the inner one adds up.
    (
      1,
      0,
      "for x in xs |[0]| |a| a.push(for y in xs |0| |s| s + y * a[a.length() - 1])",
    ),
    // What's worked out for it may stop the program.
    (1, 0, "for x in xs |[0]| |a| a.push(n / x + xs[x])"),
    // Rounds that push none, or two.
    (0, 1, "for x in xs |[0]| |a| if x > n { a.push(x) } else { a }"),
    (0, 2, "for x in xs |[0]| |a| a.push(x).push(x)"),
    // Two of one array, of which the first would be written over.
    (
      0,
      2,
      "for x in xs |[0]| |a| { let b = a.push(x); let c = a.push(n); if b[b.length() - 1] > c[0] { c } else { c } }",
    ),
    // It may be left early, with what it has by then.
    (0, 1, "for x in xs |[0]| |a| { if x > n { break a }; a.push(x) }"),
    (0, 1, "for x in xs |[0]| |a| { if x > n { break xs }; a.push(x) }"),
    // It's pushed to, and given to the next round as it was.
    (0, 1, "for x in xs |[0]| |a| if a.push(x)[a.length()] > n { a } else { a }"),
    // It's used as a whole, or something else is.
    (0, 1, "for x in xs |[0]| |a| a.push(all(a))"),
    (0, 1, "for x in xs |[0]| |a| a.set(0, x).push(x)"),
    (0, 1, "for x in xs |xs| |a| a.push(x)"),
  ] {
    let text = mir_rc_for(&format!(
      "f all(xs: [i32]): i32 = for x in xs |1| |s| if s > 9 {{ s }} else {{ s + x }}
       f go(xs: [i32], n: i32): [i32] = {}
       f g(xs: [i32], n: i32) {{ go(xs, n) }}",
      body
    ));
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    let found = (go.matches(" = reserve ").count(), go.matches(" = push ").count());
    assert_eq!(found, (rooms, pushes), "{}\n{}", body, go);
  }
}

/// Fields read ahead of an `if` are only counted on the side that needs them.
#[test]
fn counts_go_to_the_side_that_needs_them() {
  let walk = "struct Walk { seen: [boolean], best: [i32], next: [i32] }\n";
  // The function, and how many `dup`s and `drop`s there are in it.
  for (dups, drops, function) in [
    // All of them are given back as they were, or taken over.
    (
      0,
      4,
      "f go(w: Walk, x: i32): Walk = if w.seen[x] { w } else {
         Walk { seen: w.seen.set(x, true), best: w.best.push(x), next: w.next.push(x) }
       }",
    ),
    // One of them is taken, and the others let go of with the rest.
    (
      0,
      3,
      "f go(w: Walk, x: i32): [i32] = if x > 3 { w.best } else { [x] }",
    ),
    // Needed on both, so it's taken ahead of them.
    (
      0,
      2,
      "f go(w: Walk, x: i32): [[i32]] = { let b = w.best; if x > 3 { [b, [x]] } else { [[x], b] } }",
    ),
  ] {
    let text = mir_rc_for(&format!(
      "{}{}\nf g(w: Walk, x: i32) {{ go(w, x) }}",
      walk, function
    ));
    let go = text.split("fn f_go__").nth(1).expect("a `go`");
    let go = go.split("\n}").next().expect("its end");
    let found = (go.matches("\n  dup ").count(), go.matches("\n  drop ").count());
    assert_eq!(found, (dups, drops), "{}\n{}", function, go);
  }
}

#[test]
fn a_loop_takes_the_elements_of_an_array_thats_its_own() {
  let takes = |body: &str| {
    let mir = mir_rc_for(&format!(
      "f made(n: i32): [[i32]] = for i in 0..n {{ for j in 0..3 {{ i + j }} }}
f sum(xs: [i32]): i32 = for x in xs |0| |acc| acc + x
struct Row {{ cells: [i32], name: string }}
f rows(n: i32): [Row] = for x in made(n) {{ Row {{ cells: x, name: \"${{n}}\" }} }}
f g(n: i32, given: [[i32]]) {{ {body} }}"
    ));
    let from = mir.find("fn f_g__").expect("a version of `g`");
    let of_g = &mir[from..from + mir[from..].find("\n}").expect("its end")];
    of_g
      .lines()
      .filter(|l| l.trim().starts_with("take "))
      .count()
  };
  for (body, times) in [
    ("print(for x in made(n) { x.push(n) })", 1),
    ("print(for x in given { x.push(n) })", 1),
    ("print(for x in made(n) where x[0] > 1 { x })", 1),
    (
      "print(for r in rows(n) { Row { ...r, cells: r.cells.push(n) } })",
      1,
    ),
    (
      "let xs = made(n); let ys = for x in xs { x.push(n) }; print(ys); print(xs.length())",
      1,
    ),
    (
      "print(for m in [made(n), given] { for x in m { x.push(n) } })",
      2,
    ),
    // It's only read, so there's nothing to save.
    ("print(for x in made(n) { sum(x) })", 0),
    // The array's still used: after the loop, in it, by a function, or by another loop.
    (
      "let xs = made(n); let ys = for x in xs { x.push(n) }; print(ys); print(xs)",
      0,
    ),
    (
      "let xs = made(n); print(for x in xs { x.push(xs[0][1]) })",
      0,
    ),
    (
      "let xs = made(n); print(for x in xs { (x.push(n), xs) })",
      0,
    ),
    (
      "let xs = made(n); print(for i in 0..n { for x in xs { x.push(i) } })",
      0,
    ),
  ] {
    assert_eq!(takes(body), times, "{body}");
  }
}

/// Which blocks dominate which is as by the definition: of graphs of all shapes, with parts that nothing goes to.
#[test]
fn dominators_are_those_on_every_way() {
  use std::collections::HashSet;
  let mut state = 1u64;
  let mut random = |below: usize| {
    state = state
      .wrapping_mul(6364136223846793005)
      .wrapping_add(1442695040888963407);
    (state >> 33) as usize % below
  };
  for _ in 0..2000 {
    let n = 1 + random(12);
    let next: Vec<Vec<usize>> = (0..n)
      .map(|_| (0..random(4)).map(|_| random(n)).collect())
      .collect();
    let from = |b: usize| (0..n).filter(|p| next[*p].contains(&b)).collect::<Vec<_>>();
    // All of them, until one's found that isn't among those of all that go to it.
    let mut each: Vec<HashSet<usize>> = vec![(0..n).collect(); n];
    each[0] = HashSet::from([0]);
    let mut changed = true;
    while changed {
      changed = false;
      for b in 1..n {
        let mut of = from(b).into_iter().map(|p| each[p].clone());
        let first = of.next().unwrap_or_default();
        let mut new = of.fold(first, |all, one| &all & &one);
        new.insert(b);
        changed |= new != each[b];
        each[b] = new;
      }
    }
    let found = super::Dominators::of(&next);
    for (b, each) in each.iter().enumerate() {
      for by in 0..n {
        assert_eq!(
          found.has(b, by),
          each.contains(&by),
          "{by} of {b} in {next:?}"
        );
      }
    }
  }
}
