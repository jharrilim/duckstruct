pub use self::parser::Parse;
use self::parser::Parser;
use lexer::Lexer;
use sink::Sink;

mod event;
mod expressions;
mod marker;
mod operators;
mod parse_error;
pub use parse_error::ParseError;
pub mod parser;
mod parsers;
mod sink;
mod source;
mod statements;

pub fn parse(input: &str) -> Parse {
  let tokens: Vec<_> = Lexer::new(input).collect();
  let parser = Parser::new(&tokens);
  let events = parser.parse();
  let sink = Sink::new(&tokens, events);

  sink.finish()
}

#[cfg(test)]
mod tests {
  use super::*;
  use serde::Serialize;

  #[derive(Serialize)]
  struct ParseInfo {
    code: &'static str,
  }

  macro_rules! parse_snapshot {
    ($code:expr) => {
        let parse_info = ParseInfo { code: $code };
        let parse = parse($code);
        insta::with_settings!({
          info => &parse_info,
        }, {
          insta::assert_snapshot!(&parse.debug_tree());
        });
    };
  }

  #[test]
  fn parse_nothing() {
    let parse = parse("");
    assert_eq!(parse.debug_tree(), r#"Root@0..0"#);
  }

  #[test]
  fn parse_number() {
    let code = "123";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_decimal_number() {
    let code = "12.75";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_decimal_addition() {
    let code = "0.1 + 0.2";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_suffixed_numbers_and_casts() {
    let code = "-1_000i64 as f64 * 2.5f32 as f64 + !x as u8";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_method_call_on_integer_literal() {
    let code = "1.inc()";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_method_call_on_decimal_literal() {
    let code = "1.5.inc()";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_variable_ref() {
    let code = "aVariableName";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_simple_infix_expression() {
    let code = "1+2";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_negation() {
    let code = "-10";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_tuples() {
    let code = "let t: (i32, (string,)) = (1, (\"a\",))\nprint(t.1.0, (t), (2, 3,))";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_tuple_patterns() {
    let code = "let (a, [b, (c, _)]) = x\nfor (i, { key }) in ys { i }\nmatch t { (q, 0) => q, (_, Option::Some(value)) => value }";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_tuple_structs() {
    let code = "pub struct Meters(f64)\nenum Out<T> { Good(T), Two(T, [string],), Bad }\nlet Meters(x) = m\nf g(Meters(a), b) = match a { Out::Good(Meters(0)) => b }\nfor units::Meters(m) in ms { m }";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_nested_parentheses() {
    let code = "((((10))))";
    parse_snapshot!(code);
  }

  #[test]
  fn parentheses_affect_precedence() {
    let code = "5*(2+1)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_number_preceded_by_whitespace() {
    let code = "   9876";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_number_followed_by_whitespace() {
    let code = "999   ";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_number_surrounded_by_whitespace() {
    let code = " 123     ";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_comment() {
    let code = "// hello!";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_boolean_literal_true() {
    let code = "true";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_boolean_literal_false() {
    let code = "false";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_string_literal() {
    let code = "\"hello\"";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_string_literal_empty() {
    let code = "\"\"";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_byte_literals() {
    let code = r#"let a = b"GET\r\n"
let e = b""
let c = b"x" + b"\x89""#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_regex_literals() {
    let code = r#"let a = re"\d+\"x"
let e = re""
print(re"a|b".is_match("b"))"#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_byte_literal_in_match_and_patterns() {
    let code = r#"match m { b"GET" => 1, b"POST" where ok => 2, _ => 3 }
let { kind: b"a" } = v"#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_name_b_then_string_is_not_a_byte_literal() {
    // `b "x"`: the name `b`, then a string, which can't follow it.
    let code = r#"let a = b "x""#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_let_statement() {
    let code = "let x = 100;";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_destructuring() {
    let code = "let { x, y } = x;";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_destructuring_field_alias() {
    let code = "let { x: asd, y } = z;";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_array_destructuring() {
    // might want to treat _ as a special ident at some point
    let code = "let [_, y] = x;";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_nested_patterns() {
    let code = "let [{ x, }, z] = weel;";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_function_expression() {
    let code = r#"
      f double(x) = x * 2;
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_anonymous_function_expression() {
    let code = r#"
      f(x) = x / 2;
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_function() {
    let code = r#"
      f upper(x) {
        let y = x * 5;
        y + 100
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_function_definition_with_multiple_arguments() {
    let code = r#"
      f add(x, y) = x + y;
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_let_expression_followed_by_f_definition() {
    let code = r#"
      let x = 10;
      f y(x) = x * 2;
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_if_condition() {
    let code = r#"
      if x > 0 {
        x + 1
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_if_condition_with_else() {
    let code = r#"
      if x > 0 {
        x + 1
      } else {
        x - 1
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_and_expression() {
    let code = "x && y";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_or_expression() {
    let code = "x || y";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_conditional_assignment() {
    let code = "let x = if true { 1 } else { 2 }";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_function_call() {
    let code = "foo()";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_function_call_with_argument() {
    let code = "foo(1)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_immediately_invoked_function() {
    let code = "(f() = { 1 })()";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_curried_function_let_assignment() {
    let code = "let add = f(x) = f(y) = x + y";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_curried_function_invocation() {
    let code = "add(1)(2)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_empty_array_expression() {
    let code = "[]";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_array_expression() {
    let code = "[1, 2, 3]";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_two_dimensional_array_expression() {
    let code = "[[1, 2], [3, 4]]";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_array_expression_with_trailing_comma() {
    let code = "[1, 2, 3,]";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_map_expression() {
    let code = "[\"a\": 1, n + 1: [2], P { x: 1 }: f(y) = y]";
    parse_snapshot!(code);
    assert_eq!(parse(code).errors, []);
  }

  #[test]
  fn parse_empty_map_expression() {
    let code = "let m = [:]";
    parse_snapshot!(code);
    assert_eq!(parse(code).errors, []);
  }

  #[test]
  fn parse_maps_where_values_go() {
    for code in [
      "let m = [\n  \"a\": 1,\n  \"b\": 2,\n]",
      "let m = [1: [2: 3], 4: [:]]",
      "let m = [ : ]",
      "for x in xs |[:]| |acc| acc.set(x, 1)",
      "if [:] == m { 1 } else { 2 }",
      "print([\"a\": 1][\"a\"])",
      "for { key, value } in [\"a\": 1] { print(key) }",
      "let m = [shapes::SIDES: 1, g(x): 2, (a): b]",
    ] {
      assert_eq!(parse(code).errors, [], "{}", code);
    }
  }

  #[test]
  fn parse_maps_with_mistakes() {
    for code in [
      // An entry without a value, a key without one after entries, and a value after an
      // array's element.
      "let m = [\"a\":]",
      "let m = [\"a\": 1, \"b\"]",
      "let m = [1, 2: 3]",
      "let m = [: 1]",
      "let m = [:",
      "let m = [1: 2",
      "let m = [1: 2 3: 4]",
      "let m = [:, 1: 2]",
    ] {
      let parsed = parse(code);
      assert!(!parsed.errors.is_empty(), "{}", code);
      assert_eq!(parsed.syntax().text().to_string(), code);
    }
  }

  #[test]
  fn parse_funky_array_expression() {
    let code = "[(1 + 4), \"h[e]llo\", { let x = 1; x + 1 }]";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_array_assignment() {
    let code = "let x = [1, 2, 3];";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_array_assignment_with_destructuring() {
    let code = "let [x, y] = [1, 2];";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_function_as_an_argument() {
    let code = "foo(f(x) = x + 1)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_unary_negation() {
    let code = "-x";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_unary_not() {
    let code = "!x";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_unary_not_higher_precedence_than_and() {
    let code = "!x && y";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_expression_with_many_different_precedences() {
    let code = "-(x + -y * z - 1 / 2)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_object_literal() {
    let code = r#"
      {
        x: 1,
        y: "yes",
        z: f(x) = x + 1,
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_empty_braces_as_a_value_are_an_object() {
    let code = "let o = {}\nshow({})";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_empty_braces_where_a_block_goes_are_a_block() {
    let code = "for x in xs {}\nif done {} else {}\nf nothing() {}";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_nested_object_literal() {
    let code = r#"
      {
        x: 1,
        y: "yes",
        z: f(x) = x + 1,
        a: {
          b: [2],
          c: "no",
        }
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_object_field_accessor() {
    let code = "x.y";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_object_field_accessor_with_function_call() {
    let code = "x.y()";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_object_field_accessor_with_function_call_with_argument() {
    let code = "x.y(1)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_object_field_accessor_multiple() {
    let code = "x.y.z";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_object_field_accessor_on_function_call_expression() {
    let code = "hello(\"world\").to_uppercase()";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_conditional_with_multiple_statements() {
    let code = r#"
      if x > 0 {
        let a = x + 1
        a * 10
      } else {
        x
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_for_expression() {
    let code = r#"
      for x in xs {
        let asd = 1;
        x + asd
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_let_for_simple_body() {
    let code = "let a = for x in [1, 2, 3] x;";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_for_in_where_expression() {
    let code = r#"
      for x in xs where x > 0 {
        x
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_for_expression_with_accumulator() {
    let code = r#"
      for x in xs |acc| {
        acc + x
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_for_in_where_expression_with_accumulator() {
    let code = r#"
      for x in xs where x > 0 |acc| {
        acc + x
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_for_fold_without_an_index() {
    parse_snapshot!("for x in xs |0| |acc| acc + x");
  }

  #[test]
  fn parse_for_fold_from_the_first_element() {
    parse_snapshot!("for x in xs || |acc, i| acc + x");
  }

  #[test]
  fn parse_for_fold_from_the_first_element_with_where_and_no_index() {
    parse_snapshot!("for x in xs where x > 0 || |acc| acc + x");
  }

  #[test]
  fn parse_with_let() {
    // As a value, with `{` after what's opened starting the block.
    let code = "let line = with let conn = connect(address).await? {\n  conn.read()\n}";
    assert!(parse(code).errors.is_empty());
    parse_snapshot!(code);
  }

  #[test]
  fn parse_extern_block() {
    let code = "extern \"c\" {\n  f strlen(s: string): u64\n  f c_abs(n: i32): i32 = \"abs\"; f exit(code: i32)\n}";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn parse_extern_js_block() {
    let code = "pub extern \"js\" {\n  type Node: EventTarget {\n    f new(type: string): Node\n    let kind: string = \"nodeKind\"\n    text: Option<string>\n    f add(self, all: ...(Node | string), deep?: boolean) = \"addAll\"\n  }\n  type NodeOf = match { \"a\" => Node, _ => EventTarget }\n  let top: Node\n  f fetch(url: string): NodeOf<url>\n}";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn parse_extern_js_from_a_package() {
    let code =
      "pub extern \"js\" from \"@far/away\" {\n  let depth: i32\n}\nadd(1, ...xs)\nlet from = 1";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  /// What crosses as something else, options, one of some strings, and what's a type's own.
  #[test]
  fn parse_extern_js_types() {
    let code = "extern \"js\" {\n  type Size: Base = { width?: f64 = \"w\"; unit: Unit }\n  type Unit = \"px\" | \"em\"\n  type Any = _\n  type Numbers = [f32]\n  type Several = Numbers | bytes\n  type Module = \"WebAssembly.Module\" {\n    let ::most: i32\n    f for(self): [(string, string)]\n    f go(self): Filled<a>\n    f go(self, a: i32)\n  }\n}";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn parse_setting_a_property() {
    let code = "el.id = \"a\" + b\nf g(x) = { x.id = 1; x.id == 2 }";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn parse_keywords_as_the_names_of_members() {
    let code = "cache.match(a.in, { in: 1, f: 2 }.f)\na.as.type";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn parse_extern_block_from_a_library() {
    let code = "extern \"c\" from \"moofile\" {\n  f moofile_version(): string\n}";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn extern_block_holds_only_functions() {
    assert!(!parse("extern \"c\" {\n  let x = 1\n}").errors.is_empty());
    assert!(!parse("extern \"c\" {\n  f f2(): i32 { 1 }\n}")
      .errors
      .is_empty());
  }

  #[test]
  fn extern_and_from_are_names_elsewhere() {
    for code in [
      "let extern = 1\nextern + 1",
      "f extern(x) = x\nextern(2)",
      "let from = \"a\"\nprint(from)",
    ] {
      assert!(
        parse(code).errors.is_empty(),
        "{}: {:?}",
        code,
        parse(code).errors
      );
    }
  }

  #[test]
  fn parse_extern_types_and_parameter_modes() {
    let code = "extern \"c\" {\n  type File\n  f fopen(path: string, mode: string): Option<File>\n  f fclose(file: take File): i32\n  f frexp(x: f64, exp: out i32): f64\n}";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn parse_extern_struct_with_a_fixed_array() {
    let code = "extern \"c\" {\n  struct Tm { sec: i32, tag: [u8; 3] };\n  f gmtime_r(t: Buffer<i64>, tm: out Tm)\n}";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn parse_c_function_pointer_types() {
    let code =
      "extern \"c\" {\n  f on_ring(listener: keep extern f(context, i32), data: context)\n}";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn parse_exported_function() {
    let code = "export f duck_sum(a: i32, b: i32): i32 = a + b";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn parse_exported_type_and_out_parameter() {
    let code = "export type duck_db = Db\nexport f duck_open(path: string, db: out Option<Db>): i32 = (0, Option::None)";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn out_and_type_are_names_elsewhere() {
    let code = "let out = 1\nlet type = out + 1\nf g(out: number, type: number) = out + type";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
  }

  #[test]
  fn export_is_a_name_elsewhere() {
    let code = "let export = 1\nexport + 1";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
  }

  #[test]
  fn parse_c_function_pointer_type_declaration() {
    let code = "extern \"c\" {\n  type Open = f(base: i32, session: out Option<Session>): i32\n}";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn extern_and_keep_are_names_elsewhere_in_types() {
    for code in [
      "let keep = 1\nprint(keep)",
      "f g(keep: i32) = keep",
      "let extern = f(x) = x",
    ] {
      assert!(
        parse(code).errors.is_empty(),
        "{}: {:?}",
        code,
        parse(code).errors
      );
    }
  }

  #[test]
  fn parse_unsafe_block() {
    let code = "let text = unsafe { p.text() }";
    assert!(parse(code).errors.is_empty(), "{:?}", parse(code).errors);
    parse_snapshot!(code);
  }

  #[test]
  fn type_out_take_and_unsafe_are_names_elsewhere() {
    for code in [
      "let type = 1\nlet out = type\nlet take = out",
      "f g(out: i32, take: i32) = out + take",
      "extern \"c\" {\n  f g(out: i32): i32\n}",
      "let unsafe = true\nif unsafe { 1 } else { 2 }",
      "let unsafe = 1\nprint(unsafe)",
    ] {
      assert!(
        parse(code).errors.is_empty(),
        "{}: {:?}",
        code,
        parse(code).errors
      );
    }
    // A parameter named `out` isn't an `out` parameter.
    let tree = format!(
      "{:#?}",
      parse("extern \"c\" {\n  f g(out: i32): i32\n}").syntax()
    );
    assert!(!tree.contains("ExternMode"), "{}", tree);
  }

  #[test]
  fn with_is_a_name_elsewhere() {
    // Not right before `let`, `with` is a name like any other.
    for code in [
      "let with = 1\nwith + 1",
      "f with(x) = x\nwith(2)",
      "use with::{ a }",
      "f g(with: number) = with.abs()",
      // A `let` on the next line is a statement of its own.
      "let with = 1\nwith\nlet x = 2",
    ] {
      let parse = parse(code);
      assert!(parse.errors.is_empty(), "{}: {:?}", code, parse.errors);
      assert!(!parse.debug_tree().contains("WithExpression@"), "{}", code);
    }
  }

  #[test]
  fn parse_with_let_without_a_block() {
    parse_snapshot!("with let conn = open()\nprint(conn)");
  }

  #[test]
  fn parse_with_let_without_a_name() {
    parse_snapshot!("with let = open() { 1 }");
  }

  #[test]
  fn parse_test() {
    let code = "test \"halves ${n}\" {\n  assert(half(4) == 2)\n}\nprint(1)";
    assert!(parse(code).errors.is_empty());
    parse_snapshot!(code);
  }

  #[test]
  fn parse_test_of_a_library() {
    let code = "test describe(\"half\", f(it) { it(\"a\", f() { 1 }) })\ntest spec::run()";
    assert!(parse(code).errors.is_empty());
    parse_snapshot!(code);
  }

  #[test]
  fn test_is_a_name_elsewhere() {
    // Only at a file's top level, before a string or a call on the same line, does it start
    // a test.
    for code in [
      "let test = 1\ntest + 1",
      "f test(x) = x\ntest(2)",
      "use test::{ a }",
      "f g(test: string) = test.length()",
      "test\n\"a string of its own\"",
      "test\ng(1)",
      "let test = { test: 1 }\ntest.test",
    ] {
      let parse = parse(code);
      assert!(parse.errors.is_empty(), "{}: {:?}", code, parse.errors);
      assert!(!parse.debug_tree().contains("TestStatement@"), "{}", code);
    }
  }

  #[test]
  fn parse_test_without_a_block() {
    parse_snapshot!("test \"a name\"\nprint(1)");
  }

  #[test]
  fn parse_test_inside_a_block() {
    assert!(!parse("if a { test \"a name\" { 1 } }").errors.is_empty());
  }

  #[test]
  fn parse_bench() {
    let code = "bench \"halves ${n}\" {\n  half(4)\n}\nbench group(\"half\", f() { case(\"a\", f() = half(4)) })\nbench bench::run()";
    assert!(parse(code).errors.is_empty());
    parse_snapshot!(code);
  }

  #[test]
  fn bench_is_a_name_elsewhere() {
    for code in [
      "let bench = 1\nbench + 1",
      "f bench(x) = x\nbench(2)",
      "use bench::{ hidden }",
      "bench\n\"a string of its own\"",
      "bench\ng(1)",
      "let bench = { bench: 1 }\nbench.bench",
    ] {
      let parse = parse(code);
      assert!(parse.errors.is_empty(), "{}: {:?}", code, parse.errors);
      assert!(!parse.debug_tree().contains("BenchStatement@"), "{}", code);
    }
  }

  #[test]
  fn parse_while_expression() {
    let code = "while ready() {\n  step()\n}";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_while_expression_with_state() {
    // The condition reads the state, named after it; `{` after the condition starts the
    // body, not a struct literal.
    let code = "let steps = while n != 1 |27| |n| { if n % 2 == 0 { n / 2 } else { 3 * n + 1 } }";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_while_with_a_start_but_no_state_name() {
    let code = "while x < 3 |0| { x + 1 }";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_index() {
    let code = "xs[i + 1][0].name";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_block_comment() {
    let code = "let a = 1 /* one\n/* two */ */ + 2";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_interpolated_string() {
    let code = r#"let s = "a ${b + 1} c ${"d"}""#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_ranges() {
    // Looser than arithmetic: `0..(n - 1)`; tighter than comparison.
    let code = "let a = 0..n - 1\nlet b = 1..=n == xs";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_parenthesized_and() {
    let code = "(a == 1 && a < 2)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_parenthesized_or() {
    let code = "(a || b)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_or_of_parenthesized_and() {
    let code = "a || (b && c)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_and_of_parenthesized_or() {
    let code = "(a || b) && c";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_call_with_parenthesized_logic() {
    let code = "print(a > 0 || (a == 1 && a < 2))";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_remainder() {
    let code = "1 + 10 % 4 * 2";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_bitwise_precedence() {
    // `a | (b ^ (c & ((d << 1) + 2)))`, and `&` before `==`.
    let code = "a | b ^ c & d << 1 + 2 == ~e >> 3";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_bitwise_or_in_loop_heads() {
    // A `|` in a loop's head ends its parts; inside brackets it's `|` again.
    let code = "while (a | b) > 0 |(x | y)| |s| s | 1\nfor v in vs where (v & 1) == 0 |[a | b][0]| |acc| acc ^ v";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_nested_type_arguments_closed_by_shift() {
    let code = "let m: Map<string, Option<i32>> = x >> 1\nf g(h: Option<Option<i32>>, n: Map<i32, Option<i32>> | i32) = 1";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_for_object_pattern() {
    let code = "for { x, y: [a, ...rest] } in ps where x > 0 |0| |acc, i| acc + x";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_for_array_pattern() {
    let code = "for [k, v] in pairs { print(k + v) }";
    parse_snapshot!(code);
  }

  // Module / import syntax: use module::{item1, item2}
  #[test]
  fn parse_use_single_module_one_item() {
    let code = "use foo::{bar};";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_use_single_module_two_items() {
    let code = "use foo::{bar, baz};";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_use_with_trailing_comma() {
    parse_snapshot!("use helper::{ ONE, double, }");
    assert_eq!(parse("use helper::{ ONE, double, }").errors, []);
    assert_ne!(parse("use helper::{ , }").errors, []);
    assert_ne!(parse("use helper::{ ONE,, }").errors, []);
  }

  #[test]
  fn parse_use_of_a_whole_module() {
    parse_snapshot!("use geometry::units\nuse url");
    assert_eq!(parse("use url\nuse a::b;\nprint(url::x)").errors, []);
    assert_ne!(parse("use url::").errors, []);
  }

  #[test]
  fn parse_use_renaming_items() {
    parse_snapshot!("use base64::{ encode as b64, decode, }");
    assert_eq!(parse("use a::{ b as c, d as e }").errors, []);
    assert_ne!(parse("use a::{ b as }").errors, []);
    assert_ne!(parse("use a::{ as c }").errors, []);
  }

  #[test]
  fn parse_windows_line_endings() {
    let code = "let a = 1 // one\r\nlet b = [\r\n  a,\r\n]\r\n\r\nprint(b)\r\n";
    let parsed = parse(code);
    assert_eq!(parsed.errors, []);
    assert_eq!(parsed.syntax().text().to_string(), code);
    assert_eq!(parsed.syntax().children().count(), 3);
    // A `\r\n` ends a statement as `\n` does: this `(` isn't a call.
    assert_eq!(parse("a\r\n(b)").syntax().children().count(), 2);
  }

  #[test]
  fn parse_use_path_two_segments() {
    let code = "use std::collections::{map};";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_use_path_three_segments() {
    let code = "use std::collections::hash_map::{HashMap};";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_pub_let() {
    let code = "pub let x = 1;";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_pub_function_expression() {
    let code = "pub f double(x) = x + x;";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_pub_function_block() {
    let code = r#"
      pub f greet(x) {
        x + 1
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_struct_empty_no_errors() {
    let code = "struct Foo {}\nlet x = 1;\n";
    let parsed = parse(code);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
  }

  #[test]
  fn parse_struct_literal_empty() {
    let code = "let x = Foo { };";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_struct_literal_with_a_base() {
    let code = "P { ...a.b, x: 1 }";
    assert!(parse(code).errors.is_empty());
    parse_snapshot!(code);
  }

  #[test]
  fn struct_literal_bases_that_parse() {
    for code in [
      "P { ...p }",
      "P { ...p, }",
      "P { ...p\n  x: 1\n}",
      "P { ...g(1).await?, x }",
      "m::P { ...P { ...p, x: 1 }, y: 2 }",
      "print((if c { p } else { P { ...p, x: 1 } }))",
    ] {
      let parsed = parse(code);
      assert!(parsed.errors.is_empty(), "{}: {:?}", code, parsed.errors);
    }
  }

  #[test]
  fn parse_pub_struct_empty_no_errors() {
    let code = "pub struct Bar {}\n";
    let parsed = parse(code);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
  }

  #[test]
  fn parse_trait_declaration() {
    let code = r#"
      pub trait Renderable {
        f render(x);
        f name();
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_impl_block() {
    let code = r#"
      impl Renderable for Foo {
        f render(x) { x }
        f name() { "foo" }
      }
    "#;
    parse_snapshot!(code);
  }

  /// A type's own functions: `impl Type` without a trait.
  #[test]
  fn parse_type_functions() {
    let code = r#"
      impl Point {
        f origin() { Point { x: 0 } }
      }
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_path_expression_two_segments() {
    let code = "foo::bar";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_path_expression_three_segments() {
    let code = "foo::bar::baz";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_path_expression_in_function_call() {
    let code = "foo::bar(1)";
    parse_snapshot!(code);
  }

  #[test]
  fn parse_use_then_let() {
    let code = r#"
      use helper::{ONE};
      let x = ONE;
    "#;
    parse_snapshot!(code);
  }

  #[test]
  fn parse_use_and_pub_let_together() {
    let code = r#"
      use foo::bar::{quux};
      pub let one = 1;
      let two = quux;
    "#;
    parse_snapshot!(code);
  }

  mod error_tests {
    use super::*;

    #[test]
    fn an_or_in_a_for_head_is_still_an_or() {
      let parsed = parse("for x in a || b |0| |acc| acc + x");
      assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
      assert!(parsed.debug_tree().contains("Or@"));
      assert!(!parsed.debug_tree().contains("ForFromFirst"));
    }

    #[test]
    fn parse_error_on_incomplete_let_statement() {
      let code = "let x =\nlet y = 1";
      let parsed = parse(code);
      assert_eq!(parsed.errors.len(), 1);
    }

    #[test]
    fn parse_error_incomplete_let_recovery_span_on_following_let_line() {
      let code = "let x =\nlet y = 1";
      let parsed = parse(code);
      let nl = code.find('\n').unwrap();
      let start: usize = parsed.errors[0].range.start().into();
      assert!(
        start > nl,
        "error should be anchored past the first newline"
      );
    }

    #[test]
    fn parse_error_junk_after_equals_on_second_let_line() {
      let code = "let a = 123;\nlet b = )'(;\n";
      let parsed = parse(code);
      assert_eq!(parsed.errors.len(), 1);
      let start: usize = parsed.errors[0].range.start().into();
      let paren = code.find(')').expect("`)` token");
      assert_eq!(
        start, paren,
        "first error should start at the stray `)` on the second statement"
      );
    }

    #[test]
    fn parse_multiline_bad_stmt_one_error_then_call_parses() {
      let src = include_str!("../../../dscode/client/testFixture/parse-span.ds");
      let parsed = parse(src);
      assert_eq!(parsed.errors.len(), 1, "{:?}", parsed.errors);
      let after_let_line = src.find("let x = 1 + 2\n").expect("let line") + "let x = 1 + 2\n".len();
      let paren = after_let_line
        + src[after_let_line..]
          .find(')')
          .expect("stray `)` on expr line");
      let start: usize = parsed.errors[0].range.start().into();
      assert_eq!(start, paren);
      let tree = parsed.debug_tree();
      assert!(
        tree.contains("FunctionCallExpression"),
        "expected `print(x)` to parse; tree:\n{}",
        tree
      );
    }

    #[test]
    fn parse_error_on_lone_binary_op() {
      let code = "+";
      let parsed = parse(code);
      assert_eq!(parsed.errors.len(), 1);
    }

    #[test]
    fn parse_error_on_dangling_binary_op() {
      let code = "1 /";
      let parsed = parse(code);
      assert_eq!(parsed.errors.len(), 1);
    }

    /// Parse on a worker thread and fail instead of hanging if the parser stops making progress.
    pub(super) fn parse_terminates(code: &'static str) -> Parse {
      let (tx, rx) = std::sync::mpsc::channel();
      std::thread::spawn(move || {
        let _ = tx.send(parse(code));
      });
      rx.recv_timeout(std::time::Duration::from_secs(5))
        .unwrap_or_else(|_| panic!("parser did not finish on {:?}", code))
    }

    #[test]
    fn malformed_lists_finish_with_errors() {
      for code in [
        // `0 .5` is a field access with a number for the field name (what `0.5` lexed as
        // before decimal literals), which used to hang the argument list.
        "f(1 2)",
        "add(1 2)",
        "f(1 2",
        "f(",
        "f(1,",
        "f(let",
        "f(let x = 1)",
        "[1 2",
        "[",
        "[let",
        "{",
        "{ 1",
        "{ a: 1",
        "{ let",
        "{ a: }",
        "struct S { let",
        "trait T { let",
        "trait T { 1 }",
        "impl T for S { let",
        "impl T for S { 1 }",
        "let { a, 1 } = 2",
        "let [a, *] = 2",
        "let { a",
        "let [a",
        "f g(0 .5) { 1 }",
      ] {
        let parsed = parse_terminates(code);
        assert!(!parsed.errors.is_empty(), "expected errors for {:?}", code);
      }
    }

    #[test]
    fn an_unterminated_byte_literal_is_reported() {
      for code in [r#"let a = b"GET"#, r#"let a = b"x\""#] {
        let parsed = parse(code);
        assert_eq!(parsed.errors.len(), 1, "{}: {:?}", code, parsed.errors);
        assert_eq!(parsed.errors[0].code(), "parse::unterminated_string");
        assert_eq!(parsed.errors[0].message_body(), "unterminated byte literal");
        assert_eq!(
          parsed.errors[0].label(),
          "this byte literal is never closed"
        );
      }
    }

    #[test]
    fn new_is_reported_and_read_as_before() {
      // `new` isn't written any more: one error, and the literal still parses.
      for code in ["let p = new P { x: 1 }", "let o = new { a: 1 }"] {
        let parsed = parse(code);
        assert_eq!(parsed.errors.len(), 1, "{:?}", parsed.errors);
        assert_eq!(parsed.errors[0].code(), "parse::new");
      }
    }

    #[test]
    fn new_is_a_name() {
      // Only `new` before a name or an object is the old form: anywhere else it's a name.
      for code in [
        "let new = 1\nprint(new)",
        "f new() = 1",
        "struct P { x: number }\nimpl P { f new(x: number): P = P { x } }\nlet p = P::new(1)",
        "let new = true\nif new { print(1) }",
        "let new = [1]\nfor x in new {}",
        "f g(new: number) = new + 1",
      ] {
        let parsed = parse(code);
        assert_eq!(parsed.errors, vec![], "{}", code);
      }
    }

    #[test]
    fn a_pipe_in_a_pattern_goes_between_values_or_types() {
      let code = "match v { 1 | -2 => a, [\"x\" | \"y\", { k: 3 | 4, t: number | string s }] => b, 5 where a | b => c, _ => d | e }\nlet 1 | 2 = v else { 0 }";
      assert_eq!(parse(code).errors, []);
      let tree = parse(code).debug_tree();
      // Only the condition's and the last body's are the operator.
      assert_eq!(tree.matches("Pipe@").count(), 7);
      assert_eq!(tree.matches("InfixExpression@").count(), 2, "{}", tree);

      for code in [
        "match v { string | 0 => 1, _ => 2 }",
        "match v { 0 | string s => 1, _ => 2 }",
        "match v { 0 | k => 1, _ => 2 }",
        "match v { [1] | [2] => 1, _ => 2 }",
        "match v { S::C { r } | S::D { r } => r, _ => 2 }",
        "match v { [(0, _) | (_, 0)] => 1, _ => 2 }",
        "match v { P { k: 1 | string } => 1, _ => 2 }",
        "match v { 1 | => 1, _ => 2 }",
      ] {
        let codes: Vec<_> = parse(code).errors.iter().map(|e| e.code()).collect();
        assert_eq!(codes, ["parse::or_pattern"], "{}", code);
      }
    }

    #[test]
    fn a_type_before_an_array_pattern_is_reported_and_read_as_before() {
      // An array pattern is written alone (`[a, b]`): `array [a, b]` is one error, at
      // the type, and the case, the `let` or the part still parses.
      for code in [
        "match v { array [a, ...rest] => a, _ => 0 }",
        "let array [a] = v else { 0 }",
        "match v { P { xs: array [a] } => a, _ => 0 }",
        "match v { [array [a]] => a, _ => 0 }",
      ] {
        let parsed = parse(code);
        assert_eq!(parsed.errors.len(), 1, "{}: {:?}", code, parsed.errors);
        assert_eq!(parsed.errors[0].code(), "parse::typed_array_pattern");
        assert_eq!(
          parsed.errors[0].message_body(),
          "an array pattern doesn't take a type"
        );
      }
    }

    #[test]
    fn struct_literal_in_a_header_is_reported() {
      // In an `if`, `match` or `for` header the `{` starts the body; a struct literal
      // there needs brackets. One error, at the `{`.
      for code in [
        "if p == P { x: 1 } { 1 }",
        "match P { x: 1 } { _ => 0 }",
        "for q in P { x: 1 } { q }",
        "if p == P { ...p, x: 1 } { 1 }",
      ] {
        let parsed = parse(code);
        assert_eq!(parsed.errors.len(), 1, "{:?}", parsed.errors);
        assert_eq!(parsed.errors[0].code(), "parse::struct_literal_in_header");
      }
    }

    #[test]
    fn a_misplaced_struct_base_is_reported() {
      for code in [
        "P { x: 1, ...p }",
        "P { ...p, ...q }",
        "P { ... }",
        "P { ..., x: 1 }",
        "let o = { x: 1, ...p }",
        "let o = { ...p, ...q }",
        "let o = { ...p, x: 1, ...q }",
        "let o = { ... }",
      ] {
        let parsed = parse(code);
        assert_eq!(parsed.errors.len(), 1, "{}: {:?}", code, parsed.errors);
        assert_eq!(parsed.errors[0].code(), "parse::struct_base", "{}", code);
      }
    }

    #[test]
    fn parse_struct_literal_in_a_header_with_brackets() {
      let code = "if p == (P { x: 1 }) { 1 }";
      assert!(parse(code).errors.is_empty());
      parse_snapshot!(code);
    }

    #[test]
    // `.5` after a value is its element 5, as `t.5` is a tuple's: the checker says a number has
    // none.
    fn parse_call_with_number_after_dot_argument() {
      let code = "print(0 .5)";
      parse_snapshot!(code);
    }

    #[test]
    fn parse_call_with_missing_comma() {
      let code = "add(1 2)";
      parse_snapshot!(code);
    }
  }

  mod type_annotation_tests {
    use super::error_tests::parse_terminates;
    use super::*;

    fn assert_no_errors(code: &str) {
      let parse = parse(code);
      assert!(
        parse.errors.is_empty(),
        "{:?}\n{}",
        parse.errors,
        parse.debug_tree()
      );
    }

    #[test]
    fn parse_struct_with_typed_fields() {
      let code = "struct Point {\n  x: number,\n  y: number,\n}";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_struct_with_default_values() {
      // Any expression, up to the next field: commas between fields are optional.
      let code = "struct Options {\n  name: string,\n  retries: number = 1 + 2\n  inner: Inner = Inner {},\n}";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_parameters_with_default_values() {
      let code = "f g(a, b: number = 1 + 2, c = S { x: 1 }, d = f(x) = x) = a\ntrait T { f m(self, a: string = \"x\"): string }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_named_arguments() {
      let code = "g(1, b=2 + 3, c=S { x: 1 }, d=f(x) = x)\nx.m(a=b == c)";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_error_default_or_argument_without_a_value() {
      for code in [
        "f g(a = ) = a",
        "f g(a: number = , b) = a",
        "g(a=)",
        "g(a=, 1)",
      ] {
        let messages: Vec<String> = parse(code)
          .errors
          .iter()
          .map(|e| e.message_body())
          .collect();
        assert_eq!(messages, ["expected a value after `=`"], "{}", code);
      }
      for code in ["g(1=2)", "g(a.b=2)"] {
        assert!(!parse(code).errors.is_empty(), "{}", code);
      }
    }

    #[test]
    fn parse_error_default_value_missing_or_in_a_variant() {
      for code in [
        "struct S { a: number = }",
        "struct S { a = 1 }",
        "enum E { A { n: number = 1 } }",
      ] {
        assert!(!parse(code).errors.is_empty(), "{}", code);
      }
    }

    #[test]
    fn parse_opaque_struct() {
      let code = "pub opaque struct Connection { handle: number }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_opaque_struct_without_pub() {
      let parse = parse("opaque struct Handle { id: number }");
      assert!(parse.errors.is_empty(), "{:?}", parse.errors);
      assert!(
        parse.debug_tree().contains("Opaque@"),
        "{}",
        parse.debug_tree()
      );
    }

    #[test]
    fn opaque_is_a_name_elsewhere() {
      // Not before `struct`, `opaque` is a name like any other.
      for code in [
        "let opaque = 1\nopaque + 1",
        "f opaque(x) = x\nopaque(2)",
        // A `struct` on the next line is a statement of its own.
        "let opaque = 1\nopaque\nstruct S { n: number }",
      ] {
        let parse = parse(code);
        assert!(parse.errors.is_empty(), "{}: {:?}", code, parse.errors);
        assert!(
          !parse.debug_tree().contains("Opaque@"),
          "{}",
          parse.debug_tree()
        );
      }
    }

    #[test]
    fn parse_struct_fields_separated_by_newlines() {
      assert_no_errors("struct Line {\n  from: Point\n  to: Point\n}");
    }

    #[test]
    fn parse_typed_parameters_and_return_type() {
      let code = "f area(s: { w: number, h: number }, scale): number { s.w * s.h * scale }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_typed_lambda() {
      let code = "let inc = f(x: number): number = x + 1";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_typed_named_function_expression() {
      assert_no_errors("f twice(x: number): number = x * 2");
    }

    #[test]
    fn parse_typed_let() {
      let code = "let total: number = 1";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_typed_destructuring() {
      assert_no_errors("let { x, y }: Point = p");
      assert_no_errors("let [a, b]: [number] = xs");
      // A field alias in a pattern is still an alias, not a type.
      assert_no_errors("let { x: number } = p");
    }

    #[test]
    fn parse_typed_trait_signature() {
      let code = "trait Shape {\n  f area(s: Shape): number;\n}";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_function_and_qualified_types() {
      let code = "f apply(g: f(number): number, p: shapes::Point, xs: [[string]]) { g(p.x) }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_match_literals_and_guards() {
      // Literal cases (numbers, negative numbers, strings, booleans) and `where` guards.
      let code =
        "match v { 0 => a, -1 => b, \"quit\" => c, true => d, number n where n > 0 => e, _ => g }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_type_parameters_and_arguments() {
      // `<...>` after a declaration's name, and after a type's name; never in expressions.
      let code = "struct Pair<A, B> { first: A, second: B }\nenum Option<T> { Some(T), None }\nf g(o: Option<Pair<number, string>>) = o";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_generic_functions() {
      // Type parameters after a function's name, each with an optional bound.
      let code = "f swap<A, B>(p: Pair<A, B>): Pair<B, A> = Pair { first: p.second, second: p.first }\nf show<T: Display, U>(x: T, y: U) { x.show() }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn malformed_type_parameters_finish_with_errors() {
      for code in [
        // Bounds are for functions' type parameters only, for now.
        "struct S<T: Display> { x: T }",
        "enum E<T: Display> { A { x: T } }",
        "f g<T:>(x: T) = x",
        "f g<T: >(x: T) = x",
        "f g<, T>(x) = x",
        "f g<T(x) = x",
      ] {
        let parse = parse_terminates(code);
        assert!(!parse.errors.is_empty(), "expected errors for {:?}", code);
      }
    }

    #[test]
    fn parse_type_arguments_after_is_and_in_match_cases() {
      // The same type parser everywhere a type is written: after `is`, and in a case.
      let code = "let b = x is Option<number>\nmatch o { Option::Some<number> { value } => value, Option::None => 0, Pair<string, [number]> p => 1, _ => 2 }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_enum_definition() {
      // Variants with fields in braces or none, commas between them optional.
      let code = "pub enum FileError {\n  NotFound { path: string },\n  Denied\n  TooBig { size: number }\n}";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_brace_on_the_next_line_is_a_block() {
      // Statements end at a newline, so a `{` on the line after a name starts a block,
      // not a struct literal.
      let code = "let p = P\n{ 1 }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_struct_literal_through_a_path() {
      // An enum variant (or a module's struct): a path, then the fields.
      let code = "let e = FileError::NotFound { path }\nlet d = FileError::Denied";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_less_than_in_expressions() {
      // `<` after a name is a type's arguments only where a type is written; in an
      // expression it's less-than.
      let code =
        "let small = a < b\nlet both = x < y && y > z\nlet t: Pair<number, [Option<string>]> = t";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn malformed_type_arguments_finish_with_errors() {
      for code in [
        "let x: Pair<number = 1",
        "let x: Pair< = 1",
        "struct S<A { a: A }",
        "struct S<> { }",
        "enum E<T, { A }",
      ] {
        let parse = parse_terminates(code);
        assert!(!parse.errors.is_empty(), "expected errors for {:?}", code);
      }
    }

    #[test]
    fn parse_braces_by_what_follows() {
      // `{ name: ...` and `{ name, ...` are objects, other braces blocks; `Name {` on one
      // line is a struct literal, except in a header, where the `{` starts the body.
      let code = "let o = { a: 1, b }\nlet s = { x, }\nlet blk = { x }\nlet p = P { x: 1 }\nif p == (P { x: 1 }) { p }\nfor q in qs { q }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_await_and_sync() {
      // Prefix keywords binding like `!`: calls and fields bind tighter, `+` looser.
      let code = "let a = await read(p).trim()\nlet b = await x + 1\nlet c = sync load(p)";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_try() {
      // Postfix `?` binds like calls and `.await`, so it chains.
      let code = "let t = read(p).await?.trim()\nlet n = parse(s)?.user?.name\nlet m = !ok? && x";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_break_with_a_value() {
      // `break` takes the whole expression after it on its line, struct literals included.
      let code = "let a = for x in xs |0| |acc, i| if x > 9 { break acc + x } else { acc + 1 }\nlet b = for x in xs |Option::None| |acc, i| if x > 9 { break Option::Some(x) } else { acc }\nlet c = for x in xs { break { found: x } }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_bare_break() {
      // Before `}`, or at a line's end, `break` has no value: the next line isn't its value.
      // A block after it isn't one either (`where break { x }`: the block is the body).
      let code = "let a = for x in xs |0| |acc, i| if x > 9 { break } else { acc + x }\nlet b = for x in xs {\n  if x > 9 {\n    break\n  }\n  x\n}\nlet c = for x in xs where break { x }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_let_else() {
      // Any `match` pattern: a variant, a typed part, a literal; and a plain name.
      let code = "f g(x) {\n  let Option::Some(value) = x else { 0 }\n  let number n = value else { 1 }\n  let 0 = n - 1 else { 2 }\n  let y = n else { 3 }\n  let [a, b] = [y, y] else { 4 }\n  a + b\n}";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_guard() {
      let code = "f g(n) {\n  guard n > 0 else { \"negative\" }\n  guard n.is_even() && n < 10 else { \"big\" }\n  \"small\"\n}";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn an_unclosed_bracket_is_reported_where_it_opens() {
      // (code, the opener's offset)
      for (code, at) in [
        ("print(1, 2", 5),
        ("f g(x) {\n  let y = x + 1\n  y\n", 7),
        ("f g(x) {\n  if x { (1) } else { [2] }\n", 7),
      ] {
        let errors = parse(code).errors;
        assert_eq!(errors.len(), 1, "{}: {:?}", code, errors);
        assert_eq!(errors[0].code(), "parse::unclosed_delimiter", "{}", code);
        assert_eq!(u32::from(errors[0].range.start()), at, "{}", code);
      }
    }

    #[test]
    fn two_fields_or_trait_methods_on_one_line_need_a_separator() {
      for (code, expected) in [
        ("let p = P { x: 1 y: 2 }", "parse::missing_comma"),
        ("let o = { x: 1 y: 2 }", "parse::missing_comma"),
        ("trait T { f t(v) f u(v) }", "parse::missing_semicolon"),
      ] {
        let errors = parse(code).errors;
        assert_eq!(errors.len(), 1, "{}: {:?}", code, errors);
        assert_eq!(errors[0].code(), expected, "{}", code);
      }
      // On their own lines they need none; at the end of the line, a separator is optional.
      assert_no_errors("let p = P {\n  x: 1\n  y: 2\n}");
      assert_no_errors("let o = { x: 1, y: 2, }");
      assert_no_errors("trait T {\n  f t(v)\n  f u(v)\n}");
      assert_no_errors("trait T { f t(v) }");
    }

    #[test]
    fn an_index_is_on_the_same_line_as_its_array() {
      // On the next line, `[` starts an array: a new statement.
      let tree = parse("let a = xs\n[1, 2]").debug_tree();
      assert!(!tree.contains("IndexExpression"), "{}", tree);
      assert!(tree.contains("ArrayExpression"), "{}", tree);
      assert_no_errors(
        "let a = xs[0]\nlet b = g(x)[1][2]\nlet c = [1, 2][0]\nlet d = p.items[i % 2]",
      );
      // In a header, a struct literal in the brackets is a value, and the `{` after is the
      // body.
      assert_no_errors("if xs[P { x: 1 }.x] > 0 { 1 } else { 2 }");
      assert_no_errors("for x in xss[0] { x }\nmatch xs[0] { _ => 1 }");
    }

    #[test]
    fn ranges_parse_in_headers_and_report_a_missing_end() {
      assert_no_errors("for i in 0..n { i }\nfor i in 1..=xs.length() where i % 2 == 0 { i }");
      assert_no_errors("let a = (0..3)[1]\nlet b = (1..10).find(f(x) = x > 2)");
      assert!(!parse("let a = 0..").errors.is_empty());
      assert!(!parse("let a = 0..=").errors.is_empty());
      parse_terminates("0..");
      parse_terminates("..3");
    }

    #[test]
    fn block_comments_are_skipped_like_line_comments() {
      assert_no_errors("/* a */ let a = 1\nf g(x, /* y */ z) = x + z\n/*\nprint(a)\n*/");
      assert_no_errors("print(10 / /* dividing */ 2)");
      // A comment over lines ends the statement before it, as a newline does.
      assert_no_errors("let a = 1 /*\n*/ let b = 2");
      // On one line it doesn't.
      assert!(!parse("print(1) /* c */ print(2)").errors.is_empty());
      for bad in ["/* never closed", "/* a /* b */", "let a = 1 */ 2"] {
        assert!(!parse(bad).errors.is_empty(), "{}", bad);
        parse_terminates(bad);
      }
    }

    #[test]
    fn interpolated_strings_parse_and_report_their_mistakes() {
      assert_no_errors(r#"print("${a} and ${ {x: 1}.x } and ${"in ${b}"}")"#);
      assert_no_errors("let s = \"two\nlines ${n}\"\nprint(s)");
      assert_no_errors(r#"let s = "\${not a value}""#);
      for bad in [r#""${}""#, r#""a ${1 b""#, r#""a ${1} b"#, r#""a ${"#] {
        assert!(!parse(bad).errors.is_empty(), "{}", bad);
        parse_terminates(bad);
      }
    }

    #[test]
    fn a_call_is_on_the_same_line_as_what_it_calls() {
      // On the next line, `(` starts a statement in brackets.
      let tree = parse("let a = g(1)\n(1..10).find(f(x) = x > 2)").debug_tree();
      assert_eq!(
        tree.matches("FunctionCallExpression").count(),
        2,
        "{}",
        tree
      );
      assert!(tree.contains("ParenExpression"), "{}", tree);
      // Its arguments may still go over several lines.
      assert_no_errors("let a = g(\n  1,\n  2,\n)\nlet b = xs.find(\n  f(x) = x > 2\n)");
    }

    #[test]
    fn an_unclosed_index_is_reported() {
      let errors = parse("let a = xs[0\nlet b = 1").errors;
      assert!(!errors.is_empty());
      parse_terminates("xs[");
      parse_terminates("xs[1");
      parse_terminates("xs[]");
    }

    #[test]
    fn a_for_pattern_other_than_a_name_object_or_array_is_an_error() {
      for code in ["for 1 in xs { 1 }", "for Shape::Circle { r } in xs { r }"] {
        let errors = parse(code).errors;
        assert!(!errors.is_empty(), "{}", code);
        assert_eq!(errors[0].code(), "parse::expected", "{}", code);
      }
      assert_no_errors("for { x } in xs { x }\nfor [a, b] in xs { a }\nfor {} in xs { 1 }");
      parse_terminates("for { x in xs { x }");
      parse_terminates("for [a, in xs { a }");
    }

    #[test]
    fn each_unclosed_bracket_is_reported_once() {
      let errors = parse("let xs = [1, (2").errors;
      let at: Vec<u32> = errors.iter().map(|e| e.range.start().into()).collect();
      assert_eq!(at, [13, 9], "{:?}", errors);
      assert!(errors
        .iter()
        .all(|e| e.code() == "parse::unclosed_delimiter"));
    }

    #[test]
    fn parse_guard_after_a_value_ending_in_a_block() {
      // The `if`'s `else` is its own; the next one, the guard's, needs the `if` in brackets.
      for code in [
        "f g(c) {\n  let x = if c { 1 } else { 2 } else { 3 }\n  x\n}",
        "f g(c) {\n  guard match c { _ => true } else { 3 }\n  1\n}",
      ] {
        let errors = parse(code).errors;
        assert_eq!(errors.len(), 1, "{:?}", errors);
        assert_eq!(errors[0].code(), "parse::block_before_else");
      }
      assert_no_errors("f g(c) {\n  let x = (if c { 1 } else { 2 }) else { 3 }\n  x\n}");
    }

    #[test]
    fn parse_postfix_await() {
      // `x.await` in a chain: each `.await` applies to what's before it.
      let code = "let t = read(p).await.trim()\nlet n = a.b().await.await.length()";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_literal_patterns() {
      // Literal values as array elements and field values, nested and negative.
      let code = "match v { [0, -1, \"a\", true, [x, 2]] => x, P { kind: \"c\", r } => r, _ => 0 }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_rest_patterns() {
      // `...name` or a bare `...` anywhere in an array pattern, in `let` and in `match`.
      let code = "let [first, ...rest] = xs\nmatch v { [a, ...more] => a, _ => 0 }\nlet [x, ..., y] = xs\nlet [...init, last] = xs";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_bare_array_cases() {
      // An array pattern is a case on its own: empty, with `...`, with a guard, nested,
      // and before a typed case.
      let code = "match xs { [] => 0, [first, ...rest] where first > 0 => first, [[a], b] => a, number n => n }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_match_patterns() {
      // A pattern after a case's type (an object or struct pattern), or an array pattern
      // on its own.
      let code = "match v { Point { x, y: h } => x, [a, _] => a, array => 0 }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_nested_variant_patterns() {
      // A field's pattern can name a type: a variant with its own pattern, or alone.
      let code = "match r { Result::Err(FileError::NotFound { path }) => path, Result::Err(FileError::Denied) => 1, _ => 0 }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_typed_patterns() {
      // A type then a name, a struct pattern or an array pattern, in a field or an
      // array element; a field's plain name is still an alias.
      let code = "match v { [Point { x }, string s] => s, Pair { a: [b], c: d, e: number n } => n }\nlet [Point { x }, y] = ps";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_match() {
      // Cases are a type (a union, or `_`) with an optional name, `=>`, and a value.
      let code = "match get(x) { number | boolean n => n, Point => 1, _ => { 2 }, }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_type_tests() {
      // `is` binds like `==`; its right side is a type.
      let code = "if x is number | string { 1 } else { x is Point && y is [number] }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn parse_union_and_parenthesized_types() {
      // `|` binds loosest: `f(): number | string` returns the union; parentheses group.
      let code = "f show(x: number | string, xs: [number | boolean], g: (f(): number) | string): f(): number | string { x }";
      assert_no_errors(code);
      parse_snapshot!(code);
    }

    #[test]
    fn unannotated_code_parses_as_before() {
      // Same tree shape as before annotations existed: params are VariableReferences in
      // an ArgumentList, nothing else.
      assert_no_errors("f add(a, b) { a + b }\nlet x = add(1, 2)");
    }

    #[test]
    fn struct_field_without_type_is_an_error() {
      let parse = parse_terminates("struct Point { x, y }");
      assert!(!parse.errors.is_empty());
    }

    #[test]
    fn malformed_types_finish_with_errors() {
      for code in [
        "let x: = 1",
        "let x: [number = 1",
        "let x: { a number } = 1",
        "f g(x: ) { x }",
        "f g(x: f(number ) { x }",
        "struct S { x: }",
      ] {
        let parse = parse_terminates(code);
        assert!(!parse.errors.is_empty(), "expected errors for {:?}", code);
      }
    }
  }
}
