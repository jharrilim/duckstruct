use ast::Root;
use data_structures::FxIndexMap;
use diagnostics as diag_emit;

use parser::parse;
use tycheck::{typed_hir::Ty, TyCheck};

/// A checker that also checks, each time a closure captures its scope, that the scope was flattened
/// right (`DS_CHECK_SCOPES`). Every test here makes its checker with this.
fn checker(hir: hir::Database) -> TyCheck {
  static ASK: std::sync::Once = std::sync::Once::new();
  ASK.call_once(|| std::env::set_var("DS_CHECK_SCOPES", "1"));
  TyCheck::new(hir)
}

pub fn tycheck(code: &str) -> TyCheck {
  let root = Root::cast(parse(code).syntax()).unwrap();
  let hir = hir::lower(root);
  let mut tycheck = crate::checker(hir);
  tycheck.infer();
  tycheck
}

pub fn expect_type_for_definition(tycheck: &TyCheck, def: &str, ty: Ty) {
  let expr = tycheck.ty_db.definition_expr(def);

  assert!(
    !tycheck.diagnostics.has_errors(),
    "unexpected errors: {:?}",
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|e| e.is_error())
      .map(|e| e.message().to_string())
      .collect::<Vec<_>>()
  );
  assert!(expr.is_some());
  let expr = expr.unwrap();
  assert_eq!(expr.ty(), ty);
}

mod literals {
  use data_structures::index_map;

  use super::*;

  #[test]
  fn tycheck_number_literal() {
    let code = "1";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(1));
  }

  #[test]
  fn tycheck_string_literal() {
    let code = "\"hello\"";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::String(Some("hello".into())));
  }

  #[test]
  fn tycheck_boolean_literal() {
    let code = "true";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::Boolean(Some(true)));
  }

  #[test]
  fn tycheck_array_literal() {
    let code = "[1, 2, 3]";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "",
      Ty::array_elements(vec![Ty::int(1), Ty::int(2), Ty::int(3)]),
    );
  }

  #[test]
  fn tycheck_object_literal() {
    let code = "{ a: 1, b: 2 }";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "",
      Ty::Object(Some(index_map! {
        "a".to_string() => Ty::int(1),
        "b".to_string() => Ty::int(2),
      })),
    );
  }
}

mod expressions {
  use data_structures::index_map;

  use super::*;

  #[test]
  fn tycheck_conditional() {
    let code = "if true { 1 } else { 2 }";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(1));
  }

  #[test]
  fn tycheck_function_with_constant_body() {
    let code = "f() = 1 ";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "",
      Ty::Function {
        params: vec![],
        ret: Some(Box::new(Ty::int(1))),
      },
    );
  }

  #[test]
  fn tycheck_function_with_argument_returning_argument() {
    let code = "f(x) { x }";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "",
      Ty::Function {
        params: vec![Ty::Generic],
        ret: Some(Box::new(Ty::Generic)),
      },
    );
  }

  #[test]
  fn tycheck_function_invocation() {
    let code = "
      f hello() { \"hello\" }
      hello()
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "hello",
      Ty::Function {
        params: vec![],
        ret: Some(Box::new(Ty::String(Some("hello".into())))),
      },
    );

    expect_type_for_definition(&tycheck, "", Ty::String(Some("hello".into())));
  }

  #[test]
  fn tycheck_object_property_accessor() {
    let code = "
      let obj = { a: 1, b: 2 };
      obj.b
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(2));
  }

  #[test]
  fn tycheck_object_property_accessor_function_call() {
    let code = "
      let obj = { a: 1, b: f() = 2 };
      obj.b()
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(2));
  }

  #[test]
  fn tycheck_object_property_accessor_function_call_with_argument() {
    let code = "
      let obj = { a: 1, b: f(x) = x };
      obj.b(2)
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(2));
  }

  #[test]
  fn tycheck_empty_array() {
    let code = "[]";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::array_elements(vec![]));
  }

  #[test]
  fn tycheck_array_with_constant_elements() {
    let code = "[1, 2, 3]";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "",
      Ty::array_elements(vec![Ty::int(1), Ty::int(2), Ty::int(3)]),
    );
  }

  #[test]
  fn tycheck_array_with_function_parameter() {
    let code = "f(x) { [1, 2, x] }";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "",
      Ty::Function {
        params: vec![Ty::Generic],
        ret: Some(Box::new(Ty::array_elements(vec![
          Ty::number_value(1.0),
          Ty::number_value(2.0),
          Ty::Generic,
        ]))),
      },
    );
  }

  #[test]
  fn tycheck_function_with_argument_plus_string() {
    let code = "f(x) { x + \"hello\" }";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "",
      Ty::Function {
        params: vec![Ty::Generic],
        ret: Some(Box::new(Ty::String(None))),
      },
    );
  }

  #[test]
  fn tycheck_function_named_finger() {
    let code = "
      f finger() { { tip: 1 } }
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "finger",
      Ty::Function {
        params: vec![],
        ret: Some(Box::new(Ty::Object(Some(
          index_map! { "tip".to_string() => Ty::int(1) },
        )))),
      },
    );
  }

  #[test]
  fn tycheck_function_reference() {
    let code = "
      f add(x, y) { x + y }
      add
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "add",
      Ty::Function {
        params: vec![Ty::Generic, Ty::Generic],
        ret: Some(Box::new(Ty::Generic)),
      },
    );
  }

  #[test]
  fn tycheck_function_passing_function_and_calling_it() {
    let code = "
      f a(x) { x() }
      a(f() = 1)
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(1));
  }

  #[test] /* 🥴 */
  fn tycheck_function_passing_function_and_returning_function_and_calling_it() {
    let code = "
      f a(x) { x() }
      a(f() = f() = 1)()
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(1));
  }

  #[test]
  fn tycheck_function_pass_through_with_arg() {
    let code = "
      f a(x) = f(y) = x(y)
      a(f(x) = x + 1)(1)
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(2));
  }

  #[test]
  fn tycheck_function_function_function() {
    let code = "
      let a = f(x) = f(y) = y(x);
      let b = a(\"hello\")(f(x) = x);
      b
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::String(Some("hello".into())));
  }

  #[test]
  fn tycheck_function_returning_step_by_step() {
    let code = "
      let a = f(x) = f(y) = f(z) = y(x);
      let b = a(1);
      let c = b(f(x) = x + 1);
      let d = c(true);
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "b",
      Ty::Function {
        params: vec![Ty::Generic],
        ret: Some(Box::new(Ty::Function {
          params: vec![Ty::Generic],
          ret: Some(Box::new(Ty::Generic)),
        })),
      },
    );

    expect_type_for_definition(
      &tycheck,
      "c",
      Ty::Function {
        params: vec![Ty::Generic],
        ret: Some(Box::new(Ty::int(2))),
      },
    );

    expect_type_for_definition(&tycheck, "d", Ty::int(2));
  }

  #[test]
  fn tycheck_function_returning_step_by_step_2() {
    let code = "
      let a = f(x) = f(y) = f(z) = x(y);
      let b = a(f(x) = x + 1);
      let c = b(10);
      let d = c(true);
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "b",
      Ty::Function {
        params: vec![Ty::Generic],
        ret: Some(Box::new(Ty::Function {
          params: vec![Ty::Generic],
          ret: Some(Box::new(Ty::number())),
        })),
      },
    );

    expect_type_for_definition(
      &tycheck,
      "c",
      Ty::Function {
        params: vec![Ty::Generic],
        ret: Some(Box::new(Ty::int(11))),
      },
    );

    expect_type_for_definition(&tycheck, "d", Ty::int(11));
  }

  #[test]
  fn tycheck_function_called_with_itself() {
    let code = "
      let I = f(x) = x;
      I(I)(true)
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::Boolean(Some(true)));
  }

  #[test]
  fn tycheck_calling_block_that_returns_a_function() {
    let code = "
      {
        let x = 1;
        f(y) = y + x
      }(2)
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(3));
  }

  #[test]
  fn tycheck_function_returning_function_returning_argument_from_first_function() {
    let code = "
      let TRUE = f(x) = f(y) = x;
      TRUE(1)(2)
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(1));
  }

  #[test]
  fn tycheck_function_returning_function_returning_argument_from_second_function() {
    let code = "
      let FALSE = f(x) = f(y) = y;
      FALSE(1)(2)
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(2));
  }

  #[test]
  fn tycheck_lambda_calculus_if() {
    let code = "
      let TRUE = f t1(x) = f t2(y) = x;
      let IF = f a1(p) {
        f a2(x) {
          f a3(y) {
            p(x)(y);
          }
        }
      };
      IF(TRUE)(1)(2)
    ";
    let tycheck = tycheck(code);
    let v = tycheck.ty_db.definition("").unwrap().value();
    let expr = tycheck.ty_db.expr(v);
    println!("{:#?}", expr);
    expect_type_for_definition(&tycheck, "", Ty::int(1));
  }

  #[test]
  fn tycheck_factorial() {
    let code = "
      f factorial(n) {
        if n == 1 {
          1
        } else {
          factorial(n - 1) * n
        }
      }
      let a = factorial(5);
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "a", Ty::int(120));
  }

  #[test]
  fn tycheck_function_with_object_argument() {
    let code = "
      let a = f(x) = x.a;
      a({ a: 1 })
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::int(1));
  }

  #[test]
  fn tycheck_function_with_object_argument_returning_new_object() {
    let code = "
      let a = f(x) = { a: x.a };
      a({ a: 1 })
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "",
      Ty::Object(Some(index_map!(
        "a".to_string() => Ty::int(1)
      ))),
    );
  }

  #[test]
  fn tycheck_curried_function_with_object_arguments_returning_new_object() {
    let code = "
      let b = f(x) = f(y) = { asd: x.a + y.b };
      b({ a: 1 })({ b: 2 })
    ";

    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "",
      Ty::Object(Some(index_map!(
        "asd".to_string() => Ty::int(3)
      ))),
    );
  }

  #[test]
  fn tycheck_function_with_object_and_accessing_field_inside() {
    let code = "
      let a = f(x) {
        x.a
      };

      a({ a: \"nice\" })
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::String(Some("nice".into())));
  }

  #[test]
  fn tycheck_function_with_object_constraint_on_parameter() {
    let code = "
    let a = f(x) = x.a;

    a({ a: \"nice\" })
  ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "", Ty::String(Some("nice".into())));
    expect_type_for_definition(
      &tycheck,
      "a",
      Ty::Function {
        params: vec![Ty::Object(Some(index_map!("a".to_string() => Ty::Generic)))],
        ret: Some(Box::new(Ty::Generic)),
      },
    );
  }

  #[test]
  fn tycheck_function_with_object_constraint_on_parameter_through_let_rebinding() {
    let code = "
      f add(pos) {
        let p = pos;
        p.x + p.y
      }
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "add",
      Ty::Function {
        params: vec![Ty::Object(Some(index_map!(
          "x".to_string() => Ty::Generic,
          "y".to_string() => Ty::Generic
        )))],
        ret: Some(Box::new(Ty::Generic)),
      },
    );
  }

  #[test]
  fn tycheck_object_literal_immediate_property_access() {
    let code = "
      let a = { a: 1 }.a;
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "a", Ty::int(1));
  }

  #[test]
  fn tycheck_object_literal_nested_property_access() {
    let code = "
      let a = { a: { b: 1 } }.a.b;
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "a", Ty::int(1));
  }

  #[test]
  fn tycheck_function_object_parameter_fields_assigned_to_variables() {
    let code = "
      let a = f(x) {
        let a = x.a;
        let b = x.b;
        a + b
      };

      a({ a: 1, b: 2 })
    ";
    let tycheck = tycheck(code);

    let a_param_type = Ty::Object(Some(index_map!(
      "a".to_string() => Ty::Generic,
      "b".to_string() => Ty::Generic
    )));

    expect_type_for_definition(
      &tycheck,
      "a",
      Ty::Function {
        params: vec![a_param_type],
        ret: Some(Box::new(Ty::Generic)),
      },
    );
    expect_type_for_definition(&tycheck, "", Ty::int(3));
  }

  #[test]
  fn a_name_keeps_its_value() {
    let code = "let a = 1\nlet b = a\na = 2\nb";
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut t = crate::checker(hir::lower(root));
    t.infer_with_modules(None, None, None, None);
    let codes: Vec<_> = t.diagnostics.items().iter().map(|d| &d.code).collect();
    assert_eq!(codes, ["type::assign"]);
    let b = t.ty_db.definition_expr("b").unwrap();
    assert_eq!(b.ty(), Ty::int(1));
  }
}

mod loops {
  use super::*;

  #[test]
  fn a_while_loop_isnt_worked_out() {
    // It may never end, so its value is only known to be of the state's type.
    let code = "let a = while n < 3 |0| |n| n + 1";
    expect_type_for_definition(&tycheck(code), "a", Ty::i32());
  }

  #[test]
  fn a_while_loops_state_takes_the_type_its_body_gives() {
    // From `[]`, an array of what's pushed; a loop that can end gives its state or a
    // `break`'s value, and a `while true`, which ends only by a `break`, only that.
    let code = "let a = while xs.length() < 3 |[]| |xs| xs.push(1)\n\
                let b = while true |0| |n| if n > 3 { break \"done\" } else { n + 1 }\n\
                let c = while n < 9 |0| |n| if n > 3 { break \"done\" } else { n + 1 }";
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut checked = crate::checker(hir::lower(root));
    checked.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    // (Pushed onto what has no elements yet, which may be any: any number.)
    expect_type_for_definition(&checked, "a", Ty::array_of(Ty::number()));
    expect_type_for_definition(&checked, "b", Ty::String(None));
    expect_type_for_definition(&checked, "c", Ty::union([Ty::String(None), Ty::i32()]));
  }

  #[test]
  fn a_while_loop_without_a_state_gives_nothing() {
    let checked = tycheck("let a = while false { 1 }");
    let errors: Vec<_> = checked
      .diagnostics
      .items()
      .iter()
      .map(|e| e.message().to_string())
      .collect();
    assert_eq!(errors, ["this expression has no value"]);
  }
  use ast::Stmt;

  #[test]
  fn for_expression_binding_pattern_is_present() {
    let code = "let a = for x in [1, 2, 3] x;";
    let root = Root::cast(parse(code).syntax()).unwrap();
    let stmt = root.stmts().next().expect("stmt");
    let Stmt::VariableDef(def) = stmt else {
      panic!("expected let");
    };
    let ast::Expr::ForExpression(for_e) = def.value().expect("rhs") else {
      panic!("expected for");
    };
    assert!(
      for_e.binding_pattern().is_some(),
      "binding pattern should resolve (got {:?})",
      for_e.binding_pattern()
    );
  }

  #[test]
  fn tycheck_for_maps_determinate() {
    let code = "let a = for x in [1, 2, 3] x * 2;";
    let tycheck = tycheck(code);
    expect_type_for_definition(
      &tycheck,
      "a",
      Ty::array_elements(vec![Ty::int(2), Ty::int(4), Ty::int(6)]),
    );
  }

  #[test]
  fn tycheck_for_maps_over_an_empty_array() {
    let code = "f doubled(xs: [number]) = for x in xs x * 2\nlet a = doubled([])";
    let tycheck = tycheck(code);
    expect_type_for_definition(&tycheck, "a", Ty::array_elements(Vec::new()));
  }

  #[test]
  fn tycheck_for_fold_sum_determinate() {
    let code = "let a = for x in [1, 2, 3] |0| |acc, i| acc + x;";
    let tycheck = tycheck(code);
    expect_type_for_definition(&tycheck, "a", Ty::int(6));
  }

  #[test]
  fn tycheck_for_where_filter_determinate() {
    let code = "let a = for x in [1, 2, 3, 4] where x < 3 |0| |acc, i| acc + x;";
    let tycheck = tycheck(code);
    expect_type_for_definition(&tycheck, "a", Ty::int(3));
  }

  #[test]
  fn tycheck_for_empty_uses_initializer() {
    let code = "let a = for x in [] |42| |acc| 0;";
    let tycheck = tycheck(code);
    expect_type_for_definition(&tycheck, "a", Ty::int(42));
  }

  #[test]
  fn tycheck_for_starting_value_needs_an_accumulator() {
    let code = "let a = for x in [1] |42| 0;";
    let tycheck = tycheck(code);
    let messages: Vec<String> = tycheck
      .diagnostics
      .items()
      .iter()
      .map(|e| e.message().to_string())
      .collect();
    assert_eq!(
      messages,
      vec!["this loop's starting value has no accumulator to start".to_string()]
    );
  }

  #[test]
  fn tycheck_for_indeterminate_over_parameter() {
    let code = "
      f sum(xs) {
        for x in xs |0| |acc, i| acc + x
      }
    ";
    let tycheck = tycheck(code);
    expect_type_for_definition(
      &tycheck,
      "sum",
      Ty::Function {
        params: vec![Ty::Generic],
        ret: Some(Box::new(Ty::i32())),
      },
    );
  }

  #[test]
  fn tycheck_for_where_must_be_boolean_error() {
    let code = "let a = for x in [1] where 1 x;";
    let tycheck = tycheck(code);
    assert!(
      tycheck.diagnostics.has_errors(),
      "expected error when where is not boolean"
    );
    assert!(
      tycheck
        .diagnostics
        .errors()
        .any(|e| e.message().contains("boolean")),
      "expected boolean-related diagnostic"
    );
  }
}

mod structs {
  use super::*;

  #[test]
  fn tycheck_function_returning_struct_instance() {
    let code = "
      struct Foo { }
      let a = f() = Foo { }
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(
      &tycheck,
      "a",
      Ty::Function {
        params: vec![],
        ret: Some(Box::new(Ty::Instance("Foo".into(), Vec::new(), None))),
      },
    );
  }

  #[test]
  fn tycheck_struct_literal_empty() {
    let code = "
      struct Foo { }
      let x = Foo { }
    ";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "x", Ty::Instance("Foo".into(), Vec::new(), None));
  }

  #[test]
  fn tycheck_struct_constructor_call_errors() {
    let code = "
      struct Foo { }
      let x = Foo(1)
    ";
    let tycheck = tycheck(code);

    assert!(tycheck.diagnostics.has_errors());
    let first = tycheck.diagnostics.errors().next().unwrap();
    assert!(
      first.help.iter().any(|h| h.contains("Foo { ... }")),
      "expected hint to use struct literal syntax, got: {}",
      first.message()
    );
  }
}

mod traits {
  use super::*;

  #[test]
  fn tycheck_trait_impl_for_struct_and_primitive() {
    let code = "
      trait Renderable {
        f render(x);
      }

      struct Foo { }

      impl Renderable for Foo {
        f render(x) { x }
      }

      impl Renderable for number {
        f render(x) { x }
      }
    ";
    let tycheck = tycheck(code);
    assert!(
      !tycheck.diagnostics.has_errors(),
      "unexpected errors: {:?}",
      tycheck
        .diagnostics
        .items()
        .iter()
        .map(|e| e.message().to_string())
        .collect::<Vec<_>>()
    );
  }

  #[test]
  fn tycheck_trait_impl_missing_required_method_errors() {
    let code = "
      trait Renderable {
        f render(x);
      }

      struct Foo { }

      impl Renderable for Foo {
        f other(x) { x }
      }
    ";
    let tycheck = tycheck(code);
    assert!(tycheck.diagnostics.has_errors());
    assert!(
      tycheck
        .diagnostics
        .errors()
        .any(|e| e.code == "type::missing_method"),
      "expected type::missing_method diagnostic"
    );
  }

  #[test]
  fn tycheck_trait_impl_method_arity_mismatch_errors() {
    let code = "
      trait Renderable {
        f render(x);
      }

      struct Foo { }

      impl Renderable for Foo {
        f render(x, y) { x + y }
      }
    ";
    let tycheck = tycheck(code);
    assert!(tycheck.diagnostics.has_errors());
    assert!(
      tycheck
        .diagnostics
        .errors()
        .any(|e| e.code == "type::arity"),
      "expected type::arity diagnostic"
    );
  }

  #[test]
  fn trait_method_call_dispatches_to_primitive_impl() {
    let code = "
      trait Increment {
        f inc(value);
      }

      impl Increment for number {
        f inc(value) { value + 1 }
      }

      let x = 1.inc()
    ";
    let tycheck = tycheck(code);
    expect_type_for_definition(&tycheck, "x", Ty::int(2));
  }

  #[test]
  fn trait_method_call_dispatches_to_struct_impl() {
    let code = "
      trait Ping {
        f ping(receiver);
      }

      struct Foo { }

      impl Ping for Foo {
        f ping(receiver) { 1 }
      }

      let obj = Foo { };
      let x = obj.ping()
    ";
    let tycheck = tycheck(code);
    expect_type_for_definition(&tycheck, "x", Ty::int(1));
  }

  #[test]
  fn direct_object_method_wins_over_trait_dispatch() {
    let code = "
      trait Hello {
        f hello(target);
      }

      impl Hello for object {
        f hello(target) { \"trait\" }
      }

      let o = { hello: f() = \"direct\" };
      let x = o.hello()
    ";
    let tycheck = tycheck(code);
    expect_type_for_definition(&tycheck, "x", Ty::String(Some("direct".into())));
  }
}

mod typecheck_diagnostics {
  use tycheck::inference::ModuleMap;

  use super::*;

  #[test]
  fn parameter_constraint_reports_missing_method_on_argument_object() {
    let code = "
      let moo = f(animal) {
        animal.moo()
      };

      moo({ bark: f() = \"bark\" })
    ";
    let tycheck = tycheck(code);
    assert!(tycheck.diagnostics.has_errors());
    let err = tycheck
      .diagnostics
      .items()
      .iter()
      .find(|d| d.code == "type::argument")
      .expect("expected type::argument diagnostic");
    assert_eq!(err.message, "`moo`'s `animal` parameter needs `.moo()`");
    assert_eq!(
      err.label.as_deref(),
      Some("the argument is missing `.moo()`")
    );
  }

  #[test]
  fn parameter_constraint_message_uses_variable_argument_name() {
    let code = "
      let moo = f(animal) {
        animal.moo()
      };

      let pet = { bark: f() = \"bark\" };
      moo(pet)
    ";
    let tycheck = tycheck(code);
    assert!(tycheck.diagnostics.has_errors());
    let err = tycheck
      .diagnostics
      .items()
      .iter()
      .find(|d| d.code == "type::argument")
      .expect("expected type::argument diagnostic");
    assert_eq!(err.message, "`moo`'s `animal` parameter needs `.moo()`");
    assert_eq!(err.label.as_deref(), Some("`pet` is missing `.moo()`"));
  }

  #[test]
  fn parameter_constraint_message_uses_struct_type_name() {
    let code = "
      struct Cow { }

      let moo = f(animal) {
        animal.moo()
      };

      moo(Cow { })
    ";
    let tycheck = tycheck(code);
    assert!(tycheck.diagnostics.has_errors());
    let err = tycheck
      .diagnostics
      .items()
      .iter()
      .find(|d| d.code == "type::argument")
      .expect("expected type::argument diagnostic");
    assert_eq!(err.message, "`moo`'s `animal` parameter needs `.moo()`");
    assert_eq!(err.label.as_deref(), Some("this `Cow` is missing `.moo()`"));
  }

  /// Full ariadne-style human output for a parameter object missing a required method.
  #[test]
  fn parameter_constraint_missing_method_human_snapshot() {
    let code = "let moo = f(animal) {\n  animal.moo()\n};\n\nmoo({ bark: f() = \"bark\" })\n";
    let tycheck = tycheck(code);
    assert!(tycheck.diagnostics.has_errors());
    // Snapshot only this diagnostic: re-inferring the body after substitution can emit
    // additional errors that are redundant with the caller-side constraint report.
    let mut bundle = tycheck.diagnostics.bundle.clone();
    bundle.items.retain(|d| d.code == "type::argument");
    assert!(
      !bundle.items.is_empty(),
      "expected type::argument diagnostic"
    );
    let output = diag_emit::emit_human_string(
      code,
      &bundle,
      &diag_emit::HumanEmitConfig {
        colors: false,
        file_label: "test.ds".into(),
        summary: true,
        files: Default::default(),
      },
    );
    insta::assert_snapshot!(output);
  }

  #[test]
  fn invalid_code_reports_error_with_message() {
    let code = "x()";
    let tycheck = tycheck(code);

    assert!(
      tycheck.diagnostics.has_errors(),
      "expected type error for invalid code"
    );
    let first = tycheck.diagnostics.errors().next().unwrap();
    let msg = first.message();
    assert!(
      msg.contains("cannot find function `x` in this scope"),
      "expected cannot-call message, got: {}",
      msg
    );
  }

  #[test]
  fn cannot_call_suggests_module_when_pub_fn_exists_in_dependency() {
    let dep_code = "pub f hello() = 1";
    let root_dep = Root::cast(parse(dep_code).syntax()).unwrap();
    let hir_dep = hir::lower(root_dep);
    let mut dep_tc = crate::checker(hir_dep);
    dep_tc.infer();

    let entry_code = "hello()";
    let root_entry = Root::cast(parse(entry_code).syntax()).unwrap();
    let hir_entry = hir::lower(root_entry);
    let mut map = ModuleMap::default();
    map.insert("helper".to_string(), &dep_tc);

    let mut entry_tc = crate::checker(hir_entry);
    entry_tc.infer_with_modules(Some(&map), None, None, None);

    let err = entry_tc.diagnostics.errors().next().unwrap();
    assert!(
      err
        .help
        .iter()
        .any(|h| h.contains("did you mean `helper::hello`?")),
      "expected import hint, got: {:?}",
      err
    );
  }

  /// Whether or not anything calls `g`, and once however many do.
  #[test]
  fn calling_a_parameter_declared_to_be_data_is_an_error_where_it_is_written() {
    for calls in ["", "\nf h(n: i32) = g(n)\nh(1)", "\ng(1)\ng(2)"] {
      let tycheck = tycheck(&format!("f g(x: i32) = x(1){calls}"));
      let errors: Vec<_> = tycheck.diagnostics.errors().collect();
      assert_eq!(errors.len(), 1, "{calls}: {errors:?}");
      assert_eq!(errors[0].message(), "`x` is not a function");
    }
    let sound = tycheck("f g(h: f(i32): i32, k) = h(1) + k(2)");
    assert!(!sound.diagnostics.has_errors());
  }

  #[test]
  fn cannot_call_non_function_value_shows_not_a_function() {
    let tycheck = tycheck("let x = 1\nx()");
    let msg = tycheck.diagnostics.errors().next().unwrap().message();
    assert!(msg.contains("`x` is not a function"), "got: {}", msg);
  }

  #[test]
  fn error_format_includes_line_and_message_when_source_provided() {
    let code = "x()";
    let tycheck = tycheck(code);

    assert!(tycheck.diagnostics.has_errors());
    let output = diag_emit::emit_human_string(
      code,
      &tycheck.diagnostics.bundle,
      &diag_emit::HumanEmitConfig {
        colors: false,
        file_label: "test.ds".into(),
        summary: true,
        files: Default::default(),
      },
    );
    assert!(
      !output.is_empty(),
      "human diagnostic output should be non-empty"
    );
    assert!(
      output.contains("x()") || output.contains("Error"),
      "expected snippet or error header in output, got: {}",
      output
    );
  }

  #[test]
  fn trait_impl_requires_trait_in_scope_from_imports() {
    let dep_code = "
      pub trait Renderable {
        f render(x);
      }
    ";
    let dep_root = Root::cast(parse(dep_code).syntax()).unwrap();
    let dep_hir = hir::lower(dep_root);
    let mut dep_tc = crate::checker(dep_hir);
    dep_tc.infer();

    let entry_code_missing_use = "
      impl Renderable for number {
        f render(x) { x }
      }
    ";
    let entry_root_missing_use = Root::cast(parse(entry_code_missing_use).syntax()).unwrap();
    let entry_hir_missing_use = hir::lower(entry_root_missing_use);
    let mut entry_tc_missing_use = crate::checker(entry_hir_missing_use);
    let mut map = ModuleMap::default();
    map.insert("helper".to_string(), &dep_tc);
    entry_tc_missing_use.infer_with_modules(Some(&map), None, None, None);
    assert!(
      entry_tc_missing_use
        .diagnostics
        .errors()
        .any(|e| e.code == "type::undefined" && e.message().contains("trait")),
      "expected unknown trait when trait is not imported into scope"
    );

    let entry_code_with_use = "
      use helper::{Renderable};
      impl Renderable for number {
        f render(x) { x }
      }
    ";
    let entry_root_with_use = Root::cast(parse(entry_code_with_use).syntax()).unwrap();
    let entry_hir_with_use = hir::lower(entry_root_with_use);
    let mut entry_tc_with_use = crate::checker(entry_hir_with_use);
    entry_tc_with_use.infer_with_modules(Some(&map), None, None, None);
    assert!(
      !entry_tc_with_use.diagnostics.has_errors(),
      "unexpected errors when trait is imported: {:?}",
      entry_tc_with_use
        .diagnostics
        .items()
        .iter()
        .map(|e| e.message().to_string())
        .collect::<Vec<_>>()
    );
  }
}

mod recursion {
  use super::*;

  #[test]
  fn a_recursive_calls_result_can_use_built_in_methods() {
    // `rest.push(...)` doesn't make `rest` an object with only `push`: it may be an array.
    let code = "f grow(n: number, acc: [number]) = if n == 0 { acc } else { let rest = grow(n - 1, acc.push(n)); rest.push(rest.length()) }\nlet r = grow(3, []).length()";
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut checked = crate::checker(hir::lower(root));
    checked.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    expect_type_for_definition(&checked, "r", Ty::i32_value(6));
  }

  #[test]
  fn a_let_named_like_the_function_its_in_is_that_let() {
    // Its name, inside, is the `let` rather than the function (a recursive call).
    let code = "f shadow(n) { let shadow = f(k) = k * 100; shadow(n) }\nlet a = shadow(3)";
    expect_type_for_definition(&tycheck(code), "a", Ty::int(300));
  }

  #[test]
  fn a_function_defined_again_with_let_can_call_the_one_before() {
    // Three times in a block, chosen between two, and at the top level: each name refers
    // to the definition before it, however many came after.
    for (code, value) in [
      ("f g(n) { let a = f(k) = k + 1; let a = f(k) = a(k) * 2; let a = f(k) = a(k) - 3; a(n) }\nlet r = g(3)", 5.0),
      ("f g(n) { let a = f(k) = k; let a = if n > 1 { f(k) = k * 10 } else { a }; a(n) }\nlet r = g(1)", 1.0),
      ("let top = f(k) = k + 5\nlet top = f(k) = top(k) * 3\nlet r = top(1)", 18.0),
    ] {
      expect_type_for_definition(&tycheck(code), "r", Ty::int(value as i128));
    }
  }

  #[test]
  fn tycheck_recursive_function_called_with_known_argument() {
    let code = "f fact(n) { if n <= 1 { 1 } else { n * fact(n - 1) } }\nlet a = fact(5)";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "a", Ty::int(120));
  }

  #[test]
  fn tycheck_recursive_function_called_with_unknown_argument_terminates() {
    // `n` is unknown inside `show`, so `n <= 1` can't be decided and inlining `fact`
    // must stop instead of recursing forever.
    let code = "f fact(n) { if n <= 1 { 1 } else { n * fact(n - 1) } }\n\
                f show(n) { fact(n) }\n\
                let a = show(5)";
    let tycheck = tycheck(code);

    expect_type_for_definition(&tycheck, "a", Ty::int(120));
  }

  #[test]
  fn tycheck_deep_recursion_with_known_arguments_is_fast() {
    // Each inlined call used to copy its caller's scope frames twice, doubling them at
    // every level, so 30 levels deep effectively never finished. Now it folds to the value
    // right away. Checked on its own thread so a regression fails here instead of hanging.
    let (done, result) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
      let code = "f count(n) { if n < 1 { 0 } else { 1 + count(n - 1) } }\nlet a = count(30)";
      let tycheck = tycheck(code);
      let ty = tycheck.ty_db.definition_expr("a").map(|e| e.ty());
      // (A type stays on its thread: what's sent is whether it's the one expected.)
      let folded = ty == Some(Ty::int(30));
      let _ = done.send((
        folded,
        format!("{:?}", ty),
        tycheck.diagnostics.has_errors(),
      ));
    });
    let (folded, ty, has_errors) = result
      .recv_timeout(std::time::Duration::from_secs(10))
      .expect("type-checking 30 levels of recursion took over 10 seconds");
    assert!(!has_errors);
    assert!(folded, "{}", ty);
  }

  #[test]
  fn tycheck_branching_recursion_with_known_arguments_terminates() {
    // Each call of `fib` inlines two more, so `fib(40)` is hundreds of millions of bodies
    // inside the depth limit: type-checking it used to take all the memory there was. The
    // checker gives up folding after a budget and leaves the result an unknown number.
    let (done, result) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
      let code = "f fib(n) { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }\nlet a = fib(40)";
      let tycheck = tycheck(code);
      let ty = tycheck.ty_db.definition_expr("a").map(|e| e.ty());
      // (A type stays on its thread: what's sent is whether it's a number.)
      let number = matches!(ty, Some(Ty::Number(..)));
      let _ = done.send((
        number,
        format!("{:?}", ty),
        tycheck.diagnostics.has_errors(),
      ));
    });
    let (number, ty, has_errors) = result
      .recv_timeout(std::time::Duration::from_secs(10))
      .expect("type-checking fib(40) took over 10 seconds");
    assert!(!has_errors);
    assert!(number, "{}", ty);
  }

  #[test]
  fn tycheck_small_branching_recursion_still_folds() {
    let code = "f fib(n) { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }\nlet a = fib(10)";
    expect_type_for_definition(&tycheck(code), "a", Ty::int(55));
  }

  #[test]
  fn tycheck_equality_with_unknown_side_is_undecided() {
    // `n == 1` must not be decided as false just because `n`'s type isn't known yet,
    // or the base case is dropped.
    let code = "f is_one(n) { n == 1 }";
    let tycheck = tycheck(code);

    match tycheck.ty_db.definition_expr("is_one").map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => assert_eq!(*ret, Ty::Boolean(None)),
      other => panic!("unexpected type: {:?}", other),
    }
  }
}

mod logical {
  use super::*;

  #[test]
  fn tycheck_and_or_bind_looser_than_equality() {
    // Parses as `(1 == 1) && (2 == 3)`; with `&&` binding tighter it would be a type error.
    let tycheck = tycheck("let a = 1 == 1 && 2 == 3");
    expect_type_for_definition(&tycheck, "a", Ty::Boolean(Some(false)));

    let tycheck = super::tycheck("let a = 1 == 2 || 3 == 3");
    expect_type_for_definition(&tycheck, "a", Ty::Boolean(Some(true)));
  }

  #[test]
  fn tycheck_and_or_with_unknown_operand() {
    let tycheck = tycheck("f both(a, b) { a && b }");
    match tycheck.ty_db.definition_expr("both").map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => assert_eq!(*ret, Ty::Boolean(None)),
      other => panic!("unexpected type: {:?}", other),
    }
  }

  #[test]
  fn tycheck_and_rejects_numbers() {
    let tycheck = tycheck("let a = 1 && true");
    assert!(
      tycheck
        .diagnostics
        .errors()
        .any(|e| e.message().contains("`&&` needs booleans")),
      "expected a boolean operand error"
    );
  }

  #[test]
  fn the_side_a_known_left_side_skips_is_not_checked() {
    // As in an `if` whose condition is known, what never runs isn't reported for what it
    // would do: `xs[-1]` here.
    let code = "let xs = [1]\nlet n = 0\n\
      let a = n > 0 && xs[n - 1] == 1\n\
      let b = n == 0 || xs[n - 1] == 1";
    let tycheck = tycheck(code);
    assert!(!tycheck.diagnostics.has_errors());
    expect_type_for_definition(&tycheck, "a", Ty::Boolean(Some(false)));
    expect_type_for_definition(&tycheck, "b", Ty::Boolean(Some(true)));
  }
}

mod purity {
  use super::*;

  fn value_is_pure(code: &str, def: &str) -> bool {
    let tycheck = tycheck(code);
    let value = *tycheck.ty_db.definition(def).expect("definition").value();
    tycheck.is_pure(&value)
  }

  /// A call that goes by the types its function is written with does what its definition does.
  #[test]
  fn a_call_by_its_types_is_as_pure_as_the_definition() {
    let is_pure = |body: &str| {
      let checked = tycheck(&format!(
        "f told(s: string, long: boolean): string {{ {body} }}\n\
         f go(s: string, long: boolean) = told(s, long)"
      ));
      let go = checked.ty_db.definition_expr("go").expect("definition");
      match go {
        tycheck::typed_hir::TypedExpr::FunctionDef(go) => checked.is_pure(&go.body),
        other => panic!("{:?}", other),
      }
    };
    assert!(is_pure("s + \"!\""));
    assert!(is_pure("if long { s } else { \"a\" }"));
    assert!(!is_pure("print(s)\n s"));
    assert!(!is_pure("if long { s } else { told(s, true) }"));
  }

  #[test]
  fn arithmetic_and_pure_calls_are_pure() {
    assert!(value_is_pure("let a = 1 + 2", "a"));
    assert!(value_is_pure(
      "f double(x) { x * 2 }\nlet a = double(3)",
      "a"
    ));
    // Array methods (`.push`, `.length`) need the std library's primitive methods, which
    // these tests don't load; the LLVM array snapshot covers them staying folded.
  }

  #[test]
  fn calls_that_print_are_impure() {
    // The result of `noisy()` is known (1), but calling it must still print.
    assert!(!value_is_pure(
      "f noisy() { print(\"hi\"); 1 }\nlet a = noisy()",
      "a"
    ));
    assert!(!value_is_pure(
      "f outer() { noisy() }\nf noisy() { print(\"hi\"); 1 }\nlet a = outer()",
      "a"
    ));
  }

  const SHAPES: &str = "trait Area { f area(self): number; }\n\
    struct Circle { r: number }\n\
    struct Rect { w: number, h: number }\n\
    impl Area for Rect { f area(self) = self.w * self.h }\n";

  #[test]
  fn a_trait_method_call_whose_every_impl_is_pure_is_pure() {
    // A loop over a circle and a rectangle calls `area` on either.
    let code = format!(
      "{}impl Area for Circle {{ f area(self) = 3 * self.r * self.r }}\n\
       f total(shapes) = for s in shapes |0| |acc| acc + s.area()\n\
       let a = total([Circle {{ r: 1 }}, Rect {{ w: 2, h: 3 }}])",
      SHAPES
    );
    assert!(value_is_pure(&code, "a"));
    expect_type_for_definition(&tycheck(&code), "a", Ty::number_value(9.0));
  }

  #[test]
  fn a_trait_method_call_is_impure_when_an_impl_is() {
    let code = format!(
      "{}impl Area for Circle {{ f area(self) {{ print(\"circle\"); 3 * self.r * self.r }} }}\n\
       f total(shapes) = for s in shapes |0| |acc| acc + s.area()\n\
       let a = total([Circle {{ r: 1 }}, Rect {{ w: 2, h: 3 }}])",
      SHAPES
    );
    assert!(!value_is_pure(&code, "a"));
  }

  #[test]
  fn a_trait_method_that_calls_itself_on_its_fields_is_not_counted_pure() {
    // Working out whether `size` is pure comes back to `size`: it isn't counted as pure,
    // and the question ends.
    let code = "trait Size { f size(self): number; }\n\
      struct Leaf { n: number }\n\
      struct Node { left: Leaf | Node, right: Leaf | Node }\n\
      impl Size for Leaf { f size(self) = 1 }\n\
      impl Size for Node { f size(self) = self.left.size() + self.right.size() }\n\
      f total(trees) = for t in trees |0| |acc| acc + t.size()\n\
      let a = total([Leaf { n: 1 }, Node { left: Leaf { n: 2 }, right: Leaf { n: 3 } }])";
    assert!(!value_is_pure(code, "a"));
  }
}

mod own_operators {
  use super::*;
  use tycheck::typed_hir::{Num, NumTy};

  fn f64(n: f64) -> Ty {
    Ty::Number(NumTy::F64, Some(Num::Float(n)))
  }

  const V: &str = "struct V { x: f64 }\n\
    impl Add for V { f add(self, other: V) = V { x: self.x + other.x } }\n\
    impl Mul for V { f mul(self, by: f64) = V { x: self.x * by } }\n\
    impl Compare for V { f compare(self, other: V) = if self.x < other.x { -1 } else if self.x > other.x { 1 } else { 0 } }\n";

  fn check(code: &str) -> TyCheck {
    tycheck(&format!("{V}{code}"))
  }

  fn errors(code: &str) -> Vec<String> {
    let checked = check(code);
    let errors = checked.diagnostics.errors();
    errors.map(|e| e.message().to_string()).collect()
  }

  #[test]
  fn what_is_known_is_worked_out() {
    let tycheck = check(
      "let sum = (V { x: 1 } + V { x: 2 } * 2).x\n\
       let less = V { x: 1 } < V { x: 2 }\n\
       let most = V { x: 1 } >= V { x: 2 }\n\
       f add(a, b) = a + b\n\
       let own = add(V { x: 1 }, V { x: 2 }).x\n\
       let built_in = add(1, 2)",
    );
    assert!(!tycheck.diagnostics.has_errors());
    expect_type_for_definition(&tycheck, "sum", f64(5.0));
    expect_type_for_definition(&tycheck, "less", Ty::Boolean(Some(true)));
    expect_type_for_definition(&tycheck, "most", Ty::Boolean(Some(false)));
    expect_type_for_definition(&tycheck, "own", f64(3.0));
    expect_type_for_definition(&tycheck, "built_in", Ty::int(3));
  }

  #[test]
  fn an_operator_that_does_something_is_not_left_out() {
    let is_pure = |code: &str| {
      let tycheck = check(code);
      let value = *tycheck.ty_db.definition("a").expect("definition").value();
      tycheck.is_pure(&value)
    };
    assert!(is_pure("let a = V { x: 1 } + V { x: 2 }"));
    let loud =
      "struct L { x: f64 }\nimpl Sub for L { f sub(self, by: f64) { print(1); self.x } }\n";
    assert!(!is_pure(&format!("{loud}let a = L {{ x: 1 }} - 2")));
    assert!(!is_pure(&format!(
      "{loud}f less(a, b) = a - b\nlet a = less(L {{ x: 1 }}, 2)"
    )));
  }

  #[test]
  fn the_left_side_decides() {
    assert_eq!(errors("let a = V { x: 1 } * 2"), Vec::<String>::new());
    assert_eq!(
      errors("let a = 2 * V { x: 1 }"),
      vec!["cannot multiply a `number` by a `V`".to_string()]
    );
    // What a function is given is known at the call.
    assert_eq!(
      errors("f g(a, b) = a * b\nlet a = g(V { x: 1 }, 2)"),
      Vec::<String>::new()
    );
    assert!(!errors("f g(a, b) = a * b\nlet a = g(2, V { x: 1 })").is_empty());
  }

  #[test]
  fn a_built_in_type_has_the_traits_of_its_operators() {
    let least = "f least<T: Compare>(x: T, y: T): T = if y < x { y } else { x }\n";
    let given = |args: &str| errors(&format!("{least}let a = least({args})"));
    assert_eq!(given("1, 2"), Vec::<String>::new());
    assert_eq!(given("\"a\", \"b\""), Vec::<String>::new());
    assert_eq!(given("V { x: 1 }, V { x: 2 }"), Vec::<String>::new());
    assert_eq!(given("true, false").len(), 2);
  }

  #[test]
  fn a_trait_declared_as_the_preludes_is_the_preludes() {
    let own = |methods: &str| {
      tycheck(&format!(
        "trait Add {{ {methods} }}\nstruct W {{ x: f64 }}\n\
         impl Add for W {{ f add(self, by) = self.x + by }}\nlet a = W {{ x: 1 }} + 2"
      ))
    };
    let same = own("f add(self, other);");
    assert!(!same.diagnostics.has_errors());
    expect_type_for_definition(&same, "a", f64(3.0));
    assert!(own("f add(self, other): f64;").diagnostics.has_errors());
  }
}

mod struct_fields {
  use super::*;

  const POINT: &str = "struct Point {\n  x: number,\n  y: number,\n}\n";

  fn errors(code: &str) -> Vec<String> {
    let tycheck = tycheck(code);
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  fn assert_error(code: &str, expected: &str) {
    let errs = errors(code);
    assert!(
      errs.iter().any(|e| e.contains(expected)),
      "expected an error containing {:?}, got {:?}",
      expected,
      errs
    );
  }

  /// A struct's name isn't one of it: it has no fields to read, nor to learn of.
  #[test]
  fn a_structs_name_has_no_fields() {
    for read in ["Point.x", "Point.x()", "Point.moved(1).x"] {
      let errs = errors(&format!(
        "struct Point {{ x: number }}\nf go() = {read}\nlet a = {read}"
      ));
      assert_eq!(errs.len(), 2, "{}: {:?}", read, errs);
      assert!(errs[0].contains("has no field"), "{}: {:?}", read, errs);
    }
  }

  #[test]
  fn field_access_has_the_fields_value() {
    let code = format!("{}let p = Point {{ x: 1, y: 2 }}\nlet a = p.x", POINT);
    let tycheck = tycheck(&code);
    expect_type_for_definition(&tycheck, "a", Ty::number_value(1.0));
    let p = tycheck.ty_db.definition_expr("p").map(|e| e.ty().deconst());
    assert_eq!(p, Some(Ty::Instance("Point".into(), Vec::new(), None)));
  }

  #[test]
  fn a_fields_value_is_known_through_a_parameter() {
    // Each call is checked with its own instance: the two aren't taken for each other.
    let code = format!(
      "{}f scaled(p) = p.x * 7\nlet a = scaled(Point {{ x: 3, y: 0 }})\nlet b = scaled(Point {{ x: 4, y: 0 }})",
      POINT
    );
    let tycheck = tycheck(&code);
    expect_type_for_definition(&tycheck, "a", Ty::number_value(21.0));
    expect_type_for_definition(&tycheck, "b", Ty::number_value(28.0));
  }

  #[test]
  fn a_field_has_its_declared_type_where_its_value_would_narrow_it() {
    // A `number` in a `number | string` field, and an array literal in an array field: the
    // field's declared type is what using it goes by.
    let tycheck = tycheck(
      "struct S { e: number | string, xs: [number] }\n\
       let s = S { e: 1, xs: [1, 2] }\n\
       let e = s.e\n\
       let xs = s.xs",
    );
    let ty = |name: &str| tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    assert_eq!(
      ty("e").map(|t| t.written().to_string()),
      Some("number | string".to_string())
    );
    assert_eq!(ty("xs"), Some(Ty::array_of(Ty::number())));
  }

  #[test]
  fn construction_needs_exactly_the_declared_fields() {
    assert_error(
      &format!("{}let p = Point {{ x: 1 }}", POINT),
      "missing field `y`",
    );
    assert_error(
      &format!("{}let p = Point {{ x: 1, y: 2, z: 3 }}", POINT),
      "has no field `z`",
    );
    assert_error(
      &format!("{}let p = Point {{ x: \"one\", y: 2 }}", POINT),
      "field `x` of `Point` has the wrong type",
    );
  }

  #[test]
  fn declarations_are_checked() {
    assert_error(
      "struct A {\n  b: Nope,\n}",
      "cannot find type `Nope` in this scope",
    );
    assert_error("struct A {\n  a: A,\n}", "struct `A` contains itself");
    assert_error(
      "struct A {\n  x: number,\n  x: string,\n}",
      "declares field `x` twice",
    );
  }

  #[test]
  fn reading_an_undeclared_field_is_an_error() {
    assert_error(
      &format!("{}let p = Point {{ x: 1, y: 2 }}\nlet z = p.z", POINT),
      "struct `Point` has no field `z`",
    );
  }

  #[test]
  fn instances_satisfy_duck_typed_parameters_by_their_fields() {
    let ok = format!(
      "{}f sum(o) {{ o.x + o.y }}\nlet s = sum(Point {{ x: 1, y: 2 }})",
      POINT
    );
    assert!(errors(&ok).is_empty(), "{:?}", errors(&ok));
    assert_error(
      &format!(
        "{}f needs_z(o) {{ o.z }}\nlet z = needs_z(Point {{ x: 1, y: 2 }})",
        POINT
      ),
      "`needs_z`'s `o` parameter needs `.z`",
    );
  }

  #[test]
  fn nested_struct_fields() {
    let code = format!(
      "{}struct Line {{\n  from: Point,\n  to: Point,\n}}\nlet l = Line {{ from: Point {{ x: 0, y: 0 }}, to: Point {{ x: 3, y: 4 }} }}\nlet y = l.to.y",
      POINT
    );
    assert!(errors(&code).is_empty(), "{:?}", errors(&code));
    assert_error(
      &format!(
        "{}struct Line {{\n  from: Point,\n}}\nlet l = Line {{ from: 1 }}",
        POINT
      ),
      "field `from` of `Line` has the wrong type",
    );
  }
}

mod let_annotations {
  use super::*;

  fn errors(code: &str) -> Vec<String> {
    tycheck(code)
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  #[test]
  fn matching_annotations_keep_the_value_type() {
    let tycheck = tycheck("let n: number = 1 + 2\nlet s: string = \"a\"\nlet b: boolean = n > 2");
    expect_type_for_definition(&tycheck, "n", Ty::number_value(3.0));
    expect_type_for_definition(&tycheck, "b", Ty::Boolean(Some(true)));
  }

  #[test]
  fn mismatched_annotations_are_errors() {
    let errs = errors("let n: number = \"three\"");
    assert!(
      errs
        .iter()
        .any(|e| e.contains("the value of `n` doesn't match its declared type")),
      "{:?}",
      errs
    );
    assert!(errors("let n: Nope = 1")
      .iter()
      .any(|e| e.contains("cannot find type `Nope` in this scope")));
  }

  #[test]
  fn shapes_and_structs() {
    let point = "struct Point {\n  x: number,\n  y: number,\n}\n";
    // A struct instance fits a shape with (some of) its fields.
    let ok = format!("{}let p: {{ x: number }} = Point {{ x: 1, y: 2 }}", point);
    assert!(errors(&ok).is_empty(), "{:?}", errors(&ok));
    // An object literal doesn't fit a struct type: structs are nominal.
    let errs = errors(&format!("{}let p: Point = {{ x: 1, y: 2 }}", point));
    assert!(
      errs
        .iter()
        .any(|e| e.contains("the value of `p` doesn't match its declared type")),
      "{:?}",
      errs
    );
    // A shape needs its fields.
    let errs = errors("let o: { x: number } = { y: 1 }");
    assert!(
      errs
        .iter()
        .any(|e| e.contains("the value of `o` doesn't match its declared type")),
      "{:?}",
      errs
    );
  }

  #[test]
  fn unknown_values_fit_any_annotation() {
    // `n` isn't known inside `f`, so the annotation can't be contradicted.
    let code = "f g(n) { let m: number = n; m }\nlet r = g(1)";
    assert!(errors(code).is_empty(), "{:?}", errors(code));
  }

  #[test]
  fn an_unknown_value_is_what_its_annotation_says() {
    let code = |given: &str| {
      format!(
        "struct Out {{ held: string }}\n\
         impl Out {{ f sized(self): number = 1 }}\n\
         f g(o) {{ let out: Out = o; let n: number = out.sized(); out.wrong }}\nlet r = g({given})"
      )
    };
    // Its fields are known where the function is defined.
    let errs = errors(&code("Out { held: \"a\" }"));
    assert_eq!(errs[0], "struct `Out` has no field `wrong`", "{:?}", errs);
    // What a call gives is still checked.
    let errs =
      errors("struct Out { held: string }\nf g(o) { let out: Out = o; out.held }\nlet r = g(1)");
    assert_eq!(
      errs[0],
      "the value of `out` doesn't match its declared type"
    );
  }
}

/// A function that calls itself with what's known is followed, but only as far as it's sure to go.
mod known_recursion {
  use super::*;
  use tycheck::typed_hir::{Num, NumTy};

  /// With `start(1)` a number that isn't known.
  fn check(code: &str) -> TyCheck {
    tycheck(&format!("f start(n: i32): i32 = start(n)\n{code}"))
  }

  fn errors(code: &str) -> Vec<String> {
    let tycheck = check(code);
    let errors = tycheck.diagnostics.items().iter().filter(|d| d.is_error());
    errors.map(|d| d.message().to_string()).collect()
  }

  const MAY: &str =
    "f may(n: i32): Option<i32> = if n > start(1) { Option::Some(n) } else { Option::None }\n";

  #[test]
  fn it_isnt_followed_where_it_may_not_be_called() {
    for body in [
      "if xs[n] > start(1) { go(xs, n + 1) } else { n }",
      "if xs[n] > start(1) { n } else { go(xs, n + 1) }",
      "match xs[n] > start(1) { true => go(xs, n + 1), false => n }",
      "match may(xs[n]) { Option::Some(x) => go(xs, n + 1), _ => n }",
      "if xs[n] > start(1) && go(xs, n + 1) > 2 { 1 } else { n }",
      "if xs[n] > start(1) || go(xs, n + 1) > 2 { 1 } else { n }",
      "{ guard xs[n] > start(1) else { n }\n go(xs, n + 1) }",
      "{ let Option::Some(x) = may(xs[n]) else { n }\n go(xs, n + 1) }",
      "while xs[n] > start(1) |0| |a| go(xs, n + 1)",
      "for k in 0..xs[n] - start(1) |0| |a| a + go(xs, n + 1)",
      "if xs[n] > start(1) { on(xs, n) } else { n }",
    ] {
      for go in ["f go(xs: [i32], n: i32): i32", "f go(xs, n)"] {
        let on = "f on(xs: [i32], n: i32): i32 = go(xs, n + 1)";
        let errs = errors(&format!("{MAY}{go} = {body}\n{on}\nlet a = go([1, 2], 0)"));
        assert_eq!(errs, [""; 0], "{} = {}", go, body);
      }
    }
    let tried = "f go(xs: [i32], n: i32): Option<i32> { let x = may(xs[n])?\n go(xs, n + 1)? }";
    assert_eq!(
      errors(&format!("{MAY}{tried}\nlet a = go([1, 2], 0)")),
      [""; 0]
    );
  }

  #[test]
  fn it_is_where_its_sure_to_be() {
    let past = "index 2 is past the end of an array of 2 elements";
    for body in [
      "if xs[n] > 0 { go(xs, n + 1) } else { n }",
      "match xs[n] > 0 { true => go(xs, n + 1), false => n }",
      "{ guard xs[n] > 0 else { n }\n go(xs, n + 1) }",
      "xs[n] + go(xs, n + 1)",
    ] {
      let errs = errors(&format!(
        "f go(xs: [i32], n: i32): i32 = {body}\nlet a = go([1, 2], 0)"
      ));
      assert_eq!(errs, [past], "{}", body);
    }
    // A call that may not be made is still looked at, once.
    let at = "f at(xs: [i32], n: i32): i32 = xs[n]";
    let errs = errors(&format!(
      "{at}\nlet a = if start(1) > 2 {{ at([1, 2], 2) }} else {{ 0 }}"
    ));
    assert_eq!(errs, [past]);
  }

  #[test]
  fn what_it_gives_is_known() {
    let i32 = |n| Ty::Number(NumTy::I32, Some(Num::Int(n)));
    let fact = "f fact(n: i32): i32 = if n <= 1 { 1 } else { n * fact(n - 1) }";
    let t = check(&format!("{fact}\nlet a = fact(5)"));
    expect_type_for_definition(&t, "a", i32(120));
    // Where the call itself may not be made, too.
    let t = check(&format!("{fact}\nf go(n: i32) {{ let a = if n > 2 {{ fact(5) == 120 }} else {{ true }}\n a }}\nlet a = fact(6)"));
    expect_type_for_definition(&t, "a", i32(720));
    let sum =
      "f sum(xs: [i32], n: i32): i32 = match n < 3 { true => xs[n] + sum(xs, n + 1), false => 0 }";
    let t = check(&format!("{sum}\nlet a = sum([1, 2, 4], 0)"));
    expect_type_for_definition(&t, "a", i32(7));
  }
}

/// A function whose result is written gives that (docs/design/written-types.md).
mod written_results {
  use super::*;
  use tycheck::typed_hir::{Num, NumTy};

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn errors(code: &str) -> Vec<String> {
    let tycheck = check(code);
    let errors = tycheck.diagnostics.items().iter().filter(|d| d.is_error());
    errors.map(|d| d.message().to_string()).collect()
  }

  fn written(code: &str, name: &str) -> String {
    let tycheck = check(code);
    assert!(
      !tycheck.diagnostics.has_errors(),
      "{}: {:?}",
      code,
      tycheck.diagnostics.items()
    );
    let ty = tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    ty.map(|ty| ty.written().to_string()).unwrap_or_default()
  }

  /// The type of `call` where `n: i32`, `s: string` and `p: Sq` aren't known.
  fn gives(defined: &str, call: &str) -> String {
    written(
      &format!(
        "trait Area {{ f area(self): i32 }}\nstruct Sq {{ r: i32 }}\n\
         impl Area for Sq {{ f area(self): i32 = self.r }}\n{defined}\n\
         f go(n: i32, s: string, p: Sq) = {call}"
      ),
      "go",
    )
    .replace("f(i32, string, Sq): ", "")
  }

  #[test]
  fn a_call_gives_the_result_thats_written() {
    let some = "f some(n: i32): Option<i32> = Option::Some(n)";
    assert_eq!(gives(some, "some(n)"), "Option<i32>");
    // With the result left off, it's what the body gives.
    let some = "f some(n: i32) = Option::Some(n)";
    assert_eq!(gives(some, "some(n)"), "Option::Some<i32>");
    let same = "f same(a: Area): Area = a";
    assert_eq!(gives(same, "same(p)"), "Area");
    let either = "f either(x: i32 | string): i32 | string = x";
    assert_eq!(gives(either, "either(n)"), "i32 | string");
    // A method, whose `self` its `impl` gives the type of.
    let grown =
      "impl Sq { f grown(self, by: i32): Option<Sq> = Option::Some(Sq { r: self.r + by }) }";
    assert_eq!(gives(grown, "p.grown(n)"), "Option<Sq>");
    // Where a branch gives a variant that holds nothing.
    let none =
      "f if_more(n: i32): Option<i32> = if n > 1 { Option::Some(n) } else { Option::None }";
    let both = "f go(n: i32) = match if_more(n) { Option::Some(n) => n, Option::None => 0 }";
    assert_eq!(gives(none, "if_more(n)"), "Option<i32>");
    assert_eq!(errors(&format!("{none}\n{both}")), [""; 0]);
    // One that waits gives a task of it.
    let later = "f later(t: Task<i32>, n: i32): Task<Option<i32>> { t.await; Option::Some(n) }\n\
                 f go(t: Task<i32>, n: i32) = later(t, n)";
    let gives = "f(Task<i32>, i32): Task<Option<i32>>";
    assert_eq!(written(later, "go"), gives);
  }

  #[test]
  fn what_is_known_is_still_worked_out() {
    let i32 = |n| Ty::Number(NumTy::I32, Some(Num::Int(n)));
    let share = "f share(total: i32, among: i32): i32 = total / among\n";
    let a = check(&format!("{share}let a = share(12, 4)"));
    expect_type_for_definition(&a, "a", i32(3));
    assert_eq!(
      errors(&format!("{share}let a = share(12, 0)")),
      ["this divides an integer by zero"]
    );
    let last = "f last(xs: [i32]): i32 = xs[xs.length() - 1]\n";
    let a = check(&format!("{last}let a = last([1, 2, 5])"));
    expect_type_for_definition(&a, "a", i32(5));
    // A variant without fields is all known.
    let or =
      "f or(n: Option<i32>, other: i32): i32 = match n { Option::Some(n) => n, _ => other }\n";
    let a = check(&format!("{or}let a = or(Option::None, 4)"));
    expect_type_for_definition(&a, "a", i32(4));
    // Not all of it is: what's wrong is found when the program runs.
    assert_eq!(
      errors(&format!("{share}f go(n: i32) = share(n, 0)")),
      [""; 0]
    );
    let share = share.replace("): i32", ")");
    let errs = errors(&format!("{share}f go(n: i32) = share(n, 0)"));
    assert_eq!(errs, ["this divides an integer by zero"]);
  }

  /// A type that leaves something out doesn't say what a call gives.
  #[test]
  fn what_is_left_out_comes_from_the_call() {
    let twice = "f twice(x: number): number = x * 2";
    assert_eq!(gives(twice, "twice(n)"), "i32");
    // A shape says what a value has at least.
    let shape = "f same(a: i32, p: { r: i32 }): { r: i32 } = p";
    assert_eq!(gives(shape, "same(n, { r: n, q: s }).q"), "string");
    let first = "f first(n: i32, xs: array): i32 | string = xs[0]";
    assert_eq!(gives(first, "first(n, [s])"), "string");
    let first = "f first<T>(xs: [T], n: i32): T = xs[n]";
    assert_eq!(gives(first, "first([s], n)"), "string");
  }

  /// Calls go by what's written only where the definition is sure to give that. Where it can't tell, each
  /// call is looked at.
  #[test]
  fn a_result_that_isnt_what_is_written_is_found() {
    let wrong = |code: &str| errors(&format!("struct Two<A, B> {{ a: A, b: B }}\n{code}"));
    for code in [
      "f told(x: i32): string = x",
      "f told(x: i32): string = if x > 3 { x } else { \"small\" }",
      "f told(x: i32): Option<string> = Option::Some(x)",
      "f told(x: i32): string = later(x)\nf later(y) = y",
      "f told(x: i32): string = down(x)\nf down(n) = if n == 0 { 0 } else { down(n - 1) }",
      "f told(x: i32): string { let xs = []\n let ys = xs.push(x)\n ys[0] }",
    ] {
      // At the definition, whether it's called or not, and only there.
      let says = "`told` returns the wrong type";
      assert_eq!(wrong(code), [says], "{}", code);
      let called = format!("{code}\nf go(n: i32) = told(n)");
      assert!(
        wrong(&called).iter().all(|e| e == says),
        "{}: {:?}",
        called,
        wrong(&called)
      );
    }
    for code in [
      "f told<A, B>(p: Two<A, B>): Two<B, A> = p\nf go(n: i32, s: string) = told(Two { a: n, b: s })",
      "f told<A, B>(a: A, b: B): A = b\nf go(n: i32, s: string) = told(n, s)",
      "f told(x: i32, by: f(i32)): string = by(x)\nf go(n: i32) = told(n, f(x) = x + 1)",
      "f told(x: i32, xs: array): string = xs[x]\nf go(n: i32) = told(n, [n])",
    ] {
      assert_eq!(wrong(code), ["`told` returns the wrong type here"], "{}", code);
    }
  }

  /// A function above others can call them, but not run before what they use has a value. That's found by
  /// following calls, so one that goes by its types has to know what it needs.
  #[test]
  fn what_a_call_needs_has_to_be_defined() {
    let start = "f start(n: i32): i32 = start(n)\n";
    let too_early = |name: &str| format!("`{name}` is used before its definition");
    for (code, early) in [
      ("f a(n: i32): i32 = b(n)", "b"),
      ("f z(n: i32): i32 = b(n)\nf a(n: i32): i32 = z(n)", "b"),
      // One that doesn't write its types is on the way.
      ("f z(n) = b(n)\nf a(n: i32): i32 = z(n)", "b"),
      // It's in a function made in it.
      (
        "f a(n: i32): i32 { let g = f(x: i32): i32 = b(x); g(n) }",
        "b",
      ),
    ] {
      let below = "let by = start(2)\nf b(n: i32): i32 = n + by";
      let early = [too_early(early)];
      let run = "let run = a(start(1))";
      assert_eq!(
        errors(&format!("{start}{code}\n{run}\n{below}")),
        early,
        "{}",
        code
      );
      // Another function may call it, and is as early.
      let through = "f c(n: i32): i32 = a(n)\nlet run = c(start(1))";
      assert_eq!(
        errors(&format!("{start}{code}\n{through}\n{below}")),
        early,
        "{}",
        code
      );
      // It's fine once that's defined.
      let fine = [""; 0];
      assert_eq!(
        errors(&format!("{start}{code}\n{below}\n{run}")),
        fine,
        "{}",
        code
      );
      let through = "f c(n: i32): i32 = a(n)";
      assert_eq!(
        errors(&format!(
          "{start}{code}\n{through}\n{below}\nlet run = c(start(1))"
        )),
        fine
      );
      // In a block too.
      let block = |inner: &str| format!("{start}f go(m: i32): i32 {{\n{inner}\nrun }}");
      assert_eq!(
        errors(&block(&format!("{code}\n{run}\n{below}"))),
        early,
        "{}",
        code
      );
      assert_eq!(
        errors(&block(&format!("{code}\n{below}\n{run}"))),
        fine,
        "{}",
        code
      );
    }
    // `b` is defined, and what that needs isn't.
    let code = "f a(n: i32): i32 = b(n)\nf b(n: i32): i32 = c(n)\nlet run = a(start(1))\n\
                let by = start(2)\nf c(n: i32): i32 = n + by";
    assert_eq!(errors(&format!("{start}{code}")), [too_early("c")]);
    // What a struct's field is left out for.
    let code = "f a(n: i32): i32 = P { n: n }.k\nlet run = a(start(1))\n\
                let by = start(2)\nstruct P { n: i32, k: i32 = by }";
    let says = "`P`'s default for `k` is used before its definition";
    assert_eq!(errors(&format!("{start}{code}")), [says]);
    // Two that call each other.
    let code = "f a(n: i32): i32 = if n > 2 { b(n - 1) } else { n }\n\
                f b(n: i32): i32 = if n > 3 { a(n - 2) } else { by }\n";
    let (run, by) = ("let run = a(start(1))", "let by = start(2)");
    let above = format!("{start}{by}\n{code}{run}");
    assert_eq!(errors(&above), [""; 0]);
  }

  /// A function used as a value where it has no definition yet isn't known there, so what's wrong with that is
  /// found by a call.
  #[test]
  fn what_isnt_known_at_the_definition_is_looked_at_by_calls() {
    for code in [
      "f a(n: i32): i32 = if a > 2 { n } else { 0 }",
      "f a(n: i32): i32 { let same = f(m: i32): i32 = if a > 2 { m } else { 0 }\n same(n) }",
      "f a(n: i32): i32 = if b > 2 { n } else { 0 }\nf b(n: i32): i32 = n",
    ] {
      let errs = errors(&format!("{code}\nf go(n: i32) = a(n)"));
      assert_eq!(errs.len(), 1, "{}: {:?}", code, errs);
      assert!(errs[0].contains("cannot compare"), "{}: {:?}", code, errs);
    }
    // Nor is what's given to one that's being defined looked at there.
    for (code, call) in [
      (
        "f a(n: i32): i32 = if n > 1 { a(\"x\") } else { n }",
        "a(n)",
      ),
      ("f a(n: i32): i32 = if n > 1 { a() } else { n }", "a(n)"),
      (
        "f a(n: i32): i32 { let in_it = f(m: i32): i32 = a(\"x\")\n in_it(n) }",
        "a(n)",
      ),
      (
        "impl Q { f a(self, n: i32): i32 = if n > 1 { self.a(\"x\") } else { n } }",
        "q.a(n)",
      ),
      (
        "impl Q { f a(self, n: i32): i32 = self.b(\"x\")\n f b(self, n: i32): i32 = n }",
        "q.a(n)",
      ),
      (
        "impl Q { f z(self, n: i32): i32 = self.a(n)\n f a(self, n: i32): i32 = self.b(\"x\")\n\
         f b(self, n: i32): i32 = n }",
        "q.z(n)",
      ),
      // Two need the one that's wrong, which is checked ahead for the first.
      (
        "f z(n: i32): i32 = a(n)\nf y(n: i32): i32 = a(n)\n\
         f a(n: i32): i32 = if a > n { 1 } else { 2 }",
        "y(n)",
      ),
    ] {
      let errs = errors(&format!(
        "struct Q {{ n: i32 }}\n{code}\nf go(q: Q, n: i32) = {call}"
      ));
      assert_eq!(errs.len(), 1, "{}: {:?}", code, errs);
      let says = [
        "doesn't fit",
        "takes 1 argument but 0 were given",
        "cannot compare",
      ];
      assert!(
        says.iter().any(|s| errs[0].contains(s)),
        "{}: {:?}",
        code,
        errs
      );
    }
  }

  /// So it does given a function, if its type says what it's given and gives. That's looked at for those
  /// types, in place of the calls of it.
  #[test]
  fn a_call_given_a_function_does_too() {
    let over = "f over(n: i32, by: f(i32): i32): Option<i32> = Option::Some(by(n))";
    assert_eq!(gives(over, "over(n, f(x) = x + 1)"), "Option<i32>");
    let by = format!("{over}\nf more(x) = x + 1");
    assert_eq!(gives(&by, "over(n, more)"), "Option<i32>");
    // Its own type says enough where that's all there is.
    let on = format!("{over}\nf on(n: i32, by: f(i32): i32): Option<i32> = over(n, by)");
    assert_eq!(gives(&on, "on(n, f(x) = x + 1)"), "Option<i32>");
    // One whose type leaves something out is followed.
    for over in [
      "f over(n: i32, by): Option<i32> = Option::Some(by(n))",
      "f over(n: i32, by: f(i32)): Option<i32> { by(n)\n Option::Some(n) }",
      "f over(n: i32, by: f(number): number): Option<i32> { by(n)\n Option::Some(n) }",
    ] {
      assert_eq!(
        gives(over, "over(n, f(x) = x + 1)"),
        "Option::Some<i32>",
        "{}",
        over
      );
    }
    // And so is one that's all known, given a function that is.
    let over = "f over(n: i32, by: f(i32): i32): i32 = by(n) + 1";
    let a = check(&format!("{over}\nlet a = over(3, f(x) = x * 2)"));
    expect_type_for_definition(&a, "a", Ty::Number(NumTy::I32, Some(Num::Int(7))));
  }

  #[test]
  fn whats_wrong_in_a_given_function_is_found() {
    let over = "f over(n: i32, by: f(i32): i32): i32 = by(n) + 1\n";
    let given = |by: &str| errors(&format!("{over}{by}"));
    for (by, says) in [
      ("f go(n: i32) = over(n, f(x) = x.nowhere)", "this argument doesn't fit `over`'s `by` parameter"),
      ("f go(n: i32) = over(n, f(x) = \"a\")", "this argument doesn't fit `over`'s `by` parameter"),
      // Fine for some number, which isn't what it's given.
      ("f go(n: i32) = over(n, f(x) { let y = x * 2.5\n 1 })", "`i32` and `f64` don't mix"),
      ("f half(x) { let y = x * 2.5\n 1 }\nf go(n: i32) = over(n, half)", "`i32` and `f64` don't mix"),
      ("f go(n: i32) = over(n, f(x) = x / 0)", "this divides an integer by zero"),
      // What it uses has to have a value.
      (
        "f start(n: i32): i32 = start(n)\nlet run = over(start(1), f(x) = below(x))\n\
         let by = start(2)\nf below(n: i32): i32 = n + by",
        "`below` is used before its definition",
      ),
      (
        "f start(n: i32): i32 = start(n)\nf go(n: i32): i32 = over(n, f(x) = below(x))\nlet run = go(start(1))\n\
         let by = start(2)\nf below(n: i32): i32 = n + by",
        "`below` is used before its definition",
      ),
      (
        "f start(n: i32): i32 = start(n)\nf go(n: i32): i32 = over(n, below)\nlet run = go(start(1))\n\
         let by = start(2)\nf below(n: i32): i32 = n + by",
        "`below` is used before its definition",
      ),
    ] {
      let errs = given(by);
      assert_eq!(errs.len(), 1, "{}: {:?}", by, errs);
      assert!(errs[0].contains(says), "{}: {:?}", by, errs);
    }
    // What it gives isn't known, so the call is looked at, and what's done with that.
    let kept = "struct Kept { by: f(i32) }\nf go(k: Kept, n: i32) = over(n, f(x) = k.by(x))";
    assert_eq!(given(kept), [""; 0]);
  }

  /// A function that isn't looked into where it's given has the call followed, which says what's wrong.
  #[test]
  fn whats_wrong_in_a_function_that_isnt_looked_into_is_found() {
    let shape = "f over(n: i32, p: { by: f(i32): i32 }): i32 = p.by(n)";
    let each = "f over(n: i32, fs: [f(i32): i32]): i32 = for g in fs |0| |sum| sum + g(n)";
    let takes = "f over(n: i32, by: f(f(i32): i32): i32): i32 = by(f(x) = x * 2.5)";
    let one = "f over(n: i32, by: f(i32): i32): i32 = by(n)";
    let pick = format!("{one}\nf pick(p: {{ by: f(i32): i32 }}) = p.by");
    let wrong = "f(x) { let y = x * 2.5\n 1 }";
    for (over, call, says) in [
      (shape, format!("over(n, {{ by: {wrong} }})"), "don't mix"),
      (
        shape,
        "over(n, { by: f(x) = x / 0 })".to_string(),
        "divides an integer by zero",
      ),
      (each, format!("over(n, [{wrong}])"), "don't mix"),
      (takes, "over(n, f(g) = g(n))".to_string(), "don't mix"),
      (
        &pick,
        format!("over(n, pick({{ by: {wrong} }}))"),
        "don't mix",
      ),
    ] {
      let errs = errors(&format!("{over}\nf go(n: i32) = {call}"));
      assert_eq!(errs.len(), 1, "{}: {:?}", call, errs);
      assert!(errs[0].contains(says), "{}: {:?}", call, errs);
    }
    // What it uses has to have a value.
    let early =
      "f start(n: i32): i32 = start(n)\nlet run = over(start(1), { by: f(x) = below(x) })\n\
                 let by = start(2)\nf below(n: i32): i32 = n + by";
    let errs = errors(&format!("{shape}\n{early}"));
    assert_eq!(errs.len(), 1, "{:?}", errs);
    assert!(
      errs[0].contains("`below` is used before its definition"),
      "{:?}",
      errs
    );
  }

  /// One that's kept in a struct, or given in one, is checked for what its place says it's called with: a
  /// call of it from there goes by that.
  #[test]
  fn whats_wrong_in_a_stored_function_is_found() {
    let kept = "struct Kept { by: f(i32): i32 }\nf over(n: i32, k: Kept): i32 = k.by(n)";
    let may = "f over(n: i32, by: Option<f(i32): i32>): i32 = match by {\n\
               Option::Some(one) => one(n), Option::None => n }";
    for (body, says) in [
      ("{ let y = x * 2.5\n 1 }", "don't mix"),
      ("x / 0", "divides an integer by zero"),
      ("\"a\"", ""),
    ] {
      for (over, call) in [
        (kept, format!("over(n, Kept {{ by: f(x) = {body} }})")),
        (may, format!("over(n, Option::Some(f(x) = {body}))")),
      ] {
        let errs = errors(&format!("{over}\nf go(n: i32) = {call}"));
        assert_eq!(errs.len(), 1, "{}: {:?}", call, errs);
        assert!(errs[0].contains(says), "{}: {:?}", call, errs);
      }
    }
    for (over, call) in [
      (kept, "over(n, Kept { by: f(x) = x + 1 })"),
      (may, "over(n, Option::Some(f(x) = x + 1))"),
      (may, "over(n, Option::None)"),
    ] {
      let errs = errors(&format!("{over}\nf go(n: i32) = {call}"));
      assert_eq!(errs, [""; 0], "{}", call);
    }
    // Wherever its type is written.
    let wrong = "f(x) { let y = x * 2.5\n 1 }";
    for code in [
      format!("let fs: [f(i32): i32] = [f(x) = x, {wrong}]"),
      format!("let by: Map<string, f(i32): i32> = [\"a\": {wrong}]"),
      format!("let by: (i32, f(i32): i32) = (1, {wrong})"),
      format!("let by: Option<f(i32): i32> = Option::Some({wrong})"),
      format!("f made(): {{ by: f(i32): i32 }} = {{ by: {wrong} }}"),
      format!("f made(): Option<f(i32): i32> = Option::Some({wrong})"),
      format!("struct Kept {{ by: f(i32): i32 = {wrong} }}"),
      format!("struct Kept {{ by: Option<f(i32): i32> }}\nlet k = Kept {{ by: Option::Some({wrong}) }}"),
      format!("struct Box<T> {{ it: T }}\nf open(b: Box<f(i32): i32>, n: i32): i32 {{ let by = b.it\n by(n) }}\n\
               f go(n: i32) {{ let b = Box {{ it: {wrong} }}\n open(b, n) }}"),
      format!("enum Op {{ One {{ by: f(i32): i32 }}, Two }}\nlet o = Op::One {{ by: {wrong} }}"),
      format!("{kept}\nf go(n: i32) = over(n, Kept {{ by: if n > 2 {{ {wrong} }} else {{ f(x) = x }} }})"),
      // One that's known to be called needs no type for that.
      format!("f go(n: i32) {{ let fs = [{wrong}, f(x) = x]\n fs[0](n) }}"),
    ] {
      let errs = errors(&code);
      assert_eq!(errs.len(), 1, "{}: {:?}", code, errs);
      assert!(errs[0].contains("don't mix"), "{}: {:?}", code, errs);
    }
    // It has to give what's written for what it's given, and not only for something.
    let gives = "struct Kept { by: f(i32): string }\nlet k = Kept { by: f(x) = x }";
    assert_eq!(errors(gives), ["field `by` of `Kept` has the wrong type"]);
    // Where it may be another that's called, that may be why.
    let either = "f go(n: i32) { let fs = [f(x) = x + 1, f(s) = s.length()]\n fs[n](n) }";
    assert_eq!(errors(either), [""; 0]);
    // It may use what has a value by the time it's called.
    let later = "f start(n: i32): i32 = start(n)\nlet k = Kept { by: f(x) = below(x) }\n\
                 let by = start(2)\nf below(n: i32): i32 = n + by\nlet run = over(start(1), k)";
    assert_eq!(errors(&format!("{kept}\n{later}")), [""; 0]);
  }

  /// Nor is one with anything in it that isn't known: what's wrong with that may be found by a call.
  #[test]
  fn nothing_in_the_definition_is_unknown() {
    // (`value` may give the function that this is in, whose type isn't known in it.)
    let state = "enum State { A, B { v: i32 } }\n\
                 impl State { f value(self) = match self { State::B { v } => all, State::A => 0 } }";
    let wait = "f wait(s: State, k: i32): State { State::B { v: s.value() + k } }";
    let all =
      format!("f all(n) {{\n{state}\n{wait}\nlet s = wait(State::A, n)\nwait(s, n).value() }}");
    let errs = errors(&format!("{all}\nf go(n: i32) = all(n)"));
    assert_eq!(errs.len(), 1, "{:?}", errs);
    assert!(errs[0].contains("cannot add"), "{:?}", errs);
    // What always fails has no type, and doesn't need one.
    let may = "f may(n: i32): Result<i32, string> { if n > 2 { Result::Err(\"no\")? }\n n }";
    let both = "f go(n: i32) = match may(n) { Result::Ok(n) => n, Result::Err(_) => 0 }";
    assert_eq!(gives(may, "may(n)"), "Result<i32, string>");
    assert_eq!(errors(&format!("{may}\n{both}")), [""; 0]);
  }

  /// So does a call of one further down, which needn't be checked for it before it's reached.
  #[test]
  fn a_call_of_one_further_down_does_too() {
    let go = |later: &str, call: &str| {
      let code = format!("struct Sq {{ r: i32 }}\nf go(n: i32, s: string) = {call}\n{later}");
      let tycheck = check(&code);
      let go = tycheck.ty_db.definition_expr("go").map(|e| e.ty());
      (go.map(|ty| ty.written().to_string()), errors(&code))
    };
    let is = |ty: &str| Some(format!("f(i32, string): {ty}"));
    let fine: Vec<String> = Vec::new();
    let some = "f some(n: i32): Option<i32> = Option::Some(n)";
    assert_eq!(go(some, "some(n)"), (is("Option<i32>"), fine.clone()));
    let task =
      "f some(t: Task<i32>): Task<i32> { t.await + 1 }\nf start(n: i32): Task<i32> = start(n)";
    assert_eq!(go(task, "some(start(n))"), (is("Task<i32>"), fine.clone()));
    // One whose types leave something out is looked at.
    let some = "f some(n) = Option::Some(n)";
    assert_eq!(go(some, "some(n)"), (is("Option::Some<i32>"), fine.clone()));
    let first = "f first<T>(xs: [T], n: i32): T = xs[n]";
    assert_eq!(go(first, "first([s], n)"), (is("string"), fine));
    // What's wrong with the call is said there, and with what it gives where that's defined.
    let share = "f share(total: i32, among: i32): i32 = total / among";
    for (later, call, says) in [
      (
        share,
        "share(n, s)",
        "`s` doesn't fit `share`'s `among` parameter",
      ),
      (
        share,
        "share(n)",
        "`share` takes 2 arguments but 1 was given",
      ),
      (share, "share(12, 0)", "this divides an integer by zero"),
      (
        "f told(n: i32): string = n",
        "told(n)",
        "`told` returns the wrong type",
      ),
      (
        "f over(n: i32, by: f(i32): i32): i32 = by(n)",
        "over(n, f(x) = s)",
        "this argument doesn't fit",
      ),
    ] {
      let (_, errs) = go(later, call);
      assert_eq!(errs.len(), 1, "{}: {:?}", call, errs);
      assert!(errs[0].contains(says), "{}: {:?}", call, errs);
    }
    // If it isn't sure to give what's written, nor is what went by that: calls of that are followed.
    let state = "enum State { A, B { v: i32 } }\n\
                 impl State { f value(self) = match self { State::B { v } => all, State::A => 0 } }";
    let above = "f above(k: i32): State = wait(State::B { v: k }, k)";
    let wait = "f wait(s: State, k: i32): State { State::B { v: s.value() + k } }";
    let all = format!("f all(n) {{\n{state}\n{above}\n{wait}\nabove(n).value() }}");
    let errs = errors(&format!("{all}\nf go(n: i32) = all(n)"));
    assert_eq!(errs.len(), 1, "{:?}", errs);
    assert!(errs[0].contains("cannot add"), "{:?}", errs);
  }

  /// What a call gives isn't a function, though there's no body that says so.
  #[test]
  fn what_a_call_gives_cant_be_called() {
    let told = "f told(n: i32): i32 = n\n";
    let errs = errors(&format!("{told}f go(n: i32) = told(n)(n)"));
    assert_eq!(errs, ["this is not a function"]);
    let errs = errors(&format!(
      "{told}f go(n: i32) {{ let one = told(n)\n one(n) }}"
    ));
    assert_eq!(errs, ["`one` is not a function"]);
  }

  /// What's read of what a call gives isn't learned of the function.
  #[test]
  fn a_call_teaches_the_definition_nothing() {
    let code = "f early(x: Sq, n: i32): Sq = power(x, n)\n\
                f power(x: Sq, n: i32): Sq = if n == 0 { x } else { power(x, n - 1) }";
    assert_eq!(gives(code, "early(p, n).r + early(p, n).r"), "i32");
  }

  /// A struct holds a function whose type doesn't say what it gives: a call of it can't tell either.
  #[test]
  fn what_a_field_gives_has_to_be_said() {
    let kept = "struct Kept { by: f(i32), to: f(i32): string }\n";
    for body in [
      "k.by(x)",
      "{ let y = x\n k.by(y) }",
      "if x > 1 { \"a\" } else { k.by(x) }",
      "match x { 1 => k.by(x), _ => \"a\" }",
    ] {
      let errs = errors(&format!("{kept}f told(k: Kept, x: i32): string = {body}"));
      let says = "nothing says that `told` returns what it's declared to";
      assert_eq!(errs, [says], "{}", body);
    }
    for fine in [
      "f told(k: Kept, x: i32): string = k.to(x)",
      "f told(k: Kept, x: i32) = k.by(x)",
      "f told(k: Kept, x: i32): _ = k.by(x)",
      "f told(k: Kept, x: i32): i32 { k.by(x)\n x }",
    ] {
      assert_eq!(errors(&format!("{kept}{fine}")), [""; 0], "{}", fine);
    }
  }
}

mod param_annotations {
  use super::*;

  const POINT: &str = "struct Point {\n  x: number,\n  y: number,\n}\n";

  fn errors(code: &str) -> Vec<String> {
    tycheck(code)
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  fn assert_error(code: &str, expected: &str) {
    let errs = errors(code);
    assert!(
      errs.iter().any(|e| e.contains(expected)),
      "expected an error containing {:?}, got {:?}",
      expected,
      errs
    );
  }

  fn assert_ok(code: &str) {
    let errs = errors(code);
    assert!(errs.is_empty(), "unexpected errors: {:?}", errs);
  }

  #[test]
  fn a_tuple_parameter_has_its_positions() {
    assert_ok("f sum(p: (f64, f64)): f64 = p.0 + p.1\nlet s = sum((1.0, 2.0))");
    let tycheck = tycheck("f second(p: (i32, string)) = p.1\nlet s = second((1, \"a\"))");
    expect_type_for_definition(&tycheck, "s", Ty::String(Some("a".into())));
    assert_error("f third(p: (i32, f64)) = p.2", "has no element `2`");
  }

  #[test]
  fn annotated_functions_still_fold() {
    let tycheck = tycheck("f double(x: number): number { x * 2 }\nlet a = double(3)");
    expect_type_for_definition(&tycheck, "a", Ty::number_value(6.0));
    let tycheck = tycheck_lambda();
    expect_type_for_definition(&tycheck, "r", Ty::number_value(3.0));
  }

  fn tycheck_lambda() -> TyCheck {
    tycheck("let inc = f(x: number): number = x + 1\nlet r = inc(2)")
  }

  #[test]
  fn arguments_must_fit_parameter_types() {
    assert_error(
      "f double(x: number) { x * 2 }\nlet a = double(\"two\")",
      "doesn't fit ",
    );
    assert_error(
      &format!(
        "{}f getx(p: Point) {{ p.x }}\nlet a = getx({{ x: 1, y: 2 }})",
        POINT
      ),
      "doesn't fit ",
    );
    assert_ok(&format!(
      "{}f getx(p: Point) {{ p.x }}\nlet a = getx(Point {{ x: 1, y: 2 }})",
      POINT
    ));
  }

  #[test]
  fn return_types_are_checked() {
    assert_error(
      "f label(x: number): string { x }",
      "`label` returns the wrong type",
    );
    assert_ok("f label(x: number): string { \"n\" }");
    // What a method beside it is declared to give.
    assert_error(
      "struct D { n: i32 }\nimpl D {\n  f a(self): i32 = self.n\n  f b(self): string = self.a()\n}",
      "`b` returns the wrong type",
    );
    // An unknown body type takes the declared return type.
    let tycheck = tycheck("f id(x): number { x }");
    match tycheck.ty_db.definition_expr("id").map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => assert_eq!(*ret, Ty::number()),
      other => panic!("unexpected type: {:?}", other),
    }
  }

  #[test]
  fn shape_parameters() {
    let sum = "f sum(p: { x: number, y: number }) { p.x + p.y }\n";
    assert_ok(&format!(
      "{}{}let a = sum(Point {{ x: 1, y: 2 }})",
      POINT, sum
    ));
    assert_ok(&format!("{}let a = sum({{ x: 1, y: 2, z: 3 }})", sum));
    assert_error(
      &format!("{}let a = sum({{ x: 1 }})", sum),
      "`sum`'s `p` parameter needs `.y`",
    );
    assert_error(
      "f bad(p: { x: number }) { p.z }",
      "`{ x: number }` has no field or method `z`",
    );
  }

  #[test]
  fn methods_on_annotated_parameters() {
    assert_ok(
      "f speak(a: { sound: f(): string }) { a.sound() }\nlet s = speak({ sound: f() = \"woof\" })",
    );
    assert_error(
      "f speak(a: { sound: f(): string }) { a.other() }",
      "has no field or method `other`",
    );
    assert_error(
      "f bad(n: number) { n.x }",
      "`number` has no field or method `x`",
    );
  }
}

mod trait_signature_annotations {
  use super::*;

  const AREA: &str =
    "trait Area {\n  f area(s, scale: number): number;\n}\nstruct Sq {\n  side: number,\n}\n";

  fn errors(code: &str) -> Vec<String> {
    tycheck(code)
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  fn assert_error(code: &str, expected: &str) {
    let errs = errors(code);
    assert!(
      errs.iter().any(|e| e.contains(expected)),
      "expected an error containing {:?}, got {:?}",
      expected,
      errs
    );
  }

  #[test]
  fn impls_inherit_the_trait_types() {
    let ok = format!(
      "{}impl Area for Sq {{\n  f area(s, scale) {{ s.side * scale }}\n}}\nlet a = Sq {{ side: 2 }}.area(3)",
      AREA
    );
    assert!(errors(&ok).is_empty(), "{:?}", errors(&ok));
    // `scale` is a number through the trait, so a string argument doesn't fit...
    assert_error(
      &format!(
        "{}impl Area for Sq {{\n  f area(s, scale) {{ s.side * scale }}\n}}\nlet a = Sq {{ side: 2 }}.area(\"big\")",
        AREA
      ),
      "doesn't fit ",
    );
    // ...and the body must return a number.
    assert_error(
      &format!(
        "{}impl Area for Sq {{\n  f area(s, scale) {{ \"big\" }}\n}}",
        AREA
      ),
      "`area` returns the wrong type",
    );
  }

  #[test]
  fn impls_must_agree_with_the_trait() {
    assert_error(
      &format!(
        "{}impl Area for Sq {{\n  f area(s, scale: string) {{ 1 }}\n}}",
        AREA
      ),
      "parameter `scale` of `area` doesn't match trait `Area`",
    );
  }

  #[test]
  fn unknown_types_in_signatures() {
    assert_error(
      "trait T {\n  f m(x: Nope);\n}",
      "cannot find type `Nope` in this scope",
    );
  }
}

mod destructuring {
  use super::*;

  const POINT: &str = "struct Point {\n  x: number,\n  y: number,\n}\n";

  fn errors(code: &str) -> Vec<String> {
    tycheck(code)
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  fn assert_error(code: &str, expected: &str) {
    let errs = errors(code);
    assert!(
      errs.iter().any(|e| e.contains(expected)),
      "expected an error containing {:?}, got {:?}",
      expected,
      errs
    );
  }

  #[test]
  fn bindings_get_their_parts_types() {
    let tycheck = tycheck("let { x, y: label } = { x: 1, y: \"s\" }\nlet [a, _, c] = [1, 2, 3]");
    expect_type_for_definition(&tycheck, "x", Ty::int(1));
    expect_type_for_definition(&tycheck, "label", Ty::String(Some("s".into())));
    expect_type_for_definition(&tycheck, "a", Ty::int(1));
    expect_type_for_definition(&tycheck, "c", Ty::int(3));
    // `_` binds nothing.
    assert!(tycheck.ty_db.definition_expr("_").is_none());
  }

  #[test]
  fn nested_patterns() {
    let tycheck = tycheck("let { a: [first, { b }] } = { a: [1, { b: \"deep\" }] }");
    expect_type_for_definition(&tycheck, "first", Ty::i32_value(1));
    expect_type_for_definition(&tycheck, "b", Ty::String(Some("deep".into())));
  }

  #[test]
  fn missing_parts_are_errors() {
    assert_error(
      "let { x, z } = { x: 1, y: 2 }",
      "the destructured value has no field `z`",
    );
    assert_error(
      "let [a, b, c] = [1, 2]",
      "the pattern takes element 3, but the array has 2 elements",
    );
    assert_error("let [a] = 5", "as an array");
    assert_error(
      &format!("{}let {{ z }} = Point {{ x: 1, y: 2 }}", POINT),
      "struct `Point` has no field `z`",
    );
  }

  #[test]
  fn whole_pattern_annotations() {
    let ok = format!("{}let {{ x, y }}: Point = Point {{ x: 1, y: 2 }}", POINT);
    assert!(errors(&ok).is_empty(), "{:?}", errors(&ok));
    assert_error(
      &format!("{}let {{ x }}: Point = {{ x: 1 }}", POINT),
      "the destructured value doesn't match its declared type",
    );
  }

  #[test]
  fn destructuring_a_parameter_learns_its_fields() {
    let code = "f g(p) { let { x } = p; x }\nlet r = g({ x: 3 })";
    assert!(errors(code).is_empty(), "{:?}", errors(code));
    let tycheck = tycheck(code);
    expect_type_for_definition(&tycheck, "r", Ty::int(3));
  }

  #[test]
  fn a_pattern_as_a_parameter_learns_the_same() {
    let code = "f g({ x, y: [_, last] }, (n, _)) = x + last + n\n\
                let r = g({ x: 3, y: [1, 2] }, (4, \"a\"))";
    assert!(errors(code).is_empty(), "{:?}", errors(code));
    let tycheck = tycheck(code);
    expect_type_for_definition(&tycheck, "r", Ty::int(9));
    // It has no name to be given by, and messages say where it is.
    let missing = errors("f g({ x }, n) = x + n\nlet r = g({ y: 1 }, 2)");
    assert_eq!(missing, ["`g`'s first parameter needs `.x`"]);
  }
}

mod undefined_names {
  use super::*;

  fn errors(code: &str) -> Vec<String> {
    tycheck(code)
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  #[test]
  fn an_undefined_variable_is_reported() {
    // Used to produce no diagnostic, and crash code generation later.
    assert_eq!(
      errors("let y = x + 1"),
      vec!["cannot find `x` in this scope".to_string()]
    );
  }

  #[test]
  fn calling_an_undefined_function_is_reported_once() {
    let errs = errors("nope(1)");
    assert_eq!(errs.len(), 1, "{:?}", errs);
    assert!(
      errs[0].contains("cannot find function `nope`"),
      "{:?}",
      errs
    );
  }
}

mod function_joins {
  use super::*;

  #[test]
  fn functions_whose_return_types_are_partly_unknown_join() {
    // `x - 1` returns a number, `x * x` something not known yet (`x` isn't): choosing
    // between them is fine, and the result is a function returning a number.
    let code = "f dec(x) { x - 1 }\nf sq(x) { x * x }\nf pick(c) { if c { dec } else { sq } }";
    let tycheck = tycheck(code);
    assert!(
      !tycheck.diagnostics.has_errors(),
      "unexpected errors: {:?}",
      tycheck.diagnostics.items()
    );
    match tycheck.ty_db.definition_expr("pick").map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => assert_eq!(
        *ret,
        Ty::Function {
          params: vec![Ty::Generic],
          ret: Some(Box::new(Ty::number())),
        }
      ),
      other => panic!("unexpected type: {:?}", other),
    }
  }

  #[test]
  fn functions_of_different_kinds_make_a_union() {
    // A function returning a number and one returning a string don't join into one
    // function type: choosing between them gives a union of the two.
    let code = "f num(x) { x - 1 }\nf text(x) { \"a\" }\nf pick(c) { if c { num } else { text } }";
    let tycheck = tycheck(code);
    assert!(!tycheck.diagnostics.has_errors());
    match tycheck.ty_db.definition_expr("pick").map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => assert!(
        matches!(*ret, Ty::Union(ref ms) if ms.len() == 2),
        "expected a union of two function types, got {}",
        ret
      ),
      other => panic!("unexpected type: {:?}", other),
    }
  }
}

mod array_element_types {
  use super::*;
  use tycheck::typed_hir::{ArrayTy, NumTy};

  /// Type-check `code` with the built-in array methods (`.push`, `.length()`).
  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|e| e.is_error())
      .map(|e| e.message().to_string())
      .collect()
  }

  fn ret_of(tycheck: &TyCheck, name: &str) -> Ty {
    match tycheck.ty_db.definition_expr(name).map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => *ret,
      other => panic!("`{}` isn't a function: {:?}", name, other),
    }
  }

  #[test]
  fn an_annotated_array_checks_its_elements() {
    let ok =
      check("f total(xs: [number]) { xs.length() }\nlet a = total([1, 2])\nlet b = total([])");
    assert_eq!(errors(&ok), Vec::<String>::new());
    let bad = check("f total(xs: [number]) { xs.length() }\nlet a = total([1, \"a\"])");
    assert!(
      !errors(&bad).is_empty(),
      "a string in a [number] must be an error"
    );
  }

  #[test]
  fn elements_of_an_annotated_array_have_its_element_type() {
    let tycheck = check("f sum(xs: [number]) { for x in xs |0| |acc, i| acc + x }");
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    assert_eq!(ret_of(&tycheck, "sum"), Ty::number());
  }

  #[test]
  fn pushing_another_type_onto_a_typed_array_is_an_error() {
    let tycheck = check("f add(xs: [number]) { xs.push(\"a\") }");
    assert!(!errors(&tycheck).is_empty());
  }

  #[test]
  fn a_loop_building_an_array_gives_it_an_element_type() {
    // Over an array whose length isn't known (over a literal, the checker lists the
    // result's elements one by one instead).
    let tycheck = check("f build(xs: [number]) { for x in xs |[]| |acc, i| acc.push(x * 2) }");
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    assert_eq!(ret_of(&tycheck, "build"), Ty::array_of(Ty::number()));
  }

  #[test]
  fn setting_an_element_keeps_the_arrays_type() {
    let tycheck = check(
      "let a = [1, 2].set(0, 3)
f known(n: i32) { [1, 2, 3].set(n, 4) }
let b = known(1)
enum E { A, B }
let c = [E::A, E::B].set(0, E::B).set(1, E::A).set(0, E::A)",
    );
    assert_eq!(errors(&tycheck), Vec::<String>::new());
  }

  #[test]
  fn an_index_to_set_is_checked_as_one_to_read_is() {
    for (code, error) in [
      (
        "[1, 2].set(2, 5)",
        "index 2 is past the end of an array of 2 elements",
      ),
      ("[1, 2].set(-1, 5)", "index -1 is before the first element"),
      (
        "[].set(0, 5)",
        "index 0 is past the end of an array of 0 elements",
      ),
      ("[1, 2].set(0.5, 5)", "an index is an integer, not an `f64`"),
      (
        "[1, 2].set(\"a\", 5)",
        "cannot index an array with a `string`",
      ),
      (
        "[1, 2].set(0, \"a\")",
        "this argument doesn't fit `set`'s second parameter",
      ),
    ] {
      assert_eq!(errors(&check(code)), [error], "{}", code);
    }
  }

  #[test]
  fn a_dot_product_is_of_two_arrays_of_one_float() {
    let tycheck = check(
      "f same(a: [f32], b: [f32]) { a.dot(b) }
f written(a: [f32]) { [0.5, 1.5].dot(a) }
f any(a: [number], b: [number]) { a.dot(b) }
let known = [1.5, 2].dot([2, 3])",
    );
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    assert_eq!(ret_of(&tycheck, "same"), Ty::Number(NumTy::F32, None));
    assert_eq!(ret_of(&tycheck, "written"), Ty::Number(NumTy::F32, None));
    assert_eq!(ret_of(&tycheck, "any"), Ty::number());
    let known = tycheck.ty_db.definition_expr("known").expect("known");
    assert_eq!(known.ty().to_string(), "9");
    for (code, error) in [
      (
        "[1.5, 2.5].dot([1.5])",
        "`dot` takes arrays of the same length, not of 2 and 1",
      ),
      ("[1, 2].dot([3, 4])", "`[i32]` has no method `dot`"),
      ("[\"a\"].dot([\"b\"])", "`[string]` has no method `dot`"),
      (
        "[1.5f32].dot([2.5f64])",
        "this argument doesn't fit `dot`'s parameter",
      ),
      (
        "[1.5].dot(2)",
        "this argument doesn't fit `dot`'s parameter",
      ),
      (
        "[1.5].dot()",
        "method `dot` takes 1 argument but 0 were given",
      ),
    ] {
      assert_eq!(errors(&check(code)), [error], "{}", code);
    }
  }

  #[test]
  fn a_dot_product_is_of_what_either_array_says() {
    let tycheck = check(
      "struct Pile<T> { all: [[T]] }
f of(pile, x: [f32]) { pile.all[0].dot(x) }
f empty() { Pile { all: [] } }
f unsaid(x: [f32]) { empty().all[0].dot(x) }",
    );
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    assert_eq!(ret_of(&tycheck, "unsaid"), Ty::Number(NumTy::F32, None));
  }

  #[test]
  fn a_literal_is_what_another_argument_says_a_type_parameter_is() {
    let both = "f both<T>(a: T, b: T): [T] = [a, b]\n";
    let tycheck = check(&format!(
      "{both}f after(n: i64) {{ both(n, 3) }}
f before(n: i64) {{ both(3, n) }}
f among<T>(xs: [T], ys: [T]): [T] = ys
f arrays(xs: [f32]) {{ among(xs, [0.5, 1]) }}
f by_name(xs: [f32], ys) {{ among(xs, ys) }}
let named = by_name([1.5f32], [0.5])"
    ));
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    let of = |t| Ty::array_of(Ty::Number(t, None));
    assert_eq!(ret_of(&tycheck, "after").deconst(), of(NumTy::I64));
    assert_eq!(ret_of(&tycheck, "before").deconst(), of(NumTy::I64));
    // One it can't be is still another type.
    for (code, error) in [
      (
        "f no(n: i64) { both(n, 1.5) }",
        "`T` can't be both `i64` and `f64`",
      ),
      (
        "f no(n: i64, m: i32) { both(n, m) }",
        "`T` can't be both `i64` and `i32`",
      ),
    ] {
      assert_eq!(
        errors(&check(&format!("{both}{code}"))),
        [error],
        "{}",
        code
      );
    }
  }

  #[test]
  fn a_struct_holds_what_its_let_says() {
    let tycheck = check(
      "struct Pile<T> { all: [T] }
f empty() { Pile { all: [] } }
let made: Pile<f32> = Pile { all: [] }
let given: Pile<string> = empty()
let a = made.all
let b = given.all",
    );
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    let ty_of = |name: &str| tycheck.ty_db.definition_expr(name).expect(name).ty();
    assert_eq!(ty_of("made").written().to_string(), "Pile<f32>");
    assert_eq!(ty_of("given").written().to_string(), "Pile<string>");
  }

  #[test]
  fn a_mixed_arrays_elements_are_a_union() {
    // Not the first element's type: a value of any of the element types may be pushed.
    let tycheck =
      check("f show(n: number) { let xs = [n, \"a\"].push(\"b\").push(1); xs.length() }");
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    let mixed = ArrayTy::Elements(vec![Ty::int(1), Ty::String(None), Ty::number()].into());
    assert_eq!(
      mixed.element(),
      Ty::Union(vec![Ty::String(None), Ty::number()].into())
    );
    // An element not known yet makes the element type unknown.
    let unknown = ArrayTy::Elements(vec![Ty::Generic, Ty::String(None)].into());
    assert_eq!(unknown.element(), Ty::Generic);
  }
}

mod union_types {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|e| e.is_error())
      .map(|e| e.message().to_string())
      .collect()
  }

  fn ret_of(tycheck: &TyCheck, name: &str) -> Ty {
    match tycheck.ty_db.definition_expr(name).map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => *ret,
      other => panic!("`{}` isn't a function: {:?}", name, other),
    }
  }

  fn number_or_string() -> Ty {
    Ty::union([Ty::number(), Ty::String(None)])
  }

  #[test]
  fn branches_of_different_types_make_a_union() {
    let tycheck = check("f pick(c) { if c { 1 } else { \"a\" } }");
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    assert_eq!(
      ret_of(&tycheck, "pick"),
      Ty::Union(vec![Ty::i32(), Ty::String(None)].into())
    );
    assert_eq!(number_or_string().to_string(), "number | string");
  }

  #[test]
  fn a_union_annotation_takes_any_member() {
    let ok = check("f show(x: number | string) { x }\nlet a = show(1)\nlet b = show(\"a\")");
    assert_eq!(errors(&ok), Vec::<String>::new());
    let bad = check("f show(x: number | string) { x }\nlet a = show(true)");
    assert!(
      !errors(&bad).is_empty(),
      "a boolean isn't a number or a string"
    );
  }

  #[test]
  fn arrays_of_unions() {
    let ok = check("f count(xs: [number | string]) { xs.length() }\nlet n = count([1, \"a\"])");
    assert_eq!(errors(&ok), Vec::<String>::new());
    let bad = check("f count(xs: [number | string]) { xs.length() }\nlet n = count([true])");
    assert!(!errors(&bad).is_empty());
    // Each element has the union type.
    let element = check("f first(xs: [number | string]) { let [a] = xs; a }");
    assert_eq!(ret_of(&element, "first"), number_or_string());
  }

  #[test]
  fn operations_apply_to_every_member() {
    // `==` works on any member, giving a boolean.
    let eq = check("f same(x: number | string) { x == 1 }");
    assert_eq!(errors(&eq), Vec::<String>::new());
    assert_eq!(ret_of(&eq, "same"), Ty::Boolean(None));
    // `-` doesn't work on a string member.
    let neg = check("f neg(x: number | string) { -x }");
    assert!(!errors(&neg).is_empty());
  }

  #[test]
  fn a_union_member_type_is_assignable_to_it_and_not_the_reverse() {
    let into_union = check("f wide(x: number): number | string { x }");
    assert_eq!(errors(&into_union), Vec::<String>::new());
    let out_of_union = check("f narrow(x: number | string): number { x }");
    assert!(!errors(&out_of_union).is_empty());
  }

  #[test]
  fn unions_are_normalized() {
    assert_eq!(Ty::union([Ty::int(1), Ty::int(2)]), Ty::i32());
    assert_eq!(
      Ty::union([number_or_string(), Ty::String(None), Ty::Boolean(None)]),
      Ty::Union(vec![Ty::number(), Ty::String(None), Ty::Boolean(None)].into())
    );
  }
}

mod fold_types {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn messages(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .map(|e| e.message().to_string())
      .collect()
  }

  const PETS: &str = "struct Cat { name: string }\n\
                      struct Dog { name: string }\n\
                      f turn(c: Cat, n: number) = if n == 2 { Dog { name: \"rex\" } } else { c }\n";

  /// Nothing is known of an object's fields where a body's branches give one of them other types: that
  /// isn't what the loop starts from, also with a variant of an enum in it.
  #[test]
  fn a_field_of_other_types_is_an_error_beside_a_variant() {
    let option = "enum Maybe { Nothing, Just(number) }\n";
    for (body, wrong) in [
      ("{ same: Maybe::Just(id), v: \"a\" }", true),
      ("{ same: Maybe::Just(id), v: 2 }", false),
    ] {
      for code in [
        format!("for id in ids |{{ same: Maybe::Nothing, v: 1 }}| |s| if id == 2 {{ {body} }} else {{ s }}"),
        format!("while id > 9 |{{ same: Maybe::Nothing, v: 1 }}| |s| if id == 2 {{ {body} }} else {{ s }}"),
      ] {
        let t = tycheck(&format!("{option}f g(ids: [number], id: number) = {code}"));
        let found: Vec<String> = t.diagnostics.errors().map(|d| d.message().to_string()).collect();
        assert_eq!(found.len(), usize::from(wrong), "{} {:?}", code, found);
        if wrong {
          assert!(found[0].contains("body and starting value have different types"), "{:?}", found);
        }
      }
    }
  }

  #[test]
  fn a_fold_from_a_variant_keeps_every_type_argument_its_steps_give() {
    // Starting from `Result::Ok` of a `Cat`, a step gives `Result::Ok` of a `Cat` or
    // of a `Dog` (two variants, each knowing one type): the `match` on the accumulator
    // keeps its case for a `Dog`, with nothing unreachable.
    let tycheck = check(&format!(
      "{PETS}f wrap(r) = match r {{\n\
         Cat {{ name }} => Result::Ok(r),\n\
         Dog {{ name }} => Result::Ok(r),\n\
       }}\n\
       f go(ns: [number]) = for n in ns |wrap(Cat {{ name: \"tom\" }})| |state, i| match state {{\n\
         Result::Ok(value) => match value {{\n\
           Cat {{ name }} => wrap(turn(value, n)),\n\
           Dog {{ name }} => state,\n\
         }},\n\
         Result::Err(error) => state,\n\
       }}\n\
       let a = go([1, 2])"
    ));
    assert_eq!(messages(&tycheck), Vec::<String>::new());
  }

  #[test]
  fn a_fold_over_known_elements_still_needs_one_type() {
    // The elements are known, but the body (what runs) gives a `Dog` or a `Cat` from a
    // `Cat`: the same error as over an array of unknown elements, not a value missing
    // its `match` case for a `Dog`.
    let tycheck = check(&format!(
      "{PETS}let last = for n in [1, 2, 3] |Cat {{ name: \"tom\" }}| |pet, i| match pet {{\n\
         Cat {{ name }} => turn(pet, n),\n\
         Dog {{ name }} => pet,\n\
       }}"
    ));
    let found = messages(&tycheck);
    assert!(
      found
        .iter()
        .any(|e| e.contains("this fold's body and starting value have different types")),
      "{:?}",
      found
    );
  }

  fn written(tycheck: &TyCheck, name: &str) -> Option<String> {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().written().to_string())
  }

  #[test]
  fn a_fold_from_the_first_element_gives_an_option_of_the_elements() {
    let tycheck = check(
      "f total(xs: [number]) = for x in xs || |acc| acc + x
       let some = total([1, 2])
       let known = for x in [1, 2, 3] || |acc, i| acc + x * i",
    );
    assert_eq!(messages(&tycheck), Vec::<String>::new());
    assert_eq!(written(&tycheck, "some").as_deref(), Some("Option<number>"));
    assert_eq!(written(&tycheck, "known").as_deref(), Some("Option<i32>"));
  }

  #[test]
  fn a_fold_from_the_first_element_builds_a_value_of_the_elements_type() {
    let tycheck = check("f lengths(xs: [string]) = for x in xs || |acc| acc.length() + x.length()");
    let found = messages(&tycheck);
    assert_eq!(
      found,
      vec!["this fold's body and elements have different types".to_string()]
    );
  }

  #[test]
  fn a_fold_from_an_empty_array_can_push_arrays() {
    // The pushed array is checked as an array, not as an object of array methods, also
    // when another step keeps the accumulator as it was.
    let tycheck = check(
      "f pairs(ns: [number]) = for n in ns |[]| |acc| if n == 0 { acc } else { acc.push([n, n * 10]) }\n\
       let ps = pairs([1, 0, 2])\n\
       let nested = for n in [1, 2, 0] |[]| |acc| if n == 0 { acc } else { acc.push([n]) }",
    );
    assert_eq!(messages(&tycheck), Vec::<String>::new());
  }

  #[test]
  fn a_fold_learns_what_an_empty_array_in_its_start_holds() {
    // Not known while checking (`ns` is a parameter), and a branch gives the accumulator
    // back as it is: the array is of what the other branch pushes.
    let tycheck = check(
      "f evens(ns: [i32]) = for n in ns |(0, [])| |acc| if n % 2 == 0 { (acc.0 + n, acc.1.push(n)) } else { acc }\n\
       let found = evens([1, 2])",
    );
    assert_eq!(messages(&tycheck), Vec::<String>::new());
    let evens = tycheck
      .ty_db
      .definition_expr("evens")
      .map(|e| e.ty().written().to_string());
    assert_eq!(evens.as_deref(), Some("f([i32]): (i32, [i32])"));
  }

  #[test]
  fn a_while_learns_what_an_empty_array_in_its_state_holds() {
    // One branch pushes what it read of the array, which says nothing of the elements: the
    // other does. With neither, it isn't known.
    for (body, expected) in [
      ("if p < n { (out.push(p as u8), p + 1) } else { (out.push(out[0]), p + 1) }", "f(i32): ([u8], i32)"),
      ("if p > n { let next = out[0]\n (out.push(next), p + 1) } else { (out.push(p as u8), p + 1) }", "f(i32): ([u8], i32)"),
      ("if p < n { (out.push(p as u8), p + 1) } else { (for i in 0..2 |out| |out| out.push(out[i]), p + 1) }", "f(i32): ([u8], i32)"),
      ("(out, p + 1)", "f(i32): (array, i32)"),
    ] {
      let tycheck = check(&format!(
        "f g(n: i32) = while p < 2 * n |([], 0)| |(out, p)| {{ {body} }}\nlet found = g(3)"
      ));
      assert_eq!(messages(&tycheck), Vec::<String>::new(), "{body}");
      let g = tycheck
        .ty_db
        .definition_expr("g")
        .map(|e| e.ty().written().to_string());
      assert_eq!(g.as_deref(), Some(expected), "{body}");
    }
  }

  #[test]
  fn a_fold_learns_what_one_array_holds_from_what_another_does() {
    // `pairs` is of what's read of `open`, which isn't known either when the body is first
    // checked; and a branch may start one of them again.
    for body in [
      "if x > 0 { (open.push((x, x)), pairs) } else { (open, pairs.push((open[0].1, x))) }",
      "if x > 9 { (open, []) } else if x > 0 { (open.push((x, x)), pairs) } else { (open, pairs.push((open[0].1, x))) }",
      "if x > 0 { (open.push((x, x)), pairs) } else { (open.slice(0, 1), pairs.push((open[0].1, x))) }",
    ] {
      let tycheck = check(&format!(
        "f g(xs: [i32]) = {{ let (_, pairs) = for x in xs |([], [])| |(open, pairs)| {body}\n pairs }}\n\
         let found = g([1, 2, -1])"
      ));
      assert_eq!(messages(&tycheck), Vec::<String>::new(), "{}", body);
      let g = tycheck
        .ty_db
        .definition_expr("g")
        .map(|e| e.ty().written().to_string());
      assert_eq!(g.as_deref(), Some("f([i32]): [(i32, i32)]"), "{}", body);
    }
  }

  /// `mk` is known to give only an `E::A` or an `E::B`; `sub` may give any.
  const SOME_VARIANTS: &str = "enum E { A { n: i32 }, B { e: E }, Z }\n\
    f mk(i: i32): E = if i % 2 == 0 { E::A { n: i } } else { E::B { e: mk(i - 1) } }\n\
    f sub(x: E): E = match x { E::B { e } => e, E::A => E::Z, E::Z => x }\n\
    f run(n: i32) {\n";

  #[test]
  fn a_loop_from_some_variants_of_an_enum_may_give_the_others() {
    for body in [
      "for i in 0..n |x| |a| sub(a)",
      "while n > 9 |x| |a| sub(a)",
      "for i in 0..n |x| |a| E::Z",
      "for i in 0..n |(x, 0)| |a| (sub(a.0), a.1 + 1)",
      "while n > 9 |(x, 0)| |a| (sub(a.0), a.1 + 1)",
      "for i in 0..n |{ e: x, n: 0 }| |a| { e: sub(a.e), n: a.n + 1 }",
      "for y in [x, mk(n)] || |a| sub(a)",
      "for i in 0..n |(Option::None, 0)| |a| (Option::Some(i), a.1)",
    ] {
      let tycheck = check(&format!(
        "{SOME_VARIANTS}f go(x: E) = {body}\n go(mk(n))\n let x: E = mk(n)\n {body}\n}}\nlet r = run(5)"
      ));
      assert_eq!(messages(&tycheck), Vec::<String>::new(), "{}", body);
    }
    // An array of them, in a part of what's carried.
    let tycheck = check(&format!(
      "{SOME_VARIANTS}f go(x: E) = for i in 0..n |([x], 0)| |a| (a.0.push(sub(x)), a.1)\n go(mk(n))\n}}\nlet r = run(5)"
    ));
    assert_eq!(messages(&tycheck), Vec::<String>::new());
  }

  #[test]
  fn a_loop_from_some_variants_that_gives_only_those_stays_them() {
    // So its body needs no case for the others.
    let tycheck = check(&format!(
      "{SOME_VARIANTS}let x = if n > 0 {{ E::A {{ n: 1 }} }} else {{ E::Z }}\n\
       for i in 0..n |x| |a| match a {{ E::A => E::Z, E::Z => E::A {{ n: 5 }} }}\n}}"
    ));
    assert_eq!(messages(&tycheck), Vec::<String>::new());
  }

  #[test]
  fn a_loops_body_needs_a_case_for_each_variant_it_may_be_given() {
    // The second time round, `a.o` is an `Option::Some`.
    for body in [
      "for i in 0..n |{ o: Option::None }| |a| { o: match a.o { Option::None => Option::Some(1) } }",
      "while n > 9 |(Option::None, 1)| |a| (match a.0 { Option::None => Option::Some(1) }, 1)",
    ] {
      let tycheck = check(&format!("f run(n: i32) = {body}\nlet r = run(5)"));
      let found = messages(&tycheck);
      assert!(
        found.iter().any(|e| e.contains("`match` doesn't cover `Option::Some")),
        "{}: {:?}",
        body,
        found
      );
    }
  }

  #[test]
  fn a_loop_from_some_variants_still_needs_one_type() {
    for body in [
      "for i in 0..n |x| |a| 5",
      "while n > 9 |x| |a| \"a\"",
      "for i in 0..n |x| |a| Option::Some(a)",
      "for i in 0..n |(x, 0)| |a| (sub(a.0), \"a\")",
      "for i in 0..n |(x, 0)| |a| (5, a.1)",
      "for i in 0..n |([x], 0)| |a| ([\"a\"], 0)",
    ] {
      let tycheck = check(&format!(
        "{SOME_VARIANTS}f go(x: E) = {body}\n go(mk(n))\n}}\nlet r = run(5)"
      ));
      let found = messages(&tycheck);
      assert!(
        found
          .iter()
          .any(|e| e.contains("body and starting value have different types")),
        "{}: {:?}",
        body,
        found
      );
    }
  }

  #[test]
  fn a_loops_objects_keep_their_fields_and_their_types() {
    // The body is checked with the field as it starts: a `1`, not the string of the second
    // time round. And with no rounds, a field only the body gives isn't there.
    for loops in [
      "|{ n: 1 }| |a| { n: \"s\" }",
      "|{ n: 1 }| |a| { n: 2, m: 3 }",
      "|{ n: 1, m: 2 }| |a| { n: 2 }",
      "|(1, { n: 1 })| |a| (1, { n: \"s\" })",
      "|{ a: { n: 1 } }| |a| { a: { n: \"s\" } }",
    ] {
      for head in ["for i in 0..n", "while n > 9"] {
        let tycheck = check(&format!("f run(n: i32) = {head} {loops}\nlet r = run(5)"));
        let found = messages(&tycheck);
        assert!(
          found
            .iter()
            .any(|e| e.contains("body and starting value have different types")),
          "{} {}: {:?}",
          head,
          loops,
          found
        );
      }
    }
  }

  #[test]
  fn a_loop_may_give_any_of_what_its_start_is_declared() {
    for loops in [
      "|x| |a| \"s\"",
      "|(x, 0)| |a| (\"s\", 0)",
      "|{ x: x }| |a| { x: \"s\" }",
      "|{ xs: [x] }| |a| { xs: a.xs.push(\"s\") }",
      "|{ xs: xs }| |a| { xs: a.xs.push(\"s\") }",
      "|o| |a| { n: \"s\" }",
    ] {
      for head in ["for i in 0..n", "while n > 9"] {
        let tycheck = check(&format!(
          "f run(x: i32 | string, xs: [i32 | string], o: object, n: i32) = {head} {loops}\n\
           let r = run(1, [1], {{ n: 1 }}, 5)"
        ));
        assert_eq!(
          messages(&tycheck),
          Vec::<String>::new(),
          "{} {}",
          head,
          loops
        );
      }
    }
    // But nothing else.
    let tycheck =
      check("f run(x: i32 | string, n: i32) = for i in 0..n |x| |a| true\nlet r = run(1, 5)");
    assert_eq!(messages(&tycheck).len(), 1);
  }

  #[test]
  fn a_parameter_known_by_its_use_is_what_its_given_to_takes() {
    let of = |rest: &str| {
      let tycheck = check(&format!(
        "struct S {{ n: i32, name: string }}\n\
         f other(s: S, b: boolean): S = if b {{ s }} else {{ S {{ n: 1, name: \"\" }} }}\n\
         f name(s: S, b: boolean): string = other(s, b).name\n\
         f apply<T>(x: T, by: f(T): T): T = by(x)\n\
         f keeps<T>(x: T, by: f(T): boolean): boolean = by(x)\n\
         f big(s) = s.n > 1\n\
         let s = S {{ n: 1, name: \"s\" }}\n\
         {rest}"
      ));
      messages(&tycheck)
    };
    for fine in [
      "let h = f(s, b: boolean) = { let n = s.n; name(s, b) }\nlet r = h(s, true)",
      "let h = f(s, b: boolean) = { let n = s.n; other(s, b).name }",
      "let r = apply(s, f(s) = { let n = s.n; other(s, n > 1) })",
      "let r = apply(s, f(s) = if s.n > 1 { S { n: 1, name: \"\" } } else { s })",
      "let r = apply(s, f(s) = { let n = s.n; s })",
      "let r = keeps(s, big)",
      "let r = keeps(s, f(s) = s.n > 1)",
    ] {
      assert_eq!(of(fine), Vec::<String>::new(), "{}", fine);
    }
    // What it's given is still checked, by each of its uses.
    for refused in [
      "struct Other { n: i32 }\nlet h = f(s, b: boolean) = { let n = s.n; name(s, b) }\nlet r = h(Other { n: 1 }, true)",
      "let r = keeps(s, f(s) = s.nowhere > 1)",
      "let r = keeps(1, big)",
      "let r = apply(s, f(s) = if s.n > 1 { 5 } else { 6 })",
    ] {
      assert_eq!(of(refused).len(), 1, "{}: {:?}", refused, of(refused));
    }
  }

  #[test]
  fn variants_of_one_enum_are_one_type_parameter() {
    let of = |rest: &str| {
      let tycheck = check(&format!(
        "enum E {{ A {{ n: i32 }}, Z }}\nenum G {{ Z }}\n\
         f other(e: E): E = match e {{ E::A => E::Z, E::Z => E::A {{ n: 1 }} }}\n\
         f same<T>(a: T, b: T): [T] = [a].push(b)\n\
         f times<T>(x: T, step: f(T): T): T = for i in 0..3 |x| |x| step(x)\n\
         f grown<T>(x: T, step: f(T): T): [T] = for i in 0..3 |[x]| |xs| xs.push(step(xs[i]))\n\
         {rest}"
      ));
      messages(&tycheck)
    };
    for fine in [
      "let r = same(E::Z, E::A { n: 1 })",
      "let r = same(Option::None, Option::Some(1))",
      "let r = times(E::Z, other)",
      "let r = grown(E::Z, other)",
      "let r: E = times(E::A { n: 2 }, other)",
    ] {
      assert_eq!(of(fine), Vec::<String>::new(), "{fine}");
    }
    // Other enums aren't, or one of something else.
    for refused in [
      "let r = same(E::Z, G::Z)",
      "let r = same(E::Z, 1)",
      "let r = same(Option::Some(1), Option::Some(\"s\"))",
      "let r = times(G::Z, other)",
    ] {
      let said = of(refused);
      assert!(
        said.len() == 1 && said[0].contains("`T` can't be both"),
        "{}: {:?}",
        refused,
        said
      );
    }
    // A `T` of one enum isn't more than that.
    assert_eq!(of("let r: G = times(E::Z, other)").len(), 1);
  }

  #[test]
  fn a_fold_from_a_parameter_with_no_type_goes_by_the_call() {
    let fold = "f run(x, n: i32) = for i in 0..n |x| |a| a + 1\n\
                f five(x, n: i32) = for i in 0..n |x| |a| 5\n";
    let tycheck = check(&format!(
      "{fold}let a = run(1, 5)\nlet b = run(\"s\", 5)\nlet c = five(1, 5)"
    ));
    assert_eq!(messages(&tycheck), Vec::<String>::new());
    let tycheck = check(&format!("{fold}let c = five(\"s\", 5)"));
    assert_eq!(
      messages(&tycheck),
      vec!["this fold's body and starting value have different types".to_string()]
    );
  }

  #[test]
  fn an_array_made_from_a_let_holds_what_its_declared() {
    let start = "f go(n: i32) {\n let x: i32 | string = n\n";
    for made in ["[x]", "([x], 0).0", "{ a: [x] }.a"] {
      let tycheck = check(&format!("{start} {made}.push(\"s\")\n}}\nlet r = go(5)"));
      assert_eq!(messages(&tycheck), Vec::<String>::new(), "{}", made);
      let tycheck = check(&format!("{start} {made}.push(true)\n}}\nlet r = go(5)"));
      assert!(!messages(&tycheck).is_empty(), "{}", made);
    }
  }

  #[test]
  fn a_mistake_in_a_fold_body_is_reported_once() {
    // The body's own error, not a second one saying the fold's types differ.
    let tycheck = check("f go(xs: [number]) = for x in xs |0| |acc| acc + missing");
    assert_eq!(
      messages(&tycheck),
      vec!["cannot find `missing` in this scope".to_string()]
    );
  }
}

mod trait_types {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|e| e.is_error())
      .map(|e| e.message().to_string())
      .collect()
  }

  const AREA: &str = "trait Area { f area(shape): number; }\n\
                      struct Sq { side: number }\n\
                      impl Area for Sq { f area(s) { s.side * s.side } }\n\
                      impl Area for number { f area(n) { n * n } }\n";

  #[test]
  fn a_trait_type_takes_values_whose_type_implements_it() {
    let ok = check(&format!(
      "{AREA}f describe(shape: Area) {{ shape.area() }}\nlet a = describe(Sq {{ side: 2 }})\nlet b = describe(3)"
    ));
    assert_eq!(errors(&ok), Vec::<String>::new());
    let bad = check(&format!(
      "{AREA}f describe(shape: Area) {{ shape.area() }}\nlet a = describe(\"x\")"
    ));
    assert!(
      errors(&bad)
        .iter()
        .any(|e| e.contains("doesn't implement `Area`")),
      "{:?}",
      errors(&bad)
    );
  }

  #[test]
  fn a_trait_inside_a_function_type_is_checked_against_the_impls() {
    // `h`'s error must implement `Sized`: a `Sq` does, a string doesn't.
    let run = "trait Sized { f size(s): number; }\n\
               struct Sq { side: number }\n\
               impl Sized for Sq { f size(s) { s.side } }\n\
               f run(h: f(number): Result<number, Sized>) = match h(2) {\n\
               Result::Ok(value) => value,\n\
               Result::Err(error) => error.size(),\n\
               }\n";
    let ok = check(&format!(
      "{run}f risky(n: number) = if n > 1 {{ Result::Err(Sq {{ side: 3 }}) }} else {{ Result::Ok(n) }}\nlet a = run(risky)"
    ));
    assert_eq!(errors(&ok), Vec::<String>::new());
    let bad = check(&format!(
      "{run}f risky(n: number) = if n > 1 {{ Result::Err(\"big\") }} else {{ Result::Ok(n) }}\nlet a = run(risky)"
    ));
    let found = errors(&bad);
    assert!(
      found
        .iter()
        .any(|e| e.contains("`risky` doesn't fit `run`'s `h` parameter")),
      "{:?}",
      found
    );
  }

  #[test]
  fn a_trait_inside_a_type_argument_or_task_is_checked() {
    // A task of a `Result` whose error is a string, where a task of one with `Error`
    // is wanted.
    let tycheck = check(
      "use file::{ read }\n\
       f run(h: f(string): Task<Result<string, Error>>) = h(\"x\")\n\
       f risky(p: string) = { let t = read(p).await; Result::Err(\"no\") }\n\
       let a = run(risky)",
    );
    let found = errors(&tycheck);
    assert!(
      found
        .iter()
        .any(|e| e.contains("doesn't fit `run`'s `h` parameter")),
      "{:?}",
      found
    );
  }

  #[test]
  fn a_value_known_only_as_a_trait_has_its_methods() {
    // `error` is only known as an `Error`, from `h`'s type: it has `message()`, and
    // nothing else.
    let ok = check(
      "f run(h: f(number): Result<number, Error>) = match h(2) {\n\
         Result::Ok(value) => \"ok\",\n\
         Result::Err(error) => error.message(),\n\
       }",
    );
    assert_eq!(errors(&ok), Vec::<String>::new());
    let bad = check(
      "f run(h: f(number): Result<number, Error>) = match h(2) {\n\
         Result::Ok(value) => \"ok\",\n\
         Result::Err(error) => error.shout(),\n\
       }",
    );
    let found = errors(&bad);
    assert!(
      found
        .iter()
        .any(|e| e.contains("`Error` has no field `shout`")),
      "{:?}",
      found
    );
  }

  #[test]
  fn a_number_fits_number_when_number_implements_a_trait() {
    // `h(2)` checks `2` against `number`, not against `number`'s trait methods.
    let ok = check(&format!(
      "{AREA}f run(h: f(number): number) = h(2)\nf twice(n: number) = n * 2\nlet a = run(twice)"
    ));
    assert_eq!(errors(&ok), Vec::<String>::new());
    let bad = check(&format!(
      "{AREA}f run(h: f(number): number) = h(\"x\")\nf twice(n: number) = n * 2\nlet a = run(twice)"
    ));
    let found = errors(&bad);
    assert!(
      found
        .iter()
        .any(|e| e.contains("doesn't fit `h`'s parameter")),
      "{:?}",
      found
    );
  }

  #[test]
  fn a_trait_type_comes_before_its_trait_in_the_file() {
    let ok = check(
      "f describe(shape: Area) { shape.area() }\n\
       trait Area { f area(shape); }\n\
       impl Area for number { f area(n) { n * n } }\n\
       let a = describe(3)",
    );
    assert_eq!(errors(&ok), Vec::<String>::new());
  }

  #[test]
  fn only_the_traits_methods_can_be_called() {
    let tycheck = check(&format!(
      "{AREA}f describe(shape: Area) {{ shape.perimeter() }}"
    ));
    assert!(
      errors(&tycheck)
        .iter()
        .any(|e| e.contains("has no field or method `perimeter`")),
      "{:?}",
      errors(&tycheck)
    );
  }

  #[test]
  fn a_trait_methods_return_type_comes_from_its_signature() {
    let tycheck = check(&format!("{AREA}f describe(shape: Area) {{ shape.area() }}"));
    match tycheck.ty_db.definition_expr("describe").map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => assert_eq!(*ret, Ty::number()),
      other => panic!("unexpected type: {:?}", other),
    }
  }

  #[test]
  fn a_union_of_implementors_fits_the_trait() {
    let tycheck = check(&format!(
      "{AREA}f describe(shape: Area) {{ shape.area() }}\nf pick(c: boolean) {{ describe(if c {{ Sq {{ side: 1 }} }} else {{ 2 }}) }}"
    ));
    assert_eq!(errors(&tycheck), Vec::<String>::new());
  }
}

mod narrowing {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|e| e.is_error())
      .map(|e| e.message().to_string())
      .collect()
  }

  fn ret_of(tycheck: &TyCheck, name: &str) -> Ty {
    match tycheck.ty_db.definition_expr(name).map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => *ret,
      other => panic!("`{}` isn't a function: {:?}", name, other),
    }
  }

  #[test]
  fn each_branch_sees_its_part_of_the_union() {
    // Without narrowing, `-x` on a `number | string` is an error; inside the number
    // branch it's fine, and the else branch has the string.
    let tycheck = check("f f1(x: number | string) { if x is number { -x } else { x + \"!\" } }");
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    assert_eq!(
      ret_of(&tycheck, "f1"),
      Ty::union([Ty::number(), Ty::String(None)])
    );
    let wrong = check("f f2(x: number | string) { if x is number { x } else { -x } }");
    assert!(!errors(&wrong).is_empty(), "the else branch holds a string");
  }

  #[test]
  fn an_unknown_type_becomes_the_tested_type() {
    let tycheck = check("f f3(x) { if x is string { x } else { \"other\" } }");
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    assert_eq!(ret_of(&tycheck, "f3"), Ty::String(None));
  }

  #[test]
  fn tests_known_from_the_type_are_decided() {
    let tycheck = check("let a = 1 is number\nlet b = \"s\" is number\nlet c = [1] is array");
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    let ty = |name: &str| tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    assert_eq!(ty("a"), Some(Ty::Boolean(Some(true))));
    assert_eq!(ty("b"), Some(Ty::Boolean(Some(false))));
    assert_eq!(ty("c"), Some(Ty::Boolean(Some(true))));
  }

  #[test]
  fn structs_and_traits_can_be_tested() {
    let tycheck = check(
      "struct P { x: number }\n\
       trait T { f t(v); }\n\
       impl T for P { f t(p) { 1 } }\n\
       f g(v: P | string) { if v is P { v.x } else { 0 } }\n\
       f h(v) { if v is T { v.t() } else { 0 } }",
    );
    assert_eq!(errors(&tycheck), Vec::<String>::new());
  }

  #[test]
  fn tests_combine_through_and_or_not() {
    // `&&`'s right side sees the left's narrowing; `||`'s else branch sees both fail.
    let tycheck = check(
      "f a(x: number | string) { x is number && -x < 0 }\n\
       f o(x: number | string | boolean) { if x is number || x is boolean { 1 } else { x + \"!\" } }\n\
       f n(x: number | string) { if !(x is string) { -x } else { x + \"!\" } }",
    );
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    assert_eq!(
      ret_of(&tycheck, "o"),
      Ty::union([Ty::i32(), Ty::String(None)])
    );
    // `&&`'s else branch can't say which side failed.
    let wrong = check("f w(x: number | string) { if x is number && x > 1 { 0 } else { -x } }");
    assert!(!errors(&wrong).is_empty());
  }

  #[test]
  fn an_annotated_parameter_keeps_its_type_for_unknown_arguments() {
    // `n` is unknown, but `v` is still `number | string` inside `neg`.
    let tycheck = check(
      "f neg(v: number | string) { if v is string { v } else { -v } }\n\
       f r(n) { neg(n) }",
    );
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    assert_eq!(
      ret_of(&tycheck, "r"),
      Ty::union([Ty::String(None), Ty::number()])
    );
  }

  #[test]
  fn some_types_cant_be_tested() {
    let tycheck = check("f f4(x) { x is [number] }");
    assert!(
      errors(&tycheck)
        .iter()
        .any(|e| e.contains("can't be tested")),
      "{:?}",
      errors(&tycheck)
    );
  }
}

mod matching {
  use super::*;
  use tycheck::typed_hir::NumTy;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn messages(tycheck: &TyCheck, errors: bool) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|e| e.is_error() == errors)
      .map(|e| e.message().to_string())
      .collect()
  }

  fn ret_of(tycheck: &TyCheck, name: &str) -> Ty {
    match tycheck.ty_db.definition_expr(name).map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => *ret,
      other => panic!("`{}` isn't a function: {:?}", name, other),
    }
  }

  #[test]
  fn each_case_sees_its_type_and_the_result_is_their_union() {
    let tycheck =
      check("f m(v: number | string) { match v { number => -v, string s => s + \"!\" } }");
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
    assert_eq!(
      ret_of(&tycheck, "m"),
      Ty::union([Ty::number(), Ty::String(None)])
    );
  }

  #[test]
  fn number_types_kept_alike_cant_be_told_apart() {
    let cant = |code: &str| messages(&check(code), true);
    let told = "`is i64` can't tell an `i64` from a `u64`".to_string();
    assert_eq!(
      cant("f m(v: i64 | u64) = match v { i64 => 1, u64 => 2 }"),
      vec![told]
    );
    // Not which of them it is, but that it's one.
    for fine in [
      "f m(v: i64 | u64 | string) = match v { i64 | u64 => 1, string => 2 }",
      "f m(v: i64 | u64 | string) = if v is i64 | u64 { 1 } else { 2 }",
      "f m(v: i64 | i32) = match v { i64 => 1, i32 => 2 }",
    ] {
      assert_eq!(cant(fine), Vec::<String>::new(), "{fine}");
    }
  }

  #[test]
  fn one_of_several_number_types_can_be_converted() {
    let tycheck = check("f m(v: i64 | u64 | u8) = v as f64");
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
    assert_eq!(ret_of(&tycheck, "m"), Ty::num(NumTy::F64));
    assert_eq!(
      messages(&check("f m(v: i64 | string) = v as f64"), true),
      vec!["cannot convert an `i64 | string` to `f64`".to_string()]
    );
  }

  #[test]
  fn a_member_no_case_covers_is_an_error() {
    let tycheck =
      check("f m(v: number | string | boolean) { match v { number => 1, string => 2 } }");
    assert_eq!(
      messages(&tycheck, true),
      vec!["`match` doesn't cover `boolean`".to_string()]
    );
    let covered = check("f m(v: number | string | boolean) { match v { number => 1, _ => 2 } }");
    assert_eq!(messages(&covered, true), Vec::<String>::new());
  }

  #[test]
  fn cases_that_cant_match_are_warnings() {
    let tycheck = check(
      "f m(v: number | string) { match v { number => 1, boolean => 2, string => 3, _ => 4 } }",
    );
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
    let warnings = messages(&tycheck, false);
    assert!(
      warnings.iter().any(|w| w.contains("never matches")),
      "{:?}",
      warnings
    );
    assert!(
      warnings.iter().any(|w| w.contains("unreachable")),
      "{:?}",
      warnings
    );
  }

  #[test]
  fn a_let_of_a_pattern_binding_keeps_its_name_where_the_binding_is_shadowed() {
    // `let a = value` is just a variable; the inner pattern binds `value` again. `a` in
    // `a + value` must still be `a`, not the outer `value` written under a name that now
    // means the inner one.
    let tycheck = check(
      "enum Maybe { Some { value: number }, None }\n\
       f pick(x, y) = match x {\n\
         Maybe::Some { value } => {\n\
           let a = value\n\
           match y {\n\
             Maybe::Some { value } => a + value,\n\
             Maybe::None => a,\n\
           }\n\
         },\n\
         Maybe::None => 0,\n\
       }",
    );
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
    use tycheck::typed_hir::TypedExpr;
    let Some(TypedExpr::FunctionDef(def)) = tycheck.ty_db.definition_expr("pick") else {
      panic!("`pick` isn't a function");
    };
    let name = |idx| match tycheck.ty_db.expr(idx) {
      TypedExpr::VariableRef { var, .. } => var.clone(),
      e => format!("{:?}", e),
    };
    let mut sums = Vec::new();
    let mut todo = vec![def.body];
    while let Some(idx) = todo.pop() {
      let e = tycheck.ty_db.expr(&idx);
      if let TypedExpr::Binary { lhs, rhs, .. } = e {
        sums.push((name(lhs), name(rhs)));
      }
      todo.extend(e.children());
    }
    assert_eq!(sums, vec![("a".to_string(), "value".to_string())]);
  }

  #[test]
  fn an_unknown_subject_falls_back_at_runtime() {
    // No case for strings, but `v`'s type isn't known: not an error, checked at runtime.
    let tycheck = check("f m(v) { match v { number => 1 } }");
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
    use tycheck::typed_hir::TypedExpr;
    let Some(TypedExpr::FunctionDef(def)) = tycheck.ty_db.definition_expr("m") else {
      panic!("`m` isn't a function");
    };
    // The body is a block whose one statement is the `match`.
    let TypedExpr::Block { stmts, .. } = tycheck.ty_db.expr(&def.body) else {
      panic!("the body isn't a block");
    };
    let Some(tycheck::typed_hir::TypedStmt::Expr(m)) = stmts.last() else {
      panic!("the body doesn't end in an expression");
    };
    assert!(matches!(
      tycheck.ty_db.expr(m),
      TypedExpr::Match { fallback: true, .. }
    ));
  }

  #[test]
  fn a_conditional_with_an_unknown_branch_is_unknown() {
    // `n` may be anything, so `pick(n)` isn't known to be a string: both cases stay.
    let tycheck = check(
      "f pick(n) { if n > 1 { n } else { \"few\" } }\n\
       f m(n) { match pick(n) { number c => c * 10, string w => w } }",
    );
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
    assert_eq!(messages(&tycheck, false), Vec::<String>::new());
  }
}

mod operand_rules {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    // With `print` and the other built-ins, as the compiler gives a JavaScript program.
    use duckstruct_std::{external_signatures_for_backend, globals_for_backend, Backend};
    tycheck.infer_with_modules(
      None,
      Some(&globals_for_backend(Backend::Js)),
      Some(&external_signatures_for_backend(Backend::Js)),
      Some(duckstruct_std::PRIMITIVE_METHODS),
    );
    tycheck
  }

  fn messages(tycheck: &TyCheck, errors: bool) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error() == errors)
      .map(|d| d.message().to_string())
      .collect()
  }

  #[test]
  fn a_string_and_a_number_join_into_a_string() {
    let tycheck = check("let a = \"n: \" + 3\nlet b = 0.5 + \"x\"");
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
    let ty = |name: &str| tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    assert_eq!(ty("a"), Some(Ty::String(Some("n: 3".into()))));
    // How a fraction is written is left to the program.
    assert_eq!(ty("b"), Some(Ty::String(None)));
  }

  #[test]
  fn operators_reject_operands_they_dont_take() {
    for code in [
      "let a = 1 - \"a\"",
      "let a = 1 + true",
      "let a = \"a\" * 2",
      "let a = true < false",
      "let a = [1] - [2]",
    ] {
      assert!(
        !messages(&check(code), true).is_empty(),
        "{} should be an error",
        code
      );
    }
  }

  #[test]
  fn an_unknown_operand_passes_when_some_pairing_works() {
    let tycheck = check(
      "f b(y) { y * 2 }\n\
       f c(z) { z + \"!\" }",
    );
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
  }

  #[test]
  fn a_union_operand_passes_when_every_member_works() {
    let tycheck = check(
      "f a(x: number | string) { x + 1 }\n\
       f b(x: number | string, y: number | string) { x + y }\n\
       f c(x: number | string) { if x is number { x / 2 } else { 0 } }",
    );
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
    // A number and a number, or a string joined with one.
    match tycheck.ty_db.definition_expr("a").map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => {
        assert_eq!(ret.written().to_string(), "number | string")
      }
      other => panic!("unexpected type: {:?}", other),
    }
  }

  #[test]
  fn a_union_operand_one_member_doesnt_fit_is_an_error() {
    // The value may be the boolean, or the string, when the program runs.
    let tycheck = check(
      "f a(x: number | boolean) { x + 1 }\n\
       f b(x: number | string) { x / 2 }\n\
       f c(x: number | string) { x < 2 }",
    );
    assert_eq!(
      messages(&tycheck, true),
      vec![
        "cannot add a `number` to a `number | boolean`".to_string(),
        "cannot divide a `number | string` by a `number`".to_string(),
        "cannot compare a `number | string` with a `number`".to_string(),
      ]
    );
  }

  #[test]
  fn equality_of_different_types_is_a_warning() {
    let tycheck = check("let a = 1 == \"a\"\nf b(v: number | string) { v == \"x\" }");
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
    // Only the first: `v` might be a string.
    assert_eq!(
      messages(&tycheck, false),
      vec!["this comparison is always false".to_string()]
    );
  }

  #[test]
  fn a_parameters_fields_are_still_learned() {
    // Reading `o.b` after `o.a` teaches `o` another field; only object literals are
    // complete.
    let tycheck = check("f g(o) { o.a + o.b }\nlet p = { x: 1 }\nlet q = p.x");
    assert_eq!(messages(&tycheck, true), Vec::<String>::new());
  }

  #[test]
  fn values_that_arent_there_cant_be_used() {
    for code in [
      "let x = print(1)",
      "let xs = [print(1)]",
      "let o = { v: print(1) }",
      "f g(a) { a }\nlet y = g(print(1))",
      // A loop whose body gives nothing gives nothing, not an array of nothing.
      "let a = for x in [1, 2] print(x)",
      "f each(xs: [number]) = for x in xs print(x)\nlet b = each([1])",
    ] {
      let errs = messages(&check(code), true);
      assert!(
        errs.iter().any(|e| e == "this expression has no value"),
        "{}: {:?}",
        code,
        errs
      );
    }
    // A function may end in one: nothing uses its value.
    assert_eq!(
      messages(&check("f log(x) { print(x) }"), true),
      Vec::<String>::new()
    );
  }
}

mod required_fields {
  use super::*;

  fn errors(code: &str) -> Vec<String> {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message().to_string())
      .collect()
  }

  #[test]
  fn every_field_the_function_reads_is_required() {
    // `c.y` is only divided, so its type is never learned; it's still required.
    assert_eq!(
      errors("f slope(c) { c.x / c.y }\nlet s = slope({ x: 10 })"),
      vec!["`slope`'s `c` parameter needs `.y`".to_string()]
    );
    // Read on one branch only: still required.
    assert_eq!(
      errors("f pick(o, first) { if first { o.a } else { o.b } }\nlet p = pick({ a: 1 }, true)"),
      vec!["`pick`'s `o` parameter needs `.b`".to_string()]
    );
    // With every field there, nothing to report.
    assert_eq!(
      errors("f slope(c) { c.x / c.y }\nlet s = slope({ x: 10, y: 2, label: \"steep\" })"),
      Vec::<String>::new()
    );
  }
}

mod later_functions {
  use super::*;

  fn errors(code: &str) -> Vec<String> {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message().to_string())
      .collect()
  }

  /// What's wrong with a call of one is said without anything calling the function it's in.
  #[test]
  fn a_call_of_one_is_checked() {
    let way = "struct Way { quiet: boolean }\n";
    for later in [
      "f go(n: i32, way: Way): i32 = n",
      "let go = f(n: i32, way: Way): i32 = n",
    ] {
      for (call, error) in [
        (
          "go(n, { quiet: true })",
          "this argument doesn't fit `go`'s `way` parameter",
        ),
        (
          "go(\"a\", Way { quiet: true })",
          "this argument doesn't fit `go`'s `n` parameter",
        ),
        ("go(n)", "takes 2 arguments but 1 was given"),
      ] {
        let found = errors(&format!(
          "{way}f run(n: i32): i32 {{ {call} + 1 }}\n{later}"
        ));
        assert!(
          found.len() == 1 && found[0].contains(error),
          "{}: {}",
          later,
          call
        );
        // Each of several like it, and in a block.
        let two = format!(
          "{way}f run(n: i32) {{\n f a(n: i32) = {call}\n f b(n: i32) = {call}\n {later}\n}}"
        );
        let found = errors(&two);
        assert!(
          found.len() == 2 && found.iter().all(|e| e.contains(error)),
          "{}: {}",
          later,
          call
        );
      }
      let right = format!("{way}f run(n: i32): i32 = go(n, Way {{ quiet: true }})\n{later}");
      assert_eq!(errors(&right), Vec::<String>::new());
    }
  }

  /// The definition's own mistakes are said once, where they are.
  #[test]
  fn what_is_wrong_in_one_is_not_the_calls() {
    let found = errors("f run(n: i32) = go(n)\nf go(n: i32): string = n");
    assert_eq!(found, ["`go` returns the wrong type"]);
    // With a mistake for this call, and not for any.
    let found = errors("f run(n: i32) = go(\"a\")\nf go(n) = n - 1");
    assert_eq!(found.len(), 1, "{:?}", found);
    // What it does is known where it's reached: it uses what's defined between it and the call.
    let found = errors("f top(n: i32): i32 = n\nf run(n: i32) = go(n)\nf top(n: i32, m: i32): i32 = n + m\nf go(n: i32) = top(n, 1)");
    assert_eq!(found, Vec::<String>::new());
  }

  #[test]
  fn bodies_can_call_functions_defined_later_in_either_form() {
    assert_eq!(
      errors("f a() { b() }\nf b() { 1 }\nlet x = a()"),
      Vec::<String>::new()
    );
    assert_eq!(
      errors("f a() { b() }\nlet b = f() = 2\nlet x = a()"),
      Vec::<String>::new()
    );
    assert_eq!(
      errors(
        "f even(n) { if n == 0 { true } else { odd(n - 1) } }\n\
         f odd(n) { if n == 0 { false } else { even(n - 1) } }\n\
         let e = even(4)"
      ),
      Vec::<String>::new()
    );
    // Inside a block too.
    assert_eq!(
      errors("f outer() {\n  f a() { b() };\n  f b() { 1 };\n  a()\n}\nlet o = outer()"),
      Vec::<String>::new()
    );
  }

  #[test]
  fn code_that_runs_before_a_definition_cant_use_it() {
    assert_eq!(
      errors("let x = a()\nf a() { 1 }"),
      vec!["`a` is used before its definition".to_string()]
    );
    assert_eq!(
      errors("let g = b\nlet b = f() = 1"),
      vec!["`b` is used before its definition".to_string()]
    );
    // A struct can be used, but not a default of its, which may use what's defined before it.
    assert_eq!(
      errors(
        "let a = P { x: 1 }\nf g(p: P): P = P { x: p.x }\nlet b = g(a)\nstruct P { x: number }"
      ),
      Vec::<String>::new()
    );
    assert_eq!(
      errors("let a = P {}\nstruct P { x: number = 1 }"),
      vec!["`P`'s default for `x` is used before its definition".to_string()]
    );
    // What's wrong with a struct is reported once.
    assert_eq!(errors("f g() = P { x: 1 }\nstruct P { x: Nope }").len(), 1);
    // A `let` that isn't a function stays in order, even from a function body.
    assert_eq!(
      errors("f a() { n }\nlet n = 1"),
      vec!["cannot find `n` in this scope".to_string()]
    );
  }
}

mod match_patterns {
  use super::*;

  fn check(code: &str) -> (Vec<String>, Vec<String>) {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    let of = |errors: bool| {
      tycheck
        .diagnostics
        .items()
        .iter()
        .filter(|d| d.is_error() == errors)
        .map(|d| d.message().to_string())
        .collect::<Vec<_>>()
    };
    (of(true), of(false))
  }

  #[test]
  fn an_array_pattern_doesnt_cover_shorter_arrays() {
    let (errors, _) = check("f g(xs: [number]) { match xs { [a] => a } }");
    assert_eq!(errors, vec!["`match` doesn't cover `[number]`".to_string()]);
    let (errors, _) = check("f g(xs: [number]) { match xs { [a] => a, array => 0 } }");
    assert_eq!(errors, Vec::<String>::new());
  }

  #[test]
  fn the_empty_array_and_one_or_more_cover_every_array() {
    // `[]` and a pattern needing one element, in either order, cover every array.
    for code in [
      "f g(xs: [number]) = match xs { [] => 0, [first, ...rest] => first }",
      "f g(xs: [number]) = match xs { [first, ...] => first, [] => 0 }",
      "f g(xs: [number]) = match xs { [] => 0, [a] => a }",
      "f g(v: [number] | string) = match v { [] => 0, [a, ...] => a, string s => 1 }",
    ] {
      let (errors, warnings) = check(code);
      assert_eq!(errors, Vec::<String>::new(), "{}", code);
      assert_eq!(warnings, Vec::<String>::new(), "{}", code);
    }
    // Not when either may not match: a guard, a value in the pattern, or two elements.
    for code in [
      "f g(xs: [number]) = match xs { [] where xs.length() == 0 => 0, [a, ...] => a }",
      "f g(xs: [number]) = match xs { [] => 0, [1, ...] => 1 }",
      "f g(xs: [number]) = match xs { [] => 0, [a, b, ...] => a }",
    ] {
      let (errors, _) = check(code);
      assert_eq!(
        errors,
        vec!["`match` doesn't cover `[number]`".to_string()],
        "{}",
        code
      );
    }
  }

  #[test]
  fn several_values_are_each_covered() {
    for (code, missing) in [
      ("f g(b: boolean) = match b { true | false => 1 }", None),
      (
        "f g(n: i32) = match n { 1 | 2 => 1 }",
        Some("`match` doesn't cover `i32`"),
      ),
      (
        "f g(v: boolean | string) = match v { \"a\" | true => 1, string s => 2 }",
        Some("`match` doesn't cover `false`"),
      ),
      (
        "f g(p: (boolean, boolean)) = match p { (true | false, true) => 1, (true, false) => 2 }",
        Some("`match` doesn't cover `(false, false)`"),
      ),
    ] {
      let (errors, warnings) = check(code);
      let missing: Vec<String> = missing.into_iter().map(String::from).collect();
      assert_eq!(errors, missing, "{}", code);
      assert_eq!(warnings, Vec::<String>::new(), "{}", code);
    }
  }

  #[test]
  fn a_boolean_or_something_else_can_be_matched_with_a_text() {
    let (errors, warnings) =
      check("f g(v: string | boolean) = match v { \"x\" => 1, _ => 2 }\nlet r = g(true)");
    assert_eq!(errors, Vec::<String>::new());
    assert_eq!(warnings, Vec::<String>::new());
  }

  #[test]
  fn an_array_of_known_length_decides_the_case() {
    // Two elements: `[a, b, c]` can never match; `[a, b]` always does, so nothing else
    // is needed.
    let (errors, warnings) = check("let r = match [1, 2] { [a, b, c] => a, [a, b] => a + b }");
    assert_eq!(errors, Vec::<String>::new());
    assert_eq!(
      warnings,
      vec!["`match` case that never matches".to_string()]
    );
  }

  #[test]
  fn a_patterns_fields_are_checked() {
    let (errors, _) = check("struct P { x: number }\nf g(p: P) { match p { P { z } => z } }");
    assert!(
      errors.iter().any(|e| e.contains("has no field `z`")),
      "{:?}",
      errors
    );
  }
}

mod string_methods {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message().to_string())
      .collect()
  }

  #[test]
  fn known_strings_are_computed_counting_characters() {
    let tycheck = check(
      "let a = \"héllo🦆\".length()\n\
       let b = \"héllo\".slice(1, 3)\n\
       let c = \"héllo\".index_of(\"l\")\n\
       let d = \"  hi \\n\".trim()\n\
       let e = \"a,b\".split(\",\")\n\
       let g = \"ab\".repeat(2.9)",
    );
    assert_eq!(errors(&tycheck), Vec::<String>::new());
    let ty = |name: &str| tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    assert_eq!(ty("a"), Some(Ty::i32_value(6)));
    assert_eq!(ty("b"), Some(Ty::String(Some("él".into()))));
    assert_eq!(ty("c"), Some(Ty::i32_value(2)));
    assert_eq!(ty("d"), Some(Ty::String(Some("hi".into()))));
    assert_eq!(
      ty("e"),
      Some(Ty::array_elements(vec![
        Ty::String(Some("a".into())),
        Ty::String(Some("b".into()))
      ]))
    );
    assert_eq!(ty("g"), Some(Ty::String(Some("abab".into()))));
  }

  #[test]
  fn arguments_are_checked() {
    let tycheck = check("let a = \"x\".slice()\nlet b = \"x\".contains(1)");
    let errs = errors(&tycheck);
    assert!(
      errs.iter().any(|e| e.contains("takes 1 or 2 arguments")),
      "{:?}",
      errs
    );
    assert!(errs.iter().any(|e| e.contains("doesn't fit")), "{:?}", errs);
  }

  #[test]
  fn a_parameter_using_them_still_takes_strings() {
    // Built-in names don't make a parameter an object: it may be a string.
    let tycheck = check("f shout(s) { s.trim() + \"!\" }\nlet x = shout(\" hi \")");
    assert_eq!(errors(&tycheck), Vec::<String>::new());
  }
}

mod match_literals {
  use super::*;

  fn check(code: &str) -> (Vec<String>, Vec<String>) {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    let of = |errors: bool| {
      tycheck
        .diagnostics
        .items()
        .iter()
        .filter(|d| d.is_error() == errors)
        .map(|d| d.message().to_string())
        .collect::<Vec<_>>()
    };
    (of(true), of(false))
  }

  #[test]
  fn true_and_false_cover_boolean_but_literals_dont_cover_numbers() {
    let (errors, _) = check("f a(b: boolean) { match b { true => 1, false => 0 } }");
    assert_eq!(errors, Vec::<String>::new());
    let (errors, _) = check("f a(n: number) { match n { 0 => 1, 1 => 2 } }");
    assert_eq!(errors, vec!["`match` doesn't cover `number`".to_string()]);
  }

  #[test]
  fn a_guarded_case_covers_nothing() {
    let (errors, _) = check("f a(n: number) { match n { number m where m > 0 => 1 } }");
    assert_eq!(errors, vec!["`match` doesn't cover `number`".to_string()]);
  }

  #[test]
  fn literals_that_cant_match_are_warnings() {
    let (errors, warnings) =
      check("f a(n: number) { match n { 0 => 1, \"x\" => 2, 0 => 3, number => 4 } }");
    assert_eq!(errors, Vec::<String>::new());
    // `"x"` isn't a number. (A repeated `0` may still be reached: `0` is a value of
    // `number`, which the case before doesn't use up.)
    assert_eq!(
      warnings,
      vec!["`match` case that never matches".to_string()]
    );
  }

  #[test]
  fn guards_must_be_booleans_and_literals_known() {
    let (errors, _) = check("f a(n: number) { match n { number m where m => 1, _ => 2 } }");
    assert_eq!(
      errors,
      vec!["a `match` guard must be a boolean".to_string()]
    );
    let (errors, _) = check("f a(n: number, k: number) { match n { -k => 1, _ => 2 } }");
    assert_eq!(
      errors,
      vec!["a `match` case must be a type or a literal value".to_string()]
    );
  }
}

mod rest_patterns {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  #[test]
  fn the_rest_of_a_known_array_is_known() {
    let tycheck = check("let [a, ...rest] = [1, 2, 3]\nlet [b, ...none] = [4]");
    assert!(!tycheck.diagnostics.has_errors());
    let ty = |name: &str| tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    assert_eq!(
      ty("rest"),
      Some(Ty::array_elements(vec![Ty::int(2), Ty::int(3)]))
    );
    assert_eq!(ty("none"), Some(Ty::array_elements(vec![])));
  }

  #[test]
  fn a_call_doesnt_warn_about_what_only_it_rules_out() {
    // At this call `xs` has three elements, so the last case can't be reached; but the
    // function is for any array, and its definition doesn't warn.
    let tycheck = check(
      "f sum(xs: [number]) { match xs { [first, ...rest] => first + sum(rest), array => 0 } }\n\
       let total = sum([1, 2, 3])",
    );
    let warnings: Vec<_> = tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|d| !d.is_error())
      .map(|d| d.message().to_string())
      .collect();
    assert_eq!(warnings, Vec::<String>::new());
  }
}

mod pattern_literals {
  use super::*;

  fn warnings(code: &str) -> Vec<String> {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    assert!(!tycheck.diagnostics.has_errors());
    tycheck
      .diagnostics
      .items()
      .iter()
      .map(|d| d.message().to_string())
      .collect()
  }

  #[test]
  fn a_case_with_values_doesnt_cover_its_type() {
    // The second case is still reachable: `[0, y]` only takes arrays starting with 0.
    assert_eq!(
      warnings("f g(p: [number]) { match p { [0, y] => y, [x, y] => x, _ => 0 } }"),
      Vec::<String>::new()
    );
  }
}

mod tasks {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn ty(tycheck: &TyCheck, name: &str) -> Option<Ty> {
    tycheck.ty_db.definition_expr(name).map(|e| e.ty())
  }

  #[test]
  fn a_function_that_awaits_gives_a_task() {
    // `inner` pauses, so calling it gives a task; `outer` awaits it, so it's async too;
    // `plain` doesn't await, so it gives its value even though it calls `inner`.
    let tycheck = check(
      "f inner(x) = await x\n\
       f outer(x) = (await inner(x)) + 1\n\
       f plain(x) = inner(x)\n\
       let a = inner(1)\n\
       let b = outer(1)\n\
       let c = await outer(1)\n\
       let d = sync outer(1)",
    );
    assert!(!tycheck.diagnostics.has_errors());
    let task = |t: Ty| Some(Ty::Task(Box::new(t)));
    assert_eq!(ty(&tycheck, "a"), task(Ty::int(1)));
    assert_eq!(ty(&tycheck, "b"), task(Ty::int(2)));
    assert_eq!(ty(&tycheck, "c"), Some(Ty::int(2)));
    assert_eq!(ty(&tycheck, "d"), Some(Ty::int(2)));
  }

  #[test]
  fn methods_on_an_awaited_parameter_are_dispatched_when_running() {
    // `x` is untyped, so `await x` isn't known: `y` may well have `trim`.
    let tycheck = check("f trimmed(x) {\n  let y = await x;\n  y.trim()\n}");
    assert!(!tycheck.diagnostics.has_errors());
  }

  #[test]
  fn awaiting_an_array_or_object_of_tasks_keeps_its_shape() {
    let tycheck = check(
      "f later(x) = await x\n\
       let xs = await [later(1), \"a\"]\n\
       let o = await { n: later(2), s: later(\"b\") }",
    );
    assert!(!tycheck.diagnostics.has_errors());
    assert_eq!(
      ty(&tycheck, "xs"),
      Some(Ty::array_elements(vec![
        Ty::int(1),
        Ty::String(Some("a".into()))
      ]))
    );
    assert_eq!(
      ty(&tycheck, "o").map(|t| t.written().to_string()),
      Some("{ n: number, s: string }".to_string())
    );
  }
}

mod enums {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  #[test]
  fn an_enum_is_the_union_of_its_variants() {
    let tycheck = check(
      "enum Light { Red, Green { seconds: number } }\n\
       f same(l: Light) = l\n\
       let b = Light::Green { seconds: 3 }",
    );
    assert!(!tycheck.diagnostics.has_errors());
    let ty = |name: &str| tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    let Some(Ty::Function { params, .. }) = ty("same") else {
      panic!("`same` is a function");
    };
    assert_eq!(params[0].written().to_string(), "Light");
    assert_eq!(
      ty("b").map(|t| t.deconst()),
      Some(Ty::Instance("Light::Green".into(), Vec::new(), None))
    );
    // Only its variants are a `Light`.
    assert!(check("enum Light { Red, Green }\nlet c: Light = 5")
      .diagnostics
      .has_errors());
  }
}

mod generics {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  #[test]
  fn struct_literals_infer_their_type_arguments() {
    let tycheck = check(
      "struct Pair<A, B> { first: A, second: B }\n\
       let p = Pair { first: 1, second: \"a\" }\n\
       let head = p.first\n\
       let mixed = Pair { first: [1, \"x\"], second: true }",
    );
    assert!(!tycheck.diagnostics.has_errors());
    let ty = |name: &str| tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    assert_eq!(
      ty("p").map(|t| t.deconst()),
      Some(Ty::Instance(
        "Pair".into(),
        vec![Ty::i32(), Ty::String(None)],
        None
      ))
    );
    // A field of a struct instance has its type, as for any struct, with its value.
    assert_eq!(ty("head"), Some(Ty::i32_value(1)));
    assert_eq!(
      ty("mixed").map(|t| t.written().to_string()),
      Some("Pair<[i32 | string], boolean>".to_string())
    );
  }

  #[test]
  fn a_variant_without_fields_fits_any_type_arguments() {
    let tycheck = check(
      "enum Option<T> { Some(T), None }\n\
       f num(o: Option<number>) = o\n\
       let a = num(Option::None)\n\
       let b = num(Option::Some(2))",
    );
    assert!(!tycheck.diagnostics.has_errors());
  }
}

mod generic_functions {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  #[test]
  fn a_call_gives_the_result_with_its_types() {
    let tycheck = check(
      "struct Pair<A, B> { first: A, second: B }\n\
       f swap<A, B>(p: Pair<A, B>): Pair<B, A> = Pair { first: p.second, second: p.first }\n\
       let q = swap(Pair { first: 1, second: \"a\" })",
    );
    assert!(!tycheck.diagnostics.has_errors());
    assert_eq!(
      tycheck
        .ty_db
        .definition_expr("q")
        .map(|e| e.ty().written().to_string()),
      Some("Pair<string, i32>".to_string())
    );
  }

  #[test]
  fn a_type_parameter_stands_for_one_type() {
    let ok = check("f same<T>(a: T, b: T) = [a, b]\nlet x = same(1, 2)");
    assert!(!ok.diagnostics.has_errors());
    let bad = check("f same<T>(a: T, b: T) = [a, b]\nlet x = same(1, \"y\")");
    assert!(bad.diagnostics.has_errors());
  }

  fn codes(code: &str) -> Vec<String> {
    check(code)
      .diagnostics
      .items()
      .iter()
      .map(|d| d.code.to_string())
      .collect()
  }

  #[test]
  fn a_type_parameter_in_a_union_is_bound_through_either_member() {
    let written = |code: &str| {
      let t = check(code);
      assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
      let x = t.ty_db.definition_expr("x").map(|e| e.ty());
      x.map(|t| t.written().to_string()).unwrap_or_default()
    };
    let wrap = "struct Box<T> { it: T }\nf wrap<T>(x: T | [T], y: T): Box<T> = Box { it: y }\n";
    assert_eq!(written(&format!("{wrap}let x = wrap(1, 2)")), "Box<i32>");
    assert_eq!(
      written(&format!("{wrap}let x = wrap([\"a\"], \"b\")")),
      "Box<string>"
    );
    let settled = "f settled<T>(x: T | Task<T>): Task<T> = await x\n";
    assert_eq!(
      written(&format!("{settled}let x = settled(\"a\")")),
      "Task<string>"
    );
    assert_eq!(
      written(&format!("{settled}let x = settled(settled(\"a\"))")),
      "Task<string>"
    );
    // In a struct's field.
    let slot = "struct Slot<T> { held: T | [T] }\n";
    assert_eq!(
      written(&format!("{slot}let x = Slot {{ held: 1 }}")),
      "Slot<i32>"
    );
    assert_eq!(
      written(&format!("{slot}let x = Slot {{ held: [1] }}")),
      "Slot<i32>"
    );
  }

  #[test]
  fn a_type_parameter_in_a_union_still_stands_for_one_type() {
    let both = "f both<T>(x: T | [T], y: T): T = y\n";
    for call in ["both(3, \"a\")", "both([3], \"a\")"] {
      assert_eq!(
        codes(&format!("{both}let x = {call}")),
        ["type::type_param"]
      );
    }
    // The result is checked with what the call gave `T`: here it's the array.
    assert_eq!(
      codes("f whole<T>(x: T | [T]): T = x\nlet x = whole([1])"),
      ["type::mismatch"]
    );
    // No bare `T`: only what the members say fits.
    assert_eq!(
      codes("f count<T>(x: number | [T]): number = 1\nlet x = count(\"s\")"),
      ["type::argument"]
    );
    // Which of two bare parameters a value is can't be told, so neither is bound.
    assert!(codes("f either<A, B>(x: A | B, y: A): A = y\nlet x = either(1, \"s\")").is_empty());
  }
}

mod task_types {
  use super::*;

  #[test]
  fn task_is_written_like_a_generic_type() {
    let root = Root::cast(
      parse("f later(x): Task<number> = (await x) + 1\nf pass<T>(t: Task<T>): Task<T> = await t\nlet n = await pass(later(1))")
        .syntax(),
    )
    .unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    assert!(!tycheck.diagnostics.has_errors());
    assert_eq!(
      tycheck.ty_db.definition_expr("n").map(|e| e.ty()),
      Some(Ty::number_value(2.0))
    );
  }
}

mod try_operator {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn result_of(tycheck: &TyCheck, name: &str) -> String {
    match tycheck.ty_db.definition_expr(name).map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => ret.written().to_string(),
      other => panic!("`{}` isn't a function: {:?}", name, other),
    }
  }

  const FALLIBLE: &str = "struct A { n: number }\nstruct B { s: string }\nf a(n: number): Result<number, A> = if n > 0 { Result::Ok(n) } else { Result::Err(A { n }) }\nf b(n: number): Result<string, B> = if n > 1 { Result::Ok(\"big\") } else { Result::Err(B { s: \"small\" }) }\nf o(n: number): Option<number> = if n > 0 { Option::Some(n) } else { Option::None }\n";

  fn codes(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .map(|d| d.code.to_string())
      .collect()
  }

  #[test]
  fn question_mark_makes_the_result_a_result() {
    let t = check(&format!(
      "{FALLIBLE}f g(n: number) = a(n)? + 1\nf both(n: number) = {{ let x = a(n)?; a(x)? }}"
    ));
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    assert_eq!(result_of(&t, "g"), "Result<number, A>");
    assert_eq!(result_of(&t, "both"), "Result<number, A>");
  }

  #[test]
  fn the_error_is_every_error_a_question_mark_returns() {
    let t = check(&format!("{FALLIBLE}f h(n: number) = b(n)? + a(n)?"));
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    assert_eq!(result_of(&t, "h"), "Result<string, B | A>");
  }

  #[test]
  fn question_mark_on_an_option_makes_an_option() {
    let t = check(&format!("{FALLIBLE}f k(n: number) = o(n)? * 2"));
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    assert_eq!(result_of(&t, "k"), "Option<number>");
  }

  #[test]
  fn one_function_cant_mix_results_and_options() {
    let t = check(&format!("{FALLIBLE}f m(n: number) = a(n)? + o(n)?"));
    assert_eq!(codes(&t), ["type::try"]);
  }

  #[test]
  fn top_level_question_marks_needn_t_agree_but_need_messages() {
    // Each top-level `?` stands alone; an `Err` there is reported with its message, so its
    // error must implement `Error`, and an `Option` has none.
    let fine = check(&format!(
      "{FALLIBLE}impl Error for A {{ f message(self) = \"a\" }}\nlet x = a(1)?"
    ));
    assert!(
      !fine.diagnostics.has_errors(),
      "{:?}",
      fine.diagnostics.items()
    );
    assert_eq!(
      codes(&check(&format!("{FALLIBLE}let x = a(1)?"))),
      ["type::try"]
    );
    assert_eq!(
      codes(&check(&format!("{FALLIBLE}let x = o(1)?"))),
      ["type::try"]
    );
  }

  #[test]
  fn an_ignored_result_warns_unless_let_underscore() {
    let t = check(&format!("{FALLIBLE}a(1)\nlet _ = a(2)\nlet _ = b(3)\no(1)"));
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    // Only the `Result`: an ignored `Option` is just a value.
    assert_eq!(codes(&t), ["type::unused_result"]);
  }

  #[test]
  fn a_block_s_value_is_used_but_its_statements_aren_t() {
    let t = check(&format!("{FALLIBLE}f g(n: number) = {{ a(n); a(n + 1) }}"));
    assert_eq!(codes(&t), ["type::unused_result"]);
  }
}

mod statement_order {
  use super::*;

  #[test]
  fn an_impl_after_an_expression_statement_keeps_it() {
    // Both are unnamed at the top level; the impl used to replace the statement before it.
    let root = Root::cast(
      parse("struct S { n: number }\nprint(1)\ntrait T { f t(self): string; }\nimpl T for S { f t(self) = \"s\" }\nprint(2)")
        .syntax(),
    )
    .unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    let kinds: Vec<&str> = tycheck
      .ty_db
      .defs_iter()
      .into_iter()
      .filter_map(|(_, s)| match s {
        tycheck::typed_hir::TypedStmt::Expr(_) => Some("expr"),
        tycheck::typed_hir::TypedStmt::ImplDef { .. } => Some("impl"),
        _ => None,
      })
      .collect();
    // The prelude's impls (`ToString` for numbers, booleans and strings, `Search`, `Get`, `Sequence` and `Sort` for arrays, `Error` for `TextError`, `ToText`
    // for bytes, `Replace`, `ToNumber`, `Parts`, `Strip`, `Find`, `IgnoringCase`, `Shape` and `CodePoint`
    // for strings, `Digits`, `Bits` and `ToBytes` for numbers, `ReadNumbers` and `ReadManyNumbers` for bytes, `Lookup` and
    // `Update` for maps, then `Change`, `Pairs`, `Flatten`, `Grouping`, `Extremes`, `Edges`, `Expect` for `Option`, `Runs`, `Chunks`
    // and `ToSet` for arrays, `Members` for `Set`, and `ChannelMethods` for channels) come first,
    // before the program's own.
    assert_eq!(
      kinds,
      [vec!["impl"; 36], vec!["expr", "impl", "expr"]].concat()
    );
  }
}

mod async_calls {
  use super::*;

  #[test]
  fn an_awaiting_argument_doesnt_make_a_call_async() {
    // `show` doesn't await; its argument does, before the call.
    let root = Root::cast(
      parse("f later(x) = await x\nf show(s: string) = s + \"!\"\nf go(t) = show(later(t).await)\nlet n = show(\"a\")")
        .syntax(),
    )
    .unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    assert!(
      !tycheck.diagnostics.has_errors(),
      "{:?}",
      tycheck.diagnostics.items()
    );
    // `go` awaits (in its argument to `show`), so it's async; its value is `show`'s, a
    // string, not a task of one.
    match tycheck.ty_db.definition_expr("go").map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => {
        assert_eq!(*ret, Ty::Task(Box::new(Ty::String(None))))
      }
      other => panic!("{:?}", other),
    }
  }
}

mod nested_coverage {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  /// The messages of the diagnostics with `code`.
  fn messages(tycheck: &TyCheck, code: &str) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.code == code)
      .map(|d| d.message.to_string())
      .collect()
  }

  const SHAPES: &str = "enum Shape { Circle { r: number }, Square { side: number } }\nstruct Labeled { label: string, shape: Shape }\nenum E { A, B }\n";

  #[test]
  fn variants_of_a_field_cover_it() {
    let t = check(&format!(
      "{SHAPES}f g(l: Labeled) = match l {{\n  Labeled {{ shape: Shape::Circle {{ r }} }} => r,\n  Labeled {{ shape: Shape::Square {{ side }} }} => side,\n}}\nf h(r: Result<number, E>) = match r {{\n  Result::Ok(value) => value,\n  Result::Err(E::A) => 1,\n  Result::Err(E::B) => 2,\n}}"
    ));
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
  }

  #[test]
  fn a_missing_variant_is_named_with_its_field() {
    let t = check(&format!(
      "{SHAPES}f g(l: Labeled) = match l {{\n  Labeled {{ shape: Shape::Circle {{ r }} }} => r,\n}}\nf h(r: Result<number, E>) = match r {{\n  Result::Ok(value) => value,\n  Result::Err(E::A) => 1,\n}}"
    ));
    assert_eq!(
      messages(&t, "type::non_exhaustive"),
      vec![
        "`match` doesn't cover `Labeled { shape: Shape::Square }`",
        "`match` doesn't cover `Result::Err(E::B)`",
      ]
    );
  }

  #[test]
  fn a_missing_variant_is_named_in_its_place_in_a_tuple_struct() {
    let t = check(&format!(
      "{SHAPES}struct Pair(number, E)\nf g(p: Pair) = match p {{\n  Pair(n, E::A) => n,\n}}"
    ));
    assert_eq!(
      messages(&t, "type::non_exhaustive"),
      vec!["`match` doesn't cover `Pair(_, E::B)`"]
    );
  }

  #[test]
  fn a_value_without_a_name_asked_for_by_one_says_how_its_read() {
    let help = |code: &str| {
      let t = check(code);
      let found: Vec<_> = t
        .diagnostics
        .items()
        .iter()
        .flat_map(|d| d.help.clone())
        .collect();
      found.join("; ")
    };
    let one = "its value has no name: read it as `.0`, or take it apart as `Option::Some(x)`";
    assert_eq!(
      help("f g(o: Option<number>) = match o { Option::Some { value } => value, _ => 0 }"),
      one
    );
    assert_eq!(
      help("struct Pair(number, string)\nf g(p: Pair) = p.first"),
      "its values have no names: read them as `.0` to `.1`, or take them apart as `Pair(...)`, in order"
    );
  }

  #[test]
  fn fields_are_covered_together() {
    // Every pair of two booleans' values, then one pair missing.
    let all = "struct P { a: boolean, b: boolean }\nf g(p: P) = match p {\n  P { a: true, b: true } => 1,\n  P { a: true, b: false } => 2,\n  P { a: false, b: true } => 3,\n  P { a: false, b: false } => 4,\n}";
    let t = check(all);
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    let t = check(&all.replace("  P { a: false, b: true } => 3,\n", ""));
    assert_eq!(
      messages(&t, "type::non_exhaustive"),
      vec!["`match` doesn't cover `P { a: false, b: true }`"]
    );
  }

  #[test]
  fn guarded_cases_cover_nothing() {
    let t = check(&format!(
      "{SHAPES}f g(l: Labeled) = match l {{\n  Labeled {{ shape: Shape::Circle {{ r }} }} where r > 1 => r,\n  Labeled {{ shape: Shape::Square {{ side }} }} => side,\n}}"
    ));
    assert_eq!(
      messages(&t, "type::non_exhaustive"),
      vec!["`match` doesn't cover `Labeled { shape: Shape::Circle }`"]
    );
  }

  #[test]
  fn a_case_that_matches_no_array_leaves_both_array_patterns_reachable() {
    for before in ["number => 0", "1 => 0, number => 0"] {
      for (a, b) in [("[]", "[first, ...]"), ("[first, ...]", "[]")] {
        let t = check(&format!(
          "f g(v: number | [number]) = match v {{\n  {before},\n  {a} => 1,\n  {b} => 2,\n}}"
        ));
        assert!(
          t.diagnostics.items().is_empty(),
          "{:?}",
          t.diagnostics.items()
        );
      }
    }
  }

  #[test]
  fn a_case_its_earlier_cases_cover_is_unreachable() {
    let t = check(&format!(
      "{SHAPES}f g(l: Labeled) = match l {{\n  Labeled {{ shape: Shape::Circle {{ r }} }} => r,\n  Labeled {{ label, shape: Shape::Circle }} => 0,\n  _ => 1,\n}}"
    ));
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    assert_eq!(
      messages(&t, "type::unreachable_case"),
      vec!["unreachable `match` case"]
    );
  }

  /// What a `match` gives isn't known where one of its cases isn't, as for an `if`: so no case of
  /// another `match` on it never matches.
  #[test]
  fn a_case_whose_type_is_not_known_makes_the_whole_so() {
    let some = "if one > 0 { Option::Some(one) } else { bad(\"no\")? }";
    for cases in [
      format!("Option::Some(one) => {some}, Option::None => Option::None"),
      format!("Option::None => Option::None, Option::Some(one) => {some}"),
    ] {
      let t = check(&format!(
        "f bad<T>(why: string): Result<T, string> = Result::Err(why)\nf go(at: Option<number>): Result<string, string> {{\n  let from = match at {{ {cases} }}\n  match from {{ Option::Some(n) => \"some\", Option::None => \"none\" }}\n}}"
      ));
      let items = t.diagnostics.items();
      assert!(items.is_empty(), "{:?}", items);
    }
  }
}

mod field_methods {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  #[test]
  fn a_built_in_every_member_has_is_fine() {
    let t =
      check("struct H { e: string | [number] }\nlet h = H { e: \"ab\" }\nlet n = h.e.length()");
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
  }

  #[test]
  fn a_method_every_variant_implements_is_fine() {
    let t = check(
      "enum E { A, B }\nimpl Error for E { f message(self) = \"e\" }\nstruct H { e: E }\nlet h = H { e: E::A }\nlet m = h.e.message()",
    );
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
  }

  #[test]
  fn a_method_missing_on_a_field_or_call_is_an_error() {
    for code in [
      "enum E { A, B }\nstruct H { e: E }\nlet h = H { e: E::A }\nlet t = h.e.trim()",
      "struct H { e: number | string }\nlet h = H { e: 1 }\nlet t = h.e.trim()",
      "f g(n: number) = if n > 0 { 1 } else { \"one\" }\nf h(n: number) = g(n).trim()",
    ] {
      let t = check(code);
      let codes: Vec<String> = t
        .diagnostics
        .items()
        .iter()
        .map(|d| d.code.to_string())
        .collect();
      assert_eq!(codes, vec!["type::unknown_method"], "{}", code);
    }
  }
}

mod declared_type_arguments {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn written(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().written().to_string())
      .unwrap_or_default()
  }

  const G: &str = "enum E { A, B }\nf g(n: number): Result<number, E> = if n > 0 { Result::Ok(n) } else { Result::Err(E::A) }\n";

  #[test]
  fn a_call_gives_the_declared_type_arguments() {
    // `g(1)` is worked out to an `Ok`, which knows no error type; the declaration does.
    let t = check(&format!("{G}let ok = g(1)\nlet err = g(0)"));
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    assert_eq!(written(&t, "ok"), "Result::Ok<number, E>");
    // The body only returns `E::A`; the declared error type is `E`.
    assert_eq!(written(&t, "err"), "Result::Err<number, E>");
  }

  #[test]
  fn a_type_parameter_keeps_what_the_call_gives_it() {
    let t = check("f wrap<T>(x: T): Option<T> = Option::Some(x)\nlet w = wrap(1)");
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    assert_eq!(written(&t, "w"), "Option::Some<i32>");
  }

  /// `T` in another type in the result, whatever that is, and whether or not it has a bound.
  #[test]
  fn a_type_parameter_keeps_it_inside_another_type() {
    let given = "struct Turn<T> { value: T }\nstruct Bad { why: string }\nstruct Out { held: string }\n\
                 trait Shown { f shown(self): string }\nimpl Shown for Out { f shown(self): string = self.held }\n";
    for (result, value, of) in [
      ("Turn<T>", "Turn { value: v }", "Turn<Out>"),
      ("[T]", "[v]", "[Out]"),
      ("(T, i32)", "(v, 1)", "(Out, i32)"),
      ("Map<string, T>", "[\"a\": v]", "Map<string, Out>"),
      (
        "Turn<[(T, i32)]>",
        "Turn { value: [(v, 1)] }",
        "Turn<[(Out, i32)]>",
      ),
      (
        "Option<Option<T>>",
        "Option::Some(Option::Some(v))",
        "Option<Option<Out>>",
      ),
      ("Turn<f(): T>", "Turn { value: f() = v }", "Turn<f(): Out>"),
    ] {
      for param in ["T", "T: Shown"] {
        let t = check(&format!(
          "{given}f at<{param}>(v: T): Result<{result}, Bad> = Result::Ok({value})\n\
           let r = at(Out {{ held: \"a\" }})"
        ));
        assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
        assert_eq!(
          written(&t, "r"),
          format!("Result::Ok<{of}, Bad>"),
          "{param}"
        );
      }
    }
  }

  /// The body of a call only gives an `Err`, which says nothing of `T`: the arguments do.
  #[test]
  fn a_type_parameter_is_what_the_arguments_say_where_the_body_does_not() {
    let t = check(
      "struct Bad { why: string }\nstruct Out { held: string }\n\
       f at<T>(v: T, ok: boolean): Result<[T], Bad> = if ok { Result::Ok([v]) } else { Result::Err(Bad { why: \"\" }) }\n\
       let r = at(Out { held: \"a\" }, false)\nf either(ok: boolean) = at(Out { held: \"a\" }, ok)\nlet s = either(true)",
    );
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    assert_eq!(written(&t, "r"), "Result::Err<[Out], Bad>");
    assert_eq!(written(&t, "either"), "f(boolean): Result<[Out], Bad>");
  }

  /// A callback that doesn't say what it gives, but calls a generic function that does.
  #[test]
  fn a_callback_gives_what_the_function_it_calls_does() {
    let t = check(
      "struct Turn<T> { value: T }\nstruct Bad { why: string }\nstruct Out { held: string }\n\
       f at<T>(turn: Turn<T>): Result<Turn<T>, Bad> = Result::Ok(turn)\n\
       f fold<T>(start: T, by: f(T): Result<Turn<T>, Bad>): Result<T, Bad> = by(start)?.value\n\
       let r = fold(Out { held: \"a\" }, f(s: Out) = at(Turn { value: s }))",
    );
    assert!(!t.diagnostics.has_errors(), "{:?}", t.diagnostics.items());
    assert_eq!(written(&t, "r"), "Result<Out, Bad>");
  }
}

/// `break` (docs/design/loops.md): the loop's type is its normal value's or a `break`'s.
mod loop_break {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn written(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().written().to_string())
      .unwrap_or_default()
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message.clone())
      .collect()
  }

  #[test]
  fn a_fold_that_breaks_keeps_its_type() {
    // The breaking branch is `never`, so the body is the accumulator's type.
    let t = check("f capped(xs: [number]) = for x in xs |0| |acc, i| if acc > 10 { break } else { acc + x }\nf first_big(xs: [number]) = for x in xs |0| |acc, i| if x > 4 { break x } else { acc }");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "capped"), "([number]) => number");
    assert_eq!(display(&t, "first_big"), "([number]) => number");
  }

  #[test]
  fn a_fold_starting_from_a_variant_is_the_enum() {
    let t = check("f largest(xs: [number]) = for x in xs |Option::None| |best, i| match best {\n  Option::Some(value) => if x > value { Option::Some(x) } else { best },\n  Option::None => Option::Some(x),\n}\nf last(keys: [string], want: string) = for k in keys |Option::None| |acc, i| if k == want { Option::Some(i) } else { acc }\nf sum(xs: [number]) = for x in xs |Result::Ok(0)| |r, i| match r {\n  Result::Ok(value) => if x < 0 { Result::Err(\"negative\") } else { Result::Ok(value + x) },\n  Result::Err(error) => r,\n}");
    // No errors, nor warnings (a `match` case on the accumulator never matching, as when
    // it was only ever `Option::None`).
    assert!(
      t.diagnostics.items().is_empty(),
      "{:?}",
      t.diagnostics.items()
    );
    assert_eq!(written(&t, "largest"), "f([number]): Option<number>");
    assert_eq!(written(&t, "last"), "f([string], string): Option<i32>");
    assert_eq!(written(&t, "sum"), "f([number]): Result<number, string>");
  }

  #[test]
  fn a_break_value_of_another_type_makes_a_union() {
    let t = check("f find(xs: [number]) = for x in xs |Option::None| |acc, i| if x > 2 { break Option::Some(x) } else { acc }\nf first(xs: [number]) = for x in xs |0| |acc, i| if x > 2 { break \"big\" } else { acc + x }");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(written(&t, "find"), "f([number]): Option<number>");
    assert_eq!(display(&t, "first"), "([number]) => number | string");
  }

  #[test]
  fn a_loop_over_a_constant_array_stops_at_its_break() {
    // Worked out element by element: the third element breaks, with the sum so far.
    let t = check("let total = for x in [1, 2, 30, 4] |0| |acc, i| if x > 10 { break } else { acc + x }\nlet seen = for x in [1, 2, 30, 4] |0| |acc, i| if x > 10 { break x * 2 } else { acc + x }\nlet none = for x in [1, 2] |0| |acc, i| if x > 10 { break 99 } else { acc + x }");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "total"), "3");
    assert_eq!(display(&t, "seen"), "60");
    assert_eq!(display(&t, "none"), "3");
  }

  #[test]
  fn a_plain_loop_breaks_with_the_array_so_far() {
    let t = check("let so_far = for x in [1, 2, 30, 4] { if x > 10 { break } else { x * 10 } }");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "so_far"), "[10, 20]");
  }

  #[test]
  fn a_plain_loop_cant_break_with_a_value() {
    let t = check("let hit = for x in [1, 2, 30, 4] { if x > 10 { break x } else { 0 } }");
    assert_eq!(
      errors(&t),
      vec!["this `break` gives a value, but its loop gives an array"]
    );
  }

  #[test]
  fn nested_loops_break_the_inner_one() {
    let t = check("let pairs = for x in [1, 2, 3] |0| |acc, i| acc + (for y in [10, 20, 30] |0| |inner, j| if y > 15 { break inner } else { inner + y })");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "pairs"), "30");
  }

  #[test]
  fn a_break_where_it_cant_be() {
    let t = check("let a = break 1");
    assert_eq!(errors(&t), vec!["`break` outside a loop"]);
    let t = check("let a = for x in [1, 2] { let g = f() = break; x }");
    assert_eq!(
      errors(&t),
      vec!["a `break` can't leave the function it's in"]
    );
    let t = check("let a = for x in [1, 2] where break { x }");
    assert_eq!(errors(&t), vec!["a `break` can only be in a loop's body"]);
    let t = check("let a = for x in [1, 2] { for y in (break [1]) { y } }");
    assert_eq!(
      errors(&t),
      vec!["a `break` can only be in a loop's body"],
      "{:?}",
      t.diagnostics.items()
    );
  }
}

/// The prelude's `Search` methods on arrays (docs/design/loops.md).
mod array_search {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn written(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().written().to_string())
      .unwrap_or_default()
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message.clone())
      .collect()
  }

  #[test]
  fn an_empty_array_joins_to_the_other_branchs_elements() {
    // `[]` has no elements to differ: an `if` or `match` with it in one branch is still an
    // array of strings. (Checked with the parameters unknown: a call with known ones takes
    // one branch.)
    let t = check(
      "f words(s: string, keep: boolean) = {\n\
         let ws = if keep { s.split(\" \") } else { [] }\n\
         let a: [number] = ws\n\
       }\n\
       f pick(s: string, n: number) = {\n\
         let ws = match n { 0 => [], _ => s.split(\",\") }\n\
         let b: [number] = ws\n\
       }",
    );
    let found: Vec<String> = t
      .diagnostics
      .items()
      .iter()
      .filter_map(|d| d.label.clone())
      .collect();
    assert_eq!(
      found,
      [
        "expected `[number]`, found `[string]`",
        "expected `[number]`, found `[string]`"
      ]
    );
  }

  #[test]
  fn known_strings_give_known_results() {
    let t = check(
      "let a = \"a-b\".replace(\"-\", \"+\")\n\
       let b = [\"x\", \"y\"].join(\", \")\n\
       let c = \"1.5\".to_number()\n\
       let d = \" 1\".to_number()",
    );
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "'a+b'");
    assert_eq!(display(&t, "b"), "'x, y'");
    assert_eq!(display(&t, "c"), "Option::Some<f64>");
    assert_eq!(display(&t, "d"), "Option::None");
  }

  #[test]
  fn known_arrays_give_known_parts_and_orders() {
    let t = check(
      "let a = [3, 1, 2].sort()\n\
       let b = [\"b\", \"｡\", \"😀\", \"a\"].sort(descending=true)\n\
       let c = [1, 2, 3, 4].slice(1, 3)\n\
       let d = [1, 2, 3].reverse()\n\
       let e = [1, 2].contains(2)\n\
       let g = [{ n: 2 }, { n: 1 }].sort_by(f(x) = x.n)[0].n\n\
       let h = \"😀\" < \"｡\"",
    );
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "[1, 2, 3]");
    assert_eq!(display(&t, "b"), "['😀', '｡', 'b', 'a']");
    assert_eq!(display(&t, "c"), "[2, 3]");
    assert_eq!(display(&t, "d"), "[3, 2, 1]");
    assert_eq!(display(&t, "e"), "true");
    assert_eq!(display(&t, "g"), "1");
    assert_eq!(display(&t, "h"), "false");
  }

  #[test]
  fn integers_beyond_2_to_the_53_are_ordered_by_their_exact_values() {
    let t = check(
      "let a = [9007199254740993i64, 9007199254740992i64].sort()\n\
       let b = [18446744073709551614u64, 18446744073709551615u64].sort(descending=true)\n\
       let c = [(9007199254740993i64, 1), (9007199254740992i64, 2)].sort_by(f(p) = p)",
    );
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "[9007199254740992, 9007199254740993]");
    assert_eq!(
      display(&t, "b"),
      "[18446744073709551615, 18446744073709551614]"
    );
    assert_eq!(
      display(&t, "c"),
      "[(9007199254740992, 2), (9007199254740993, 1)]"
    );
  }

  #[test]
  fn sorting_keeps_the_elements_type() {
    let t = check(
      "struct Duck { name: string }\n\
       f a(xs: [number]): [number] = xs.sort()\n\
       f b(xs: [Duck]): [Duck] = xs.sort_by(f(d) = d.name, descending=true)\n\
       f c(xs: [Duck]): [Duck] = xs.slice(1).reverse()\n\
       f d(xs: [Duck]): [number] = xs.sort_by(f(d) = d.name)",
    );
    assert_eq!(errors(&t).len(), 1, "{:?}", errors(&t));
  }

  #[test]
  fn only_numbers_strings_or_bytes_are_sorted() {
    let t = check(
      "f a(xs: [boolean]) = xs.sort()\n\
       f b(xs: [number | string]) = xs.sort()\n\
       f c(xs) = xs.sort()\n\
       let d = c([{ n: 1 }])\n\
       f e(xs: [bytes | string]) = xs.sort()",
    );
    assert_eq!(
      errors(&t),
      [
        "cannot sort by `boolean`",
        "cannot sort by `number | string`",
        "cannot sort by `{ n: i32 }`",
        "cannot sort by `bytes | string`"
      ]
    );
  }

  #[test]
  fn bytes_have_an_order() {
    let t = check(
      "let a = [b\"b\", b\"\\xff\", b\"\", b\"ab\", b\"a\"].sort()\n\
       let b = [(b\"b\", 1), (b\"a\", 2)].sort(descending=true)[0].1\n\
       let c = b\"a\" < b\"ab\"\n\
       let d = b\"\\x7f\" >= b\"\\x80\"\n\
       f e(xs: [bytes]): [bytes] = xs.sort()\n\
       f g<T: Compare>(x: T, y: T): boolean = x < y\n\
       let h = g(b\"a\", b\"b\")",
    );
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(
      display(&t, "a"),
      "[b\"\", b\"a\", b\"ab\", b\"b\", b\"\\xff\"]"
    );
    assert_eq!(display(&t, "b"), "1");
    assert_eq!(display(&t, "c"), "true");
    assert_eq!(display(&t, "d"), "false");
    let t = check("f a(x: bytes, y: string) = x < y");
    assert_eq!(errors(&t), ["cannot compare a `bytes` with a `string`"]);
  }

  #[test]
  fn keys_of_more_than_one_part_are_ordered_at_compile_time() {
    let t = check(
      "let a = [(2, \"b\"), (1, \"z\"), (2, \"a\")].sort_by(f(p) = p)\n\
       let b = [[3], [1, 2], [1], []].sort()\n\
       let c = [[3], [1, 2], [1], []].sort(descending=true)\n\
       let d = [(1, 0.0 / 0.0), (1, 2.0), (0, 5.0)].sort(descending=true)",
    );
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "[(1, 'z'), (2, 'a'), (2, 'b')]");
    assert_eq!(display(&t, "b"), "[[], [1], [1, 2], [3]]");
    assert_eq!(display(&t, "c"), "[[3], [1, 2], [1], []]");
    assert_eq!(display(&t, "d"), "[(1, 2), (1, NaN), (0, 5)]");
  }

  #[test]
  fn keys_of_more_than_one_part_must_line_up() {
    let t = check(
      "f a(xs: [(number, string)]) = xs.sort()\n\
       f b(xs: [[string]]) = xs.sort(descending=true)\n\
       f c(xs: [(number, boolean)]) = xs.sort()\n\
       f d(xs: [[number | string]]) = xs.sort()\n\
       let e = [(1, 2), (1, 2, 3)].sort()",
    );
    assert_eq!(
      errors(&t),
      [
        "cannot sort by `(number, boolean)`",
        "cannot sort by `[number | string]`",
        "cannot sort by `(i32, i32) | (i32, i32, i32)`"
      ]
    );
  }

  #[test]
  fn join_takes_an_array_of_strings() {
    let t = check("let a = [1, 2].join(\",\")");
    assert_eq!(errors(&t).len(), 1, "{:?}", errors(&t));
  }

  #[test]
  fn a_function_value_gives_what_its_body_does_with_the_arguments() {
    // `x + 1` with a string is a string: `inc` fits a parameter of strings, and a call
    // through an array gives a string, though `inc`'s type says a number for an unknown
    // argument.
    let t = check(
      "f apply(g: f(string): string, s: string) = g(s)\n\
       let inc = f(x) = x + 1\n\
       let a = apply(inc, \"a\")\n\
       let fs = [inc]\n\
       let b: string = fs[0](\"b\")",
    );
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "'a1'");
  }

  #[test]
  fn a_function_value_that_cant_take_a_parameters_arguments_doesnt_fit_it() {
    // Reported at the argument, not inside the function.
    let t = check(
      "f apply(g: f(string): string, s: string) = g(s)\n\
       let dbl = f(x) = x * 2\n\
       let a = apply(dbl, \"a\")",
    );
    assert_eq!(errors(&t), ["`dbl` doesn't fit `apply`'s `g` parameter"]);
  }

  #[test]
  fn an_annotation_can_leave_a_part_unsaid() {
    let t = check("f twice(g: f(_): number, x) = g(g(x))\nlet a = twice(f(n) = n + 1, 1)\nlet b = twice(f(s) = \"no\", 1)");
    assert_eq!(
      errors(&t),
      ["this argument doesn't fit `twice`'s `g` parameter"]
    );
    assert_eq!(display(&t, "a"), "3");
  }

  #[test]
  fn a_test_has_to_give_a_boolean() {
    let t = check("f inc(x) = x + 1\nf g(xs: [number]) = xs.find(inc)\nlet a = [1, 2].any(f(x) = \"yes\")\nlet b = [1, 2].all(5)");
    assert_eq!(
      errors(&t),
      [
        "`inc` doesn't fit `find`'s `keep` parameter",
        "this argument doesn't fit `any`'s `test` parameter",
        "this argument doesn't fit `all`'s `test` parameter"
      ]
    );
  }

  #[test]
  fn on_a_run_time_array_they_give_their_types() {
    let t = check("f first(xs: [number]) = xs.find(f(x) = x > 2)\nf at(xs: [string]) = xs.position(f(x) = x == \"a\")\nf some(xs: [number]) = xs.any(f(x) = x > 2)\nf every(xs: [number]) = xs.all(f(x) = x > 2)");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(written(&t, "first"), "f([number]): Option<number>");
    assert_eq!(written(&t, "at"), "f([string]): Option<i32>");
    assert_eq!(written(&t, "some"), "f([number]): boolean");
    assert_eq!(written(&t, "every"), "f([number]): boolean");
  }

  #[test]
  fn on_a_constant_array_they_are_worked_out() {
    // On an array literal (one reached through a variable isn't worked out, as for any
    // function's argument).
    let t = check("f big(x) = x > 10\nlet some = [3, 12, 40].any(big)\nlet every = [3, 12, 40].all(big)\nlet found = [3, 12, 40].find(big)");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "some"), "true");
    assert_eq!(display(&t, "every"), "false");
    assert_eq!(display(&t, "found"), "Option::Some<i32>");
  }

  #[test]
  fn a_programs_own_search_hides_the_prelude_one() {
    let t = check("trait Search { f find(self); }\nimpl Search for array { f find(self) = 7 }\nlet a = [1].find()\nlet b = [1].any(f(x) = true)");
    assert_eq!(
      errors(&t),
      vec!["`any` comes from the prelude's trait `Search`, which isn't in scope"]
    );
    assert_eq!(display(&t, "a"), "7");
  }

  #[test]
  fn a_programs_option_declared_the_same_is_the_preludes() {
    let t = check("let a = [1].find(f(x) = true)\nenum Option<A> { Some(A), None }\nf g(o: Option<number>) = match o { Option::Some(value) => value, Option::None => 0 }\nlet b = g([1].get(0))\nlet c = g(for x in [1, 2] || |acc, i| acc + x)");
    assert_eq!(errors(&t), Vec::<String>::new());
    assert_eq!(display(&t, "c"), "i32");
  }

  #[test]
  fn a_different_option_hides_what_gives_the_preludes() {
    let t = check("enum Option { Tea, Coffee }\nlet a = [1].find(f(x) = true)\nlet b = \"1\".to_number()\nlet c = \"a\".replace(\"a\", \"b\")");
    assert_eq!(
      errors(&t),
      vec![
        "`find` comes from the prelude's trait `Search`, which isn't in scope",
        "`to_number` comes from the prelude's trait `ToNumber`, which isn't in scope"
      ]
    );
    assert_eq!(display(&t, "c"), "'b'");
  }

  #[test]
  fn try_works_with_an_option_of_the_programs_own_with_its_variants() {
    let own = "enum Option { Some(number), None }\nf one(n: number): Option = if n > 0 { Option::Some(n) } else { Option::None }\nf two(n: number): Option = one(n)? + 1";
    let t = check(own);
    assert_eq!(errors(&t), Vec::<String>::new());
    let t = check("enum Option { Some { it: number }, None }\nf one(n: number): Option = Option::Some { it: n }\nf two(n: number) = one(n)? + 1");
    assert_eq!(errors(&t), vec!["`?` needs a `Result` or an `Option`"]);
  }

  #[test]
  fn try_gives_what_any_of_the_oks_holds() {
    let two = "f g(b: boolean, c: boolean) = {\n  let r = if b { Result::Ok(1) } else { if c { Result::Ok(\"s\") } else { Result::Err(\"no\") } }\n  let v: TYPE = r?\n  v\n}";
    let t = check(&two.replace("TYPE", "number | string"));
    assert_eq!(errors(&t), Vec::<String>::new());
    // Either alone isn't all it may be.
    for one in ["number", "string"] {
      let t = check(&two.replace("TYPE", one));
      assert_eq!(
        errors(&t),
        vec!["the value of `v` doesn't match its declared type"]
      );
    }
  }
}

/// `&&` and `||` are worked out from either side that decides them, and no further.
#[test]
fn a_known_side_decides_a_condition() {
  let gives = |body: &str| {
    let t = tycheck(&format!("f g(a: boolean): boolean = {body}"));
    assert!(!t.diagnostics.has_errors(), "{}", body);
    t.ty_db.definition_expr("g").unwrap().ty().to_string()
  };
  for (body, value) in [
    ("a && false", "false"),
    ("false && a", "false"),
    ("a || true", "true"),
    ("true || a", "true"),
  ] {
    assert!(gives(body).contains(value), "{}: {}", body, gives(body));
  }
  for body in ["a && true", "true && a", "a || false", "false || a"] {
    let shown = gives(body);
    assert!(
      !shown.contains("true") && !shown.contains("false"),
      "{}: {}",
      body,
      shown
    );
  }
}

/// Equality is worked out only when both sides are known, or can never be equal.
#[test]
fn equality_of_unknown_values_is_unknown() {
  for ty in ["number", "string", "bytes", "boolean", "[number]", "T"] {
    for (op, name) in [("==", "eq"), ("!=", "neq")] {
      let generic = if ty == "T" { "<T>" } else { "" };
      let code = format!("f {name}{generic}(a: {ty}, b: {ty}): boolean = a {op} b");
      let t = tycheck(&code);
      assert!(!t.diagnostics.has_errors(), "{}", code);
      let shown = t.ty_db.definition_expr(name).unwrap().ty().to_string();
      assert!(
        !shown.contains("true") && !shown.contains("false"),
        "{}: {}",
        code,
        shown
      );
    }
  }
  let t = tycheck("let a = true == true\nlet b = true != true");
  let shown = |name: &str| t.ty_db.definition_expr(name).unwrap().ty().to_string();
  assert_eq!((shown("a"), shown("b")), ("true".into(), "false".into()));
}

/// A program's own `Error` hides the prelude's, which the prelude's and the modules' error
/// types still implement; only the same trait stands in for it.
mod own_error {
  use super::*;

  fn errors_of(code: &str) -> Vec<String> {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut t = crate::checker(hir::lower(root));
    t.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    t.diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  const FAILS: &str =
    "\nf g(b: bytes) = match b.to_text() { Result::Ok(value) => value, Result::Err(error) => error.message() }\nlet a = g(b\"\\xff\")";

  #[test]
  fn can_be_anything() {
    for own in [
      "struct Error { code: number }\nlet e = Error { code: 1 }",
      "enum Error { Bad, Worse }\nlet e = Error::Bad",
      "trait Error { f code(self): number; }\nimpl Error for number { f code(self) = self }\nlet e = 4.code()",
      "trait Error { f message(self): number; }\nimpl Error for number { f message(self) = self }\nlet e = 4.message()",
      "f Error(code) = code\nlet e = Error(1)",
      "let Error = 1\nlet e = Error + 1",
    ] {
      let code = format!("{own}{FAILS}");
      assert_eq!(errors_of(&code), Vec::<String>::new(), "{own}");
    }
  }

  #[test]
  fn the_same_trait_stands_in_for_the_preludes() {
    let code = "trait Error { f message(self): string; }\nstruct Mine { a: number }\nimpl Error for Mine { f message(self) = \"mine\" }\nf show(e: Error) = e.message()\nf g(b: bytes) = match b.to_text() { Result::Ok(value) => value, Result::Err(error) => show(error) }\nlet a = g(b\"\\xff\")\nf r(n: number): Result<number, Mine> = Result::Ok(n)\nlet b = r(1)?";
    assert_eq!(errors_of(code), Vec::<String>::new());
  }

  #[test]
  fn isnt_what_a_failed_try_reports() {
    let code = "trait Error { f message(self): string; f code(self): number; }\nstruct Mine { a: number }\nimpl Error for Mine { f message(self) = \"mine\" f code(self) = 1 }\nf r(n: number): Result<number, Mine> = Result::Ok(n)\nlet b = r(1)?";
    assert_eq!(
      errors_of(code),
      vec!["`?` at the top level can't report `Mine`: it doesn't implement the prelude's `Error`"]
    );
  }
}

/// `let ... else` and `guard ... else` (docs/design/guards.md): the statements after one
/// are the case where it holds, its `else` block the other.
mod guards {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn written(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().written().to_string())
      .unwrap_or_default()
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn messages(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .map(|d| d.message.clone())
      .collect()
  }

  #[test]
  fn the_result_is_the_rest_or_the_else() {
    let t = check("f g(x: number) {\n  guard x > 0 else { \"none\" }\n  x * 2\n}");
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
    assert_eq!(written(&t, "g"), "f(number): number | string");
  }

  #[test]
  fn the_pattern_narrows_the_rest() {
    // `value` is the `Some`'s: a number, so `value * 2` is one.
    let t = check("f g(xs: [number]) {\n  let Option::Some(value) = xs.find(f(x) = x > 1) else { 0 }\n  value * 2\n}");
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
    assert_eq!(written(&t, "g"), "f([number]): number");
  }

  #[test]
  fn a_call_with_constants_is_worked_out() {
    let t =
      check("f g(x) {\n  guard x > 0 else { \"none\" }\n  x * 2\n}\nlet a = g(4)\nlet b = g(-1)");
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
    assert_eq!(display(&t, "a"), "8");
    assert_eq!(display(&t, "b"), "'none'");
  }

  #[test]
  fn a_declared_result_checks_the_else() {
    let t = check("f g(x: number): number {\n  guard x > 0 else { \"none\" }\n  x\n}");
    assert_eq!(t.diagnostics.errors().count(), 1, "{:?}", messages(&t));
  }

  #[test]
  fn a_guard_is_only_at_the_top_of_a_function_body() {
    for code in [
      "f g(x) {\n  if x > 0 {\n    guard x > 5 else { 0 }\n    1\n  } else { 2 }\n}\nlet r = g(1)",
      "f g(xs) = for x in xs |0| |acc, i| {\n  guard x > 0 else { acc }\n  acc + x\n}\nlet r = g([1])",
      "guard 1 > 0 else { 3 }",
      "f g(x) {\n  let h = f() {\n    1\n  }\n  { guard x > 0 else { 0 }; 1 }\n}",
    ] {
      let t = check(code);
      assert_eq!(
        messages(&t),
        ["a guard can only be at the top of a function's body"],
        "{}",
        code
      );
    }
    // A function value's body is a function's body.
    let t = check("let h = f(x) {\n  guard x > 0 else { 0 }\n  x\n}\nlet r = h(1)");
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
  }

  #[test]
  fn an_else_that_never_runs_is_a_warning_from_the_definition_only() {
    let t =
      check("f g(n: number) {\n  let number m = n else { 0 }\n  guard true else { 1 }\n  m\n}");
    assert_eq!(
      messages(&t),
      ["this `else` never runs", "this `else` never runs"]
    );
    // Its call with `4` makes `x > 0` always true there, but not in the definition.
    let t = check("f g(x) {\n  guard x > 0 else { 0 }\n  x\n}\nlet r = g(4)");
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
  }

  #[test]
  fn a_plain_let_cant_have_a_pattern_that_may_not_match() {
    let t =
      check("f g(x) {\n  let Option::Some(value) = x\n  value\n}\nlet r = g(Option::Some(1))");
    assert_eq!(
      messages(&t),
      ["a `let` pattern can't check the value's type"]
    );
    let t = check("f g(x) {\n  let 0 = x\n  x\n}\nlet r = g(0)");
    assert_eq!(messages(&t), ["a `let` pattern can't test values"]);
  }
}

/// A loop over an array whose elements are known is worked out an element at a time,
/// whether the array is written in the loop or reached through a variable or parameter.
/// What an array or a map may be given is what it's declared to hold, not what it's known to
/// (`inference/held.rs`).
mod declared_arrays {
  use super::*;

  const J: &str = "enum J { Null, Flag { on: boolean } }\n";

  fn errors(code: &str) -> Vec<String> {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    let label = |d: &diagnostics::Diagnostic| {
      let label = d.label.clone();
      format!("{}: {}", d.message, label.unwrap_or_default())
    };
    tycheck.diagnostics.items().iter().map(label).collect()
  }

  fn fine(code: &str) {
    assert_eq!(errors(code), Vec::<String>::new(), "{}", code);
  }

  #[test]
  fn any_variant_can_be_put_in() {
    for body in [
      "all.push(j)",
      "all.push(j).push(J::Null).push(j)",
      "all.set(0, j)",
      "all.update(0, f(x) = j)",
      "for k in 0..n |all| |acc| acc.push(j)",
      "while n > 1 |all| |acc| acc.push(j)",
    ] {
      fine(&format!(
        "{J}f add(all: [J], j: J, n: number): [J] = {body}\nadd([J::Null], J::Flag {{ on: true }}, 2)"
      ));
    }
    fine(&format!(
      "{J}f has(all: [J], j: J): boolean = all.contains(j)\nhas([J::Null], J::Flag {{ on: true }})"
    ));
  }

  #[test]
  fn of_a_union_or_an_option() {
    fine("f add(all: [number | string], x: number | string) = all.push(x)\nadd([1], \"a\")");
    fine("f add(all: [Option<number>], x: Option<number>) = all.push(x)\nadd([Option::None], Option::Some(1))");
    fine("f add<T>(all: [Option<T>], x: T) = all.push(Option::Some(x))\nadd([Option::None], 1)");
  }

  #[test]
  fn a_wrong_value_is_still_refused() {
    for (call, param) in [
      ("push(3)", "`push`'s parameter"),
      ("set(0, 3)", "`set`'s second parameter"),
      ("update(0, f(x) = 3)", "`set`'s second parameter"),
    ] {
      let code = format!("{J}f add(all: [J]) = all.{call}\nadd([J::Null])");
      let found = errors(&code);
      assert!(
        !found.is_empty() && found.iter().all(|e| e.contains(param)),
        "{}: {:?}",
        call,
        found
      );
    }
    // Known only at the call: said by what's declared.
    assert_eq!(
      errors(&format!(
        "{J}f add(all: [J], j) = all.push(j)\nadd([J::Null], 3)"
      )),
      ["`j` doesn't fit `push`'s parameter: expected `J`, found `number`"]
    );
  }

  #[test]
  fn a_set_takes_what_its_declared_to_hold() {
    const S: &str = "Set<number | string>";
    for body in [
      "s.add(x)",
      "s.has(x)",
      "s.remove(x)",
      "s.union(o)",
      "s.intersect(o)",
      "s.difference(o)",
      "s.is_subset(o)",
      "o.is_subset(s)",
      "for k in 0..3 |s| |acc| acc.add(x)",
      "while s.has(x) |s| |acc| acc.add(x)",
      "[s].update(0, f(one) = one.add(x))",
    ] {
      fine(&format!(
        "f g(s: {S}, o: {S}, x: number | string) = {body}\ng([1].to_set(), [\"a\"].to_set(), \"x\")"
      ));
    }
    let set = format!("let s: {S} = [1].to_set()\n");
    fine(&format!("{set}s.add(2).add(\"x\")"));
    for refused in [
      format!("{set}s.add(true)"),
      format!("f g(s: {S}) = s.add(true)\ng([1].to_set())"),
      "let s = [1].to_set()\ns.add(\"x\")".to_string(),
      "f g(s, x) = s.add(x)\ng([1].to_set(), \"x\")".to_string(),
      "let s = [1].to_set()\ns.intersect([\"x\"].to_set())".to_string(),
    ] {
      assert!(!errors(&refused).is_empty(), "{}", refused);
    }
  }

  #[test]
  fn a_generic_struct_takes_what_its_declared_to_hold() {
    const STACK: &str = "struct Stack<T> { items: [T] }\n\
      impl Stack { f put(self, x) = Stack { items: self.items.push(x) } }\n";
    const LET: &str = "let s: Stack<number | string> = Stack { items: [1] }\n";
    fine(&format!("{STACK}{LET}s.put(\"x\")\ns.items.push(\"x\")"));
    assert_eq!(errors(&format!("{STACK}{LET}s.items.push(true)")).len(), 1);
    assert_eq!(
      errors(&format!(
        "{STACK}let s = Stack {{ items: [1] }}\ns.put(\"x\")"
      ))
      .len(),
      1
    );
  }

  #[test]
  fn a_function_that_says_nothing_goes_by_what_its_given() {
    const ADD: &str = "f add(all, x) = all.push(x)\n";
    fine(&format!(
      "{ADD}f g(all: [number | string]) = add(all, \"x\")\ng([1])"
    ));
    // Only for that call: `a` is still what it's known to be.
    assert_eq!(
      errors("f g(a: [number | string]) = a.length()\nf h(a, x) { let n = g(a)\n a.push(x) }\nh([1], \"q\")").len(),
      1
    );
  }

  #[test]
  fn an_array_nothing_is_declared_of_holds_what_its_known_to() {
    assert_eq!(
      errors("f add(all, x) = all.push(x)\nadd([1], \"a\")"),
      ["`x` doesn't fit `push`'s parameter: expected `i32`, found `string`"]
    );
    // A type parameter is one type at a call.
    assert_eq!(
      errors("f add<T>(all: [T]) = all.push(\"a\")\nadd([1])").len(),
      1
    );
    assert_eq!(
      errors("f add<T>(all: [(T, number)]) = all.push((\"a\", 1))\nadd([(1, 2)])").len(),
      1
    );
    assert_eq!(
      errors("f add<T>(all: [Option<T>]) = all.push(Option::Some(\"a\"))\nadd([Option::Some(1)])")
        .len(),
      1
    );
  }

  #[test]
  fn of_a_map() {
    let call = |body: &str| {
      fine(&format!(
        "f g(m: Map<string, number | string>, x: number | string, n: number) = {body}\ng([\"a\": 1], \"x\", 2)"
      ))
    };
    call("m.set(\"k\", x)");
    call("m.set(\"k\", x).set(\"l\", 1).set(\"m\", x)");
    call("m.get_or(\"k\", x)");
    call("m.update(\"a\", 0, f(y) = x)");
    call("for k in 0..n |m| |acc| acc.set(\"k\", x)");
    call("while n > 1 |m| |acc| acc.set(\"k\", x)");
    for body in ["m.set(k, 1)", "m.has(k)", "m.get(k)", "m[k]", "m.remove(k)"] {
      fine(&format!(
        "f g(m: Map<number | string, number>, k: number | string) = {body}\nlet n = [1].length()\ng([\"1\": 1], n)"
      ));
    }
    fine("f g(m: Map<string, [number | string]>, k: string) = m.update(k, [], f(xs) = xs.push(\"s\"))\ng([\"a\": [1]], \"a\")");
  }

  #[test]
  fn of_a_let() {
    let all = "let all: [number | string] = [1]\n";
    for value in [
      "all.push(\"q\")",
      "all.push(\"q\").push(1).push(\"r\")",
      "all.set(0, \"q\")",
      "all.update(0, f(x) = \"q\")",
      "all.slice(0, 1).push(\"q\")",
      "for k in [\"a\", \"b\"] |all| |acc| acc.push(k)",
    ] {
      fine(&format!("{all}{value}"));
      fine(&format!("f g() {{\n{all}{value}\n}}\ng()"));
    }
    fine(&format!("{all}let b = all\nb.push(\"q\")"));
    fine("f g(n: number) {\nlet all: [number | string] = [1]\nfor k in 0..n |all| |acc| acc.push(\"q\")\n}\ng(2)");
  }

  #[test]
  fn of_what_a_function_gives() {
    let g = "f g(): [number | string] = [1]\n";
    fine(&format!("{g}g().push(\"q\").push(2)"));
    fine(&format!("{g}let x = g()\nx.push(\"q\")"));
    fine("f early() = g().push(\"q\")\nf g(): [number | string] = [1]\nearly()");
    fine("f g(): Map<string, number | string> = [\"a\": 1]\ng().set(\"b\", \"q\")");
  }

  #[test]
  fn a_wrong_value_is_still_refused_by_maps_and_lets() {
    let boolean = "expected `number | string`, found `boolean`";
    for (code, refused) in [
      ("let all: [number | string] = [1]\nall.push(true)", boolean),
      ("f g(): [number | string] = [1]\ng().push(true)", boolean),
      (
        "f g(): Map<string, number | string> = [\"a\": 1]\ng().set(\"b\", true)",
        boolean,
      ),
      (
        "f g(m: Map<string, number | string>, x) = m.set(\"b\", x)\ng([\"a\": 1], true)",
        boolean,
      ),
      (
        "f g(m: Map<number | string, number>, k) = m[k]\ng([\"a\": 1], true)",
        boolean,
      ),
      // By the narrower of two declared types.
      (
        "let all: [number | string] = [1]\nf g(xs: [number], x) = xs.push(x)\ng(all, \"q\")",
        "expected `number`, found `string`",
      ),
      // What another variable is declared to hold isn't what this one is.
      (
        "f g(xs: [number]) {\nlet b: [number | string] = xs\nxs.push(\"q\")\n}",
        "expected `number`, found `string`",
      ),
      (
        "for x in [[1], [2]] {\nlet b: [number | string] = x\nx.push(\"q\")\n}",
        "expected `i32`, found `string`",
      ),
    ] {
      let found = errors(code);
      assert!(
        !found.is_empty() && found.iter().all(|e| e.ends_with(refused)),
        "{}: {:?}",
        code,
        found
      );
    }
  }

  /// A body checked for an array declared to hold more isn't taken for one that isn't, of the
  /// same type, whichever is first.
  #[test]
  fn a_call_goes_by_its_own_array() {
    let start = "f g(xs, x) = xs.push(x)\nlet wide: [number | string] = [1]\nlet known = [1]\n";
    fine(&format!("{start}g(wide, \"q\")"));
    for calls in [
      "g(wide, \"q\")\ng(known, \"q\")",
      "g(known, \"q\")\ng(wide, \"q\")",
    ] {
      assert_eq!(errors(&format!("{start}{calls}")).len(), 1, "{}", calls);
    }
  }

  #[test]
  fn known_values_still_fold() {
    let value = |code: &str| {
      let root = Root::cast(parse(code).syntax()).unwrap();
      let mut tycheck = crate::checker(hir::lower(root));
      tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
      let value = tycheck.ty_db.definition("x").expect("x").value();
      tycheck.ty_db.expr(value).ty().to_string()
    };
    let all = "let all: [number | string] = [1, 2]\n";
    assert_eq!(value(&format!("{all}let x = all[1]")), value("let x = 2"));
    assert_eq!(
      value(&format!("{all}let x = all.push(\"q\")[2]")),
      value("let x = \"q\"")
    );
    assert_eq!(
      value(&format!("{all}let x = all.length()")),
      value("let x = 2")
    );
  }
}

mod known_arrays {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn messages(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .map(|d| d.message.clone())
      .collect()
  }

  #[test]
  fn through_a_variable() {
    let t = check("f big(x) = x > 10\nlet xs = [3, 12, 40]\nlet total = for x in xs |0| |acc, i| acc + x\nlet some = xs.any(big)\nlet every = xs.all(big)\nlet found = xs.find(big)");
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
    assert_eq!(display(&t, "total"), "55");
    assert_eq!(display(&t, "some"), "true");
    assert_eq!(display(&t, "every"), "false");
    assert_eq!(display(&t, "found"), "Option::Some<i32>");
  }

  #[test]
  fn through_a_parameter() {
    let t = check("f big(x) = x > 10\nf total(ys) = for y in ys |0| |acc, i| acc + y\nf some(ys) = ys.any(big)\nlet xs = [3, 12, 40]\nlet a = total(xs)\nlet b = some(xs)\nlet c = some([1, 2])");
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
    assert_eq!(display(&t, "a"), "55");
    assert_eq!(display(&t, "b"), "true");
    assert_eq!(display(&t, "c"), "false");
  }

  #[test]
  fn an_array_whose_elements_arent_known_isnt() {
    let t = check("f total(ys: [number]) = for y in ys |0| |acc, i| acc + y\nf mixed(n: number) {\n  let xs = [n, 1]\n  for x in xs |0| |acc, i| acc + x\n}");
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
    assert_eq!(display(&t, "total"), "([number]) => number");
    assert_eq!(display(&t, "mixed"), "(number) => number");
  }

  #[test]
  fn an_element_doesnt_warn_about_what_the_loop_does() {
    // For `true`, `x == "a"` is always false; for the loop, it isn't.
    for code in [
      "f show(n) {\n  let xs = [n, \"a\", true]\n  for x in xs print(x == \"a\")\n}\nshow(1)",
      "f show(n) = for x in [n, \"a\", true] print(x == \"a\")\nshow(1)",
    ] {
      let root = Root::cast(parse(code).syntax()).unwrap();
      let mut t = crate::checker(hir::lower(root));
      t.infer_with_modules(
        None,
        Some(&duckstruct_std::globals_for_backend(
          duckstruct_std::Backend::Js,
        )),
        Some(&duckstruct_std::external_signatures_for_backend(
          duckstruct_std::Backend::Js,
        )),
        Some(duckstruct_std::PRIMITIVE_METHODS),
      );
      assert!(messages(&t).is_empty(), "{}: {:?}", code, messages(&t));
    }
  }
}

mod for_patterns {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message.clone())
      .collect()
  }

  #[test]
  fn a_loop_over_a_constant_array_is_worked_out_through_its_pattern() {
    let t = check("let total = for { x, y } in [{ x: 1, y: 2 }, { x: 3, y: 4 }] where x > 1 |0| |acc, i| acc + x * y\nlet firsts = for [a, ...rest] in [[1, 2], [5]] |0| |acc, i| acc + a + rest.length()\nlet n = for { p: [q] } in [{ p: [7] }] |0| |acc, i| acc + q");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "total"), "12");
    assert_eq!(display(&t, "firsts"), "7");
    assert_eq!(display(&t, "n"), "7");
  }

  #[test]
  fn a_pattern_learns_a_parameters_fields() {
    let t = check("f area(boxes) = for { w, h } in boxes |0| |acc, i| acc + w * h\nlet a = area([{ w: 2, h: 3 }, { w: 1, h: 1 }])");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "7");
  }

  #[test]
  fn a_missing_field_is_one_error_though_where_and_body_both_read_it() {
    let t = check("let ps = [{ x: 1 }]\nfor { x, z } in ps where z > 0 { x }");
    assert_eq!(errors(&t), ["the destructured value has no field `z`"]);
    let t = check("f g(ps: [{ x: number }]) = for { x, z } in ps { x }");
    assert_eq!(errors(&t), ["the destructured value has no field `z`"]);
  }

  #[test]
  fn a_for_pattern_cant_test_values() {
    let t = check("for { x: 1, y } in [{ x: 1, y: 2 }] { y }");
    assert_eq!(errors(&t), ["a `for` pattern can't test values"]);
    let t = check("for [a, b] in [1, 2] { a }");
    assert_eq!(errors(&t), ["cannot destructure an `i32` as an array"]);
  }
}

mod maps {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn ty(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().written().to_string())
      .unwrap_or_default()
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message.clone())
      .collect()
  }

  fn types(code: &str, expected: &[(&str, &str)]) {
    let t = check(code);
    assert!(errors(&t).is_empty(), "{}: {:?}", code, errors(&t));
    for (name, written) in expected {
      assert_eq!(ty(&t, name), *written, "`{}` in {}", name, code);
    }
  }

  #[test]
  fn a_literal_has_the_types_of_its_entries() {
    types(
      "let a = [\"x\": 1, \"y\": 2]\nlet b = [1: \"x\", \"y\": true]\nlet c = [:]\nlet d: Map<string, number> = [:]",
      &[
        ("a", "Map<string, i32>"),
        ("b", "Map<i32 | string, string | boolean>"),
        ("c", "[:]"),
        ("d", "Map<string, number>"),
      ],
    );
  }

  #[test]
  fn whats_in_one_is_not_worked_out() {
    types(
      "let m = [\"x\": 1]\nlet a = m[\"x\"]\nlet b = m.length()\nlet c = m.has(\"x\")\nlet d = m.get(\"x\")\nlet e = m.keys()\nlet g = m.entries()",
      &[
        ("a", "i32"),
        ("b", "i32"),
        ("c", "boolean"),
        ("d", "Option<i32>"),
        ("e", "[string]"),
        ("g", "[{ key: string, value: i32 }]"),
      ],
    );
  }

  #[test]
  fn the_first_entry_decides_an_empty_ones_types() {
    types(
      "let a = [:].set(\"x\", 1)\nlet b = for w in \"a b\".split(\" \") |[:]| |acc| acc.set(w, acc.get_or(w, 0) + 1)\nlet c = [:].update(1, [], f(xs) = xs.push(\"a\"))",
      &[
        ("a", "Map<string, i32>"),
        ("b", "Map<string, i32>"),
        ("c", "Map<i32, [string]>"),
      ],
    );
    // In a loop's state, and one in a map.
    types(
      "let a = for x in [1, 2] |{ seen: [:] }| |s| { seen: s.seen.set(x, true) }\nlet b = while true |[:]| |m| if m.length() > 2 { break } else { m.set(m.length(), \"\") }\nlet c = for x in [1, 2] |[:]| |m| m.set(x, m.get_or(x, [:]).set(\"a\", x))",
      &[
        ("a", "{ seen: Map<i32, boolean> }"),
        ("b", "Map<i32, string>"),
        ("c", "Map<i32, Map<string, i32>>"),
      ],
    );
    assert_eq!(
      errors(&check(
        "let m: Map<string, number> = [:]\nlet n = m.set(1, 2)"
      )),
      ["this argument doesn't fit `set`'s first parameter"]
    );
  }

  /// `Option::None` first leaves room for an `Option::Some`.
  #[test]
  fn values_that_are_variants_are_of_the_enum() {
    types(
      "let a = [\"x\": Option::None].set(\"y\", Option::Some(1))",
      &[("a", "Map<string, Option<i32>>")],
    );
  }

  #[test]
  fn a_loop_goes_through_the_entries() {
    types(
      "let m = [\"x\": 1]\nlet a = for { key, value } in m { key + value }\nlet b = for e in m where e.value > 0 |0| |acc, i| acc + e.value * i",
      &[("a", "[string]"), ("b", "i32")],
    );
  }

  #[test]
  fn a_map_is_told_from_an_array_and_an_object() {
    types(
      "f g(x: Map<string, number> | [number] | { a: number }) = match x { Map m => m.length(), array a => a[0], object o => o.a }\nlet a = g([\"x\": 1])\nlet b = [:] is Map\nlet c = [:] is object",
      &[("a", "i32")],
    );
    let t = check("let b = [:] is Map\nlet c = [:] is object");
    assert_eq!(
      t.ty_db.definition_expr("b").map(|e| e.ty()),
      Some(Ty::Boolean(Some(true)))
    );
    assert_eq!(
      t.ty_db.definition_expr("c").map(|e| e.ty()),
      Some(Ty::Boolean(Some(false)))
    );
  }

  #[test]
  fn generic_functions_take_one_apart() {
    types(
      "f keys<K, V>(m: Map<K, V>): [K] = m.keys()\nlet a = keys([1: \"a\"])",
      &[("a", "[i32]")],
    );
  }

  #[test]
  fn enums_and_structs_of_keys_are_keys() {
    let decls = "enum Color { Red, Green, Other { name: string } }\nstruct Point { x: number, y: number }\nenum Tree { Leaf, Node { left: Tree } }\n";
    types(
      &format!("{decls}let a = [Color::Red: 1].set(Color::Other {{ name: \"x\" }}, 2)\nlet b = [Point {{ x: 1, y: 2 }}: Color::Red]\nlet c: Map<Tree, number> = [:]\nlet d = [Option::Some(1): 1]"),
      &[
        ("a", "Map<Color, i32>"),
        ("b", "Map<Point, Color>"),
        ("c", "Map<Tree, number>"),
        ("d", "Map<Option<i32>, i32>"),
      ],
    );
    let t = check("struct Box<T> { it: T }\nlet a = [Box { it: [1] }: 1]");
    assert_eq!(errors(&t), ["a `Box<[i32]>` can't be a map's key"]);
  }

  /// What's indexed with a key may be a map, until a call says.
  #[test]
  fn a_parameter_read_at_a_key_may_be_a_map() {
    types(
      "f g(m) = m[\"a\"] + 1\nlet a = g([\"a\": 1])",
      &[("a", "i32")],
    );
    assert_eq!(
      errors(&check("f g(m) = m[\"a\"]\nlet a = g([1])")),
      ["cannot index an array with a `string`"]
    );
  }

  /// A program's own `Map` is its own: literals, and the prelude's methods, are still maps.
  #[test]
  fn a_program_may_have_a_map_of_its_own() {
    types(
      "struct Map { n: number }\ntrait Sized { f size(self); }\nimpl Sized for Map { f size(self) = self.n }\nf g(m: Map) = m.n\nlet a = g(Map { n: 1 })\nlet b = Map { n: 2 }.size()\nlet c = [\"x\": 1].get(\"x\")",
      &[("a", "number"), ("b", "number"), ("c", "Option<i32>")],
    );
    assert!(!errors(&check(
      "struct Map { n: number }\ntrait Sized { f size(self); }\nimpl Sized for Map { f size(self) = self.n }\nlet a = [\"x\": 1].size()"
    ))
    .is_empty());
  }
}

mod indexing {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message.clone())
      .collect()
  }

  #[test]
  fn a_written_index_gives_that_elements_own_type() {
    let t = check("let pair = [1, \"one\"]\nlet a = pair[0]\nlet b = pair[1]\nlet c = [[1, 2], [3]][0][1]\nlet d = 10 % 4");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "1");
    assert_eq!(display(&t, "b"), "'one'");
    assert_eq!(display(&t, "c"), "2");
    assert_eq!(display(&t, "d"), "2");
  }

  #[test]
  fn an_index_not_known_gives_any_element() {
    let t = check("f at(xs: [number], i: number) = xs[i]\nf pick(i: number) = [1, \"one\"][i]");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "at"), "([number], number) => number");
    assert_eq!(display(&t, "pick"), "(number) => i32 | string");
  }

  #[test]
  fn a_written_index_is_checked_when_compiling() {
    for (code, error) in [
      (
        "[1, 2][2]",
        "index 2 is past the end of an array of 2 elements",
      ),
      ("[][0]", "index 0 is past the end of an array of 0 elements"),
      ("[1, 2][-1]", "index -1 is before the first element"),
      ("[1, 2][0.5]", "an index is an integer, not an `f64`"),
      ("[1, 2][\"a\"]", "cannot index an array with a `string`"),
      ("\"ab\"[0]", "cannot index a `string`"),
      ("let o = { a: 1 }\no[0]", "cannot index a `{ a: number }`"),
    ] {
      assert_eq!(errors(&check(code)), [error], "{}", code);
    }
  }

  #[test]
  fn get_gives_an_option() {
    let t = check("let xs = [10, 20, 30]\nlet a = xs.get(1)\nlet b = xs.get(3)\nf at(ys: [number], i: number) = ys.get(i)\nf pick(i: number) = [1, \"one\"].get(i)");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    // A written index in range gives `Some`, one out of range `None`; any other, either.
    assert_eq!(display(&t, "a"), "Option::Some<i32>");
    assert_eq!(display(&t, "b"), "Option::None");
    assert_eq!(
      display(&t, "at"),
      "([number], number) => Option::Some<number> | Option::None"
    );
    assert_eq!(
      display(&t, "pick"),
      "(number) => Option::Some<i32 | string> | Option::None"
    );
  }

  #[test]
  fn get_needs_a_number() {
    assert_eq!(
      errors(&check("[1, 2].get(\"a\")")),
      ["this argument doesn't fit `get`'s `i` parameter"]
    );
  }

  #[test]
  fn a_remainder_needs_two_numbers() {
    assert_eq!(
      errors(&check("\"a\" % 2")),
      ["cannot take the remainder of a `string` divided by a `number`"]
    );
  }
}

mod ranges {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message.clone())
      .collect()
  }

  #[test]
  fn a_short_range_with_known_ends_lists_its_numbers() {
    let t = check("let a = 0..3\nlet b = 1..=3\nlet total = for i in 1..=4 |0| |acc, k| acc + i");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "[0, 1, 2]");
    assert_eq!(display(&t, "b"), "[1, 2, 3]");
    assert_eq!(display(&t, "total"), "10");
  }

  #[test]
  fn a_long_empty_or_unknown_range_is_an_array_of_numbers() {
    let t = check("let a = 0..1000\nlet b = 3..3\nlet c = 5..1\nf r(n: number) = 0..n");
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "[i32]");
    assert_eq!(display(&t, "b"), "[i32]");
    assert_eq!(display(&t, "c"), "[i32]");
    assert_eq!(display(&t, "r"), "(number) => [number]");
  }

  #[test]
  fn a_ranges_ends_are_numbers() {
    assert_eq!(
      errors(&check("0..\"a\"")),
      ["a range's end must be an integer"]
    );
    assert_eq!(
      errors(&check("true..3")),
      ["a range's start must be an integer"]
    );
    assert_eq!(
      errors(&check("0.5..2")),
      ["a range's start must be an integer"]
    );
  }
}

mod interpolation {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .errors()
      .map(|d| d.message.clone())
      .collect()
  }

  #[test]
  fn known_text_booleans_and_whole_numbers_are_joined_when_compiling() {
    let t = check(
      r#"let name = "Ada"
let a = "hi ${name}, ${true}"
let b = "n: ${1}"
let c = "n: " + -2
let d = "n: ${1.5}"
let e = "n: ${-0}"
f g(x: number) = "x is ${x}""#,
    );
    assert!(errors(&t).is_empty(), "{:?}", errors(&t));
    assert_eq!(display(&t, "a"), "'hi Ada, true'");
    assert_eq!(display(&t, "b"), "'n: 1'");
    assert_eq!(display(&t, "c"), "'n: -2'");
    // The program writes a float. (An integer `-0` is `0`.)
    assert_eq!(display(&t, "d"), "string");
    assert_eq!(display(&t, "e"), "'n: 0'");
    assert_eq!(display(&t, "g"), "(number) => string");
  }

  #[test]
  fn only_strings_numbers_and_booleans_go_in_a_string() {
    assert_eq!(
      errors(&check(r#""${[1]}""#)),
      ["cannot put a `[i32]` in a string"]
    );
    assert_eq!(
      errors(&check(r#""${ {a: 1} }""#)),
      ["cannot put a `{ a: number }` in a string"]
    );
  }
}

mod infinity {
  use super::*;

  #[test]
  fn infinity_and_nan_display_as_javascript_writes_them() {
    let root =
      Root::cast(parse("let a = 1.0 / 0\nlet b = -1.0 / 0\nlet c = 0.0 / 0").syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer();
    let display = |name: &str| {
      tycheck
        .ty_db
        .definition_expr(name)
        .unwrap()
        .ty()
        .to_string()
    };
    assert_eq!(display("a"), "Infinity");
    assert_eq!(display("b"), "-Infinity");
    assert_eq!(display("c"), "NaN");
  }
}

mod optional_parameters {
  use super::*;

  fn errors(code: &str) -> Vec<String> {
    let t = tycheck(code);
    t.diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  const FOO: &str = "f foo(x, y = 2, z = 3) = [x, y, z]\n";

  fn foo(call: &str) -> Vec<String> {
    errors(&format!("{FOO}let a = {call}"))
  }

  #[test]
  fn arguments_go_to_the_parameters_they_name() {
    for (call, gives) in [
      ("foo(1)", [1.0, 2.0, 3.0]),
      ("foo(1, 5)", [1.0, 5.0, 3.0]),
      ("foo(1, z=5)", [1.0, 2.0, 5.0]),
      ("foo(1, z=5, y=4)", [1.0, 4.0, 5.0]),
      ("foo(z=5, x=4)", [4.0, 2.0, 5.0]),
    ] {
      let t = tycheck(&format!("{FOO}let a = {call}"));
      let elements = gives.iter().map(|n| Ty::int(*n as i128)).collect();
      expect_type_for_definition(&t, "a", Ty::array_elements(elements));
    }
  }

  /// Also of a method that's called in an impl of its type, before it's been checked.
  #[test]
  fn a_methods_go_to_the_parameters_they_name_in_its_impl() {
    let of = |call: &str| {
      errors(&format!(
        "struct Note {{ own: string }}\nimpl Note {{\n  f first(self): string = {call}\n  \
         f lines(self, before: string, after: string = \"\"): string = before + self.own + after\n}}\n\
         impl Note {{ f last(self, by: string): string = by }}"
      ))
    };
    for call in [
      "self.lines(before=\"a\")",
      "self.lines(after=\"b\", before=\"a\")",
      "Note { own: \"\" }.lines(\"a\", after=\"b\")",
      "self.last(by=\"a\")",
    ] {
      assert_eq!(of(call), Vec::<String>::new(), "{call}");
    }
    assert_eq!(
      of("self.lines(\"a\", behind=\"b\")"),
      ["method `lines` of `Note` has no parameter `behind`"]
    );
    assert_eq!(
      of("self.lines(after=\"b\")"),
      ["method `lines` of `Note` isn't given `before`"]
    );
  }

  #[test]
  fn arguments_that_dont_fit_the_parameters() {
    assert_eq!(foo("foo()"), ["`foo` isn't given `x`"]);
    assert_eq!(foo("foo(y=1)"), ["`foo` isn't given `x`"]);
    assert_eq!(
      foo("foo(1, 2, 3, 4)"),
      ["`foo` takes 1 to 3 arguments but 4 were given"]
    );
    assert_eq!(foo("foo(1, w=2)"), ["`foo` has no parameter `w`"]);
    assert_eq!(foo("foo(1, x=2)"), ["`x` is given twice"]);
    assert_eq!(foo("foo(1, y=2, y=3)"), ["`y` is given twice"]);
    assert_eq!(
      foo("foo(x=1, 2)"),
      ["an argument without a name comes after one with a name"]
    );
    // Without names or defaults, as ever.
    assert_eq!(
      errors("f g(a, b) = a\ng(1)"),
      ["`g` takes 2 arguments but 1 was given"]
    );
  }

  #[test]
  fn an_argument_given_by_name_is_checked_where_its_written() {
    let code = "f g(a: number, b: string) = a\ng(b=1, a=2)";
    let t = tycheck(code);
    let items = t.diagnostics.items();
    assert_eq!(items.len(), 1);
    assert_eq!(
      items[0].message(),
      "this argument doesn't fit `g`'s `b` parameter"
    );
    assert_eq!(&code[items[0].span], "1");
  }

  /// Held by a name or passed on, a function is given all its arguments, in order.
  #[test]
  fn a_function_thats_a_value_has_no_defaults_or_names() {
    assert_eq!(
      foo("{ let g = foo\n g(1) }"),
      ["`foo` takes 3 arguments but 1 was given"]
    );
    assert_eq!(foo("{ let g = foo\n g(1, 2, 3) }"), Vec::<String>::new());
    assert_eq!(
      errors("f ap(h) = h(x=1)"),
      ["this call can't take arguments by name"]
    );
    assert_eq!(
      errors("let g = f(a = 1) = a"),
      ["only a function defined by name can have defaults"]
    );
  }

  #[test]
  fn a_defaults_names_are_the_functions() {
    let limit = "let limit = 5\nf g(n = limit) = n\n";
    let t = tycheck(&format!(
      "{limit}f h(limit: string) = g()\nlet a = h(\"x\")"
    ));
    expect_type_for_definition(&t, "a", Ty::int(5));
    // Another parameter isn't one of them, though one outside has its name.
    assert_eq!(
      errors("let a = 1\nf g(a, b = a) = b\ng(1)"),
      ["the default of `b` can't use `a`"]
    );
    assert_eq!(
      errors("f g(a, b = f(a) = a) = b(a)\ng(1)"),
      Vec::<String>::new()
    );
  }

  #[test]
  fn a_default_is_checked_where_its_written() {
    let wrong = ["the default of `a` has the wrong type"];
    assert_eq!(errors("f g(a: number = \"x\") = a"), wrong);
    assert_eq!(errors("f g(a: number = \"x\") = a\ng()\ng()"), wrong);
    assert_eq!(
      errors("f g(a = nope) = a\ng()"),
      ["cannot find `nope` in this scope"]
    );
  }

  #[test]
  fn functions_calling_themselves_or_later_ones() {
    let t = tycheck(
      "f sum(n, acc = 0) = if n == 0 { acc } else { sum(n - 1, acc=acc + n) }\nlet a = sum(4)\nf early(n) = later(b=n)\nf later(a = 10, b) = a - b\nlet b = early(1)",
    );
    expect_type_for_definition(&t, "a", Ty::int(10));
    expect_type_for_definition(&t, "b", Ty::int(9));
  }

  /// A method's names and defaults are its trait's, whatever an impl calls its parameters.
  #[test]
  fn a_methods_are_its_traits() {
    let code = |call: &str| {
      errors(&format!(
        "trait T {{ f m(self, a: number, b: number = 1): number }}\nstruct S {{ x: number }}\nimpl T for S {{ f m(self, p, q) = p + q }}\nlet s = S {{ x: 1 }}\nf go(t: T) = t.m(b=1, a=2)\n{call}"
      ))
    };
    assert_eq!(code("s.m(1) + s.m(b=2, a=1) + go(s)"), Vec::<String>::new());
    assert_eq!(code("s.m()"), ["method `m` of `T` isn't given `a`"]);
    assert_eq!(code("s.m(p=1)"), ["method `m` of `T` has no parameter `p`"]);
    assert_eq!(
      errors("trait T { f m(self, a): number }\nimpl T for number { f m(self, a = 1) = a }"),
      ["a method's defaults are its trait's"]
    );
  }
}

mod struct_defaults {
  use super::*;

  fn errors(code: &str) -> Vec<String> {
    let t = tycheck(code);
    t.diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  #[test]
  fn a_field_with_a_default_can_be_left_out() {
    let t = tycheck("struct S { a: number = 1 + 2, b: string }\nlet x = S { b: \"q\" }.a");
    expect_type_for_definition(&t, "x", Ty::number_value(3.0));
    assert_eq!(
      errors("struct S { a: number = 1, b: string }\nlet x = S { a: 2 }"),
      ["missing field `b` in `S`"]
    );
  }

  #[test]
  fn a_defaults_names_are_the_structs() {
    // The parameter `n` is a string; the default's `n` isn't that one.
    assert_eq!(
      errors("let n = 5\nstruct S { a: number = n }\nf make(n: string) = S {}\nmake(\"x\").a"),
      Vec::<String>::new()
    );
  }

  #[test]
  fn a_default_is_checked_where_its_written() {
    // Once, whether or not a literal uses it.
    assert_eq!(
      errors("struct S { a: number = \"x\" }"),
      ["the default of `a` has the wrong type"]
    );
    assert_eq!(
      errors("struct S { a: number = \"x\" }\nlet s = S {}\nlet t = S {}"),
      ["the default of `a` has the wrong type"]
    );
  }

  #[test]
  fn a_generic_structs_parameters_come_from_its_defaults_too() {
    let code = |ty: &str| {
      format!("struct Box<T> {{ item: T = 1, all: [T] = [] }}\nlet b: Box<{ty}> = Box {{}}")
    };
    assert_eq!(errors(&code("number")), Vec::<String>::new());
    assert_eq!(
      errors(&code("string")),
      ["the value of `b` doesn't match its declared type"]
    );
  }
}

mod struct_bases {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn messages(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .map(|e| e.message().to_string())
      .collect()
  }

  fn with(rest: &str) -> TyCheck {
    check(&format!(
      "struct P {{ x: number, y: string, z: number = 0 }}\n\
       struct Q {{ x: number, y: string, z: number }}\n\
       struct Pair<A, B> {{ first: A, second: B }}\n\
       enum E {{ A {{ n: number, m: number }}, B {{ n: number }} }}\n\
       let p = P {{ x: 1, y: \"a\", z: 5 }}\n{rest}"
    ))
  }

  #[test]
  fn fields_left_out_are_its_own() {
    // (`z` from it too, and not the default.)
    let t = with("let q = P { ...p, x: 2 }\nlet xyz = (q.x, q.y, q.z)");
    assert_eq!(messages(&t), Vec::<String>::new());
    assert_eq!(display(&t, "xyz"), "(2, 'a', 5)");
    let t = with("let q = Pair { ...Pair { first: 1, second: true }, first: \"s\" }\nlet r: Pair<string, boolean> = q");
    assert_eq!(messages(&t), Vec::<String>::new());
  }

  #[test]
  fn it_has_to_be_that_struct() {
    for fine in [
      "f go(p: P): P = P { ...p, x: p.x + 1 }",
      "f go(p) = P { ...p, x: 1 }\nlet r = go(p)",
      "f go(e: E): E = match e { E::A => E::A { ...e, n: 2 }, E::B => E::B { ...e } }",
      "f go(e: E): E = if e is E::A { E::A { ...e, n: 2 } } else { e }",
    ] {
      assert_eq!(messages(&with(fine)), Vec::<String>::new(), "{}", fine);
    }
    for refused in [
      "let q = P { ...Q { x: 1, y: \"\", z: 1 }, x: 2 }",
      "let q = P { ...{ x: 1, y: \"\", z: 1 }, x: 2 }",
      "let q = P { ...5, x: 2 }",
      "f go(p) = P { ...p, x: 1 }\nlet r = go(Q { x: 1, y: \"\", z: 1 })",
      "f go(e: E): E = E::A { ...e, n: 2 }",
      "f go(e: E): E = match e { E::A => E::B { ...e }, E::B => e }",
    ] {
      let said = messages(&with(refused));
      assert!(
        said.len() == 1 && said[0].contains("can only come from"),
        "{}: {:?}",
        refused,
        said
      );
    }
  }

  #[test]
  fn written_fields_are_checked_as_ever() {
    for (literal, said) in [
      ("P { ...p, w: 1 }", "has no field `w`"),
      ("P { ...p, x: true }", "field `x` of `P` has the wrong type"),
      ("P { ...nothing, x: 1 }", "cannot find `nothing`"),
      ("Nothing { ...p }", "cannot find struct `Nothing`"),
    ] {
      let found = messages(&with(&format!("let q = {literal}")));
      assert!(
        found.len() == 1 && found[0].contains(said),
        "{}: {:?}",
        literal,
        found
      );
    }
  }

  #[test]
  fn an_object_has_its_bases_fields() {
    for (code, ty) in [
      (
        "let q = { ...{ x: 1, y: 2 }, x: \"s\" }",
        "{ y: 2, x: 's' }",
      ),
      ("let q = { ...{ x: 1 }, w: true }", "{ x: 1, w: true }"),
      ("let q = { ...p, w: 1 }", "{ x: 1, y: 'a', z: 5, w: 1 }"),
      (
        "f go(o) = { ...o, w: 1 }\nlet q = go({ x: 1 })",
        "{ x: 1, w: 1 }",
      ),
      (
        "f go(o: { x: number }) = { ...o, w: 1 }\nlet q = go({ x: 1, y: 2 })",
        "{ x: 1, y: 2, w: 1 }",
      ),
      ("f go(p: P) = { ...p, w: 1 }\nlet q = go(p).z", "5"),
      (
        "f go(e: E) = match e { E::A => { ...e, w: 1 }, E::B => { ...e, m: 1, w: 1 } }\n\
         let q = go(E::B { n: 1 }).m",
        "1",
      ),
    ] {
      let t = with(code);
      assert_eq!(messages(&t), Vec::<String>::new(), "{}", code);
      assert_eq!(display(&t, "q"), ty, "{}", code);
    }
  }

  #[test]
  fn an_objects_base_has_to_have_fields_that_are_known() {
    let fields = "only an object or a struct has fields to give";
    let same = "this may not have the same fields each time";
    for (code, said) in [
      ("let q = { ...5, x: 1 }", fields),
      ("let q = { ...[p], x: 1 }", fields),
      ("let q = { ...[\"a\": 1], x: 1 }", fields),
      ("let q = { ...(1, 2), x: 1 }", fields),
      ("f go(o) = { ...o, x: 1 }\nlet q = go(5)", fields),
      ("f go(e: E) = { ...e, x: 1 }", same),
      ("let q = { ...nothing, x: 1 }", "cannot find `nothing`"),
      ("let q = { ...p, x: 1 }.w", "has no field `w`"),
      (
        "f go(o) = { ...o, x: 1 }\nlet q = go({ y: 1 }).w",
        "has no field `w`",
      ),
      (
        "f go(o: { x: number }) = { ...o, y: 1 }.w",
        "has no field `w`",
      ),
    ] {
      let found = messages(&with(code));
      assert!(
        found.len() == 1 && found[0].contains(said),
        "{}: {:?}",
        code,
        found
      );
    }
  }
}

/// A function declared to return a type, of parameters that don't all have one: what it gives is
/// known at each call.
mod declared_results_at_calls {
  use super::*;

  fn messages(code: &str) -> Vec<String> {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    let all = tycheck.diagnostics.items().iter();
    all.map(|e| e.message().to_string()).collect()
  }

  #[test]
  fn they_are_checked() {
    for fine in [
      "f go(p): number = p\nlet r = go(3)\nlet s = go(3.5)",
      "f go(p): i64 = p\nlet r = go(3)",
      "f go(p): { x: number } = { ...p, y: 1 }\nlet r = go({ x: 1 })",
      "struct P { x: number }\nf go(p): P = p\nlet r = go(P { x: 1 })",
      "f go(p): Option<number> = p\nlet r = go(Option::None)\nlet s = go(Option::Some(1))",
      "f go(p): [string] = p\nlet r = go([])\nlet s = go([\"a\"])",
      "f go(p): number = if p > 0 { p + go(p - 1) } else { 0 }\nlet r = go(4)",
      "f twice(g): number = g(g(2))\nlet r = twice(f(x: number) = x + 1)",
      "trait T { f t(self): number; }\nstruct P { x: number }\nimpl T for P { f t(self) = 1 }\n\
       f go(p): T = p\nlet r = go(P { x: 1 })",
    ] {
      assert_eq!(messages(fine), Vec::<String>::new(), "{}", fine);
    }
    for wrong in [
      "f go(p): number = p\nlet r = go(\"s\")",
      "f go(p): { x: number } = { x: p.x }\nlet r = go({ x: \"s\" })",
      "f go(p): { x: number } = p\nlet r = go({ z: 1 })",
      "struct P { x: number }\nf go(p): P = p\nlet r = go({ x: 1 })",
      "f twice(g): number = g(2)\nlet r = twice(f(x: number) = \"a\")",
    ] {
      assert_eq!(
        messages(wrong),
        [format!(
          "`{}` returns the wrong type here",
          if wrong.contains("twice") {
            "twice"
          } else {
            "go"
          }
        )],
        "{}",
        wrong
      );
    }
    // Said once, where the body has it wrong whatever it's given.
    assert_eq!(
      messages("f go(p): number = { p; \"s\" }\nlet r = go(1)\nlet s = go(2)"),
      ["`go` returns the wrong type"]
    );
  }

  #[test]
  fn a_field_that_what_a_call_gives_lacks() {
    for (code, count) in [
      ("f show(p) = p\nlet r = show({ y: 2 }).z", 1),
      ("f show(p) = p\nlet r = show({ y: 2 }).y", 0),
      ("f show(p: { y: number }) = p\nlet r = show({ y: 2 }).z", 1),
      (
        "f show(p: { y: number }) = p\nlet r = show({ y: 2, z: 1 }).z",
        0,
      ),
      (
        "f show(p: { y: number }) = p\nf go(q) = show(q).z\nlet r = go({ y: 2, z: 1 })",
        0,
      ),
      ("f show(p) = { a: p }\nlet r = show({ y: 2 }).a.z", 1),
    ] {
      let found = messages(code);
      assert_eq!(found.len(), count, "{}: {:?}", code, found);
      assert!(
        found.iter().all(|m| m.contains("has no field `z`")),
        "{:?}",
        found
      );
    }
  }
}

mod opaque_structs {
  use super::*;

  /// A module as the standard library writes one: its `Ticket` is opaque.
  const SHOP: &str = "pub opaque struct Ticket { id: number }\n\
    pub f issue(id: number) = Ticket { id }\n\
    pub f number_of(t: Ticket) = t.id\n\
    pub f same(a: Ticket, b: Ticket) = match a { Ticket { id } => id == b.id }\n\
    pub trait Show { f show(self): string; }\n\
    impl Show for Ticket { f show(self) = \"ticket \" + self.id }\n\
    trait Own { f next(self): number; }\n\
    impl Own for Ticket { f next(self) = self.id + 1 }\n\
    pub struct Plain { n: number }\n\
    impl Own for Plain { f next(self) = self.n + 1 }";

  fn root(source: &str) -> Root {
    let parse = parse(source);
    assert!(parse.errors.is_empty(), "{:?}", parse.errors);
    Root::cast(parse.syntax()).unwrap()
  }

  /// `program` checked with `SHOP` linked in as the module `shop`. (Linking lets a
  /// module declare `opaque struct`s; the compiler links only the standard library's
  /// unchecked, as a program's own modules are checked on their own first.)
  fn errors(program: &str) -> Vec<String> {
    let module = hir::Module {
      name: "shop".to_string(),
      root: root(SHOP),
      imports: hir::Imports::default(),
    };
    let (db, problems) = hir::link(root(program), &hir::Imports::default(), vec![module]);
    assert!(problems.is_empty(), "{:?}", problems);
    let mut tycheck = crate::checker(db);
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect()
  }

  #[test]
  fn its_modules_functions_make_and_read_one() {
    assert_eq!(
      errors(
        "use shop::{ issue, number_of, same }\n\
         let t = issue(3)\n\
         let n: number = number_of(t)\n\
         let s: boolean = same(t, issue(3))\n\
         let e = t == issue(4)\n\
         let k = t is shop::Ticket"
      ),
      Vec::<String>::new()
    );
  }

  #[test]
  fn an_object_cant_have_its_fields() {
    for code in [
      "use shop::{ issue }\nlet o = { ...issue(3), x: 1 }",
      "use shop::{ issue }\nf go(t) = { ...t, x: 1 }\nlet o = go(issue(3))",
    ] {
      let found = errors(code);
      assert_eq!(found.len(), 1, "{}: {:?}", code, found);
      assert!(
        found[0].contains("`Ticket`'s fields can't be read here"),
        "{:?}",
        found
      );
    }
  }

  #[test]
  fn its_modules_trait_methods_work_on_one() {
    assert_eq!(
      errors("use shop::{ issue, Show }\nlet s: string = issue(2).show()"),
      Vec::<String>::new()
    );
  }

  #[test]
  fn its_modules_own_traits_come_with_it() {
    // `Own` isn't imported, or even public: its methods are `Ticket`'s own.
    assert_eq!(
      errors("use shop::{ issue }\nlet n: number = issue(2).next()"),
      Vec::<String>::new()
    );
    // Not so for a struct that isn't opaque.
    assert_eq!(
      errors("use shop::{ Plain }\nlet n = Plain { n: 1 }.next()"),
      vec!["`next` comes from trait `Own`, which isn't in scope"]
    );
  }

  #[test]
  fn a_program_cant_make_one() {
    assert_eq!(
      errors("use shop::{ Ticket }\nlet t = Ticket { id: 1 }"),
      vec!["a `Ticket` can't be made here"]
    );
    assert_eq!(
      errors("use shop\nlet t = shop::Ticket { id: 1 }"),
      vec!["a `Ticket` can't be made here"]
    );
  }

  #[test]
  fn a_program_cant_read_its_fields() {
    assert_eq!(
      errors("use shop::{ issue }\nlet n = issue(1).id"),
      vec!["a `Ticket`'s fields can't be read here"]
    );
    // Nor take it apart.
    assert_eq!(
      errors("use shop::{ issue, Ticket }\nlet n = match issue(1) { Ticket { id } => id }"),
      vec!["a `Ticket`'s fields can't be read here"]
    );
  }

  #[test]
  fn a_parameter_annotated_with_it_still_cant_be_read() {
    assert_eq!(
      errors("use shop::{ issue, Ticket }\nf peek(t: Ticket) = t.id\nlet n = peek(issue(1))"),
      vec!["a `Ticket`'s fields can't be read here"]
    );
  }

  /// Its own module, the program here, makes one and reads it.
  #[test]
  fn a_program_can_declare_one() {
    let mut tycheck = crate::checker(hir::lower(root(
      "opaque struct S { n: number }\nlet s = S { n: 1 }\nlet n = s.n",
    )));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    let errors: Vec<String> = tycheck
      .diagnostics
      .items()
      .iter()
      .filter(|d| d.is_error())
      .map(|d| d.message().to_string())
      .collect();
    assert_eq!(errors, Vec::<String>::new());
  }
}

/// A closure's names are what they are where it's made: the innermost of each, be it a
/// parameter or a definition.
mod closure_shadowing {
  use super::*;

  fn text(value: &str) -> Ty {
    Ty::String(Some(value.into()))
  }

  fn number(value: f64) -> Ty {
    Ty::int(value as i128)
  }

  fn expect(code: &str, ty: Ty) {
    expect_type_for_definition(&tycheck(code), "r", ty);
  }

  const G: &str = "f g(x) {\n let h = f() = x\n h()\n}\n";

  #[test]
  fn a_parameter_wins_over_an_outer_let() {
    expect(&format!("let x = 1\n{G}let r = g(\"a\")"), text("a"));
  }

  #[test]
  fn a_parameter_wins_over_an_outer_function() {
    let g = "f g(x) {\n let h = f() = x + 1\n h()\n}\n";
    expect(&format!("f x() = 1\n{g}let r = g(8)"), number(9.0));
  }

  /// These were errors: the outer `let` isn't a function, or an object with that field.
  #[test]
  fn a_parameter_is_used_as_what_it_is() {
    let call = "let op = 1\nf g(op) {\n let h = f(n) = op(n)\n h(2)\n}\n";
    expect(&format!("{call}let r = g(f(n) = n + 1)"), number(3.0));
    let field = "let p = { b: 1 }\nf g(p) {\n let h = f() = p.a\n h()\n}\n";
    expect(&format!("{field}let r = g({{ a: 2 }})"), number(2.0));
  }

  #[test]
  fn a_let_wins_over_an_outer_parameter() {
    let g = "f g(x) {\n let x = \"b\"\n let h = f() = x\n h()\n}\n";
    expect(&format!("{g}let r = g(1)"), text("b"));
    expect(&format!("let x = 2\n{g}let r = g(1)"), text("b"));
  }

  /// A closure made before the `let` has the parameter, as does the `let`'s own value.
  #[test]
  fn a_let_over_a_parameter_leaves_earlier_closures_alone() {
    let g = "f g(x) {\n\
      let before = f() = x\n\
      let x = x + 1\n\
      let after = f() = x\n\
      before() * 10 + after()\n\
      }\n";
    expect(&format!("let x = 100\n{g}let r = g(2)"), number(23.0));
  }

  #[test]
  fn nested_closures_have_the_innermost_of_each_name() {
    let source = "let x = 1\nlet y = 2\n\
      f g(x) {\n\
      let h = f() {\n\
      let k = f(y) {\n\
      let m = f() = x * 100 + y\n\
      let x = 7\n\
      let n = f() = x * 100 + y\n\
      m() * 1000 + n()\n\
      }\n\
      k(5)\n\
      }\n\
      h()\n\
      }\n\
      let r = g(3)";
    expect(source, number(305705.0));
  }

  #[test]
  fn a_parameter_wins_over_a_let_of_the_function_around_it() {
    let source = "f g(x) {\n\
      let x = 2\n\
      let h = f(x) {\n let k = f() = x\n k()\n }\n\
      let i = f() = x\n\
      h(3) * 10 + i()\n\
      }\n\
      let r = g(1)";
    expect(source, number(32.0));
  }

  #[test]
  fn a_returned_closure_keeps_its_parameter() {
    let source = "let x = 1\nf g(x) = f() = x\nlet h = g(\"a\")\nlet r = h()";
    expect(source, text("a"));
  }

  #[test]
  fn a_callers_names_are_not_the_called_functions() {
    let local = "f main() {\n let x = 7\n g(\"a\")\n}\nlet r = main()";
    expect(&format!("{G}{local}"), text("a"));
    let param = "f main(x) {\n g(\"a\")\n}\nlet r = main(7)";
    expect(&format!("{G}{param}"), text("a"));
    // Where the types differ, it was an error.
    let add = "f g(x) {\n let h = f() = x * 2\n h()\n}\n";
    let other = "f main() {\n let x = \"no\"\n g(4)\n}\nlet r = main()";
    expect(&format!("{add}{other}"), number(8.0));
  }
}

/// A function's body means by a name the function its block defines further down, or the
/// function itself, whatever else is called that further out or where it's called from.
mod later_function_names {
  use super::*;

  fn expect(code: &str, value: f64) {
    expect_type_for_definition(&tycheck(code), "r", Ty::int(value as i128));
  }

  const G: &str = "f g() {\n f a() = later()\n f later() = 2\n a()\n}\n";

  #[test]
  fn a_later_function_wins_over_an_outer_one() {
    expect(&format!("f later() = 1\n{G}let r = g()"), 2.0);
    expect(&format!("let later = \"no\"\n{G}let r = g()"), 2.0);
    expect(&format!("{G}f later() = 1\nlet r = g()"), 2.0);
  }

  #[test]
  fn a_later_function_wins_over_a_parameter_around_it() {
    let g = G.replace("g()", "g(later)");
    expect(&format!("{g}let r = g(1)"), 2.0);
  }

  #[test]
  fn a_later_function_wins_over_the_callers_names() {
    let g = "f g(x) = later(x)\nf later(x) = x + 1\n";
    let local = "f main() {\n let later = \"no\"\n let r = g(1)\n r\n}\nlet r = main()";
    expect(&format!("{g}{local}"), 2.0);
    let param = "f main(later) = g(1)\nlet r = main(\"no\")";
    expect(&format!("{g}{param}"), 2.0);
    // Through a closure made in the called body, and as a value.
    let closure = "f g(x) {\n let h = f() = later(x)\n h()\n}\nf later(x) = x + 1\n";
    expect(&format!("{closure}{local}"), 2.0);
    let value = "f g(x) {\n let k = later\n k(x)\n}\nf later(x) = x + 1\n";
    expect(&format!("{value}{local}"), 2.0);
  }

  /// One held by a `let` too, whose own value still has what it shadows.
  #[test]
  fn a_later_function_can_be_a_let() {
    let g = G.replace("f later()", "let later = f()");
    expect(&format!("f later() = 1\n{g}let r = g()"), 2.0);
    let g = "f g() {\n f a() = later()\n let later = f() = later() + 10\n a()\n}\n";
    expect(&format!("f later() = 1\n{g}let r = g()"), 11.0);
    expect(&format!("{g}f later() = 1\nlet r = g()"), 11.0);
  }

  #[test]
  fn a_returned_closure_keeps_a_later_function() {
    let g = "f g() {\n f a() = later()\n f later() = 2\n a\n}\n";
    expect(&format!("f later() = 1\n{g}let h = g()\nlet r = h()"), 2.0);
  }

  #[test]
  fn a_block_checked_again_has_later_functions_of_its_own() {
    let g = "f g(n) {\n f a() = later()\n f later() = n + 1\n a()\n}\n";
    expect(&format!("{g}let r = g(1) * 10 + g(2)"), 23.0);
  }

  /// So too in a function called by one that has the name: it's the caller's that isn't
  /// the function's to see.
  #[test]
  fn a_let_in_a_called_body_has_what_it_shadows_there() {
    let s = "f s(q) {\n let p = q\n f r() {\n let p = f() = 8 + p\n p()\n }\n r()\n}\n";
    expect(&format!("{s}f main(p) = s(1)\nlet r = main(\"no\")"), 9.0);
  }

  /// Code that runs before the definition has what's around the block, and functions made
  /// before it's defined again have the first.
  #[test]
  fn a_function_in_a_block_starts_where_it_is_defined() {
    let g = "f g() {\n let a = later()\n f later() = 2\n a * 10 + later()\n}\n";
    expect(&format!("f later() = 1\n{g}let r = g()"), 12.0);
    let g = "f g() {\n f a() = later()\n f later() = 1\n f later() = 2\n a() * 10 + later()\n}\n";
    expect(&format!("{g}let r = g()"), 12.0);
  }

  /// A function's messages name it as it's written.
  #[test]
  fn a_message_has_the_written_name_of_a_function_that_shadows() {
    let checked = tycheck("f later(x) = x\nf g() {\n f later(x) = x\n later(1, 2)\n}");
    let errors: Vec<_> = checked
      .diagnostics
      .items()
      .iter()
      .map(|d| d.message())
      .collect();
    assert_eq!(errors, ["`later` takes 1 argument but 2 were given"]);
  }

  const FACT: &str = "f fact(n) = if n == 0 { 1 } else { n * fact(n - 1) }\n";

  #[test]
  fn recursion_is_to_the_function_itself() {
    let inner = format!("f g() {{\n{FACT}fact(3)\n}}\n");
    expect(&format!("f fact(n) = 100\n{inner}let r = g()"), 6.0);
    expect(&format!("{inner}f fact(n) = 100\nlet r = g()"), 6.0);
    let main = "f main(fact) = fact3()\nf fact3() = fact(3)\nlet r = main(\"no\")";
    expect(&format!("{FACT}{main}"), 6.0);
    // From a closure in it, and held by a `let`.
    let down = "f down(n) {\n let h = f() = if n == 0 { 0 } else { down(n - 1) + 1 }\n h()\n}\n";
    let inner = format!("f g() {{\n{down}down(3)\n}}\n");
    expect(&format!("f down(n) = 50\n{inner}let r = g()"), 3.0);
    let held = FACT.replace("f fact(n)", "let fact = f(n)");
    let held = format!("f g() {{\n{held}fact(3)\n}}\nf main(fact) = g()\n");
    expect(&format!("{held}let r = main(\"no\")"), 6.0);
  }

  #[test]
  fn mutual_recursion_is_between_the_functions_of_the_block() {
    let both = "f even(n) = if n == 0 { 1 } else { odd(n - 1) }\n\
      f odd(n) = if n == 0 { 0 } else { even(n - 1) }\n";
    let inner = format!("f g() {{\n{both}even(4) * 10 + even(3)\n}}\n");
    let outer = "f even(n) = 7\nf odd(n) = 8\n";
    expect(&format!("{outer}{inner}let r = g()"), 10.0);
    let main = "f main(odd) {\n let even = \"no\"\n go()\n}\n";
    let go = "f go() = even(4) * 10 + even(3)\n";
    expect(&format!("{both}{go}{main}let r = main(1)"), 10.0);
  }

  /// A function given to another that has one of the same name in its closure.
  #[test]
  fn a_function_argument_is_the_callers() {
    let main = "f main() {\n f later(x) = x + 1\n apply(later)\n}\nlet r = main()";
    let apply = "f apply(h) = h(1)\n";
    let later = "f later(x) = x + 100\n";
    expect(&format!("{apply}{later}{main}"), 2.0);
    expect(&format!("{later}{apply}{main}"), 2.0);
  }

  /// Not the outer one, which isn't what it'll call later.
  #[test]
  fn a_call_that_comes_to_a_function_before_its_definition_is_an_error() {
    let g = "f g() {\n f a() = later()\n let r = a()\n f later() = 2\n r\n}\n";
    let checked = tycheck(&format!("f later() = 1\n{g}let r = g()"));
    let errors: Vec<_> = checked
      .diagnostics
      .items()
      .iter()
      .map(|d| d.message())
      .collect();
    assert!(
      !errors.is_empty()
        && errors
          .iter()
          .all(|t| *t == "`later` is used before its definition"),
      "{:?}",
      errors
    );
  }
}

mod bitwise {
  use super::*;
  use tycheck::typed_hir::{Num, NumTy};

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn errors(code: &str) -> Vec<String> {
    check(code)
      .diagnostics
      .errors()
      .map(|d| d.message().to_string())
      .collect()
  }

  #[test]
  fn known_values_are_worked_out_in_their_type() {
    let tycheck = check(
      "let a = 0b1100u8 & 0b1010u8\n\
       let b = 0xf0u8 | 0x0f\n\
       let c = 0xffu8 ^ 0x0f\n\
       let d = ~0u8\n\
       let e = 0x81u8 << 1\n\
       let g = -16i32 >> 2u8\n\
       let h = 0xf0u8 >> 4i64\n\
       let i = 1 << 40\n\
       let j = ~0\n\
       let k = -0x80i8",
    );
    let errors: Vec<String> = tycheck
      .diagnostics
      .errors()
      .map(|d| d.message().to_string())
      .collect();
    assert_eq!(errors, Vec::<String>::new());
    let ty = |name: &str| tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    let u8_value = |n| Some(Ty::num_value(NumTy::U8, Num::Int(n)));
    assert_eq!(ty("a"), u8_value(0b1000));
    assert_eq!(ty("b"), u8_value(0xff));
    assert_eq!(ty("c"), u8_value(0xf0));
    assert_eq!(ty("d"), u8_value(255));
    assert_eq!(ty("e"), u8_value(2));
    assert_eq!(ty("g"), Some(Ty::num_value(NumTy::I32, Num::Int(-4))));
    assert_eq!(ty("h"), u8_value(0x0f));
    assert_eq!(ty("i"), Some(Ty::int(1 << 40)));
    assert_eq!(ty("j"), Some(Ty::int(-1)));
    assert_eq!(ty("k"), Some(Ty::num_value(NumTy::I8, Num::Int(-128))));
  }

  #[test]
  fn a_shift_takes_the_left_sides_type() {
    let tycheck = check("f g(x: u16, n: u8) = x << n\nlet a = g(1u16, 3u8)\nf h(n: i64) = 1 << n");
    let errors: Vec<String> = tycheck
      .diagnostics
      .errors()
      .map(|d| d.message().to_string())
      .collect();
    assert_eq!(errors, Vec::<String>::new());
    let ty = |name: &str| tycheck.ty_db.definition_expr(name).map(|e| e.ty());
    assert_eq!(ty("a"), Some(Ty::num_value(NumTy::U16, Num::Int(8))));
  }

  #[test]
  fn they_need_integers() {
    assert_eq!(errors("let a = 1.5 & 2.0"), vec!["`&` needs integers"]);
    assert_eq!(errors("f g(x: number) = x | 1"), vec!["`|` needs integers"]);
    assert_eq!(errors("f g(x: f64) = x << 1"), vec!["`<<` needs integers"]);
    assert_eq!(
      errors("f g(x: i32) = x >> 1.0"),
      vec!["`>>` needs integers"]
    );
    assert_eq!(errors("f g(x: f32) = ~x"), vec!["`~` needs integers"]);
    assert_eq!(
      errors("let a = ~\"x\""),
      vec!["cannot flip the bits of a `string`"]
    );
    assert_eq!(
      errors("let a = \"a\" ^ \"b\""),
      vec!["cannot apply `^` to a `string` and a `string`"]
    );
    assert_eq!(
      errors("let a = 1i32 & 2u8"),
      vec!["`i32` and `u8` don't mix"]
    );
  }

  #[test]
  fn a_known_shift_amount_is_checked() {
    assert_eq!(errors("let a = 1u8 << 8"), vec!["cannot shift by 8"]);
    assert_eq!(errors("f g(x: i32) = x >> -1"), vec!["cannot shift by -1"]);
    assert_eq!(errors("let a = 1 << 64"), vec!["cannot shift by 64"]);
    assert_eq!(errors("let a = 1i64 << 63"), Vec::<String>::new());
  }

  #[test]
  fn a_literal_in_a_generic_struct_is_the_type_asked_for() {
    let pair = "struct P<T> { x: T }\n";
    let ok = [
      "let a: P<f32> = P { x: 1 }",
      "let a: P<P<u8>> = P { x: P { x: 3 } }",
      "f g(p: P<u16>) = p.x\nlet a = g(P { x: 1 })",
    ];
    for program in ok {
      assert_eq!(errors(&format!("{pair}{program}")), Vec::<String>::new());
    }
    assert_eq!(
      errors(&format!("{pair}let a: P<u8> = P {{ x: 300 }}")),
      vec!["`300` doesn't fit in a `u8`"]
    );
    // One that's an `i32` already isn't a literal.
    let named = errors(&format!("{pair}let n = 1i32\nlet a: P<u8> = P {{ x: n }}"));
    assert_eq!(named.len(), 1, "{named:?}");
  }

  #[test]
  fn literals_in_joined_arrays_are_one_arrays() {
    let of = "f g(xs: [u8], ys: [i64]) = ";
    for sum in ["[1] + xs", "xs + [255]", "[1] + ys + [2]", "[1] + [2] + ys"] {
      assert_eq!(errors(&format!("{of}{sum}")), Vec::<String>::new(), "{sum}");
    }
    for sum in ["[300] + xs", "xs + [300]", "[1] + [300] + xs"] {
      let doesnt = vec!["`300` doesn't fit in a `u8`"];
      assert_eq!(errors(&format!("{of}{sum}")), doesnt, "{sum}");
    }
    // They're the type they're put together with, and not an `i32`.
    let kept = "f g(xs: [u8]): [u8] = [1] + xs";
    assert_eq!(errors(kept), Vec::<String>::new());
    assert_eq!(
      errors("f g(ys: [i64]): i64 = ([1] + ys)[0]"),
      Vec::<String>::new()
    );
  }

  #[test]
  fn literals_in_branches_are_the_type_of_the_others() {
    let none = Vec::<String>::new();
    for body in [
      "if n > 5 { 1 } else if n > 4 { 2 } else { x }",
      "if n > 5 { x } else if n > 4 { 1 } else { 2 }",
      "match n { 5 => 1, 6 => 2, _ => x }",
      "match n { 5 => x, _ => if n > 7 { 1 } else { 2 } }",
      "(if n > 5 { [1] } else if n > 4 { [2] } else { [x] })[0]",
      "(match n { 5 => [1], _ => [x, x] })[0]",
    ] {
      let whole = format!("f g(n: i32, x: i64): i64 = {body}");
      assert_eq!(errors(&whole), none, "{body}");
    }
    // One with a type written keeps it, and so do all of them beside numbers of two types.
    let apart = vec!["`i32` and `i64` don't mix"];
    let written = "f g(n: i32, x: i64): i64 = if n > 5 { 1 as i32 } else if n > 4 { 2 } else { x }";
    assert_eq!(errors(written), apart);
    let two = "f g(n: i32, x: i64): i64 = if n > 5 { 1 } else if n > 4 { n } else { x }";
    assert_eq!(errors(two), apart);
  }

  #[test]
  fn folds_from_literals_are_the_type_of_what_is_added() {
    let none = Vec::<String>::new();
    let of = "f g(ys: [i64]): [i64] = ";
    for body in [
      "for y in ys |[0]| |all| all + [y]",
      "for y in ys |[0]| |all| ys + all",
      "while all.length() < 9 |[0]| |all| all + ys",
    ] {
      assert_eq!(errors(&format!("{of}{body}")), none, "{body}");
    }
    // One error for one mistake.
    assert_eq!(
      errors(&format!("{of}for y in ys |[0i32]| |all| all + [y]")),
      vec!["`i32` and `i64` don't mix"]
    );
    assert_eq!(
      errors(&format!(
        "{of}while all.length() < 9 |[0i32]| |all| all + ys"
      )),
      vec!["`i32` and `i64` don't mix"]
    );
  }

  #[test]
  fn numbers_in_a_union_dont_mix_either() {
    let of = "f g(r: i32 | i64, n: i32, x: i64) { ";
    for (sum, found) in [
      ("r + x", "`i32` and `i64` don't mix"),
      ("n * r", "`i32` and `i64` don't mix"),
      ("r + 1", "`i32` and `i64` don't mix"),
      ("1 & r", "`i32` and `i64` don't mix"),
      ("r + 0.5", "`i64` and `f64` don't mix"),
    ] {
      assert_eq!(errors(&format!("{of}{sum} }}")), vec![found], "{sum}");
    }
    for same in ["r == x", "r < x", "r as i64 + x", "r + r"] {
      assert_eq!(
        errors(&format!("{of}{same} }}")),
        Vec::<String>::new(),
        "{same}"
      );
    }
  }

  #[test]
  fn numbers_of_two_types_dont_mix_in_a_value() {
    let of = "struct P<T> { a: T, b: T }
f g(c: boolean, n: i32, x: i64, d: f64, ns: [i32], xs: [i64]) = ";
    for (value, a, b) in [
      ("[n, x]", "i32", "i64"),
      ("[x, n]", "i64", "i32"),
      ("[n, d]", "i32", "f64"),
      ("[n, 0.5]", "i32", "f64"),
      ("[n, \"a\", x]", "i32", "i64"),
      ("ns + xs", "i32", "i64"),
      ("[ns, xs]", "i32", "i64"),
      ("[(n, 1), (x, 2)]", "i32", "i64"),
      ("[{ a: n }, { a: x }]", "i32", "i64"),
      ("if c { [{ a: n }] } else { [{ a: x }] }", "i32", "i64"),
      ("[\"a\": n, \"b\": x]", "i32", "i64"),
      ("[n: 1, x: 2]", "i32", "i64"),
      ("[Option::Some(n), Option::Some(x)]", "i32", "i64"),
      ("P { a: n, b: x }", "i32", "i64"),
      ("if c { n } else { x }", "i32", "i64"),
      ("if c { ns } else { xs }", "i32", "i64"),
      ("match n { 1 => d, _ => x }", "f64", "i64"),
      ("for i in 0..9 |ns| |all| all + [d]", "i32", "f64"),
      (
        "for i in 0..9 |n| |a| if a > 5 { break x } else { a }",
        "i32",
        "i64",
      ),
      // Declaring what it's of doesn't make it hold both.
      (
        "{ let v: i32 | i64 = if c { n } else { x }; v }",
        "i32",
        "i64",
      ),
    ] {
      let found = vec![format!("`{a}` and `{b}` don't mix")];
      assert_eq!(errors(&format!("{of}{value}")), found, "{value}");
    }
    // `number` is any, held as an `f64`, and a value with a trait is of any type.
    for value in [
      "{ let v: [number] = [n, x, d]; v }",
      "{ let v: number = if c { n } else { x }; v }",
      "{ let v: Map<string, number> = [\"a\": n, \"b\": d]; v }",
      "{ f all(v: [number]) = v.length(); all([n, 0.5]) }",
      "[n as i64, x]",
      "(n, x)",
      "{ a: n, b: x }",
      "[n: x]",
      "[1, x, 2]",
      "[Option::Some(1), Option::Some(x)]",
      "P { a: 1, b: x }",
      "if n > 5 { 0.5 } else if n > 4 { 1 } else { 2 }",
      "match n { 5 => 0.5, 6 => 1, _ => 2 }",
      "[0, 0.5, \"a\"]",
      "for i in 0..9 |[Option::Some(0)]| |all| all + [Option::Some(x)]",
      "for i in 0..9 |[[0]]| |all| all + [xs]",
    ] {
      let none = Vec::<String>::new();
      let found = errors(&format!("{of}{value}"));
      assert_eq!(found, none, "{value}");
    }
    // Each call says what a parameter is, and a test of its type which branch it takes.
    let pair = "f pair(a, b) = [a, b]\n";
    assert_eq!(errors(&format!("{pair}pair(1i32, 2i32)")).len(), 0);
    assert_eq!(errors(&format!("{pair}pair(1i32, 2i64)")).len(), 1);
    let by_type = "f bits(x) = if x is f64 { 64i64 } else { 32i32 }\n";
    assert_eq!(errors(&format!("{by_type}bits(0.5)")).len(), 0);
  }

  #[test]
  fn literals_given_to_functions_are_what_they_meet() {
    let of = "f add(a, b) = a + b
f same(a, b) { let sum = a + b
  a }
f with(by, x) = by(1, x)
f g(n: i32, x: i64, y: u8) = ";
    let none = Vec::<String>::new();
    for value in [
      "add(1, x) + x",
      "add(x, 1) + x",
      "add(1, y) + y",
      "same(1, x) + x",
      "with(add, x) + x",
      "[add(1, x), x]",
    ] {
      assert_eq!(errors(&format!("{of}{value}")), none, "{value}");
    }
    assert_eq!(
      errors(&format!("{of}same(1, x) + n")),
      vec!["`i64` and `i32` don't mix"]
    );
    assert_eq!(errors(&format!("{of}add(300, y)")).len(), 1);
  }

  #[test]
  fn a_field_of_each_object_or_tuple_of_a_union_can_be_read() {
    let none = Vec::<String>::new();
    for reads in [
      "f g(o: { a: i32 } | { a: f64 }) = o.a",
      "f g(o: { a: i32 } | { a: string, b: i32 }) = o.a",
      "f g(o: (i32, i32) | (string, i32, i32)) = o.0",
    ] {
      assert_eq!(errors(reads), none, "{reads}");
    }
    for reads in [
      "f g(o: { a: i32 } | { a: string, b: i32 }) = o.b",
      "f g(o: (i32, i32) | (string, i32, i32)) = o.2",
      "f g(o: { a: i32 } | string) = o.a",
    ] {
      assert_eq!(errors(reads).len(), 1, "{reads}");
    }
  }

  #[test]
  fn arrays_of_two_types_joined_are_of_either() {
    let none = Vec::<String>::new();
    for result in ["[string]", "[i32]"] {
      let sum = format!("f g(ns: [i32], ss: [string]): {result} = ns + ss");
      assert_eq!(errors(&sum).len(), 1, "{result}");
    }
    let either = "f g(ns: [i32], ss: [string]): [i32 | string] = ns + ss";
    assert_eq!(errors(either), none);
    assert_eq!(
      errors("f g(n: i32, ys: [i64]): [i64] = [n] + ys"),
      vec!["`i32` and `i64` don't mix"]
    );
  }

  #[test]
  fn radix_literals_are_checked() {
    assert_eq!(errors("let a = 0b102"), vec!["this isn't a `0b` number"]);
    assert_eq!(errors("let a = 0x1f32"), Vec::<String>::new());
    assert_eq!(errors("let a = 0b1f32"), vec!["this isn't a `0b` number"]);
    assert_eq!(
      errors("let a = 0x100u8"),
      vec!["this number doesn't fit in a `u8`"]
    );
  }
}

/// The prelude's sequence operators on arrays whose elements are known: the checker works
/// their results out, as it does `find`'s and `sort_by`'s.
mod sequence_operators {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  fn messages(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .items()
      .iter()
      .map(|d| d.message.clone())
      .collect()
  }

  #[test]
  fn known_results() {
    let t = check(
      "let xs = [3, 12, 40]\n\
       let n = xs.count(f(x) = x > 10)\n\
       let head = xs.first()\n\
       let none = [].last()\n\
       let big = xs.max_by(f(x) = x)\n\
       let pairs = xs.enumerate()\n\
       let flat = [[1], [2, 3]].flatten()",
    );
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
    assert_eq!(display(&t, "n"), "2");
    assert_eq!(display(&t, "head"), "Option::Some<i32>");
    assert_eq!(display(&t, "none"), "Option::None");
    assert_eq!(display(&t, "big"), "Option::Some<i32>");
    assert_eq!(display(&t, "pairs"), "[(0, 3), (1, 12), (2, 40)]");
    assert_eq!(display(&t, "flat"), "[1, 2, 3]");
  }

  #[test]
  fn chunks_and_windows() {
    let t = check(
      "let c = [1, 2, 3].chunks(2)\n\
       let w = [1, 2, 3].windows(2)\n\
       let none = [1, 2].windows(3)\n\
       f runs(xs: [string], n: i32) = xs.chunks(n)",
    );
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
    assert_eq!(display(&t, "c"), "[[1, 2], [3]]");
    assert_eq!(display(&t, "w"), "[[1, 2], [2, 3]]");
    assert_eq!(display(&t, "none"), "[]");
    assert_eq!(display(&t, "runs"), "([string], i32) => [[string]]");
  }

  #[test]
  fn element_types_of_unknown_arrays() {
    let t = check(
      "f pairs(xs: [string], ns: [f64]) = xs.zip(ns)\n\
       f groups(xs: [string]) = xs.group_by(f(x) = x.length())\n\
       f ends(xs: [string]) = xs.first()",
    );
    assert!(messages(&t).is_empty(), "{:?}", messages(&t));
    assert_eq!(display(&t, "pairs"), "([string], [f64]) => [(string, f64)]");
    assert_eq!(display(&t, "groups"), "([string]) => Map<i32, [string]>");
    assert_eq!(
      display(&t, "ends"),
      "([string]) => Option::None | Option::Some<string>"
    );
  }
}

/// The prelude's `Set`: the types the checker gives its methods (it doesn't work out a
/// known set's contents, which are a map's keys), and what it says about a mistake.
mod sets {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn display(tycheck: &TyCheck, name: &str) -> String {
    tycheck
      .ty_db
      .definition_expr(name)
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  #[test]
  fn method_types() {
    let t = check(
      "let s = [1, 2, 2].to_set()\n\
       let n = s.length()\n\
       let yes = s.has(2)\n\
       let same = s == [2, 1].to_set()\n\
       let xs = s.union([3].to_set()).to_array()",
    );
    let errors: Vec<String> = t.diagnostics.errors().map(|d| d.message.clone()).collect();
    assert!(errors.is_empty(), "{:?}", errors);
    let got: Vec<String> = ["s", "n", "yes", "same", "xs"]
      .iter()
      .map(|n| display(&t, n))
      .collect();
    assert_eq!(got, ["Set<i32>", "i32", "boolean", "boolean", "[i32]"]);
  }

  #[test]
  fn a_missing_method_lists_the_sets_and_not_its_map() {
    let t = check("f g(s: Set<i32>) = s.contains(1)");
    let help: Vec<String> = t
      .diagnostics
      .errors()
      .flat_map(|d| d.help.clone())
      .collect();
    assert_eq!(
      help,
      ["`Set` has the methods `add`, `difference`, `has`, `intersect`, `is_subset`, `length`, `remove`, `to_array`, `union`"]
    );
  }

  #[test]
  fn its_elements_must_be_keys() {
    let t = check("let s = [f(x) = x].to_set()");
    let codes: Vec<String> = t.diagnostics.errors().map(|d| d.code.to_string()).collect();
    assert_eq!(codes, ["type::map_key"]);
  }
}

/// Programs that used to compile and go wrong when run: what's now known of them, and
/// what still compiles. (How their errors read is in `tests/error_messages.rs`.)
mod unsound_cases {
  use super::*;

  fn check(code: &str) -> TyCheck {
    let root = Root::cast(parse(code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    tycheck
  }

  fn errors(tycheck: &TyCheck) -> Vec<String> {
    tycheck
      .diagnostics
      .errors()
      .map(|d| format!("{}: {}", d.code, d.message))
      .collect()
  }

  fn ret_of(tycheck: &TyCheck, name: &str) -> String {
    match tycheck.ty_db.definition_expr(name).map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => ret.written().to_string(),
      other => panic!("`{}` isn't a function: {:?}", name, other),
    }
  }

  #[test]
  fn an_argument_must_have_the_field_of_a_field_its_parameter_reads() {
    let t = check(
      "f city(user) = user.address.city\n\
       let c = city({ address: { town: \"Pond\" } })",
    );
    assert_eq!(
      errors(&t),
      ["type::argument: `city`'s `user` parameter needs `.address.city`"]
    );
  }

  #[test]
  fn fields_of_a_field_are_learned_together() {
    // Both are needed, whichever was read first; an argument with both fits, as does a
    // struct whose field is a struct with them.
    let t = check(
      "struct Address { town: string, city: string }\n\
       struct User { address: Address }\n\
       f place(user) = user.address.town + user.address.city\n\
       let a = place({ address: { town: \"Pond\", city: \"Lake\" } })\n\
       let b = place(User { address: Address { town: \"Pond\", city: \"Lake\" } })\n\
       let c = place({ address: { city: \"Lake\" } })",
    );
    assert_eq!(
      errors(&t),
      ["type::argument: `place`'s `user` parameter needs `.address.town`"]
    );
  }

  #[test]
  fn a_method_called_on_a_field_isnt_a_field_of_an_object() {
    // `user.name.trim()` doesn't make `user.name` an object with a `trim`: it's a string's.
    let t = check(
      "f tidy(user) = user.name.trim()\n\
       let a = tidy({ name: \" Mallard \" })",
    );
    assert_eq!(errors(&t), Vec::<String>::new());
  }

  #[test]
  fn an_object_literals_field_of_a_field_must_be_there() {
    let t = check(
      "let user = { address: { town: \"Pond\" } }\n\
       let a = user.address\n\
       let town = a.town\n\
       let city = user.address.city",
    );
    assert_eq!(
      errors(&t),
      ["type::unknown_field: `{ town: string }` has no field `city`"]
    );
  }

  #[test]
  fn an_if_around_a_call_to_itself_gives_what_its_other_branch_does() {
    let t = check(
      "f walk(n) { if n == 0 { \"done\" } else { walk(n - 1) } }\n\
       f count(n) { if n == 0 { 0 } else { 1 + count(n - 1) } }\n\
       f either(n) { if n == 0 { \"done\" } else { if n == 1 { 1 } else { either(n - 2) } } }",
    );
    assert_eq!(errors(&t), Vec::<String>::new());
    assert_eq!(ret_of(&t, "walk"), "string");
    assert_eq!(ret_of(&t, "count"), "number");
    assert_eq!(ret_of(&t, "either"), "string | i32");
  }

  #[test]
  fn a_recursive_result_is_checked_where_its_used() {
    let t = check(
      "f walk(n) { if n == 0 { \"done\" } else { walk(n - 1) } }\n\
       f g(n: number) = walk(n).size",
    );
    assert_eq!(
      errors(&t),
      ["type::unknown_field: `string` has no field or method `size`"]
    );
  }

  #[test]
  fn an_if_with_a_branch_unknown_for_another_reason_is_unknown() {
    // `p` may be anything: the other branch's type isn't the `if`'s.
    let t = check("f pick(n, p) { if n == 0 { \"done\" } else { pick(n - 1, p); p } }");
    assert_eq!(errors(&t), Vec::<String>::new());
    match t.ty_db.definition_expr("pick").map(|e| e.ty()) {
      Some(Ty::Function { ret: Some(ret), .. }) => assert_eq!(*ret, Ty::Generic),
      other => panic!("unexpected type: {:?}", other),
    }
  }

  #[test]
  fn objects_with_different_fields_are_a_union() {
    let t = check(
      "f g(n: number) {\n\
         let order = if n > 0 { { price: 1, qty: 2 } } else { { price: 3 } }\n\
         order.price\n\
       }\n\
       f h(n: number) = if n > 0 { { price: 1, qty: 2 } } else { { price: 3 } }\n\
       f same(n: number) = if n > 0 { { price: 1 } } else { { price: 3 } }",
    );
    assert_eq!(errors(&t), Vec::<String>::new());
    assert_eq!(ret_of(&t, "g"), "i32");
    assert_eq!(ret_of(&t, "h"), "{ price: i32, qty: i32 } | { price: i32 }");
    assert_eq!(ret_of(&t, "same"), "{ price: i32 }");
  }

  #[test]
  fn a_field_only_one_shape_has_is_an_error() {
    let t = check(
      "f g(n: number) {\n\
         let order = if n > 0 { { price: 1, qty: 2 } } else { { price: 3 } }\n\
         order.qty\n\
       }",
    );
    assert_eq!(
      errors(&t),
      ["type::unknown_field: `{ price: i32, qty: i32 } | { price: i32 }` has no field or method `qty`"]
    );
  }

  const SHAPES: &str = "struct Circle { radius: number, name: string }\n\
                        struct Square { side: number, name: string }\n\
                        trait Area { f area(self): number }\n\
                        impl Area for Circle { f area(self) = self.radius * self.radius * 3 }\n\
                        impl Area for Square { f area(self) = self.side * self.side }\n\
                        f shape(n: number) = if n > 0 { Circle { radius: 1, name: \"c\" } } else { Square { side: 2, name: \"s\" } }\n";

  #[test]
  fn a_field_of_an_inferred_union_must_be_on_every_member() {
    let t = check(&format!("{}f g(n: number) = shape(n).radius", SHAPES));
    assert_eq!(
      errors(&t),
      ["type::unknown_field: `Circle | Square` has no field or method `radius`"]
    );
    // As for a parameter declared with the union.
    let t = check(&format!("{}f g(s: Circle | Square) = s.radius", SHAPES));
    assert_eq!(
      errors(&t),
      ["type::unknown_field: `Circle | Square` has no field or method `radius`"]
    );
  }

  #[test]
  fn what_every_member_of_a_union_has_can_be_used() {
    let t = check(&format!(
      "{}f name(n: number) = shape(n).name\n\
       f area(n: number) = shape(n).area()\n\
       f radius(n: number) {{\n\
         let s = shape(n)\n\
         if s is Circle {{ s.radius }} else {{ 0 }}\n\
       }}",
      SHAPES
    ));
    assert_eq!(errors(&t), Vec::<String>::new());
    assert_eq!(ret_of(&t, "name"), "string");
  }

  #[test]
  fn an_operator_on_a_union_needs_every_member_to_fit() {
    let t = check(
      "f g(n: number) {\n\
         let v = if n > 0 { 1 } else { \"one\" }\n\
         v / 2\n\
       }",
    );
    assert_eq!(
      errors(&t),
      ["type::operand: cannot divide an `i32 | string` by a `number`"]
    );
  }
}

/// A method of a parameter without a type, called several times (`v.get(1) - v.get(0)`).
mod learned_methods {
  use super::*;

  fn errors(code: &str) -> Vec<String> {
    let code = format!(
      "struct P {{ a: i32 }}\n\
       impl P {{\n\
         f get(self, i: i32): i32 = self.a + i\n\
         f say(self, s: string): string = s\n\
         f pick(self, b: boolean): boolean = b\n\
         f first(self, xs: [i32]): i32 = xs[0]\n\
         f any(self, x: i32 | string): i32 = 1\n\
       }}\n{}",
      code
    );
    let root = Root::cast(parse(&code).syntax()).unwrap();
    let mut t = crate::checker(hir::lower(root));
    t.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    t.diagnostics
      .errors()
      .map(|e| {
        let label = e.label.clone().unwrap_or_default();
        format!("{}: {} ({})", e.code, e.message(), label)
      })
      .collect()
  }

  #[test]
  fn each_call_gives_what_it_likes() {
    for calls in [
      "v.get(1) - v.get(0)",
      "v.say(\"a\") + v.say(\"b\")",
      "v.pick(true) && v.pick(false)",
      "v.first([1]) + v.first([2, 3])",
      "v.any(1) + v.any(\"x\")",
      "v.get(1) + v.get(0) + v.get(1)",
    ] {
      let code = format!("f g(v) = {calls}\ng(P {{ a: 3 }})");
      assert_eq!(errors(&code), Vec::<String>::new(), "{}", calls);
    }
  }

  #[test]
  fn what_the_method_takes_is_still_checked() {
    let wrong = errors("f g(v) = v.get(1) - v.get(\"x\")\ng(P { a: 3 })");
    assert_eq!(wrong.len(), 1, "{:?}", wrong);
    assert!(
      wrong[0].ends_with("(expected `i32`, found `string`)"),
      "{:?}",
      wrong
    );
    let count = errors("f g(v) = v.fetch(1) - v.fetch(0, 1)");
    assert_eq!(count.len(), 1, "{:?}", count);
    assert!(count[0].contains("with 2 arguments here, but with 1 before"));
  }
}

/// What `self` is in an impl.
mod self_type {
  use super::*;

  fn errors(code: &str) -> Vec<String> {
    let checked = tycheck(code);
    let errors = checked.diagnostics.errors();
    errors.map(|e| e.message().to_string()).collect()
  }

  #[test]
  fn it_is_one_of_the_type() {
    for body in [
      "f same(self): Bag = if self.n == 0 { self } else { Bag { n: 1 } }",
      "f twice(self): Bag = self.more().more()\n  f more(self): Bag = Bag { n: self.n + 1 }",
      "f twice(self) = self.later(1)\n}\nimpl Bag {\n  f later(self, by: i32, of: i32 = 2) = self.n + by * of",
    ] {
      let code = format!("struct Bag {{ n: i32 }}\nimpl Bag {{\n  {body}\n}}");
      assert_eq!(errors(&code), Vec::<String>::new(), "{body}");
    }
  }

  #[test]
  fn what_it_does_not_have_is_an_error_before_any_call() {
    let of = |body: &str| errors(&format!("struct Bag {{ n: i32 }}\nimpl Bag {{ {body} }}"));
    assert_eq!(
      of("f a(self): string = self.n"),
      ["`a` returns the wrong type"]
    );
    assert_eq!(of("f a(self) = self.m"), ["struct `Bag` has no field `m`"]);
    assert_eq!(
      of("f a(self) = self.b(1)\n f b(self) = self.n"),
      ["`Bag` has no method `b`"]
    );
  }

  /// `Box` alone doesn't say which: it's worked out in each call.
  #[test]
  fn a_generic_types_is_worked_out() {
    let code = "struct Box<T> { v: T }\nimpl Box { f same(self) = if true { self } else { Box { v: self.v } } }\n\
                let s: string = Box { v: \"a\" }.same().v\nlet n: number = Box { v: 1 }.same().v";
    assert_eq!(errors(code), Vec::<String>::new());
  }

  #[test]
  fn a_programs_own_task_is_the_one_meant() {
    let code =
      "struct Task { id: i32 }\nlet xs: [Task] = [Task { id: 1 }]\nf id(t: Task): i32 = t.id";
    assert_eq!(errors(code), Vec::<String>::new());
  }
}

/// Two functions further down that call each other: what one gives is what it's written to, while the other
/// is checked for what's above them.
#[test]
fn functions_that_call_each_other_give_the_tasks_they_say() {
  let code = "f ok(n: i32): Result<i32, string> = if n > 0 { Result::Ok(n) } else { Result::Err(\"low\") }\n\
    f wait(n: i32): Task<i32> = wait(n)\n\
    f gather(n: i32): Task<Result<i32, string>> {\n  let first = into(n, 0).await?\n  let later = f(k: i32): Task<Result<i32, string>> { within(n, 1).await? + k }\n  within(n, 1).await? + later(first).await?\n}\n\
    f within(n: i32, depth: i32): Task<Result<i32, string>> { into(n, depth + 1).await? }\n\
    f into(n: i32, depth: i32): Task<Result<i32, string>> { let a = ok(wait(n).await)?; if depth > 3 { a } else { within(n, depth).await? + 1 } }";
  let root = Root::cast(parse(code).syntax()).unwrap();
  let mut tycheck = crate::checker(hir::lower(root));
  tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
  let items = tycheck.diagnostics.items();
  assert!(items.is_empty(), "{:?}", items);
}

/// A function that returns what it returns itself in something more each time: how deep that goes is up
/// to the program when it runs, so its type has no end.
mod endless_results {
  use super::*;

  const OK: &str = "f ok(n: i32): Result<i32, string> = if n > 0 { Result::Ok(n) } else { Result::Err(\"low\") }\n\
                    f wait(n: i32): Task<i32> { sleep(1).await; n }\n";

  /// The errors in `code`: each one's message, and its help.
  fn errors(code: &str) -> Vec<(String, String)> {
    let code = format!("f sleep(n: number): Task<_> = sleep(n)\n{}{}", OK, code);
    let root = Root::cast(parse(&code).syntax()).unwrap();
    let mut tycheck = crate::checker(hir::lower(root));
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    let items = tycheck.diagnostics.items();
    let errors = items.iter().filter(|d| d.is_error());
    errors
      .map(|d| (d.message().to_string(), d.help.join(" ")))
      .collect()
  }

  #[test]
  fn what_wraps_itself_is_an_error() {
    let method = "enum E { A { n: i32 }, B { of: E } }\ntrait T { f w(self) }\nimpl T for E { f w(self) = match self { E::A { n } => [n], E::B { of } => [of.w()] } }";
    for code in [
      "f w(n: i32) = if n > 2 { [w(n - 1)] } else { [n] }",
      "f w(n: i32) = if n > 2 { (n, w(n - 1)) } else { (n, 0) }",
      "f w(n: i32) = if n > 2 { Option::Some(w(n - 1)) } else { Option::None }",
      "f w(n: i32) = if n > 2 { { of: Option::Some(w(n - 1)) } } else { { of: Option::None } }",
      "struct Node<T> { of: T }\nf w(n: i32) = if n > 2 { Node { of: w(n - 1) } } else { Node { of: n } }",
      "f w(n: i32) = if n > 2 { [v(n - 1)] } else { [n] }\nf v(n: i32) = if n > 2 { [w(n - 1)] } else { [n] }",
      method,
    ] {
      let found = errors(code);
      assert_eq!(found.len(), 1, "{}: {:?}", code, found);
      assert_eq!(found[0].0, "what `w` returns has a type with no end");
      assert!(found[0].1.contains("an enum that holds itself"), "{:?}", found);
    }
  }

  #[test]
  fn what_wraps_it_unwritten_is_said() {
    let found = errors("f g(n: i32) { let a = ok(n)?; if n > 2 { g(n - 1) } else { a } }");
    assert_eq!(found.len(), 1, "{:?}", found);
    assert!(found[0].1.contains("end with `g(...)?`"), "{:?}", found);
    let found = errors("f g(n: i32) { let a = wait(n).await; if n > 2 { g(n - 1) } else { a } }");
    assert_eq!(found.len(), 1, "{:?}", found);
    assert!(
      found[0].1.contains("end with `g(...).await`"),
      "{:?}",
      found
    );
  }

  #[test]
  fn nesting_with_an_end_is_not() {
    for code in [
      // As deep as it's written.
      "f a(n: i32) { let x = ok(n)?; x + 1 }\nf b(n: i32) { let x = ok(n)?; a(x) }\nf c(n: i32) { let x = ok(n)?; b(x) }",
      "f count(n: i32) = if n > 2 { count(n - 1) } else { n }\nf fixed(n: i32) = [[count(n)]]",
      // What the help says to write.
      "enum Nest { End { value: i32 }, More { of: Nest } }\nf w(n: i32) = if n > 2 { Nest::More { of: w(n - 1) } } else { Nest::End { value: n } }",
      "f g(n: i32): Result<i32, string> { let a = ok(n)?; if n > 2 { g(n - 1)? } else { a } }",
      "f g(n: i32) { let a = wait(n).await; if n > 2 { g(n - 1).await } else { a } }",
      // Only something of what the call gives.
      "f w(n: i32) = if n > 2 { [[w(n - 1).length()]] } else { [[1]] }",
      "f w(n: i32) = if n > 2 { Option::Some(match w(n - 1) { Option::Some(k) => k + 1, Option::None => 0 }) } else { Option::None }",
    ] {
      let found = errors(code);
      assert!(found.is_empty(), "{}: {:?}", code, found);
    }
  }
}
