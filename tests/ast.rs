use ast::Root;
use parser::parse;

fn ast(code: &str) -> Root {
  Root::cast(parse(code).syntax()).unwrap()
}

#[test]
fn ast_number_literal() {
  let ast = ast("1");
  assert_eq!(ast.stmts().count(), 1);

  let stmt = ast.stmts().next();
  assert!(stmt.is_some());

  let stmt = stmt.unwrap();
  assert!(stmt.expr().is_some());

  let expr = stmt.expr().unwrap();
  assert!(matches!(expr, ast::Expr::NumberLit(_)));
}

#[test]
fn ast_conditional_assignment() {
  let ast = ast("let x = if true { 1 } else { 2 }");
  assert_eq!(ast.stmts().count(), 1);

  let stmt = ast.stmts().next();
  assert!(stmt.is_some());

  let stmt = stmt.unwrap();
  assert!(stmt.expr().is_some());

  let expr = stmt.expr().unwrap();
  assert!(matches!(expr, ast::Expr::Conditional(_)));

  let cond = match expr {
    ast::Expr::Conditional(cond) => Some(cond),
    _ => None,
  };
  assert!(cond.is_some());

  let cond = cond.unwrap();

  assert!(cond.predicate().is_some());

  assert!(cond.then_branch().is_some());
}

#[test]
fn ast_object_literal() {
  let ast = ast("let x = { a: 1, b: 2 }");
  assert_eq!(ast.stmts().count(), 1);

  let stmt = ast.stmts().next();
  assert!(stmt.is_some());

  let stmt = stmt.unwrap();
  assert!(stmt.expr().is_some());

  let expr = stmt.expr().unwrap();
  assert!(matches!(expr, ast::Expr::Object(_)));

  let obj = match expr {
    ast::Expr::Object(obj) => Some(obj),
    _ => None,
  };
  assert!(obj.is_some());

  let obj = obj.unwrap();

  assert_eq!(obj.fields().count(), 2);
}

#[test]
fn ast_object_field_access() {
  let ast = ast("let x = { a: 1, b: 2 }.a");
  assert_eq!(ast.stmts().count(), 1);

  let stmt = ast.stmts().next();
  assert!(stmt.is_some());

  let stmt = stmt.unwrap();
  assert!(stmt.expr().is_some());

  let expr = stmt.expr().unwrap();
  assert!(matches!(expr, ast::Expr::ObjectFieldAccess(_)));

  let field_access = match expr {
    ast::Expr::ObjectFieldAccess(field_access) => Some(field_access),
    _ => None,
  };
  assert!(field_access.is_some());

  let field_access = field_access.unwrap();

  assert!(field_access.object().is_some());
  assert_eq!(field_access.field(), "a");
}

#[test]
fn ast_function_span() {
  let ast = ast("f foo(x) { x }");
  assert_eq!(ast.stmts().count(), 1);

  let stmt = ast.stmts().next();
  assert!(stmt.is_some());

  let stmt = stmt.unwrap();
  assert!(stmt.expr().is_some());

  let expr = stmt.expr().unwrap();

  let span = expr.span();
  assert_eq!(
    span.start(),
    0.into(),
    "function expr span covers full node"
  );
  assert_eq!(span.end(), 14.into(), "f foo(x) {{ x }} is 14 bytes");
}

mod type_annotations {
  use super::*;
  use ast::ty::TypeExpr;
  use ast::Stmt;

  fn named(t: &Option<TypeExpr>) -> Vec<String> {
    match t {
      Some(TypeExpr::Named(n)) => n.segments(),
      other => panic!("expected a named type, got {:?}", other),
    }
  }

  #[test]
  fn struct_fields_have_names_and_types() {
    let root = ast("struct Line {\n  from: shapes::Point,\n  tags: [string]\n}");
    let Some(Stmt::StructDef(def)) = root.stmts().next() else {
      panic!("expected a struct definition");
    };
    let fields: Vec<_> = def.fields().collect();
    assert_eq!(fields.len(), 2);
    assert_eq!(fields[0].name().as_deref(), Some("from"));
    assert_eq!(named(&fields[0].ty()), vec!["shapes", "Point"]);
    assert_eq!(fields[1].name().as_deref(), Some("tags"));
    match fields[1].ty() {
      Some(TypeExpr::Array(a)) => assert_eq!(named(&a.element()), vec!["string"]),
      other => panic!("expected an array type, got {:?}", other),
    }
  }

  #[test]
  fn parameter_types_line_up_with_parameters() {
    let root = ast("f area(s: { w: number, h: number }, scale, unit: string): number { s.w }");
    let Some(Stmt::FunctionDef(def)) = root.stmts().next() else {
      panic!("expected a function definition");
    };
    let params: Vec<String> = def.params().map(|t| t.text().to_string()).collect();
    assert_eq!(params, vec!["s", "scale", "unit"]);
    let types = def.param_types();
    assert_eq!(types.len(), 3);
    match &types[0] {
      Some(TypeExpr::Shape(shape)) => {
        let fields: Vec<(String, Vec<String>)> =
          shape.fields().map(|(n, t)| (n, named(&t))).collect();
        assert_eq!(
          fields,
          vec![
            ("w".to_string(), vec!["number".to_string()]),
            ("h".to_string(), vec!["number".to_string()])
          ]
        );
      }
      other => panic!("expected a shape type, got {:?}", other),
    }
    assert!(types[1].is_none());
    assert_eq!(named(&types[2]), vec!["string"]);
    assert_eq!(named(&def.return_type()), vec!["number"]);
  }

  #[test]
  fn let_and_lambda_annotations() {
    let root = ast("let inc: f(number): number = f(x: number): number = x + 1");
    let Some(Stmt::VariableDef(def)) = root.stmts().next() else {
      panic!("expected a let");
    };
    match def.ty() {
      Some(TypeExpr::Function(ft)) => {
        let params: Vec<Vec<String>> = ft.params().map(|t| named(&Some(t))).collect();
        assert_eq!(params, vec![vec!["number".to_string()]]);
        assert_eq!(named(&ft.ret()), vec!["number"]);
      }
      other => panic!("expected a function type, got {:?}", other),
    }
    let Some(ast::Expr::Function(lambda)) = def.value() else {
      panic!("expected a lambda");
    };
    assert_eq!(named(&lambda.param_types()[0]), vec!["number"]);
    assert_eq!(named(&lambda.return_type()), vec!["number"]);
  }

  #[test]
  fn unannotated_code_has_no_annotations() {
    let root = ast("let x = 1\nf add(a, b) { a + b }");
    let mut stmts = root.stmts();
    let Some(Stmt::VariableDef(let_def)) = stmts.next() else {
      panic!("expected a let");
    };
    assert!(let_def.ty().is_none());
    let Some(Stmt::FunctionDef(f)) = stmts.next() else {
      panic!("expected a function");
    };
    assert_eq!(f.param_types().len(), 2);
    assert!(f.param_types().iter().all(Option::is_none));
    assert!(f.return_type().is_none());
  }
}

fn impl_def(code: &str) -> ast::stmt::ImplDef {
  match ast(code).stmts().next() {
    Some(ast::Stmt::ImplDef(def)) => def,
    other => panic!("not an impl: {:?}", other),
  }
}

#[test]
fn ast_an_impl_for_a_trait_names_both() {
  let def = impl_def("impl Area for Square { f area(s) = 1 }");
  assert_eq!(
    def.trait_name().map(|t| t.text().to_string()).as_deref(),
    Some("Area")
  );
  assert_eq!(
    def.target_type().map(|t| t.text().to_string()).as_deref(),
    Some("Square")
  );
}

#[test]
fn ast_a_types_own_functions_have_no_trait() {
  let def = impl_def("impl Point { f origin() = 1 }");
  assert!(def.trait_name().is_none());
  assert_eq!(
    def.target_type().map(|t| t.text().to_string()).as_deref(),
    Some("Point")
  );
  assert_eq!(def.methods().count(), 1);
}
