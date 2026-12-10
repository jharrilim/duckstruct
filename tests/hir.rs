//! Lowering of type annotations into HIR (docs/design/type-annotations.md). The type
//! checker doesn't check them yet.

use ast::Root;
use hir::ty::{StructField, TypeExpr};
use hir::{Expr, Stmt};
use parser::parse;

fn lower(code: &str) -> hir::Database {
  let parse = parse(code);
  assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
  hir::lower(Root::cast(parse.syntax()).unwrap())
}

fn def<'a>(db: &'a hir::Database, name: &str) -> &'a Stmt {
  db.defs_iter()
    .into_iter()
    .find(|(n, _)| n.as_str() == name)
    .map(|(_, s)| s)
    .unwrap_or_else(|| panic!("no definition `{}`", name))
}

fn path(t: &TypeExpr) -> Vec<String> {
  match t {
    TypeExpr::Named { path, .. } => path.clone(),
    other => panic!("expected a named type, got {:?}", other),
  }
}

#[test]
fn struct_fields_are_lowered() {
  let db = lower("struct Point {\n  x: number,\n  tags: [string],\n}");
  let Stmt::StructDef { fields, .. } = def(&db, "Point") else {
    panic!("expected a struct");
  };
  let names: Vec<&str> = fields
    .iter()
    .map(|f: &StructField| f.name.as_str())
    .collect();
  assert_eq!(names, vec!["x", "tags"]);
  assert_eq!(path(&fields[0].ty), vec!["number"]);
  match &fields[1].ty {
    TypeExpr::Array(elem) => assert_eq!(path(elem), vec!["string"]),
    other => panic!("expected an array type, got {:?}", other),
  }
}

#[test]
fn function_annotations_are_lowered() {
  let db = lower("f area(s: { w: number, h: number }, scale): number { s.w * scale }");
  let Stmt::FunctionDef { value, .. } = def(&db, "area") else {
    panic!("expected a function");
  };
  let Expr::Function {
    params,
    param_types,
    ret,
    ..
  } = db.get_expr(value)
  else {
    panic!("expected a function expression");
  };
  assert_eq!(params, &vec!["s".to_string(), "scale".to_string()]);
  match &param_types[0] {
    Some(TypeExpr::Shape(fields)) => {
      let names: Vec<&str> = fields.iter().map(|(n, _)| n.as_str()).collect();
      assert_eq!(names, vec!["w", "h"]);
    }
    other => panic!("expected a shape type, got {:?}", other),
  }
  assert!(param_types[1].is_none());
  assert_eq!(path(ret.as_ref().expect("return type")), vec!["number"]);
}

#[test]
fn let_and_function_type_annotations_are_lowered() {
  let db = lower("let apply: f(f(number): number, number): number = f(g, x) = g(x)");
  let Stmt::VariableDef { ty, .. } = def(&db, "apply") else {
    panic!("expected a let");
  };
  match ty {
    Some(TypeExpr::Function { params, ret }) => {
      assert_eq!(params.len(), 2);
      assert!(matches!(params[0], TypeExpr::Function { .. }));
      assert_eq!(path(ret.as_deref().expect("return type")), vec!["number"]);
    }
    other => panic!("expected a function type, got {:?}", other),
  }
}

#[test]
fn unannotated_code_lowers_without_annotations() {
  let db = lower("let x = 1\nf add(a, b) { a + b }");
  let Stmt::VariableDef { ty, .. } = def(&db, "x") else {
    panic!("expected a let");
  };
  assert!(ty.is_none());
  let Stmt::FunctionDef { value, .. } = def(&db, "add") else {
    panic!("expected a function");
  };
  let Expr::Function {
    param_types, ret, ..
  } = db.get_expr(value)
  else {
    panic!("expected a function expression");
  };
  assert_eq!(param_types, &vec![None, None]);
  assert!(ret.is_none());
}
