//! Lowering the typed HIR to MIR: deciding every value's kind, which function versions
//! exist, and what folds to a constant. Emission then only translates.
//!
//! Function versions are lowered on first use, one per combination of argument kinds, as
//! in the direct emitter. A version whose return kind the type checker didn't pin down is
//! lowered to find out: a recursive call met along the way assumes a number, and if the
//! body turns out to return something else, it is lowered again knowing that.

use std::collections::{HashMap, HashSet};

use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{BinaryOp, FunctionDef, Ty, TypedExpr, TypedStmt, UnaryOp},
};

use super::{
  ArithOp, CmpOp, Function, FunctionBuilder, Global, GlobalInit, Kind, Op, Program, Var,
};
use crate::llvm::LlvmGenerator;

/// Errors for constructs lowering doesn't handle yet start with this, so the side-by-side
/// tests can tell gaps from failures.
pub(crate) const UNSUPPORTED: &str = "MIR lowering doesn't support";

fn unsupported<T>(what: &str) -> Result<T, String> {
  Err(format!("{} {} yet", UNSUPPORTED, what))
}

/// Local variables in scope: name to SSA variable. Blocks clone it, so `let`s are only
/// visible after them in their own block.
type Scope = HashMap<String, Var>;

struct Lowerer<'g, 't> {
  generator: &'g LlvmGenerator<'t>,
  globals: HashMap<String, Kind>,
  functions: Vec<Function>,
  /// Return kinds of versions lowered (or being lowered with a known return kind).
  ret_kinds: HashMap<String, Kind>,
  /// Versions being lowered whose return kind isn't known yet.
  in_progress: HashSet<String>,
  /// Versions a recursive call assumed to return a number while they were in progress.
  assumed: HashSet<String>,
}

/// Lower the whole program: globals, the functions whose parameter kinds are all known
/// (as the direct emitter compiles them eagerly), and `main`.
pub(crate) fn lower_program(generator: &LlvmGenerator<'_>) -> Result<Program, String> {
  let tycheck = generator.tycheck();
  let externals = generator.external_functions();
  let mut lowerer = Lowerer {
    generator,
    globals: HashMap::new(),
    functions: Vec::new(),
    ret_kinds: HashMap::new(),
    in_progress: HashSet::new(),
    assumed: HashSet::new(),
  };
  let mut globals = Vec::new();
  let mut main_steps: Vec<(Option<String>, TypedDatabaseIdx)> = Vec::new();
  let mut eager: Vec<(String, TypedDatabaseIdx, Vec<Kind>)> = Vec::new();

  for (name, stmt) in tycheck.ty_db.defs_iter() {
    match stmt {
      TypedStmt::VariableDef { value, .. } => {
        if externals.contains_key(name) {
          continue;
        }
        let expr = tycheck.ty_db.expr(value);
        // `let f = f(x) = ...` defines a function: no global.
        if matches!(expr, TypedExpr::FunctionDef(_)) {
          continue;
        }
        let (kind, init) = match expr {
          TypedExpr::Number { val: Some(v) } => (Kind::Number, GlobalInit::Number(*v)),
          TypedExpr::Boolean { val: Some(b) } => (Kind::Bool, GlobalInit::Bool(*b)),
          other => {
            let kind = match other.ty() {
              Ty::String(_) => Kind::Str,
              ty => generator.kind_from_ty(&ty).unwrap_or(Kind::Number),
            };
            main_steps.push((Some(name.clone()), *value));
            (kind, GlobalInit::Zero)
          }
        };
        lowerer.globals.insert(name.clone(), kind);
        globals.push(Global {
          name: name.clone(),
          kind,
          init,
        });
      }
      TypedStmt::FunctionDef { value, .. } => {
        if externals.contains_key(name) {
          continue;
        }
        if let TypedExpr::FunctionDef(FunctionDef { params, .. }) = tycheck.ty_db.expr(value) {
          let kinds: Option<Vec<Kind>> = params
            .values()
            .map(|p| generator.kind_from_ty(&tycheck.ty_db.expr(p).ty()))
            .collect();
          if let Some(kinds) = kinds {
            eager.push((name.clone(), *value, kinds));
          }
        }
      }
      TypedStmt::Expr(expr) => main_steps.push((None, *expr)),
      TypedStmt::StructDef { .. } | TypedStmt::TraitDef { .. } | TypedStmt::ImplDef { .. } => {}
    }
  }

  for (name, value, kinds) in &eager {
    if let TypedExpr::FunctionDef(def) = tycheck.ty_db.expr(value) {
      let ret_ty = match &def.ty {
        Ty::Function { ret: Some(ret), .. } => (**ret).clone(),
        _ => Ty::Void,
      };
      lowerer.version(name, def, kinds, &ret_ty)?;
    }
  }

  let mut b = FunctionBuilder::new("main", Kind::Number);
  let scope = Scope::new();
  for (name, value) in main_steps {
    let v = lowerer.expr(&mut b, &value, &scope)?;
    if let Some(name) = name {
      let kind = lowerer.globals[&name];
      if generator.join_kinds(kind, b.kind(v)).is_none() {
        return Err(format!(
          "LLVM backend: global `{}` has the wrong value type",
          name
        ));
      }
      b.emit_void(Op::StoreGlobal(name, v));
    }
  }
  let zero = b.emit(Kind::Number, Op::Number(0.0));
  b.ret(zero);

  Ok(Program {
    globals,
    functions: lowerer.functions,
    main: b.finish(),
  })
}

impl Lowerer<'_, '_> {
  /// The version of `name` for `arg_kinds`, lowering it on first use. Returns its LLVM name
  /// and return kind.
  fn version(
    &mut self,
    name: &str,
    def: &FunctionDef,
    arg_kinds: &[Kind],
    ret_ty: &Ty,
  ) -> Result<(String, Kind), String> {
    if arg_kinds.len() != def.params.len() {
      return Err(format!(
        "LLVM backend: `{}` takes {} arguments but got {}",
        name,
        def.params.len(),
        arg_kinds.len()
      ));
    }
    let llvm_name = self.generator.version_name(name, def, None, arg_kinds);
    if let Some(kind) = self.ret_kinds.get(&llvm_name) {
      return Ok((llvm_name, *kind));
    }
    if self.in_progress.contains(&llvm_name) {
      // A recursive call before the return kind is known.
      self.assumed.insert(llvm_name.clone());
      return Ok((llvm_name, Kind::Number));
    }

    let declared = self.generator.kind_from_ty(ret_ty);
    if let Some(kind) = declared {
      self.ret_kinds.insert(llvm_name.clone(), kind);
    } else {
      self.in_progress.insert(llvm_name.clone());
    }
    let mut func = self.lower_body(&llvm_name, def, arg_kinds, declared);
    self.in_progress.remove(&llvm_name);
    if declared.is_none() {
      if let Ok(f) = &func {
        if self.assumed.remove(&llvm_name) && f.ret != Kind::Number {
          // Recursive calls assumed a number; lower again with the real kind.
          self.ret_kinds.insert(llvm_name.clone(), f.ret);
          func = self.lower_body(&llvm_name, def, arg_kinds, Some(f.ret));
        }
      }
    }
    let func = func?;
    // A function declared to return `[]` may return an array with elements.
    self.ret_kinds.insert(llvm_name.clone(), func.ret);
    let ret = func.ret;
    self.functions.push(func);
    Ok((llvm_name, ret))
  }

  fn lower_body(
    &mut self,
    llvm_name: &str,
    def: &FunctionDef,
    arg_kinds: &[Kind],
    declared: Option<Kind>,
  ) -> Result<Function, String> {
    // The return kind is filled in once the body's is known.
    let mut b = FunctionBuilder::new(llvm_name, declared.unwrap_or(Kind::Number));
    let mut scope = Scope::new();
    for ((param, _), kind) in def.params.iter().zip(arg_kinds) {
      let v = b.param(*kind, Some(param));
      scope.insert(param.clone(), v);
    }
    let result = self.expr(&mut b, &def.body, &scope)?;
    let body_kind = b.kind(result);
    let ret = match declared {
      None => body_kind,
      Some(d) => self.generator.join_kinds(d, body_kind).ok_or_else(|| {
        format!(
          "LLVM backend: body of `{}` does not produce its declared return type",
          llvm_name
        )
      })?,
    };
    b.ret(result);
    let mut func = b.finish();
    func.ret = ret;
    Ok(func)
  }

  /// Lower `idx` in the current block, returning the variable holding its value.
  fn expr(
    &mut self,
    b: &mut FunctionBuilder,
    idx: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    let tycheck = self.generator.tycheck();
    let node = tycheck.ty_db.expr(idx);

    // Replace with the compile-time value only when evaluating it does nothing else.
    if matches!(
      node,
      TypedExpr::Binary { .. }
        | TypedExpr::Unary { .. }
        | TypedExpr::Block { .. }
        | TypedExpr::Conditional { .. }
        | TypedExpr::FunctionCall { .. }
    ) {
      let ty = node.ty();
      if ty.has_value() && tycheck.is_pure(idx) {
        match &ty {
          Ty::Number(Some(v)) => return Ok(b.emit(Kind::Number, Op::Number(*v))),
          Ty::String(Some(s)) if matches!(node, TypedExpr::FunctionCall { .. }) => {
            return Ok(b.emit(Kind::Str, Op::Str(s.clone())))
          }
          _ => {}
        }
      }
    }

    match node {
      TypedExpr::Number { val } => Ok(b.emit(Kind::Number, Op::Number(val.unwrap_or(0.0)))),
      TypedExpr::Boolean { val: Some(v) } => Ok(b.emit(Kind::Bool, Op::Bool(*v))),
      TypedExpr::Boolean { val: None } => {
        Err("LLVM backend: boolean literal without a value".to_string())
      }
      TypedExpr::String { val, .. } => {
        Ok(b.emit(Kind::Str, Op::Str(val.clone().unwrap_or_default())))
      }
      TypedExpr::VariableRef { var, ty } => {
        // A reference doesn't re-run the definition, so a known number is safe to inline.
        if let Ty::Number(Some(v)) = ty {
          return Ok(b.emit(Kind::Number, Op::Number(*v)));
        }
        if let Some(v) = scope.get(var) {
          return Ok(*v);
        }
        if let Some(kind) = self.globals.get(var) {
          let v = b.emit(*kind, Op::LoadGlobal(var.clone()));
          b.name(v, var);
          return Ok(v);
        }
        if let Some(stmt) = tycheck.ty_db.definition(var) {
          if let TypedExpr::FunctionDef(_) = tycheck.ty_db.expr(stmt.value()) {
            return unsupported("functions as values");
          }
        }
        Err(format!("unknown variable: {}", var))
      }
      TypedExpr::FunctionParameter { name, .. } => scope
        .get(name)
        .copied()
        .ok_or_else(|| format!("LLVM backend: parameter `{}` is not in scope", name)),
      TypedExpr::Binary { op, lhs, rhs, .. } => self.binary(b, op, lhs, rhs, scope),
      TypedExpr::Unary { op, expr, .. } => {
        let inner = self.expr(b, expr, scope)?;
        match (op, b.kind(inner)) {
          (UnaryOp::Neg, Kind::Number) => Ok(b.emit(Kind::Number, Op::Neg(inner))),
          (UnaryOp::Not, Kind::Bool) => Ok(b.emit(Kind::Bool, Op::Not(inner))),
          // `!n` on a number is true exactly when `n` is zero.
          (UnaryOp::Not, Kind::Number) => {
            let zero = b.emit(Kind::Number, Op::Number(0.0));
            Ok(b.emit(Kind::Bool, Op::Compare(CmpOp::Eq, inner, zero)))
          }
          (op, kind) => Err(format!("LLVM backend: `{:?}` doesn't work on {}", op, kind)),
        }
      }
      TypedExpr::Block { stmts, .. } => {
        let mut scope = scope.clone();
        let mut last = None;
        for stmt in stmts {
          match stmt {
            TypedStmt::Expr(e) => last = Some(self.expr(b, e, &scope)?),
            TypedStmt::VariableDef { name, value, .. } => {
              let v = self.expr(b, value, &scope)?;
              scope.insert(name.clone(), v);
              last = None;
            }
            TypedStmt::FunctionDef { name, .. } => {
              return Err(format!(
                "LLVM backend: functions defined inside a block (`{}`) are not supported yet",
                name
              ))
            }
            TypedStmt::StructDef { .. }
            | TypedStmt::TraitDef { .. }
            | TypedStmt::ImplDef { .. } => {}
          }
        }
        // A block that ends in a `let` (or has nothing) produces 0, like `print`.
        match last {
          Some(v) => Ok(v),
          None => Ok(b.emit(Kind::Number, Op::Number(0.0))),
        }
      }
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        let cond = self.expr(b, condition, scope)?;
        if b.kind(cond) != Kind::Bool {
          return Err(format!(
            "LLVM backend: this position expects a boolean, but {} was produced",
            b.kind(cond)
          ));
        }
        let then_bb = b.block();
        let else_bb = b.block();
        let join = b.block();
        b.branch(cond, (then_bb, vec![]), (else_bb, vec![]));

        b.switch_to(then_bb);
        let then_v = self.expr(b, then_branch, scope)?;
        let then_end = b.current();
        b.switch_to(else_bb);
        let else_v = self.expr(b, else_branch, scope)?;
        let else_end = b.current();

        let kind = self
          .generator
          .join_kinds(b.kind(then_v), b.kind(else_v))
          .ok_or_else(|| {
            "LLVM backend: conditional branches must both produce the same kind of value"
              .to_string()
          })?;
        let result = b.block_param(join, kind, None);
        b.switch_to(then_end);
        b.jump(join, vec![then_v]);
        b.switch_to(else_end);
        b.jump(join, vec![else_v]);
        b.switch_to(join);
        Ok(result)
      }
      TypedExpr::FunctionCall { def, args, ty, .. } => self.call(b, def, args, ty, scope),
      TypedExpr::StructConstructor { name } => Err(format!(
        "LLVM backend: `{}` is a struct type, not a value; construct it with `new {} {{ }}`",
        name, name
      )),
      TypedExpr::StructInstance { .. } | TypedExpr::Object { .. } => unsupported("objects"),
      TypedExpr::ObjectFieldAccess { .. } | TypedExpr::DynamicMethodCall { .. } => {
        unsupported("objects")
      }
      TypedExpr::FunctionDef(_) => unsupported("lambdas"),
      TypedExpr::Array { .. } | TypedExpr::ArrayElement { .. } => unsupported("arrays"),
      TypedExpr::For { .. } => unsupported("`for` loops"),
      TypedExpr::Unresolved => Err("LLVM backend: unresolved expression".to_string()),
      TypedExpr::Error => Err("LLVM backend: typed expression error".to_string()),
    }
  }

  fn binary(
    &mut self,
    b: &mut FunctionBuilder,
    op: &BinaryOp,
    lhs: &TypedDatabaseIdx,
    rhs: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    if matches!(op, BinaryOp::And | BinaryOp::Or) {
      // Short-circuit: only evaluate the right side when the left doesn't decide it.
      let is_and = matches!(op, BinaryOp::And);
      let l = self.expect_bool(b, lhs, scope)?;
      let rhs_bb = b.block();
      let join = b.block();
      let result = b.block_param(join, Kind::Bool, None);
      // Skipping the right side means the left decided it: false for &&, true for ||.
      if is_and {
        b.branch(l, (rhs_bb, vec![]), (join, vec![l]));
      } else {
        b.branch(l, (join, vec![l]), (rhs_bb, vec![]));
      }
      b.switch_to(rhs_bb);
      let r = self.expect_bool(b, rhs, scope)?;
      b.jump(join, vec![r]);
      b.switch_to(join);
      return Ok(result);
    }

    let l = self.expr(b, lhs, scope)?;
    let r = self.expr(b, rhs, scope)?;
    let cmp = match op {
      BinaryOp::Eq => Some(CmpOp::Eq),
      BinaryOp::Neq => Some(CmpOp::Ne),
      BinaryOp::Lt => Some(CmpOp::Lt),
      BinaryOp::Lte => Some(CmpOp::Le),
      BinaryOp::Gt => Some(CmpOp::Gt),
      BinaryOp::Gte => Some(CmpOp::Ge),
      _ => None,
    };
    match (b.kind(l), b.kind(r)) {
      (Kind::Str, Kind::Str) => match (op, cmp) {
        (BinaryOp::Add, _) => Ok(b.emit(Kind::Str, Op::Concat(l, r))),
        (_, Some(c)) => Ok(b.emit(Kind::Bool, Op::Compare(c, l, r))),
        _ => Err(format!("LLVM backend: `{}` does not work on strings", op)),
      },
      (Kind::Bool, Kind::Bool) => match cmp {
        Some(c @ (CmpOp::Eq | CmpOp::Ne)) => Ok(b.emit(Kind::Bool, Op::Compare(c, l, r))),
        _ => Err(format!(
          "LLVM backend: `{}` does not work on booleans (only == and != do)",
          op
        )),
      },
      (Kind::Number, Kind::Number) => {
        let arith = match op {
          BinaryOp::Add => Some(ArithOp::Add),
          BinaryOp::Sub => Some(ArithOp::Sub),
          BinaryOp::Mul => Some(ArithOp::Mul),
          BinaryOp::Div => Some(ArithOp::Div),
          _ => None,
        };
        match (arith, cmp) {
          (Some(a), _) => Ok(b.emit(Kind::Number, Op::Arith(a, l, r))),
          (_, Some(c)) => Ok(b.emit(Kind::Bool, Op::Compare(c, l, r))),
          _ => unreachable!("`&&` and `||` are handled above"),
        }
      }
      (lk, rk) => Err(format!(
        "LLVM backend: `{}` can't combine {} and {}",
        op, lk, rk
      )),
    }
  }

  fn expect_bool(
    &mut self,
    b: &mut FunctionBuilder,
    idx: &TypedDatabaseIdx,
    scope: &Scope,
  ) -> Result<Var, String> {
    let v = self.expr(b, idx, scope)?;
    match b.kind(v) {
      Kind::Bool => Ok(v),
      other => Err(format!(
        "LLVM backend: this position expects a boolean, but {} was produced",
        other
      )),
    }
  }

  fn call(
    &mut self,
    b: &mut FunctionBuilder,
    def: &TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Var, String> {
    let tycheck = self.generator.tycheck();
    let externals = self.generator.external_functions();
    let callee = tycheck.ty_db.expr(def);

    if let TypedExpr::VariableRef { var, .. } = callee {
      let is_external = externals.contains_key(var.as_str());
      match (var.as_str(), args) {
        ("print", [arg]) if is_external => {
          let v = self.expr(b, arg, scope)?;
          if !matches!(b.kind(v), Kind::Number | Kind::Bool | Kind::Str) {
            return Err(
              "LLVM backend: print expects a number, boolean or string argument".to_string(),
            );
          }
          b.emit_void(Op::Print(v));
          return Ok(b.emit(Kind::Number, Op::Number(0.0)));
        }
        ("read", [path]) if is_external => {
          let p = self.expect_kind(b, path, scope, Kind::Str)?;
          return Ok(b.emit(Kind::Str, Op::ReadFile(p)));
        }
        ("write", [path, contents]) if is_external => {
          let p = self.expect_kind(b, path, scope, Kind::Str)?;
          let c = self.expect_kind(b, contents, scope, Kind::Str)?;
          return Ok(b.emit(Kind::Number, Op::WriteFile(p, c)));
        }
        _ if is_external => return unsupported("this builtin"),
        _ => {}
      }
    }
    if let TypedExpr::ObjectFieldAccess { field, .. } = callee {
      if field == "length" || field == "push" {
        return unsupported("arrays");
      }
    }
    // A callee that is a function *value* (a parameter, a local, a lambda written in
    // place, ...) needs function values.
    let named = match callee {
      TypedExpr::VariableRef { var, .. }
        if !scope.contains_key(var) && !self.globals.contains_key(var) =>
      {
        match tycheck.ty_db.definition_expr(var) {
          Some(TypedExpr::FunctionDef(fd)) => Some((var.as_str(), fd)),
          _ => return Err(format!("unknown function: {}", var)),
        }
      }
      TypedExpr::FunctionDef(fd @ FunctionDef { name: Some(n), .. }) => Some((n.as_str(), fd)),
      _ => None,
    };
    let Some((name, fn_def)) = named else {
      return unsupported("calls through function values");
    };
    let mut arg_vars = Vec::with_capacity(args.len());
    for a in args {
      arg_vars.push(self.expr(b, a, scope)?);
    }
    let kinds: Vec<Kind> = arg_vars.iter().map(|v| b.kind(*v)).collect();
    let (func, ret) = self.version(name, fn_def, &kinds, ty)?;
    Ok(b.emit(
      ret,
      Op::Call {
        func,
        args: arg_vars,
      },
    ))
  }

  fn expect_kind(
    &mut self,
    b: &mut FunctionBuilder,
    idx: &TypedDatabaseIdx,
    scope: &Scope,
    kind: Kind,
  ) -> Result<Var, String> {
    let v = self.expr(b, idx, scope)?;
    if b.kind(v) == kind {
      Ok(v)
    } else {
      Err(format!(
        "LLVM backend: this position expects {}, but {} was produced",
        kind,
        b.kind(v)
      ))
    }
  }
}
