//! `assert(condition)`, written out as what it does: a block that works the condition out,
//! keeping both sides of a comparison, and stops the program with what they were if it
//! doesn't hold (see docs/design/run-and-test.md). The call is lowered as any other, with its
//! block beside it ([`Database::assert_block`]): which is meant depends on what `assert` is
//! there, which the checker knows.

use crate::expr::{BinaryOp, Expr, Piece};
use crate::stmt::Stmt;
use crate::{Database, DatabaseIdx};

/// What a value is written as in a program, as a string: `"a"`, `[1, 2]`.
pub const WRITTEN: &str = "__written";
/// Stops the program with a message.
pub const STOP: &str = "__stop";
/// Where the call it's in is written: `src/main.ds:3:5`.
pub const HERE: &str = "__here";

impl Database {
  /// What the call `idx` does when it's of the built-in `assert`.
  pub fn assert_block(&self, idx: DatabaseIdx) -> Option<DatabaseIdx> {
    self.asserts.get(&idx).copied()
  }

  /// Whether `function`, which gives a parameter its default, gives `testing`'s `here()`: where
  /// the call that leaves the parameter out is.
  pub fn gives_the_place(&self, function: &str) -> bool {
    let Some(Stmt::FunctionDef { value, .. }) = self.get_def_by_name(function) else {
      return false;
    };
    let Expr::Function { body, .. } = &self.exprs[*value] else {
      return false;
    };
    let Expr::FunctionCall { func, .. } = &self.exprs[*body] else {
      return false;
    };
    matches!(&self.exprs[*func], Expr::VariableRef { var, .. } if var == "testing/here")
  }

  /// The function that `idx`, a name that isn't called where it's written, gives when it means a
  /// built-in: `print` is `f(a) = print(a)`.
  pub fn built_in_as_value(&self, idx: DatabaseIdx) -> Option<DatabaseIdx> {
    self.built_ins_as_values.get(&idx).copied()
  }

  /// Lowers that function for the name `idx`, if a built-in has it.
  pub(crate) fn lower_built_in_as_value(&mut self, idx: DatabaseIdx) {
    let Expr::VariableRef { var, ast } = self.exprs[idx].clone() else {
      return;
    };
    if !matches!(var.as_str(), "print" | "assert") {
      return;
    }
    let given = "__ds_given";
    let param = self.reference(given, ast.clone());
    let call = self.call_leaf(&var, vec![param], &ast.as_call());
    self.lower_assert(call);
    let function = self.exprs.alloc(Expr::Function {
      name: None,
      type_params: Vec::new(),
      params: vec![given.to_string()],
      param_types: vec![None],
      defaults: vec![None],
      ret: None,
      body: call,
      ast: ast.as_function(),
    });
    self.built_ins_as_values.insert(idx, function);
  }

  /// Whether `idx` is what an `assert` says should hold.
  pub fn is_asserted(&self, idx: DatabaseIdx) -> bool {
    self.asserted.contains(&idx)
  }

  /// Lowers the block of `call`, if it may be an `assert`: a call of that name with a
  /// condition, and perhaps why it should hold.
  pub(crate) fn lower_assert(&mut self, call: DatabaseIdx) {
    let Expr::FunctionCall { func, args, ast } = self.exprs[call].clone() else {
      return;
    };
    let named = matches!(&self.exprs[func], Expr::VariableRef { var, .. } if var == "assert");
    let (condition, why) = match args.as_slice() {
      [condition] => (*condition, None),
      [condition, why] => (*condition, Some(*why)),
      _ => return,
    };
    if !named || ast.arguments().iter().any(|a| a.name.is_some()) {
      return;
    }
    let span = ast.span();
    let mut stmts = Vec::new();
    let mut sides = Vec::new();
    let mut tested = condition;
    if let Expr::Binary { op, lhs, rhs, ast } = self.exprs[condition].clone() {
      if let (true, Some((l, r))) = (op.compares(), ast.operand_refs()) {
        for (name, value, at) in [("__ds_left", lhs, &l), ("__ds_right", rhs, &r)] {
          stmts.push(Stmt::VariableDef {
            name: name.to_string(),
            value,
            pub_vis: false,
            ty: None,
          });
          sides.push((name, at.clone()));
        }
        let lhs = self.reference("__ds_left", l);
        let rhs = self.reference("__ds_right", r);
        tested = self.exprs.alloc(Expr::Binary { op, lhs, rhs, ast });
      }
    }
    // (Without one, it's what `assert` is when it's given as a value.)
    let mut failed = "assertion failed".to_string();
    let written = ast.first_argument_text();
    if !written.is_empty() {
      failed.push_str(&format!(": {}", written));
    }
    let mut pieces = vec![Piece::Text(failed)];
    if let Some(why) = why {
      pieces.extend([Piece::Text("\n  ".to_string()), Piece::Value(why)]);
    }
    for ((name, at), label) in sides.into_iter().zip(["left:  ", "right: "]) {
      pieces.push(Piece::Text(format!("\n  {}", label)));
      let side = self.reference(name, at);
      pieces.push(Piece::Value(self.call_leaf(WRITTEN, vec![side], &ast)));
    }
    pieces.push(Piece::Text("\n  at ".to_string()));
    pieces.push(Piece::Value(self.call_leaf(HERE, vec![], &ast)));
    let message = self.exprs.alloc(Expr::Interpolated { pieces, span });
    let stop = self.call_leaf(STOP, vec![message], &ast);
    let nothing = self.exprs.alloc(Expr::Block {
      stmts: vec![],
      span,
    });
    let otherwise = self.exprs.alloc(Expr::Block {
      stmts: vec![Stmt::Expr(stop)],
      span,
    });
    let test = self.exprs.alloc(Expr::Conditional {
      condition: tested,
      then_branch: nothing,
      else_branch: otherwise,
      span,
      guard: None,
    });
    self.asserted.insert(tested);
    stmts.push(Stmt::Expr(test));
    let block = self.exprs.alloc(Expr::Block { stmts, span });
    self.asserts.insert(call, block);
  }

  fn reference(&mut self, name: &str, at: ast::expr::VariableRef) -> DatabaseIdx {
    self.exprs.alloc(Expr::VariableRef {
      var: name.to_string(),
      ast: at,
    })
  }

  fn call_leaf(
    &mut self,
    name: &str,
    args: Vec<DatabaseIdx>,
    ast: &ast::expr::FunctionCall,
  ) -> DatabaseIdx {
    let func = self.reference(name, ast.as_reference());
    self.exprs.alloc(Expr::FunctionCall {
      func,
      args,
      ast: ast.clone(),
    })
  }
}

impl BinaryOp {
  /// Whether it compares two values.
  fn compares(&self) -> bool {
    matches!(
      self,
      BinaryOp::Eq | BinaryOp::Neq | BinaryOp::Lt | BinaryOp::Lte | BinaryOp::Gt | BinaryOp::Gte
    )
  }
}
