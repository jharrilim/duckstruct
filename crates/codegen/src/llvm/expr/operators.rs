//! Binary and unary operators.

use super::super::*;

impl<'tycheck> LlvmGenerator<'tycheck> {
  pub(crate) fn compile_binary<'ctx>(
    &self,
    expr_node: &TypedExpr,
    expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::Binary { op, lhs, rhs, ty } = expr_node else {
      unreachable!("compile_binary called on another expression")
    };
    let Cx {
      context,
      module,
      builder,
      ..
    } = *cx;

    // Replace with the compile-time value only when evaluating it does nothing else.
    if ty.has_value() && self.tycheck.is_pure(expr_idx) {
      if let Ty::Number(Some(v)) = ty {
        return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
      }
    }
    if matches!(op, BinaryOp::And | BinaryOp::Or) {
      // Short-circuit: only evaluate the right side when the left doesn't decide it.
      let is_and = matches!(op, BinaryOp::And);
      let lhs_b = self.compile_expr(lhs, cx, locals)?.into_bool()?;
      let lhs_end = builder.get_insert_block().expect("builder is positioned");
      let func = lhs_end
        .get_parent()
        .ok_or_else(|| "LLVM backend: `&&`/`||` outside of a function".to_string())?;
      let rhs_bb = context.append_basic_block(func, "logic_rhs");
      let merge_bb = context.append_basic_block(func, "logic_end");
      let (on_true, on_false) = if is_and {
        (rhs_bb, merge_bb)
      } else {
        (merge_bb, rhs_bb)
      };
      builder
        .build_conditional_branch(lhs_b, on_true, on_false)
        .map_err(|e| e.to_string())?;

      builder.position_at_end(rhs_bb);
      let rhs_b = self.compile_expr(rhs, cx, locals)?.into_bool()?;
      let rhs_end = builder.get_insert_block().expect("builder is positioned");
      builder
        .build_unconditional_branch(merge_bb)
        .map_err(|e| e.to_string())?;

      builder.position_at_end(merge_bb);
      let phi = builder
        .build_phi(context.bool_type(), "logic")
        .map_err(|e| e.to_string())?;
      // Skipping the right side means the left decided it: false for &&, true for ||.
      let decided = context.bool_type().const_int(u64::from(!is_and), false);
      phi.add_incoming(&[(&decided, lhs_end), (&rhs_b, rhs_end)]);
      return Ok(CompiledVal::Bool(phi.as_basic_value().into_int_value()));
    }
    let lhs_val = self.compile_expr(lhs, cx, locals)?;
    let rhs_val = self.compile_expr(rhs, cx, locals)?;
    if let (CompiledVal::String(l), CompiledVal::String(r)) = (lhs_val, rhs_val) {
      return strings::compile_string_binary(context, module, builder, op, l, r);
    }
    if let (CompiledVal::Bool(l), CompiledVal::Bool(r)) = (lhs_val, rhs_val) {
      let pred = match op {
        BinaryOp::Eq => inkwell::IntPredicate::EQ,
        BinaryOp::Neq => inkwell::IntPredicate::NE,
        _ => {
          return Err(format!(
            "LLVM backend: `{}` does not work on booleans (only == and != do)",
            op
          ))
        }
      };
      let cmp = builder
        .build_int_compare(pred, l, r, "bool_cmp")
        .map_err(|e| e.to_string())?;
      return Ok(CompiledVal::Bool(cmp));
    }
    let lhs_f = lhs_val.into_float()?;
    let rhs_f = rhs_val.into_float()?;
    let arith = |r: Result<inkwell::values::FloatValue<'ctx>, inkwell::builder::BuilderError>| {
      r.map(CompiledVal::Float).map_err(|e| e.to_string())
    };
    let compare = |pred: inkwell::FloatPredicate, name: &str| {
      builder
        .build_float_compare(pred, lhs_f, rhs_f, name)
        .map(CompiledVal::Bool)
        .map_err(|e| e.to_string())
    };
    match op {
      BinaryOp::Add => arith(builder.build_float_add(lhs_f, rhs_f, "add")),
      BinaryOp::Sub => arith(builder.build_float_sub(lhs_f, rhs_f, "sub")),
      BinaryOp::Mul => arith(builder.build_float_mul(lhs_f, rhs_f, "mul")),
      BinaryOp::Div => arith(builder.build_float_div(lhs_f, rhs_f, "div")),
      BinaryOp::Eq => compare(inkwell::FloatPredicate::OEQ, "eq"),
      BinaryOp::Neq => compare(inkwell::FloatPredicate::ONE, "neq"),
      BinaryOp::Lt => compare(inkwell::FloatPredicate::OLT, "lt"),
      BinaryOp::Lte => compare(inkwell::FloatPredicate::OLE, "le"),
      BinaryOp::Gt => compare(inkwell::FloatPredicate::OGT, "gt"),
      BinaryOp::Gte => compare(inkwell::FloatPredicate::OGE, "ge"),
      BinaryOp::And | BinaryOp::Or => unreachable!("handled above"),
    }
  }

  pub(crate) fn compile_unary<'ctx>(
    &self,
    expr_node: &TypedExpr,
    expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::Unary { op, expr, ty } = expr_node else {
      unreachable!("compile_unary called on another expression")
    };
    let Cx {
      context, builder, ..
    } = *cx;

    // Replace with the compile-time value only when evaluating it does nothing else.
    if ty.has_value() && self.tycheck.is_pure(expr_idx) {
      if let Ty::Number(Some(v)) = ty {
        return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
      }
    }
    let inner = self.compile_expr(expr, cx, locals)?;
    match (op, inner) {
      (UnaryOp::Neg, inner) => {
        let f = builder
          .build_float_neg(inner.into_float()?, "neg")
          .map_err(|e| e.to_string())?;
        Ok(CompiledVal::Float(f))
      }
      (UnaryOp::Not, CompiledVal::Bool(b)) => {
        let not = builder.build_not(b, "not").map_err(|e| e.to_string())?;
        Ok(CompiledVal::Bool(not))
      }
      // `!n` on a number is true exactly when `n` is zero.
      (UnaryOp::Not, inner) => {
        let zero = context.f64_type().const_float(0.0);
        let cmp = builder
          .build_float_compare(
            inkwell::FloatPredicate::OEQ,
            inner.into_float()?,
            zero,
            "not",
          )
          .map_err(|e| e.to_string())?;
        Ok(CompiledVal::Bool(cmp))
      }
    }
  }
}
