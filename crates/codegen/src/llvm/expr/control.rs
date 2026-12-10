//! Blocks, `if`/`else` and `for` loops.

use super::super::*;

impl<'tycheck> LlvmGenerator<'tycheck> {
  pub(crate) fn compile_block<'ctx>(
    &self,
    expr_node: &TypedExpr,
    expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::Block { stmts, ty } = expr_node else {
      unreachable!("compile_block called on another expression")
    };
    let Cx { context, .. } = *cx;

    // Replace with the compile-time value only when evaluating it does nothing else.
    if ty.has_value() && self.tycheck.is_pure(expr_idx) {
      if let Ty::Number(Some(v)) = ty {
        return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
      }
    }
    // `let`s are visible to the statements after them in this block only.
    let mut scope = locals.clone();
    let mut last: Option<CompiledVal<'ctx>> = None;
    for stmt in stmts {
      match stmt {
        TypedStmt::Expr(e) => {
          last = Some(self.compile_expr(e, cx, &scope)?);
        }
        TypedStmt::VariableDef { name, value, .. } => {
          let v = self.compile_expr(value, cx, &scope)?;
          scope.insert(name.clone(), v);
          last = None;
        }
        TypedStmt::FunctionDef { name, .. } => {
          return Err(format!(
            "LLVM backend: functions defined inside a block (`{}`) are not supported yet",
            name
          ));
        }
        TypedStmt::StructDef { .. } | TypedStmt::TraitDef { .. } | TypedStmt::ImplDef { .. } => {}
      }
    }
    // A block that ends in a `let` (or has nothing) has no value; like `print`, it
    // produces 0.
    Ok(last.unwrap_or(CompiledVal::Float(context.f64_type().const_float(0.0))))
  }

  pub(crate) fn compile_conditional<'ctx>(
    &self,
    expr_node: &TypedExpr,
    expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::Conditional {
      condition,
      then_branch,
      else_branch,
      ty,
    } = expr_node
    else {
      unreachable!("compile_conditional called on another expression")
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
    let cond_val = self.compile_expr(condition, cx, locals)?;
    let cond_bool = cond_val.into_bool()?;

    // Only the branch that is taken runs: branch to `then` or `else`, and join the
    // two results with a phi in `ifcont`.
    let func = builder
      .get_insert_block()
      .and_then(|bb| bb.get_parent())
      .ok_or_else(|| "LLVM backend: conditional outside of a function".to_string())?;
    let then_bb = context.append_basic_block(func, "then");
    let else_bb = context.append_basic_block(func, "else");
    let merge_bb = context.append_basic_block(func, "ifcont");
    builder
      .build_conditional_branch(cond_bool, then_bb, else_bb)
      .map_err(|e| e.to_string())?;

    builder.position_at_end(then_bb);
    let then_val = self.compile_expr(then_branch, cx, locals)?;
    // A nested conditional moves the builder on, so the phi's incoming block is
    // wherever the branch ended, not necessarily `then_bb` / `else_bb`.
    let then_end = builder.get_insert_block().expect("builder is positioned");
    builder
      .build_unconditional_branch(merge_bb)
      .map_err(|e| e.to_string())?;

    builder.position_at_end(else_bb);
    let else_val = self.compile_expr(else_branch, cx, locals)?;
    let else_end = builder.get_insert_block().expect("builder is positioned");
    builder
      .build_unconditional_branch(merge_bb)
      .map_err(|e| e.to_string())?;

    builder.position_at_end(merge_bb);
    // Compare kinds, not just LLVM types: two different functions (or object layouts)
    // can share an LLVM type, and a function value's kind is what says which code a
    // later call runs.
    let joined = match (Kind::of(&then_val), Kind::of(&else_val)) {
      (Ok(a), Ok(b)) => self.join_kinds(a, b),
      _ => None,
    };
    let same_kind = joined.is_some();
    let (then_bv, else_bv) = match (then_val.as_basic(), else_val.as_basic()) {
          (Some(t), Some(e)) if same_kind => (t, e),
          _ if matches!(then_val, CompiledVal::Func { .. }) => {
            return Err(
              "LLVM backend: both branches of a conditional must produce the same function; choosing between different functions at runtime isn't supported yet"
                .to_string(),
            )
          }
          _ => {
            return Err(
              "LLVM backend: conditional branches must both produce the same kind of value"
                .to_string(),
            )
          }
        };
    let phi = builder
      .build_phi(then_bv.get_type(), "iftmp")
      .map_err(|e| e.to_string())?;
    phi.add_incoming(&[(&then_bv, then_end), (&else_bv, else_end)]);
    CompiledVal::from_basic_kind(phi.as_basic_value(), joined.expect("kinds joined"))
  }

  pub(crate) fn compile_for<'ctx>(
    &self,
    expr_node: &TypedExpr,
    _expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::For {
      binding,
      iterable,
      where_clause,
      acc_init,
      fold_acc,
      fold_index,
      body,
      ty,
    } = expr_node
    else {
      unreachable!("compile_for called on another expression")
    };
    let Cx {
      context,
      module,
      builder,
      ..
    } = *cx;

    // `for x in xs [where c] [|init|] [|acc, i|] body` evaluates to the last body value,
    // or with `|acc, i|` to the accumulator, which each iteration replaces with the
    // body's value. Lowered to a counted loop over the (fixed-length) array, with the
    // result kept in a stack slot.
    let (array_value, arr) = match self.compile_expr(iterable, cx, locals)? {
      CompiledVal::Array { value, arr } => (value, arr),
      other => {
        return Err(format!(
          "LLVM backend: `for` needs an array to loop over, but got {:?}",
          Kind::of(&other)
        ))
      }
    };
    let init = match acc_init {
      Some(i) => self.compile_expr(i, cx, locals)?,
      // Without `|init|`, the loop's value starts as a zero value of its kind (the
      // result of a loop that never runs).
      None => match ty {
        Ty::String(_) => llvm_nul_terminated_string_literal(context, module, builder, "")?,
        Ty::Void => CompiledVal::Float(context.f64_type().const_zero()),
        other => match self.kind_from_ty(other) {
          Some(kind) => {
            CompiledVal::from_basic_kind(self.kind_type(kind, context).const_zero(), kind)?
          }
          None => {
            return Err(format!(
              "LLVM backend: `for` loops producing `{}` are not supported",
              other
            ))
          }
        },
      },
    };
    // An empty array whose element kind isn't known never runs the body.
    let elem_kind = match self.array_elem(arr) {
      Some(k) => k,
      None => return Ok(init),
    };
    let elem_ty = self.kind_type(elem_kind, context);
    let (data_ptr, len) = array::array_parts(builder, array_value)?;
    let result_kind = Kind::of(&init)?;
    // The loop's kind once the body is compiled (see the store below).
    let final_kind;
    let result_ty = self.kind_type(result_kind, context);
    let i64_t = context.i64_type();
    let f64_t = context.f64_type();
    let result_slot = builder
      .build_alloca(result_ty, "for_result")
      .map_err(|e| e.to_string())?;
    builder
      .build_store(result_slot, init.as_basic().expect("scalar"))
      .map_err(|e| e.to_string())?;
    let idx_slot = builder
      .build_alloca(i64_t, "for_idx")
      .map_err(|e| e.to_string())?;
    builder
      .build_store(idx_slot, i64_t.const_zero())
      .map_err(|e| e.to_string())?;

    let func = builder
      .get_insert_block()
      .and_then(|bb| bb.get_parent())
      .ok_or_else(|| "LLVM backend: `for` outside of a function".to_string())?;
    let cond_bb = context.append_basic_block(func, "for_cond");
    let body_bb = context.append_basic_block(func, "for_body");
    let step_bb = context.append_basic_block(func, "for_step");
    let end_bb = context.append_basic_block(func, "for_end");
    builder
      .build_unconditional_branch(cond_bb)
      .map_err(|e| e.to_string())?;

    builder.position_at_end(cond_bb);
    let idx = builder
      .build_load(i64_t, idx_slot, "i")
      .map_err(|e| e.to_string())?
      .into_int_value();
    let more = builder
      .build_int_compare(inkwell::IntPredicate::ULT, idx, len, "more")
      .map_err(|e| e.to_string())?;
    builder
      .build_conditional_branch(more, body_bb, end_bb)
      .map_err(|e| e.to_string())?;

    builder.position_at_end(body_bb);
    let elem = array::load_element(builder, elem_ty, data_ptr, idx)?;
    let mut scope = locals.clone();
    scope.insert(
      binding.clone(),
      CompiledVal::from_basic_kind(elem, elem_kind)?,
    );
    if let Some(acc_name) = fold_acc {
      let acc = builder
        .build_load(result_ty, result_slot, acc_name)
        .map_err(|e| e.to_string())?;
      scope.insert(
        acc_name.clone(),
        CompiledVal::from_basic_kind(acc, result_kind)?,
      );
    }
    if let Some(idx_name) = fold_index {
      let as_number = builder
        .build_unsigned_int_to_float(idx, f64_t, idx_name)
        .map_err(|e| e.to_string())?;
      scope.insert(idx_name.clone(), CompiledVal::Float(as_number));
    }
    if let Some(w) = where_clause {
      let keep = self.compile_expr(w, cx, &scope)?.into_bool()?;
      let kept_bb = context.append_basic_block(func, "for_kept");
      builder
        .build_conditional_branch(keep, kept_bb, step_bb)
        .map_err(|e| e.to_string())?;
      builder.position_at_end(kept_bb);
    }
    let value = self.compile_expr(body, cx, &scope)?;
    match value.as_basic() {
      Some(bv)
        if Kind::of(&value)
          .ok()
          .and_then(|k| self.join_kinds(result_kind, k))
          .is_some() =>
      {
        // `|[]| |acc, i| acc.push(x)`: the loop's value takes the kind the body builds.
        final_kind = self
          .join_kinds(result_kind, Kind::of(&value)?)
          .expect("kinds joined");
        builder
          .build_store(result_slot, bv)
          .map_err(|e| e.to_string())?;
      }
      _ => {
        return Err(
          "LLVM backend: `for` body must produce the same kind of value as its initializer"
            .to_string(),
        )
      }
    }
    builder
      .build_unconditional_branch(step_bb)
      .map_err(|e| e.to_string())?;

    builder.position_at_end(step_bb);
    let next = builder
      .build_int_add(idx, i64_t.const_int(1, false), "next")
      .map_err(|e| e.to_string())?;
    builder
      .build_store(idx_slot, next)
      .map_err(|e| e.to_string())?;
    builder
      .build_unconditional_branch(cond_bb)
      .map_err(|e| e.to_string())?;

    builder.position_at_end(end_bb);
    let result = builder
      .build_load(result_ty, result_slot, "for_value")
      .map_err(|e| e.to_string())?;
    CompiledVal::from_basic_kind(result, final_kind)
  }
}
