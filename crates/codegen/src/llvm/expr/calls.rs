//! Calls: builtins (`print`, `read`, `write`), array methods, user functions, function values and duck-typed method calls.

use super::super::*;

impl<'tycheck> LlvmGenerator<'tycheck> {
  pub(crate) fn compile_call<'ctx>(
    &self,
    expr_node: &TypedExpr,
    expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::FunctionCall { def, args, ty, .. } = expr_node else {
      unreachable!("compile_call called on another expression")
    };
    let Cx {
      context,
      module,
      builder,
      global_ptrs,
      functions,
      ..
    } = *cx;

    // Replace with the compile-time value only when evaluating it does nothing else.
    if ty.has_value() && self.tycheck.is_pure(expr_idx) {
      if let Ty::Number(Some(v)) = ty {
        return Ok(CompiledVal::Float(context.f64_type().const_float(*v)));
      }
      if let Ty::String(Some(s)) = ty {
        return llvm_nul_terminated_string_literal(context, module, builder, s);
      }
    }
    if let Ty::Array(Some(elems)) = ty {
      if self.tycheck.is_pure(expr_idx) && elems.iter().all(|e| matches!(e, Ty::Number(Some(_)))) {
        let f64_t = context.f64_type();
        let vals: Vec<BasicValueEnum> = elems
          .iter()
          .map(|e| {
            f64_t
              .const_float(if let Ty::Number(Some(n)) = e { *n } else { 0.0 })
              .into()
          })
          .collect();
        let value = array::build_array(context, module, builder, Some(f64_t.into()), &vals)?;
        let arr = self.intern_array(if vals.is_empty() {
          None
        } else {
          Some(Kind::Number)
        });
        return Ok(CompiledVal::Array { value, arr });
      }
    }
    if let TypedExpr::VariableRef { var, .. } = self.tycheck.ty_db.expr(def) {
      let f64_type = context.f64_type();
      if var == "print" && args.len() == 1 {
        let arg_v = self.compile_expr(&args[0], cx, locals)?;
        match arg_v {
          CompiledVal::Float(fv) => {
            let print_fn = functions
              .get("print")
              .copied()
              .ok_or_else(|| "LLVM backend: print builtin missing".to_string())?;
            let _ = builder
              .build_call(
                print_fn,
                &[BasicMetadataValueEnum::FloatValue(fv)],
                "print_f",
              )
              .map_err(|e| e.to_string())?;
            return Ok(CompiledVal::Float(f64_type.const_float(0.0)));
          }
          CompiledVal::String(sp) => {
            let printf_fn = module.get_function("printf").ok_or_else(|| {
              "LLVM backend: printf not declared (include print in externals)".to_string()
            })?;
            let fmt = builder
              .build_global_string_ptr("%s\n", "printf_s_fmt")
              .map_err(|e| e.to_string())?;
            let fmt_ptr = fmt.as_pointer_value();
            let call_args: Vec<BasicMetadataValueEnum> = vec![fmt_ptr.into(), sp.into()];
            let _ = builder
              .build_call(printf_fn, &call_args, "printf_s")
              .map_err(|e| e.to_string())?;
            return Ok(CompiledVal::Float(f64_type.const_float(0.0)));
          }
          CompiledVal::Bool(b) => {
            let printf_fn = module.get_function("printf").ok_or_else(|| {
              "LLVM backend: printf not declared (include print in externals)".to_string()
            })?;
            let fmt = builder
              .build_global_string_ptr("%s\n", "printf_s_fmt")
              .map_err(|e| e.to_string())?;
            let true_str = builder
              .build_global_string_ptr("true", "bool_true")
              .map_err(|e| e.to_string())?;
            let false_str = builder
              .build_global_string_ptr("false", "bool_false")
              .map_err(|e| e.to_string())?;
            let text = builder
              .build_select(
                b,
                true_str.as_pointer_value(),
                false_str.as_pointer_value(),
                "bool_str",
              )
              .map_err(|e| e.to_string())?;
            let call_args: Vec<BasicMetadataValueEnum> =
              vec![fmt.as_pointer_value().into(), text.into()];
            let _ = builder
              .build_call(printf_fn, &call_args, "printf_b")
              .map_err(|e| e.to_string())?;
            return Ok(CompiledVal::Float(f64_type.const_float(0.0)));
          }
          CompiledVal::Array { .. } | CompiledVal::Object { .. } | CompiledVal::Func { .. } => {
            return Err(
              "LLVM backend: print expects a number, boolean or string argument".to_string(),
            );
          }
        }
      }
      if var == "read" && args.len() == 1 {
        let path = self.compile_expr(&args[0], cx, locals)?.into_string()?;
        let read_fn = functions
          .get("read")
          .copied()
          .ok_or_else(|| "LLVM backend: read builtin missing".to_string())?;
        let call = builder
          .build_call(read_fn, &[path.into()], "read_call")
          .map_err(|e| e.to_string())?;
        let pv = match call.try_as_basic_value() {
          ValueKind::Basic(bv) => bv.into_pointer_value(),
          _ => return Err("LLVM backend: read returned no value".to_string()),
        };
        return Ok(CompiledVal::String(pv));
      }
      if var == "write" && args.len() == 2 {
        let p = self.compile_expr(&args[0], cx, locals)?.into_string()?;
        let c = self.compile_expr(&args[1], cx, locals)?.into_string()?;
        let write_fn = functions
          .get("write")
          .copied()
          .ok_or_else(|| "LLVM backend: write builtin missing".to_string())?;
        let call = builder
          .build_call(write_fn, &[p.into(), c.into()], "write_call")
          .map_err(|e| e.to_string())?;
        let fv = match call.try_as_basic_value() {
          ValueKind::Basic(bv) => bv.into_float_value(),
          _ => return Err("LLVM backend: write returned no value".to_string()),
        };
        return Ok(CompiledVal::Float(fv));
      }
    }
    if let TypedExpr::ObjectFieldAccess { object, field, .. } = self.tycheck.ty_db.expr(def) {
      if field == "length" && args.is_empty() {
        let arr = self.compile_expr(object, cx, locals)?;
        return match arr {
          CompiledVal::Array { value, .. } => {
            let (_, len) = array::array_parts(builder, value)?;
            let n = builder
              .build_unsigned_int_to_float(len, context.f64_type(), "length")
              .map_err(|e| e.to_string())?;
            Ok(CompiledVal::Float(n))
          }
          _ => Err("LLVM backend: `.length` requires an array receiver".to_string()),
        };
      }
      if field == "push" && args.len() == 1 {
        let arr = self.compile_expr(object, cx, locals)?;
        let arg = self.compile_expr(&args[0], cx, locals)?;
        return match arr {
          CompiledVal::Array { value, arr } => {
            // Pushing onto `[]` decides the element kind; otherwise it must match.
            let arg_kind = Kind::of(&arg)?;
            match self.array_elem(arr) {
              Some(elem) if elem != arg_kind => return Err(
                "LLVM backend: arrays must hold one kind of value (all numbers, all strings, ...)"
                  .to_string(),
              ),
              _ => {}
            }
            let elem_ty = self.kind_type(arg_kind, context);
            let pushed = array::array_push(
              context,
              module,
              builder,
              value,
              elem_ty,
              arg.as_basic().expect("array element"),
            )?;
            Ok(CompiledVal::Array {
              value: pushed,
              arr: self.intern_array(Some(arg_kind)),
            })
          }
          _ => Err("LLVM backend: `.push` requires an array receiver".to_string()),
        };
      }
    }
    // Is the callee a function *value* (a parameter, a local holding a closure, a call
    // returning one, an object field, a lambda written in place)? Evaluate it first, as
    // JavaScript does. Named functions are called directly below instead.
    let callee_value = match self.tycheck.ty_db.expr(def) {
      TypedExpr::FunctionParameter { name, .. } => Some(
        *locals
          .get(name)
          .ok_or_else(|| format!("LLVM backend: parameter `{}` is not in scope", name))?,
      ),
      TypedExpr::VariableRef { var, .. }
        if locals.contains_key(var) || global_ptrs.contains_key(var) =>
      {
        Some(self.compile_expr(def, cx, locals)?)
      }
      TypedExpr::FunctionDef(FunctionDef { name: None, .. })
      | TypedExpr::FunctionCall { .. }
      | TypedExpr::Block { .. }
      | TypedExpr::Conditional { .. }
      | TypedExpr::ObjectFieldAccess { .. } => Some(self.compile_expr(def, cx, locals)?),
      _ => None,
    };
    let mut arg_vals = Vec::with_capacity(args.len());
    for a in args {
      arg_vals.push(self.compile_expr(a, cx, locals)?);
    }
    // Externals (stdlib builtins) take numbers. User functions get a version per
    // combination of argument types, compiled the first time it is called.
    let external = match self.tycheck.ty_db.expr(def) {
      TypedExpr::VariableRef { var, .. } => functions.get(var.as_str()).copied(),
      _ => None,
    };
    if let Some(value) = callee_value {
      return self.call_function_value(value, arg_vals, ty, cx);
    }
    let (callee, ret_kind) = match external {
      Some(f) => (f, None),
      None => {
        let (name, fn_def) = match self.tycheck.ty_db.expr(def) {
          TypedExpr::FunctionDef(fd @ FunctionDef { name: Some(n), .. }) => (n.as_str(), fd),
          TypedExpr::VariableRef { var, .. } => match self.tycheck.ty_db.definition_expr(var) {
            Some(TypedExpr::FunctionDef(fd)) => (var.as_str(), fd),
            _ => return Err(format!("unknown function: {}", var)),
          },
          _ => return Err("call target must be a named function".to_string()),
        };
        let kinds = arg_vals
          .iter()
          .map(Kind::of)
          .collect::<Result<Vec<_>, _>>()?;
        self
          .user_function(name, fn_def, None, &kinds, ty, cx)
          .map(|(f, k)| (f, Some(k)))?
      }
    };
    let args_meta: Vec<BasicMetadataValueEnum> = match external {
      Some(_) => arg_vals
        .into_iter()
        .map(|v| v.into_float().map(BasicMetadataValueEnum::FloatValue))
        .collect::<Result<_, _>>()?,
      None => arg_vals
        .iter()
        .map(|v| v.as_basic().expect("scalar argument").into())
        .collect(),
    };
    let call_site = builder
      .build_call(callee, &args_meta, "call")
      .map_err(|e| e.to_string())?;
    let result = match call_site.try_as_basic_value() {
      ValueKind::Basic(bv) => bv,
      _ => return Err("call must return a value".to_string()),
    };
    match ret_kind {
      Some(kind) => CompiledVal::from_basic_kind(result, kind),
      None => CompiledVal::from_basic(result),
    }
  }

  /// `receiver.method(args)` where the checker didn't know the receiver's type (a
  /// parameter, say). In this version of the function the receiver's layout is known,
  /// so this is: read the field, then call the function value in it.
  pub(crate) fn compile_dynamic_method_call<'ctx>(
    &self,
    expr_node: &TypedExpr,
    _expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::DynamicMethodCall {
      receiver,
      method,
      args,
      ty,
    } = expr_node
    else {
      unreachable!("compile_dynamic_method_call called on another expression")
    };
    let Cx { builder, .. } = *cx;

    let recv = self.compile_expr(receiver, cx, locals)?;
    let (value, shape) = match recv {
      CompiledVal::Object { value, shape } => (value, self.shape(shape)),
      other => {
        return Err(format!(
          "LLVM backend: can't call method `{}` on {:?}",
          method,
          Kind::of(&other)
        ))
      }
    };
    let (index, kind) = shape
      .fields
      .iter()
      .enumerate()
      .find(|(_, (name, _))| name == method)
      .map(|(i, (_, k))| (i, *k))
      .ok_or_else(|| format!("LLVM backend: object has no method `{}`", method))?;
    let field = builder
      .build_extract_value(value, index as u32, method)
      .map_err(|e| e.to_string())?;
    let callee = CompiledVal::from_basic_kind(field, kind)?;
    let mut arg_vals = Vec::with_capacity(args.len());
    for a in args {
      arg_vals.push(self.compile_expr(a, cx, locals)?);
    }
    self.call_function_value(callee, arg_vals, ty, cx)
  }
}
