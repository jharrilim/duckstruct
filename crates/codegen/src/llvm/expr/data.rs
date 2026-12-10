//! Building values (array, object and struct literals, lambdas) and reading their parts (fields, array elements).

use super::super::*;

impl<'tycheck> LlvmGenerator<'tycheck> {
  /// `new Name { field: value, ... }`: an object whose layout carries the struct's name
  /// (so trait methods and function versions can tell structs apart), with the fields
  /// sorted like any object's.
  pub(crate) fn compile_struct_instance<'ctx>(
    &self,
    expr_node: &TypedExpr,
    _expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::StructInstance { name, fields } = expr_node else {
      unreachable!("compile_struct_instance called on another expression")
    };
    let Cx {
      context, builder, ..
    } = *cx;

    let mut vals = Vec::with_capacity(fields.len());
    for (field_name, field_idx) in fields {
      let v = self.compile_expr(field_idx, cx, locals)?;
      vals.push((field_name.clone(), v));
    }
    vals.sort_by(|a, b| a.0.cmp(&b.0));
    let kinds = vals
      .iter()
      .map(|(n, v)| {
        Kind::of(v).map(|k| (n.clone(), k)).map_err(|_| {
          format!(
            "LLVM backend: struct field `{}` can't hold {:?} values yet",
            n, v
          )
        })
      })
      .collect::<Result<Vec<_>, _>>()?;
    let shape = self.intern_shape(Shape {
      name: Some(name.clone()),
      fields: kinds,
    });
    let st = self
      .kind_type(Kind::Object(shape), context)
      .into_struct_type();
    let mut agg: AggregateValueEnum = st.get_undef().into();
    for (i, (field_name, v)) in vals.iter().enumerate() {
      agg = builder
        .build_insert_value(
          agg,
          v.as_basic().expect("field value"),
          i as u32,
          field_name,
        )
        .map_err(|e| e.to_string())?;
    }
    Ok(CompiledVal::Object {
      value: agg.into_struct_value(),
      shape,
    })
  }

  /// Element `index` of an array (destructuring `let [a, b] = xs`), checked against the
  /// runtime length: a short array aborts the program.
  pub(crate) fn compile_array_element<'ctx>(
    &self,
    expr_node: &TypedExpr,
    _expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::ArrayElement { array, index, .. } = expr_node else {
      unreachable!("compile_array_element called on another expression")
    };
    let Cx {
      context,
      module,
      builder,
      ..
    } = *cx;

    let (value, arr) = match self.compile_expr(array, cx, locals)? {
      CompiledVal::Array { value, arr } => (value, arr),
      other => {
        return Err(format!(
          "LLVM backend: can't destructure {:?} as an array",
          Kind::of(&other)
        ))
      }
    };
    let elem_kind = self
      .array_elem(arr)
      .ok_or_else(|| "LLVM backend: can't destructure an empty array".to_string())?;
    let elem_ty = self.kind_type(elem_kind, context);
    let (data, len) = array::array_parts(builder, value)?;
    let i64_t = context.i64_type();
    let idx = i64_t.const_int(*index as u64, false);
    let in_bounds = builder
      .build_int_compare(inkwell::IntPredicate::ULT, idx, len, "in_bounds")
      .map_err(|e| e.to_string())?;
    let func = builder
      .get_insert_block()
      .and_then(|bb| bb.get_parent())
      .ok_or_else(|| "LLVM backend: array element outside of a function".to_string())?;
    let ok_bb = context.append_basic_block(func, "elem_ok");
    let short_bb = context.append_basic_block(func, "elem_short");
    builder
      .build_conditional_branch(in_bounds, ok_bb, short_bb)
      .map_err(|e| e.to_string())?;
    builder.position_at_end(short_bb);
    let abort = module.get_function("abort").unwrap_or_else(|| {
      let f = module.add_function("abort", context.void_type().fn_type(&[], false), None);
      f.set_linkage(inkwell::module::Linkage::External);
      f
    });
    builder
      .build_call(abort, &[], "")
      .map_err(|e| e.to_string())?;
    builder.build_unreachable().map_err(|e| e.to_string())?;
    builder.position_at_end(ok_bb);
    let elem = array::load_element(builder, elem_ty, data, idx)?;
    CompiledVal::from_basic_kind(elem, elem_kind)
  }

  /// A lambda: capture the locals its body refers to (other than its own parameters).
  pub(crate) fn compile_lambda<'ctx>(
    &self,
    expr_node: &TypedExpr,
    expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::FunctionDef(fd) = expr_node else {
      unreachable!("compile_lambda called on another expression")
    };
    let Cx {
      context, builder, ..
    } = *cx;

    let mut names = std::collections::HashSet::new();
    self.referenced_names(&fd.body, &mut names);
    let mut captured: Vec<(String, CompiledVal<'ctx>)> = names
      .into_iter()
      .filter(|n| !fd.params.contains_key(n))
      .filter_map(|n| locals.get(&n).map(|v| (n, *v)))
      .collect();
    captured.sort_by(|a, b| a.0.cmp(&b.0));
    let captures = captured
      .iter()
      .map(|(n, v)| {
        Kind::of(v)
          .map(|k| (n.clone(), k))
          .map_err(|_| format!("LLVM backend: closures can't capture `{}` ({:?}) yet", n, v))
      })
      .collect::<Result<Vec<_>, _>>()?;
    let shape = self.intern_func(FuncShape {
      def: *expr_idx,
      name: fd.name.clone(),
      captures,
    })?;
    let values: Vec<CompiledVal<'ctx>> = captured.into_iter().map(|(_, v)| v).collect();
    self.function_value(shape, &values, context, builder)
  }

  pub(crate) fn compile_array_literal<'ctx>(
    &self,
    expr_node: &TypedExpr,
    _expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::Array {
      vals: Some(idxs), ..
    } = expr_node
    else {
      unreachable!("compile_array_literal called on another expression")
    };
    let Cx {
      context,
      module,
      builder,
      ..
    } = *cx;

    let mut elems = Vec::with_capacity(idxs.len());
    for idx in idxs {
      let v = self.compile_expr(idx, cx, locals)?;
      elems.push(v);
    }
    let arr = self.array_kind_of(&elems)?;
    let elem_ty = self.array_elem(arr).map(|k| self.kind_type(k, context));
    let vals: Vec<BasicValueEnum> = elems
      .iter()
      .map(|v| v.as_basic().expect("array element"))
      .collect();
    let value = array::build_array(context, module, builder, elem_ty, &vals)?;
    Ok(CompiledVal::Array { value, arr })
  }

  pub(crate) fn compile_object<'ctx>(
    &self,
    expr_node: &TypedExpr,
    _expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::Object { fields, .. } = expr_node else {
      unreachable!("compile_object called on another expression")
    };
    let Cx {
      context, builder, ..
    } = *cx;

    let mut vals = Vec::with_capacity(fields.len());
    for (field_name, field_idx) in fields {
      let v = self.compile_expr(field_idx, cx, locals)?;
      vals.push((field_name.clone(), v));
    }
    // Same field order as the shape, so equal layouts get equal LLVM types.
    vals.sort_by(|a, b| a.0.cmp(&b.0));
    let kinds = vals
      .iter()
      .map(|(n, v)| {
        Kind::of(v).map(|k| (n.clone(), k)).map_err(|_| {
          format!(
            "LLVM backend: object field `{}` can't hold {:?} values yet",
            n, v
          )
        })
      })
      .collect::<Result<Vec<_>, _>>()?;
    let shape = self.intern_shape(Shape {
      name: None,
      fields: kinds,
    });
    let st = self
      .kind_type(Kind::Object(shape), context)
      .into_struct_type();
    let mut agg: AggregateValueEnum = st.get_undef().into();
    for (i, (field_name, v)) in vals.iter().enumerate() {
      agg = builder
        .build_insert_value(
          agg,
          v.as_basic().expect("scalar field"),
          i as u32,
          field_name,
        )
        .map_err(|e| e.to_string())?;
    }
    Ok(CompiledVal::Object {
      value: agg.into_struct_value(),
      shape,
    })
  }

  pub(crate) fn compile_field_access<'ctx>(
    &self,
    expr_node: &TypedExpr,
    _expr_idx: &TypedDatabaseIdx,
    cx: &Cx<'_, 'ctx>,
    locals: &HashMap<String, CompiledVal<'ctx>>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let TypedExpr::ObjectFieldAccess { object, field, .. } = expr_node else {
      unreachable!("compile_field_access called on another expression")
    };
    let Cx { builder, .. } = *cx;

    let obj = self.compile_expr(object, cx, locals)?;
    let (value, shape) = match obj {
      CompiledVal::Object { value, shape } => (value, self.shape(shape)),
      other => {
        return Err(format!(
          "LLVM backend: can't read field `{}` of {:?}",
          field, other
        ))
      }
    };
    let (index, kind) = shape
      .fields
      .iter()
      .enumerate()
      .find(|(_, (name, _))| name == field)
      .map(|(i, (_, k))| (i, *k))
      .ok_or_else(|| format!("LLVM backend: object has no field `{}`", field))?;
    let v = builder
      .build_extract_value(value, index as u32, field)
      .map_err(|e| e.to_string())?;
    CompiledVal::from_basic_kind(v, kind)
  }
}
