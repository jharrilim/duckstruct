//! User function versions: one LLVM function per combination of argument kinds (and, for
//! closures, captured kinds), compiled on first use; function values; and calls through
//! them.

use std::collections::HashMap;

use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::types::{BasicMetadataTypeEnum, BasicType};
use inkwell::values::{
  AggregateValueEnum, BasicMetadataValueEnum, BasicValue, FunctionValue, ValueKind,
};
use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{FunctionDef, Ty, TypedExpr, TypedStmt},
};

use super::array::CompiledVal;
use super::{Cx, Kind, LlvmGenerator};

impl<'tycheck> LlvmGenerator<'tycheck> {
  /// Names a function body refers to (variables, parameters), including inside nested
  /// lambdas. A lambda captures the ones that are locals where it is created.
  pub(crate) fn referenced_names(
    &self,
    idx: &TypedDatabaseIdx,
    out: &mut std::collections::HashSet<String>,
  ) {
    let mut visit = |i: &TypedDatabaseIdx| self.referenced_names(i, out);
    match self.tycheck.ty_db.expr(idx) {
      TypedExpr::VariableRef { var, .. } => {
        out.insert(var.clone());
      }
      TypedExpr::FunctionParameter { name, .. } => {
        out.insert(name.clone());
      }
      TypedExpr::Array { vals, .. } => vals.iter().flatten().for_each(visit),
      TypedExpr::Binary { lhs, rhs, .. } => {
        visit(lhs);
        visit(rhs);
      }
      TypedExpr::Unary { expr, .. } => visit(expr),
      TypedExpr::Block { stmts, .. } => {
        for st in stmts {
          match st {
            TypedStmt::Expr(e) | TypedStmt::VariableDef { value: e, .. } => visit(e),
            _ => {}
          }
        }
      }
      TypedExpr::FunctionDef(fd) => visit(&fd.body),
      TypedExpr::FunctionCall { def, args, .. } => {
        visit(def);
        args.iter().for_each(visit);
      }
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        visit(condition);
        visit(then_branch);
        visit(else_branch);
      }
      TypedExpr::Object { fields, .. } => fields.values().for_each(visit),
      TypedExpr::ObjectFieldAccess { object, .. } => visit(object),
      TypedExpr::ArrayElement { array, .. } => visit(array),
      TypedExpr::DynamicMethodCall { receiver, args, .. } => {
        visit(receiver);
        args.iter().for_each(visit);
      }
      TypedExpr::For {
        iterable,
        where_clause,
        acc_init,
        body,
        ..
      } => {
        visit(iterable);
        where_clause.iter().for_each(&mut visit);
        acc_init.iter().for_each(&mut visit);
        visit(body);
      }
      _ => {}
    }
  }

  /// The LLVM function for user function `name` called with arguments of `arg_kinds`,
  /// compiling it on first use. `ret_ty` is the call's type from the type checker, which
  /// decides the LLVM return type (`Void` and unknown types return a number).
  #[allow(clippy::too_many_arguments)]
  pub(crate) fn user_function<'ctx>(
    &self,
    name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    ret_ty: &Ty,
    cx: &Cx<'_, 'ctx>,
  ) -> Result<(FunctionValue<'ctx>, Kind), String> {
    let Cx {
      context,
      module,
      builder,
      ..
    } = *cx;
    if arg_kinds.len() != def.params.len() {
      return Err(format!(
        "LLVM backend: `{}` takes {} arguments but got {}",
        name,
        def.params.len(),
        arg_kinds.len()
      ));
    }
    // A closure's version also depends on what it captured; its captures arrive as one
    // struct, the first LLVM parameter.
    let closure = self.capturing(closure);
    let llvm_name = self.version_name(name, def, closure, arg_kinds);
    // Already compiled, or being compiled further up (a recursive call).
    if let Some(f) = module.get_function(&llvm_name) {
      let kind = self
        .ret_kinds
        .borrow()
        .get(&llvm_name)
        .copied()
        .unwrap_or(Kind::Number);
      return Ok((f, kind));
    }

    let ret_kind = match ret_ty {
      other => match self.kind_from_ty(other) {
        Some(kind) => kind,
        // The type checker couldn't pin the result down (e.g. an object whose fields
        // depend on a parameter, or a `print` body): compile the body once in a throwaway
        // function to see what it produces. A recursive call while doing so falls back to
        // a number.
        None if self.probing.borrow().contains(&llvm_name) => Kind::Number,
        None => {
          self.probing.borrow_mut().push(llvm_name.clone());
          let globals_before: Vec<String> = module
            .get_globals()
            .map(|g| g.get_name().to_string_lossy().into_owned())
            .collect();
          let probe = module.add_function(
            &format!("{}.probe", llvm_name),
            context.void_type().fn_type(
              &self.version_param_types(closure, arg_kinds, context),
              false,
            ),
            None,
          );
          let probed = self.compile_body_into(probe, def, closure, arg_kinds, cx);
          self.probing.borrow_mut().pop();
          // SAFETY: nothing refers to the probe; it was only built to learn the body's kind.
          unsafe { probe.delete() };
          // Drop constants (string literals, printf formats) only the probe used, so the
          // real compile doesn't leave unused copies behind.
          let mut global = module.get_first_global();
          while let Some(g) = global {
            global = g.get_next_global();
            if !globals_before.contains(&g.get_name().to_string_lossy().into_owned())
              && g.as_pointer_value().get_first_use().is_none()
            {
              // SAFETY: the global has no uses left.
              unsafe { g.delete() };
            }
          }
          Kind::of(&probed?.0)?
        }
      },
    };
    let ret_llvm = self.kind_type(ret_kind, context);
    let param_tys = self.version_param_types(closure, arg_kinds, context);
    let func = module.add_function(&llvm_name, ret_llvm.fn_type(&param_tys, false), None);
    self
      .ret_kinds
      .borrow_mut()
      .insert(llvm_name.clone(), ret_kind);

    let (val, body_end) = self.compile_body_into(func, def, closure, arg_kinds, cx)?;
    match val.as_basic() {
      Some(bv)
        if Kind::of(&val)
          .ok()
          .and_then(|k| self.join_kinds(ret_kind, k))
          .is_some() =>
      {
        // A function declared to return `[]` may return an array with elements.
        let ret_kind = self
          .join_kinds(ret_kind, Kind::of(&val)?)
          .expect("kinds joined");
        self
          .ret_kinds
          .borrow_mut()
          .insert(llvm_name.clone(), ret_kind);
        // `compile_body_into` restored the caller's position; return from where the body
        // ended.
        let saved_block = builder.get_insert_block();
        builder.position_at_end(body_end);
        builder.build_return(Some(&bv)).map_err(|e| e.to_string())?;
        if let Some(bb) = saved_block {
          builder.position_at_end(bb);
        }
        Ok((func, ret_kind))
      }
      Some(_) => Err(format!(
        "LLVM backend: body of `{}` does not produce its declared return type",
        name
      )),
      None => Err("LLVM backend: function body produced an array value".to_string()),
    }
  }

  /// `closure`, if it captured anything (a closure that didn't is called like a plain
  /// function).
  pub(crate) fn capturing(&self, closure: Option<usize>) -> Option<usize> {
    closure.filter(|id| !self.func_shape(*id).captures.is_empty())
  }

  /// The LLVM name of `name`'s version for `arg_kinds` (and, for a closure that captured
  /// something, its function shape): `f_name`, `f_name__sn`, `f_name__k3__n`, ...
  pub(crate) fn version_name(
    &self,
    name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
  ) -> String {
    let mut base = format!("f_{}", name.replace('-', "_"));
    // Trait impl methods aren't top-level definitions and can share a name with one (or
    // with each other), so tell them apart by where they are defined.
    let is_top_level = matches!(
      self.tycheck.ty_db.definition_expr(name),
      Some(TypedExpr::FunctionDef(top)) if std::ptr::eq(top, def)
    );
    if !is_top_level {
      base = format!("{}_impl{}", base, u32::from(def.body.into_raw()));
    }
    if let Some(id) = closure {
      base = format!("{}__k{}", base, id);
    }
    if arg_kinds.iter().all(|k| *k == Kind::Number) {
      base
    } else {
      format!(
        "{}__{}",
        base,
        arg_kinds.iter().map(|k| k.code()).collect::<String>()
      )
    }
  }

  /// Call function value `value` with `args`: a direct call to the version of its function
  /// for what it captured and the argument kinds.
  #[allow(clippy::too_many_arguments)]
  pub(crate) fn call_function_value<'ctx>(
    &self,
    value: CompiledVal<'ctx>,
    args: Vec<CompiledVal<'ctx>>,
    ret_ty: &Ty,
    cx: &Cx<'_, 'ctx>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let Cx { builder, .. } = *cx;
    let (env, shape_id) = match value {
      CompiledVal::Func { env, shape } => (env, shape),
      other => {
        return Err(format!(
          "LLVM backend: can't call {:?}; it is not a function",
          Kind::of(&other)
        ))
      }
    };
    let shape = self.func_shape(shape_id);
    let fn_def = match self.tycheck.ty_db.expr(&shape.def) {
      TypedExpr::FunctionDef(fd) => fd,
      _ => return Err("LLVM backend: function value without a definition".to_string()),
    };
    let kinds = args.iter().map(Kind::of).collect::<Result<Vec<_>, _>>()?;
    let name = shape.name.as_deref().unwrap_or("lambda");
    let (func, ret_kind) = self.user_function(name, fn_def, Some(shape_id), &kinds, ret_ty, cx)?;
    let mut call_args: Vec<BasicMetadataValueEnum> = Vec::with_capacity(args.len() + 1);
    if !shape.captures.is_empty() {
      call_args.push(env.into());
    }
    call_args.extend(
      args
        .iter()
        .map(|v| -> BasicMetadataValueEnum { v.as_basic().expect("scalar argument").into() }),
    );
    let call = builder
      .build_call(func, &call_args, "call")
      .map_err(|e| e.to_string())?;
    match call.try_as_basic_value() {
      ValueKind::Basic(bv) => CompiledVal::from_basic_kind(bv, ret_kind),
      _ => Err("call must return a value".to_string()),
    }
  }

  /// A function value for `shape`, packing `captured` (in the shape's order) into its struct.
  pub(crate) fn function_value<'ctx>(
    &self,
    shape: usize,
    captured: &[CompiledVal<'ctx>],
    context: &'ctx Context,
    builder: &Builder<'ctx>,
  ) -> Result<CompiledVal<'ctx>, String> {
    let st = self
      .kind_type(Kind::Func(shape), context)
      .into_struct_type();
    let mut agg: AggregateValueEnum = st.get_undef().into();
    for (i, v) in captured.iter().enumerate() {
      agg = builder
        .build_insert_value(
          agg,
          v.as_basic().expect("captured scalar"),
          i as u32,
          "capture",
        )
        .map_err(|e| e.to_string())?;
    }
    Ok(CompiledVal::Func {
      env: agg.into_struct_value(),
      shape,
    })
  }

  /// LLVM parameter types of a function version: the closure's captures struct (if it
  /// captured anything) followed by the arguments.
  pub(crate) fn version_param_types<'ctx>(
    &self,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    context: &'ctx Context,
  ) -> Vec<BasicMetadataTypeEnum<'ctx>> {
    closure
      .map(|id| self.kind_type(Kind::Func(id), context))
      .into_iter()
      .chain(arg_kinds.iter().map(|k| self.kind_type(*k, context)))
      .map(|t| t.into())
      .collect()
  }

  /// Compile `def`'s body into `func`'s new entry block with its parameters bound by
  /// `arg_kinds`, returning the body's value and the block it ended in. Leaves the builder
  /// where it was.
  #[allow(clippy::too_many_arguments)]
  pub(crate) fn compile_body_into<'ctx>(
    &self,
    func: FunctionValue<'ctx>,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
    cx: &Cx<'_, 'ctx>,
  ) -> Result<(CompiledVal<'ctx>, BasicBlock<'ctx>), String> {
    let Cx {
      context, builder, ..
    } = *cx;
    let saved_block = builder.get_insert_block();
    let entry = context.append_basic_block(func, "entry");
    builder.position_at_end(entry);
    let mut fn_locals: HashMap<String, CompiledVal<'ctx>> = HashMap::new();
    // A closure's captures come first, as one struct; unpack them into locals.
    let first_arg = if let Some(id) = closure {
      let env = func
        .get_nth_param(0)
        .expect("captures parameter")
        .into_struct_value();
      for (i, (cap_name, cap_kind)) in self.func_shape(id).captures.iter().enumerate() {
        let v = builder
          .build_extract_value(env, i as u32, cap_name)
          .map_err(|e| e.to_string())?;
        fn_locals.insert(
          cap_name.clone(),
          CompiledVal::from_basic_kind(v, *cap_kind)?,
        );
      }
      1
    } else {
      0
    };
    for (i, (param_name, _)) in def.params.iter().enumerate() {
      let param = func
        .get_nth_param(first_arg + i as u32)
        .expect("declared parameter");
      fn_locals.insert(
        param_name.clone(),
        CompiledVal::from_basic_kind(param, arg_kinds[i])?,
      );
    }
    let body = self.compile_expr(&def.body, cx, &fn_locals);
    let end = builder.get_insert_block().expect("builder is positioned");
    if let Some(bb) = saved_block {
      builder.position_at_end(bb);
    }
    body.map(|v| (v, end))
  }
}
