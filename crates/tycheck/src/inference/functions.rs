use super::*;
use diagnostics::Diagnostic;

impl TyCheck {
  pub(super) fn infer_function_def(
    &mut self,
    scope: &mut Scope,
    name: &str,
    value: &DatabaseIdx,
    pub_vis: bool,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedStmt {
    let (params, param_types, ret, body, ast) = match self.hir_db.get_expr(value).clone() {
      Expr::Function {
        name: _,
        params,
        param_types,
        ret,
        body,
        ast,
      } => (params, param_types, ret, body, ast),
      _ => unreachable!("Function definition must be a function"),
    };
    let func_value = self.infer_function(
      scope,
      &Some(name.to_string()),
      &params,
      &param_types,
      &ret,
      &body,
      &ast,
      module_map,
    );
    scope.define(name.to_string(), func_value);
    TypedStmt::FunctionDef {
      name: name.to_string(),
      value: func_value,
      pub_vis,
    }
  }

  pub(super) fn refine_function_parameter_method_from_call(
    &mut self,
    param_idx: &TypedDatabaseIdx,
    method: &str,
    args: &[TypedDatabaseIdx],
    _ast: &ast::expr::FunctionCall,
  ) -> Result<(), String> {
    let arg_tys: Vec<Ty> = args.iter().map(|a| self.ty_db.expr(a).ty()).collect();
    let call_sig = Ty::Function {
      params: arg_tys,
      ret: Some(Box::new(Ty::Generic)),
    };
    let orig = self.ty_db.expr(param_idx).ty().clone();
    let next = match orig {
      Ty::Generic => Ty::Object(Some(index_map!(method.to_string() => call_sig.clone()))),
      Ty::Object(None) => Ty::Object(Some(index_map!(method.to_string() => call_sig.clone()))),
      Ty::Object(Some(fs)) => {
        let merged = match fs.get(method) {
          None | Some(Ty::Generic) => call_sig.clone(),
          Some(Ty::Function {
            params: ep,
            ret: er,
          }) => {
            let Ty::Function {
              params: cp,
              ret: cr,
            } = &call_sig
            else {
              unreachable!()
            };
            if ep.len() != cp.len() {
              return Err(format!(
                "`.{}()` is called with {} argument{} here, but with {} before",
                method,
                cp.len(),
                if cp.len() == 1 { "" } else { "s" },
                ep.len()
              ));
            }
            Ty::Function {
              params: ep
                .iter()
                .zip(cp.iter())
                .map(|(e, c)| if e == c { e.clone() } else { Ty::Generic })
                .collect(),
              ret: match (er.as_ref(), cr.as_ref()) {
                (Some(e), Some(c)) if e == c => er.clone(),
                _ => Some(Box::new(Ty::Generic)),
              },
            }
          }
          Some(bad) => {
            return Err(format!(
              "`.{}()` is called, but this parameter's `{}` is used as a `{}`",
              method,
              method,
              bad.written()
            ));
          }
        };
        let mut fs = fs;
        fs.insert(method.to_string(), merged);
        Ty::Object(Some(fs))
      }
      other => {
        return Err(format!(
          "`.{}()` is called on a parameter used as a `{}`",
          method,
          other.written()
        ))
      }
    };
    self.ty_db.expr_mut(param_idx).replace_ty(next);
    Ok(())
  }

  #[allow(clippy::too_many_arguments)]
  pub(super) fn infer_function(
    &mut self,
    scope: &mut Scope,
    name: &Option<String>,
    params: &[String],
    param_types: &[Option<hir::ty::TypeExpr>],
    ret: &Option<hir::ty::TypeExpr>,
    body: &DatabaseIdx,
    _ast: &ast::expr::Function,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let params: FxIndexMap<String, TypedDatabaseIdx> = params
      .iter()
      .enumerate()
      .map(|(i, name)| {
        // An annotated parameter starts as (and stays) its written type; an unannotated
        // one starts unknown and its type is learned from how the body uses it.
        let idx = match param_types.get(i).and_then(Option::as_ref) {
          Some(annotation) => {
            let ty = self.resolve_type(annotation, module_map);
            let idx = self.ty_db.alloc(TypedExpr::FunctionParameter {
              name: name.clone(),
              ty,
            });
            self.annotated_params.insert(idx);
            idx
          }
          None => scope.def(name).unwrap_or_else(|| {
            self.ty_db.alloc(TypedExpr::FunctionParameter {
              name: name.clone(),
              ty: Ty::Generic,
            })
          }),
        };
        (name.clone(), idx)
      })
      .collect();
    if let Some(name) = name {
      scope.push_named_frame(name.to_string());
    } else {
      scope.push_function_frame();
    }
    scope.define_args(&params);
    let body_idx = self.infer_expr(scope, body, module_map);
    let mut body_ty = self.ty_db.expr(&body_idx).ty();
    // `f name(...): Type`: the body must produce that type. When the body's type isn't
    // known here, the function is taken to return the declared type.
    if let Some(annotation) = ret {
      let declared = self.resolve_type(annotation, module_map);
      if !self.conforms(&body_ty, &declared, module_map) && !matches!(body_ty, Ty::Error) {
        let what = name
          .as_deref()
          .map(|n| format!("`{}`", n))
          .unwrap_or_else(|| "this function".to_string());
        self.diagnostics.push(
          Diagnostic::error(
            "type::mismatch",
            format!("{} returns the wrong type", what),
            self.hir_db.get_expr(body).span(),
          )
          .with_primary_label(format!(
            "expected `{}`, found `{}`",
            declared.written(),
            body_ty.written()
          ))
          .with_label(
            self.type_span(annotation),
            format!(
              "{} is declared to return `{}` here",
              what,
              declared.written()
            ),
          ),
        );
      } else if matches!(body_ty, Ty::Generic) {
        body_ty = declared;
      }
    }
    // An async function (its body contains `await`) gives a task of its body's value.
    if self.ty_db.contains_await(&body_idx) {
      body_ty = Ty::Task(Box::new(body_ty));
    }
    let ty = Ty::Function {
      ret: Some(Box::new(body_ty)),
      params: params
        .iter()
        .map(|(_, v)| self.ty_db.expr(v).ty())
        .collect(),
    };
    let expr = TypedExpr::FunctionDef(FunctionDef {
      name: name.clone(),
      params,
      body: body_idx,
      body_hir: *body,
      closure_scope: scope.flatten(),
      ty,
    });
    scope.pop_frame();
    self.ty_db.alloc(expr)
  }
}
