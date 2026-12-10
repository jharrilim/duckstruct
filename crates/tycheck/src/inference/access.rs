use super::*;

impl TyCheck {
  pub(super) fn infer_path_ref(
    &mut self,
    scope: &mut Scope,
    path: &[String],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    if path.is_empty() {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    if path.len() == 1 {
      return self.infer_variable_ref(scope, &path[0]);
    }
    if let Some(map) = module_map {
      let mod_key = path[0..path.len() - 1].join("::");
      if let Some(dep) = map.get(&mod_key) {
        let item_name = path.last().unwrap();
        if let Some(typed_stmt) = dep.ty_db.definition(item_name) {
          let is_pub = match typed_stmt {
            TypedStmt::VariableDef { pub_vis, .. }
            | TypedStmt::FunctionDef { pub_vis, .. }
            | TypedStmt::StructDef { pub_vis, .. }
            | TypedStmt::TraitDef { pub_vis, .. } => *pub_vis,
            _ => false,
          };
          if is_pub {
            let ty = dep.ty_db.expr(typed_stmt.value()).ty().clone();
            return self.ty_db.alloc(TypedExpr::VariableRef {
              var: item_name.clone(),
              ty,
            });
          }
        }
      }
    }
    self.ty_db.alloc(TypedExpr::Error)
  }

  pub(super) fn infer_struct_literal(
    &mut self,
    scope: &mut Scope,
    type_expr: &DatabaseIdx,
    fields: &FxIndexMap<String, DatabaseIdx>,
    ast: &ast::expr::StructLiteral,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let hir_db = Rc::clone(&self.hir_db);
    let struct_name = match hir_db.get_expr(type_expr) {
      Expr::VariableRef { var, .. } => {
        let Some(def) = scope.def(var) else {
          self
            .diagnostics
            .push_error("type::error", format!("undefined `{}`", var), ast.span());
          return self.ty_db.alloc(TypedExpr::Error);
        };
        match self.ty_db.expr(&def) {
          TypedExpr::StructConstructor { name } => name.clone(),
          _ => {
            self.diagnostics.push_error(
              "type::error",
              format!("`{}` is not a struct type", var),
              ast.span(),
            );
            return self.ty_db.alloc(TypedExpr::Error);
          }
        }
      }
      Expr::PathRef { path, .. } => {
        let Some(map) = module_map else {
          self
            .diagnostics
            .push_error("type::error", "unknown module path".to_string(), ast.span());
          return self.ty_db.alloc(TypedExpr::Error);
        };
        if path.len() < 2 {
          self.diagnostics.push_error(
            "type::error",
            "invalid struct literal type".to_string(),
            ast.span(),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let mod_key = path[0..path.len() - 1].join("::");
        let item_name = path.last().unwrap();
        let Some(dep) = map.get(&mod_key) else {
          self.diagnostics.push_error(
            "type::error",
            format!("unknown module `{}`", mod_key),
            ast.span(),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        };
        let Some(typed_stmt) = dep.ty_db.definition(item_name) else {
          self.diagnostics.push_error(
            "type::error",
            format!("unknown item `{}`", item_name),
            ast.span(),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        };
        match typed_stmt {
          TypedStmt::StructDef {
            name,
            pub_vis: true,
            ..
          } => name.clone(),
          TypedStmt::StructDef { pub_vis: false, .. } => {
            self.diagnostics.push_error(
              "type::error",
              format!("struct `{}` is not public", item_name),
              ast.span(),
            );
            return self.ty_db.alloc(TypedExpr::Error);
          }
          _ => {
            self.diagnostics.push_error(
              "type::error",
              format!("`{}` is not a struct in this module", item_name),
              ast.span(),
            );
            return self.ty_db.alloc(TypedExpr::Error);
          }
        }
      }
      _ => {
        self.diagnostics.push_error(
          "type::error",
          "invalid struct literal type".to_string(),
          ast.span(),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
    };
    // Exactly the declared fields, each of its declared type.
    let declared = self
      .struct_fields_of(&struct_name, module_map)
      .unwrap_or_default();
    let mut typed_fields = FxIndexMap::default();
    for (field, value) in fields {
      let typed = self.infer_expr(scope, value, module_map);
      match declared.iter().find(|(n, _)| n == field) {
        None => self.diagnostics.push_error(
          "type::struct_field",
          format!("struct `{}` has no field `{}`", struct_name, field),
          ast.span(),
        ),
        Some((_, declared_ty)) => {
          let actual = self.ty_db.expr(&typed).ty();
          if !self.conforms(&actual, declared_ty, module_map) {
            self.diagnostics.push_error(
              "type::struct_field",
              format!(
                "field `{}` of `{}` must be `{}`, but this is `{}`",
                field, struct_name, declared_ty, actual
              ),
              ast.span(),
            );
          }
        }
      }
      typed_fields.insert(field.clone(), typed);
    }
    let missing: Vec<&str> = declared
      .iter()
      .filter(|(n, _)| !fields.contains_key(n))
      .map(|(n, _)| n.as_str())
      .collect();
    if !missing.is_empty() {
      self.diagnostics.push_error(
        "type::struct_field",
        format!(
          "`new {}` is missing field{} {}",
          struct_name,
          if missing.len() == 1 { "" } else { "s" },
          missing
            .iter()
            .map(|n| format!("`{}`", n))
            .collect::<Vec<_>>()
            .join(", ")
        ),
        ast.span(),
      );
    }
    self.ty_db.alloc(TypedExpr::StructInstance {
      name: struct_name,
      fields: typed_fields,
    })
  }

  pub(super) fn infer_variable_ref(&mut self, scope: &mut Scope, var: &str) -> TypedDatabaseIdx {
    if scope.is_late_binding(var) {
      return self.ty_db.alloc(TypedExpr::VariableRef {
        var: var.to_string(),
        ty: Ty::Generic,
      });
    }
    match scope.def(var) {
      // A use of a `let` (or function, or loop binding) refers to the binding by name, with
      // the definition's type, rather than being the defining expression itself: otherwise
      // code generators re-run that expression (and its side effects) at every use. Its
      // value is still in the type, so folding is unaffected. Call arguments (while
      // following a call into its body) still resolve to the argument expression.
      Some(t)
        if scope.is_definition(var)
          && !matches!(
            self.ty_db.expr(&t),
            TypedExpr::VariableRef { .. } | TypedExpr::Error
          ) =>
      {
        let ty = self.ty_db.expr(&t).ty();
        self.ty_db.alloc(TypedExpr::VariableRef {
          var: var.to_string(),
          ty,
        })
      }
      Some(t) => t,
      None => self.ty_db.alloc(TypedExpr::Error),
    }
  }

  pub(super) fn infer_object_field_access(
    &mut self,
    scope: &mut Scope,
    object: &DatabaseIdx,
    field: &str,
    ast: &ast::expr::ObjectFieldAccess,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let typed_object = self.infer_expr(scope, object, module_map);
    let object_name = self.query_object_name(object).map(str::to_string);
    self.field_access(
      scope,
      typed_object,
      field,
      ast.span(),
      object_name,
      module_map,
    )
  }

  /// Reading `field` of the already-typed `typed_object`. `object_name` names the object
  /// in messages when it is a variable; `span` is where to report problems.
  pub(super) fn field_access(
    &mut self,
    scope: &mut Scope,
    typed_object: TypedDatabaseIdx,
    field: &str,
    span: TextRange,
    object_name: Option<String>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let field_ty = match self.ty_db.expr(&typed_object).ty() {
      Ty::Object(Some(fields)) => match fields.get(field) {
        Some(ty) => ty.clone(),
        None => Ty::Generic,
      },
      // An object whose fields aren't known (e.g. the elements of `[new { w: 1 }, new { w: n }]`
      // joined into one type): the field's type isn't known either.
      Ty::Object(None) => Ty::Generic,
      // A struct instance's field has its declared type.
      Ty::Instance(name) => match self
        .struct_fields_of(&name, module_map)
        .and_then(|fields| fields.into_iter().find(|(n, _)| n == field))
      {
        Some((_, ty)) => ty,
        // Not a field, but a trait method on this struct (`p.area()`): call dispatch
        // resolves it.
        None if self.struct_has_trait_method(&name, field) => Ty::Generic,
        None => {
          self.diagnostics.push_error(
            "type::struct_field",
            format!("struct `{}` has no field `{}`", name, field),
            span,
          );
          Ty::Error
        }
      },
      Ty::Generic => Ty::Generic,
      // A trait-typed value has the trait's methods (their calls are checked against the
      // trait); it has no fields.
      Ty::Trait(name)
        if self
          .trait_requirements
          .get(&name)
          .is_some_and(|methods| methods.contains_key(field)) =>
      {
        Ty::Generic
      }
      // A field of a union: the field of each member, joined into a union (unknown when a
      // member's field type isn't known).
      Ty::Union(members) => {
        let field_tys: Vec<Ty> = members
          .iter()
          .map(|m| match m {
            Ty::Object(Some(fields)) => fields.get(field).cloned().unwrap_or(Ty::Generic),
            Ty::Instance(name) => self
              .struct_fields_of(name, module_map)
              .and_then(|fields| fields.into_iter().find(|(n, _)| n == field))
              .map(|(_, ty)| ty)
              .unwrap_or(Ty::Generic),
            _ => Ty::Generic,
          })
          .collect();
        if field_tys.iter().any(|t| matches!(t, Ty::Generic)) {
          Ty::Generic
        } else {
          Ty::union(field_tys)
        }
      }
      Ty::Array(_) => {
        let receiver_ty = self.ty_db.expr(&typed_object).ty().clone();
        if let Some(desc) = self.lookup_primitive_descriptor(&receiver_ty, field) {
          (desc.signature)(&receiver_ty).unwrap_or_else(|| {
            self.diagnostics.push_error(
              "type::error",
              format!(
                "built-in method `{}` is not valid for receiver type {}",
                field, receiver_ty
              ),
              span,
            );
            Ty::Error
          })
        } else {
          let msg = if self.primitive_methods.is_none() {
            format!(
              "Unknown method `{}` on array (built-in array methods need the compiler stdlib table)",
              field
            )
          } else {
            format!("Unknown method `{}` on array", field)
          };
          self.diagnostics.push_error("type::error", msg, span);
          Ty::Error
        }
      }
      ty => {
        if matches!(
          ty,
          Ty::Generic | Ty::Instance(_) | Ty::Number(_) | Ty::String(_) | Ty::Boolean(_)
        ) {
          // A parameter declared `number`/`string`/`boolean` has no fields, only trait
          // methods implemented for that type.
          let primitive = match &ty {
            Ty::Number(_) => Some("number"),
            Ty::String(_) => Some("string"),
            Ty::Boolean(_) => Some("boolean"),
            _ => None,
          };
          if let Some(primitive) = primitive {
            if self.annotated_params.contains(&typed_object)
              && !self.struct_has_trait_method(primitive, field)
            {
              if let TypedExpr::FunctionParameter { name, .. } = self.ty_db.expr(&typed_object) {
                self.diagnostics.push_error(
                  "type::annotation",
                  format!(
                    "parameter `{}` is declared `{}`, which has no field `{}`",
                    name, primitive, field
                  ),
                  span,
                );
              }
            }
          }
          return self.ty_db.alloc(TypedExpr::ObjectFieldAccess {
            object: typed_object,
            field: field.to_string(),
            ty: Ty::Generic,
          });
        }
        match object_name.as_deref() {
          Some(name) => {
            if let Some(similar_name) = scope.def_name_similar_to(name) {
              self.diagnostics.push_error(
                "type::error",
                format!(
                  "Cannot access field `{}` on {}. Did you mean `{}`?",
                  field, name, similar_name
                ),
                span,
              );
            } else {
              self.diagnostics.push_error(
                "type::error",
                format!("Cannot access field `{}` on {}.", field, name),
                span,
              );
            }
          }
          None => {
            self.diagnostics.push_error(
              "type::error",
              format!("Cannot access field `{}` on {}.", field, ty),
              span,
            );
          }
        }
        Ty::Error
      }
    };
    if !self.is_primitive_builtin_field(&typed_object, field) {
      self.propogate_object_field_constraint(scope, &typed_object, field, &field_ty, span);
    }
    self.ty_db.alloc(TypedExpr::ObjectFieldAccess {
      object: typed_object,
      field: field.to_string(),
      ty: field_ty,
    })
  }

  pub(super) fn propogate_object_field_constraint(
    &mut self,
    scope: &mut Scope,
    object: &TypedDatabaseIdx,
    field: &str,
    field_ty: &Ty,
    span: TextRange,
  ) {
    if self.is_primitive_builtin_field(object, field) {
      return;
    }
    // An annotated parameter keeps the type that was written: reading a field it doesn't
    // declare is an error, not something to learn.
    if let TypedExpr::FunctionParameter { name, ty } = self.ty_db.expr(object).clone() {
      if self.annotated_params.contains(object) {
        let declares = match &ty {
          Ty::Object(Some(fields)) => fields.contains_key(field),
          // A trait's methods (called; the call is checked against the trait).
          Ty::Trait(name) => self
            .trait_requirements
            .get(name)
            .is_some_and(|methods| methods.contains_key(field)),
          Ty::Instance(_) | Ty::Generic | Ty::Error | Ty::Object(None) => true,
          _ => false,
        };
        if !declares {
          self.diagnostics.push_error(
            "type::annotation",
            format!(
              "parameter `{}` is declared `{}`, which has no field `{}`",
              name, ty, field
            ),
            span,
          );
        }
        return;
      }
    }
    match self.ty_db.expr(object) {
      TypedExpr::ObjectFieldAccess {
        object,
        field: inner_field,
        ..
      } => {
        // `a.b.c`: constrain field `c` of whatever `a.b` is. `a` may be the object literal
        // itself or a reference to the `let` holding it.
        let inner_object = match self.ty_db.expr(object) {
          TypedExpr::VariableRef { var, .. } => scope.def(var).unwrap_or(*object),
          _ => *object,
        };
        if let TypedExpr::Object { fields, .. } = self.ty_db.expr(&inner_object) {
          if let Some(field_expr) = fields.get(inner_field) {
            self.propogate_object_field_constraint(
              scope,
              &field_expr.clone(),
              field,
              field_ty,
              span,
            )
          }
        }
      }
      TypedExpr::FunctionCall { ret, .. } => {
        self.propogate_object_field_constraint(scope, &ret.clone(), field, field_ty, span)
      }
      TypedExpr::Block { stmts, .. } => {
        if let Some(last_typed_stmt) = stmts.last() {
          self.propogate_object_field_constraint(
            scope,
            &last_typed_stmt.value().clone(),
            field,
            field_ty,
            span,
          );
        }
      }
      TypedExpr::FunctionParameter { name: var, .. } | TypedExpr::VariableRef { var, .. } => {
        // A struct instance's fields are declared, and a union's or trait-typed value's
        // were checked where they're read: there's no constraint to learn.
        if matches!(
          self.ty_db.expr(object).ty(),
          Ty::Instance(_) | Ty::Union(_) | Ty::Trait(_)
        ) {
          return;
        }
        if let Some(param_idx) = scope.def(var) {
          self
            .ty_db
            .edit_ty(&param_idx, |original_ty| match original_ty {
              Ty::Object(Some(fields)) => {
                let mut fields = fields;
                fields.insert(field.to_string(), field_ty.clone());
                Ty::Object(Some(fields))
              }
              Ty::Object(None) => {
                let fields = index_map!(field.to_string() => field_ty.clone());
                Ty::Object(Some(fields))
              }
              Ty::Generic => {
                let fields = index_map!(field.to_string() => field_ty.clone());
                Ty::Object(Some(fields))
              }
              _ => {
                self.diagnostics.push_error(
                  "type::error",
                  format!(
                    "Cannot access field `{}` on non-object type. Type: {:?}",
                    field, original_ty
                  ),
                  span,
                );
                Ty::Error
              }
            });
        }
      }
      _ => {}
    }
  }

  pub(super) fn query_object_name(&self, idx: &DatabaseIdx) -> Option<&str> {
    let expr = self.hir_db.get_expr(idx);
    let name = match expr {
      Expr::VariableRef { var, .. } => var,
      Expr::Object { .. } => "<anonymous>",
      _ => return None,
    };
    Some(name)
  }
}
