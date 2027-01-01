use super::*;
use crate::scope::Reference;
use diagnostics::Diagnostic;

/// Help for a task used where its value is needed.
const AWAIT_HELP: &str = "this is a `Task`: add `await` to wait for its value";

/// The built-in `method` as an error names it: the hidden ones that the `rows` and `tensor` modules'
/// methods are written with go by what those are called.
pub(super) fn shown_method(method: &str) -> &str {
  match method {
    "__dot_at" => "dot",
    "__matmul" => "matmul",
    other => other,
  }
}

impl TyCheck {
  /// `E::A` written as a value: the variant itself when it has no fields; reported when
  /// it has fields (which a struct literal gives) or the enum has no such variant. `None`
  /// when `path` isn't an enum's.
  pub(super) fn enum_variant_value(
    &mut self,
    path: &[String],
    span: TextRange,
  ) -> Option<TypedDatabaseIdx> {
    let [enum_name, variant] = path else {
      return None;
    };
    if !self.enum_variants.contains_key(enum_name) {
      return None;
    }
    let name = format!("{}::{}", enum_name, variant);
    if !self.struct_names.contains(&name) {
      self.push_no_variant(enum_name, variant, span);
      return Some(self.ty_db.alloc(TypedExpr::Error));
    }
    // Its fields as written (the enum's definition may not have been checked yet).
    let fields = self.variant_fields.get(&name).cloned().unwrap_or_default();
    if fields.is_empty() {
      // Its type parameters, if any, stay open (`Option::None` fits any `Option<T>`).
      return Some(self.ty_db.alloc(TypedExpr::StructInstance {
        name: name.into(),
        fields: FxIndexMap::default(),
        args: Vec::new(),
        known: None,
      }));
    }
    let names = fields;
    self.diagnostics.push(
      Diagnostic::error(
        "type::variant_fields",
        format!("`{}` needs its fields", name),
        span,
      )
      .with_primary_label("a variant with fields is built with them".to_string())
      .with_help(match self.positional.get(&name) {
        Some(1) => format!("write `{}(...)`, with its value", name),
        Some(n) => format!("write `{}(...)`, with its {} values", name, n),
        None => format!("write `{} {{ {} }}`", name, names.join(", ")),
      }),
    );
    Some(self.ty_db.alloc(TypedExpr::Error))
  }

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
            return self.import_ref(dep, typed_stmt, item_name);
          }
        }
      }
    }
    self.ty_db.alloc(TypedExpr::Error)
  }

  /// The tuple struct (or an enum's variant like one) that `callee` names, if it does:
  /// `Meters` of `Meters(2)`, not a variable of that name.
  pub(super) fn tuple_struct(&self, scope: &Scope, callee: &DatabaseIdx) -> Option<String> {
    if self.positional.is_empty() {
      return None;
    }
    let name = match self.hir_db.get_expr(callee) {
      Expr::VariableRef { var, .. } => match self.ty_db.expr(&scope.def(var)?) {
        TypedExpr::StructConstructor { name } if name.as_str() == var => name.to_string(),
        _ => return None,
      },
      Expr::PathRef { path, .. } => path.join("::"),
      _ => return None,
    };
    self.positional.contains_key(&name).then_some(name)
  }

  /// `Meters(2)`: the tuple struct `name` built from its values, in order.
  pub(super) fn infer_tuple_struct(
    &mut self,
    scope: &mut Scope,
    name: &str,
    callee: &DatabaseIdx,
    args: &[DatabaseIdx],
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let takes = self.positional.get(name).copied().unwrap_or_default();
    let named = ast.arguments().into_iter().find_map(|a| a.name);
    if named.is_none() && args.len() == takes {
      let values = args.iter().enumerate();
      let fields = values.map(|(i, a)| (i.to_string(), *a)).collect();
      return self.infer_struct_literal(scope, callee, None, &fields, ast, module_map);
    }
    for arg in args {
      self.infer_value(scope, arg, module_map);
    }
    match named {
      Some(field) => self.diagnostics.push(
        Diagnostic::error(
          "type::unknown_parameter",
          format!(
            "`{}` has no field `{}`",
            crate::own_name(name),
            field.text()
          ),
          field.text_range(),
        )
        .with_primary_label("its fields have no names".to_string())
        .with_help("give its values in order".to_string()),
      ),
      None => self.push_arity(
        &format!("`{}`", crate::own_name(name)),
        takes,
        args.len(),
        ast.span(),
      ),
    }
    self.ty_db.alloc(TypedExpr::Error)
  }

  /// `Meters { ... }`, of a tuple struct.
  pub(super) fn push_braces_on_tuple_struct(&mut self, name: &str, span: TextRange) {
    let own = crate::own_name(name);
    self.diagnostics.push(
      Diagnostic::error(
        "type::tuple_struct",
        format!("`{}`'s fields have no names", own),
        span,
      )
      .with_primary_label("built like a struct whose fields do".to_string())
      .with_help(format!("write `{}(...)`, with its values in order", own)),
    );
  }

  pub(super) fn infer_struct_literal(
    &mut self,
    scope: &mut Scope,
    type_expr: &DatabaseIdx,
    base: Option<&DatabaseIdx>,
    fields: &FxIndexMap<String, DatabaseIdx>,
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let hir_db = Rc::clone(&self.hir_db);
    let struct_name = match hir_db.get_expr(type_expr) {
      Expr::VariableRef { var, .. } => {
        let Some(def) = scope.def(var) else {
          self.diagnostics.push_labeled(
            "type::undefined",
            format!("cannot find struct `{}` in this scope", var),
            ast.span(),
            "not found in this scope".to_string(),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        };
        match self.ty_db.expr(&def) {
          TypedExpr::StructConstructor { name } => name.to_string(),
          _ => {
            self.diagnostics.push_labeled(
              "type::not_a_struct",
              format!("`{}` is not a struct", var),
              ast.span(),
              format!(
                "a struct literal needs a struct name, but `{}` is a value",
                var
              ),
            );
            return self.ty_db.alloc(TypedExpr::Error);
          }
        }
      }
      // `E::A { .. }`: one of this module's enums' variants.
      Expr::PathRef { path, .. } if self.struct_names.contains(&path.join("::")) => path.join("::"),
      Expr::PathRef { path, .. }
        if path.len() == 2 && self.enum_variants.contains_key(&path[0]) =>
      {
        self.push_no_variant(&path[0], &path[1], ast.span());
        return self.ty_db.alloc(TypedExpr::Error);
      }
      Expr::PathRef { path, .. } => {
        let Some(map) = module_map else {
          self.diagnostics.push_labeled(
            "type::undefined",
            "cannot find this module".to_string(),
            ast.span(),
            "no modules are loaded here".to_string(),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        };
        if path.len() < 2 {
          self.diagnostics.push_labeled(
            "type::not_a_struct",
            "this is not a struct name".to_string(),
            ast.span(),
            "a struct literal needs a struct name".to_string(),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let mod_key = path[0..path.len() - 1].join("::");
        let item_name = path.last().unwrap();
        let Some(dep) = map.get(&mod_key) else {
          self.diagnostics.push_labeled(
            "type::undefined",
            format!("cannot find module `{}`", mod_key),
            ast.span(),
            "not found".to_string(),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        };
        let Some(typed_stmt) = dep.ty_db.definition(item_name) else {
          self.diagnostics.push_labeled(
            "type::undefined",
            format!("module `{}` has no `{}`", mod_key, item_name),
            ast.span(),
            "not found in the module".to_string(),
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
            self.diagnostics.push(
              Diagnostic::error(
                "type::private",
                format!("struct `{}` is private", item_name),
                ast.span(),
              )
              .with_primary_label(format!("`{}` isn't visible outside its module", item_name))
              .with_help(format!(
                "declare it `pub struct {}` to use it here",
                item_name
              )),
            );
            return self.ty_db.alloc(TypedExpr::Error);
          }
          _ => {
            self.diagnostics.push_labeled(
              "type::not_a_struct",
              format!("`{}` is not a struct", item_name),
              ast.span(),
              "a struct literal needs a struct name".to_string(),
            );
            return self.ty_db.alloc(TypedExpr::Error);
          }
        }
      }
      _ => {
        self.diagnostics.push_labeled(
          "type::not_a_struct",
          "this is not a struct name".to_string(),
          ast.span(),
          "a struct literal needs a struct name".to_string(),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
    };
    if let Some(module) = self.opaque_elsewhere(&struct_name) {
      self.push_opaque(&struct_name, &module, ast.span(), true);
      return self.ty_db.alloc(TypedExpr::Error);
    }
    // A C function pointer is only C's to give: one made up would be called in `unsafe`.
    if self.hir_db.c_function_type(&struct_name) {
      let own = struct_name.rsplit('/').next().unwrap_or(&struct_name);
      self.diagnostics.push(
        Diagnostic::error(
          "type::opaque",
          "a C function pointer can't be made".to_string(),
          ast.span(),
        )
        .with_primary_label(format!("`{}` is a C function pointer's type", own))
        .with_help(
          "only C gives a function pointer: from a C function, a C struct, or `dlsym`".to_string(),
        ),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    // Exactly the declared fields, each of its declared type.
    let declared = self
      .struct_fields_of(&struct_name, module_map)
      .unwrap_or_default();
    // A generic struct's type parameters, bound from the field values.
    let params = self.params_of(&struct_name, module_map);
    let mut typed_values = Vec::with_capacity(fields.len());
    let mut bindings: FxIndexMap<String, Ty> = FxIndexMap::default();
    // Those of its base that aren't replaced, each as if it were written `field: base.field`.
    let mut typed_fields = FxIndexMap::default();
    if let Some(base) = base {
      if !self.is_struct_base(scope, base, &struct_name, module_map) {
        return self.ty_db.alloc(TypedExpr::Error);
      }
      let span = self.hir_db.get_expr(base).span();
      for (field, declared_ty) in declared.iter().filter(|(n, _)| !fields.contains_key(n)) {
        let object = self.infer_expr(scope, base, module_map);
        let read = self.field_access(scope, object, field, span, None, module_map);
        Self::bind_params(declared_ty, &self.ty_db.expr(&read).ty(), &mut bindings);
        typed_fields.insert(field.clone(), read);
      }
    }
    for (field, value) in fields {
      if let Some((_, declared_ty)) = declared.iter().find(|(n, _)| n == field) {
        self.want_type(value, declared_ty, module_map);
      }
      let typed = self.infer_value(scope, value, module_map);
      if let Some((_, declared_ty)) = declared.iter().find(|(n, _)| n == field) {
        Self::bind_params(declared_ty, &self.ty_db.expr(&typed).ty(), &mut bindings);
      }
      typed_values.push(typed);
    }
    // Fields that are all a `T` are of one type, as an array's elements are: literals among them are
    // what the others are (`Pair { a: 0, b: x }`).
    for param in &params {
      let of_param: Vec<usize> = (0..typed_values.len())
        .filter(|i| {
          let (field, _) = fields.get_index(*i).expect("a value for each field");
          let is = |(n, ty): &(String, Ty)| {
            n == field && matches!(ty, Ty::Param(p) if p.as_str() == param.as_str())
          };
          declared.iter().any(is)
        })
        .collect();
      if of_param.len() < 2 {
        continue;
      }
      let vals: Vec<_> = of_param.iter().map(|i| typed_values[*i]).collect();
      let tys = vals.iter().map(|v| self.ty_db.expr(v).ty()).collect();
      let span = |i: &usize| self.hir_db.get_expr(&fields[*i]).span();
      let spans: Vec<_> = of_param.iter().map(span).collect();
      let (settled, tys) = self.one_number_type(vals.clone(), tys, &spans);
      if settled == vals {
        continue;
      }
      bindings.shift_remove(param.as_str());
      for ((i, value), ty) in of_param.into_iter().zip(settled).zip(tys) {
        typed_values[i] = value;
        Self::bind_params(
          &Ty::Param(crate::typed_hir::Name::from(param.as_str())),
          &ty,
          &mut bindings,
        );
      }
    }
    // The fields left out that have a default: a call of the function that gives it, which
    // was checked against the field's type where it's written.
    let defaults = self
      .declared_defaults(&struct_name)
      .cloned()
      .unwrap_or_default();
    let mut defaulted = FxIndexMap::default();
    for (field, declared_ty) in &declared {
      let is_given = fields.contains_key(field) || typed_fields.contains_key(field);
      let Some(function) = defaults.get(field).filter(|_| !is_given) else {
        continue;
      };
      // Used above the struct, and before the code there runs that the default may use.
      if scope.is_too_early(function) {
        self.push_default_too_early(&struct_name, field, ast.span());
        defaulted.insert(field.clone(), self.ty_db.alloc(TypedExpr::Error));
        continue;
      }
      let callee = self.infer_variable_ref(scope, function);
      let call = self.infer_function_call_impl(scope, &callee, &vec![], ast, module_map);
      Self::bind_params(declared_ty, &self.ty_db.expr(&call).ty(), &mut bindings);
      defaulted.insert(field.clone(), call);
    }
    for ((field, value), typed) in fields.iter().zip(typed_values) {
      let value_span = self.hir_db.get_expr(value).span();
      let declared_here = declared
        .iter()
        .find(|(n, _)| n == field)
        .map(|(n, t)| (n.clone(), Self::substitute(t, &bindings)));
      // `S { n: 1 }` with `n: f64`: the flexible number is the field's type.
      let typed = match declared_here.as_ref() {
        Some((_, declared_ty)) => {
          let converted = self.convert_to(typed, declared_ty, value_span);
          // The type a parameter was given by the literal itself: where another is asked for
          // (`let a: Option<u32> = Option::Some(1)`), it can be that.
          if converted != typed && !params.is_empty() {
            self.settled_literals.entry(converted).or_insert(typed);
          }
          converted
        }
        None => typed,
      };
      match declared_here.as_ref() {
        None => self.diagnostics.push(
          Diagnostic::error(
            "type::unknown_field",
            format!("struct `{}` has no field `{}`", struct_name, field),
            value_span,
          )
          .with_primary_label("unknown field".to_string())
          .with_help(Self::fields_help(&struct_name, &declared)),
        ),
        Some((_, declared_ty)) => {
          let actual = self.ty_db.expr(&typed).ty();
          let fits = self.conforms(&actual, declared_ty, module_map)
            || self.may_be_given(&typed, declared_ty);
          let fits = fits && self.stored_functions_do(scope, typed, declared_ty, module_map);
          if !fits && !matches!(actual, Ty::Error) {
            self.diagnostics.push_labeled(
              "type::mismatch",
              match self.positional.get(&struct_name) {
                None => format!("field `{}` of `{}` has the wrong type", field, struct_name),
                Some(1) => format!(
                  "the value in `{}` has the wrong type",
                  crate::own_name(&struct_name)
                ),
                Some(_) => format!(
                  "the {} value in `{}` has the wrong type",
                  crate::diagnostics::ordinal(field.parse::<usize>().unwrap_or_default() + 1),
                  crate::own_name(&struct_name)
                ),
              },
              value_span,
              format!(
                "expected `{}`, found `{}`",
                declared_ty.written(),
                actual.written()
              ),
            );
          }
        }
      }
      typed_fields.insert(field.clone(), typed);
    }
    let missing: Vec<&str> = declared
      .iter()
      .filter(|(n, _)| !typed_fields.contains_key(n) && !defaulted.contains_key(n))
      .map(|(n, _)| n.as_str())
      .collect();
    if !missing.is_empty() {
      let names = missing
        .iter()
        .map(|n| format!("`{}`", n))
        .collect::<Vec<_>>()
        .join(", ");
      let plural = if missing.len() == 1 { "" } else { "s" };
      self.diagnostics.push(
        Diagnostic::error(
          "type::missing_field",
          format!("missing field{} {} in `{}`", plural, names, struct_name),
          ast.span(),
        )
        .with_primary_label(format!("missing {}", names))
        .with_help(format!(
          "{} `{}` needs a value: add {}",
          if defaults.is_empty() {
            "every field of"
          } else {
            "every field without a default in"
          },
          struct_name,
          missing
            .iter()
            .map(|n| format!("`{}: ...`", n))
            .collect::<Vec<_>>()
            .join(", ")
        )),
      );
    }
    typed_fields.extend(defaulted);
    let args = if params.is_empty() {
      Vec::new()
    } else {
      params
        .iter()
        .map(|p| bindings.get(p).cloned().unwrap_or(Ty::Generic))
        .collect()
    };
    let known = self.known_fields(&struct_name, &args, &typed_fields, module_map);
    self.ty_db.alloc(TypedExpr::StructInstance {
      name: struct_name.into(),
      fields: typed_fields,
      args,
      known,
    })
  }

  /// Whether `base` can give the struct `name` its fields, in `name { ...base }`: it has to be one.
  /// Reports it if not.
  fn is_struct_base(
    &mut self,
    scope: &mut Scope,
    base: &DatabaseIdx,
    name: &str,
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    let typed = self.infer_expr(scope, base, module_map);
    let ty = self.ty_db.expr(&typed).ty();
    match &ty {
      Ty::Error => return false,
      Ty::Instance(of, ..) if **of == *name => return true,
      // Not known here: it's checked at each call.
      Ty::Generic => return true,
      Ty::Object(_) if self.is_learned_object(scope, &typed) => return true,
      _ => {}
    }
    // One of several variants, of which this may be one.
    let may_be = ty
      .members()
      .iter()
      .any(|m| matches!(m, Ty::Instance(of, ..) if **of == *name));
    let wanted = Ty::Instance(name.into(), Vec::new(), None);
    let mut d = Diagnostic::error(
      "type::mismatch",
      format!(
        "the fields of a new `{0}` can only come from another `{0}`",
        wanted.written()
      ),
      self.hir_db.get_expr(base).span(),
    )
    .with_primary_label(format!(
      "expected `{}`, found `{}`",
      wanted.written(),
      ty.written()
    ));
    if may_be {
      d = d.with_help(format!(
        "check which it is first, with `is {}` or a `match`",
        wanted.written()
      ));
    }
    self.diagnostics.push(d);
    false
  }

  /// The known values of a struct literal's fields, when there are any: what reading one
  /// gives (see `Ty::Instance`). Only plain values (numbers, strings, booleans, bytes) and
  /// structs with known fields, and only of the field's declared type: a value's own type
  /// can be narrower than the field's (`1` in a `number | string`, an array literal's, a
  /// function's), and what uses the field goes by the field's.
  fn known_fields(
    &self,
    name: &str,
    args: &[Ty],
    fields: &FxIndexMap<String, TypedDatabaseIdx>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> crate::typed_hir::KnownFields {
    let known: FxIndexMap<String, Ty> = fields
      .iter()
      .map(|(field, idx)| (field, self.ty_db.expr(idx).ty()))
      .filter(|(field, ty)| {
        matches!(
          ty,
          Ty::Number(_, Some(_))
            | Ty::String(Some(_))
            | Ty::Boolean(Some(_))
            | Ty::Bytes(Some(_))
            | Ty::Instance(_, _, Some(_))
        ) && self
          .instance_field(name, args, field, module_map)
          .is_some_and(|declared| declared.type_eq(ty))
      })
      .map(|(field, ty)| (field.clone(), ty))
      .collect();
    (!known.is_empty()).then(|| Rc::new(known))
  }

  /// The type that `a` and `b`, two of what a type parameter stands for at a call, both are, if
  /// they are one. A `[:]` is any map, so it and a `Map<string, i32>` are that.
  pub(super) fn one_type(a: &Ty, b: &Ty) -> Option<Ty> {
    // (Before whether they're equal, as any two objects are.)
    if a.has_open_map() || b.has_open_map() {
      let either = |joined: &Ty| *joined == a.deconst() || *joined == b.deconst();
      if let Some(joined) = a.join(b).filter(either) {
        return Some(joined);
      }
    }
    a.type_eq(b).then(|| a.clone())
  }

  /// Bind the type parameters in `declared` (a field's declared type) from `actual` (its
  /// value's type), into `bindings`. A parameter bound twice to different types is bound
  /// to their union (`Pair<T> { a: 1, b: "x" }` gives `T = number | string`).
  pub(super) fn bind_params(declared: &Ty, actual: &Ty, bindings: &mut FxIndexMap<String, Ty>) {
    match (declared, actual) {
      (_, Ty::Generic | Ty::Error) => {}
      (Ty::Param(p), a) => {
        let a = a.deconst();
        let bound = match bindings.get(p.as_str()) {
          Some(old) => Self::one_type(old, &a).unwrap_or_else(|| Ty::union(vec![old.clone(), a])),
          None => a,
        };
        bindings.insert(p.to_string(), bound);
      }
      // `T | [T]`: each type the value may have goes to the member written for it (`[3]` to
      // `[T]`), and to the bare `T` when there's none. With two bare parameters (`A | B`)
      // there's no telling which one it is, so neither is bound.
      (Ty::Union(ds), a) => {
        let (bare, written): (Vec<&Ty>, Vec<&Ty>) =
          ds.iter().partition(|d| matches!(d, Ty::Param(_)));
        for a in a.members() {
          let fits =
            |d: &&&Ty| Ty::assignable_from(&a, &Self::substitute(d, &FxIndexMap::default()));
          if let Some(d) = written.iter().find(fits) {
            Self::bind_params(d, &a, bindings);
          } else if let [param] = bare[..] {
            Self::bind_params(param, &a, bindings);
          }
        }
      }
      (Ty::Array(ArrayTy::Of(d)), Ty::Array(ArrayTy::Of(a))) => Self::bind_params(d, a, bindings),
      (Ty::Array(ArrayTy::Of(d)), Ty::Array(ArrayTy::Elements(es))) => {
        for e in es.iter() {
          Self::bind_params(d, e, bindings);
        }
      }
      (Ty::Instance(n, ds, _), Ty::Instance(m, xs, _)) if n == m => {
        for (d, x) in ds.iter().zip(xs) {
          Self::bind_params(d, x, bindings);
        }
      }
      (Ty::Tuple(ds), Ty::Tuple(xs)) if ds.len() == xs.len() => {
        for (d, x) in ds.iter().zip(xs) {
          Self::bind_params(d, x, bindings);
        }
      }
      (Ty::Object(Some(df)), Ty::Object(Some(xf))) => {
        for (k, d) in df {
          if let Some(x) = xf.get(k) {
            Self::bind_params(d, x, bindings);
          }
        }
      }
      (Ty::Task(d), Ty::Task(x)) | (Ty::Channel(d), Ty::Channel(x)) => {
        Self::bind_params(d, x, bindings)
      }
      (Ty::Map(dk, dv), Ty::Map(xk, xv)) => {
        Self::bind_params(dk, xk, bindings);
        Self::bind_params(dv, xv, bindings);
      }
      (
        Ty::Function {
          params: dp,
          ret: dr,
        },
        Ty::Function {
          params: xp,
          ret: xr,
        },
      ) => {
        for (d, x) in dp.iter().zip(xp) {
          Self::bind_params(d, x, bindings);
        }
        if let (Some(d), Some(x)) = (dr, xr) {
          Self::bind_params(d, x, bindings);
        }
      }
      _ => {}
    }
  }

  /// Help listing a struct's fields, for "no such field" errors.
  fn fields_help(name: &str, declared: &[(String, Ty)]) -> String {
    Self::members_help(name, declared, &[])
  }

  /// How the `count` values of the tuple struct `name` are read, where one was asked for by a name.
  fn positions_help(name: &str, count: usize) -> String {
    let own = crate::own_name(name);
    match count {
      1 => format!("its value has no name: read it as `.0`, or take it apart as `{own}(x)`"),
      n => format!(
        "its values have no names: read them as `.0` to `.{}`, or take them apart as `{own}(...)`, in order",
        n - 1
      ),
    }
  }

  /// What a struct has: its fields, and the `methods` it implements. Neither those whose
  /// names start with `__`, which are the prelude's own (the `__elements` of a `Set`).
  fn members_help(name: &str, declared: &[(String, Ty)], methods: &[String]) -> String {
    let fields: Vec<String> = declared
      .iter()
      .filter(|(n, _)| !n.starts_with("__"))
      .map(|(n, t)| format!("`{}: {}`", n, t.written()))
      .collect();
    let methods: Vec<String> = methods
      .iter()
      .filter(|m| !m.starts_with("__"))
      .map(|m| format!("`{}`", m))
      .collect();
    match (fields.is_empty(), methods.is_empty()) {
      (true, true) => format!("`{}` has no fields", name),
      (false, true) => format!("`{}` has {}", name, fields.join(", ")),
      (true, false) => format!("`{}` has the methods {}", name, methods.join(", ")),
      (false, false) => format!(
        "`{}` has {}, and the methods {}",
        name,
        fields.join(", "),
        methods.join(", ")
      ),
    }
  }

  pub(super) fn infer_variable_ref(&mut self, scope: &mut Scope, var: &str) -> TypedDatabaseIdx {
    let (def, is_let, renamed) = match scope.reference(var) {
      // The function being checked (a recursive call), or one defined further down the
      // block, used from a function body: what it is isn't known yet, but it's referred to
      // by name.
      Reference::Unfinished(function) => {
        let reference = self.ty_db.alloc(TypedExpr::VariableRef {
          var: function.hidden.as_deref().unwrap_or(var).to_string(),
          ty: Ty::Generic,
        });
        self.note_needed(written::Need::Function(Rc::clone(&function)));
        self.refers.insert(reference, Refers::Later(function));
        return reference;
      }
      Reference::Missing => return self.ty_db.alloc(TypedExpr::Error),
      Reference::Argument(arg) => return arg,
      Reference::Definition {
        def,
        is_let,
        renamed,
      } => (def, is_let, renamed),
    };
    // A use of a `let` (or function, or loop binding) refers to the binding by name, with
    // the definition's type, rather than being the defining expression itself: otherwise
    // code generators re-run that expression (and its side effects) at every use. Its
    // value is still in the type, so folding is unaffected. Call arguments (while
    // following a call into its body) still resolve to the argument expression, and so
    // does another binding that is just a variable (a narrowed name, say). A `let` that
    // is just another variable is still referred to by its own name: that variable may
    // be shadowed where this one is used (`let a = value` then a pattern binding `value`).
    let by_name = match self.ty_db.expr(&def) {
      TypedExpr::Error => false,
      // (What the browser has is by its own name for it.)
      TypedExpr::VariableRef { .. } | TypedExpr::Host { .. } => is_let,
      _ => true,
    };
    if !by_name {
      return def;
    }
    let ty = self.ty_db.expr(&def).ty();
    let reference = self.ty_db.alloc(TypedExpr::VariableRef {
      var: renamed.unwrap_or(var).to_string(),
      ty,
    });
    self.refers.insert(reference, Refers::To(def));
    reference
  }

  /// What a binding that stands for no other expression (a loop's element, a narrowed
  /// name) is defined as: a reference to itself.
  pub(super) fn alloc_binding(&mut self, name: &str, ty: Ty) -> TypedDatabaseIdx {
    let binding = self.ty_db.alloc(TypedExpr::VariableRef {
      var: name.to_string(),
      ty,
    });
    self.refers.insert(binding, Refers::To(binding));
    binding
  }

  /// What the variable `reference` is defined as, when that's known: what its name meant
  /// where it's written, which needn't be what it means in `scope` (in the body of a
  /// function it's an argument of).
  pub(super) fn referent(
    &self,
    scope: &Scope,
    reference: TypedDatabaseIdx,
  ) -> Option<TypedDatabaseIdx> {
    match (self.refers.get(&reference), self.ty_db.expr(&reference)) {
      (Some(Refers::To(def)), _) => Some(*def),
      (Some(Refers::Later(function)), _) => scope.definition_of(function),
      (None, TypedExpr::VariableRef { var, .. }) => scope.def(var),
      _ => None,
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
    let called = std::mem::take(&mut self.called_access);
    let typed_object = self.infer_expr(scope, object, module_map);
    let object_name = self.query_object_name(object).map(str::to_string);
    self.called_access = called;
    let read = self.field_access(
      scope,
      typed_object,
      field,
      ast.span(),
      object_name,
      module_map,
    );
    self.called_access = false;
    if let Some(span) = ast.field_span() {
      self.note_name(*object, span, read);
    }
    read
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
    if self.ty_db.expr(&typed_object).ty_ref().is_host() {
      return self.host_access(typed_object, field, span, module_map);
    }
    let ty = self.ty_db.expr(&typed_object).ty();
    if !self.called_access && self.is_method_only(&ty, field, module_map) {
      self.diagnostics.push(
        Diagnostic::error(
          "type::uncalled_method",
          format!("`{}` is a method of `{}`, and not a field", shown_method(field), ty.written()),
          span,
        )
        .with_primary_label("this doesn't call it".to_string())
        .with_help(format!(
          "call it, as in `{}.{field}()`, or to pass it on, write a function that does: `f(x) = x.{field}()`",
          object_name.as_deref().filter(|n| *n != "<anonymous>").unwrap_or("x"),
        )),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    if let Ty::Instance(name, _, _) = &*self.ty_db.expr(&typed_object).ty_ref() {
      if let Some(module) = self.opaque_elsewhere(name) {
        // A trait method on it (`c.read()`) is the module's to give, so it's fine.
        if !self.struct_has_trait_method(name, field) {
          let name = *name;
          self.push_opaque(&name, &module, span, false);
          return self.ty_db.alloc(TypedExpr::Error);
        }
      }
    }
    let field_ty = match self.ty_db.expr(&typed_object).ty() {
      Ty::Object(Some(fields)) => match fields.get(field) {
        Some(ty) => ty.clone(),
        // An object literal's fields are all known: one it doesn't have is an error.
        None
          if self.is_literal_object(scope, &typed_object)
            || matches!(self.ty_db.expr(&typed_object), TypedExpr::OpenObject { .. }) =>
        {
          let names: Vec<String> = fields.keys().map(|k| format!("`{}`", k)).collect();
          let ty = Ty::Object(Some(fields.clone()));
          self.diagnostics.push(
            diagnostics::Diagnostic::error(
              "type::unknown_field",
              format!("`{}` has no field `{}`", ty.written(), field),
              span,
            )
            .with_primary_label("unknown field".to_string())
            .with_help(if names.is_empty() {
              "the object has no fields".to_string()
            } else {
              format!("its fields are {}", names.join(", "))
            }),
          );
          Ty::Error
        }
        // A type still being learned (a parameter's): reading the field teaches it.
        None => Ty::Generic,
      },
      // An object whose fields aren't known (e.g. the elements of `[{ w: 1 }, { w: n }]`
      // joined into one type): the field's type isn't known either.
      Ty::Object(None) => Ty::Generic,
      // A tuple's element, by its position: `t.0`.
      Ty::Tuple(elements) => match field.parse::<usize>().ok().and_then(|i| elements.get(i)) {
        Some(ty) => ty.clone(),
        None => {
          let ty = Ty::Tuple(elements.clone());
          let label = if field.parse::<usize>().is_ok() {
            "past its end".to_string()
          } else {
            "a tuple's elements are read by position".to_string()
          };
          self.diagnostics.push(
            diagnostics::Diagnostic::error(
              "type::unknown_field",
              format!("`{}` has no element `{}`", ty.written(), field),
              span,
            )
            .with_primary_label(label)
            .with_help(match elements.len() {
              1 => "it has one element, `.0`".to_string(),
              n => format!("it has {} elements, `.0` to `.{}`", n, n - 1),
            }),
          );
          Ty::Error
        }
      },
      // A struct instance's field has the type its value has, when that's known, or else
      // its declared type.
      Ty::Instance(_, _, Some(known)) if known.contains_key(field) => known[field].clone(),
      Ty::Instance(name, args, _) => match self.instance_field(&name, &args, field, module_map) {
        Some(ty) => ty,
        // Not a field, but a trait method on this struct (`p.area()`): call dispatch
        // resolves it.
        None if self.struct_has_trait_method(&name, field) => Ty::Generic,
        None if self.is_being_made(&name, field, None) => Ty::Generic,
        None => {
          let declared = self.struct_fields_of(&name, module_map).unwrap_or_default();
          let mut methods: Vec<String> = self
            .trait_impl_methods
            .keys()
            .filter(|(_, for_type, _)| for_type == &name)
            .map(|(_, _, method)| method.clone())
            .collect();
          let left_out = self.hir_db.left_out.iter();
          methods.extend(
            left_out
              .filter(|m| m.takes_self && m.ty == name)
              .map(|m| m.name.clone()),
          );
          methods.sort();
          methods.dedup();
          self.diagnostics.push(
            Diagnostic::error(
              "type::unknown_field",
              format!("struct `{}` has no field `{}`", name, field),
              span,
            )
            .with_primary_label("unknown field".to_string())
            .with_help(match self.positional.get(name.as_str()) {
              Some(count) => Self::positions_help(&name, *count),
              None => Self::members_help(&name, &declared, &methods),
            }),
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
          .get(name.as_str())
          .is_some_and(|methods| methods.contains_key(field)) =>
      {
        Ty::Generic
      }
      // A field of a union is one every member has: one a member lacks is an error. (An
      // annotated parameter's is reported below, with what it's declared as, and a method
      // that's called by the call.)
      Ty::Union(members)
        if !self.called_access
          && self
            .undeclared_on_annotated_param(&typed_object, field)
            .is_none()
          && members
            .iter()
            .any(|m| self.member_lacks(m, field, module_map)) =>
      {
        let lacking = members
          .iter()
          .find(|m| self.member_lacks(m, field, module_map))
          .expect("a member lacks it");
        let ty = Ty::Union(members.clone());
        let what = match &object_name {
          Some(name) if name != "<anonymous>" => format!("`{}`", name),
          _ => "this".to_string(),
        };
        self.diagnostics.push(
          Diagnostic::error(
            "type::unknown_field",
            format!("`{}` has no field or method `{}`", ty.written(), field),
            span,
          )
          .with_primary_label(format!(
            "{} may be {}, which has no `{}`",
            what,
            crate::english::a(lacking.written()),
            field
          ))
          .with_help(match lacking {
            // Nothing tells one object from another as the program runs.
            Ty::Object(_) => {
              "a union has what every one of its types has: give each object the field"
                .to_string()
            }
            _ => "a union has what every one of its types has: find which it is first, with `is` or a `match`"
              .to_string(),
          }),
        );
        Ty::Error
      }
      // Otherwise, the field of each member, joined into a union (unknown when a member's
      // field type isn't known).
      Ty::Union(members) => {
        let field_tys: Vec<Ty> = members
          .iter()
          .map(|m| match m {
            Ty::Object(Some(fields)) => fields.get(field).cloned().unwrap_or(Ty::Generic),
            Ty::Instance(name, args, _) => self
              .instance_field(name, args, field, module_map)
              .unwrap_or(Ty::Generic),
            Ty::Tuple(elements) => field
              .parse::<usize>()
              .ok()
              .and_then(|i| elements.get(i).cloned())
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
            // What the prelude's `sort` and `sort_by` are written with. Their own bodies, checked
            // for no call, have keys that may be either.
            if field == "__order" || field == "__sorted" {
              return self.cannot_sort(&receiver_ty, span);
            }
            let field = shown_method(field);
            let mut unknown = Diagnostic::error(
              "type::unknown_method",
              format!("`{}` has no method `{}`", receiver_ty.written(), field),
              span,
            )
            .with_primary_label(format!(
              "this is {}",
              crate::english::a(receiver_ty.written())
            ));
            let numbers = matches!(&receiver_ty, Ty::Array(a) if a.element().num_ty().is_some());
            if field == "dot" && numbers {
              unknown = unknown.with_help(
                "`dot` is for floats: convert each element with `as`, or add up integers in a loop"
                  .to_string(),
              );
            }
            if field == "matmul" && numbers {
              unknown = unknown.with_help(
                "`matmul` is for `f32` and `f64`: convert each number first, as in \
                 `t.map(f(x) = x as f32)`"
                  .to_string(),
              );
            }
            self.diagnostics.push(unknown);
            Ty::Error
          })
        } else if self.struct_has_trait_method("array", field) {
          // A method a trait impl for `array` gives (`xs.find(keep)`): call dispatch
          // resolves it.
          Ty::Generic
        } else if self.primitive_methods.is_none() && field.starts_with("__")
          || self.trusts_builtins()
        {
          // The prelude's use of a built-in method, checked without knowing of any.
          Ty::Generic
        } else {
          // The built-in methods, then those impls for `array` give (the prelude's
          // `find`, ...).
          let mut methods: Vec<String> = self
            .primitive_methods
            .unwrap_or_default()
            .iter()
            .filter(|d| d.receiver == crate::primitive_methods::PrimitiveReceiverKind::Array)
            .filter(|d| !d.name.starts_with("__"))
            .map(|d| format!("`{}`", d.name))
            .collect();
          methods.extend(
            self
              .implemented_methods("array")
              .into_iter()
              .map(|(name, _)| format!("`{}`", name)),
          );
          let mut d = Diagnostic::error(
            "type::unknown_method",
            format!("arrays have no field or method `{}`", field),
            span,
          )
          .with_primary_label("not part of arrays".to_string());
          if !methods.is_empty() {
            d = d.with_help(format!("arrays have the methods {}", methods.join(", ")));
          }
          self.diagnostics.push(d);
          Ty::Error
        }
      }
      ty => {
        if matches!(
          ty,
          Ty::Generic
            | Ty::Instance(..)
            | Ty::Number(..)
            | Ty::String(_)
            | Ty::Bytes(_)
            | Ty::Boolean(_)
            | Ty::Map(..)
            | Ty::Channel(_)
        ) {
          // A parameter declared `number`/`string`/`boolean` has no fields, only trait
          // methods implemented for that type.
          let primitive = match &ty {
            Ty::Number(..) => Some("number"),
            Ty::String(_) => Some("string"),
            Ty::Bytes(_) => Some("bytes"),
            Ty::Boolean(_) => Some("boolean"),
            Ty::Map(..) => Some("Map"),
            Ty::Channel(_) => Some("Channel"),
            _ => None,
          };
          let mut access_ty = Ty::Generic;
          // A built-in method (`s.length`): its function type.
          if let Some(desc) = self.lookup_primitive_descriptor(&ty, field) {
            return self.ty_db.alloc(TypedExpr::ObjectFieldAccess {
              object: typed_object,
              field: field.to_string(),
              ty: (desc.signature)(&ty).unwrap_or(Ty::Generic),
            });
          }
          // A number, string or boolean has no fields, only the methods trait impls for
          // its type provide.
          if let Some(primitive) = primitive.filter(|_| !self.trusts_builtins()) {
            let key = Self::receiver_type_key(&ty).unwrap_or_default();
            if !self.struct_has_trait_method(&key, field) {
              let label = match self.ty_db.expr(&typed_object) {
                TypedExpr::FunctionParameter { name, .. } => {
                  format!("`{}` is declared `{}`", name, primitive)
                }
                _ => match &object_name {
                  Some(name) => format!("`{}` is {}", name, crate::english::a(primitive)),
                  None => format!("this is {}", crate::english::a(primitive)),
                },
              };
              let mut d = Diagnostic::error(
                "type::unknown_field",
                format!("`{}` has no field or method `{}`", primitive, field),
                span,
              )
              .with_primary_label(label);
              // The methods it does have, if any: built in, then from the prelude's
              // traits (`replace`, ...).
              let mut methods: Vec<String> = self
                .primitive_methods
                .unwrap_or_default()
                .iter()
                // Not the standard library's own (`__text_error_at`).
                .filter(|d| {
                  !d.name.starts_with("__")
                    && self
                      .lookup_primitive_descriptor(&ty, d.name)
                      .is_some_and(|found| std::ptr::eq(found, *d))
                })
                .map(|d| format!("`{}`", d.name))
                .collect();
              methods.extend(
                self
                  .implemented_methods(&key)
                  .into_iter()
                  .map(|(name, _)| format!("`{}`", name)),
              );
              if !methods.is_empty() {
                // `bytes` is already plural.
                let many = match primitive {
                  "bytes" => "bytes".to_string(),
                  one => format!("{}s", one),
                };
                d = d.with_help(format!("{} have the methods {}", many, methods.join(", ")));
              }
              self.diagnostics.push(d);
              // Reported: a call of it reports nothing more.
              access_ty = Ty::Error;
            }
          }
          return self.ty_db.alloc(TypedExpr::ObjectFieldAccess {
            object: typed_object,
            field: field.to_string(),
            ty: access_ty,
          });
        }
        match object_name.as_deref() {
          // Already an error (an undefined name, say): reported where it happened.
          _ if matches!(ty, Ty::Error) => {}
          // An annotated parameter: reported below, with what it's declared as.
          _ if self
            .undeclared_on_annotated_param(&typed_object, field)
            .is_some() => {}
          Some(name) => {
            let mut d = Diagnostic::error(
              "type::unknown_field",
              format!("`{}` has no field `{}`", ty.written(), field),
              span,
            )
            .with_primary_label(format!(
              "`{}` is {}",
              name,
              crate::english::a(ty.written())
            ));
            if let Some(similar_name) = scope
              .def_name_similar_to(name)
              .filter(|similar| similar != name)
            {
              d = d.with_help(format!("did you mean `{}`?", similar_name));
            }
            if matches!(ty, Ty::Task(_)) {
              d = d.with_help(AWAIT_HELP.to_string());
            }
            self.diagnostics.push(d);
          }
          None => {
            let mut d = Diagnostic::error(
              "type::unknown_field",
              format!("`{}` has no field `{}`", ty.written(), field),
              span,
            )
            .with_primary_label(format!("this is {}", crate::english::a(ty.written())));
            // `read(p).trim()`: the method is on the task's value.
            if matches!(ty, Ty::Task(_)) {
              d = d.with_help(AWAIT_HELP.to_string());
            }
            self.diagnostics.push(d);
          }
        }
        Ty::Error
      }
    };
    let mut field_ty = field_ty;
    if let Some((name, ty)) = self.undeclared_on_annotated_param(&typed_object, field) {
      self.diagnostics.push_labeled(
        "type::unknown_field",
        format!("`{}` has no field or method `{}`", ty.written(), field),
        span,
        format!("`{}` is declared `{}`", name, ty.written()),
      );
      // Reported: a call of it reports nothing more.
      field_ty = Ty::Error;
    } else if !self.is_primitive_builtin_field(&typed_object, field)
      && !(self.is_learned_parameter(&typed_object) && self.is_builtin_method_name(field))
    {
      self.propogate_object_field_constraint(scope, &typed_object, field, &field_ty, span);
    }
    self.ty_db.alloc(TypedExpr::ObjectFieldAccess {
      object: typed_object,
      field: field.to_string(),
      ty: field_ty,
    })
  }

  /// Whether `ty` has a method `field` and no field, so that there's nothing to read: a method is only there to be called.
  /// (Of a union, whether one of its types is so.)
  fn is_method_only(&self, ty: &Ty, field: &str, module_map: Option<&ModuleMap<'_>>) -> bool {
    match ty {
      Ty::Instance(name, args, known) => {
        self.struct_has_trait_method(name, field)
          && !known.as_ref().is_some_and(|k| k.contains_key(field))
          && self.instance_field(name, args, field, module_map).is_none()
      }
      Ty::Trait(name) => (self.trait_requirements.get(name.as_str()))
        .is_some_and(|methods| methods.contains_key(field)),
      Ty::Number(..)
      | Ty::String(_)
      | Ty::Bytes(_)
      | Ty::Boolean(_)
      | Ty::Array(_)
      | Ty::Map(..)
      | Ty::Channel(_) => {
        let key = Self::receiver_type_key(ty).unwrap_or_default();
        self.lookup_primitive_descriptor(ty, field).is_some()
          || self.struct_has_trait_method(&key, field)
      }
      Ty::Union(members) => (members.iter()).any(|m| self.is_method_only(m, field, module_map)),
      _ => false,
    }
  }

  /// Whether `member`, one of a union's types, is known to have no field or method
  /// `field`. (Of a type whose fields aren't known, it isn't.)
  fn member_lacks(&self, member: &Ty, field: &str, module_map: Option<&ModuleMap<'_>>) -> bool {
    match member {
      Ty::Object(Some(fields)) => !fields.contains_key(field),
      Ty::Instance(name, args, known) => {
        !known.as_ref().is_some_and(|k| k.contains_key(field))
          && self.opaque_elsewhere(name).is_none()
          && self.instance_field(name, args, field, module_map).is_none()
          && !self.struct_has_trait_method(name, field)
      }
      Ty::Tuple(elements) => !field.parse::<usize>().is_ok_and(|i| i < elements.len()),
      Ty::Number(..)
      | Ty::String(_)
      | Ty::Bytes(_)
      | Ty::Boolean(_)
      | Ty::Array(_)
      | Ty::Map(..)
      | Ty::Channel(_) => {
        let key = Self::receiver_type_key(member).unwrap_or_default();
        self.lookup_primitive_descriptor(member, field).is_none()
          && !self.struct_has_trait_method(&key, field)
          && !self.trusts_builtins()
          && !(self.primitive_methods.is_none() && field.starts_with("__"))
      }
      Ty::Void => true,
      _ => false,
    }
  }

  /// Whether `idx` is an object literal, directly, through `let`s holding one, or as a
  /// field of one (`u.address` of `let u = { address: { town: "Pond" } }`), or as what a call
  /// gives: an object whose fields are all known.
  pub(super) fn is_literal_object(&self, scope: &Scope, idx: &TypedDatabaseIdx) -> bool {
    self.literal_object(scope, *idx, 0).is_some()
  }

  /// The object literal `idx` is, if it is one: see [`TyCheck::is_literal_object`].
  fn literal_object(
    &self,
    scope: &Scope,
    idx: TypedDatabaseIdx,
    depth: usize,
  ) -> Option<TypedDatabaseIdx> {
    if depth > 32 {
      return None;
    }
    match self.ty_db.expr(&idx) {
      TypedExpr::Object { .. } => Some(idx),
      TypedExpr::VariableRef { .. } => match self.referent(scope, idx) {
        Some(def) if def != idx => self.literal_object(scope, def, depth + 1),
        _ => None,
      },
      TypedExpr::ObjectFieldAccess { object, field, .. } => {
        let object = self.literal_object(scope, *object, depth + 1)?;
        let TypedExpr::Object { fields, .. } = self.ty_db.expr(&object) else {
          return None;
        };
        self.literal_object(scope, *fields.get(field)?, depth + 1)
      }
      TypedExpr::FunctionCall { args, def, .. } => {
        let given = self.last_of(idx)?;
        // A parameter's own type in the body stands for what this call gives it.
        let TypedExpr::FunctionDef(def) = self.ty_db.expr(def) else {
          return None;
        };
        let at = def.params.values().position(|param| *param == given);
        let given = at.and_then(|at| args.get(at)).copied().unwrap_or(given);
        // (A name in the body with nothing noted of it may be another one here.)
        if matches!(self.ty_db.expr(&given), TypedExpr::VariableRef { .. })
          && !self.refers.contains_key(&given)
        {
          return None;
        }
        self.literal_object(scope, given, depth + 1)
      }
      _ => None,
    }
  }

  /// The expression that the body of the call `call` ends in.
  fn last_of(&self, call: TypedDatabaseIdx) -> Option<TypedDatabaseIdx> {
    let TypedExpr::FunctionCall { ret, .. } = self.ty_db.expr(&call) else {
      return None;
    };
    let mut at = *ret;
    while let TypedExpr::Block { stmts, .. } = self.ty_db.expr(&at) {
      at = *stmts.last()?.value();
    }
    Some(at)
  }

  /// If `object` is an annotated parameter whose declared type has no `field`: its name
  /// and type. (Its type was written, so a field it doesn't declare is an error, not
  /// something to learn.)
  fn undeclared_on_annotated_param(
    &self,
    object: &TypedDatabaseIdx,
    field: &str,
  ) -> Option<(String, Ty)> {
    if self.is_primitive_builtin_field(object, field) || !self.annotated_params.contains(object) {
      return None;
    }
    let TypedExpr::FunctionParameter { name, ty } = self.ty_db.expr(object) else {
      return None;
    };
    let declares = match ty {
      Ty::Object(Some(fields)) => fields.contains_key(field),
      // A tuple's positions, `.0` and on.
      Ty::Tuple(elements) => field.parse::<usize>().is_ok_and(|i| i < elements.len()),
      // A trait's methods (called; the call is checked against the trait).
      Ty::Trait(trait_name) => self
        .trait_requirements
        .get(trait_name.as_str())
        .is_some_and(|methods| methods.contains_key(field)),
      // Primitives and arrays are checked where their fields are read.
      Ty::Array(_)
      | Ty::Instance(..)
      | Ty::Generic
      | Ty::Error
      | Ty::Object(None)
      | Ty::Number(..)
      | Ty::String(_)
      | Ty::Bytes(_)
      | Ty::Boolean(_)
      | Ty::Map(..)
      | Ty::Channel(_) => true,
      // An enum: each variant has it, as a field or from a trait impl (whose trait the
      // call checks is in scope).
      Ty::Union(members) => members.iter().all(|m| match m {
        Ty::Instance(variant, args, _) => {
          self.instance_field(variant, args, field, None).is_some()
            || self.is_being_made(variant, field, None)
            || {
              self.note_type(variant);
              self
                .trait_impl_methods
                .keys()
                .any(|(_, for_type, method)| for_type == variant && method == field)
            }
        }
        // One of some objects, or tuples: what each of them has.
        Ty::Object(Some(fields)) => fields.contains_key(field),
        Ty::Tuple(elements) => field.parse::<usize>().is_ok_and(|i| i < elements.len()),
        _ => false,
      }),
      _ => false,
    };
    (!declares).then(|| (name.clone(), ty.clone()))
  }

  /// What a field being learned is, from what was `known` of it and what a use says
  /// now: fields learned of it before (`user.address.town`, then `user.address.city`) are
  /// kept.
  fn learned_field(known: Option<&Ty>, now: &Ty) -> Ty {
    match (known, now) {
      (Some(Ty::Object(Some(known))), Ty::Object(Some(now))) => {
        let mut fields = known.clone();
        for (name, ty) in now {
          let learned = Self::learned_field(fields.get(name), ty);
          fields.insert(name.clone(), learned);
        }
        Ty::Object(Some(fields))
      }
      (Some(known @ Ty::Object(Some(_))), Ty::Generic | Ty::Object(None)) => known.clone(),
      _ => now.clone(),
    }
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
    // An annotated parameter keeps the type that was written: nothing to learn (a field
    // it doesn't declare was reported where it was read).
    if let TypedExpr::FunctionParameter { .. } = self.ty_db.expr(object) {
      if self.annotated_params.contains(object) {
        return;
      }
    }
    // A struct instance's fields are declared, an array's methods are built in or given by
    // impls, and a union's or trait-typed value's were checked where they're read: there's no
    // constraint to learn, of a variable or of a field (`state.heap.count`).
    if matches!(
      self.ty_db.expr(object),
      TypedExpr::FunctionParameter { .. }
        | TypedExpr::VariableRef { .. }
        | TypedExpr::ObjectFieldAccess { .. }
    ) && matches!(
      *self.ty_db.expr(object).ty_ref(),
      Ty::Instance(..) | Ty::Union(_) | Ty::Trait(_) | Ty::Array(_) | Ty::Tuple(_)
    ) {
      return;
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
          TypedExpr::VariableRef { .. } => self.referent(scope, *object).unwrap_or(*object),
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
        } else if !self.called_access
          && !self.is_builtin_method_name(field)
          && field.parse::<usize>().is_err()
        {
          // `user.address.city`, with `user` still being learned: its `address` is an
          // object with a `city`. (Not what a call calls, which may be a trait's method on
          // any type; nor a built-in's name or a position, which may be a string's or a
          // tuple's.)
          let (object, inner_field) = (*object, inner_field.clone());
          let inner_ty = Ty::Object(Some(index_map!(field.to_string() => field_ty.clone())));
          self.propogate_object_field_constraint(scope, &object, &inner_field, &inner_ty, span);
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
      parameter_or_variable @ (TypedExpr::FunctionParameter { .. }
      | TypedExpr::VariableRef { .. }) => {
        // `p.0` on a value not known yet may be a tuple's element: it doesn't make `p` an
        // object with a field `0`.
        if field.parse::<usize>().is_ok() {
          return;
        }
        // A variable whose value isn't known yet (a recursive call's result, say) used with
        // a built-in's name (`rest.push(x)`) may be an array or a string, whose methods
        // those are: it isn't an object with that method alone.
        let is_variable = matches!(parameter_or_variable, TypedExpr::VariableRef { .. });
        if is_variable && self.is_builtin_method_name(field) {
          return;
        }
        let learned = match is_variable {
          true => self.referent(scope, *object),
          false => Some(*object),
        };
        if let Some(param_idx) = learned {
          // What a call gives (`let out = x.twice()`, `x` a parameter) and isn't known yet: what's
          // read of it, or called, isn't all that it has. (Nor by another name, as `let { a, b } = out`
          // has one of its own.)
          let mut value_idx = param_idx;
          for _ in 0..32 {
            match (self.ty_db.expr(&value_idx), self.referent(scope, value_idx)) {
              (TypedExpr::VariableRef { .. }, Some(def)) if def != value_idx => value_idx = def,
              _ => break,
            }
          }
          let value = self.ty_db.expr(&value_idx);
          let named = matches!(
            value,
            TypedExpr::FunctionParameter { .. }
              | TypedExpr::VariableRef { .. }
              | TypedExpr::Object { .. }
          );
          if is_variable && !named && matches!(*value.ty_ref(), Ty::Generic) {
            return;
          }
          // (A struct's name is what makes one: there's nothing to learn of it.)
          if matches!(value, TypedExpr::StructConstructor { .. }) {
            return;
          }
          self
            .ty_db
            .edit_ty(&param_idx, |original_ty| match original_ty {
              Ty::Object(Some(fields)) => {
                let mut fields = fields;
                let learned = Self::learned_field(fields.get(field), field_ty);
                fields.insert(field.to_string(), learned);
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
                if !matches!(original_ty, Ty::Error) {
                  self.diagnostics.push_labeled(
                    "type::unknown_field",
                    format!("`{}` has no field `{}`", original_ty.written(), field),
                    span,
                    format!("this is {}", crate::english::a(original_ty.written())),
                  );
                }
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

  /// `keys`, an array, can't be put in order: reported, if it's for a call.
  fn cannot_sort(&mut self, keys: &Ty, span: TextRange) -> Ty {
    if self.diagnostics.prelude_call.is_none() {
      return Ty::Generic;
    }
    let elem = match keys {
      Ty::Array(a) => a.element(),
      other => other.clone(),
    };
    let members = elem.members();
    let scalar = |t: &Ty| {
      t.each().iter().all(|m| {
        matches!(
          m,
          Ty::Number(..) | Ty::String(_) | Ty::Bytes(_) | Ty::Generic | Ty::Never
        )
      })
    };
    let both = members.iter().all(scalar);
    // Tuples or arrays of numbers, strings and bytes, whose parts don't line up.
    let of_parts = members.iter().all(|m| match m {
      Ty::Tuple(parts) => parts.iter().all(scalar),
      Ty::Array(a) => {
        scalar(&a.element()) || matches!(a, ArrayTy::Elements(es) if es.iter().all(scalar))
      }
      _ => false,
    });
    let lengths: Vec<usize> = members
      .iter()
      .filter_map(|m| match m {
        Ty::Tuple(parts) => Some(parts.len()),
        _ => None,
      })
      .collect();
    let mut d = Diagnostic::error(
      "type::not_sortable",
      format!("cannot sort by `{}`", elem.written()),
      span,
    );
    d = if both {
      d.with_primary_label("numbers, strings and bytes have no order together")
    } else if of_parts && lengths.len() == members.len() && lengths.iter().any(|n| *n != lengths[0])
    {
      d.with_primary_label("tuples of different lengths have no order together")
    } else if of_parts {
      d.with_primary_label("numbers, strings and bytes have no order together")
        .with_help("the parts at each place must be all numbers, all strings or all bytes")
    } else {
      d.with_primary_label(
        "only numbers, strings and bytes, and tuples or arrays of them, have an order",
      )
      .with_help("give a key to sort each by: `.sort_by(f(x) = (x.a, x.b))`")
    };
    self.diagnostics.push(d);
    Ty::Error
  }
}
