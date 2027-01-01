use super::*;
use diagnostics::Diagnostic;

impl TyCheck {
  /// For a function given where one whose parameters are structs is wanted, but whose own
  /// parameter is learned from its uses (`f(g) { g.start(x) }` for an `f(Group<E>): _`):
  /// help writing the type in. `None` for any other misfit.
  pub(super) fn annotate_parameter_help(
    &self,
    arg: &TypedDatabaseIdx,
    actual: &Ty,
    required: &Ty,
  ) -> Option<String> {
    let (Ty::Function { params: given, .. }, Ty::Function { params: wanted, .. }) =
      (actual, required)
    else {
      return None;
    };
    let TypedExpr::FunctionDef(def) = self.ty_db.expr(arg) else {
      return None;
    };
    let names: Vec<&String> = def.params.keys().collect();
    given
      .iter()
      .zip(wanted)
      .enumerate()
      .find_map(|(i, (g, w))| match (g, w) {
        (Ty::Object(_), Ty::Instance(name, args, _)) => {
          let param = names.get(i)?;
          let written = if args.is_empty() {
            name.to_string()
          } else {
            let args: Vec<String> = args
              .iter()
              .map(|a| match a {
                Ty::Param(p) => format!("{}", p),
                Ty::Generic => "...".to_string(),
                a => a.written().to_string(),
              })
              .collect();
            format!("{}<{}>", hir::own_name(name), args.join(", "))
          };
          Some(format!(
            "say what `{}` is, as its uses don't: `f({}: {}) ...`",
            param, param, written
          ))
        }
        _ => None,
      })
  }

  pub(super) fn infer_function_def(
    &mut self,
    scope: &mut Scope,
    name: &str,
    value: &DatabaseIdx,
    pub_vis: bool,
    hidden: Option<Rc<str>>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedStmt {
    let (type_params, params, param_types, ret, body, ast) =
      match self.hir_db.get_expr(value).clone() {
        Expr::Function {
          name: _,
          type_params,
          params,
          param_types,
          ret,
          body,
          ast,
          ..
        } => (type_params, params, param_types, ret, body, ast),
        _ => unreachable!("Function definition must be a function"),
      };
    if let Some(signature) = self.written_signature(name, value) {
      self.defining.push((name.to_string(), signature, *value));
    }
    let own = scope.next_function(name, hidden);
    let making = self.impls_making.len();
    if let Some(blocks) = name
      .rsplit_once("::")
      .and_then(|(ty, _)| self.own_impls.get(ty))
    {
      for (block, place) in blocks {
        self.last_place.set(self.last_place.get().max(*place));
        self.impls_making.push(block.clone());
      }
    }
    let func_value = self.infer_function(
      scope,
      &Some(name.to_string()),
      Some(own),
      &type_params,
      &params,
      &param_types,
      &ret,
      &body,
      &ast,
      module_map,
    );
    self.impls_making.truncate(making);
    self.defining.pop();
    if !self.top_level_functions.contains(&body) {
      self.note_function_value(func_value);
    }
    if let Expr::Function { defaults, .. } = self.hir_db.get_expr(value) {
      if defaults.iter().any(Option::is_some) {
        let defaults = defaults.clone();
        self.param_defaults.insert(func_value, defaults);
      }
    }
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
              "`.{}()` is called, but this parameter's `{}` is used as {}",
              method,
              method,
              crate::english::a(bad.written())
            ));
          }
        };
        let mut fs = fs;
        fs.insert(method.to_string(), merged);
        Ty::Object(Some(fs))
      }
      other => {
        return Err(format!(
          "`.{}()` is called on a parameter used as {}",
          method,
          crate::english::a(other.written())
        ))
      }
    };
    self.ty_db.edit_ty(param_idx, |_| next.clone());
    Ok(())
  }

  #[allow(clippy::too_many_arguments)]
  pub(super) fn infer_function(
    &mut self,
    scope: &mut Scope,
    name: &Option<String>,
    own: Option<Rc<Later>>,
    type_params: &[(String, Option<String>)],
    params: &[String],
    param_types: &[Option<hir::ty::TypeExpr>],
    ret: &Option<hir::ty::TypeExpr>,
    body: &DatabaseIdx,
    ast: &ast::expr::Function,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let following = self.held.start_definition(*body);
    // `f name<T, U: Trait>(...)`: inside, a parameter typed `T` is what its bound allows
    // (any value, without one); calls check that each type parameter agrees with itself.
    // The names are the HIR's: a linked module's bounds are renamed there (`math/Rounding`).
    let bound_spans = ast.type_param_bound_spans();
    for (i, (_, bound)) in type_params.iter().enumerate() {
      if let Some(b) = bound {
        if !self.trait_names.contains(b) && !self.trait_requirements.contains_key(b) {
          self.diagnostics.push_labeled(
            "type::unknown_type",
            format!("cannot find trait `{}` in this scope", b),
            bound_spans
              .get(i)
              .copied()
              .flatten()
              .unwrap_or_else(|| ast.span()),
            "a bound must be a trait".to_string(),
          );
        }
      }
    }
    let views: FxIndexMap<String, Ty> = type_params
      .iter()
      .map(|(name, bound)| {
        let view = match bound {
          Some(b) => Ty::Trait(b.into()),
          None => Ty::Generic,
        };
        (name.clone(), view)
      })
      .collect();
    let in_scope: Vec<String> = self
      .type_param_scope
      .iter()
      .cloned()
      .chain(type_params.iter().map(|(n, _)| n.clone()))
      .collect();
    let outer_params = std::mem::replace(&mut self.type_param_scope, in_scope);
    // (Its own hide those of a function it's in, of the same name.)
    let outer_body_params = self.body_type_params.clone();
    self
      .body_type_params
      .retain(|name, _| !views.contains_key(name));
    let mut in_body = self.body_type_params.clone();
    in_body.extend(views.clone());
    // A name given to two parameters is reported at the second: the function keeps one
    // parameter per name, so calls would otherwise be told they pass too many arguments.
    let names = ast.param_idents();
    for (i, name_here) in names.iter().enumerate() {
      let again = &name_here.name;
      if let Some(first) = names[..i].iter().find(|n| n.name == *again) {
        let what = match name {
          Some(n) => format!("`{}`", n),
          None => "this function".to_string(),
        };
        self.diagnostics.push(
          Diagnostic::error(
            "type::duplicate_parameter",
            format!("{} has two parameters named `{}`", what, again),
            name_here.span,
          )
          .with_primary_label(format!("`{}` named again here", again))
          .with_label(first.span, format!("`{}` first named here", again)),
        );
      }
    }
    let params: FxIndexMap<String, TypedDatabaseIdx> = params
      .iter()
      .enumerate()
      .map(|(i, name)| {
        // An annotated parameter starts as (and stays) its written type; an unannotated
        // one starts unknown and its type is learned from how the body uses it.
        let idx = match param_types.get(i).and_then(Option::as_ref) {
          Some(annotation) => {
            let written = self.resolve_type(annotation, module_map);
            let ty = Self::substitute(&written, &views);
            let idx = self.ty_db.alloc(TypedExpr::FunctionParameter {
              name: name.clone(),
              ty,
            });
            self.annotated_params.insert(idx);
            if Self::mentions_param(&written) {
              self.generic_param_types.insert(idx, written);
            }
            idx
          }
          None => self.ty_db.alloc(TypedExpr::FunctionParameter {
            name: name.clone(),
            ty: Ty::Generic,
          }),
        };
        // A repeated name (reported above) keeps its place under a name no code can
        // write, so the function still takes as many arguments as it was written with.
        let key = if params[..i].contains(name) {
          format!("{}#{}", name, i)
        } else {
          name.clone()
        };
        (key, idx)
      })
      .collect();
    if self.hir_db.default_of(body).is_none() {
      // (A pattern has no name.)
      let hidden = |name: &str| name.starts_with(ast::ty::HIDDEN_PARAMETER);
      let named = ast.params().zip(&params);
      for (token, (_, param)) in named.filter(|(_, (name, _))| !hidden(name)) {
        self.note_name(*body, token.text_range(), *param);
      }
    }
    match &own {
      Some(own) => scope.push_named_frame(own),
      None => scope.push_function_frame(),
    }
    scope.define_args(&params);
    self.report_default_problems(body);
    // A check of this function inside a check of it (checked ahead for a function its body
    // calls): what that one guesses its call to itself gives (see below), which this one
    // starts from, and puts back when it's done.
    let outer = own
      .as_ref()
      .map(|own| (own.declared(), own.take_called_inside()));
    // What a call from inside gives, while the body is checked: what it declares (as written,
    // which is a task for an async function), if that names no type parameter. What resolving
    // it reports is reported again below.
    if let (Some(own), Some(annotation)) = (&own, ret.as_ref()) {
      let reported = self.diagnostics.bundle.items.len();
      let written = self.resolve_type(annotation, module_map);
      self.diagnostics.bundle.items.truncate(reported);
      let known = !matches!(written, Ty::Error | Ty::Generic) && !Self::mentions_param(&written);
      own.declare(known.then_some(written));
    }
    let reported = self.diagnostics.bundle.items.len();
    self.start_checking(own.clone(), &params);
    let logged = self.ahead_log.len();
    let left_out = self.left_out_branches;
    if let Some(annotation) = ret {
      self.want_written(body, annotation, module_map);
    }
    let (mut body_idx, mut body_ty) =
      self.infer_body_with_ahead(&in_body, scope, body, ret.as_ref(), module_map);
    // A function that calls itself and doesn't declare what it gives: the call inside gave
    // a type that isn't known, which a `match` around it leaves out (`match n { 0 =>
    // Option::None, _ => f(n - 1) }` would give only `Option::None`). So the body is checked
    // again with what it gave as the call's guess, until the guess is what it gives. When
    // that doesn't settle, or a guess makes errors the check without one didn't (it can be
    // too narrow: a parameter's type learned from its uses, say), the body is checked as it
    // was, with the call unknown (and so too an `if` with the call in a branch, which the
    // first check left the branch out of).
    let errors = |checker: &Self| {
      checker.diagnostics.bundle.items[reported..]
        .iter()
        .filter(|d| d.is_error())
        .count()
    };
    let unguessed_errors = errors(self);
    let mut recursive_result = None;
    let mut called_inside = false;
    let mut endless = false;
    if let (Some(own), None) = (&own, ret.as_ref()) {
      let call_ty = |checker: &Self, idx: &TypedDatabaseIdx, ty: &Ty| {
        if checker.ty_db.contains_await(idx) {
          Ty::Task(Box::new(ty.clone()))
        } else {
          ty.clone()
        }
      };
      let mut tries = 0;
      let mut unguessed = false;
      let mut deeper = 0;
      while own.take_called_inside() && !matches!(body_ty, Ty::Generic | Ty::Error) {
        called_inside = true;
        let gives = call_ty(self, &body_idx, &body_ty);
        let guess = own.declared();
        // Deeper than what the call was taken to give: what it gives isn't settled, though the two are
        // of one struct or enum. If it always is, there's no end to it.
        let is_deeper = guess.as_ref().is_some_and(|g| gives.depth() > g.depth());
        deeper = if is_deeper { deeper + 1 } else { 0 };
        if deeper == MAX_RECURSIVE_GUESSES && errors(self) <= unguessed_errors {
          endless = true;
          unguessed = true;
          break;
        }
        if !is_deeper
          && guess.as_ref().is_some_and(|g| g.type_eq(&gives))
          && errors(self) <= unguessed_errors
        {
          recursive_result = Some(gives);
          break;
        }
        if tries == MAX_RECURSIVE_GUESSES || errors(self) > unguessed_errors {
          unguessed = true;
          break;
        }
        tries += 1;
        // (Two tasks are joined as one of either value, as `union_of` doesn't join them.)
        own.declare(Some(match (guess, gives) {
          (_, gives) if is_deeper => gives,
          (Some(Ty::Task(g)), Ty::Task(t)) => Ty::Task(Box::new(g.union_of(&t))),
          (Some(g), gives) => g.union_of(&gives),
          (None, gives) => gives,
        }));
        self.diagnostics.bundle.items.truncate(reported);
        self.forget_ahead_since(logged);
        (body_idx, body_ty) = self.infer_body_with(&in_body, scope, body, module_map);
      }
      // No guess held, or the body with a branch left out gave nothing to guess from: as
      // it was, with the call unknown.
      let settled = recursive_result.is_some();
      if unguessed || (!settled && self.left_out_branches > left_out) {
        own.declare(None);
        self.diagnostics.bundle.items.truncate(reported);
        self.forget_ahead_since(logged);
        let keep = std::mem::replace(&mut self.keep_unguessed_branches, true);
        (body_idx, body_ty) = self.infer_body_with(&in_body, scope, body, module_map);
        self.keep_unguessed_branches = keep;
      }
    }
    if endless && self.endless_results.insert(*body) {
      self.report_endless_result(name.as_deref(), body, &body_idx, ast, false);
    }
    // A method that calls itself: its other branches give what the calls do, which were left out.
    let method = self.methods_checked.last();
    let is_own = method.is_some_and(|m| m.calls_itself && m.depth == self.try_scopes.len() + 1);
    if is_own && ret.is_none() && !matches!(body_ty, Ty::Generic | Ty::Error | Ty::Never) {
      recursive_result = Some(match self.ty_db.contains_await(&body_idx) {
        true => Ty::Task(Box::new(body_ty.clone())),
        false => body_ty.clone(),
      });
    }
    if let (Some(own), Some((guess, outer_called))) = (&own, outer) {
      called_inside |= own.take_called_inside();
      own.declare(guess);
      own.set_called_inside(outer_called || called_inside);
    }
    // `f name(...): Type`: the body must produce that type. When the body's type isn't
    // known here, the function is taken to return the declared type.
    // A declared result written with type parameters, checked at each call against what
    // they stand for there.
    let mut generic_ret = None;
    let mut unsure_ret = None;
    let mut goes_by = None;
    let mut declared_ret = None;
    let is_async = self.ty_db.contains_await(&body_idx);
    // A field's or parameter's default: what's said of it is about that.
    let default_of = self.hir_db.default_of(body).cloned();
    if default_of.is_some() && matches!(self.hir_db.get_expr(body), Expr::Missing) {
      body_idx = self.ty_db.alloc(TypedExpr::Error);
      body_ty = Ty::Error;
    }
    // An async function's annotation is what its calls give, `Task<T>`; its body gives the
    // `T`.
    let resolved = ret
      .as_ref()
      .map(|annotation| (annotation, self.resolve_type(annotation, module_map)));
    let resolved = match resolved {
      Some((annotation, Ty::Task(inner))) if is_async => Some((annotation, *inner)),
      Some((annotation, other))
        if is_async && default_of.is_some() && !matches!(other, Ty::Error | Ty::Generic) =>
      {
        let field = default_of.as_ref().map_or("", |d| d.name());
        self.diagnostics.push(
          Diagnostic::error(
            "type::mismatch",
            format!("the default of `{}` can't wait for a task", field),
            self.hir_db.get_expr(body).span(),
          )
          .with_primary_label("this awaits".to_string())
          .with_label(
            self.type_span(annotation),
            format!("`{}` is declared `{}` here", field, other.written()),
          )
          .with_help(match &default_of {
            Some(hir::DefaultOf::Parameter(name)) => {
              format!(
                "await the value before the call, and give it as `{}=...`",
                name
              )
            }
            _ => format!(
              "await the value before building the struct, and give it as `{}: ...`",
              field
            ),
          }),
        );
        None
      }
      Some((annotation, other)) if is_async && !matches!(other, Ty::Error | Ty::Generic) => {
        let what = name
          .as_deref()
          .map(|n| format!("`{}`", n))
          .unwrap_or_else(|| "this function".to_string());
        self.diagnostics.push(
          Diagnostic::error(
            "type::mismatch",
            format!("{} is async, so its calls give a `Task`", what),
            self.type_span(annotation),
          )
          .with_primary_label(format!("declared `{}`", other.written()))
          .with_help(format!(
            "declare it `: Task<{}>`; it awaits, so it gives a task of its value",
            other.written()
          )),
        );
        None
      }
      other => other,
    };
    if let Some((annotation, written)) = resolved {
      if Self::mentions_param(&written) {
        generic_ret = Some((written.clone(), self.type_span(annotation)));
      }
      let declared = Self::substitute(&written, &views);
      declared_ret = Some(declared.clone());
      if !is_async {
        let span = self.type_span(annotation);
        let converted = self.convert_to(body_idx, &declared, span);
        if converted != body_idx {
          body_idx = converted;
          body_ty = self.ty_db.expr(&body_idx).ty();
        }
      }
      let given = self.value_of(body_idx);
      let fits =
        self.conforms(&body_ty, &declared, module_map) || self.may_be_given(&given, &declared);
      let fits = fits && self.stored_functions_do(scope, body_idx, &declared, module_map);
      if !fits && !matches!(body_ty, Ty::Error) {
        let what = name
          .as_deref()
          .map(|n| format!("`{}`", n))
          .unwrap_or_else(|| "this function".to_string());
        let (title, declared_here) = match &default_of {
          Some(of) => {
            let field = of.name();
            (
              format!("the default of `{}` has the wrong type", field),
              format!("`{}` is declared `{}` here", field, declared.written()),
            )
          }
          None => (
            format!("{} returns the wrong type", what),
            format!(
              "{} is declared to return `{}` here",
              what,
              declared.written()
            ),
          ),
        };
        let mut d = Diagnostic::error("type::mismatch", title, self.hir_db.get_expr(body).span())
          .with_primary_label(format!(
            "expected `{}`, found `{}`",
            declared.written(),
            body_ty.written()
          ));
        // `f() { a()?; Result::Ok(1) }`: with a `?`, what comes last is wrapped.
        if self.ty_db.contains_try(&body_idx) {
          if let Some(part) = self.wrapped_twice(&body_ty, &declared, module_map) {
            d = d.with_help(format!(
              "a function that uses `?` puts what comes last in `{part}` itself: give the \
               value alone, or add a `?` to what gives a whole `{}`",
              if part == "Ok" { "Result" } else { "Option" },
            ));
          }
        }
        // (An exported function's result with its `out`s is written nowhere as one type.)
        let declared_at = self.type_span(annotation);
        if !declared_at.is_empty() {
          d = d.with_label(declared_at, declared_here);
        }
        if let Some(help) = self.comparison_help(name.as_deref()) {
          d = d.with_help(help);
        }
        self.diagnostics.push(d);
      } else {
        let unsaid = match (&body_ty, &declared) {
          (_, Ty::Generic) => None,
          (Ty::Generic, _) => self.unsaid_by(&body_idx),
          _ => None,
        };
        if let Some(kept) = unsaid {
          let what = name.as_deref().map(|n| format!("`{}`", written_name(n)));
          let what = what.unwrap_or_else(|| "this function".to_string());
          let d = Diagnostic::error(
            "type::mismatch",
            format!("nothing says that {} returns what it's declared to", what),
            self.hir_db.get_expr(body).span(),
          )
          .with_primary_label(format!("what `{}` gives isn't known", kept))
          .with_label(
            self.type_span(annotation),
            format!(
              "{} is declared to return `{}` here",
              what,
              declared.written()
            ),
          )
          .with_help(format!(
            "say what it gives in the type of `{}`: `f(...): {}`",
            kept,
            declared.written()
          ));
          self.diagnostics.push(d);
        }
        let told = self.tells_all(&body_ty);
        if !told || params.values().any(|p| !self.annotated_params.contains(p)) {
          unsure_ret = Some(self.type_span(annotation));
        }
        // (One that never gives anything back says more than what's written.)
        let returns = !matches!(body_ty, Ty::Never);
        if told && returns && generic_ret.is_none() && self.is_all_written(&params, &declared) {
          goes_by = Some(declared.clone());
        }
        if matches!(body_ty, Ty::Generic) {
          body_ty = declared;
        } else if let Some(filled) = Self::filled_from(&body_ty, &declared) {
          body_ty = filled;
        }
      }
    }
    self.type_param_scope = outer_params;
    self.body_type_params = outer_body_params;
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
    // The name it goes by in the typed program.
    let hidden = own.as_ref().and_then(|own| own.hidden.as_deref());
    let expr = TypedExpr::FunctionDef(FunctionDef {
      name: hidden.map(str::to_string).or_else(|| name.clone()),
      params,
      body: body_idx,
      body_hir: *body,
      closure_scope: scope.flatten(),
      ty,
    });
    scope.pop_frame();
    let idx = self.ty_db.alloc(expr);
    if let Some(own) = own {
      own.reach(idx);
    }
    if goes_by.is_some() && self.uses_unknown(&body_idx) {
      self.note_unsure();
    }
    let is_sure = self.end_checking(scope, idx);
    // (A default's function has no name of its own: its syntax is the field's.)
    if let (None, Some(token)) = (&default_of, ast.name()) {
      self.note_name(*body, token.text_range(), idx);
    }
    if let Some(ret) = generic_ret {
      let open = Self::substitute(&ret.0, &FxIndexMap::default());
      self.open_ret_types.insert(idx, open);
      self.generic_ret_types.insert(idx, ret);
    }
    if let Some(span) = unsure_ret {
      self.unsure_ret_types.insert(idx, span);
    }
    if let Some(ret) = goes_by.filter(|_| is_sure) {
      self.written_results.insert(idx, ret);
    }
    if let Some(ret) = declared_ret {
      self.declared_ret_types.insert(idx, ret);
    }
    if let Some(ty) = recursive_result {
      self.recursive_results.insert(idx, ty);
    }
    if !in_body.is_empty() {
      self.type_params_in.insert(idx, in_body);
    }
    self.held.following = following;
    idx
  }
}

/// How many times a function that calls itself is checked again with a better guess for
/// what the call gives (see `infer_function`), before it's taken not to settle.
const MAX_RECURSIVE_GUESSES: usize = 4;

impl TyCheck {
  /// What each function with a declared result declares (its value, for an async one), by
  /// its body. Its own type has what the body gives, which may be narrower.
  pub fn declared_results(&self) -> impl Iterator<Item = (TypedDatabaseIdx, &Ty)> {
    self
      .declared_ret_types
      .iter()
      .filter_map(|(def, ty)| match self.ty_db.expr(def) {
        TypedExpr::FunctionDef(FunctionDef { body, .. }) => Some((*body, ty)),
        _ => None,
      })
  }

  /// The same as each call goes by, for [`TyCheck::with_declared_args`]: see `declared_open`.
  pub fn declared_open_results(&self) -> impl Iterator<Item = (TypedDatabaseIdx, &Ty)> {
    self
      .declared_ret_types
      .keys()
      .filter_map(|def| match self.ty_db.expr(def) {
        TypedExpr::FunctionDef(FunctionDef { body, .. }) => Some((*body, self.declared_open(def)?)),
        _ => None,
      })
  }

  /// What the function `def` is declared to return, for [`TyCheck::with_declared_args`]: with
  /// each of its type parameters unknown, also one with a bound, as it's another type at each call.
  pub(super) fn declared_open(&self, def: &TypedDatabaseIdx) -> Option<&Ty> {
    self
      .open_ret_types
      .get(def)
      .or_else(|| self.declared_ret_types.get(def))
  }

  /// `actual` with what it couldn't tell (a recursive call's result, `[]`'s elements) taken
  /// from the `declared` type it conforms to. `None` if it had nothing to fill in.
  pub(super) fn filled_from(actual: &Ty, declared: &Ty) -> Option<Ty> {
    if Self::mentions_param(declared) {
      return None;
    }
    match (actual, declared) {
      (Ty::Generic, d) => Some(d.clone()),
      (Ty::Array(ArrayTy::Of(a)), Ty::Array(ArrayTy::Of(d))) if matches!(**a, Ty::Generic) => {
        Some(Ty::Array(ArrayTy::Of(d.clone())))
      }
      (Ty::Map(..), Ty::Map(..)) if actual.has_open_map() || actual.has_unknown() => {
        Some(declared.clone())
      }
      _ => None,
    }
  }

  /// A call's result `actual` (the body's, checked with the call's arguments) with each
  /// struct instance's type arguments taken from the function's `declared` result: the
  /// variants stay what the body narrowed them to (`g(1)` may give only `Result::Ok`), but
  /// their arguments are the declared ones (`Result::Err<number, E>`, not `E::A`, nor `_`
  /// for an error type an `Ok` doesn't know). What `declared` doesn't say, as it's a type
  /// parameter's (the `_` of a `Result<[_], E>`), is what this call worked out.
  pub fn with_declared_args(actual: &Ty, declared: &Ty) -> Ty {
    // An async function's declared result is its task's value.
    match (actual, declared) {
      (Ty::Task(a), Ty::Task(d)) => return Ty::Task(Box::new(Self::with_declared_args(a, d))),
      (Ty::Task(a), d) => return Ty::Task(Box::new(Self::with_declared_args(a, d))),
      _ => {}
    }
    let filled = Self::filled_from(actual, declared);
    let actual = filled.as_ref().unwrap_or(actual);
    let declared_members = declared.members();
    let fix = |m: &Ty| -> Ty {
      let Ty::Instance(name, args, _) = m else {
        return m.clone();
      };
      let declared_args = declared_members.iter().find_map(|d| match d {
        Ty::Instance(n, dargs, _) if n == name && !dargs.is_empty() => Some(dargs),
        _ => None,
      });
      let Some(dargs) = declared_args else {
        return m.clone();
      };
      let args = dargs
        .iter()
        .enumerate()
        .map(|(i, d)| {
          let worked_out = args.get(i).unwrap_or(&Ty::Generic);
          if Self::mentions_param(d) || matches!(d, Ty::Generic | Ty::Error) {
            worked_out.clone()
          } else if d.has_unknown() {
            // (An `Err` says nothing of what's in the `Ok` beside it.)
            let told = d.told(worked_out);
            if told.has_unknown() {
              told.told_by_all(actual.type_arguments(name, i))
            } else {
              told
            }
          } else {
            d.clone()
          }
        })
        .collect();
      Ty::Instance(*name, args, None)
    };
    match actual {
      Ty::Union(members) => Ty::Union(members.iter().map(fix).collect()),
      other => fix(other),
    }
  }

  /// [`TyCheck::infer_function_body`], with `params` the type parameters in scope in it.
  pub(super) fn infer_body_with(
    &mut self,
    params: &FxIndexMap<String, Ty>,
    scope: &mut Scope,
    body: &DatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> (TypedDatabaseIdx, Ty) {
    let outer = std::mem::replace(&mut self.body_type_params, params.clone());
    let undecided = self.undecided;
    let checked = self.infer_function_body(scope, body, module_map);
    self.undecided = undecided;
    self.body_type_params = outer;
    checked
  }

  /// The type parameters in scope in the body of `function`, called with `args`.
  pub(super) fn type_params_given(
    &self,
    function: &TypedDatabaseIdx,
    args: &FxIndexMap<String, TypedDatabaseIdx>,
  ) -> FxIndexMap<String, Ty> {
    let (Some(in_body), TypedExpr::FunctionDef(FunctionDef { params, .. })) =
      (self.type_params_in.get(function), self.ty_db.expr(function))
    else {
      return FxIndexMap::default();
    };
    let formals: Vec<TypedDatabaseIdx> = params.values().copied().collect();
    let args: Vec<TypedDatabaseIdx> = args.values().copied().collect();
    let mut given = in_body.clone();
    given.extend(self.call_bindings(&formals, &args));
    given
  }

  /// The type of an argument: a function's is what it's declared to return, as calling it gives, where
  /// its own type has what its body gives, which may be narrower. A parameter of one that's only known by the
  /// fields its body reads (`f(user) = user.name`) says nothing of its type: anything with those may be given.
  fn given_type(&self, arg: &TypedDatabaseIdx) -> Ty {
    let Ty::Function { mut params, ret } = self.ty_db.expr(arg).ty() else {
      return self.ty_db.expr(arg).ty();
    };
    // (By its name, too.)
    let mut def = *arg;
    while let Some(Refers::To(to)) = self
      .refers
      .get(&def)
      .filter(|to| !matches!(to, Refers::To(to) if *to == def))
    {
      def = *to;
    }
    let mut known_by_use = Vec::new();
    if let TypedExpr::FunctionDef(FunctionDef { params: own, .. }) = self.ty_db.expr(&def) {
      for (ty, param) in params.iter_mut().zip(own.values()) {
        if matches!(ty, Ty::Object(_)) && !self.annotated_params.contains(param) {
          known_by_use.push(std::mem::replace(ty, Ty::Generic));
        }
      }
    }
    // (Nor does its giving one back.)
    let ret = ret.map(|ret| {
      let known = |ty: &Ty| known_by_use.iter().any(|param| given_back(ty, param));
      match *ret {
        Ty::Union(members) if members.iter().any(known) => {
          let others: Vec<Ty> = members.iter().filter(|m| !known(m)).cloned().collect();
          Box::new(if others.is_empty() {
            Ty::Generic
          } else {
            Ty::union(others)
          })
        }
        one if known(&one) => Box::new(Ty::Generic),
        other => Box::new(other),
      }
    });
    let ret = match (ret, self.declared_open(arg)) {
      (Some(ret), Some(declared)) => Some(Box::new(Self::with_declared_args(&ret, declared))),
      (ret, _) => ret,
    };
    Ty::Function { params, ret }
  }

  /// What a generic function's type parameters stand for at a call, from its arguments.
  pub(super) fn call_bindings(
    &self,
    formals: &[TypedDatabaseIdx],
    args: &[TypedDatabaseIdx],
  ) -> FxIndexMap<String, Ty> {
    let mut bindings = FxIndexMap::default();
    for (formal, arg) in formals.iter().zip(args) {
      if let Some(written) = self.generic_param_types.get(formal) {
        Self::bind_params(written, &self.given_type(arg), &mut bindings);
      }
    }
    bindings
  }

  /// The field whose function gives what `idx` comes to, if its type doesn't say what that is
  /// (`by: f(i32)`). No call can tell either, as the function isn't known from the field.
  fn unsaid_by(&self, idx: &TypedDatabaseIdx) -> Option<String> {
    match self.ty_db.expr(&self.value_of(*idx)) {
      TypedExpr::DynamicMethodCall {
        receiver,
        method,
        ty: Ty::Generic,
        ..
      } => {
        let Ty::Instance(name, ..) = self.ty_db.expr(receiver).ty() else {
          return None;
        };
        let mut fields = self.declared_fields(&name)?.iter();
        let unsaid = |ty: &Ty| match ty {
          Ty::Function { ret, .. } => ret.as_deref().is_none_or(|ret| *ret == Ty::Generic),
          _ => false,
        };
        let kept = fields.any(|(field, ty)| field == method && unsaid(ty));
        kept.then(|| method.clone())
      }
      TypedExpr::Match { cases, .. } => cases.iter().find_map(|case| self.unsaid_by(&case.body)),
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => (self.unsaid_by(then_branch)).or_else(|| self.unsaid_by(else_branch)),
      _ => None,
    }
  }

  /// At a call of `def`, a generic function declared to return a type written with its
  /// type parameters (`f swap<A, B>(p: Pair<A, B>): Pair<B, A>`): the body's result,
  /// checked here with this call's types, must be that type with them in place. So must that of
  /// one whose parameters don't all have a type (`f go(p): number = p`), as only a call says what
  /// they are. Returns whether it is.
  #[allow(clippy::too_many_arguments)]
  pub(super) fn result_fits(
    &mut self,
    def: &TypedDatabaseIdx,
    name: Option<&str>,
    formals: &[TypedDatabaseIdx],
    args: &[TypedDatabaseIdx],
    result: &Ty,
    call_span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    let unsure = || {
      let span = self.unsure_ret_types.get(def)?;
      Some((self.declared_ret_types.get(def)?.clone(), *span))
    };
    let declared = self.generic_ret_types.get(def).cloned();
    let Some((written, annotation_span)) = declared.or_else(unsure) else {
      return true;
    };
    if matches!(result, Ty::Error | Ty::Generic) {
      return true;
    }
    let mut bindings = self.call_bindings(formals, args);
    let expected = Self::substitute(&written, &bindings);
    if self.conforms(result, &expected, module_map) {
      return true;
    }
    // (Given a variant of an enum, a type parameter is that enum: any of them may be what it gives.)
    for ty in bindings.values_mut() {
      *ty = self.whole_enums(ty);
    }
    let whole = Self::substitute(&written, &bindings);
    if self.conforms(result, &whole, module_map) {
      return true;
    }
    // (`f apart<T>(work: f(): T): Task<T> = thread(...)`, given work that gives a task.)
    if self.runs_built_in(def, 0) && self.conforms(result, &Self::one_task(whole), module_map) {
      return true;
    }
    let what = name
      .map(|n| format!("`{}`", n))
      .unwrap_or_else(|| "this function".to_string());
    self.diagnostics.push(
      Diagnostic::error(
        "type::mismatch",
        format!("{} returns the wrong type here", what),
        call_span,
      )
      .with_primary_label(format!(
        "expected `{}`, found `{}`",
        expected.written(),
        result.written()
      ))
      .with_label(
        annotation_span,
        format!("declared to return `{}`", written.written()),
      ),
    );
    false
  }

  /// What a call of `def` gives, `result`, with what its body didn't say (what's in the `Ok` of a
  /// `Result<T, E>`, where it gave an `Err`) from what its type parameters stand for at this call.
  pub(super) fn told_by_arguments(
    &self,
    def: &TypedDatabaseIdx,
    formals: &[TypedDatabaseIdx],
    args: &[TypedDatabaseIdx],
    result: Ty,
  ) -> Ty {
    let of_enum = matches!(result.each(), [Ty::Instance(..), ..]);
    let Some((written, _)) = self.generic_ret_types.get(def) else {
      return result;
    };
    if !of_enum || !result.has_unknown() {
      return result;
    }
    let mut bindings = self.call_bindings(formals, args);
    // (A number that's written has no type yet.)
    bindings.retain(|_, ty| !super::numbers::holds_flexible(ty));
    for ty in bindings.values_mut() {
      *ty = self.whole_enum(ty).deconst();
    }
    result.told(&Self::substitute(written, &bindings))
  }

  /// `ty`, a task of a task as one of what that gives: what a built-in that runs a function makes
  /// of one that gives a task.
  fn one_task(ty: Ty) -> Ty {
    match ty {
      Ty::Task(mut of) => {
        while let Ty::Task(inner) = *of {
          of = inner;
        }
        Ty::Task(of)
      }
      ty => ty,
    }
  }

  /// Whether `def` gives what a built-in does (`thread`, whose own code waits for nothing), or
  /// another function that does. One that waits gives a task of what its body does, though
  /// that's a task too.
  fn runs_built_in(&self, def: &TypedDatabaseIdx, depth: usize) -> bool {
    let TypedExpr::FunctionDef(FunctionDef { body, .. }) = self.ty_db.expr(def) else {
      return false;
    };
    if depth > 16 || self.ty_db.contains_await(body) {
      return false;
    }
    let mut gives = *body;
    while let TypedExpr::Block { stmts, .. } = self.ty_db.expr(&gives) {
      match stmts.last() {
        Some(TypedStmt::Expr(last)) => gives = *last,
        _ => return false,
      }
    }
    let TypedExpr::FunctionCall {
      def: mut called, ..
    } = self.ty_db.expr(&gives)
    else {
      return false;
    };
    loop {
      called = match (self.ty_db.expr(&called), self.refers.get(&called)) {
        (TypedExpr::FunctionDef(_), _) => return self.runs_built_in(&called, depth + 1),
        (TypedExpr::VariableRef { .. }, Some(Refers::To(to))) if *to != called => *to,
        (TypedExpr::VariableRef { .. }, None | Some(Refers::To(_))) => return true,
        _ => return false,
      };
    }
  }

  /// What a call of `def`, a generic function whose body isn't followed for it, gives: what it's
  /// declared to, with what its type parameters stand for at this call. `None` if that isn't
  /// in terms of them.
  pub(super) fn declared_for(
    &self,
    def: &TypedDatabaseIdx,
    formals: &[TypedDatabaseIdx],
    args: &[TypedDatabaseIdx],
  ) -> Option<Ty> {
    let (written, _) = self.generic_ret_types.get(def)?;
    let mut bindings = self.call_bindings(formals, args);
    for ty in bindings.values_mut() {
      *ty = self.whole_enums(ty);
    }
    let gives = Self::substitute(written, &bindings);
    let gives = match self.runs_built_in(def, 0) {
      true => Self::one_task(gives),
      false => gives,
    };
    Some(match self.is_async(def) {
      true => Ty::Task(Box::new(gives)),
      false => gives,
    })
  }

  /// What a call of `def`, a generic function that's declared to give a task of a type parameter, gives
  /// where its body doesn't say what the task is of, as `thread`'s is a built-in: what the parameter
  /// stands for at this call. (A task of a task is one of what that gives.)
  pub(super) fn task_as_declared(
    &self,
    def: &TypedDatabaseIdx,
    formals: &[TypedDatabaseIdx],
    args: &[TypedDatabaseIdx],
    result: Ty,
  ) -> Ty {
    let unknown = matches!(&result, Ty::Task(of) if matches!(**of, Ty::Generic));
    let written = match self.generic_ret_types.get(def) {
      Some((written @ Ty::Task(_), _)) if unknown => written,
      _ => return result,
    };
    let mut of = Self::substitute(written, &self.call_bindings(formals, args));
    while let Ty::Task(inner) = of {
      of = *inner;
    }
    if Self::mentions_param(&of) || matches!(of, Ty::Generic | Ty::Error) {
      return result;
    }
    Ty::Task(Box::new(self.whole_enum(&of).deconst()))
  }

  /// `ty` with each enum it has some variants of as all of that enum.
  fn whole_enum(&self, ty: &Ty) -> Ty {
    match ty {
      Ty::Union(members) => Ty::union(members.iter().map(|m| self.fold_start(m))),
      one => self.fold_start(one),
    }
  }

  /// Whether `ty` mentions a type parameter.
  pub fn mentions_param(ty: &Ty) -> bool {
    match ty {
      Ty::Param(_) => true,
      Ty::Instance(_, args, _) => args.iter().any(Self::mentions_param),
      Ty::Array(ArrayTy::Of(e)) => Self::mentions_param(e),
      Ty::Array(ArrayTy::Elements(es)) => es.iter().any(Self::mentions_param),
      Ty::Tuple(es) => es.iter().any(Self::mentions_param),
      Ty::Union(es) => es.iter().any(Self::mentions_param),
      Ty::Object(Some(fields)) => fields.values().any(Self::mentions_param),
      Ty::Function { params, ret } => {
        params.iter().any(Self::mentions_param) || ret.as_deref().is_some_and(Self::mentions_param)
      }
      Ty::Task(t) | Ty::Channel(t) => Self::mentions_param(t),
      Ty::Map(k, v) => Self::mentions_param(k) || Self::mentions_param(v),
      _ => false,
    }
  }

  /// At a call of a generic function: the numbers written in the program among `args` are made
  /// what the others say their type parameter is (`same(3, n)`, of `f same<T>(a: T, b: T)` and
  /// `n` an `i64`), as they are for a parameter of a written type.
  pub(super) fn literals_as_type_params(
    &mut self,
    formals: &[TypedDatabaseIdx],
    args: &mut [TypedDatabaseIdx],
    ast: &ast::expr::FunctionCall,
  ) {
    let mut said = FxIndexMap::default();
    let mut literals = Vec::new();
    for (i, (formal, arg)) in formals.iter().zip(args.iter()).enumerate() {
      let Some(written) = self.generic_param_types.get(formal).cloned() else {
        continue;
      };
      let ty = self.given_type(arg);
      if super::numbers::holds_flexible(&ty) {
        literals.push((i, written));
      } else {
        Self::bind_params(&written, &ty, &mut said);
      }
    }
    if said.is_empty() {
      return;
    }
    let spans: Vec<TextRange> = ast.args().map(|a| a.span()).collect();
    for (i, written) in literals {
      let required = Self::substitute(&written, &said);
      let span = spans.get(i).copied().unwrap_or_else(|| ast.span());
      args[i] = self.convert_element(args[i], &required, span);
    }
  }

  /// At a call of a generic function: each type parameter must stand for one type across
  /// the arguments (`f same<T>(a: T, b: T)` takes two of a kind). Reports the first
  /// argument that disagrees; returns whether all agree.
  pub(super) fn type_params_agree(
    &mut self,
    formals: &[TypedDatabaseIdx],
    args: &[TypedDatabaseIdx],
    ast: &ast::expr::FunctionCall,
  ) -> bool {
    let mut bound: FxIndexMap<String, (Ty, usize)> = FxIndexMap::default();
    for (i, (formal, arg)) in formals.iter().zip(args).enumerate() {
      let Some(written) = self.generic_param_types.get(formal).cloned() else {
        continue;
      };
      let mut here = FxIndexMap::default();
      Self::bind_params(&written, &self.given_type(arg), &mut here);
      for (param, ty) in here {
        let one = bound.get(&param).map(|(earlier, _)| {
          // (Variants of one enum are one type, whichever each is known to be: that enum.)
          let whole = || Self::one_type(&self.whole_enum(earlier), &self.whole_enum(&ty));
          Self::one_type(earlier, &ty).or_else(whole)
        });
        match one {
          Some(None) => {
            let (earlier, at) = bound[&param].clone();
            let arg_spans: Vec<TextRange> = ast.args().map(|a| a.span()).collect();
            let mut d = Diagnostic::error(
              "type::type_param",
              format!(
                "`{}` can't be both `{}` and `{}`",
                param,
                earlier.written(),
                ty.written()
              ),
              arg_spans.get(i).copied().unwrap_or_default(),
            )
            .with_primary_label(format!("here `{}` is `{}`", param, ty.written()));
            if let Some(span) = arg_spans.get(at) {
              d = d.with_label(
                *span,
                format!("`{}` is `{}` here", param, earlier.written()),
              );
            }
            self.diagnostics.push(d);
            return false;
          }
          Some(Some(one)) => bound[&param].0 = one,
          None => {
            bound.insert(param, (ty, i));
          }
        }
      }
    }
    true
  }
}

/// Whether `ty`, what a function gives, may be its parameter, of which only the fields of `param` are known.
fn given_back(ty: &Ty, param: &Ty) -> bool {
  match (ty, param) {
    (Ty::Object(Some(fields)), Ty::Object(Some(known))) => {
      ty.has_unknown() && fields.keys().all(|name| known.contains_key(name))
    }
    _ => false,
  }
}
