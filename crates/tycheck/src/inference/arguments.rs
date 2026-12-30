//! Matching a call's arguments to its parameters: arguments given by name
//! (`foo(10, z=20, y=50)`), and parameters left to their defaults
//! (docs/design/optional-parameters.md).
//!
//! It's done before anything else about the call is checked, which then sees an argument
//! for every parameter, in order. So only a call whose definition is known by name can do
//! either: a function called by its own name, or a trait's method.

use super::methods::MethodTarget;
use super::*;
use ast::expr::Argument;

/// A function's or method's parameters (a method's without `self`), as a call needs them.
#[derive(Debug, Clone)]
pub(super) struct CallSignature {
  /// How messages name it: "`foo`", or "method `get` of `Requests`".
  what: String,
  params: Vec<String>,
  /// For each parameter with a default, the function that gives it.
  defaults: Vec<Option<String>>,
}

impl CallSignature {
  pub(super) fn new(what: String, params: &[String], defaults: &[Option<String>]) -> Self {
    let mut defaults = defaults.to_vec();
    defaults.resize(params.len(), None);
    Self {
      what,
      params: params.to_vec(),
      defaults,
    }
  }

  fn has_defaults(&self) -> bool {
    self.defaults.iter().any(Option::is_some)
  }

  /// Which argument each parameter gets: its place as written, or `None` for a default.
  fn matched(
    &self,
    arguments: &[Argument],
    call: TextRange,
  ) -> Result<Vec<Option<usize>>, Box<Diagnostic>> {
    let mut at: Vec<Option<usize>> = vec![None; self.params.len()];
    let mut named_before = None;
    for (i, argument) in arguments.iter().enumerate() {
      let Some(name) = &argument.name else {
        if let Some(named) = named_before {
          return Err(Box::new(
            Diagnostic::error(
              "type::argument_order",
              "an argument without a name comes after one with a name".to_string(),
              argument.span,
            )
            .with_primary_label("which parameter this is for isn't clear".to_string())
            .with_label(named, "given by name here".to_string())
            .with_help("give it by name too, or put it before the named ones".to_string()),
          ));
        }
        match at.get_mut(i) {
          Some(slot) => *slot = Some(i),
          None => return Err(Box::new(self.too_many(arguments.len(), call))),
        }
        continue;
      };
      named_before.get_or_insert(argument.span);
      let Some(param) = self.params.iter().position(|p| p == name.text()) else {
        return Err(Box::new(
          Diagnostic::error(
            "type::unknown_parameter",
            format!("{} has no parameter `{}`", self.what, name.text()),
            name.text_range(),
          )
          .with_primary_label("no parameter has this name".to_string())
          .with_help(self.its_parameters()),
        ));
      };
      if let Some(first) = at[param].and_then(|j| arguments.get(j)) {
        return Err(Box::new(
          Diagnostic::error(
            "type::duplicate_argument",
            format!("`{}` is given twice", name.text()),
            argument.span,
          )
          .with_primary_label("given again here".to_string())
          .with_label(first.span, format!("`{}` is this", name.text())),
        ));
      }
      at[param] = Some(i);
    }
    let missing: Vec<String> = (0..self.params.len())
      .filter(|i| at[*i].is_none() && self.defaults[*i].is_none())
      .map(|i| format!("`{}`", self.params[i]))
      .collect();
    if !missing.is_empty() {
      let names = missing.join(", ");
      return Err(Box::new(
        Diagnostic::error(
          "type::arity",
          format!("{} isn't given {}", self.what, names),
          call,
        )
        .with_primary_label(format!("missing {}", names))
        .with_help(format!(
          "{} no default: add {}",
          if missing.len() == 1 {
            "it has"
          } else {
            "they have"
          },
          (0..self.params.len())
            .filter(|i| at[*i].is_none() && self.defaults[*i].is_none())
            .map(|i| format!("`{}=...`", self.params[i]))
            .collect::<Vec<_>>()
            .join(", ")
        )),
      ));
    }
    Ok(at)
  }

  fn too_many(&self, given: usize, call: TextRange) -> Diagnostic {
    let max = self.params.len();
    let required = self.defaults.iter().filter(|d| d.is_none()).count();
    let count = if required == max {
      max.to_string()
    } else {
      format!("{} to {}", required, max)
    };
    let plural = if max == 1 { "" } else { "s" };
    Diagnostic::error(
      "type::arity",
      format!(
        "{} takes {} argument{} but {} {} given",
        self.what,
        count,
        plural,
        given,
        if given == 1 { "was" } else { "were" }
      ),
      call,
    )
    .with_primary_label(format!(
      "expected {} argument{}, found {}",
      count, plural, given
    ))
  }

  fn its_parameters(&self) -> String {
    let names: Vec<String> = self.params.iter().map(|p| format!("`{}`", p)).collect();
    match names.len() {
      0 => "it takes no arguments".to_string(),
      1 => format!("its only parameter is {}", names[0]),
      _ => format!("its parameters are {}", names.join(", ")),
    }
  }
}

/// A call with an argument for every parameter, in order.
struct Matched {
  callee: TypedDatabaseIdx,
  args: Vec<TypedDatabaseIdx>,
  ast: ast::expr::FunctionCall,
  /// What has to be worked out before the call, to keep the order it's written in.
  before: Vec<TypedStmt>,
}

impl TyCheck {
  /// The call `callee(args)`, as [`TyCheck::infer_function_call_impl`] checks it, after
  /// matching its arguments to the callee's parameters where it names some or leaves some
  /// out.
  pub(super) fn infer_matched_call(
    &mut self,
    scope: &mut Scope,
    callee_hir: &DatabaseIdx,
    callee: &TypedDatabaseIdx,
    args: &Vec<TypedDatabaseIdx>,
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let arguments = Rc::clone(
      self
        .written_arguments
        .entry(*callee_hir)
        .or_insert_with(|| ast.arguments().into()),
    );
    // A syntax error, already reported: the arguments don't line up with `args`.
    if arguments.iter().any(|a| a.value.is_none()) {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    if self.is_host_function(callee) {
      return self.host_call(scope, callee, args, ast, module_map);
    }
    if let Some(at) = args.iter().position(|a| self.spread(a).is_some()) {
      self.push_not_spread(callee, arguments[at].span);
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let named = arguments.iter().find(|a| a.name.is_some());
    let signature = match self.ty_db.expr(callee) {
      // Reported, here or by the call.
      TypedExpr::Error => None,
      TypedExpr::ObjectFieldAccess { object, field, ty } if !matches!(ty, Ty::Error) => {
        let (object, field) = (*object, field.clone());
        self.method_signature(scope, object, &field, &arguments, module_map)
      }
      _ => self.function_signature(scope, callee_hir, named.is_some()),
    };
    let Some(signature) = signature else {
      if let (Some(named), false) = (named, matches!(self.ty_db.expr(callee), TypedExpr::Error)) {
        self.diagnostics.push(
          Diagnostic::error(
            "type::named_argument",
            "this call can't take arguments by name".to_string(),
            named.span,
          )
          .with_primary_label("the function's parameter names aren't known here".to_string())
          .with_help(
            "give its arguments in order: names are for a function called by its own name, or a trait's method"
              .to_string(),
          ),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
      return self.infer_written_call(scope, callee_hir, callee, args, ast, module_map);
    };
    // As it's written: nothing to match, or too few or too many for a function without
    // defaults, which the call reports.
    if named.is_none() && (args.len() == signature.params.len() || !signature.has_defaults()) {
      return self.infer_written_call(scope, callee_hir, callee, args, ast, module_map);
    }
    let at = match signature.matched(&arguments, ast.span()) {
      Ok(at) => at,
      Err(diagnostic) => {
        self.diagnostics.push(*diagnostic);
        return self.ty_db.alloc(TypedExpr::Error);
      }
    };
    scope.push_frame();
    let matched = self.put_in_order(scope, callee, &signature, &at, args, ast, module_map);
    let call = self.infer_written_call(
      scope,
      callee_hir,
      &matched.callee,
      &matched.args,
      &matched.ast,
      module_map,
    );
    scope.pop_frame();
    if matched.before.is_empty() {
      return call;
    }
    let ty = self.ty_db.expr(&call).ty();
    let mut stmts = matched.before;
    stmts.push(TypedStmt::Expr(call));
    self.ty_db.alloc(TypedExpr::Block { stmts, ty })
  }

  /// The arguments in the parameters' order, with the defaults of those left out. When
  /// that changes the order of arguments that do something (`f(b=next(), a=next())`),
  /// they're worked out first, as written, and the call is given what they gave.
  #[allow(clippy::too_many_arguments)]
  fn put_in_order(
    &mut self,
    scope: &mut Scope,
    callee: &TypedDatabaseIdx,
    signature: &CallSignature,
    at: &[Option<usize>],
    args: &[TypedDatabaseIdx],
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Matched {
    let mut args = args.to_vec();
    let mut callee = *callee;
    let mut before = Vec::new();
    let doing: Vec<usize> = at
      .iter()
      .flatten()
      .copied()
      .filter(|i| !self.is_pure(&args[*i]))
      .collect();
    if doing.windows(2).any(|w| w[0] > w[1]) {
      // The receiver comes before any argument.
      if let TypedExpr::ObjectFieldAccess { object, field, ty } = self.ty_db.expr(&callee).clone() {
        if !self.is_pure(&object) {
          let object = self.work_out_before(scope, object, &mut before);
          callee = self
            .ty_db
            .alloc(TypedExpr::ObjectFieldAccess { object, field, ty });
        }
      }
      for (i, arg) in args.iter_mut().enumerate() {
        if doing.contains(&i) {
          *arg = self.work_out_before(scope, *arg, &mut before);
        }
      }
    }
    let reordered = ast.reordered(at);
    let mut in_order = Vec::with_capacity(at.len());
    for (i, default) in at.iter().zip(&signature.defaults) {
      in_order.push(match (i, default) {
        (Some(i), _) => args[*i],
        // `at: string = here()`: where this call is.
        (None, Some(function)) if self.hir_db.gives_the_place(function) => {
          self.place_of(ast.span())
        }
        (None, Some(function)) => {
          let function = self.infer_variable_ref(scope, function);
          let no_arguments = ast.reordered(&[]);
          let value =
            self.infer_function_call_impl(scope, &function, &vec![], &no_arguments, module_map);
          // One of the wrong type is reported where it's written.
          let definition = match self.ty_db.expr(&function) {
            TypedExpr::VariableRef { .. } => self.referent(scope, function).unwrap_or(function),
            _ => function,
          };
          let wrong = self
            .declared_ret_types
            .get(&definition)
            .cloned()
            .is_some_and(|ty| !self.conforms(&self.ty_db.expr(&value).ty(), &ty, module_map));
          if wrong {
            self.ty_db.alloc(TypedExpr::Error)
          } else {
            value
          }
        }
        (None, None) => self.ty_db.alloc(TypedExpr::Error),
      });
    }
    Matched {
      callee,
      args: in_order,
      ast: reordered,
      before,
    }
  }

  /// Has `value` worked out in a `let` of `before`, giving a reference to it.
  fn work_out_before(
    &mut self,
    scope: &mut Scope,
    value: TypedDatabaseIdx,
    before: &mut Vec<TypedStmt>,
  ) -> TypedDatabaseIdx {
    let name = format!("__ds_argument{}", self.arguments_before);
    self.arguments_before += 1;
    scope.define_let(name.clone(), value);
    let reference = self.infer_variable_ref(scope, &name);
    before.push(TypedStmt::VariableDef {
      name,
      value,
      pub_vis: false,
    });
    reference
  }

  /// The signature of the function `callee` names, if it's called by its own name, and
  /// when it may matter: an argument is `named`, or there are defaults to use.
  fn function_signature(
    &self,
    scope: &Scope,
    callee: &DatabaseIdx,
    named: bool,
  ) -> Option<CallSignature> {
    let name = match self.hir_db.get_expr(callee) {
      Expr::VariableRef { var, .. } => var,
      Expr::PathRef { path, .. } if path.len() == 1 => &path[0],
      _ => return None,
    };
    // A call to itself, or to one defined further down.
    if let Some(function) = scope.without_definition(name) {
      if let Some(pending) = &function.pending {
        let (Stmt::FunctionDef { value, .. } | Stmt::VariableDef { value, .. }) = &pending.stmt
        else {
          return None;
        };
        return self.written_signature(name, value);
      }
      return self
        .defining
        .iter()
        .rev()
        .find(|(n, ..)| n == name)
        .map(|(_, signature, _)| signature.clone());
    }
    // Not a parameter, which stands for another function at each call.
    if !scope.is_definition(name) {
      return None;
    }
    let def = scope.def(name)?;
    match self.ty_db.expr(&def) {
      TypedExpr::FunctionDef(_) if !named && !self.param_defaults.contains_key(&def) => None,
      TypedExpr::FunctionDef(f) => {
        let params: Vec<String> = f.params.keys().cloned().collect();
        // Held by a variable, it's a value, which is given all its arguments.
        let defaults = match self.param_defaults.get(&def) {
          Some(defaults) if f.name.as_deref().is_some_and(|f| is_name_for(f, name)) => {
            defaults.as_slice()
          }
          _ => &[],
        };
        Some(CallSignature::new(format!("`{}`", name), &params, defaults))
      }
      _ => None,
    }
  }

  /// The signature of the function `value`, as written.
  pub(super) fn written_signature(&self, name: &str, value: &DatabaseIdx) -> Option<CallSignature> {
    match self.hir_db.get_expr(value) {
      Expr::Function {
        params, defaults, ..
      } => Some(CallSignature::new(format!("`{}`", name), params, defaults)),
      _ => None,
    }
  }

  /// The signature, in its trait, of the method a call with `arguments` calls on `object`,
  /// when it matters: an argument is named, or there are defaults to use.
  fn method_signature(
    &mut self,
    scope: &Scope,
    object: TypedDatabaseIdx,
    method: &str,
    arguments: &[Argument],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<CallSignature> {
    let named = arguments.iter().any(|a| a.name.is_some());
    let signatures: Vec<(String, CallSignature)> = self
      .trait_signatures
      .iter()
      .filter_map(|(trait_name, methods)| {
        let signature = methods.get(method)?;
        // Without a receiver, it isn't called on a value with arguments of its own.
        let params = signature.params.get(1..)?;
        let defaults = signature.defaults.get(1..).unwrap_or(&[]);
        if !named && defaults.iter().all(Option::is_none) {
          return None;
        }
        let of = hir::own_trait_type(trait_name).unwrap_or(trait_name);
        let what = format!("method `{}` of `{}`", method, of);
        Some((
          trait_name.clone(),
          CallSignature::new(what, params, defaults),
        ))
      })
      .collect();
    if signatures.is_empty() {
      return None;
    }
    if !named {
      // One that takes just these arguments.
      let target = self.resolve_method(scope, object, method, arguments.len(), module_map);
      if matches!(
        target,
        MethodTarget::Builtin { .. }
          | MethodTarget::StaticTrait { .. }
          | MethodTarget::Dispatch(..)
          | MethodTarget::Field(_)
          | MethodTarget::FieldSignature { .. }
      ) {
        return None;
      }
    }
    // Those it can be, by the receiver; of several, one the arguments fit.
    let mut possible = Vec::new();
    for (trait_name, signature) in signatures {
      let count = signature.params.len();
      let target = self.resolve_method(scope, object, method, count, module_map);
      // A trait method the call can't use (its trait is hidden, say): the call, with its
      // defaults filled in, says why, as it does without leaving any out.
      // Or it's one of an impl that's being checked, or further down (`self.lines(before="> ")`),
      // which is called without its definition.
      let is_ahead = matches!(target, MethodTarget::Dynamic | MethodTarget::Learned)
        && self.may_be_made(object, &trait_name, method);
      if self.trait_called(&target) == Some(&trait_name)
        || matches!(target, MethodTarget::Refused(_))
        || is_ahead
      {
        possible.push(signature);
      }
    }
    let fits = possible
      .iter()
      .position(|s| s.matched(arguments, TextRange::default()).is_ok());
    (!possible.is_empty()).then(|| possible.swap_remove(fits.unwrap_or(0)))
  }

  /// The trait whose method `target` is.
  fn trait_called<'t>(&'t self, target: &'t MethodTarget) -> Option<&'t String> {
    match target {
      MethodTarget::StaticTrait { impl_fn, .. } => self
        .trait_impl_methods
        .iter()
        .find(|(_, f)| *f == impl_fn)
        .map(|((trait_name, ..), _)| trait_name),
      MethodTarget::TraitSignature { trait_name, .. } => Some(trait_name),
      MethodTarget::Dispatch(trait_name, _) => trait_name.as_ref(),
      _ => None,
    }
  }

  /// Reports what's wrong with the defaults of the parameters of the function whose body
  /// is `body`, or with the default it gives.
  pub(super) fn report_default_problems(&mut self, body: &DatabaseIdx) {
    let hir_db = Rc::clone(&self.hir_db);
    for problem in hir_db.type_function_problems(body) {
      self.diagnostics.push(match problem {
        hir::TypeFunctionProblem::Reserved { span, ty, name } => Diagnostic::error(
          "type::type_function",
          format!("`{}::{}` is built in", ty, name),
          *span,
        )
        .with_primary_label("every struct and enum has this conversion already".to_string())
        .with_help("give the function another name".to_string()),
        hir::TypeFunctionProblem::Twice { span, ty, name } => Diagnostic::error(
          "type::type_function",
          format!("`{}` already has a method or function `{}`", ty, name),
          *span,
        )
        .with_primary_label("declared again here".to_string())
        .with_help("give one of them another name".to_string()),
      });
    }
    for problem in hir_db.default_problems(body) {
      self.diagnostics.push(match problem {
        hir::DefaultProblem::UsesParameter { span, of, uses } => Diagnostic::error(
          "type::default",
          format!("the default of `{}` can't use `{}`", of, uses),
          *span,
        )
        .with_primary_label(format!("`{}` is another parameter", uses))
        .with_help(format!(
          "a default is worked out without the other arguments: make `{}` an `Option`, and choose its value in the body",
          of
        )),
        hir::DefaultProblem::OnValue { span } => Diagnostic::error(
          "type::default",
          "only a function defined by name can have defaults".to_string(),
          *span,
        )
        .with_primary_label("this function is a value, always given all its arguments".to_string())
        .with_help("define it as `f name(...)`, or leave the default out".to_string()),
        hir::DefaultProblem::InImpl { span } => Diagnostic::error(
          "type::default",
          "a method's defaults are its trait's".to_string(),
          *span,
        )
        .with_primary_label("not allowed in an `impl`".to_string())
        .with_help("put the default on the method in the trait: it's the same for every impl".to_string()),
      });
    }
  }
}
