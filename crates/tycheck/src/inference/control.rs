use super::numbers::holds_flexible;
use super::*;
use diagnostics::Diagnostic;

/// The `break`s of one loop being checked (docs/design/loops.md).
#[derive(Debug, Default)]
pub(crate) struct LoopScope {
  /// The types the `break`s seen so far give the loop.
  breaks: Vec<Ty>,
  /// What a bare `break` gives: the accumulator's type in a fold, the last body value's
  /// in a plain loop worked out at compile time. `None` adds nothing to the loop's type: a
  /// plain loop's value so far is a body value, already part of it.
  so_far: Option<Ty>,
  /// A plain `for`, which gives an array of its body's values: a `break` there can't
  /// give a value of its own.
  maps: bool,
}

impl TyCheck {
  /// `break` or `break value`: `never`, its value (or the loop's so far) one the loop can
  /// give. Where it can't be, an error.
  pub(super) fn infer_break(
    &mut self,
    scope: &mut Scope,
    value: Option<&DatabaseIdx>,
    problem: Option<hir::expr::BreakProblem>,
    ast: &ast::expr::BreakExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let value = value.map(|v| self.infer_expr(scope, v, module_map));
    if let Some(problem) = problem {
      use hir::expr::BreakProblem;
      let at = ast.keyword_span();
      let d = match problem {
        BreakProblem::OutsideLoop => {
          Diagnostic::error("type::break", "`break` outside a loop".to_string(), at)
            .with_primary_label("there's no loop around this for it to end".to_string())
        }
        BreakProblem::InFunction => Diagnostic::error(
          "type::break",
          "a `break` can't leave the function it's in".to_string(),
          at,
        )
        .with_primary_label("this is in a function defined inside the loop".to_string())
        .with_note(
          "the function can be called anywhere, even after the loop has ended".to_string(),
        ),
        BreakProblem::InLoopHead => Diagnostic::error(
          "type::break",
          "a `break` can only be in a loop's body".to_string(),
          at,
        )
        .with_primary_label(
          "this is in the loop's head: its array, `where`, condition or starting value".to_string(),
        )
        .with_note("those are worked out to run the body, not as part of it".to_string()),
      };
      self.diagnostics.push(d);
      return self.ty_db.alloc(TypedExpr::Error);
    }
    if value.is_some() && self.loop_scopes.last().is_some_and(|l| l.maps) {
      self.diagnostics.push(
        Diagnostic::error(
          "type::break",
          "this `break` gives a value, but its loop gives an array".to_string(),
          ast.keyword_span(),
        )
        .with_primary_label("this loop's value is an array of its body's values".to_string())
        .with_note("a bare `break` ends the loop with the array built so far".to_string())
        .with_help(
          "to end with a value of its own, make the loop a fold: \
           `for x in xs |Option::None| |found| if x > 10 { break Option::Some(x) } else { found }`"
            .to_string(),
        ),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let gives = match &value {
      Some(v) => Some(self.ty_db.expr(v).ty()),
      None => self.loop_scopes.last().and_then(|l| l.so_far.clone()),
    };
    if let (Some(ty), Some(loop_scope)) = (gives, self.loop_scopes.last_mut()) {
      loop_scope.breaks.push(ty);
    }
    self.ty_db.alloc(TypedExpr::Break {
      value,
      ty: Ty::Never,
    })
  }

  #[allow(clippy::too_many_arguments)]
  pub(super) fn infer_conditional(
    &mut self,
    scope: &mut Scope,
    condition: &DatabaseIdx,
    then_branch: &DatabaseIdx,
    else_branch: &DatabaseIdx,
    span: TextRange,
    guard: Option<&hir::expr::Guard>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    if let Some(guard) = guard {
      self.check_guard(guard);
    }
    let condition_hir = *condition;
    let condition = self.infer_expr(scope, condition, module_map);
    // `if x is T`: `x` has the part of its type that fits `T` in the first branch, the
    // rest in the second.
    let narrowed = self.narrowings(&condition_hir, &condition);
    match self.ty_db.expr(&condition).ty() {
      Ty::Boolean(Some(boolean)) => {
        if let (Some(guard @ hir::expr::Guard { problem: None, .. }), true) = (guard, boolean) {
          self.diagnostics.push(
            Diagnostic::warning(
              "type::unreachable_case",
              "this `else` never runs".to_string(),
              guard.else_span,
            )
            .with_label(
              self.hir_db.get_expr(&condition_hir).span(),
              "this is always `true`".to_string(),
            ),
          );
        }
        let branch = if boolean {
          self.infer_narrowed(scope, then_branch, &narrowed.then, module_map)
        } else {
          self.infer_narrowed(scope, else_branch, &narrowed.otherwise, module_map)
        };
        if self.is_pure(&condition) {
          return branch;
        }
        // Which branch runs is known, but the condition still has to: `if save(x) { ... }`.
        let ty = self.ty_db.expr(&branch).ty();
        self.ty_db.alloc(TypedExpr::Block {
          stmts: vec![TypedStmt::Expr(condition), TypedStmt::Expr(branch)],
          ty,
        })
      }
      // A condition whose type isn't known yet (a parameter, say) may be a boolean at
      // runtime, so check both branches as for an unknown boolean.
      Ty::Boolean(None) | Ty::Generic => {
        let (then_branch_hir, else_branch_hir) = (then_branch, else_branch);
        let calls = self.unguessed_calls;
        let then_branch = self.infer_narrowed(scope, then_branch, &narrowed.then, module_map);
        let then_calls = self.unguessed_calls;
        let else_branch = self.infer_narrowed(scope, else_branch, &narrowed.otherwise, module_map);
        let else_calls = self.unguessed_calls;
        let settled = self.settle_arms(vec![then_branch, else_branch], span);
        let (then_branch, else_branch) = (settled[0], settled[1]);
        let then_ty = self.ty_db.expr(&then_branch).ty();
        let else_ty = self.ty_db.expr(&else_branch).ty();
        // A branch that isn't known for calling the function it's in, with no guess yet for
        // what that gives (`if n == 0 { "done" } else { walk(n - 1) }`): left out, as a
        // `match` leaves such a case out, so the function's body gives a first guess, which
        // it's then checked again with (see `infer_function`).
        let left_out = |ty: &Ty, called: bool, other: &Ty| {
          called
            && !self.keep_unguessed_branches
            && matches!(ty, Ty::Generic)
            && !matches!(other, Ty::Generic | Ty::Error)
        };
        // Otherwise, branches of different types make a union (`if c { 1 } else { "a" }` is
        // `number | string`), and a branch whose type isn't known (a parameter) makes the
        // result unknown: it may be anything, so taking the other branch's type would
        // claim more than is known, and a type test on the result would be decided
        // wrongly. (A function type with unknown parts still joins with another, through
        // `union_of`.)
        //
        // In the body as it's checked for one call, a branch that's only the function again,
        // given the same types, adds nothing to what the others give.
        let ty = if self.gives_what_its_function_does(&then_branch) {
          else_ty.clone()
        } else if self.gives_what_its_function_does(&else_branch) {
          then_ty.clone()
        } else if left_out(&then_ty, then_calls > calls, &else_ty) {
          self.left_out_branches += 1;
          else_ty.clone()
        } else if left_out(&else_ty, else_calls > then_calls, &then_ty) {
          self.left_out_branches += 1;
          then_ty.clone()
        } else if self.is_reported_mix(&then_branch) || self.is_reported_mix(&else_branch) {
          Ty::Error
        } else if matches!(then_ty, Ty::Generic) || matches!(else_ty, Ty::Generic) {
          Ty::Generic
        } else {
          // (`s` or `s.add("a")`, a set of numbers or of strings too, is the latter.)
          held::the_wider(&then_ty, &else_ty).unwrap_or_else(|| then_ty.union_of(&else_ty))
        };
        // A flexible number in a branch is the number type the two make (`if c { x } else
        // { 0 }`, `x` an `f64`).
        let then_span = self.hir_db.get_expr(then_branch_hir).span();
        let else_span = self.hir_db.get_expr(else_branch_hir).span();
        let then_branch = self.convert_to(then_branch, &ty, then_span);
        let else_branch = self.convert_to(else_branch, &ty, else_span);
        let expr = TypedExpr::Conditional {
          condition,
          then_branch,
          else_branch,
          ty,
        };
        self.ty_db.alloc(expr)
      }
      cond_ty => {
        if !matches!(cond_ty, Ty::Error) {
          let at = Some(self.hir_db.get_expr(&condition_hir).span())
            .filter(|s| !s.is_empty())
            .unwrap_or(span);
          let what = if guard.is_some() {
            "a `guard`"
          } else if self.hir_db.is_asserted(condition_hir) {
            "an `assert`"
          } else {
            "an `if`"
          };
          self.diagnostics.push_labeled(
            "type::mismatch",
            format!("{} condition must be a boolean", what),
            at,
            format!("expected `boolean`, found `{}`", cond_ty.written()),
          );
        }
        // A guard's branches are the rest of the function: still checked, for their own
        // mistakes.
        let (then_branch, else_branch) = if guard.is_some() {
          (
            self.infer_expr(scope, then_branch, module_map),
            self.infer_expr(scope, else_branch, module_map),
          )
        } else {
          (
            self.ty_db.alloc(TypedExpr::Error),
            self.ty_db.alloc(TypedExpr::Error),
          )
        };
        self.ty_db.alloc(TypedExpr::Conditional {
          condition,
          then_branch,
          else_branch,
          ty: Ty::Error,
        })
      }
    }
  }

  /// A guard's own mistakes: being where it can't be, and an annotation it can't have.
  pub(super) fn check_guard(&mut self, guard: &hir::expr::Guard) {
    use hir::expr::GuardProblem;
    if let Some(problem) = guard.problem {
      let (label, help) = match problem {
        GuardProblem::InBlock => (
          "this is in a block inside the function's body",
          "give the block's value with a `match` or an `if`",
        ),
        GuardProblem::InLoop => (
          "this is in a loop's body",
          "skip an element with `where`, or end the loop with `break`",
        ),
        GuardProblem::TopLevel => (
          "this is among the program's statements, which give no value",
          "put it in a function",
        ),
      };
      self.diagnostics.push(
        Diagnostic::error(
          "type::guard",
          "a guard can only be at the top of a function's body".to_string(),
          guard.span,
        )
        .with_primary_label(label.to_string())
        .with_note("its `else` gives the function's value, ending the function".to_string())
        .with_help(help.to_string()),
      );
    }
    if let Some(at) = guard.annotation {
      self.diagnostics.push(
        Diagnostic::error(
          "type::guard",
          "a `let ... else` can't have a type annotation".to_string(),
          at,
        )
        .with_primary_label("not checked here".to_string())
        .with_help(
          "write the type in the pattern: `let number n = value else { ... }`".to_string(),
        ),
      );
    }
  }

  /// The type each element of `ty` has, when looping over it.
  pub(super) fn join_element_types_for_iterable(ty: &Ty) -> Ty {
    match ty {
      Ty::Array(a) => a.element(),
      _ => Ty::Generic,
    }
  }

  #[allow(clippy::too_many_arguments)]
  pub(super) fn infer_for_shaped_subexprs(
    &mut self,
    scope: &mut Scope,
    bind_name: &str,
    iterable_ty: &Ty,
    fold_params: Option<&(String, Option<String>)>,
    acc_init: Option<TypedDatabaseIdx>,
    acc_ty: Ty,
    where_clause: Option<&DatabaseIdx>,
    body: &DatabaseIdx,
    ast: &ast::expr::ForExpression,
    module_map: Option<&ModuleMap<'_>>,
  ) -> (Option<TypedDatabaseIdx>, TypedDatabaseIdx) {
    scope.push_frame();
    let elem_ty = Self::join_element_types_for_iterable(iterable_ty);
    let learned = matches!(elem_ty, Ty::Object(None) | Ty::Generic);
    let element = self.alloc_binding(bind_name, elem_ty);
    if learned {
      self.learned_elements.insert(element);
    }
    scope.define(bind_name.to_string(), element);
    if let Some(token) = ast.binding_ident_token() {
      self.note_name(*body, token.text_range(), element);
    }
    if let Some((acc_n, idx_n)) = fold_params {
      // The accumulator changes every iteration, so only its type carries over from the
      // initializer (`acc_ty`), not the initial value (folding `acc` to it would be wrong).
      let named = std::iter::once((acc_n, acc_ty, acc_init));
      for (name, ty, init) in named.chain(idx_n.iter().map(|n| (n, Ty::i32(), None))) {
        let value = self.alloc_binding(name, ty);
        if let Some(init) = init {
          self.state_held(scope, value, init);
        }
        scope.define(name.clone(), value);
        if let Some(token) = ast.fold_param_ident_token(name) {
          self.note_name(*body, token.text_range(), value);
        }
      }
    }
    let where_shaped = where_clause.map(|w| self.infer_expr(scope, w, module_map));
    let body_shaped = self.infer_expr(scope, body, module_map);
    scope.pop_frame();
    (where_shaped, body_shaped)
  }

  #[allow(clippy::too_many_arguments)]
  pub(super) fn infer_for(
    &mut self,
    scope: &mut Scope,
    binding: &Pat,
    iterable: &DatabaseIdx,
    where_clause: Option<&DatabaseIdx>,
    acc_init: Option<&DatabaseIdx>,
    fold_params: Option<&(String, Option<String>)>,
    body: &DatabaseIdx,
    for_ast: &ast::expr::ForExpression,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let span = for_ast.span();
    // A name: HIR gives a pattern's element a hidden one (`for { x, y } in ps`). Anything
    // else follows a syntax error, already reported.
    let bind_name = match binding {
      Pat::Ident { name } => name.clone(),
      _ => return self.ty_db.alloc(TypedExpr::Error),
    };
    // `||`: the first element kept is the starting value.
    let from_first = for_ast.from_first();
    if let (None, Some(init)) = (fold_params, acc_init) {
      self.diagnostics.push(
        Diagnostic::error(
          "type::loop_fold",
          "this loop's starting value has no accumulator to start".to_string(),
          self.hir_db.get_expr(init).span(),
        )
        .with_primary_label("nothing names the value this starts".to_string())
        .with_help("name the accumulator after it: `for x in xs |0| |acc| acc + x`".to_string()),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    if fold_params.is_some() && acc_init.is_none() && !from_first {
      self.diagnostics.push(
        Diagnostic::error(
          "type::loop_fold",
          "this fold has no starting value".to_string(),
          span,
        )
        .with_primary_label("`|acc, i|` needs a starting value before it".to_string())
        .with_help(
          "give the accumulator a starting value, `for x in xs |0| |acc| acc + x`, or start \
           from the first element with `||`: `for x in xs || |acc| acc + x`"
            .to_string(),
        ),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let iterable_typed = self.infer_expr(scope, iterable, module_map);
    let iterable_typed = self.entries_of_map(iterable_typed);
    let iterable_typed = self.each_of_host(iterable_typed, module_map);
    let iterable_ty = match self.ty_db.expr(&iterable_typed).ty() {
      // Each byte, as a number. Known bytes aren't looped over while checking: the loop
      // runs when the program does.
      Ty::Bytes(_) => Ty::array_of(Ty::num(crate::typed_hir::NumTy::U8)),
      ty => ty,
    };
    // Only arrays can be looped over (a union with an array member might be one).
    let loopable = |t: &Ty| matches!(t, Ty::Array(_) | Ty::Generic | Ty::Error | Ty::Trait(_));
    if !iterable_ty.members().iter().any(loopable) {
      self.diagnostics.push(
        Diagnostic::error(
          "type::not_iterable",
          format!(
            "cannot loop over {}",
            crate::english::a(iterable_ty.written())
          ),
          self.hir_db.get_expr(iterable).span(),
        )
        .with_primary_label(format!(
          "this is {}",
          crate::english::a(iterable_ty.written())
        ))
        .with_help(
          "a `for` loop goes over the elements of an array, or the entries of a map".to_string(),
        ),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    // `[]` says nothing of what its elements would be, but what it's declared to be does (a parameter
    // given it, a `let`): the body is checked for one of those.
    let nothing = iterable_ty.is_empty_array();
    let declared = (nothing || !self.held.following)
      .then(|| self.indexed_held(scope, iterable, iterable_typed))
      .flatten();
    let body_over = declared
      .filter(|ty| nothing && matches!(ty, Ty::Array(_)) && !ty.has_unknown())
      .unwrap_or_else(|| iterable_ty.clone());
    // With no starting value, the first element kept starts the accumulator: here, a
    // value of the elements' type, which isn't part of the loop that runs.
    let acc_init_typed = match acc_init {
      Some(i) => Some(self.infer_expr(scope, i, module_map)),
      None if from_first => Some(self.alloc_binding(
        &bind_name,
        Self::join_element_types_for_iterable(&body_over).deconst(),
      )),
      None => None,
    };
    let init_ty = acc_init_typed.as_ref().map(|t| self.ty_db.expr(t).ty());
    // The accumulator's type in the body. Starting from one variant of an enum, it's the
    // enum, with the type arguments the body gives it: the body is checked once to learn
    // them (what's wrong in it is reported by the check after), as the variant alone
    // may not have them (`Option::None`).
    let mut acc_ty = init_ty.as_ref().map(Ty::deconst).unwrap_or(Ty::Generic);
    // The check that settled it, when that can stand for the one after: checking twice at
    // each loop would double the checks of a body for every loop it's inside.
    let mut settled = None;
    // An array or a map known to hold less than it may (a parameter's, given `[J::Null]` for a
    // `[J]`), which the body may add to.
    let start_held = fold_params
      .and(acc_init.and(acc_init_typed))
      .and_then(|init| self.start_held(scope, body, init));
    // Some of an enum's variants, by themselves or in a part of it, which grow to the enum
    // if the body gives another.
    let may_grow = fold_params
      .and(init_ty.as_ref())
      .is_some_and(|t| self.fold_start(t) == *t && self.holds_variant(t));
    // An array, which the body may put others with: `[0]`, given `i64`s, or strings.
    // (Declared to hold any `number`s.)
    let any_number = self.holds_any_number.contains(body);
    let grows = fold_params
      .and(init_ty.as_ref())
      .filter(|t| !t.is_empty_array() && !Self::holds_empty_array(t))
      .is_some_and(|t| Self::holds_array(t) && !t.has_unknown());
    // Starting from `[:]`, it's the map the body makes of it, learned the same way.
    if let Some(start) = fold_params
      .and(init_ty.as_ref())
      .map(|t| self.fold_start(t))
      .filter(|s| {
        Some(s) != init_ty.as_ref()
          || s.has_open_map()
          || Self::holds_empty_array(s)
          || start_held.is_some()
          || self.holds_variant(s)
          || grows
      })
    {
      // Checked with what's known so far until that settles: a step may give a type
      // argument the start didn't have (`Result::Ok` of a `Dog`, starting from one of a
      // `Cat`), which the next check must see, or a `match` on the accumulator would
      // leave out its case for it.
      // A `[]` in it stays one, which a branch joins to what the other gives.
      acc_ty = Self::keeping_empty(&start.deconst(), &start);
      // What it was before its `[]`s that nothing was learned of were taken to hold nothing.
      let mut unlearned: Option<Ty> = None;
      let literals = grows && acc_init_typed.is_some_and(|init| self.has_literals(&init));
      for _ in 0..6 {
        let reported = self.diagnostics.bundle.items.len();
        let errors = self.diagnostics.errors_found;
        let shadows = self.local_shadows;
        let start_of_check = self.start_check();
        self.loop_scopes.push(LoopScope {
          breaks: Vec::new(),
          so_far: Some(acc_ty.clone()),
          maps: false,
        });
        self.learning_loops += 1;
        let (where_first, first) = self.infer_for_shaped_subexprs(
          scope,
          &bind_name,
          &body_over,
          fold_params,
          acc_init_typed,
          acc_ty.clone(),
          where_clause,
          body,
          for_ast,
          module_map,
        );
        self.learning_loops -= 1;
        let breaks = self.loop_scopes.pop().unwrap_or_default().breaks;
        let given = Ty::union(breaks.iter().cloned().chain([self.ty_db.expr(&first).ty()]));
        let next = if !may_grow && Self::variants_of(&start, &given) {
          self.enum_like(&acc_ty, &given)
        } else if start.has_open_map() {
          acc_ty
            .join(&self.ty_db.expr(&first).ty())
            .unwrap_or_else(|| acc_ty.clone())
        } else if Self::holds_empty_array(&start) {
          Self::learned(&acc_ty, &self.ty_db.expr(&first).ty())
        } else {
          acc_ty.clone()
        };
        // (A `[]` this said nothing of stays one, too.)
        let next = Self::keeping_empty(&next.deconst(), &next);
        let next = match grows {
          true => {
            let given = self.ty_db.expr(&first).ty().deconst();
            Some(given)
              .filter(|given| Self::has_all_of(given, &acc_ty))
              .and_then(|given| Self::with_added(&start, literals, any_number, &acc_ty, &given))
              .unwrap_or(next)
          }
          false => next,
        };
        // (Without the literals it starts from as they were by themselves, as above.)
        let given = self.ty_db.expr(&first).ty();
        let given = match mixes::mixed(&[&given]) {
          Some(_) if literals => mixes::but_for(&given, &start.deconst()).unwrap_or(given),
          _ => given,
        };
        // What the start may be, or hold, when that's what the body gives.
        let next = start_held
          .as_ref()
          .filter(|_| !Self::state_takes(&next, &given))
          .and_then(|held| self.more_than(held, &next))
          .unwrap_or(next);
        let next = if may_grow {
          self.grown(&next, &given).unwrap_or(next)
        } else {
          next
        };
        // (What's in a `[:]` is decided once its whole type is, wherever it is in this one.)
        // (Nor is a `[]` kept in it the same as what it becomes.)
        let is_settled = if may_grow
          || start_held.is_some()
          || start.has_open_map()
          || Self::holds_empty_array(&start)
          || grows
        {
          next == acc_ty
        } else {
          next.type_eq(&acc_ty)
        };
        // A branch that puts back what it read of a `[]` says nothing of its elements, though
        // another may: checked with it holding nothing, only the others say.
        let nothing = Self::holding_nothing(&next, &start).filter(|_| is_settled);
        if let (None, Some(nothing)) = (&unlearned, nothing) {
          self.diagnostics.bundle.items.truncate(reported);
          self.diagnostics.errors_found = errors;
          self.local_shadows = shadows;
          unlearned = Some(std::mem::replace(&mut acc_ty, nothing));
          continue;
        }
        if let Some(before) = unlearned
          .as_ref()
          .filter(|_| Self::still_nothing(&next, &start))
        {
          self.diagnostics.bundle.items.truncate(reported);
          self.diagnostics.errors_found = errors;
          self.local_shadows = shadows;
          acc_ty = before.clone();
          break;
        }
        if is_settled && self.stands_for_next(&start_of_check) {
          settled = Some((reported, where_first, first, breaks));
          break;
        }
        self.diagnostics.bundle.items.truncate(reported);
        self.diagnostics.errors_found = errors;
        self.local_shadows = shadows;
        if is_settled {
          break;
        }
        acc_ty = next;
      }
    }
    let mut known_acc_ty = acc_ty.clone();
    // What it starts from is of the type it grew to (`[0]`, of `i64`s).
    let acc_init_typed = match (acc_init_typed, acc_init) {
      (Some(typed), Some(init)) if grows => {
        let span = self.hir_db.get_expr(init).span();
        Some(self.convert_to(typed, &known_acc_ty, span))
      }
      (typed, _) => typed,
    };
    let (reported_before_body, mut where_shaped, mut body_shaped, mut shaped_breaks) = settled
      .unwrap_or_else(|| {
        // A plain loop's bare `break` gives the array so far, which is already the loop's
        // type: it adds nothing.
        self.loop_scopes.push(LoopScope {
          breaks: Vec::new(),
          so_far: fold_params.map(|_| acc_ty.clone()),
          maps: fold_params.is_none(),
        });
        let reported = self.diagnostics.bundle.items.len();
        let (where_shaped, body_shaped) = self.infer_for_shaped_subexprs(
          scope,
          &bind_name,
          &body_over,
          fold_params,
          acc_init_typed,
          acc_ty,
          where_clause,
          body,
          for_ast,
          module_map,
        );
        let breaks = self.loop_scopes.pop().unwrap_or_default().breaks;
        (reported, where_shaped, body_shaped, breaks)
      });
    // Starting from `[]`, a body that puts back what it read of it (`xs.push(xs[0])`) says
    // nothing of the elements by that, though another branch may: checked with the array
    // holding nothing yet, only the others say. Then it's checked again, with what they said.
    let from_empty = fold_params.is_some() && init_ty.as_ref().is_some_and(Ty::is_empty_array);
    let gives_unknown = Self::unknown_elements(&self.ty_db.expr(&body_shaped).ty());
    // One that says what they are but reads some, not knowing it (`xs.push((xs[0] as i32) as u8)`),
    // is checked again too, so that what it reads has its type.
    let reads_unknown =
      |(acc, _): &(String, Option<String>)| self.reads_unknown_element(&body_shaped, acc);
    if from_empty && (gives_unknown || fold_params.is_some_and(reads_unknown)) {
      let shadows = self.local_shadows;
      let mut check = |this: &mut Self, state: Ty| {
        this.loop_scopes.push(LoopScope {
          breaks: Vec::new(),
          so_far: Some(state.clone()),
          maps: false,
        });
        let (where_shaped, body_shaped) = this.infer_for_shaped_subexprs(
          scope,
          &bind_name,
          &body_over,
          fold_params,
          acc_init_typed,
          state,
          where_clause,
          body,
          for_ast,
          module_map,
        );
        let breaks = this.loop_scopes.pop().unwrap_or_default().breaks;
        (where_shaped, body_shaped, breaks)
      };
      let errors = self.diagnostics.errors_found;
      let others = if gives_unknown {
        let before = self.diagnostics.bundle.items.len();
        let (_, others, _) = check(self, Ty::array_of(Ty::Never));
        self.diagnostics.bundle.items.truncate(before);
        self.diagnostics.errors_found = errors;
        self.local_shadows = shadows;
        others
      } else {
        body_shaped
      };
      let others = self.ty_db.expr(&others).ty().deconst();
      let says = matches!(&others, Ty::Array(a) if !matches!(a.element(), Ty::Never));
      if says && !Self::unknown_elements(&others) && !others.has_unknown() {
        let reported = self
          .diagnostics
          .bundle
          .items
          .split_off(reported_before_body);
        let checked = check(self, others.clone());
        let given = self.ty_db.expr(&checked.1).ty();
        if self.diagnostics.bundle.items.len() == reported_before_body && given.type_eq(&others) {
          (where_shaped, body_shaped, shaped_breaks) = checked;
          known_acc_ty = others;
        } else {
          // It doesn't hold for all of the body: as it was.
          self.diagnostics.bundle.items.truncate(reported_before_body);
          self.diagnostics.bundle.items.extend(reported);
          self.diagnostics.errors_found = errors;
        }
      }
    }
    let mut determinate_ty: Option<Ty> = None;
    // What's checked for each element, when that works the loop out.
    let mut steps: Vec<TypedDatabaseIdx> = Vec::new();
    // Each element, when the array's are all known: a literal's own, or for any other
    // array whose type lists them (a variable holding `[3, 12, 40]`, a parameter given
    // one), the element read with its type. Only types are worked out from them; the
    // loop that runs is the one checked above.
    let elements = match self.ty_db.expr(&iterable_typed).clone() {
      TypedExpr::Array {
        vals: Some(elem_idxs),
        ty: Ty::Array(ArrayTy::Elements(elem_tys)),
        ..
      } => (elem_idxs.len() == elem_tys.len()).then_some(elem_idxs),
      _ => match &iterable_ty {
        Ty::Array(ArrayTy::Elements(elem_tys)) => Some(
          elem_tys
            .iter()
            .map(|ty| self.alloc_binding(&bind_name, ty.clone()))
            .collect(),
        ),
        _ => None,
      },
    };
    if let Some(elem_idxs) = elements.filter(|e| self.unrolls(e.len())) {
      // Warnings come from checking the body for every element at once (above), not for
      // one of them: `x == "a"` is always false for `true`, but not in the loop.
      self.diagnostics.quiet_warnings += 1;
      self.names.for_one += 1;
      {
        let mut determinate_ok = true;
        // With no starting value, nothing until the first element kept.
        let mut running_acc = if from_first { None } else { acc_init_typed };
        // A plain loop's body values, one per element kept.
        let mut mapped: Vec<Ty> = Vec::new();
        // The value of a `break` known to happen: the rest of the array isn't looked at.
        let mut broke: Option<Ty> = None;
        for (k, elem_idx) in elem_idxs.iter().enumerate() {
          scope.push_frame();
          scope.define(bind_name.clone(), *elem_idx);
          if let Some((acc_n, idx_n)) = fold_params {
            let acc_val = running_acc
              .or(acc_init_typed)
              .expect("fold requires initializer");
            scope.define(acc_n.clone(), acc_val);
            if let Some(idx_n) = idx_n {
              let i_lit = self.ty_db.alloc(TypedExpr::Number {
                ty: crate::typed_hir::NumTy::I32,
                val: Some(crate::typed_hir::Num::Int(k as i128)),
              });
              scope.define(idx_n.clone(), i_lit);
            }
          }
          if let Some(widx) = where_clause {
            let w_typed = self.infer_expr(scope, widx, module_map);
            steps.push(w_typed);
            match self.ty_db.expr(&w_typed).ty().clone() {
              Ty::Boolean(Some(false)) => {
                scope.pop_frame();
                continue;
              }
              Ty::Boolean(Some(true)) => {}
              Ty::Boolean(None) => {
                determinate_ok = false;
                scope.pop_frame();
                break;
              }
              other => {
                if !matches!(other, Ty::Error) {
                  let at = where_clause
                    .map(|w| self.hir_db.get_expr(w).span())
                    .unwrap_or(span);
                  self.diagnostics.push_labeled(
                    "type::mismatch",
                    "a `where` clause must be a boolean".to_string(),
                    at,
                    format!("expected `boolean`, found `{}`", other.written()),
                  );
                }
                determinate_ok = false;
                scope.pop_frame();
                break;
              }
            }
          }
          // The first element kept starts the accumulator; the body runs for the rest.
          if from_first && running_acc.is_none() {
            running_acc = Some(*elem_idx);
            scope.pop_frame();
            continue;
          }
          // A plain loop's bare `break` gives the array so far (`mapped`), noted here only
          // to see that it breaks.
          let so_far = if fold_params.is_some() {
            running_acc.map(|idx| self.ty_db.expr(&idx).ty())
          } else {
            Some(Ty::Void)
          };
          self.loop_scopes.push(LoopScope {
            breaks: Vec::new(),
            so_far,
            maps: fold_params.is_none(),
          });
          let body_typed = self.infer_expr(scope, body, module_map);
          steps.push(body_typed);
          let breaks = self.loop_scopes.pop().unwrap_or_default().breaks;
          scope.pop_frame();
          if !determinate_ok {
            break;
          }
          // A body that never finishes breaks for sure: its `break`s give the loop's value.
          if matches!(self.ty_db.expr(&body_typed).ty(), Ty::Never) && !breaks.is_empty() {
            broke = Some(match breaks.len() {
              // A plain loop's: the array so far.
              _ if fold_params.is_none() => Ty::array_elements(std::mem::take(&mut mapped)),
              1 => breaks.into_iter().next().expect("one break"),
              _ => Ty::union(breaks),
            });
            break;
          }
          // One that may break, depending on what's known only at run time: as for a loop
          // not worked out here.
          if !breaks.is_empty() {
            determinate_ok = false;
            break;
          }
          mapped.push(self.ty_db.expr(&body_typed).ty());
          if fold_params.is_some() {
            running_acc = Some(body_typed);
          }
        }
        if let (true, Some(ty)) = (determinate_ok, broke) {
          determinate_ty = Some(ty);
        } else if determinate_ok {
          determinate_ty = Some(if fold_params.is_some() {
            running_acc
              .map(|idx| self.ty_db.expr(&idx).ty().clone())
              .or_else(|| {
                acc_init_typed
                  .as_ref()
                  .map(|t| self.ty_db.expr(t).ty().clone())
              })
              .unwrap_or(Ty::Generic)
          } else {
            Ty::array_elements(mapped)
          });
        }
        // A plain loop whose body gives nothing gives nothing: no array of them.
        if fold_params.is_none() && matches!(self.ty_db.expr(&body_shaped).ty(), Ty::Void) {
          determinate_ty = determinate_ty.map(|_| Ty::Void);
        }
      }
      self.names.for_one -= 1;
      self.diagnostics.quiet_warnings -= 1;
    }
    // (A literal it starts from isn't of the type it was by itself.)
    if grows
      && determinate_ty
        .as_ref()
        .is_some_and(|ty| mixes::mixed(&[&ty.deconst()]).is_some())
    {
      determinate_ty = None;
    }
    // The body as checked for any element (what the program runs), whose type must be the
    // accumulator's even when the elements are known: a step the elements alone would
    // allow may have left out a `match` case the body needs.
    let checked = {
      let body_ty = match self.ty_db.expr(&body_shaped).ty().clone() {
        // Reported, where the body puts numbers of two types together.
        ty if !any_number && mixes::newly_mixed(&ty, &known_acc_ty) => Ty::Error,
        ty => ty,
      };
      let normal = match &acc_init_typed {
        // A plain loop: an array of its body's values. (One that always breaks ends with
        // none; one whose body gives nothing gives nothing.)
        None if fold_params.is_none() => match body_ty {
          Ty::Never => Ty::array_elements(Vec::new()),
          Ty::Void => Ty::Void,
          Ty::Error => Ty::Error,
          ty => Ty::array_of(ty.deconst()),
        },
        // A body that always breaks: the loop finishes only when it has nothing to run.
        _ if matches!(body_ty, Ty::Never) => init_ty.as_ref().map(Ty::deconst).unwrap_or(Ty::Void),
        Some(init_idx) => {
          let init_ty = match &start_held {
            Some(_) => known_acc_ty.clone(),
            None if grows => known_acc_ty.clone(),
            None => self.ty_db.expr(init_idx).ty().clone(),
          };
          let start = self.fold_start(&init_ty);
          if start != init_ty && Self::variants_of(&start, &body_ty) {
            // Started from one variant of an enum: the enum, with the type arguments the
            // body gives it.
            self.enum_like(&start, &body_ty).deconst()
          } else if matches!(body_ty, Ty::Error)
            || matches!(init_ty, Ty::Error)
            || (matches!(body_ty, Ty::Generic)
              && self.diagnostics.bundle.items[reported_before_body..]
                .iter()
                .any(|d| d.is_error()))
          {
            // A mistake in the body, already reported, left its type unknown.
            Ty::Error
          } else if iterable_ty.is_empty_array() && (from_first || body_ty.has_unknown()) {
            // `[]` says nothing of what its elements would be (nor so of what the first, which
            // `||` starts from, would), so neither may the body; and it never runs.
            init_ty.deconst()
          } else if init_ty == Ty::array_of(Ty::Never) && matches!(body_ty, Ty::Array(_)) {
            // In a check of a loop around this one, whose array holds nothing yet.
            body_ty.deconst()
          } else if init_ty.has_open_map() && Self::stays(&known_acc_ty, &body_ty) {
            known_acc_ty.clone()
          } else if self.trusts_builtins() && body_ty.has_unknown() {
            // What the prelude's built-in method calls give isn't known here.
            init_ty.deconst()
          } else if (may_grow
            && self.fits_state(&known_acc_ty, &body_ty)
            && Self::parts_fit(&known_acc_ty, &body_ty))
            || (matches!(known_acc_ty, Ty::Union(_) | Ty::Tuple(_) | Ty::Object(_))
              && Self::state_takes(&known_acc_ty, &body_ty))
          {
            self.state_given(&known_acc_ty, &body_ty)
          } else if matches!(init_ty, Ty::Generic) || matches!(body_ty, Ty::Generic) {
            // A parameter with no type written: a call says what it is, and is checked. (What
            // the body gives can go by that, too: `a + 1` is a string if `a` is. And so can the
            // body alone: `[0] + xs`.)
            Ty::Generic
          } else if !init_ty.type_eq(&body_ty) || !Self::state_takes(&known_acc_ty, &body_ty) {
            let (message, label) = if from_first {
              (
                "this fold's body and elements have different types",
                format!(
                  "the body gives `{}`, but the elements are `{}`",
                  body_ty.written(),
                  init_ty.written()
                ),
              )
            } else {
              (
                "this fold's body and starting value have different types",
                format!(
                  "the body gives `{}`, but the starting value is `{}`",
                  body_ty.written(),
                  init_ty.written()
                ),
              )
            };
            let mut diagnostic = Diagnostic::error(
              "type::mismatch",
              message.to_string(),
              self.hir_db.get_expr(body).span(),
            )
            .with_primary_label(label)
            .with_note(
              "each step's result becomes the next step's accumulator, so they must have one type"
                .to_string(),
            );
            if from_first {
              diagnostic = diagnostic.with_help(
                "the first element starts the accumulator: to build something else, give a \
                 starting value of that type, `|init|`, in place of `||`"
                  .to_string(),
              );
            }
            self.diagnostics.push(diagnostic);
            Ty::Error
          } else {
            body_ty.deconst()
          }
        }
        None => body_ty.deconst(),
      };
      // What the loop gives when it finishes, or any of its `break`s' values.
      let breaks = shaped_breaks.clone();
      let (normal, shaped_breaks) = self.with_breaks(normal, shaped_breaks);
      let gives = if shaped_breaks.is_empty() || matches!(normal, Ty::Generic | Ty::Error) {
        normal
      } else {
        Ty::union(std::iter::once(normal).chain(shaped_breaks))
      };
      // Started from one variant of an enum, and gives only its variants: the enum, with
      // the type arguments they give it (a `break`'s, too).
      let start = fold_params
        .and(init_ty.as_ref())
        .map(|t| self.fold_start(t))
        .filter(|s| Some(s) != init_ty.as_ref());
      match start {
        Some(start) if Self::variants_of(&start, &gives) => {
          // The `break`s' first: a union keeps one member per variant.
          let given = Ty::union(breaks.into_iter().chain([gives]));
          self.enum_like(&start, &given).deconst()
        }
        _ => gives,
      }
    };
    let worked_out = determinate_ty.is_some();
    // With the elements known, what they give, unless the body's check failed.
    let final_ty = match determinate_ty {
      _ if matches!(checked, Ty::Error) => Ty::Error,
      Some(dt) => dt,
      None => checked,
    };
    // Starting from the first element, there may be none: what was built, if anything.
    let option = from_first.then(|| self.hir_db.compilers_enum(self.origin.as_deref(), "Option"));
    let final_ty = match (final_ty, &option) {
      (Ty::Error, _) => Ty::Error,
      (ty, Some(option)) => self.enum_ty(option, &[ty.deconst()]),
      (ty, None) => ty,
    };
    let typed = self.ty_db.alloc(TypedExpr::For {
      binding: bind_name,
      iterable: iterable_typed,
      where_clause: where_shaped,
      acc_init: if from_first { None } else { acc_init_typed },
      from_first: option,
      fold_acc: fold_params.map(|(a, _)| a.clone()),
      fold_index: fold_params.and_then(|(_, i)| i.clone()),
      body: body_shaped,
      ty: final_ty,
    });
    if worked_out {
      self.ty_db.set_worked_out(typed, steps);
    }
    typed
  }

  /// The body of a `with let`, whose value is at `value`, and the call that closes it.
  pub(super) fn infer_closing(
    &mut self,
    scope: &mut Scope,
    body: &DatabaseIdx,
    close: &DatabaseIdx,
    value: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let typed = self.infer_expr(scope, body, module_map);
    let ty = self.ty_db.expr(&typed).ty();
    // What's wrong with the call is said of the value: nobody wrote the call.
    let reported = self.diagnostics.bundle.items.len();
    self.names.unwritten += 1;
    let closes = self.infer_expr(scope, close, module_map);
    self.names.unwritten -= 1;
    let refused = self.diagnostics.bundle.items[reported..]
      .iter()
      .any(|d| d.is_error());
    self.diagnostics.bundle.items.truncate(reported);
    // (When tests are run, a block: it says it's closing too, then calls.)
    let close = match self.hir_db.get_expr(close) {
      hir::Expr::Block { stmts, .. } => match stmts.last() {
        Some(hir::Stmt::Expr(call)) => call,
        _ => close,
      },
      _ => close,
    };
    let opened = match self.hir_db.get_expr(close) {
      hir::Expr::FunctionCall { func, .. } => match self.hir_db.get_expr(func) {
        hir::Expr::ObjectFieldAccess { object, .. } => Some(*object),
        _ => None,
      },
      _ => None,
    };
    let Some(opened) = opened else {
      return self.ty_db.alloc(TypedExpr::Error);
    };
    self.names.unwritten += 1;
    let opened = self.infer_expr(scope, &opened, module_map);
    self.names.unwritten -= 1;
    let closed = self.ty_db.expr(&opened).ty();
    if matches!(closed, Ty::Error) {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    if refused {
      self.diagnostics.push(
        Diagnostic::error(
          "type::with",
          format!(
            "`with let` can't close {}: it has no `close()`",
            crate::english::a(closed.written())
          ),
          value,
        )
        .with_primary_label(format!("this is {}", crate::english::a(closed.written())))
        .with_help(
          "it needs a method `close` that takes nothing, from any trait: `f close(self)`"
            .to_string(),
        ),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let gives = self.ty_db.expr(&closes).ty();
    if gives.members().iter().any(|m| matches!(m, Ty::Task(_))) {
      self.diagnostics.push(
        Diagnostic::error(
          "type::with",
          format!(
            "`with let` can't wait for the `close()` of {}",
            crate::english::a(closed.written())
          ),
          value,
        )
        .with_primary_label("its `close()` gives a `Task`".to_string())
        .with_help("a `close()` can't `await`: whatever runs it may be stopping".to_string()),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    self.ty_db.alloc(TypedExpr::Closing {
      body: typed,
      close: closes,
      ty,
    })
  }

  /// `while condition body`, or `while condition |init| |state| body`. The loop may never
  /// end, so it isn't run here: the condition and body are checked once, the state's
  /// value unknown, and the loop gives a value of the state's type (or nothing).
  pub(super) fn infer_while(
    &mut self,
    scope: &mut Scope,
    condition: &DatabaseIdx,
    state: Option<&(String, DatabaseIdx)>,
    body: &DatabaseIdx,
    while_ast: &ast::expr::WhileExpression,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let init = state.map(|(_, init)| self.infer_expr(scope, init, module_map));
    let init_ty = init.map(|i| self.ty_db.expr(&i).ty());
    let held = state
      .and(init)
      .and_then(|init| self.start_held(scope, body, init));
    // What the state may become: the enum, starting from one of its variants.
    let start = init_ty.as_ref().map(|t| self.fold_start(t));
    let mut state_ty = start.as_ref().map(Ty::deconst);
    // The state's type is what the body gives it, too (`|[]| |xs| xs.push(1)` holds
    // numbers): the body is checked with what's known so far until that settles, keeping
    // only what the last check reports.
    // (That check, when it can stand for the one after, as in a fold.)
    let any_number = self.holds_any_number.contains(body);
    let mut settled = None;
    if state.is_some() {
      // Whether the body has been checked with an array that holds nothing yet, for what its
      // branches say of the elements that don't read them from it (as in a fold).
      let mut held_nothing = false;
      let literals = init.is_some_and(|init| self.has_literals(&init));
      for check in 0..6 {
        let reported = self.diagnostics.bundle.items.len();
        let errors = self.diagnostics.errors_found;
        let shadows = self.local_shadows;
        let start_of_check = self.start_check();
        self.learning_loops += 1;
        let parts = self.infer_while_parts(
          scope,
          condition,
          state,
          init,
          state_ty.clone(),
          body,
          while_ast,
          module_map,
        );
        self.learning_loops -= 1;
        let body_typed = parts.1;
        // A `break`'s value ends the loop rather than becoming the state.
        let gives = self.ty_db.expr(&body_typed).ty().deconst();
        let known = state_ty.clone().unwrap_or(Ty::Generic);
        let nothing = Ty::array_of(Ty::Never);
        // The same, of the arrays that are parts of the state (`|([], 0)|`).
        let parts_nothing = Self::unknown_as(&known, &gives, &Ty::Never);
        let next = match &start {
          _ if known == nothing => match &gives {
            Ty::Array(a) if !matches!(a.element(), Ty::Never) => Some(gives),
            _ => Some(Ty::array_of(Ty::Generic)),
          },
          _ if !held_nothing
            && Self::unknown_elements(&known)
            && Self::unknown_elements(&gives) =>
          {
            held_nothing = true;
            Some(nothing)
          }
          _ if Self::holds_nothing(&known) => {
            let told = Self::learned(&known, &gives);
            Some(Self::unknown_as(&told, &told, &Ty::Generic))
          }
          _ if !held_nothing && check < 3 && parts_nothing != known => {
            held_nothing = true;
            Some(parts_nothing)
          }
          _ if matches!(gives, Ty::Never | Ty::Error | Ty::Generic) => None,
          Some(start)
            if *start != init_ty.clone().unwrap_or(Ty::Generic)
              && Self::variants_of(start, &gives) =>
          {
            Some(self.enum_like(start, &gives).deconst())
          }
          Some(start) if Self::holds_array(start) && Self::has_all_of(&gives, &known) => {
            Self::with_added(start, literals, any_number, &known, &gives)
          }
          // What's not known takes what the body gives (`|[]|`, then `[number]`).
          _ if matches!(known, Ty::Generic)
            || (Self::unknown_elements(&known) && matches!(gives, Ty::Array(_))) =>
          {
            Some(gives)
          }
          // Nor is what's in a `[]` that's a part of it.
          _ if Self::learned(&known, &gives) != known => Some(Self::learned(&known, &gives)),
          // Another variant of an enum that the state is, or has in it, known as only some.
          _ if self.grown(&known, &gives).is_some_and(|g| g != known) => self.grown(&known, &gives),
          _ => known
            .join(&gives)
            // (Objects whose fields don't join are an object of no known fields, joined.)
            .filter(|joined| Self::keeps_fields(&known, joined))
            // (A set that something else is added to.)
            .or_else(|| held::the_wider(&known, &gives))
            // (What the start is declared to be, known as less.)
            .or_else(|| self.more_than(held.as_ref()?, &known)),
        };
        let next = next.filter(|next| *next != known);
        if next.is_none() && self.stands_for_next(&start_of_check) {
          settled = Some(parts);
          break;
        }
        self.diagnostics.bundle.items.truncate(reported);
        self.diagnostics.errors_found = errors;
        self.local_shadows = shadows;
        match next {
          Some(next) => state_ty = Some(next),
          None => break,
        }
      }
    }
    let (condition_typed, body_typed, breaks) = match settled {
      Some(parts) => parts,
      None => self.infer_while_parts(
        scope,
        condition,
        state,
        init,
        state_ty.clone(),
        body,
        while_ast,
        module_map,
      ),
    };
    let condition_ty = self.ty_db.expr(&condition_typed).ty();
    if !matches!(condition_ty, Ty::Boolean(_) | Ty::Generic | Ty::Error) {
      self.diagnostics.push(
        Diagnostic::error(
          "type::mismatch",
          "a `while` loop's condition must be a boolean".to_string(),
          self.hir_db.get_expr(condition).span(),
        )
        .with_primary_label(format!(
          "expected `boolean`, found `{}`",
          condition_ty.written()
        )),
      );
    }
    let body_ty = match self.ty_db.expr(&body_typed).ty() {
      ty if !any_number
        && state_ty
          .as_ref()
          .is_some_and(|state| mixes::newly_mixed(&ty, state)) =>
      {
        Ty::Error
      }
      ty => ty,
    };
    let kept_state_ty = state_ty.clone().unwrap_or(Ty::Void);
    let ty = match state_ty {
      Some(_) if matches!(body_ty, Ty::Error) => Ty::Error,
      Some(state_ty) => {
        let fits = matches!(body_ty, Ty::Never | Ty::Error | Ty::Generic)
          || matches!(state_ty, Ty::Error | Ty::Generic)
          || Self::parts_fit(&state_ty, &body_ty)
            && (self.fits_state(&state_ty, &body_ty)
              || if state_ty.has_open_map() {
                Self::stays(&state_ty, &body_ty)
              } else {
                state_ty.type_eq(&body_ty)
                  || state_ty
                    .join(&body_ty)
                    .is_some_and(|j| j.type_eq(&state_ty))
              });
        if !fits {
          self.diagnostics.push(
            Diagnostic::error(
              "type::mismatch",
              "this `while` loop's body and starting value have different types".to_string(),
              self.hir_db.get_expr(body).span(),
            )
            .with_primary_label(format!(
              "the body gives `{}`, but the state is `{}`",
              body_ty.written(),
              state_ty.written()
            ))
            .with_note(
              "each time the body runs, its value becomes the state, so they must have one type"
                .to_string(),
            ),
          );
          Ty::Error
        } else if breaks.is_empty() {
          state_ty
        } else {
          // What the loop gives when it ends, or any of its `break`s' values. A loop whose
          // condition is always true (`while true`) ends only by a `break`, so it gives only
          // theirs: one that counts with a number and breaks with a string is a `string`.
          let ends_by_break = matches!(condition_ty, Ty::Boolean(Some(true)));
          let gives = if ends_by_break {
            Ty::union(breaks)
          } else {
            let (state, breaks) = self.with_breaks(state_ty.clone(), breaks);
            Ty::union(breaks.into_iter().chain([state]))
          };
          match &start {
            Some(start) if Self::variants_of(start, &gives) => {
              self.enum_like(start, &gives).deconst()
            }
            _ => gives.deconst(),
          }
        }
      }
      None => {
        if breaks.iter().any(|b| !matches!(b, Ty::Void | Ty::Error)) {
          self.diagnostics.push(
            Diagnostic::error(
              "type::break",
              "a `while` loop without a state gives nothing".to_string(),
              while_ast.head_span(),
            )
            .with_primary_label("a `break` in this loop gives a value".to_string())
            .with_help(
              "give the loop a state to break with: `while c |start| |state| body`".to_string(),
            ),
          );
        }
        Ty::Void
      }
    };
    // What it starts from is of the type it grew to (`[0]`, of `i64`s).
    let init = match (init, state) {
      (Some(typed), Some((_, written))) if Self::holds_array(&kept_state_ty) => {
        let span = self.hir_db.get_expr(written).span();
        Some(self.convert_to(typed, &kept_state_ty, span))
      }
      (init, _) => init,
    };
    self.ty_db.alloc(TypedExpr::While {
      condition: condition_typed,
      state: state.map(|(name, _)| name.clone()),
      init,
      state_ty: kept_state_ty,
      body: body_typed,
      ty,
    })
  }

  /// A `while` loop's condition and body checked once, its state (if it has one) of type
  /// `state_ty`, and the types its `break`s give.
  #[allow(clippy::too_many_arguments)]
  fn infer_while_parts(
    &mut self,
    scope: &mut Scope,
    condition: &DatabaseIdx,
    state: Option<&(String, DatabaseIdx)>,
    init: Option<TypedDatabaseIdx>,
    state_ty: Option<Ty>,
    body: &DatabaseIdx,
    ast: &ast::expr::WhileExpression,
    module_map: Option<&ModuleMap<'_>>,
  ) -> (TypedDatabaseIdx, TypedDatabaseIdx, Vec<Ty>) {
    scope.push_frame();
    if let Some((name, _)) = state {
      let value = self.alloc_binding(name, state_ty.clone().unwrap_or(Ty::Generic));
      if let Some(init) = init {
        self.state_held(scope, value, init);
      }
      scope.define(name.clone(), value);
      if let Some(token) = ast.state_token() {
        self.note_name(*body, token.text_range(), value);
      }
    }
    let condition_typed = self.infer_expr(scope, condition, module_map);
    self.loop_scopes.push(LoopScope {
      breaks: Vec::new(),
      so_far: Some(state_ty.unwrap_or(Ty::Void)),
      maps: false,
    });
    let body_typed = self.infer_expr(scope, body, module_map);
    let breaks = self.loop_scopes.pop().unwrap_or_default().breaks;
    scope.pop_frame();
    (condition_typed, body_typed, breaks)
  }

  /// What a fold's accumulator starting as a value of type `ty` may become in its body:
  /// the enum, when `ty` is one variant of it (`Option::None` may become `Option::Some`);
  /// otherwise `ty` itself.
  pub(super) fn fold_start(&self, ty: &Ty) -> Ty {
    if let Ty::Instance(name, args, _) = ty {
      if let Some((enum_name, _)) = name.rsplit_once("::") {
        if self.enum_variants.contains_key(enum_name) {
          return self.enum_ty(enum_name, args);
        }
      }
    }
    ty.clone()
  }

  /// The enum that `ty` is a variant of, if it is.
  pub(super) fn enum_of_variant<'t>(&self, ty: &'t Ty) -> Option<&'t str> {
    let Ty::Instance(name, _, _) = ty else {
      return None;
    };
    let (enum_name, _) = name.rsplit_once("::")?;
    self
      .enum_variants
      .contains_key(enum_name)
      .then_some(enum_name)
  }

  /// Whether `ty` is a variant of an enum or some of them, or has that in a part of it (a
  /// tuple's position, an object's field, a generic struct's type argument, or an array that's
  /// one of those: a whole array is `start_held`'s).
  fn holds_variant(&self, ty: &Ty) -> bool {
    let part = |t: &Ty| match t {
      Ty::Array(a) => self.holds_variant(&a.element()),
      t => self.holds_variant(t),
    };
    match ty {
      Ty::Tuple(es) => es.iter().any(part),
      Ty::Object(Some(fields)) => fields.values().any(part),
      Ty::Union(ms) => ms.iter().any(|t| self.holds_variant(t)),
      Ty::Instance(_, args, _) if self.enum_of_variant(ty).is_none() => args.iter().any(part),
      _ => self.enum_of_variant(ty).is_some(),
    }
  }

  /// What a loop's state of type `state` may be once its body gives `given`: where that's
  /// another variant of an enum `state` is known to be only some variants of (a parameter's,
  /// declared as the enum), or has in a part of it, the enum. Nothing else is added: `None`
  /// if `given` isn't one of what `state` is.
  fn grown(&self, state: &Ty, given: &Ty) -> Option<Ty> {
    match (state, given) {
      (_, Ty::Generic | Ty::Never | Ty::Error) | (Ty::Generic, _) => Some(state.clone()),
      (Ty::Tuple(ss), Ty::Tuple(gs)) if ss.len() == gs.len() => Some(Ty::Tuple(
        ss.iter()
          .zip(gs)
          .map(|(s, g)| self.grown(s, g))
          .collect::<Option<_>>()?,
      )),
      // Of fields that aren't what they were (`{ v: 1 }` or `{ v: "a" }`), so nothing's known of any.
      (Ty::Object(Some(_)), Ty::Object(None)) => None,
      // (A field that isn't what it was is left as it is: `parts_fit` tells.)
      (Ty::Object(Some(ss)), Ty::Object(Some(gs))) => Some(Ty::Object(Some(
        ss.iter()
          .map(|(k, s)| {
            let grown = gs.get(k).and_then(|g| self.grown(s, g));
            (k.clone(), grown.unwrap_or_else(|| s.clone()))
          })
          .collect(),
      ))),
      (Ty::Instance(name, ss, _), Ty::Instance(of, gs, _))
        if name == of && self.enum_of_variant(state).is_none() && self.holds_variant(state) =>
      {
        let args = ss.iter().zip(gs).map(|(s, g)| self.grown(s, g));
        Some(Ty::Instance(*name, args.collect::<Option<_>>()?, None))
      }
      (Ty::Array(s), Ty::Array(g)) if self.holds_variant(&s.element()) => {
        Some(Ty::array_of(self.grown(&s.element(), &g.element())?))
      }
      _ => {
        let (mut members, given) = (state.members(), given.members());
        for g in &given {
          match (self.enum_of_variant(g), g) {
            (Some(enum_name), Ty::Instance(name, args, _)) => {
              members = self.with_variant(members, enum_name, name, args)?;
            }
            _ => {
              members.iter().find(|s| s.type_eq(g))?;
            }
          }
        }
        // (As it was, if nothing was added: a union's members may come in another order.)
        Some(if members == state.members() {
          state.clone()
        } else {
          Ty::union(members)
        })
      }
    }
  }

  /// `members`, of a loop's state, when it's given the variant `name` of `enum_name` with the
  /// type arguments `args`: all the enum's variants, if this wasn't one of them, and with what
  /// `args` say that they didn't. `None` if they're of no such enum, or of other arguments.
  fn with_variant(
    &self,
    members: Vec<Ty>,
    enum_name: &str,
    name: &str,
    args: &[Ty],
  ) -> Option<Vec<Ty>> {
    let own = |m: &Ty| self.enum_of_variant(m) == Some(enum_name);
    let first = members.iter().position(own)?;
    let is_new = !members
      .iter()
      .any(|m| matches!(m, Ty::Instance(n, _, _) if &**n == name));
    // What the variants there know of each argument.
    let mut before: Vec<Ty> = Vec::new();
    for m in members.iter().filter(|m| own(m)) {
      if let Ty::Instance(_, args, _) = m {
        before.resize(before.len().max(args.len()), Ty::Generic);
        for (b, a) in before.iter_mut().zip(args) {
          if matches!(b, Ty::Generic) {
            *b = a.clone();
          }
        }
      }
    }
    let mut known = before.clone();
    known.resize(known.len().max(args.len()), Ty::Generic);
    for (k, a) in known.iter_mut().zip(args) {
      *k = match (&*k, a) {
        (Ty::Generic, a) => a.deconst(),
        (Ty::Number(..), Ty::Number(..)) => k.join(a)?,
        _ => self.grown(k, a)?,
      };
    }
    if !is_new && known == before {
      return Some(members);
    }
    let variants = if is_new {
      self.enum_ty(enum_name, &known).members()
    } else {
      let own = members.iter().filter(|m| own(m));
      own
        .map(|m| match m {
          Ty::Instance(name, _, _) => Ty::Instance(*name, known.clone(), None),
          other => other.clone(),
        })
        .collect()
    };
    let mut all: Vec<Ty> = members[..first].to_vec();
    all.extend(variants);
    all.extend(members[first..].iter().filter(|m| !own(m)).cloned());
    Some(all)
  }

  /// Whether a loop's state of type `state`, which is some of an enum's variants or has them
  /// in it, holds what its body gives, `given`.
  fn fits_state(&self, state: &Ty, given: &Ty) -> bool {
    self.holds_variant(state) && self.grown(state, given).as_ref() == Some(state)
  }

  /// Whether each field of the objects in `given`, which a loop's body gives, is of the type
  /// it has in `state`, what it starts from, with no fields that aren't in both. (Any two
  /// objects are one type to `Ty::type_eq`, which the rest is compared with.)
  fn parts_fit(state: &Ty, given: &Ty) -> bool {
    match (state, given) {
      (Ty::Object(Some(ss)), Ty::Object(Some(gs))) => {
        ss.len() == gs.len()
          && ss
            .iter()
            .all(|(k, s)| gs.get(k).is_some_and(|g| Self::field_fits(s, g)))
      }
      // (One whose fields aren't known, as its branches give other types for one.)
      (Ty::Object(Some(_)), Ty::Object(None)) => false,
      (Ty::Tuple(ss), Ty::Tuple(gs)) => ss.iter().zip(gs).all(|(s, g)| Self::parts_fit(s, g)),
      (Ty::Array(s), Ty::Array(g)) => Self::parts_fit(&s.element(), &g.element()),
      _ => true,
    }
  }

  /// Whether a loop's state of type `state` can be what its body gives, `given`: the same
  /// type, or one of those it may be.
  fn state_takes(state: &Ty, given: &Ty) -> bool {
    match state {
      Ty::Union(_) | Ty::Tuple(_) | Ty::Object(_) => Self::field_fits(state, given),
      _ => state.type_eq(given) && Self::parts_fit(state, given),
    }
  }

  /// Whether each object in `known` whose fields are known has known ones in `joined`, too.
  fn keeps_fields(known: &Ty, joined: &Ty) -> bool {
    match (known, joined) {
      (Ty::Object(Some(ks)), Ty::Object(Some(js))) => ks
        .iter()
        .all(|(name, k)| js.get(name).is_some_and(|j| Self::keeps_fields(k, j))),
      (Ty::Object(Some(_)), Ty::Object(None)) => false,
      (Ty::Tuple(ks), Ty::Tuple(js)) => ks.iter().zip(js).all(|(k, j)| Self::keeps_fields(k, j)),
      _ => true,
    }
  }

  /// [`TyCheck::parts_fit`], for a field that's a `state` and is given a `given`: one of what
  /// it is, or something not known yet.
  fn field_fits(state: &Ty, given: &Ty) -> bool {
    let unknown = |t: &Ty| matches!(t, Ty::Generic | Ty::Never | Ty::Error);
    if unknown(state) || unknown(given) {
      return true;
    }
    match (state, given) {
      (Ty::Object(_), Ty::Object(_)) => Self::parts_fit(state, given),
      (Ty::Tuple(ss), Ty::Tuple(gs)) => {
        ss.len() == gs.len() && ss.iter().zip(gs).all(|(s, g)| Self::field_fits(s, g))
      }
      (Ty::Array(s), Ty::Array(g)) => Self::field_fits(&s.element(), &g.element()),
      (Ty::Map(k, v), Ty::Map(l, w)) => Self::field_fits(k, l) && Self::field_fits(v, w),
      (Ty::Function { .. }, Ty::Function { .. }) => state.join(given).is_some(),
      // (What a trait's stands for is known where the function is called.)
      (Ty::Trait(_), _) => true,
      _ => {
        let among = state.members();
        given.members().iter().all(|g| {
          among.iter().any(|s| match (s, g) {
            (Ty::Union(_), _) | (_, Ty::Union(_)) => s.type_eq(g),
            _ if among.len() == 1 && given.members().len() == 1 => s.type_eq(g),
            _ => Self::field_fits(s, g),
          })
        })
      }
    }
  }

  /// What a loop gives that ends with a `state` or with what one of its `breaks` gives, when
  /// that's a tuple with variants of an enum in it: one tuple, of either's variants, and the
  /// `breaks` that aren't one.
  fn with_breaks(&self, mut state: Ty, breaks: Vec<Ty>) -> (Ty, Vec<Ty>) {
    if !matches!(state, Ty::Tuple(_)) || !self.holds_variant(&state) {
      return (state, breaks);
    }
    let mut others = Vec::new();
    for given in breaks {
      let wider = self.grown(&state, &given);
      match wider.filter(|w| w.join(&given).as_ref() == Some(w)) {
        Some(wider) => state = wider,
        None => others.push(given),
      }
    }
    (state, others)
  }

  /// What a fold gives, whose accumulator is a `state` and body gives a `given` that fits it:
  /// `given`, with all that `state` may be where that's one of several types.
  fn state_given(&self, state: &Ty, given: &Ty) -> Ty {
    match (state, given) {
      (Ty::Tuple(ss), Ty::Tuple(gs)) if ss.len() == gs.len() => Ty::Tuple(
        ss.iter()
          .zip(gs)
          .map(|(s, g)| self.state_given(s, g))
          .collect(),
      ),
      (Ty::Object(Some(ss)), Ty::Object(Some(gs))) => Ty::Object(Some(
        gs.iter()
          .map(|(k, g)| {
            let ty = ss
              .get(k)
              .map_or_else(|| g.deconst(), |s| self.state_given(s, g));
            (k.clone(), ty)
          })
          .collect(),
      )),
      (Ty::Array(s), Ty::Array(_))
        if matches!(s.element(), Ty::Union(_)) || self.holds_variant(&s.element()) =>
      {
        state.clone()
      }
      (Ty::Union(_) | Ty::Object(None), _) => state.clone(),
      _ if self.holds_variant(state) => state.clone(),
      _ => given.deconst(),
    }
  }

  /// Whether what's in the arrays of `known` may all be in those of `given`, each of as many types
  /// or more, and the rest of them is of one type.
  fn has_all_of(given: &Ty, known: &Ty) -> bool {
    match (given, known) {
      (Ty::Array(given), Ty::Array(known)) => {
        let (given, known) = (given.element(), known.element());
        let given = given.members();
        let in_given = |k: &Ty| given.iter().any(|g| Self::has_all_of(g, k));
        known.members().iter().all(in_given)
      }
      (Ty::Tuple(given), Ty::Tuple(known)) => {
        let mut parts = given.iter().zip(known);
        given.len() == known.len() && parts.all(|(g, k)| Self::has_all_of(g, k))
      }
      (Ty::Object(Some(given)), Ty::Object(Some(known))) => {
        let has =
          |(name, k): (&String, &Ty)| given.get(name).is_some_and(|g| Self::has_all_of(g, k));
        given.len() == known.len() && known.iter().all(has)
      }
      _ => known.type_eq(given),
    }
  }

  /// Whether `ty` is an array, or a tuple or an object with one in it.
  fn holds_array(ty: &Ty) -> bool {
    match ty {
      Ty::Array(_) => true,
      Ty::Tuple(of) => of.iter().any(Self::holds_array),
      Ty::Object(Some(fields)) => fields.values().any(Self::holds_array),
      _ => false,
    }
  }

  /// What each of `tys`, an array's elements, is [`Self::without_values`].
  fn one_without_values(tys: &[Ty]) -> Ty {
    let mut each: Vec<Ty> = Vec::new();
    for ty in tys.iter().map(Self::without_values) {
      if !each.contains(&ty) {
        each.push(ty);
      }
    }
    // (Whole literals and decimals are all decimals.)
    if each.iter().all(Ty::is_untyped_number) {
      each.sort_by_key(|t| t.num_ty() != Some(crate::typed_hir::NumTy::Float));
      each.truncate(1);
    }
    match each.len() {
      1 => each.remove(0),
      _ => Ty::union(each),
    }
  }

  /// `ty` with no value known, and each number written with no type still without one.
  fn without_values(ty: &Ty) -> Ty {
    match ty {
      Ty::Number(t, _) => Ty::Number(*t, None),
      Ty::Tuple(of) => Ty::Tuple(of.iter().map(Self::without_values).collect()),
      Ty::Object(Some(fields)) => Ty::Object(Some(
        fields
          .iter()
          .map(|(name, ty)| (name.clone(), Self::without_values(ty)))
          .collect(),
      )),
      Ty::Array(ArrayTy::Elements(of)) if !of.is_empty() => {
        Ty::array_of(Self::one_without_values(of))
      }
      ty => ty.deconst(),
    }
  }

  /// What a loop's array, which starts as `start` and is `known` to be of this type so far, is
  /// when the body gives it as `gives`: of what's in both. If it starts from
  /// literals (`[0]`), they're what the others are, which a check with them as they are says.
  fn with_added(
    start: &Ty,
    literals: bool,
    any_number: bool,
    known: &Ty,
    gives: &Ty,
  ) -> Option<Ty> {
    let settled = start.deconst();
    let flexible = literals || holds_flexible(start);
    // (Numbers that don't mix: said of what the body puts together. But the literals it starts
    // from are what's put with them.)
    let unmixed = |ty: Ty| match mixes::mixed(&[&ty]) {
      None => Some(ty),
      _ if any_number => Some(ty),
      Some(_) if flexible => mixes::but_for(&ty, &settled),
      Some(_) => None,
    };
    let open = holds_flexible(start).then(|| Self::without_values(start));
    if open.as_ref() == Some(known) {
      let met = gives.deconst();
      return match Ty::assignable_from(start, &met) {
        true => unmixed(met),
        false => unmixed(settled.join(gives)?),
      };
    }
    // (What it gives has all that's known.)
    let both = match mixes::mixed(&[gives]) {
      Some(_) => gives.clone(),
      None => known.join(gives).unwrap_or_else(|| gives.clone()),
    };
    match open.filter(|open| *open != settled) {
      Some(open) if both != *known && *known == settled => Some(open),
      _ => unmixed(both),
    }
  }

  /// Whether `e` reads an element of the loop's state `acc` whose type isn't known.
  fn reads_unknown_element(&self, e: &TypedDatabaseIdx, acc: &str) -> bool {
    let expr = self.ty_db.expr(e);
    let is_acc = |e: &TypedDatabaseIdx| matches!(self.ty_db.expr(e), TypedExpr::VariableRef { var, .. } | TypedExpr::FunctionParameter { name: var, .. } if var == acc);
    matches!(&expr, TypedExpr::Index { array, ty: Ty::Generic, .. } if is_acc(array))
      || expr
        .children()
        .iter()
        .any(|c| self.reads_unknown_element(c, acc))
  }

  /// Whether `ty` is an array of nobody knows what.
  fn unknown_elements(ty: &Ty) -> bool {
    matches!(ty, Ty::Array(a) if matches!(a.element(), Ty::Generic))
  }

  /// `ty` with `element` as the elements of each array that's a part of it (a tuple's position, an
  /// object's field) and holds what isn't known, in `given` either.
  fn unknown_as(ty: &Ty, given: &Ty, element: &Ty) -> Ty {
    let part = |t: &Ty, g: &Ty| match (t, g) {
      (Ty::Array(a), Ty::Array(b))
        if matches!(a.element(), Ty::Generic | Ty::Never)
          && matches!(b.element(), Ty::Generic | Ty::Never) =>
      {
        Ty::array_of(element.clone())
      }
      _ => Self::unknown_as(t, g, element),
    };
    match (ty, given) {
      (Ty::Tuple(ts), Ty::Tuple(gs)) if ts.len() == gs.len() => {
        Ty::Tuple(ts.iter().zip(gs).map(|(t, g)| part(t, g)).collect())
      }
      (Ty::Object(Some(ts)), Ty::Object(Some(gs))) => Ty::Object(Some(
        ts.iter()
          .map(|(k, t)| {
            (
              k.clone(),
              gs.get(k).map_or_else(|| t.clone(), |g| part(t, g)),
            )
          })
          .collect(),
      )),
      _ => ty.clone(),
    }
  }

  /// Whether an array that's a part of `ty` is one that holds nothing (see `unknown_as`).
  fn holds_nothing(ty: &Ty) -> bool {
    let part = |t: &Ty| {
      matches!(t, Ty::Array(a) if matches!(a.element(), Ty::Never)) || Self::holds_nothing(t)
    };
    match ty {
      Ty::Tuple(ts) => ts.iter().any(part),
      Ty::Object(Some(fields)) => fields.values().any(part),
      _ => false,
    }
  }

  /// Whether `ty` holds a `[]` in a part of it (a tuple's position, an object's field): an
  /// array whose elements a fold's body tells. (A whole `[]` is learned where the loop's
  /// type is settled.)
  fn holds_empty_array(ty: &Ty) -> bool {
    fn part(t: &Ty) -> bool {
      t.is_empty_array() || TyCheck::holds_empty_array(t)
    }
    match ty {
      Ty::Tuple(es) => es.iter().any(part),
      Ty::Object(Some(fields)) => fields.values().any(part),
      _ => false,
    }
  }

  /// `ty` (`start` without its values) with each `[]` that's a part of `start` left as one.
  fn keeping_empty(ty: &Ty, start: &Ty) -> Ty {
    match (ty, start) {
      (_, s) if s.is_empty_array() => s.clone(),
      (Ty::Tuple(es), Ty::Tuple(ss)) if es.len() == ss.len() => Ty::Tuple(
        es.iter()
          .zip(ss)
          .map(|(e, s)| Self::keeping_empty(e, s))
          .collect(),
      ),
      (Ty::Object(Some(fields)), Ty::Object(Some(ss))) => Ty::Object(Some(
        fields
          .iter()
          .map(|(k, t)| {
            (
              k.clone(),
              ss.get(k)
                .map_or_else(|| t.clone(), |s| Self::keeping_empty(t, s)),
            )
          })
          .collect(),
      )),
      _ => ty.clone(),
    }
  }

  /// `ty`, a loop's state that started as `start`, with each part that was a `[]` and is
  /// still of nobody knows what as one that holds nothing. `None` when it has no such part.
  fn holding_nothing(ty: &Ty, start: &Ty) -> Option<Ty> {
    let changed = std::cell::Cell::new(false);
    let nothing = Self::with_empty_parts(ty, start, &|t| {
      if !Self::unknown_elements(t) {
        return t.clone();
      }
      changed.set(true);
      Ty::array_of(Ty::Never)
    });
    changed.get().then_some(nothing)
  }

  /// Whether a part of `ty` that was a `[]` in `start` is one that holds nothing.
  fn still_nothing(ty: &Ty, start: &Ty) -> bool {
    let found = std::cell::Cell::new(false);
    Self::with_empty_parts(ty, start, &|t| {
      if matches!(t, Ty::Array(a) if matches!(a.element(), Ty::Never)) {
        found.set(true);
      }
      t.clone()
    });
    found.get()
  }

  /// `ty` with each part (a tuple's position, an object's field) that's a `[]` in `start` as
  /// `change` makes it.
  fn with_empty_parts(ty: &Ty, start: &Ty, change: &dyn Fn(&Ty) -> Ty) -> Ty {
    let part = |t: &Ty, s: &Ty| match s.is_empty_array() {
      true => change(t),
      false => Self::with_empty_parts(t, s, change),
    };
    match (ty, start) {
      (Ty::Tuple(es), Ty::Tuple(ss)) if es.len() == ss.len() => {
        Ty::Tuple(es.iter().zip(ss).map(|(e, s)| part(e, s)).collect())
      }
      (Ty::Object(Some(fields)), Ty::Object(Some(ss))) => Ty::Object(Some(
        fields
          .iter()
          .map(|(k, t)| {
            (
              k.clone(),
              ss.get(k).map_or_else(|| t.clone(), |s| part(t, s)),
            )
          })
          .collect(),
      )),
      _ => ty.clone(),
    }
  }

  /// The accumulator's type `acc` with what a step gave (`given`) filled in where `acc`
  /// doesn't know it: the elements of an array that started as `[]`.
  fn learned(acc: &Ty, given: &Ty) -> Ty {
    match (acc, given) {
      // (Made from another part that's still `[]`, where reading an element is an error: the
      // next check knows what's in that one.)
      (Ty::Array(_), Ty::Array(g)) if g.element().has_error() => acc.clone(),
      (Ty::Array(a), Ty::Array(g)) if matches!(a.element(), Ty::Generic | Ty::Never) => {
        Ty::array_of(g.element().deconst())
      }
      // (Elements that were known in part, made from another part that wasn't known yet.)
      (Ty::Array(a), Ty::Array(g)) if a.element().has_unknown() => {
        Ty::array_of(a.element().told(&g.element().deconst()))
      }
      (Ty::Tuple(es), Ty::Tuple(gs)) if es.len() == gs.len() => Ty::Tuple(
        es.iter()
          .zip(gs)
          .map(|(e, g)| Self::learned(e, g))
          .collect(),
      ),
      (Ty::Object(Some(fields)), Ty::Object(Some(gs))) => Ty::Object(Some(
        fields
          .iter()
          .map(|(k, t)| {
            (
              k.clone(),
              gs.get(k).map_or_else(|| t.clone(), |g| Self::learned(t, g)),
            )
          })
          .collect(),
      )),
      _ => acc.clone(),
    }
  }

  /// Whether a loop's state of type `state` is one still, given what its body gives: it's a
  /// map, or has one in it, and what's known of a `[:]` (that it has no keys) must be so each
  /// time round.
  fn stays(state: &Ty, given: &Ty) -> bool {
    state.join(given).is_some_and(|joined| joined == *state)
  }

  /// Whether every member of `ty` is one of the variants making up `enum_ty`.
  pub(super) fn variants_of(enum_ty: &Ty, ty: &Ty) -> bool {
    let variants = enum_ty.members();
    ty.members().iter().all(|m| {
      matches!(m, Ty::Instance(name, _, _)
        if variants.iter().any(|v| matches!(v, Ty::Instance(v, _, _) if v == name)))
    })
  }

  /// `enum_ty`'s variants with the type arguments `ty` (some of its variants) gives them:
  /// each what its members know of it, joined (`Result::Ok` of a `Cat` and of a `Dog`
  /// make the first `Cat | Dog`; `Result::Err` knows the second), with `enum_ty`'s own.
  pub(super) fn enum_like(&self, enum_ty: &Ty, ty: &Ty) -> Ty {
    let mut known: Vec<Ty> = Vec::new();
    for member in ty.members().into_iter().chain(enum_ty.members()) {
      let Ty::Instance(_, args, _) = member else {
        continue;
      };
      if known.len() < args.len() {
        known.resize(args.len(), Ty::Generic);
      }
      for (k, a) in known.iter_mut().zip(args) {
        if matches!(k, Ty::Generic) {
          *k = a;
        } else if let (Ty::Number(..), Ty::Number(..), Some(joined)) = (&*k, &a, k.join(&a)) {
          // Numbers whose types meet (an `i32` and any number): what they make.
          *k = joined;
        } else if !matches!(a, Ty::Generic) && !k.type_eq(&a) {
          *k = Ty::union([k.clone(), a]);
        }
      }
    }
    Ty::union(
      enum_ty
        .members()
        .into_iter()
        .map(|m| match m {
          Ty::Instance(name, _, _) => Ty::Instance(name, known.clone(), None),
          other => other,
        })
        .collect::<Vec<_>>(),
    )
  }

  /// A hidden name of its own for a `let` in a block that shadows `name`.
  fn hidden_name(&mut self, name: &str) -> String {
    self.local_shadows += 1;
    format!("{}__ds_local{}", name, self.local_shadows)
  }

  pub(super) fn infer_block(
    &mut self,
    scope: &mut Scope,
    stmts: &[Stmt],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let functions = self.function_definitions(stmts);
    let functions: Vec<_> = functions
      .into_iter()
      .map(|(name, def)| {
        // One that will go by a hidden name (below) does already to the functions before
        // it, which would otherwise refer to what it shadows.
        let hidden = scope
          .is_present_in_body(&name)
          .then(|| self.hidden_name(&name));
        (name, def, hidden)
      })
      .collect();
    scope.push_frame();
    scope.declare_pending(functions);
    self.declare_structs(scope, stmts, module_map);
    let count = stmts.len();
    // The first statement that surely ends the function, for the call its body is checked for, with
    // how many mistakes had been found.
    let mut left = None;
    let mut stmts = stmts
      .iter()
      .enumerate()
      .map(|(i, stmt)| {
        // A `let` or function that shadows a name already in scope (an earlier one in this
        // block, or a parameter or definition around it) goes by a hidden name of its own,
        // which references after it use: the earlier binding keeps its name, for a `let`'s
        // value, for what runs before and for functions defined before (code generators
        // bind each name once in a scope, all through it, and its value can then use the
        // earlier one, as in `let a = a + 1`).
        let (shadows, reserved, before) = match stmt {
          Stmt::VariableDef { name, .. } | Stmt::FunctionDef { name, .. } => {
            let reserved = scope.reserved_name(name);
            let shadows = match scope.is_pending_here(name) {
              true => reserved.is_some(),
              false => scope.is_present_in_body(name),
            };
            (shadows, reserved, scope.frame_def(name))
          }
          _ => (false, None, None),
        };
        // A function calls itself by its name, which it needs to have by then.
        let (mut typed, reserved) = match stmt {
          Stmt::FunctionDef {
            name,
            value,
            pub_vis,
          } => {
            let hidden = match reserved {
              None if shadows => Some(self.hidden_name(name).into()),
              reserved => reserved,
            };
            let def =
              self.infer_function_def(scope, name, value, *pub_vis, hidden.clone(), module_map);
            (def, hidden)
          }
          _ => {
            let typed = self.infer_stmt(scope, Either::Left(stmt), module_map);
            (typed, reserved)
          }
        };
        if let (TypedStmt::VariableDef { name, .. } | TypedStmt::FunctionDef { name, .. }, true) =
          (&mut typed, shadows)
        {
          let binding = match reserved {
            Some(binding) => binding.to_string(),
            None => self.hidden_name(name),
          };
          scope.rename(name.clone(), binding.clone(), before);
          *name = binding;
        }
        // A statement before the block's last one gives a value nothing uses.
        if let (Stmt::Expr(e), true) = (stmt, i + 1 < count) {
          self.warn_unused_result(e, &typed);
        }
        if left.is_none() && !self.inlining.is_empty() && self.surely_leaves(typed.value()) {
          left = Some((
            i,
            self.diagnostics.bundle.items.len(),
            self.diagnostics.errors_found,
          ));
        }
        typed
      })
      .collect::<Vec<_>>();
    // What's after it doesn't run, and may well be wrong for what the call gives (`if xs.length() < 2 {
    // short()? }`, and then `xs[1]`): then it's left out.
    let left = left.filter(|(.., errors)| self.diagnostics.errors_found > *errors);
    if let Some((i, found, errors)) = left {
      self.diagnostics.bundle.items.truncate(found);
      self.diagnostics.errors_found = errors;
      stmts.truncate(i + 1);
    }
    let ty = if left.is_some() {
      Ty::Never
    } else if let Some(last) = stmts.last() {
      self.ty_db.expr(last.value()).ty()
    } else {
      Ty::Generic
    };
    // Its frame is the last: what was checked ahead for its functions is forgotten.
    self.forget_ahead(scope.depth() - 1);
    scope.pop_frame();
    self.ty_db.alloc(TypedExpr::Block { stmts, ty })
  }

  /// Whether `idx` is a `?` on what's known to be an `Err` or a `None`, or ends the program.
  fn surely_leaves(&self, idx: &TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(idx) {
      TypedExpr::FunctionCall { ty: Ty::Never, .. } => true,
      TypedExpr::Try { expr, fails, .. } => match self.ty_db.expr(expr).ty() {
        Ty::Instance(name, ..) => *name == **fails,
        _ => false,
      },
      TypedExpr::Block { stmts, .. } => stmts
        .last()
        .is_some_and(|last| self.surely_leaves(last.value())),
      _ => false,
    }
  }
}
