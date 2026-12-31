//! Type tests (`x is number`) and narrowing: inside `if x is T { ... } else { ... }`, `x`
//! has the part of its type that fits `T` in the first branch and the rest in the second.

use hir::ty::TypeExpr;

use super::coverage::{PartTest, PatNode};
use super::*;
use crate::typed_hir::{TypeTest, TypedCaseStep, TypedMatchCase};

impl TyCheck {
  /// `subject is ty`.
  pub(super) fn infer_is(
    &mut self,
    scope: &mut Scope,
    subject: &DatabaseIdx,
    ty: &TypeExpr,
    ast: &ast::expr::IsExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let subject = self.infer_expr(scope, subject, module_map);
    let resolved = self.resolve_type(ty, module_map);
    if matches!(resolved, Ty::Error) {
      // An unknown type name, already reported.
      return self.ty_db.alloc(TypedExpr::Error);
    }
    // One test per member: `x is FileError` is any of its variants.
    let tests: Option<Vec<TypeTest>> = resolved
      .members()
      .iter()
      .map(|m| self.type_test(m))
      .collect();
    let Some(tests) = tests else {
      self.diagnostics.push(
        diagnostics::Diagnostic::error(
          "type::type_test",
          format!("`{}` can't be tested with `is`", resolved.written()),
          ast.span(),
        )
        .with_primary_label("not something a value can be checked for at runtime".to_string())
        .with_help(
          "test for `number`, `string`, `boolean`, `array`, `object`, a struct or a trait"
            .to_string(),
        ),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    };
    let subject_ty = self.ty_db.expr(&subject).ty();
    let answers: Vec<Option<bool>> = subject_ty
      .members()
      .iter()
      .map(|m| {
        let each: Vec<Option<bool>> = tests.iter().map(|t| self.test_member(m, t)).collect();
        if each.contains(&Some(true)) {
          Some(true)
        } else if each.iter().all(|a| *a == Some(false)) {
          Some(false)
        } else {
          None
        }
      })
      .collect();
    let ty = if answers.iter().all(|a| *a == Some(true)) {
      Ty::Boolean(Some(true))
    } else if answers.iter().all(|a| *a == Some(false)) {
      Ty::Boolean(Some(false))
    } else {
      Ty::Boolean(None)
    };
    for test in &tests {
      if let TypeTest::Struct(name) = test {
        self.tested_structs.insert(name.to_string());
      }
    }
    if matches!(ty, Ty::Boolean(None))
      && !self.number_tests_decidable(&subject_ty, &tests, ast.span())
    {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    self.ty_db.alloc(TypedExpr::Is { subject, tests, ty })
  }

  /// `match subject { cases }`: like a chain of `if subject is T`, each case seeing the
  /// subject narrowed to what's left that it matches.
  pub(super) fn infer_match(
    &mut self,
    scope: &mut Scope,
    subject: &DatabaseIdx,
    cases: &[hir::expr::MatchCase],
    span: TextRange,
    guard: Option<&hir::expr::Guard>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let match_span = span;
    if let Some(guard) = guard {
      self.check_guard(guard);
    }
    let subject_var = match self.hir_db.get_expr(subject) {
      Expr::VariableRef { var, .. } => Some(var.clone()),
      _ => None,
    };
    let subject = self.infer_value(scope, subject, module_map);
    // What the value can still be, given the cases before.
    let mut remaining = self.ty_db.expr(&subject).ty();
    // The same, with what's left of their fields (`coverage`).
    let mut space = Self::space_of(&remaining);
    let mut covered = false;
    // Whether a case before matched every empty array (`[]`), or every other one
    // (`[first, ...rest]`): then a case matching the others matches every array left.
    let mut empty_covered = false;
    let mut nonempty_covered = false;
    // The case that left nothing for later cases, for pointing at it.
    let mut covered_by = None;
    let mut typed_cases = Vec::new();
    // Whether each case's body calls the function it's in, with no guess yet for what that gives.
    let mut calls_unguessed = Vec::new();
    for case in cases {
      let span = case.span;
      // A guard already reported (misplaced, annotated) isn't warned about as well.
      if covered && guard.is_some_and(|g| g.problem.is_some() || g.annotation.is_some()) {
        continue;
      }
      if covered {
        // A `let ... else`'s only other case is its `else`.
        let (title, by_label) = match guard {
          Some(_) => ("this `else` never runs", "this pattern matches every value"),
          None => (
            "unreachable `match` case",
            "this case matches every value left",
          ),
        };
        let mut d =
          diagnostics::Diagnostic::warning("type::unreachable_case", title.to_string(), span)
            .with_primary_label("never reached".to_string());
        if let Some(by) = covered_by {
          d = d.with_label(by, by_label.to_string());
        }
        self.diagnostics.push(d);
        continue;
      }
      // A literal case: equal to one of its values.
      let mut literals = Vec::new();
      // What the case matches, for working out what's left after it.
      let mut pattern = PatNode::default();
      let (tests, passes, fails) = if !case.literals.is_empty() {
        let Some(values) = self.literal_values(
          scope,
          &case.literals,
          "a `match` case must be a type or a literal value",
          module_map,
        ) else {
          continue;
        };
        let tys: Vec<Ty> = values.iter().map(|(_, ty, _)| ty.clone()).collect();
        let (passes, fails) = Self::split_by_literals(&remaining, &tys);
        let Some(passes) = passes else {
          self.push_never_matches(span, &remaining);
          continue;
        };
        literals = self.matching_literals(values, &remaining);
        pattern.require(&[], PartTest::Literals(tys));
        (Vec::new(), passes, fails)
      } else {
        let tests = match &case.ty {
          None => Vec::new(),
          Some(written) => match self.case_tests(written, span, module_map) {
            Some(tests) => tests,
            None => continue,
          },
        };
        if !tests.is_empty() {
          pattern.require(&[], PartTest::Types(tests.clone()));
        }
        let length_free = case.min_len.unwrap_or(0) == 0 && !case.exact_len;
        let (passes, fails) = if tests.is_empty() && length_free {
          (remaining.clone(), None)
        } else {
          // An array pattern also needs that many elements: an array of known length
          // decides it here; any other array may or may not, so it stays for later cases.
          let (passes, fails) = match case.min_len {
            Some(n) if n > 0 || case.exact_len => {
              self.split_by_length(&remaining, &tests, n, case.exact_len)
            }
            _ if tests.is_empty() => (Some(remaining.clone()), None),
            _ => {
              let (passes, fails) = self.narrow_any(&remaining, &tests);
              if passes.is_some() && fails.is_some() {
                self.number_tests_decidable(&remaining, &tests, span);
              }
              (passes, fails)
            }
          };
          let Some(passes) = passes else {
            self.push_never_matches(span, &remaining);
            continue;
          };
          (passes, fails)
        };
        (tests, passes, fails)
      };
      let mut bindings = Vec::new();
      if let Some(var) = &subject_var {
        bindings.push((var.clone(), passes.clone()));
      }
      if let Some(name) = &case.binding {
        bindings.push((name.clone(), passes.clone()));
      }
      // The case's scope: the narrowed bindings, then a pattern's names, then the body.
      scope.push_frame();
      for (var, ty) in &bindings {
        let binding = self.alloc_binding(var, ty.clone());
        scope.define(var.clone(), binding);
        if case.binding.as_ref() == Some(var) {
          if let Some(span) = self.hir_db.name_span(&case.body) {
            self.note_name(case.body, span, binding);
          }
        }
      }
      // A pattern's names and tests, in order. A test that may fail makes the case cover
      // nothing, as a guard does.
      let mut steps = Vec::new();
      let mut checks_hold = true;
      // A part that can't have its type: the case never matches, so what follows it isn't
      // checked (its names would be read from a value without them).
      let mut never = false;
      // Where each of the pattern's hidden names is in the value (its field names), when
      // only fields lead there; and whether every test has such a place, so the pattern
      // says exactly what the case matches.
      let mut paths: data_structures::FxHashMap<String, Vec<String>> = Default::default();
      if let Some(root) = &case.binding {
        paths.insert(root.clone(), Vec::new());
      }
      let mut representable = true;
      let mut part_warned = false;
      for step in &case.steps {
        match step {
          hir::expr::CaseStep::Let(stmt) => {
            if let hir::Stmt::VariableDef { name, value, .. } = stmt {
              if let Some(path) = self.pattern_path(&paths, value) {
                paths.insert(name.clone(), path);
              }
            }
            steps.push(TypedCaseStep::Let(self.infer_stmt(
              scope,
              Either::Left(stmt),
              module_map,
            )));
          }
          hir::expr::CaseStep::Equals {
            read: read_hir,
            values,
          } => {
            let read = self.infer_expr(scope, read_hir, module_map);
            let read_ty = self.ty_db.expr(&read).ty();
            let Some(values) = self.literal_values(
              scope,
              values,
              "a pattern's value must be a literal",
              module_map,
            ) else {
              representable = false;
              continue;
            };
            let tys: Vec<Ty> = values.iter().map(|(_, ty, _)| ty.clone()).collect();
            let tys_len = tys.len();
            let known_ty = !matches!(read_ty, Ty::Generic | Ty::Error);
            let known = match Self::split_by_literals(&read_ty, &tys) {
              _ if !known_ty => None,
              (None, _) => Some(false),
              (Some(_), None) => Some(true),
              _ => None,
            };
            match self.pattern_path(&paths, read_hir) {
              Some(path) => pattern.require(&path, PartTest::Literals(tys)),
              None => representable = false,
            }
            let literals: Vec<TypedDatabaseIdx> = if known == Some(false) {
              let at = |s: TextRange, (_, _, v): &(_, _, TextRange)| s.cover(*v);
              let part = values.iter().fold(values[0].2, at);
              self.push_part_never_matches(span, part, &read_ty);
              part_warned = true;
              values.iter().map(|(lit, ..)| *lit).collect()
            } else {
              self.matching_literals(values, &read_ty)
            };
            checks_hold &= known == Some(true);
            // `part == a || part == b`: the part is read again for each.
            let mut check = None;
            for lit in literals {
              // `0.1`, where the part's an `f32`, is the `f32` nearest it.
              let lit = self.convert_to(lit, &read_ty, span);
              let lhs = match check {
                None => read,
                Some(_) => self.infer_expr(scope, read_hir, module_map),
              };
              let equal = self.ty_db.alloc(TypedExpr::Binary {
                op: (&hir::BinaryOp::Eq).into(),
                lhs,
                rhs: lit,
                ty: Ty::Boolean(known.filter(|k| !k || tys_len == 1)),
              });
              check = Some(match check {
                None => equal,
                Some(before) => self.ty_db.alloc(TypedExpr::Binary {
                  op: (&hir::BinaryOp::Or).into(),
                  lhs: before,
                  rhs: equal,
                  ty: Ty::Boolean(known),
                }),
              });
            }
            steps.extend(check.map(TypedCaseStep::Check));
          }
          // A part of a type (`error: FileError::NotFound { path }`): tested, then seen
          // as that type by the steps after.
          hir::expr::CaseStep::Is {
            var,
            ty: written,
            span: part_span,
            ..
          } => {
            let Some(tests) = self.case_tests(written, *part_span, module_map) else {
              checks_hold = false;
              representable = false;
              continue;
            };
            let Some(part) = scope.def(var) else {
              representable = false;
              continue;
            };
            match paths.get(var) {
              Some(path) => pattern.require(path, PartTest::Types(tests.clone())),
              None => representable = false,
            }
            let part_ty = self.ty_db.expr(&part).ty();
            let (passes, fails) = self.narrow_any(&part_ty, &tests);
            let known = match (&passes, &fails) {
              (None, _) => Some(false),
              (Some(_), None) => Some(true),
              _ => None,
            };
            if known == Some(false) {
              self.push_part_never_matches(span, *part_span, &part_ty);
              never = true;
              break;
            }
            checks_hold &= known == Some(true);
            let subject = self.ty_db.alloc(TypedExpr::VariableRef {
              var: var.clone(),
              ty: part_ty.clone(),
            });
            let check = self.ty_db.alloc(TypedExpr::Is {
              subject,
              tests: tests.clone(),
              ty: Ty::Boolean(known),
            });
            let narrowed = self.alloc_binding(var, passes.unwrap_or(part_ty));
            scope.define(var.clone(), narrowed);
            steps.push(TypedCaseStep::Is {
              var: var.clone(),
              tests,
              check,
            });
          }
        }
      }
      if never {
        scope.pop_frame();
        continue;
      }
      // `where condition`: checked with the case's names; a case whose guard may be false
      // covers nothing (the value goes on to the next case).
      let guard = case.guard.map(|g| {
        let typed = self.infer_expr(scope, &g, module_map);
        let guard_ty = self.ty_db.expr(&typed).ty();
        if !matches!(guard_ty, Ty::Boolean(_) | Ty::Generic | Ty::Error) {
          self.diagnostics.push_labeled(
            "type::mismatch",
            "a `match` guard must be a boolean".to_string(),
            self.hir_db.get_expr(&g).span(),
            format!("expected `boolean`, found `{}`", guard_ty.written()),
          );
        }
        (typed, matches!(guard_ty, Ty::Boolean(Some(true))))
      });
      // What's left for the cases after: unless a guard may be false, what the pattern
      // doesn't match, when it says exactly what that is; otherwise, by type alone.
      let guard_holds = matches!(guard, Some((_, true)) | None);
      // Whether the case matches every array the cases before didn't: one needing no
      // elements, or one of `[]` and `[first, ...rest]` after the other.
      let min_len = case.min_len.unwrap_or(0);
      let rest_of_arrays = match (min_len, case.exact_len) {
        (0, false) => true,
        (1, false) => empty_covered,
        (0, true) => nonempty_covered,
        _ => false,
      };
      // Only a case that any array passes says so: `number` or a literal matches none.
      let takes_arrays = case.literals.is_empty()
        && (tests.is_empty()
          || tests
            .iter()
            .any(|t| self.test_member(&Ty::any_array(), t) == Some(true)));
      if takes_arrays && guard_holds && checks_hold {
        empty_covered |= min_len == 0;
        nonempty_covered |= min_len <= 1 && !case.exact_len;
      }
      if guard_holds && representable && rest_of_arrays {
        // (A case without parts here was already found never to match, above.)
        if pattern.has_parts()
          && !part_warned
          && self.intersect(&space, &pattern, module_map).is_empty()
        {
          self.diagnostics.push(
            diagnostics::Diagnostic::warning(
              "type::unreachable_case",
              "unreachable `match` case".to_string(),
              span,
            )
            .with_primary_label("the cases before match every value this one does".to_string()),
          );
        }
        space = self.subtract(&space, &pattern, module_map);
      } else if guard_holds && checks_hold {
        space = Self::space_within(&space, fails.as_ref());
      }
      let calls = self.unguessed_calls;
      // The first case that can match, matching all that the value may be, is the one that runs.
      let runs = typed_cases.is_empty() && Self::space_ty(&space).is_none();
      self.undecided += usize::from(!runs);
      let body = self.infer_expr(scope, &case.body, module_map);
      self.undecided -= usize::from(!runs);
      scope.pop_frame();
      calls_unguessed.push(self.unguessed_calls > calls);
      typed_cases.push(TypedMatchCase {
        tests,
        binding: case.binding.clone(),
        steps,
        min_len: case.min_len.filter(|n| *n > 0 || case.exact_len),
        exact_len: case.exact_len,
        literals,
        guard: guard.map(|(g, _)| g),
        body,
      });
      match Self::space_ty(&space) {
        Some(rest) => remaining = rest,
        None => {
          covered = true;
          covered_by = Some(span);
        }
      }
    }
    let mut fallback = false;
    if !covered {
      // Values whose type is known must be covered; others are checked at runtime.
      let (known, unknown) = Self::known_part(&space);
      if !known.is_empty() {
        let missing = self.space_written(&known);
        self.diagnostics.push(
          diagnostics::Diagnostic::error(
            "type::non_exhaustive",
            format!("`match` doesn't cover `{}`", missing),
            match_span,
          )
          .with_primary_label(format!("`{}` not covered", missing))
          .with_help(format!(
            "add a case for `{}`, or `_` for everything else",
            missing
          )),
        );
      }
      fallback = unknown;
    }
    if typed_cases.is_empty() {
      self.diagnostics.push_labeled(
        "type::non_exhaustive",
        "`match` has no case that can match".to_string(),
        match_span,
        "no case here can match the value".to_string(),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let bodies: Vec<_> = typed_cases.iter().map(|case| case.body).collect();
    let settled = self.settle_arms(bodies, match_span);
    for (case, body) in typed_cases.iter_mut().zip(&settled) {
      case.body = *body;
    }
    let branches: Vec<_> = settled.into_iter().zip(calls_unguessed).collect();
    // (One that isn't known beside only literal numbers is any number: see `Ty::join`.)
    let ty = match self.is_beside_literals(&branches) {
      true => Ty::number(),
      false => self.branches_ty(&branches),
    };
    // A flexible number a case gives is the type the cases make, and a literal case is
    // the subject's number type.
    let subject_ty = self.ty_db.expr(&subject).ty();
    for case in typed_cases.iter_mut() {
      case.body = self.convert_to(case.body, &ty, match_span);
      for literal in case.literals.iter_mut() {
        *literal = self.convert_to(*literal, &subject_ty, match_span);
      }
    }
    self.ty_db.alloc(TypedExpr::Match {
      subject,
      subject_var,
      cases: typed_cases,
      fallback,
      ty,
    })
  }

  /// The tests for a type written in a `match` case or a pattern, each member's; `None`
  /// (reported, unless the name is unknown, already reported) when none can be checked.
  pub(super) fn case_tests(
    &mut self,
    written: &TypeExpr,
    span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Vec<TypeTest>> {
    let resolved = self.resolve_type(written, module_map);
    if matches!(resolved, Ty::Error) {
      return None;
    }
    let mut tests = Vec::new();
    for member in resolved.members() {
      match self.type_test(&member) {
        Some(test) => {
          if let TypeTest::Struct(name) = &test {
            self.tested_structs.insert(name.to_string());
          }
          tests.push(test)
        }
        None => {
          self.diagnostics.push(
            diagnostics::Diagnostic::error(
              "type::type_test",
              format!("`{}` can't be a `match` case", member.written()),
              span,
            )
            .with_primary_label("not something a value can be checked for at runtime".to_string())
            .with_help(
              "match `number`, `string`, `boolean`, `array`, `object`, a struct, a trait or `_`"
                .to_string(),
            ),
          );
        }
      }
    }
    (!tests.is_empty()).then_some(tests)
  }

  /// A case with a part that can't match what it's tested for.
  fn push_part_never_matches(&mut self, span: TextRange, part: TextRange, part_ty: &Ty) {
    self.diagnostics.push(
      diagnostics::Diagnostic::warning(
        "type::unreachable_case",
        "`match` case that never matches".to_string(),
        span,
      )
      .with_label(
        part,
        format!("this part can only be `{}` here", part_ty.written()),
      ),
    );
  }

  /// Where the hidden name or part `expr` reads from (a `PatternRead`) is in the matched
  /// value, as field names, when that's known and only fields lead there.
  fn pattern_path(
    &self,
    paths: &data_structures::FxHashMap<String, Vec<String>>,
    expr: &DatabaseIdx,
  ) -> Option<Vec<String>> {
    let Expr::PatternRead { temp, steps, .. } = self.hir_db.get_expr(expr) else {
      return None;
    };
    let mut path = paths.get(temp)?.clone();
    for step in steps {
      match step {
        hir::expr::PatternStep::Field(f) => path.push(f.clone()),
        _ => return None,
      }
    }
    Some(path)
  }

  /// A case that never matches what's left of the value.
  fn push_never_matches(&mut self, span: TextRange, remaining: &Ty) {
    self.diagnostics.push(
      diagnostics::Diagnostic::warning(
        "type::unreachable_case",
        "`match` case that never matches".to_string(),
        span,
      )
      .with_primary_label(format!(
        "the value can only be `{}` here",
        remaining.written()
      )),
    );
  }

  /// A pattern's values, each with its type and where it is, or `None` when one isn't a
  /// literal, reported as `problem`.
  fn literal_values(
    &mut self,
    scope: &mut Scope,
    values: &[DatabaseIdx],
    problem: &str,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Vec<(TypedDatabaseIdx, Ty, TextRange)>> {
    let mut out = Vec::new();
    for value in values {
      let lit = self.infer_expr(scope, value, module_map);
      let ty = self.ty_db.expr(&lit).ty();
      let span = self.hir_db.get_expr(value).span();
      if matches!(
        ty,
        Ty::Number(_, Some(_)) | Ty::String(Some(_)) | Ty::Bytes(Some(_)) | Ty::Boolean(Some(_))
      ) {
        out.push((lit, ty, span));
      } else if !matches!(ty, Ty::Error) {
        self.diagnostics.push_labeled(
          "type::type_test",
          problem.to_string(),
          span,
          "this isn't a number, string, bytes or boolean known when compiling".to_string(),
        );
      }
    }
    (!out.is_empty() && out.len() == values.len()).then_some(out)
  }

  /// Those of a pattern's `values` that a `ty` may equal, with a warning for each it can't,
  /// or that's there twice. At least one of them can.
  fn matching_literals(
    &mut self,
    values: Vec<(TypedDatabaseIdx, Ty, TextRange)>,
    ty: &Ty,
  ) -> Vec<TypedDatabaseIdx> {
    let mut out = Vec::new();
    let mut seen: Vec<Ty> = Vec::new();
    for (lit, lit_ty, span) in values {
      let label = if Self::split_by_literal(ty, &lit_ty).0.is_none() {
        format!("the value can only be `{}` here", ty.written())
      } else if seen
        .iter()
        .any(|s| Self::split_by_literal(s, &lit_ty).0.is_some())
      {
        "already one of this pattern's values".to_string()
      } else {
        seen.push(lit_ty);
        out.push(lit);
        continue;
      };
      self.diagnostics.push(
        diagnostics::Diagnostic::warning(
          "type::unreachable_case",
          "value in a pattern that never matches".to_string(),
          span,
        )
        .with_primary_label(label),
      );
    }
    out
  }

  /// `ty` split by a pattern of `literals`, any of which matches: what may equal one, and
  /// what's left. What passes several keeps its own type, as it has no one value.
  pub(super) fn split_by_literals(ty: &Ty, literals: &[Ty]) -> (Option<Ty>, Option<Ty>) {
    if let [literal] = literals {
      return Self::split_by_literal(ty, literal);
    }
    let passes: Vec<Ty> = ty
      .members()
      .into_iter()
      .filter(|m| {
        literals
          .iter()
          .any(|l| Self::split_by_literal(m, l).0.is_some())
      })
      .collect();
    let passes = match passes.as_slice() {
      [] => None,
      [one] => Some(one.clone()),
      _ => Some(Ty::Union(passes.into())),
    };
    let left = literals
      .iter()
      .try_fold(ty.clone(), |left, l| Self::split_by_literal(&left, l).1);
    (passes, left)
  }

  /// `ty` split by a literal case: what equals `literal` (its value), and what's left. A
  /// member known to be another value fails; one of the literal's type whose value isn't
  /// known may pass and stays, except that a boolean that isn't `true` is `false`. Values
  /// are kept (not widened to their types), so `true` and then `false` cover `boolean`.
  pub(super) fn split_by_literal(ty: &Ty, literal: &Ty) -> (Option<Ty>, Option<Ty>) {
    let same_kind = |m: &Ty| {
      matches!(
        (m, literal),
        (Ty::Number(..), Ty::Number(..))
          | (Ty::String(_), Ty::String(_))
          | (Ty::Bytes(_), Ty::Bytes(_))
          | (Ty::Boolean(_), Ty::Boolean(_))
      )
    };
    let mut pass = Vec::new();
    let mut fail = Vec::new();
    for m in ty.members() {
      match &m {
        _ if m.has_value() && same_kind(&m) => {
          // A number is the literal by its value, whatever their types (`1` and `1.0`).
          let same = m.equal_values(literal).unwrap_or(m == *literal);
          if same {
            pass.push(m);
          } else {
            fail.push(m);
          }
        }
        Ty::Boolean(None) if same_kind(&m) => {
          pass.push(literal.clone());
          let Ty::Boolean(Some(b)) = literal else {
            unreachable!("same kind")
          };
          fail.push(Ty::Boolean(Some(!b)));
        }
        _ if same_kind(&m) || matches!(m, Ty::Generic | Ty::Error | Ty::Trait(_)) => {
          pass.push(literal.clone());
          fail.push(m);
        }
        _ => fail.push(m),
      }
    }
    // Kept as they are: `Ty::union` would widen `false` back to `boolean`.
    let keep = |mut v: Vec<Ty>| {
      v.dedup();
      match v.len() {
        0 => None,
        1 => v.pop(),
        _ => Some(Ty::Union(v.into())),
      }
    };
    (keep(pass), keep(fail))
  }

  /// `ty` split by a case's type `tests` and an array pattern's length `n`: an array whose
  /// length is known passes or fails outright; any other array (or a value of unknown
  /// type) may pass, and also stays in what's left for later cases.
  fn split_by_length(
    &self,
    ty: &Ty,
    tests: &[TypeTest],
    n: usize,
    exact: bool,
  ) -> (Option<Ty>, Option<Ty>) {
    let mut pass = Vec::new();
    let mut fail: Vec<Ty> = Vec::new();
    // Each member as it is (its length still known), split by the type tests first.
    for m in ty.members() {
      let answers: Vec<Option<bool>> = tests.iter().map(|t| self.test_member(&m, t)).collect();
      if !tests.is_empty() && answers.iter().all(|a| *a == Some(false)) {
        fail.push(m);
        continue;
      }
      match &m {
        Ty::Array(ArrayTy::Elements(elems)) if elems.len() == n || (!exact && elems.len() > n) => {
          pass.push(m)
        }
        Ty::Array(ArrayTy::Elements(_)) => fail.push(m),
        _ => {
          pass.push(m.clone());
          fail.push(m);
        }
      }
    }
    let some = |v: Vec<Ty>| (!v.is_empty()).then(|| Ty::union(v));
    (some(pass), some(fail))
  }

  /// `ty` split by whether it passes any of `tests`: what it can be when it does (`None`
  /// if it never can), and when it doesn't (`None` if it always does).
  pub(super) fn narrow_any(&self, ty: &Ty, tests: &[TypeTest]) -> (Option<Ty>, Option<Ty>) {
    let mut passes = Vec::new();
    let mut fails = Vec::new();
    for m in ty.members() {
      let answers: Vec<Option<bool>> = tests.iter().map(|t| self.test_member(&m, t)).collect();
      if answers.contains(&Some(true)) {
        passes.push(m);
      } else if answers.iter().all(|a| *a == Some(false)) {
        fails.push(m);
      } else {
        // Only the value can tell: it may be any of the undecided tests' types.
        for (t, a) in tests.iter().zip(&answers) {
          if a.is_none() {
            passes.push(t.ty());
          }
        }
        fails.push(m);
      }
    }
    let some = |v: Vec<Ty>| (!v.is_empty()).then(|| Ty::union(v));
    (some(passes), some(fails))
  }

  /// Whether tests for number types can be decided when the program runs: JavaScript
  /// holds `i8` to `u32`, `f32` and `f64` all as plain numbers, and `i64` and `u64` both
  /// as `BigInt`s, so a value that may be either of two such types can't be told apart
  /// there. Reported at `span` when not.
  pub(super) fn number_tests_decidable(
    &mut self,
    subject_ty: &Ty,
    tests: &[TypeTest],
    span: TextRange,
  ) -> bool {
    use crate::typed_hir::NumTy;
    let big = |t: NumTy| matches!(t, NumTy::I64 | NumTy::U64);
    let members: Vec<NumTy> = subject_ty
      .each()
      .iter()
      .filter_map(|m| m.num_ty().map(crate::typed_hir::settled))
      .collect();
    for test in tests {
      let TypeTest::Number(want) = test else {
        continue;
      };
      if *want == NumTy::Any {
        continue;
      }
      // (One that passes another of the tests needn't be told from this one's.)
      let passes = |m: &NumTy| tests.contains(&TypeTest::Number(*m));
      if let Some(other) = members
        .iter()
        .find(|m| !passes(m) && big(**m) == big(*want))
      {
        self.diagnostics.push(
          diagnostics::Diagnostic::error(
            "type::type_test",
            format!(
              "`is {}` can't tell {} from {}",
              want,
              crate::english::a(want.name()),
              crate::english::a(other.name())
            ),
            span,
          )
          .with_primary_label(format!(
            "this may be {} or {}, which are kept alike when the program runs",
            crate::english::a(want.name()),
            crate::english::a(other.name())
          ))
          .with_help(
            "keep the two apart in separate values, or convert to one type with `as`".to_string(),
          ),
        );
        return false;
      }
    }
    true
  }

  /// The test a written type stands for, if it can be checked at runtime.
  fn type_test(&self, ty: &Ty) -> Option<TypeTest> {
    Some(match ty {
      Ty::Number(t, None) => TypeTest::Number(*t),
      Ty::String(None) => TypeTest::String,
      Ty::Bytes(None) => TypeTest::Bytes,
      Ty::Boolean(None) => TypeTest::Boolean,
      Ty::Array(ArrayTy::Of(elem)) if matches!(**elem, Ty::Generic) => TypeTest::Array,
      Ty::Map(k, v) if matches!((&**k, &**v), (Ty::Generic, Ty::Generic)) => TypeTest::Map,
      Ty::Object(None) => TypeTest::Object,
      Ty::Instance(name, _, _) => TypeTest::Struct(*name),
      Ty::Trait(name) => TypeTest::Trait(*name),
      // (Options are objects without a class of their own.)
      Ty::Host(lineage) if !self.is_options(lineage) => TypeTest::Host(lineage.clone()),
      _ => return None,
    })
  }

  /// Whether a value of type `member` passes `test`: `Some` when the type decides it,
  /// `None` when only the value can (an unknown type, a trait-typed value tested for a
  /// struct).
  pub(super) fn test_member(&self, member: &Ty, test: &TypeTest) -> Option<bool> {
    match (member, test) {
      (Ty::Generic | Ty::Error, _) => None,
      (Ty::Trait(t), TypeTest::Trait(u)) if t == u => Some(true),
      (Ty::Trait(_), _) => None,
      (any, _) if self.is_any_js(any) => None,
      (Ty::Host(a), TypeTest::Host(b)) if a.contains(&b[0]) => Some(true),
      (Ty::Host(a), TypeTest::Host(b)) if b.contains(&a[0]) => None,
      (Ty::Object(_), TypeTest::Trait(_)) => None,
      // What a parameter has been seen to need, or was declared to: a value of any type that has
      // all of it is one.
      (Ty::Object(Some(needed)), _) if !matches!(test, TypeTest::Object) => {
        match self.may_have_all(needed.keys(), &test.ty()) {
          true => None,
          false => Some(false),
        }
      }
      (m, TypeTest::Trait(name)) => Some(self.implements(m, name)),
      (Ty::Number(..), TypeTest::Number(crate::typed_hir::NumTy::Any)) => Some(true),
      // A value of any number type may be any one of them.
      (Ty::Number(crate::typed_hir::NumTy::Any, _), TypeTest::Number(_)) => None,
      (Ty::Number(t, _), TypeTest::Number(want)) => Some(crate::typed_hir::settled(*t) == *want),
      (Ty::String(_), TypeTest::String)
      | (Ty::Bytes(_), TypeTest::Bytes)
      | (Ty::Boolean(_), TypeTest::Boolean)
      | (Ty::Array(_), TypeTest::Array)
      | (Ty::Map(..), TypeTest::Map)
      | (Ty::Object(_) | Ty::Instance(..), TypeTest::Object) => Some(true),
      (Ty::Instance(a, _, _), TypeTest::Struct(b)) => Some(a == b),
      _ => Some(false),
    }
  }

  /// What a block comes to, its last expression, or `idx` itself if it isn't one.
  pub(super) fn value_of(&self, idx: TypedDatabaseIdx) -> TypedDatabaseIdx {
    match self.ty_db.expr(&idx) {
      TypedExpr::Block { stmts, .. } => match stmts.last() {
        Some(TypedStmt::Expr(last)) => self.value_of(*last),
        _ => idx,
      },
      _ => idx,
    }
  }

  /// Whether `given` is a parameter that doesn't say its type, which a value of type `wanted` could
  /// be given for: it has all that the parameter has been seen to need.
  pub(super) fn may_be_given(&self, given: &TypedDatabaseIdx, wanted: &Ty) -> bool {
    self.is_learned_parameter(given)
      && match self.ty_db.expr(given).ty() {
        Ty::Object(Some(needed)) => {
          let mut each = wanted.each().iter();
          each.any(|ty| self.may_have_all(needed.keys(), ty))
        }
        _ => false,
      }
  }

  /// Whether a value of type `ty` may have a field or method of each of these names.
  fn may_have_all<'a>(&self, mut names: impl Iterator<Item = &'a String>, ty: &Ty) -> bool {
    match ty {
      Ty::Host(lineage) => names.all(|name| self.host_member(lineage, name).is_some()),
      ty => match self.structural_view(ty, None) {
        Ty::Object(Some(has)) => {
          names.all(|name| has.contains_key(name) || self.is_builtin_method_name(name))
        }
        // One that isn't known here, or that has built-in methods only.
        Ty::Instance(..) => true,
        _ => names.all(|name| self.is_builtin_method_name(name)),
      },
    }
  }

  /// `subject_ty` narrowed by `tests` (passing any of them): what it can be when it
  /// passes, and when it fails. A member the type can't decide (an unknown type) is the
  /// tested types in the first and itself in the second.
  pub(super) fn narrow(&self, subject_ty: &Ty, tests: &[TypeTest]) -> (Ty, Ty) {
    let mut passes = Vec::new();
    let mut fails = Vec::new();
    for m in subject_ty.members() {
      let answers: Vec<Option<bool>> = tests.iter().map(|t| self.test_member(&m, t)).collect();
      if answers.contains(&Some(true)) {
        passes.push(m);
      } else if answers.iter().all(|a| *a == Some(false)) {
        fails.push(m);
      } else {
        passes.extend(tests.iter().map(TypeTest::ty));
        fails.push(m);
      }
    }
    // (A number written in the program is still one, and becomes the type it's used with.)
    let one = |members: Vec<Ty>| match members.as_slice() {
      [number] if super::numbers::holds_flexible(number) => number.clone(),
      _ => Ty::union(members),
    };
    (one(passes), one(fails))
  }

  /// What `condition` says about variables' types: in the branch taken when it's true,
  /// and in the one taken when it's false. Type tests on variables combine through `!`,
  /// `&&` and `||`.
  pub(super) fn narrowings(
    &self,
    condition_hir: &DatabaseIdx,
    condition: &TypedDatabaseIdx,
  ) -> Narrowings {
    let hir_db = Rc::clone(&self.hir_db);
    match (hir_db.get_expr(condition_hir), self.ty_db.expr(condition)) {
      (
        Expr::Is { subject, .. },
        TypedExpr::Is {
          subject: typed_subject,
          tests,
          ..
        },
      ) => {
        let Expr::VariableRef { var, .. } = hir_db.get_expr(subject) else {
          return Narrowings::default();
        };
        let (passes, fails) = self.narrow(&self.ty_db.expr(typed_subject).ty(), tests);
        Narrowings {
          then: vec![(var.clone(), passes)],
          otherwise: vec![(var.clone(), fails)],
        }
      }
      (
        Expr::Unary {
          op: hir::UnaryOp::Not,
          expr,
          ..
        },
        TypedExpr::Unary { expr: typed, .. },
      ) => {
        let inner = self.narrowings(expr, typed);
        Narrowings {
          then: inner.otherwise,
          otherwise: inner.then,
        }
      }
      (
        Expr::Binary {
          op: op @ (hir::BinaryOp::And | hir::BinaryOp::Or),
          lhs,
          rhs,
          ..
        },
        TypedExpr::Binary {
          lhs: typed_lhs,
          rhs: typed_rhs,
          ..
        },
      ) => {
        let l = self.narrowings(lhs, typed_lhs);
        let r = self.narrowings(rhs, typed_rhs);
        // `a && b` is true when both are, so both sides' facts hold; it's false when
        // either is, so only what both sides' failures allow. `||` is the reverse. The
        // right side was checked with the left's facts, so its own come after them.
        if matches!(op, hir::BinaryOp::And) {
          Narrowings {
            then: [l.then, r.then].concat(),
            otherwise: either(&l.otherwise, &r.otherwise),
          }
        } else {
          Narrowings {
            then: either(&l.then, &r.then),
            otherwise: [l.otherwise, r.otherwise].concat(),
          }
        }
      }
      _ => Narrowings::default(),
    }
  }

  /// Infer `expr` with `bindings` (variables and their narrowed types) in scope.
  pub(super) fn infer_narrowed(
    &mut self,
    scope: &mut Scope,
    expr: &DatabaseIdx,
    bindings: &[(String, Ty)],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    if bindings.is_empty() {
      return self.infer_expr(scope, expr, module_map);
    }
    scope.push_frame();
    for (var, ty) in bindings {
      let binding = self.alloc_binding(var, ty.clone());
      scope.define(var.clone(), binding);
    }
    let typed = self.infer_expr(scope, expr, module_map);
    scope.pop_frame();
    typed
  }
}

/// Variables' types where a condition is true (`then`) and where it's false
/// (`otherwise`). A variable may appear more than once; the last entry is the most
/// precise.
#[derive(Default)]
pub(super) struct Narrowings {
  pub then: Vec<(String, Ty)>,
  pub otherwise: Vec<(String, Ty)>,
}

/// The variables narrowed in both `a` and `b`, each with what either allows.
fn either(a: &[(String, Ty)], b: &[(String, Ty)]) -> Vec<(String, Ty)> {
  let last = |facts: &[(String, Ty)], var: &str| {
    facts
      .iter()
      .rev()
      .find(|(v, _)| v == var)
      .map(|(_, t)| t.clone())
  };
  let mut out: Vec<(String, Ty)> = Vec::new();
  for (var, _) in a {
    if out.iter().any(|(v, _)| v == var) {
      continue;
    }
    if let (Some(x), Some(y)) = (last(a, var), last(b, var)) {
      out.push((var.clone(), Ty::union([x, y])));
    }
  }
  out
}
