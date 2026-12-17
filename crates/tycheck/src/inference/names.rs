//! What the names in the checked file are, for an editor to show: each use of a variable or
//! path, each name where it's bound (a `let`'s, a parameter's, a loop's, a pattern's), each
//! field read, and which impl each trait method call goes to.
//!
//! A function's body is checked where it's defined, knowing only what's written of its
//! parameters, and again for each call, knowing that call's arguments. A loop's is too, for
//! any element, and then for each element that's known. What's said of a name in one is what
//! holds for every call and every element, so a check for one of them only says what the
//! other couldn't: which impl a method of an unannotated parameter calls, say.

use super::*;
use data_structures::FxHashMap;

#[derive(Debug, Default)]
pub(super) struct Names {
  /// What each variable or path reference refers to.
  uses: FxHashMap<DatabaseIdx, Noted>,
  /// What each other name is, by where it's written.
  names: FxHashMap<TextRange, Noted>,
  /// The impl each trait method call goes to, by where the method's name is written.
  methods: FxHashMap<TextRange, Noted>,
  /// How many checks of a loop's body for one known element are going on.
  pub(super) for_one: usize,
  /// How many expressions that nobody wrote (the `close()` of a `with let`) are being
  /// checked: their places in the file are something else's.
  pub(super) unwritten: usize,
}

/// Kept as the expression, not its type: a parameter's is learned from the uses after.
#[derive(Debug, Clone, Copy)]
struct Noted {
  value: TypedDatabaseIdx,
  /// Whether it was noted in a check for one call or element.
  for_one: bool,
}

fn note<K: std::hash::Hash + Eq>(
  noted: &mut FxHashMap<K, Noted>,
  at: K,
  value: TypedDatabaseIdx,
  for_one: bool,
) {
  if !for_one || noted.get(&at).is_none_or(|known| known.for_one) {
    noted.insert(at, Noted { value, for_one });
  }
}

impl TyCheck {
  /// Whether `expr` is code written in the checked file, not in a module or the prelude.
  fn is_own_code(&self, expr: DatabaseIdx) -> bool {
    self.names.unwritten == 0
      && self.hir_db.module_of(expr).is_none()
      && !self.hir_db.is_from_prelude(expr)
  }

  /// Whether what's being checked is a function's body for one call, or a loop's for one
  /// element.
  fn is_for_one(&self) -> bool {
    self.names.for_one > 0 || !self.inlining.is_empty()
  }

  /// Notes that the variable or path `expr` refers to `value`.
  pub(super) fn note_use(&mut self, expr: DatabaseIdx, value: TypedDatabaseIdx) {
    if self.is_own_code(expr) {
      let for_one = self.is_for_one();
      note(&mut self.names.uses, expr, value, for_one);
    }
  }

  /// Notes that the name written at `span`, in the same code as `near`, is `value`.
  pub(super) fn note_name(&mut self, near: DatabaseIdx, span: TextRange, value: TypedDatabaseIdx) {
    if self.is_own_code(near) {
      let for_one = self.is_for_one();
      note(&mut self.names.names, span, value, for_one);
    }
  }

  /// Notes that the method call whose name is at `span` in the checked file calls `impl_fn`.
  pub(super) fn note_method_call(&mut self, span: TextRange, impl_fn: TypedDatabaseIdx) {
    if self.names.unwritten == 0 {
      let for_one = self.is_for_one();
      note(&mut self.names.methods, span, impl_fn, for_one);
    }
  }

  /// What the variable or path reference `expr` refers to.
  pub fn referred_to(&self, expr: &DatabaseIdx) -> Option<TypedDatabaseIdx> {
    Some(self.names.uses.get(expr)?.value)
  }

  /// What the name written at `span` is: one being bound, or a field being read.
  pub fn named_at(&self, span: TextRange) -> Option<TypedDatabaseIdx> {
    Some(self.names.names.get(&span)?.value)
  }

  /// The method call whose name is written at `span`, if the checker resolved it to an
  /// impl: the impl's checked function, and the HIR function (in the file or a linked
  /// module) it was checked from.
  pub fn method_call_at(&self, span: TextRange) -> Option<(TypedDatabaseIdx, DatabaseIdx)> {
    let impl_fn = self.names.methods.get(&span)?.value;
    Some((impl_fn, *self.impl_method_sources.get(&impl_fn)?))
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  /// The type shown for the `nth` place `name` is written in `source`.
  fn shown(source: &str, name: &str, nth: usize) -> String {
    let parse = parser::parse(source);
    assert!(parse.errors.is_empty(), "{:?}", parse.errors);
    let mut tycheck = TyCheck::new(hir::lower(ast::Root::cast(parse.syntax()).expect("root")));
    tycheck.infer();
    let is_word = |c: Option<char>| c.is_some_and(|c| c.is_alphanumeric() || c == '_');
    let at = source
      .match_indices(name)
      .map(|(at, _)| at)
      .filter(|at| {
        !is_word(source[..*at].chars().next_back())
          && !is_word(source[at + name.len()..].chars().next())
      })
      .nth(nth)
      .expect("the name");
    let start = TextSize::try_from(at).expect("a small file");
    let span = TextRange::at(start, TextSize::of(name));
    let value = tycheck.named_at(span).or_else(|| {
      let used = tycheck.hir_db.ref_hir_idx_at_byte_offset(at)?;
      tycheck.referred_to(&used)
    });
    tycheck
      .ty_db
      .expr(&value.expect("a noted name"))
      .ty()
      .to_string()
  }

  /// A call's arguments say nothing of what the parameter is in the function.
  #[test]
  fn a_parameter_is_what_its_definition_says() {
    let source = "f ok(n: number) = n >= 1\nlet a = ok(5)\nlet b = ok(101)";
    assert_eq!(shown(source, "n", 0), "number");
    assert_eq!(shown(source, "n", 1), "number");
    let either = "f id(x: number | string) = x\nlet a = id(1)";
    assert_eq!(shown(either, "x", 1), "number | string");
  }

  /// Nor does a repeated call, or one made before the definition is come to.
  #[test]
  fn every_call_leaves_the_definition_as_it_is() {
    let repeated = "f g(n: number) = n\nlet a = g(1)\nlet b = g(2)\nlet c = g(1)";
    assert_eq!(shown(repeated, "n", 1), "number");
    let ahead = "f a() = later(7)\nf later(n: number) = n\nlet r = a()";
    assert_eq!(shown(ahead, "n", 1), "number");
    let within =
      "f outer(m: number) = {\nf inner(n: number) = n + m\ninner(m)\n}\nlet r = outer(3)";
    assert_eq!(shown(within, "n", 1), "number");
    assert_eq!(shown(within, "m", 2), "number");
  }

  /// An unannotated parameter is what the body needs of it, at its first use too.
  #[test]
  fn a_learned_parameter_shows_all_thats_learned() {
    let source = "f area(shape) = shape.w * shape.h\nlet a = area({ w: 2, h: 3 })";
    for nth in 0..3 {
      let shown = shown(source, "shape", nth);
      assert!(shown.contains("w:") && shown.contains("h:"), "{shown}");
      assert!(!shown.contains('2'), "{shown}");
    }
  }

  /// A loop's element is any of them, not the last.
  #[test]
  fn a_loops_names_are_for_every_element() {
    let source = "let sum = for n in [1, 2, 3] |0| |acc, i| acc + n * i";
    for (name, uses) in [("n", 2), ("acc", 2), ("i", 2)] {
      for nth in 0..uses {
        assert_eq!(shown(source, name, nth), "number", "{name} {nth}");
      }
    }
  }

  /// A value that is the same each time the code runs is still shown.
  #[test]
  fn a_constant_keeps_its_value() {
    let source =
      "let most = 100\nf ok(n: number) = { let half = 50; n <= most && n > half }\nok(3)";
    assert_eq!(shown(source, "most", 0), "100");
    assert_eq!(shown(source, "most", 1), "100");
    assert_eq!(shown(source, "half", 1), "50");
  }

  #[test]
  fn names_in_patterns_are_noted() {
    let source = "f g(p: { x: number, at: [string] }) = {\nlet { x, at: [first, ...rest] } = p\n\
      match x { number n => n }\n}";
    assert_eq!(shown(source, "x", 1), "number");
    assert_eq!(shown(source, "first", 0), "string");
    assert_eq!(shown(source, "rest", 0), "[string]");
    assert_eq!(shown(source, "n", 0), "number");
  }
}
