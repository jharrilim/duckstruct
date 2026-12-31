//! Finding out which modules a program is made of have mistakes, by checking the program
//! (docs/design/modules-at-once.md).
//!
//! A module's mistakes are reported by a check of it by itself, linked with what's before it.
//! With many modules that's most of the work of a build, as each such check goes through what the
//! module uses again. But the program's own check goes through the modules' statements too. So it
//! notes which modules something was wrong with, and only those are checked by themselves, for
//! what to say.
//!
//! It mustn't miss one. So a module is a suspect as well where a mistake was met and nothing said of it,
//! as something with the same name elsewhere in the program can make it seem to have been. And two
//! things make a module's statements fine in a program and not by themselves:
//!
//! - **A name that only a file after it has**, which linking finds (`hir::Database::suspects`).
//! - **An implementation in a file after it**, of what's known of a type or an operator wherever it's
//!   implemented: `"${p}"` is fine where anything makes `p`'s type `ToString`. What's looked at says
//!   which file it's in ([`TyCheck::note_place`]).

use super::*;

impl TyCheck {
  /// Has `check` check something of `module`'s own, if that's one whose mistakes are looked for: as if it
  /// were the program's, but what's wrong is only noted.
  pub(super) fn for_module<T>(
    &mut self,
    module: Option<&str>,
    check: impl FnOnce(&mut Self) -> T,
  ) -> T {
    let Some(module) = module.filter(|m| self.looks_into.contains(*m)) else {
      return check(self);
    };
    let programs = std::mem::take(&mut self.diagnostics.bundle);
    let place = self.last_place.replace(0);
    let owner = self.owner.replace(Rc::from(module));
    let checked = check(self);
    self.owner = owner;
    let found = std::mem::replace(&mut self.diagnostics.bundle, programs);
    let needs = self.last_place.replace(place);
    if !found.items.is_empty() || needs > self.hir_db.place_of_module(module) {
      self.suspects.insert(module.to_string());
    }
    checked
  }

  /// Finds a mistake left in `checked`, a statement of a module whose mistakes are looked for, that nothing
  /// was said of. (One met in trying something out isn't left in it.) `errors`: how many there were
  /// before it was checked, as few statements have any.
  pub(super) fn look_for_mistakes(&mut self, checked: &TypedStmt, errors: usize) {
    let Some(owner) = self.owner.as_ref().filter(|_| self.ty_db.errors() > errors) else {
      return;
    };
    let parts = match checked {
      TypedStmt::ImplDef { methods, .. } => methods.as_slice(),
      other => std::slice::from_ref(other.value()),
    };
    if parts.iter().any(|part| self.ty_db.contains_error(part)) {
      self.suspects.insert(owner.to_string());
    }
  }

  /// Notes that what's being checked goes by something in the file at `place` among the program's (see
  /// `hir::Database::place_of`).
  pub(super) fn note_place(&self, place: usize) {
    self.last_place.set(self.last_place.get().max(place));
  }

  /// Notes what goes by any of the `places` being there: the first of them is enough.
  pub(super) fn note_first_place(&self, places: impl Iterator<Item = usize>) {
    if let Some(first) = places.min() {
      self.note_place(first);
    }
  }
}
