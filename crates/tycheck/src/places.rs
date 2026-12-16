//! Where code is written, as a program's own messages have it: `src/main.ds:3:5`.

use std::rc::Rc;

use syntax::TextRange;

/// A file of a program: what it's called, and its text.
#[derive(Debug, Clone)]
pub struct File {
  pub label: String,
  pub text: Rc<str>,
}

/// The files of a program and of the modules linked into it.
#[derive(Debug, Clone, Default)]
pub struct Files {
  pub program: Option<File>,
  /// By the module's name.
  pub modules: data_structures::FxHashMap<String, File>,
}

impl Files {
  /// Where `span`, in the linked module `module` or else the program, starts: its file, line
  /// and column, counted from 1.
  pub fn place(&self, module: Option<&str>, span: TextRange) -> String {
    let file = match module {
      Some(name) => self.modules.get(name),
      None => self.program.as_ref(),
    };
    let Some(file) = file else {
      return "an unknown place".to_string();
    };
    let at = usize::from(span.start()).min(file.text.len());
    let before = file.text.get(..at).unwrap_or_default();
    let line = before.matches('\n').count() + 1;
    let column = before.rsplit('\n').next().unwrap_or_default();
    format!("{}:{}:{}", file.label, line, column.chars().count() + 1)
  }
}
