//! Interactive REPL.

use codegen::js::JsGenerator;
use diagnostics::{bundle_from_parse_errors, emit_human_string, HumanEmitConfig};
use parser::parse;
use rustyline::{
  self, error::ReadlineError, highlight::MatchingBracketHighlighter,
  validate::MatchingBracketValidator, Result,
};
use rustyline_derive::*;
use tycheck::TyCheck;

#[derive(Completer, Helper, Highlighter, Hinter, Validator)]
struct InputValidator {
  #[rustyline(Validator)]
  pub brackets: MatchingBracketValidator,
  #[rustyline(Highlighter)]
  pub bracket_highlighter: MatchingBracketHighlighter,
}

#[derive(Debug, Default)]
struct ReplSession {
  statements: Vec<String>,
}

impl ReplSession {
  pub fn add_line(&mut self, line: String) {
    self.statements.push(line);
  }

  pub fn clear(&mut self) {
    self.statements.clear();
  }

  pub fn code(&self) -> String {
    let stmts = self.statements.clone().into_iter().collect::<Vec<String>>();
    stmts.join("\n")
  }

  pub fn eval(&mut self, line: Option<String>) {
    let lines = match &line {
      Some(line) => {
        if line.eq(".js") {
          self.code()
        } else {
          let mut lines = self.statements.clone();
          if !line.eq(".ast") {
            lines.push(line.clone());
          }
          lines.into_iter().collect::<Vec<String>>().join("\n")
        }
      }
      None => self.code(),
    };

    let parse = parse(&lines);
    if !parse.errors.is_empty() {
      let b = bundle_from_parse_errors(&parse.errors);
      let msg = emit_human_string(
        &lines,
        &b,
        &HumanEmitConfig::from_env("REPL").without_summary(),
      );
      eprint!("{}", msg);
      if line
        .as_ref()
        .map(|l| l.starts_with("f ") || l.starts_with("let "))
        .unwrap_or(false)
      {
        self.statements.pop();
      }
      return;
    }
    let Some(root) = ast::Root::cast(parse.syntax()) else {
      eprintln!("failed to build AST from source");
      return;
    };

    let hir_db = hir::lower(root.clone());
    let mut tycheck = TyCheck::new(hir_db);
    tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
    tycheck.stdlib_modules = Some(duckstruct_std::is_stdlib_module);

    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));

    // Errors stop the evaluation. Warnings show with the result, but only the newest
    // input's: every earlier line is checked again each time.
    let newest = match &line {
      Some(l) if !l.starts_with('.') => lines.len().saturating_sub(l.len()),
      _ => lines.len(),
    };
    let mut shown = tycheck.diagnostics.bundle.clone();
    shown
      .items
      .retain(|d| d.is_error() || usize::from(d.span.start()) >= newest);
    if !shown.is_empty() {
      eprint!(
        "{}",
        emit_human_string(
          &lines,
          &shown,
          &HumanEmitConfig::from_env("REPL").without_summary()
        )
      );
    }
    if tycheck.diagnostics.has_errors() {
      if line
        .map(|l| l.starts_with("f ") || l.starts_with("let "))
        .unwrap_or(false)
      {
        self.statements.pop();
      }
      return;
    }

    if let Some(line) = line {
      if line.eq(".js") {
        let js = JsGenerator::new(&tycheck).generate_js();
        println!("---\njavascript\n---\n{}", js);
      } else if line.eq(".ast") {
        println!("---\nast\n---\n{:#?}", root);
      }
    }

    if let Some(def) = tycheck.ty_db.definition("") {
      let val = tycheck.ty_db.expr(def.value());
      println!("{}", val.ty());
    }
  }
}

pub fn repl() -> Result<()> {
  let mut session = ReplSession {
    statements: Vec::new(),
  };
  let validator = InputValidator {
    brackets: MatchingBracketValidator::new(),
    bracket_highlighter: MatchingBracketHighlighter::new(),
  };
  let mut rl = rustyline::Editor::new()?;
  rl.set_helper(Option::Some(validator));

  let mut history_path = home::home_dir().unwrap();
  history_path.push(".duckstruct_history");

  rl.load_history(&history_path).ok();

  println!("Duckstruct 🐣 (v0.0.1)");
  println!("Type exit to quit.");
  loop {
    let readline = rl.readline("λ ");
    match readline {
      Ok(line) => {
        if line.trim() == "exit" {
          break;
        }
        if line.trim() == "clear" {
          session.clear();
          continue;
        }
        rl.add_history_entry(line.as_str());

        // quick hack to only store statements in session
        if line.contains("f ") || line.contains("let ") {
          session.add_line(line);
          session.eval(None);
        } else {
          session.eval(Some(line));
        }
      }
      Err(ReadlineError::Interrupted) => {
        println!("CTRL-C");
        break;
      }
      Err(ReadlineError::Eof) => {
        println!("CTRL-D");
        break;
      }
      Err(err) => {
        println!("Error: {:?}", err);
        break;
      }
    }
  }
  rl.save_history(&history_path).ok();
  Ok(())
}
