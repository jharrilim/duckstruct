pub mod js;
#[cfg(feature = "llvm")]
pub mod llvm;
#[cfg(feature = "llvm")]
pub mod stdlib;

/// How much a backend optimizes what it generates. Only the LLVM backend reads it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum OptLevel {
  /// Compile quickly: LLVM's `default<O0>` pipeline (which still lowers coroutines) and
  /// its fast instruction selector. For building while developing (`ds run`, `ds test`).
  None,
  /// Make the program fast: LLVM's `default<O2>` pipeline, and its full instruction
  /// selector. For what's shipped (`ds compile`).
  #[default]
  Full,
}

impl OptLevel {
  /// As `duckstruct.toml` writes it.
  pub fn as_str(self) -> &'static str {
    match self {
      OptLevel::None => "none",
      OptLevel::Full => "full",
    }
  }
}

impl std::str::FromStr for OptLevel {
  type Err = String;
  fn from_str(s: &str) -> Result<Self, Self::Err> {
    match s {
      "none" => Ok(OptLevel::None),
      "full" => Ok(OptLevel::Full),
      _ => Err(format!(
        "Unknown optimize level '{}', expected 'none' or 'full'",
        s
      )),
    }
  }
}

pub trait CodeGenerator {
  fn generate(&self) -> String;
}
