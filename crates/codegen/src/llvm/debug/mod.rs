//! DWARF debug info: line tables, so that debuggers, profilers and backtraces can say
//! where in the source each function and each piece of it is written (see
//! docs/design/debug-info.md).
//!
//! The checker notes which HIR expression each typed one came from, and so its file and
//! span (`TyCheck::written_at`). Lowering gives each MIR instruction the place of the
//! expression it's lowered for ([`Files::place`]), and emitting gives each LLVM instruction
//! that place as its location (`mir::emit`, then [`tidy`]).

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::rc::Rc;

use tycheck::places::{Lines, SourceFile};
use tycheck::TyCheck;

use super::mir::Place;

mod variables;

pub(crate) use variables::Variable;

/// A source file places are in.
struct Known {
  /// Its path, or for one that isn't a file, its path under the sources directory.
  path: PathBuf,
  /// Whether it's a file (the program's own, or one of its modules), not a standard library
  /// module or the prelude.
  on_disk: bool,
  text: Rc<str>,
  lines: Lines,
}

/// The source files met so far, numbered in the order they were met.
#[derive(Default)]
pub(crate) struct Files {
  by_file: HashMap<SourceFile, u32>,
  known: Vec<Known>,
}

impl Files {
  /// The place of byte `at` of `file`: its number, line and column. `None` if the file's
  /// text isn't known.
  pub(crate) fn place(&mut self, tycheck: &TyCheck, file: SourceFile, at: usize) -> Option<Place> {
    let number = match self.by_file.get(&file) {
      Some(n) => *n,
      None => {
        let (label, text) = tycheck.file_text(&file)?;
        let (path, on_disk) = match (&file, label.strip_prefix("std::")) {
          (SourceFile::Prelude, _) => (PathBuf::from("prelude.ds"), false),
          (SourceFile::Module(_), Some(name)) => {
            (Path::new("std").join(format!("{name}.ds")), false)
          }
          _ => (PathBuf::from(label), true),
        };
        let lines = Lines::new(&text);
        self.known.push(Known {
          path,
          on_disk,
          text,
          lines,
        });
        let n = self.known.len() as u32 - 1;
        self.by_file.insert(file, n);
        n
      }
    };
    let known = &self.known[number as usize];
    let (line, column) = known.lines.line_column(&known.text, at);
    Some(Place {
      file: number,
      line,
      column,
    })
  }

  /// File `number`'s label, as the program's messages have it (`src/main.ds`), if it's one
  /// of the program's own files.
  pub(crate) fn own_label(&self, number: u32) -> Option<String> {
    let known = self.known.get(number as usize)?;
    known
      .on_disk
      .then(|| known.path.to_string_lossy().into_owned())
  }

  /// The program's own file's number, if it has code.
  pub(crate) fn program(&self) -> Option<u32> {
    self.by_file.get(&SourceFile::Program).copied()
  }

  /// Each file's absolute path, by its number: those that aren't files are written under
  /// `sources` first.
  pub(crate) fn paths(&self, sources: &Path) -> Result<Vec<PathBuf>, String> {
    self
      .known
      .iter()
      .map(|known| {
        let path = Self::path_of(known, sources);
        if !known.on_disk {
          write_source(&path, &known.text)?;
        }
        Ok(path)
      })
      .collect()
  }

  /// Where `known` is: its own path, or under `sources`; absolute, as debug info has it.
  fn path_of(known: &Known, sources: &Path) -> PathBuf {
    let path = match known.on_disk {
      true => known.path.clone(),
      false => sources.join(&known.path),
    };
    std::path::absolute(&path).unwrap_or(path)
  }

  /// Each file's path as DWARF's line table spells it (its directory, `/`, its name), with
  /// what a backtrace calls it: the program's own files as its messages do (`src/main.ds`),
  /// and the standard library's by their place under `sources` (`std/json.ds`).
  pub(crate) fn labels(&self, sources: &Path) -> Vec<(String, String)> {
    self
      .known
      .iter()
      .map(|known| {
        let (name, directory) = split(&Self::path_of(known, sources));
        let label = known.path.to_string_lossy().into_owned();
        (format!("{}/{}", directory, name), label)
      })
      .collect()
  }
}

/// Writes `text` to `path`, unless it's there already.
fn write_source(path: &Path, text: &str) -> Result<(), String> {
  if std::fs::read_to_string(path).is_ok_and(|there| there == text) {
    return Ok(());
  }
  if let Some(dir) = path.parent() {
    std::fs::create_dir_all(dir).map_err(|e| format!("can't make {}: {e}", dir.display()))?;
  }
  std::fs::write(path, text).map_err(|e| format!("can't write {}: {e}", path.display()))
}

use inkwell::context::Context;
use inkwell::debug_info::{
  AsDIScope, DICompileUnit, DIFile, DIFlags, DIFlagsConstants, DILocation, DIScope, DISubprogram,
  DISubroutineType, DWARFEmissionKind, DWARFSourceLanguage, DebugInfoBuilder,
};
use inkwell::module::{FlagBehavior, Module};
use inkwell::values::{AsValueRef, FunctionValue};

/// Debug info being written into a module.
pub(crate) struct Emitting<'ctx> {
  builder: DebugInfoBuilder<'ctx>,
  unit: DICompileUnit<'ctx>,
  files: Vec<DIFile<'ctx>>,
  /// Every function's type: debuggers are told nothing of parameters yet.
  signature: DISubroutineType<'ctx>,
  optimized: bool,
  /// The functions described, by their LLVM names.
  described: RefCell<HashMap<String, Described<'ctx>>>,
  /// For code in a function written in another file than the function (an inlined part
  /// of the prelude, say): a scope in that file, by function and file.
  elsewhere: RefCell<HashMap<(usize, u32), DIScope<'ctx>>>,
  /// The types described, when variables are (`debug = "full"`).
  types: Option<variables::Types<'ctx>>,
}

impl Described<'_> {
  /// Where the function is written.
  pub(crate) fn at(&self) -> Place {
    self.at
  }
}

/// A function with debug info: its description, and where it's written.
#[derive(Clone, Copy)]
pub(crate) struct Described<'ctx> {
  subprogram: DISubprogram<'ctx>,
  at: Place,
  /// Its number, in the order they were described.
  number: usize,
}

use std::cell::RefCell;

impl<'ctx> Emitting<'ctx> {
  /// Starts writing debug info into `module` for code in `files` (by number, as places
  /// have them), the program's own, `main`, if it has code.
  pub(crate) fn new(
    context: &'ctx Context,
    module: &Module<'ctx>,
    files: &[PathBuf],
    main: Option<u32>,
    optimized: bool,
    variables: Option<inkwell::targets::TargetData>,
  ) -> Self {
    let i32_t = context.i32_type();
    module.add_basic_value_flag(
      "Debug Info Version",
      FlagBehavior::Warning,
      i32_t.const_int(inkwell::debug_info::debug_metadata_version() as u64, false),
    );
    // (Version 4: version 5 brings a name index gdb ignores, with a warning each time.)
    module.add_basic_value_flag(
      "Dwarf Version",
      FlagBehavior::Warning,
      i32_t.const_int(4, false),
    );
    let unit = main.map_or(0, |n| n as usize);
    let (name, directory) = split(
      files
        .get(unit)
        .map_or(Path::new("main.ds"), PathBuf::as_path),
    );
    let (builder, unit) = module.create_debug_info_builder(
      true,
      // (DWARF has no code for duckstruct: C is the closest that debuggers all know.)
      DWARFSourceLanguage::C,
      &name,
      &directory,
      "duckstruct",
      optimized,
      "",
      0,
      "",
      // (Not `LineTablesOnly`, which describes only the functions inlined somewhere, so
      // that the others go by their LLVM names. There are no variables or types to add.)
      DWARFEmissionKind::Full,
      0,
      false,
      false,
      "",
      "",
    );
    let files = files
      .iter()
      .map(|path| {
        let (name, directory) = split(path);
        builder.create_file(&name, &directory)
      })
      .collect::<Vec<_>>();
    let signature = builder.create_subroutine_type(unit.get_file(), None, &[], DIFlags::PUBLIC);
    Emitting {
      builder,
      unit,
      files,
      signature,
      optimized,
      described: RefCell::new(HashMap::new()),
      elsewhere: RefCell::new(HashMap::new()),
      types: variables.map(variables::Types::new),
    }
  }

  /// Says that `function` is called `name` in the source and written at `at`.
  pub(crate) fn describe(
    &self,
    function: FunctionValue<'ctx>,
    name: &str,
    at: Place,
  ) -> Described<'ctx> {
    let linkage = function.get_name().to_string_lossy().into_owned();
    // (Without its linkage name, which debuggers would show for C in place of its name.)
    let subprogram = self.builder.create_function(
      self.unit.as_debug_info_scope(),
      name,
      Some(name),
      self.files[at.file as usize],
      at.line,
      self.signature,
      true,
      true,
      at.line,
      DIFlags::PUBLIC,
      self.optimized,
    );
    function.set_subprogram(subprogram);
    let mut all = self.described.borrow_mut();
    let described = Described {
      subprogram,
      at,
      number: all.len(),
    };
    all.insert(linkage, described);
    described
  }

  /// The location of code at `at` in the function `subprogram` describes.
  pub(crate) fn location(
    &self,
    context: &'ctx Context,
    function: &Described<'ctx>,
    at: Place,
  ) -> DILocation<'ctx> {
    let subprogram = function.subprogram;
    let scope = if at.file == function.at.file {
      subprogram.as_debug_info_scope()
    } else {
      *self
        .elsewhere
        .borrow_mut()
        .entry((function.number, at.file))
        .or_insert_with(|| {
          self
            .builder
            .create_lexical_block(
              subprogram.as_debug_info_scope(),
              self.files[at.file as usize],
              at.line,
              at.column,
            )
            .as_debug_info_scope()
        })
    };
    self
      .builder
      .create_debug_location(context, at.line, at.column, scope, None)
  }

  /// Declares that `slot` holds `variable`, at the end of `block`.
  pub(crate) fn declare(
    &self,
    slot: inkwell::values::PointerValue<'ctx>,
    variable: inkwell::debug_info::DILocalVariable<'ctx>,
    location: DILocation<'ctx>,
    block: inkwell::basic_block::BasicBlock<'ctx>,
  ) {
    use inkwell::llvm_sys::debuginfo::LLVMDIBuilderInsertDeclareRecordAtEnd;
    let expression = self.builder.create_expression(Vec::new());
    // (Through the C API: inkwell's `insert_declare_at_end` takes the record it gives for
    // an instruction, which it isn't.)
    // SAFETY: the builder, slot, variable, expression, location and block are all of this
    // module and its context.
    unsafe {
      LLVMDIBuilderInsertDeclareRecordAtEnd(
        self.builder.as_mut_ptr(),
        slot.as_value_ref(),
        variable.as_mut_ptr(),
        expression.as_mut_ptr(),
        location.as_mut_ptr(),
        block.as_mut_ptr(),
      );
    }
  }

  /// Finishes the debug info: after this, no more is added.
  pub(crate) fn finish(self, module: &Module<'ctx>) {
    self.tidy(module);
    self.builder.finalize();
  }

  /// Makes every instruction's location agree with the function it's in. Code emitted outside
  /// a function's own instructions (the runtime's helpers, made as they're needed while the
  /// builder still has a location; a coroutine's set-up) can have one it shouldn't, or none
  /// where LLVM needs one (a call that can be inlined, in a function with debug info). So in
  /// a function without debug info, no instruction has a location, and in one with it, a
  /// call without one has the location before it, or the function's own. Other
  /// instructions may have none, as clang's stores of parameters don't, which keeps them
  /// before where a breakpoint at the function stops.
  fn tidy(&self, module: &Module<'ctx>) {
    use inkwell::llvm_sys::debuginfo::{LLVMInstructionGetDebugLoc, LLVMInstructionSetDebugLoc};
    for function in module.get_functions() {
      let name = function.get_name().to_string_lossy().into_owned();
      let Some(described) = self.described.borrow().get(&name).copied() else {
        for block in function.get_basic_block_iter() {
          let mut inst = block.get_first_instruction();
          while let Some(i) = inst {
            // SAFETY: `i` is an instruction of the module; a null location removes it.
            unsafe { LLVMInstructionSetDebugLoc(i.as_value_ref(), std::ptr::null_mut()) };
            inst = i.get_next_instruction();
          }
        }
        continue;
      };
      let context = function.get_type().get_context();
      let mut last = None;
      for block in function.get_basic_block_iter() {
        let mut inst = block.get_first_instruction();
        while let Some(i) = inst {
          // SAFETY: `i` is an instruction of the module, and locations are metadata of its
          // context.
          let at = unsafe { LLVMInstructionGetDebugLoc(i.as_value_ref()) };
          let call = i.get_opcode() == inkwell::values::InstructionOpcode::Call;
          if at.is_null() && call {
            let at = last.unwrap_or_else(|| {
              let scope = described.subprogram.as_debug_info_scope();
              self
                .builder
                .create_debug_location(context, described.at.line, 0, scope, None)
                .as_mut_ptr()
            });
            unsafe { LLVMInstructionSetDebugLoc(i.as_value_ref(), at) };
            last = Some(at);
          } else if !at.is_null() {
            last = Some(at);
          }
          inst = i.get_next_instruction();
        }
      }
    }
  }
}

/// The name a function is given in debug info, by its LLVM name and its source name: as it's
/// written, `json::parse` for a module's (`json/parse` in backtraces). A name with a space,
/// `a closure`, is no name a debugger can be given, so it's the LLVM name, as is the top
/// level's (`main`).
pub(crate) fn subprogram_name(llvm_name: &str, source: Option<&str>, is_main: bool) -> String {
  match source {
    Some(name) if !name.contains(' ') && !is_main => name.replace('/', "::"),
    _ => llvm_name.to_string(),
  }
}

/// A path's file name and directory, as DWARF has them.
fn split(path: &Path) -> (String, String) {
  let name = path
    .file_name()
    .map_or_else(String::new, |n| n.to_string_lossy().into_owned());
  let directory = path
    .parent()
    .map_or_else(String::new, |d| d.to_string_lossy().into_owned());
  (name, directory)
}
