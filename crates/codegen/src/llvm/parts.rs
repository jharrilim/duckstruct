//! Making an optimized program's object file in several parts at once.
//!
//! Turning optimized LLVM IR into machine code is over a third of LLVM's work on a program, and
//! nothing goes between functions in it: what was going to be inlined has been. So the module is
//! cut into runs of functions, in the order it has them, and each is compiled on a thread of its
//! own to an object file of its own. The code of each function is what it would have been.
//! See docs/design/optimized-builds.md.
//!
//! How many parts there are depends on the module alone (`count`), never on the machine, so the
//! same program is the same bytes wherever it's built. How many are made at once doesn't show.
//!
//! LLVM's data can't be used from two threads, so each part reads the whole module again from
//! its bitcode, and leaves out what isn't its own.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};

use inkwell::context::Context;
use inkwell::memory_buffer::MemoryBuffer;
use inkwell::module::{Linkage, Module};
use inkwell::passes::PassBuilderOptions;
use inkwell::targets::FileType;
use inkwell::values::FunctionValue;
use inkwell::GlobalVisibility;

use super::module::host_target_machine;
use crate::OptLevel;

/// About how many instructions a part has. Reading the module again is a cost of each part, so
/// it takes this much for one to be worth it.
const PART: usize = 10_000;

/// How many parts there can be of a quarter of that, as a small program has: most machines make this
/// many at once, and its bitcode is quick to read. (More than that of so few are slower.)
const FEW: usize = 4;

/// The most parts. With more, the largest function is what's waited for.
const MOST: usize = 8;

/// What a thread that runs LLVM has for a stack: what a program's first one does on Linux, and
/// much more than Rust gives others, as LLVM calls itself deeply on large functions.
const STACK: usize = 8 << 20;

/// How many parts to make a module of `instructions` in.
fn count(instructions: usize, part: usize) -> usize {
  let few = (instructions / (part / 4).max(1)).min(FEW);
  (instructions / part).max(few).clamp(1, MOST)
}

/// Which of `parts` parts each function goes in, by how many instructions each has: runs of them,
/// each part with about as many.
fn shares(sizes: &[usize], parts: usize) -> Vec<usize> {
  let total = sizes.iter().sum::<usize>().max(1);
  let mut before = 0;
  sizes
    .iter()
    .map(|size| {
      // By where its middle is, so that a large one doesn't always go with what's before it.
      let part = (before + size / 2) * parts / total;
      before += size;
      part.min(parts - 1)
    })
    .collect()
}

fn instructions(f: FunctionValue) -> usize {
  let blocks = f.get_basic_block_iter();
  blocks.map(|b| b.get_instructions().count()).sum()
}

fn defined<'ctx>(module: &Module<'ctx>) -> impl Iterator<Item = FunctionValue<'ctx>> {
  let functions = module.get_functions();
  functions.filter(|f| f.count_basic_blocks() > 0)
}

/// Writes `module`, optimized, as object files: the last to `path`, and those to link ahead of it,
/// beside it (`index.0.o`, ...). The last has to stay last: it has the function that marks where the
/// program's code ends, for backtraces. `None` for a module that's best made whole, which this
/// leaves as it was. `part` is about how many instructions to put in each (`None` for the usual).
///
/// The module's own functions and globals can be named from other objects after this, though not
/// from outside the program (`hidden`).
pub(crate) fn emit(
  module: &Module,
  path: &Path,
  part: Option<usize>,
) -> Result<Option<Vec<PathBuf>>, String> {
  let functions: Vec<FunctionValue> = defined(module).collect();
  let sizes: Vec<usize> = functions.iter().map(|f| instructions(*f)).collect();
  let parts = count(sizes.iter().sum(), part.unwrap_or(PART)).min(functions.len());
  if parts < 2 {
    return Ok(None);
  }
  let own = |linkage| matches!(linkage, Linkage::Internal | Linkage::Private);
  for f in &functions {
    if own(f.get_linkage()) {
      f.set_linkage(Linkage::External);
      f.as_global_value().set_visibility(GlobalVisibility::Hidden);
    }
  }
  for (i, g) in module.get_globals().enumerate() {
    if g.get_initializer().is_none() || !own(g.get_linkage()) {
      continue;
    }
    if g.get_name().is_empty() {
      g.set_name(&format!("ds_unnamed_{}", i));
    }
    // A constant is in each part that names it, and the linker keeps one. What changes is in
    // the first part alone.
    let shared = g.is_constant() && g.get_thread_local_mode().is_none();
    g.set_linkage(if shared {
      Linkage::LinkOnceODR
    } else {
      Linkage::External
    });
    g.set_visibility(GlobalVisibility::Hidden);
  }
  let part_of: HashMap<String, usize> = functions
    .iter()
    .map(|f| f.get_name().to_string_lossy().into_owned())
    .zip(shares(&sizes, parts))
    .collect();
  let mut paths: Vec<PathBuf> = (0..parts - 1)
    .map(|n| path.with_extension(format!("{}.o", n)))
    .collect();
  paths.push(path.to_path_buf());

  let bitcode = module.write_bitcode_to_memory();
  let bitcode = bitcode.as_slice();
  let next = AtomicUsize::new(0);
  let work = || -> Result<(), String> {
    loop {
      let n = next.fetch_add(1, Ordering::Relaxed);
      let Some(path) = paths.get(n) else {
        return Ok(());
      };
      emit_part(bitcode, n, &part_of, path)?;
    }
  };
  at_once(parts, work)?;
  paths.pop();
  Ok(Some(paths))
}

/// Runs `work` on as many threads as this machine has processors for, but no more than `most`, for it to
/// share out what there is to do.
pub(super) fn at_once(
  most: usize,
  work: impl Fn() -> Result<(), String> + Copy + Send,
) -> Result<(), String> {
  let threads = std::thread::available_parallelism()
    .map_or(1, |n| n.get())
    .min(most);
  std::thread::scope(|scope| {
    let running = (0..threads)
      .map(|_| {
        std::thread::Builder::new()
          .stack_size(STACK)
          .spawn_scoped(scope, work)
      })
      .collect::<Result<Vec<_>, _>>()
      .map_err(|e| format!("Failed to start a thread: {}", e))?;
    running.into_iter().try_for_each(|t| {
      t.join()
        .unwrap_or_else(|_| Err("a thread compiling stopped".to_string()))
    })
  })
}

/// Writes part `n` of the module whose bitcode this is to `path`.
fn emit_part(
  bitcode: &[u8],
  n: usize,
  part_of: &HashMap<String, usize>,
  path: &Path,
) -> Result<(), String> {
  let context = Context::create();
  let buffer = MemoryBuffer::create_from_memory_range_copy(bitcode, "part");
  let module = Module::parse_bitcode_from_buffer(&buffer, &context)
    .map_err(|e| format!("a part of the module doesn't read: {}", e.to_string_lossy()))?;
  // What another part has is only declared here. LLVM's word for "defined elsewhere, and this is what
  // it is" says so, and then a pass drops the "what it is".
  for f in defined(&module) {
    if part_of.get(f.get_name().to_string_lossy().as_ref()) != Some(&n) {
      f.set_linkage(Linkage::AvailableExternally);
    }
  }
  if n > 0 {
    for g in module.get_globals() {
      if g.get_initializer().is_some() && g.get_linkage() == Linkage::External {
        g.set_linkage(Linkage::AvailableExternally);
      }
    }
  }
  let machine = host_target_machine(OptLevel::Full)?;
  module
    .run_passes(
      "elim-avail-extern,globaldce",
      &machine,
      PassBuilderOptions::create(),
    )
    .map_err(|e| format!("LLVM couldn't cut the module: {}", e.to_string_lossy()))?;
  machine
    .write_to_file(&module, FileType::Object, path)
    .map_err(|e| format!("Failed to write object file: {}", e))
}

#[cfg(test)]
mod tests {
  use super::{count, shares, MOST};

  #[test]
  fn small_modules_are_one_part() {
    assert_eq!(count(0, 100), 1);
    assert_eq!(count(49, 100), 1);
    assert_eq!(count(50, 100), 2);
    assert_eq!(count(499, 100), 4);
    assert_eq!(count(500, 100), 5);
    assert_eq!(count(1_000_000, 100), MOST);
  }

  #[test]
  fn parts_are_runs_of_functions_about_as_large() {
    assert_eq!(shares(&[10; 6], 3), [0, 0, 1, 1, 2, 2]);
    // One that's larger than a part takes the place of several.
    assert_eq!(shares(&[10, 100, 10], 3), [0, 1, 2]);
    assert_eq!(shares(&[1, 1, 100], 2), [0, 0, 1]);
    assert_eq!(shares(&[0, 0], 2), [0, 0]);
  }
}
