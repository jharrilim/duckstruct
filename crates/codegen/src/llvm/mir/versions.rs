//! Three of each function that works on `simd`'s vectors, for processors that can do more at once than all can:
//!
//! ```text
//! fn f(xs, ys) -> f32:                   fn f(xs, ys) -> f32:
//!   ...                                    branch <has_wide 256> bb1 bb2
//!   v3: f32x8 = call g(v1, v2)           bb1:
//!   ...                                    branch <has_wide 512> bb3 bb4
//!                                        bb2:
//!                                          ret <call f.any(xs, ys)>
//!                                   ->   bb3:
//!                                          ret <call f.widest(xs, ys)>
//!                                        bb4:
//!                                          ret <call f.wide(xs, ys)>
//!
//!                                        fn f.any, f.wide, f.widest(xs, ys) -> f32:
//!                                          ...
//!                                          v3: f32x8 = call g(v1, v2)    (or g.wide, or g.widest)
//!                                          ...
//! ```
//!
//! What calls `f` calls it as before, and it picks. A vector of more than 128 bits is given to a function in the longest
//! registers that the function's processors have, so one for some processors can't be given or give one where another calls
//! it: it'd be looked for elsewhere, and LLVM says nothing. So:
//!
//! - each calls its own kind of any function that has versions;
//! - `g`, which is given or gives such a vector, doesn't pick. It stays as it is for what calls it from outside, and
//!   has others for the versions of what calls it. So does one with no vector in a loop, as picking takes longer than
//!   it'd save, and LLVM couldn't make it part of what calls it;
//! - one that gives such a vector to something there's only one of (it starts a task or a thread with it) has no versions;
//! - what the backend writes for itself (`ds_set_...`) is written again for each (`LlvmGenerator::code`), and
//!   `llvm::vectors::mixes_kinds` looks over the whole.
//!
//! What comes to a `dot4`, by itself or in what it calls, has one more: for processors with AVX2 and AVX-VNNI, which add up
//! products of bytes at once. It's picked where there's no AVX-512. It calls others of its kind where there are any, and
//! those for AVX2 where there aren't, which have vectors in the same registers.
//!
//! On ARM, that's all that has versions, as every processor has the same registers there: one for `dotprod`, and one for
//! `i8mm` (`.dot` and `.i8mm`, for `.wide` and `.widest`). What has no `dot4` is there once, and any kind calls it.
//!
//! The top level picks too, if it has a vector in a loop. Tasks don't: LLVM takes those apart, and what each part
//! would have to say for itself isn't worth it before something needs it.
//!
//! Run after the passes that change what a function does, so that they do it once, and before the ownership pass.

use std::collections::{HashMap, HashSet};

use super::effects::Loops;
use super::{Block, BlockId, Function, Inst, Kind, Op, Program};
use super::{Target, Terminator, ThreadOp, Var, VarInfo, VectorOp, Wide};
use crate::llvm::cpu::{MAY_HAVE_PRODUCTS, MAY_HAVE_WIDE};
use crate::llvm::LlvmGenerator;

/// What the name of the version for any processor ends with.
const ANY: &str = ".any";

/// What the name of the version for processors with `wide` ends with.
fn suffix(wide: Wide) -> &'static str {
  match wide {
    Wide::W256 => ".wide",
    Wide::W256Vnni => ".vnni",
    Wide::W512 => ".widest",
    Wide::Dot => ".dot",
    Wide::I8mm => ".i8mm",
  }
}

/// What the versions are for, besides any processor: each has what the one before it does.
const KINDS: [Wide; 2] = match MAY_HAVE_PRODUCTS {
  true => [Wide::Dot, Wide::I8mm],
  false => [Wide::W256, Wide::W512],
};

/// Whether `name` is of a version of the top level.
pub(super) fn is_top_level(name: &str) -> bool {
  let version = name.strip_prefix("main");
  let mut kinds = KINDS.into_iter().chain([Wide::W256Vnni]);
  version.is_some_and(|v| v == ANY || kinds.any(|k| v == suffix(k)))
}

/// Gives the names of the functions that only run where there's nothing wider, which needn't ask again.
pub(crate) fn make_versions(program: &mut Program, generator: &LlvmGenerator) -> HashSet<String> {
  let all = Versions::of(program, generator);
  if all.picked.is_empty() && !all.top_level {
    return HashSet::new();
  }
  let mut functions = std::mem::take(&mut program.functions);
  if all.top_level {
    let to_pick = picks(&program.main, all.products.contains(&program.main.name));
    functions.push(std::mem::replace(&mut program.main, to_pick));
  }
  let mut narrow = HashSet::new();
  for f in functions {
    let is_top = f.name == program.main.name;
    let picks_one = is_top || all.picked.contains(&f.name);
    if !picks_one && !all.given.contains(&f.name) {
      program.functions.push(f);
      continue;
    }
    // (What picks isn't in a backtrace by itself, beside what it went on with.)
    let source = match picks_one {
      true => program.source_names.remove(&f.name),
      false => program.source_names.get(&f.name).cloned(),
    };
    if picks_one && !is_top {
      program
        .functions
        .push(picks(&f, all.products.contains(&f.name)));
    }
    let vnni = (MAY_HAVE_WIDE && all.products.contains(&f.name)).then_some(Wide::W256Vnni);
    let kinds = [Some(KINDS[0]), vnni, Some(KINDS[1])];
    for wide in std::iter::once(None).chain(kinds.into_iter().flatten().map(Some)) {
      let mut one = f.clone();
      // (One that doesn't pick is still what's called from outside.)
      one.name.push_str(match wide {
        Some(wide) => suffix(wide),
        None if picks_one => ANY,
        None => "",
      });
      one.wide = wide;
      one.from_narrow = wide.is_some() && !all.called.contains(&f.name);
      all.call_own_kind(&mut one);
      if wide.is_none() && picks_one {
        narrow.insert(one.name.clone());
      }
      if let Some(source) = &source {
        program
          .source_names
          .insert(one.name.clone(), source.clone());
      }
      program.functions.push(one);
    }
  }
  narrow
}

struct Versions {
  /// The functions that pick which of their versions to go on with, and those that versions call and that don't.
  picked: HashSet<String>,
  given: HashSet<String>,
  top_level: bool,
  /// Those that others with versions call.
  called: HashSet<String>,
  /// Those with versions that come to a `dot4`.
  products: HashSet<String>,
}

impl Versions {
  fn of(program: &Program, generator: &LlvmGenerator) -> Versions {
    let by_name: HashMap<&str, &Function> = program
      .functions
      .iter()
      .map(|f| (f.name.as_str(), f))
      .collect();
    // Whether a function for wider processors that called it would have a vector elsewhere than it does.
    let differs = |f: &Function| match f.coroutine {
      _ if !MAY_HAVE_WIDE => false,
      true => f
        .params
        .iter()
        .any(|p| generator.holds_wide_vector(f.kind(*p))),
      false => {
        let mut params = f.params.iter();
        params.any(|p| generator.is_given_otherwise_to_wide(f.kind(*p)))
          || generator.holds_wide_vector(f.ret)
      }
    };
    let differs: HashSet<&str> = program
      .functions
      .iter()
      .filter(|f| differs(f))
      .map(|f| f.name.as_str())
      .collect();
    let calls = |f: &Function| -> Vec<String> {
      let insts = f.blocks.iter().flat_map(|b| &b.insts);
      let called = insts.filter_map(|i| match &i.op {
        Op::Call { func, .. } => Some(func.clone()),
        _ => None,
      });
      called.collect()
    };
    // Those that can't have any, for what they call.
    let mut without: HashSet<String> = HashSet::new();
    loop {
      let may = |f: &Function| {
        let starts = MAY_HAVE_WIDE && starts_with_vector(f, generator);
        !f.coroutine && !without.contains(&f.name) && !starts
      };
      // (Writing one as text is a number at a time, however wide the processor.)
      let works_on_vectors =
        |f: &Function| f.vars.iter().any(is_vector) && !f.name.starts_with("ds_text_");
      let mut picked: HashSet<String> = program
        .functions
        .iter()
        .filter(|f| may(f) && !differs.contains(f.name.as_str()) && loops_with_vector(f))
        .map(|f| f.name.clone())
        .collect();
      let mut top_level = may(&program.main) && loops_with_vector(&program.main);
      let mut given: HashSet<String> = HashSet::new();
      let mut called: HashSet<String> = HashSet::new();
      let mut cannot: HashSet<String> = HashSet::new();
      let mut left: Vec<&Function> = picked.iter().map(|f| by_name[f.as_str()]).collect();
      left.extend(top_level.then_some(&program.main));
      while let Some(f) = left.pop() {
        for name in calls(f) {
          if picked.contains(&name) {
            called.insert(name);
            continue;
          }
          let Some(callee) = by_name.get(name.as_str()).copied() else {
            continue;
          };
          let differs = differs.contains(name.as_str());
          if may(callee) && (differs || works_on_vectors(callee)) {
            called.insert(name.clone());
            if given.insert(name) {
              left.push(callee);
            }
          } else if differs {
            cannot.insert(f.name.clone());
          }
        }
      }
      if cannot.is_empty() {
        let versions = picked.iter().chain(&given);
        let mut with: Vec<&Function> = versions.map(|f| by_name[f.as_str()]).collect();
        with.extend(top_level.then_some(&program.main));
        let products = come_to_products(&with, calls);
        if !MAY_HAVE_WIDE {
          picked.retain(|f| products.contains(f));
          given.retain(|f| products.contains(f));
          top_level &= products.contains(&program.main.name);
        }
        return Versions {
          picked,
          given,
          top_level,
          called,
          products,
        };
      }
      without.extend(cannot);
    }
  }

  /// Has `f` call those for the processors that it's for.
  fn call_own_kind(&self, f: &mut Function) {
    for inst in f.blocks.iter_mut().flat_map(|b| &mut b.insts) {
      let Op::Call { func, .. } = &mut inst.op else {
        continue;
      };
      let own = match f.wide {
        Some(Wide::W256Vnni) if self.products.contains(func) => suffix(Wide::W256Vnni),
        Some(Wide::W256Vnni) if self.picked.contains(func) || self.given.contains(func) => {
          suffix(Wide::W256)
        }
        Some(wide) if self.picked.contains(func) || self.given.contains(func) => suffix(wide),
        None if self.picked.contains(func) => ANY,
        _ => continue,
      };
      func.push_str(own);
    }
  }
}

/// The names of those of `functions` that have a `dot4`, or call one of them that does.
fn come_to_products(
  functions: &[&Function],
  calls: impl Fn(&Function) -> Vec<String>,
) -> HashSet<String> {
  let has = |f: &&&Function| {
    let mut insts = f.blocks.iter().flat_map(|b| &b.insts);
    insts.any(|i| matches!(i.op, Op::Vector(VectorOp::Dot4, _)))
  };
  let mut found: HashSet<String> = functions
    .iter()
    .filter(has)
    .map(|f| f.name.clone())
    .collect();
  loop {
    let others = functions.iter().filter(|f| !found.contains(&f.name));
    let more: Vec<String> = others
      .filter(|f| calls(f).iter().any(|c| found.contains(c)))
      .map(|f| f.name.clone())
      .collect();
    if found.is_empty() || more.is_empty() {
      return found;
    }
    found.extend(more);
  }
}

fn is_vector(v: &VarInfo) -> bool {
  matches!(v.kind, Kind::Vector(..))
}

/// Whether it gives a thread or C something with a vector that would be given otherwise to a function for wider
/// processors.
fn starts_with_vector(f: &Function, generator: &LlvmGenerator) -> bool {
  let mut insts = f.blocks.iter().flat_map(|b| &b.insts);
  insts.any(|i| match &i.op {
    Op::Thread(ThreadOp::Start(..), args) => {
      let mut args = args.iter();
      args.any(|a| generator.holds_wide_vector(f.kind(*a)))
    }
    _ => false,
  })
}

/// Whether there's a vector in a loop of it.
fn loops_with_vector(f: &Function) -> bool {
  if !f.vars.iter().any(is_vector) {
    return false;
  }
  let loops = Loops::of(f);
  let has = |v: &Var| is_vector(&f.vars[v.0 as usize]);
  let mut blocks = f.blocks.iter().enumerate();
  blocks.any(|(b, block)| {
    let made = block.insts.iter().filter_map(|i| i.dest.as_ref());
    loops.around(b).is_some() && block.params.iter().chain(made).any(has)
  })
}

/// The function that goes on with the version of `f` for the processor it's on, which has one for AVX-VNNI if `products`.
fn picks(f: &Function, products: bool) -> Function {
  let given: Vec<Var> = (0..f.params.len() as u32).map(Var).collect();
  let mut vars: Vec<VarInfo> = f
    .params
    .iter()
    .map(|p| f.vars[p.0 as usize].clone())
    .collect();
  let mut var = |kind| {
    vars.push(VarInfo { kind, name: None });
    Var(vars.len() as u32 - 1)
  };
  let to = |b| Target {
    block: BlockId(b),
    args: Vec::new(),
  };
  let block = |dest, op, term| Block {
    params: Vec::new(),
    insts: vec![Inst {
      dest: Some(dest),
      op,
      at: None,
    }],
    term,
  };
  let mut asks = |wide, then, otherwise| {
    let has = var(Kind::Bool);
    let term = Terminator::Branch {
      cond: has,
      then: to(then),
      otherwise: to(otherwise),
    };
    block(has, Op::HasWide(wide), term)
  };
  // (AVX-VNNI is asked about last, as processors with AVX-512 mayn't have it.)
  let products = products && MAY_HAVE_WIDE;
  let [wide, widest] = KINDS;
  let narrower = if products { 6 } else { 4 };
  let mut blocks = vec![asks(wide, 1, 2), asks(widest, 3, narrower)];
  let last = products.then(|| asks(Wide::W256Vnni, 5, 4));
  let mut kinds = vec![ANY, suffix(widest), suffix(wide)];
  kinds.extend(products.then_some(suffix(Wide::W256Vnni)));
  for own in kinds {
    let gives = var(f.ret);
    let call = Op::Call {
      func: format!("{}{own}", f.name),
      args: given.clone(),
    };
    blocks.push(block(gives, call, Terminator::Ret(gives)));
  }
  blocks.extend(last);
  Function {
    name: f.name.clone(),
    params: given,
    ret: f.ret,
    vars,
    blocks,
    coroutine: false,
    // (Not somewhere to be, so nothing says it's there.)
    at: None,
    wide: None,
    from_narrow: false,
  }
}
