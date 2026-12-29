//! `bench` command: times the benchmarks in a project's files (docs/design/bench.md).
//!
//! Each file with benchmarks is built as a native program of its own, which times them in turn
//! (`crates/std/ds/bench.ds`) and says how long each sample took. What's made of the samples is
//! worked out here.

use std::path::{Path, PathBuf};
use std::time::Instant;

use ast::stmt::Stmt;
use compile::manifest::{Backend, Profile};
use compile::{Compiler, TargetLang};
use serde_json::{json, Value};

use super::run::project_around;
use super::runner::{self, files, go_through, paint, say_failed, Turns, RED};

pub struct Options {
  pub path: Option<PathBuf>,
  /// The benchmarks of every project in the workspace.
  pub workspace: bool,
  /// What to build them for: release, unless `--dev`.
  pub profile: Profile,
  /// Run only the benchmarks whose names have this in them.
  pub only: Option<String>,
  /// Write every sample, as JSON.
  pub json: bool,
  /// How long a sample may take, in seconds.
  pub timeout: u64,
}

/// A benchmark that was timed, or is being.
struct Timed {
  name: String,
  /// How many rounds each sample is of.
  rounds: u64,
  /// How long a round took in each sample, in ns.
  samples: Vec<f64>,
}

/// How long a round takes, from many samples, in ns.
struct Summary {
  median: f64,
  min: f64,
  /// Half the distance between the quartiles, as a percentage of the median.
  spread: f64,
}

/// How wide a benchmark's name is written, so that the times line up.
const NAME: usize = 28;
/// A spread, in percent, over which the machine was doing something else.
const BUSY: f64 = 10.0;

#[derive(Default)]
struct Went {
  timed: usize,
  failed: usize,
  /// What `--json` writes of each.
  benchmarks: Vec<Value>,
  failures: Vec<Value>,
}

/// Times the benchmarks, saying how long each takes. The status to exit with: 1 if any failed, or
/// a file with benchmarks didn't compile.
pub fn run(options: Options) -> i32 {
  if !cfg!(feature = "llvm") {
    super::compile::report("`ds bench` needs a `ds` built with LLVM, for a native program");
    return 1;
  }
  let files = match files(options.path.as_deref(), options.workspace) {
    Ok(files) => files,
    Err(err) => {
      super::compile::report(&err);
      return 1;
    }
  };
  let started = Instant::now();
  let mut went = Went::default();
  let mut broken = 0;
  let mut found = false;
  for file in &files {
    let Ok(source) = std::fs::read_to_string(file) else {
      continue;
    };
    if !runner::has(&source, "bench ", |stmt| matches!(stmt, Stmt::Bench(_))) {
      continue;
    }
    found = true;
    if let Err(err) = run_file(file, &options, &mut went) {
      broken += 1;
      super::compile::report(&err);
    }
  }
  let status = i32::from(went.failed > 0 || broken > 0);
  if options.json {
    println!(
      "{}",
      json!({ "benchmarks": went.benchmarks, "failed": went.failures })
    );
    return status;
  }
  if !found {
    println!(
      "No benchmarks found. Write one in any file: bench \"sorts\" {{ hidden([3, 1, 2]).sort() }}"
    );
    return 0;
  }
  let of = match &options.only {
    Some(text) => format!(" with \"{}\" in their names", text),
    None => String::new(),
  };
  let mut parts = vec![format!("{} timed", went.timed)];
  if went.failed > 0 {
    parts.push(paint(&format!("{} failed", went.failed), RED));
  }
  if broken > 0 {
    let files = if broken == 1 { "file" } else { "files" };
    parts.push(paint(&format!("{} {} didn't compile", broken, files), RED));
  }
  println!(
    "\n{}{} ({:.1} s)",
    parts.join(", "),
    of,
    started.elapsed().as_secs_f64()
  );
  status
}

/// Times the benchmarks of `file`, adding what came of each to `went`.
fn run_file(file: &Path, options: &Options, went: &mut Went) -> Result<(), String> {
  let root = project_around(file);
  let purpose = super::run::purpose("bench", options.profile, false);
  let dir = compile::run_dir(file, root.as_deref(), &purpose)?;
  // Native, whatever the project is built for: JavaScript is for a page.
  let program = Compiler::new()
    .reusing_builds()
    .with_profile(options.profile)
    .compile_benchmarks(file.to_path_buf(), root, TargetLang::Llvm, &dir)?;
  if !options.json {
    println!("{}", file.display());
  }
  let turns = Turns {
    program: &program,
    backend: Backend::Llvm,
    benchmarks: true,
    only: options.only.as_deref(),
    timeout: options.timeout,
  };
  let shown = file.display().to_string();
  let mut timing: Option<Timed> = None;
  let mut done = Vec::new();
  let mut failures = Vec::new();
  go_through(
    &turns,
    |event| {
      let Some(timed) = follow(&mut timing, event) else {
        return;
      };
      if !options.json {
        println!("{}", line(&timed.name, &summary(&timed.samples)));
      }
      done.push(json!({
        "file": shown,
        "name": timed.name,
        "rounds": timed.rounds,
        "ns": timed.samples,
      }));
    },
    |ran| {
      if let Some(failure) = &ran.failure {
        if !options.json {
          say_failed(failure);
        }
        failures.push(json!({ "file": shown, "name": failure.name, "output": failure.output }));
      }
    },
  )?;
  went.timed += done.len();
  went.failed += failures.len();
  went.benchmarks.extend(done);
  went.failures.extend(failures);
  Ok(())
}

/// Takes in a line of the program's about the benchmark it's `timing`, giving that when it's done.
fn follow(timing: &mut Option<Timed>, event: &str) -> Option<Timed> {
  let (what, rest) = event.split_once(' ').unwrap_or((event, ""));
  match what {
    "start" => {
      let name = rest.split_once(' ').map_or("", |(_, name)| name);
      *timing = Some(Timed {
        name: name.to_string(),
        rounds: 0,
        samples: Vec::new(),
      });
    }
    "sample" => {
      let (rounds, ms) = rest.split_once(' ')?;
      let (rounds, ms): (u64, f64) = (rounds.parse().ok()?, ms.parse().ok()?);
      let timed = timing.as_mut()?;
      timed.rounds = rounds;
      timed.samples.push(ms * 1e6 / rounds as f64);
    }
    "end" => return timing.take().filter(|timed| !timed.samples.is_empty()),
    _ => {}
  }
  None
}

fn summary(samples: &[f64]) -> Summary {
  let mut sorted = samples.to_vec();
  sorted.sort_by(f64::total_cmp);
  // The value a part of the way through them, between two if it falls there.
  let at = |part: f64| {
    let place = part * (sorted.len() - 1) as f64;
    let (below, above) = (
      sorted[place.floor() as usize],
      sorted[place.ceil() as usize],
    );
    below + (above - below) * place.fract()
  };
  let median = at(0.5);
  Summary {
    median,
    min: sorted[0],
    spread: match median > 0.0 {
      true => (at(0.75) - at(0.25)) / 2.0 / median * 100.0,
      false => 0.0,
    },
  }
}

/// `  sort five                      11.6 ns   (min 11.4, ±2%)`
fn line(name: &str, summary: &Summary) -> String {
  let Summary {
    median,
    min,
    spread,
  } = summary;
  if *median < 1.0 {
    return format!("  {name:<NAME$}  {:>10}", "under 1 ns");
  }
  let (size, unit) = match *median {
    ns if ns < 1e3 => (1.0, "ns"),
    ns if ns < 1e6 => (1e3, "µs"),
    ns if ns < 1e9 => (1e6, "ms"),
    _ => (1e9, "s"),
  };
  let time = format!("{} {unit}", figures(median / size));
  let busy = match *spread > BUSY {
    true => ": the machine was busy",
    false => "",
  };
  format!(
    "  {name:<NAME$}  {time:>10}   (min {}, ±{spread:.0}%{busy})",
    figures(min / size)
  )
}

/// A number under 1000 to three figures or so: `1.23`, `12.3` and `123`.
fn figures(n: f64) -> String {
  let places = match n {
    n if n < 9.995 => 2,
    n if n < 99.95 => 1,
    _ => 0,
  };
  format!("{n:.places$}")
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn samples_are_summed_up() {
    let s = summary(&[14.0, 10.0, 11.0, 13.0, 12.0]);
    assert_eq!((s.median, s.min), (12.0, 10.0));
    assert!((s.spread - 100.0 / 12.0).abs() < 1e-9);
    assert_eq!(summary(&[1.0, 2.0]).median, 1.5);
    assert_eq!(summary(&[3.0]).spread, 0.0);
  }

  #[test]
  fn times_are_written_in_a_unit_that_fits() {
    let shown = |samples: &[f64]| line("a", &summary(samples)).trim()[1..].trim().to_string();
    assert_eq!(shown(&[0.31]), "under 1 ns");
    assert_eq!(shown(&[11.62, 11.4, 11.7]), "11.6 ns   (min 11.4, ±1%)");
    assert_eq!(shown(&[1234.0]), "1.23 µs   (min 1.23, ±0%)");
    assert_eq!(shown(&[250e6]), "250 ms   (min 250, ±0%)");
    assert_eq!(shown(&[3.5e9]), "3.50 s   (min 3.50, ±0%)");
    assert_eq!(
      shown(&[10.0, 20.0, 30.0]),
      "20.0 ns   (min 10.0, ±25%: the machine was busy)"
    );
  }

  #[test]
  fn a_benchmark_is_followed() {
    let mut timing = None;
    for event in [
      "group g",
      "start 3 g > two words",
      "sample 4 0.002",
      "sample 4 0.004",
    ] {
      assert!(follow(&mut timing, event).is_none());
    }
    let timed = follow(&mut timing, "end").unwrap();
    assert_eq!(timed.name, "g > two words");
    assert_eq!((timed.rounds, timed.samples), (4, vec![500.0, 1000.0]));
    // A group's own end, which has none.
    assert!(follow(&mut timing, "end").is_none());
  }
}
