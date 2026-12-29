//! `ds bench --against <name>`: a file's benchmarks as they were saved, and as they are.
//!
//! Both programs are started, and take turns: one waits while the other takes a sample. A machine
//! has spells of a tenth of a second or so when it's a lot slower, so what's looked at is how long
//! one took against the other in samples next to each other. And the same program can be a third
//! quicker from one start to the next, so each benchmark is started many times over.

use std::collections::HashMap;
use std::path::Path;
use std::time::{Duration, Instant};

use serde_json::json;

use super::super::runner::{paint, say_failed, Failure, Paired, Stopped, GREEN, RED};
use super::{follow, summary, time, Options, Went, NAME};

// How many of each, and what's called a change, are from comparing programs with themselves: see
// docs/design/bench.md.

/// How many times the two programs are started for each benchmark.
const STARTS: usize = 16;
/// How many of them there are at least, when a benchmark takes long.
const LEAST: usize = 8;
/// How many samples each takes, each time.
const SAMPLES: usize = 5;
/// How long a benchmark may take before it has fewer of both.
const LONG: Duration = Duration::from_secs(10);
/// The least change that's called one, as a part of the time before.
const CHANGE: f64 = 0.05;
/// How many of the starts have to agree on which way it went.
const AGREE: f64 = 0.75;

/// The samples of one start, each how long a round took before and after, in ns.
type Start = Vec<(f64, f64)>;

/// A benchmark by its name, and how many of that name came before it.
type Key = (String, usize);

/// What the benchmarks of `program` are, with their numbers, or how finding out failed.
fn list(program: &Path, options: &Options) -> Result<Result<Vec<(Key, usize)>, Failure>, String> {
  let mut all = Vec::new();
  let mut seen: HashMap<String, usize> = HashMap::new();
  let limit = Duration::from_secs(options.timeout);
  let stopped = Paired::start(program, None)?.follow(limit, |event| {
    let Some((number, name)) = event
      .strip_prefix("name ")
      .and_then(|rest| rest.split_once(' '))
    else {
      return;
    };
    let before = seen.entry(name.to_string()).or_default();
    let key = (name.to_string(), *before);
    *before += 1;
    if let Ok(number) = number.parse() {
      all.push((key, number));
    }
  })?;
  if let Stopped::Ended(ran) = stopped {
    if let Some(failure) = ran.failure {
      return Ok(Err(failure));
    }
  }
  let only = options.only.as_deref().unwrap_or_default();
  all.retain(|((name, _), _)| name.contains(only));
  Ok(Ok(all))
}

/// What came of the two programs' turns at a benchmark.
enum Turns {
  Taken(Vec<Start>),
  FailedBefore,
  Failed(Failure),
}

/// Has the benchmark of the numbers `ones` in the programs `before` and `after` take turns.
fn take_turns(programs: [&Path; 2], ones: [usize; 2], options: &Options) -> Result<Turns, String> {
  let limit = Duration::from_secs(options.timeout);
  let started = Instant::now();
  let mut starts: Vec<Start> = Vec::new();
  for start in 0..STARTS {
    if start >= LEAST && started.elapsed() > LONG {
      break;
    }
    let mut running = Vec::new();
    // The first runs until it waits, and only then is the second started.
    for side in [0, 1] {
      let mut program = Paired::start(programs[side], Some(ones[side]))?;
      let mut timing = None;
      let stopped = program.follow(limit, |event| {
        follow(&mut timing, event);
      })?;
      if let Some(failed) = failed(stopped, side) {
        return Ok(failed);
      }
      running.push((program, timing));
    }
    let mut samples = Vec::new();
    for sample in 0..SAMPLES {
      if sample > 0 && started.elapsed() > LONG * (start as u32 + 1) / STARTS as u32 {
        break;
      }
      let mut took = [0.0; 2];
      // Neither is always the first of the two.
      let first = (start + sample) % 2;
      for side in [first, 1 - first] {
        let (program, timing) = &mut running[side];
        program.go(true);
        let stopped = program.follow(limit, |event| {
          follow(timing, event);
        })?;
        if let Some(failed) = failed(stopped, side) {
          return Ok(failed);
        }
        let last = timing.as_ref().and_then(|t| t.samples.last());
        took[side] = *last.ok_or("a benchmark took its turn without saying how long it was")?;
      }
      samples.push((took[0], took[1]));
    }
    starts.push(samples);
    for (side, (program, _)) in running.iter_mut().enumerate() {
      program.go(false);
      let stopped = program.follow(limit, |_| {})?;
      if let Some(failed) = failed(stopped, side) {
        return Ok(failed);
      }
    }
  }
  Ok(Turns::Taken(starts))
}

/// What it comes to that the program before (0) or after (1) `stopped`, if it failed.
fn failed(stopped: Stopped, side: usize) -> Option<Turns> {
  match stopped {
    Stopped::Waiting => None,
    Stopped::Ended(ran) => ran.failure.map(|failure| match side {
      0 => Turns::FailedBefore,
      _ => Turns::Failed(failure),
    }),
  }
}

/// What came of a benchmark's turns: how long a round took before and after, in ns, and the change
/// if there is one, as a part of the time before (`-0.5` for half as long).
#[derive(Debug, PartialEq)]
struct Verdict {
  before: f64,
  after: f64,
  change: Option<f64>,
}

/// What `starts` say. A program can be quicker or slower for as long as one start lasts, so that's
/// what has to agree, and not the samples.
fn verdict(starts: &[Start]) -> Verdict {
  let all = |side: fn(&(f64, f64)) -> f64| {
    let all: Vec<f64> = starts.iter().flatten().map(side).collect();
    summary(&all).median
  };
  let (before, after) = (all(|s| s.0), all(|s| s.1));
  let changes: Vec<f64> = starts
    .iter()
    .map(|start| {
      let each: Vec<f64> = start.iter().map(|(b, a)| a / b - 1.0).collect();
      summary(&each).median
    })
    .collect();
  let change = summary(&changes).median;
  let agree = changes.iter().filter(|c| **c * change > 0.0).count();
  let agree = agree as f64 >= changes.len() as f64 * AGREE;
  // (Under 1 ns there's no work whose time could change.)
  let is_one = change.abs() > CHANGE && agree && before.max(after) >= 1.0;
  Verdict {
    before,
    after,
    change: is_one.then_some(change),
  }
}

/// Runs the benchmarks of `file` as they were in the program `before`, and as they are in `after`,
/// in turns, adding what came of each to `went`.
pub(super) fn run(
  file: &Path,
  before: &Path,
  after: &Path,
  options: &Options,
  went: &mut Went,
) -> Result<(), String> {
  let file = file.display().to_string();
  let name = options.against.as_deref().unwrap_or_default();
  let say = |line: String| {
    if !options.json {
      println!("{line}");
    }
  };
  let fail = |failure: Failure, went: &mut Went| {
    if !options.json {
      say_failed(&failure);
    }
    went.failed += 1;
    let failed = json!({ "file": file, "name": failure.name, "output": failure.output });
    went.failures.push(failed);
  };
  let new = match list(after, options)? {
    Ok(new) => new,
    Err(failure) => {
      fail(failure, went);
      return Ok(());
    }
  };
  let old = list(before, options)?.map_err(|failure| {
    format!(
      "the benchmarks of {file} saved as `{name}` don't run: {}\n{}",
      failure.name, failure.output
    )
  })?;
  let numbers: HashMap<&Key, usize> = old.iter().map(|(key, number)| (key, *number)).collect();
  for (key, number) in &new {
    let Some(was) = numbers.get(key) else {
      say(format!("  {:<NAME$}  (isn't in `{name}`)", key.0));
      let only = json!({ "file": file, "name": key.0, "in": "after" });
      went.unmatched.push(only);
      continue;
    };
    let starts = match take_turns([before, after], [*was, *number], options)? {
      Turns::Taken(starts) => starts,
      Turns::Failed(failure) => {
        fail(failure, went);
        continue;
      }
      Turns::FailedBefore => {
        say(format!("  {:<NAME$}  (fails in `{name}`)", key.0));
        let only = json!({ "file": file, "name": key.0, "in": "after" });
        went.unmatched.push(only);
        continue;
      }
    };
    let verdict = verdict(&starts);
    say(line(&key.0, &verdict));
    went.timed += 1;
    let of = |side: fn(&(f64, f64)) -> f64| -> Vec<Vec<f64>> {
      let each = starts.iter().map(|start| start.iter().map(side).collect());
      each.collect()
    };
    went.benchmarks.push(json!({
      "file": file,
      "name": key.0,
      "before": of(|s| s.0),
      "after": of(|s| s.1),
      "change": verdict.change,
    }));
  }
  for (key, _) in &old {
    if !new.iter().any(|(k, _)| k == key) {
      say(format!("  {:<NAME$}  (only in `{name}`)", key.0));
      let only = json!({ "file": file, "name": key.0, "in": "before" });
      went.unmatched.push(only);
    }
  }
  Ok(())
}

/// `  sort five                      12.9 ns → 6.93 ns      46% less time`
fn line(name: &str, verdict: &Verdict) -> String {
  let (before, after) = (time(verdict.before), time(verdict.after));
  let change = match verdict.change {
    None => "no change seen".to_string(),
    Some(c) if c < 0.0 => paint(&format!("{:.0}% less time", -c * 100.0), GREEN),
    Some(c) => paint(&format!("{:.0}% more time", c * 100.0), RED),
  };
  format!("  {name:<NAME$}  {before:>10} → {after:<10}   {change}")
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn a_change_is_one_when_most_starts_agree() {
    let change = |before: f64, afters: &[f64]| {
      let starts: Vec<Start> = afters.iter().map(|a| vec![(before, *a); 5]).collect();
      verdict(&starts).change
    };
    let is = |change: Option<f64>, wanted: f64| (change.unwrap() - wanted).abs() < 1e-9;
    assert!(is(change(10.0, &[5.0; 16]), -0.5));
    assert!(is(change(10.0, &[20.0; 16]), 1.0));
    // Too little of one.
    assert_eq!(change(100.0, &[104.0; 16]), None);
    // Four starts of sixteen went the other way, and then five.
    let mut afters = [12.0; 16];
    afters[3..7].fill(9.0);
    assert!(is(change(10.0, &afters), 0.2));
    afters[7] = 9.0;
    assert_eq!(change(10.0, &afters), None);
    // About nothing, twice as long.
    assert_eq!(change(0.3, &[0.6; 16]), None);
  }

  #[test]
  fn a_slow_spell_falls_on_both() {
    // The machine is three times as slow for half of the samples.
    let start = vec![(10.0, 8.0), (30.0, 24.0), (30.0, 24.0), (10.0, 8.0)];
    let change = verdict(&vec![start; 16]).change.unwrap();
    assert!((change + 0.2).abs() < 1e-9, "{}", change);
  }

  #[test]
  fn a_change_is_said_in_words() {
    let said = |before, after, change| {
      let line = line(
        "a",
        &Verdict {
          before,
          after,
          change,
        },
      );
      line.trim_start()[1..].trim_start().to_string()
    };
    assert_eq!(
      said(12.9, 6.93, Some(-0.463)),
      "12.9 ns → 6.93 ns      46% less time"
    );
    assert_eq!(
      said(900.0, 1800.0, Some(1.0)),
      "900 ns → 1.80 µs      100% more time"
    );
    assert_eq!(
      said(0.3, 0.3, None),
      "under 1 ns → under 1 ns   no change seen"
    );
  }
}
