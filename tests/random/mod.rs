//! Random programs, to find where what the checker works out when compiling differs from
//! what runs. Each has functions of one expression each, called twice with the same
//! values: written in the call, so the answer is worked out, and read from JSON, so it
//! isn't known until the program runs. Both must print the same.
//!
//! The programs are the same every time. To try others, and more:
//!
//! ```bash
//! DS_RANDOM_FROM=1000 DS_RANDOM_COUNT=500 cargo test --test programs random
//! ```

use super::*;

/// How many programs each run tries, unless `DS_RANDOM_COUNT` says.
const JAVASCRIPT_PROGRAMS: u64 = 60;
#[cfg(feature = "llvm")]
const NATIVE_PROGRAMS: u64 = 20;
/// How many functions each has.
const FUNCTIONS: usize = 20;

/// A repeatable source of choices (splitmix64).
struct Choices(u64);

impl Choices {
  fn below(&mut self, n: usize) -> usize {
    self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
    let mut z = self.0;
    z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    ((z ^ (z >> 31)) % n as u64) as usize
  }

  fn of<'a>(&mut self, options: &[&'a str]) -> &'a str {
    options[self.below(options.len())]
  }

  /// Whether something that happens `percent` of the time does.
  fn chance(&mut self, percent: usize) -> bool {
    self.below(100) < percent
  }
}

#[derive(Clone, Copy, PartialEq)]
enum Ty {
  Number,
  Text,
  Boolean,
  Numbers,
  Texts,
}
use Ty::*;

const TYPES: [Ty; 5] = [Number, Text, Boolean, Numbers, Texts];

/// Every function's parameters.
const PARAMETERS: [(&str, Ty); 8] = [
  ("n", Number),
  ("m", Number),
  ("s", Text),
  ("t", Text),
  ("a", Boolean),
  ("b", Boolean),
  ("xs", Numbers),
  ("ws", Texts),
];

/// What every program starts with, for the expressions to use.
const DEFINITIONS: &str = r#"struct P { x: number, y: string }
enum E { A { v: number }, B { w: string, k: boolean }, C }
trait Closes { f close(self): number; }
impl Closes for P { f close(self) = self.x }
trait Double { f double(self): number; }
impl Double for P { f double(self) = self.x * 2 - 1 }
trait Size { f size(self): number; }
impl Size for E {
  f size(self) = match self {
    E::A { v } => v,
    E::B { w, k } => if k { w.length() } else { 0 - 1 },
    E::C => 7,
  }
}
f point(x: number, y: string) = P { x: x + 1, y }
f choose(n: number, s: string): E =
  if n > 2 { E::A { v: n } } else if n > 0 { E::B { w: s, k: n == 1 } } else { E::C }
"#;

impl Ty {
  fn written(self) -> &'static str {
    match self {
      Number => "number",
      Text => "string",
      Boolean => "boolean",
      Numbers => "[number]",
      Texts => "[string]",
    }
  }

  /// `expression`, of this type, as text.
  fn shown(self, expression: &str) -> String {
    match self {
      Number | Text | Boolean => format!("\"<${{{expression}}}>\""),
      Numbers | Texts => format!("(for z in {expression} |\"[\"| |acc| acc + z + \";\")"),
    }
  }

  fn literal(self, c: &mut Choices) -> String {
    let options: &[&str] = match self {
      Number => &["0", "1", "2", "3", "7", "10", "0.5", "-1", "-4"],
      Text => &["\"\"", "\"a\"", "\"ab\"", "\"b,a\"", "\"é\"", "\"A b\""],
      Boolean => &["true", "false"],
      Numbers => &["[1]", "[3, 1, 2]", "[5, 5]"],
      Texts => &["[\"a\"]", "[\"b\", \"a\"]", "[\"\", \"x y\"]"],
    };
    c.of(options).to_string()
  }

  /// A value of this type, as both duckstruct and JSON write it.
  fn value(self, c: &mut Choices) -> String {
    let many = |c: &mut Choices, options: &[&str]| {
      let values: Vec<&str> = (0..c.below(4)).map(|_| c.of(options)).collect();
      format!("[{}]", values.join(", "))
    };
    match self {
      Number => c
        .of(&["0", "1", "2", "3", "-1", "2.5", "10", "-4"])
        .to_string(),
      Text => c
        .of(&[
          "\"\"", "\"a\"", "\"ab\"", "\"b,a\"", "\"é\"", "\"A b\"", "\" x \"",
        ])
        .to_string(),
      Boolean => c.of(&["true", "false"]).to_string(),
      Numbers => many(c, &["1", "2", "3", "0", "-1"]),
      Texts => many(c, &["\"a\"", "\"\"", "\"b c\"", "\"é\""]),
    }
  }
}

/// A `P`, with expressions up to `depth` deep.
fn point(c: &mut Choices, depth: usize) -> String {
  let (x, y) = (expression(c, Number, depth), expression(c, Text, depth));
  let made = format!("(P {{ x: {x}, y: {y} }})");
  match c.below(3) {
    0 => made,
    1 => format!("point({x}, {y})"),
    _ => format!(
      "(if {} {{ point({x}, {y}) }} else {{ {made} }})",
      expression(c, Boolean, depth)
    ),
  }
}

/// An `E`.
fn variant(c: &mut Choices, depth: usize) -> String {
  let mut x = |ty| expression(c, ty, depth);
  let (n, s, b) = (x(Number), x(Text), x(Boolean));
  match c.below(5) {
    0 => format!("(E::A {{ v: {n} }})"),
    1 => format!("(E::B {{ w: {s}, k: {b} }})"),
    2 => "(E::C)".to_string(),
    3 => format!("(if {b} {{ E::C }} else {{ E::A {{ v: {n} }} }})"),
    _ => format!("choose({n}, {s})"),
  }
}

/// An expression of type `ty`, with others up to `depth` deep in it. Every operation is in
/// brackets, so what's tested isn't how operators group as written, but that what they mean
/// is kept.
fn expression(c: &mut Choices, ty: Ty, depth: usize) -> String {
  if depth == 0 || c.chance(12) {
    if c.chance(25) {
      return ty.literal(c);
    }
    let names: Vec<&str> = PARAMETERS
      .iter()
      .filter(|(_, t)| *t == ty)
      .map(|(name, _)| *name)
      .collect();
    return c.of(&names).to_string();
  }
  let depth = depth - 1;
  macro_rules! x {
    ($ty:expr) => {
      expression(c, $ty, depth)
    };
  }
  // What gives a value of any type.
  if c.chance(35) {
    return match c.below(16) {
      0..=2 => format!(
        "(if {} {{ {} }} else {{ {} }})",
        x!(Boolean),
        x!(ty),
        x!(ty)
      ),
      3 => format!("{{ let q = {}; q }}", x!(ty)),
      4 => format!(
        "(match {} {{ 1 => {}, 3 => {}, _ => {} }})",
        x!(Number),
        x!(ty),
        x!(ty),
        x!(ty)
      ),
      5 => format!(
        "(match {} {{ \"a\" => {}, _ => {} }})",
        x!(Text),
        x!(ty),
        x!(ty)
      ),
      6 => format!(
        "(match {} {{ true => {}, false => {} }})",
        x!(Boolean),
        x!(ty),
        x!(ty)
      ),
      7 => format!(
        "(match {} {{ [] => {}, [n, ...xs] => {} }})",
        x!(Numbers),
        x!(ty),
        x!(ty)
      ),
      8 => {
        let of = variant(c, depth);
        format!(
          "(match {of} {{ E::A {{ v }} => {{ let n = v; {} }}, E::B {{ w, k }} => {{ let s = w; let a = k; {} }}, E::C => {} }})",
          x!(ty),
          x!(ty),
          x!(ty)
        )
      }
      9 => format!(
        "{{ let g = f(n: number, a: boolean) = {}; g({}, {}) }}",
        x!(ty),
        x!(Number),
        x!(Boolean)
      ),
      10 => {
        let of = point(c, depth);
        format!(
          "{{ let {{ x, y }} = {of}; let n = x; let t = y; {} }}",
          x!(ty)
        )
      }
      11 => format!(
        "(for m in {} |{}| |acc, i| if {} {{ break acc }} else {{ {} }})",
        x!(Numbers),
        x!(ty),
        x!(Boolean),
        x!(ty)
      ),
      12 => {
        let (one, other) = (point(c, depth), point(c, depth));
        format!(
          "(if {one} == {other} {{ {} }} else {{ {} }})",
          x!(ty),
          x!(ty)
        )
      }
      13 => {
        let of = variant(c, depth);
        format!("(if {of} is E::A {{ {} }} else {{ {} }})", x!(ty), x!(ty))
      }
      14 => {
        let of = point(c, depth);
        format!(
          "(with let p = {of} {{ let n = p.x; let s = p.y; {} }})",
          x!(ty)
        )
      }
      _ => {
        let (field, rest) = (x!(ty), x!(Number));
        format!("({{ p: {rest}, q: {{ r: {field} }} }}).q.r")
      }
    };
  }
  match ty {
    Number => match c.below(13) {
      0..=3 => {
        let op = c.of(&["+", "-", "*", "/", "%"]);
        format!("({} {op} {})", x!(Number), x!(Number))
      }
      4 => format!("(-({}))", x!(Number)),
      5 => format!("({}).length()", x!(Text)),
      6 => format!("({}).index_of({})", x!(Text), x!(Text)),
      7 => format!("({}).length()", x!(Numbers)),
      8 => format!("(for i in {} |{}| |acc| acc + i)", x!(Numbers), x!(Number)),
      9 => format!(
        "(match ({}).get({}) {{ Option::Some {{ value }} => value, Option::None => -9 }})",
        x!(Numbers),
        x!(Number)
      ),
      10 => format!("({}).x", point(c, depth)),
      11 => format!("({}).double()", point(c, depth)),
      _ => format!("({}).size()", variant(c, depth)),
    },
    Text => match c.below(11) {
      0 | 1 => {
        let other = if c.chance(50) { Text } else { Number };
        format!("({} + {})", x!(Text), x!(other))
      }
      2 => format!("({} + {})", x!(Number), x!(Text)),
      3 | 4 => {
        let mut text = String::new();
        for _ in 0..=c.below(3) {
          let part = [Number, Text, Boolean][c.below(3)];
          text += &format!("{}${{{}}}", c.of(&["-", " ", ""]), x!(part));
        }
        format!("\"{text}\"")
      }
      5 => format!("({}).to_uppercase()", x!(Text)),
      6 => format!("({}).slice({}, {})", x!(Text), x!(Number), x!(Number)),
      7 => format!("({}).replace({}, {})", x!(Text), x!(Text), x!(Text)),
      8 => format!("({}).join({})", x!(Texts), x!(Text)),
      9 => format!("({}).trim()", x!(Text)),
      _ => format!("({}).y", point(c, depth)),
    },
    Boolean => match c.below(10) {
      0 | 1 => {
        let op = c.of(&["&&", "||"]);
        format!("({} {op} {})", x!(Boolean), x!(Boolean))
      }
      2 | 3 => {
        let (of, op) = (TYPES[c.below(TYPES.len())], c.of(&["==", "!="]));
        format!("({} {op} {})", x!(of), x!(of))
      }
      4 => {
        let of = if c.chance(70) { Number } else { Text };
        let op = c.of(&["<", "<=", ">", ">="]);
        format!("({} {op} {})", x!(of), x!(of))
      }
      5 => format!("(!{})", x!(Boolean)),
      6 => {
        let method = c.of(&["contains", "starts_with", "ends_with"]);
        format!("({}).{method}({})", x!(Text), x!(Text))
      }
      7 => format!("({}).any(f(z: number) = z > {})", x!(Numbers), x!(Number)),
      _ => {
        let (one, other) = (variant(c, depth), variant(c, depth));
        format!("({one} == {other})")
      }
    },
    Numbers | Texts => {
      let element = if ty == Numbers { Number } else { Text };
      match c.below(if ty == Texts { 5 } else { 4 }) {
        0 => format!("[{}, {}]", x!(element), x!(element)),
        1 => format!("({} + {})", x!(ty), x!(ty)),
        2 => format!("({}).push({})", x!(ty), x!(element)),
        3 => format!("(for i in {} {{ {} }})", x!(ty), x!(element)),
        _ => format!("({}).split(\",\")", x!(Text)),
      }
    }
  }
}

/// The program numbered `seed`, and its functions.
fn generate(seed: u64) -> (Program, Vec<String>) {
  let mut c = Choices(seed);
  let parameters = PARAMETERS.map(|(name, ty)| format!("{name}: {}", ty.written()));
  let parameters = parameters.join(", ");
  let values = PARAMETERS.map(|(_, ty)| ty.value(&mut c));
  let mut functions = Vec::new();
  let (mut known, mut unknown) = (Vec::new(), Vec::new());
  for i in 0..FUNCTIONS {
    let ty = TYPES[c.below(TYPES.len())];
    let depth = 1 + c.below(3);
    let body = expression(&mut c, ty, depth);
    functions.push(format!("f e{i}({parameters}): {} = {body}", ty.written()));
    let print = |values: &[String]| {
      let call = format!("e{i}({})", values.join(", "));
      format!("print(\"{i} \" + {})", ty.shown(&call))
    };
    known.push(print(&values));
    unknown.push(print(&PARAMETERS.map(|(name, _)| format!("v.{name}"))));
  }
  let fields: Vec<String> = PARAMETERS
    .iter()
    .zip(&values)
    .map(|((name, _), value)| format!("\"{name}\": {value}"))
    .collect();
  let json = format!("{{{}}}", fields.join(", ")).replace('"', "\\\"");
  let source = format!(
    "// Random program {seed}.\nstruct In {{ {parameters} }}\n{DEFINITIONS}{}\n{}\nprint(\"--\")\nmatch In::decode(\"{json}\") {{\n  Result::Ok {{ value: v }} => {{\n    {}\n  }},\n  Result::Err {{ error }} => print(error.message()),\n}}\n",
    functions.join("\n"),
    known.join("\n"),
    unknown.join("\n    "),
  );
  let program = Program {
    name: format!("random_{seed}"),
    source,
    expected: String::new(),
    failure: None,
    backtrace: None,
    modules: Vec::new(),
  };
  (program, functions)
}

/// What's wrong with random program `seed`, run with `run_one`: each function whose two
/// answers differ, or that it doesn't compile or stops.
fn problems_of(
  seed: u64,
  run_one: impl Fn(&Program, &Path) -> Result<String, String>,
) -> Vec<String> {
  let mut problems = Vec::new();
  let (program, functions) = generate(seed);
  let dir = tempfile::tempdir().expect("temp dir");
  let output = match run_one(&program, dir.path()) {
    Ok(output) => output,
    Err(e) => {
      let saved = Path::new(env!("CARGO_TARGET_TMPDIR")).join(format!("random_{seed}.ds"));
      fs::write(&saved, &program.source).expect("saves the program");
      // The error, after any warnings.
      let e = e.split_at(e.find("error[").unwrap_or(0)).1;
      let e: String = e.chars().take(600).collect();
      problems.push(format!("program {seed} ({}): {e}", saved.display()));
      return problems;
    }
  };
  let Some((known, unknown)) = output.split_once("--\n") else {
    problems.push(format!("program {seed} printed:\n{output}"));
    return problems;
  };
  let (known, unknown): (Vec<_>, Vec<_>) = (known.lines().collect(), unknown.lines().collect());
  for (i, function) in functions.iter().enumerate() {
    if known.get(i).is_none() || known.get(i) != unknown.get(i) {
      let (worked_out, ran) = (known.get(i), unknown.get(i));
      problems.push(format!(
        "program {seed}: worked out {worked_out:?}, but ran {ran:?}\n  {function}\n  with {}",
        program
          .source
          .lines()
          .find(|l| l.starts_with("match In"))
          .unwrap_or_default()
      ));
    }
  }
  problems
}

/// Runs the programs with `run_one`, and fails with each function whose two answers
/// differ, and each program that doesn't compile or stops. Several run at once.
fn compare(count: u64, run_one: impl Fn(&Program, &Path) -> Result<String, String> + Sync) {
  let setting = |name: &str| std::env::var(name).ok().and_then(|v| v.parse::<u64>().ok());
  let from = setting("DS_RANDOM_FROM").unwrap_or(1);
  let count = setting("DS_RANDOM_COUNT").unwrap_or(count);
  let seeds: Vec<u64> = (from..from + count).collect();
  let problems: Vec<String> = parallel::map(&seeds, |&seed| problems_of(seed, &run_one))
    .into_iter()
    .flatten()
    .collect();
  assert!(
    problems.is_empty(),
    "{} problems in {count} random programs from {from}; the first:\n\n{}",
    problems.len(),
    problems
      .into_iter()
      .take(5)
      .collect::<Vec<_>>()
      .join("\n\n")
  );
}

#[test]
fn random_programs_javascript() {
  if !has_node() {
    return;
  }
  compare(JAVASCRIPT_PROGRAMS, run_js);
}

#[cfg(feature = "llvm")]
#[test]
fn random_programs_llvm() {
  compare(NATIVE_PROGRAMS, run_llvm);
}
