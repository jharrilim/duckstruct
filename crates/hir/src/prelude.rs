//! The prelude: types every program has without a `use`, written in duckstruct and lowered
//! into each program before its own code is checked (see docs/design/errors.md). A program
//! that defines an item of the same name (its own `Option`, say) keeps its own, and the
//! prelude's is hidden from it, though not from the modules it uses ([`Redefined`]).

use data_structures::{FxHashMap, FxHashSet};

use crate::stmt::{Stmt, TraitMethodSig};
use crate::ty::TypeExpr;
use crate::Database;

/// The prelude's source.
pub const PRELUDE: &str = r#"
enum Result<T, E> { Ok { value: T }, Err { error: E } }
enum Option<T> { Some { value: T }, None }
trait Error { f message(self): string; }

trait Search {
  f find(self, keep: f(_): boolean);
  f any(self, test: f(_): boolean);
  f all(self, test: f(_): boolean);
  f position(self, keep: f(_): boolean);
}
impl Search for array {
  f find(self, keep: f(_): boolean) =
    for x in self |Option::None| |acc, i| if keep(x) { break Option::Some { value: x } } else { acc }
  f any(self, test: f(_): boolean) = for x in self |false| |acc, i| if test(x) { break true } else { acc }
  f all(self, test: f(_): boolean) = for x in self |true| |acc, i| if test(x) { acc } else { break false }
  f position(self, keep: f(_): boolean) =
    for x in self |Option::None| |acc, i| if keep(x) { break Option::Some { value: i } } else { acc }
}

struct TextError { at: number, byte: number }
impl Error for TextError {
  f message(self) = "not UTF-8: the character at byte " + self.at + " (" + self.byte + ") isn't valid"
}
trait ToText { f to_text(self); }
impl ToText for bytes {
  f to_text(self) = {
    let at = self.__text_error_at()
    if at < 0 { Result::Ok { value: self.to_text_lossy() } } else { Result::Err { error: TextError { at, byte: self[at] } } }
  }
}

trait Replace { f replace(self, from: string, to: string); }
impl Replace for string {
  f replace(self, from: string, to: string): string =
    if from != "" { self.split(from).join(to) }
    else if self.length() == 0 { to }
    else { to + self.chars().join(to) + to }
}
trait ToNumber { f to_number(self); }
impl ToNumber for string {
  f to_number(self) =
    if self.__is_decimal() { Option::Some { value: self.__to_number() } } else { Option::None }
}

// The rest of the string toolkit (docs/design/string-toolkit.md), over the built-in methods.
// Positions and widths count characters, as theirs do.
trait Parts {
  f words(self);
  f lines(self);
}
impl Parts for string {
  // The pieces between runs of whitespace (`trim`'s six characters), none empty.
  f words(self): [string] = {
    let spaced = self.replace("\t", " ").replace("\n", " ").replace("\r", " ")
      .replace([11].to_bytes().to_text_lossy(), " ").replace([12].to_bytes().to_text_lossy(), " ")
    for piece in spaced.split(" ") |[]| |words| if piece.length() == 0 { words } else { words.push(piece) }
  }
  // Split at each `\n` or `\r\n`, with no empty last line after a final line break.
  f lines(self): [string] =
    if self.length() == 0 { [] }
    else {
      let parts = self.split("\n")
      let ended = if self.ends_with("\n") { parts.slice(0, parts.length() - 1) } else { parts }
      for line in ended |[]| |lines| lines.push(if line.ends_with("\r") { line.slice(0, line.length() - 1) } else { line })
    }
}

// The methods that give an `Option`, apart, so that a program's own `Option` hides only them.
trait Strip {
  f strip_prefix(self, t: string);
  f strip_suffix(self, t: string);
}
impl Strip for string {
  // Without `t` at the start, or `None` when it doesn't start with it.
  f strip_prefix(self, t: string) =
    if self.starts_with(t) { Option::Some { value: self.slice(t.length()) } } else { Option::None }
  // Without `t` at the end, or `None` when it doesn't end with it.
  f strip_suffix(self, t: string) =
    if self.ends_with(t) { Option::Some { value: self.slice(0, self.length() - t.length()) } } else { Option::None }
}

trait Find {
  f last_index_of(self, t: string);
  f count(self, t: string);
  f replace_first(self, from: string, to: string);
}
impl Find for string {
  // Where the last `t` starts, or -1; the length for `""`.
  f last_index_of(self, t: string): i32 =
    if t.length() == 0 { self.length() }
    else {
      let parts = self.split(t)
      if parts.length() < 2 { 0 - 1 } else { self.length() - parts[parts.length() - 1].length() - t.length() }
    }
  // How many `t`s, not overlapping; 0 for `""`.
  f count(self, t: string): i32 = if t.length() == 0 { 0 } else { self.split(t).length() - 1 }
  // With the first `from` as `to` (`to` in front, for `""`).
  f replace_first(self, from: string, to: string): string = {
    let at = self.index_of(from)
    if at < 0 { self } else { self.slice(0, at) + to + self.slice(at + from.length()) }
  }
}

trait IgnoringCase {
  f starts_with_ignoring_case(self, t: string);
  f ends_with_ignoring_case(self, t: string);
  f equals_ignoring_case(self, t: string);
}
impl IgnoringCase for string {
  f starts_with_ignoring_case(self, t: string): boolean = self.to_lowercase().starts_with(t.to_lowercase())
  f ends_with_ignoring_case(self, t: string): boolean = self.to_lowercase().ends_with(t.to_lowercase())
  f equals_ignoring_case(self, t: string): boolean = self.to_lowercase() == t.to_lowercase()
}

trait Shape {
  f trim_matches(self, chars: string);
  f pad_start(self, width: number, fill: string = " ");
  f pad_end(self, width: number, fill: string = " ");
  f truncate(self, width: number);
  f is_empty(self);
}
impl Shape for string {
  // Without any of the characters of `chars` at either end.
  f trim_matches(self, chars: string): string = {
    let cs = self.chars()
    let n = cs.length()
    let start = for i in 0..n |n| |at| if chars.contains(cs[i]) { at } else { break i }
    let end = for k in 0..(n - start) |start| |at| if chars.contains(cs[n - 1 - k]) { at } else { break n - k }
    self.slice(start, end)
  }
  // Filled to `width` characters at the start with `fill`, repeated and cut to fit.
  f pad_start(self, width: number, fill: string): string = {
    let need = width - self.length()
    if need < 1 || fill.length() == 0 { self } else { fill.repeat(need / fill.length() + 1).slice(0, need) + self }
  }
  // Filled to `width` characters at the end.
  f pad_end(self, width: number, fill: string): string = {
    let need = width - self.length()
    if need < 1 || fill.length() == 0 { self } else { self + fill.repeat(need / fill.length() + 1).slice(0, need) }
  }
  // The first `width` characters.
  f truncate(self, width: number): string = self.slice(0, width)
  f is_empty(self): boolean = self.length() == 0
}

trait CodePoint { f code(self); }
impl CodePoint for string {
  // The first character's code point, or -1 for `""`.
  f code(self): i32 = __code_of(self)
}
// The character with code point `n`, or U+FFFD for a number that isn't one.
f from_code(n: number): string =
  if n >= 0 && n <= 1114111 && (n < 55296 || n > 57343) && n % 1 == 0 { __from_code(n) }
  else { __from_code(65533) }

trait Digits {
  f to_fixed(self, places: number);
  f to_hex(self);
}
impl Digits for number {
  // With `places` digits after the point (0 to 100), rounded half to even at an exact tie;
  // `NaN` and the infinities as `print` writes them, and `-0` as `0`.
  f to_fixed(self, places: number): string =
    if self - self != 0 { "${self}" } else if self == 0 { __fixed(0, places) } else { __fixed(self, places) }
  // Rounded toward zero, in lowercase hex, with `-` before a negative one.
  f to_hex(self): string =
    if self - self != 0 { "${self}" } else if self <= 0 - 1 { "-" + __hex_of(0 - self) } else { __hex_of(self) }
}
// `n`, not below 0, rounded down, in hex.
f __hex_of(n: number): string = {
  let whole = n - n % 1
  let d = whole % 16
  let digit = "0123456789abcdef".slice(d, d + 1)
  if whole < 16 { digit } else { __hex_of((whole - d) / 16) + digit }
}

trait Get {
  f get(self, i: number);
}
impl Get for array {
  f get(self, i: number) = {
    // Any number: one that isn't a whole position in the array has no element.
    let at = i as i32
    if at as f64 == i as f64 && at >= 0 && at < self.length() { Option::Some { value: self[at] } } else { Option::None }
  }
}

trait Sequence {
  f slice(self, start: number, end: number = 2147483647);
  f reverse(self);
  f contains(self, x);
}
impl Sequence for array {
  f slice(self, start: number, end: number) = {
    // Any number, rounded toward zero (`NaN` is 0) and kept within the array.
    let count = self.length()
    let start = start as i32
    let end = end as i32
    let from = if start >= count { count } else if start > 0 { start } else { 0 }
    let to = if end >= count { count } else if end > 0 { end } else { 0 }
    for i in from..to { self[i] }
  }
  f reverse(self) = {
    let count = self.length()
    for i in 0..count { self[count - 1 - i] }
  }
  f contains(self, x) = for y in self |false| |acc| if y == x { break true } else { acc }
}

trait Sort {
  f sort(self, descending: boolean = false);
  f sort_by(self, key: f(_), descending: boolean = false);
}
impl Sort for array {
  f sort(self, descending: boolean) = for i in self.__order(descending) { self[i] }
  f sort_by(self, key: f(_), descending: boolean) =
    for i in (for x in self { key(x) }).__order(descending) { self[i] }
}

trait Lookup {
  f get(self, key);
}
impl Lookup for __ds_map {
  f get(self, key) = if self.has(key) { Option::Some { value: self[key] } } else { Option::None }
}
trait Update {
  f update(self, key, start, change);
}
impl Update for __ds_map {
  f update(self, key, start, change) =
    if self.has(key) {
      let value = self[key]
      self.__emptied(key).set(key, change(value))
    } else { self.set(key, change(start)) }
}

// Each element with what goes with it: its index, or the element of another array at it.
trait Pairs {
  f enumerate(self);
  f zip(self, other);
}
impl Pairs for array {
  f enumerate(self) = for i in 0..self.length() { (i, self[i]) }
  f zip(self, other) = {
    let n = if self.length() < other.length() { self.length() } else { other.length() }
    for i in 0..n { (self[i], other[i]) }
  }
}

trait Flatten {
  f flatten(self);
  f flat_map(self, each: f(_));
}
impl Flatten for array {
  f flatten(self) = for xs in self |[]| |acc| for x in xs |acc| |all| all.push(x)
  f flat_map(self, each: f(_)) = for x in self |[]| |acc| for y in each(x) |acc| |all| all.push(y)
}

// Elements gathered by a key: into groups, matched with another array's, or kept once. The
// keys are a map's, so they're those a map can have.
trait Grouping {
  f group_by(self, key: f(_));
  f join_by(self, other, key: f(_), other_key: f(_), combine: f(_, _));
  f distinct(self);
}
impl Grouping for array {
  f group_by(self, key: f(_)) = for x in self |[:]| |m| m.update(key(x), [], f(xs) = xs.push(x))
  // A hash join: `other` by its keys once, then each element looks its key up.
  f join_by(self, other, key: f(_), other_key: f(_), combine: f(_, _)) = {
    let index = for y in other |[:]| |m| m.update(other_key(y), [], f(ys) = ys.push(y))
    for x in self |[]| |out| for y in index.get_or(key(x), []) |out| |all| all.push(combine(x, y))
  }
  f distinct(self) = {
    let kept = for x in self |([:], [])| |acc| if acc.0.has(x) { acc } else { (acc.0.set(x, true), acc.1.push(x)) }
    kept.1
  }
}

// The element with the least or greatest key, ordered as `sort_by` orders them: the first of
// equal ones, and NaN after every number.
trait Extremes {
  f min_by(self, key: f(_));
  f max_by(self, key: f(_));
}
impl Extremes for array {
  f min_by(self, key: f(_)) =
    if self.length() == 0 { Option::None }
    else { Option::Some { value: self[(for x in self { key(x) }).__order(false)[0]] } }
  f max_by(self, key: f(_)) =
    if self.length() == 0 { Option::None }
    else { Option::Some { value: self[(for x in self { key(x) }).__order(true)[0]] } }
}

trait Edges {
  f first(self);
  f last(self);
}
impl Edges for array {
  f first(self) = if self.length() == 0 { Option::None } else { Option::Some { value: self[0] } }
  f last(self) = if self.length() == 0 { Option::None } else { Option::Some { value: self[self.length() - 1] } }
}

// How many elements pass a test, and the run of them at the start, or what's after it.
trait Runs {
  f count(self, test: f(_): boolean);
  f take_while(self, test: f(_): boolean);
  f skip_while(self, test: f(_): boolean);
}
impl Runs for array {
  f count(self, test: f(_): boolean) = for x in self |0| |n| if test(x) { n + 1 } else { n }
  f take_while(self, test: f(_): boolean) = for x in self |[]| |acc| if test(x) { acc.push(x) } else { break acc }
  f skip_while(self, test: f(_): boolean) = {
    let at = for x in self |self.length()| |acc, i| if test(x) { acc } else { break i }
    self.slice(at)
  }
}
// Runs of elements next to each other. `n` is rounded toward zero, as `slice`'s positions
// are; below 1 there are none. (It's kept to the length, so `i + size` can't overflow.)
trait Chunks {
  f chunks(self, n: number);
  f windows(self, n: number);
}
impl Chunks for array {
  f chunks(self, n: number) = {
    let count = self.length()
    let size = n as i32
    if size < 1 || count == 0 { [] } else {
      let size = if size > count { count } else { size }
      for i in 0..count where i % size == 0 { self.slice(i, i + size) }
    }
  }
  f windows(self, n: number) = {
    let count = self.length()
    let size = n as i32
    if size < 1 || size > count { [] } else { for i in 0..(count - size + 1) { self.slice(i, i + size) } }
  }
}
// A set: each value once, in the order it was added. Its elements are a map's keys, so a
// set holds what a map's keys can, and `==` ignores their order, as a map's does. Text and
// JSON show the elements alone (the backends know a `Set` by its `__elements`).
struct Set<T> { __elements: __ds_map<T, boolean> }
trait ToSet { f to_set(self); }
impl ToSet for array {
  f to_set(self) = Set { __elements: for x in self |[:]| |m| m.set(x, true) }
}
trait Members {
  f has(self, x);
  f add(self, x);
  f remove(self, x);
  f length(self);
  f to_array(self);
  f union(self, other);
  f intersect(self, other);
  f difference(self, other);
  f is_subset(self, other);
}
impl Members for Set {
  f has(self, x) = self.__elements.has(x)
  f add(self, x) = if self.__elements.has(x) { self } else { Set { __elements: self.__elements.set(x, true) } }
  f remove(self, x) = Set { __elements: self.__elements.remove(x) }
  f length(self) = self.__elements.length()
  f to_array(self) = self.__elements.keys()
  f union(self, other) = for x in other.to_array() |self| |s| s.add(x)
  f intersect(self, other) = Set { __elements: for x in self.to_array() |[:]| |m| if other.has(x) { m.set(x, true) } else { m } }
  f difference(self, other) = Set { __elements: for x in self.to_array() |[:]| |m| if other.has(x) { m } else { m.set(x, true) } }
  f is_subset(self, other) = self.to_array().all(f(x) = other.has(x))
}
"#;

/// The prelude's traits whose methods give others of its items: a program that hides one
/// of those can't use the trait, as it couldn't take apart what a method gives.
const USES: &[(&str, &[&str])] = &[
  ("Search", &["Option"]),
  ("Get", &["Option"]),
  ("Lookup", &["Option"]),
  ("ToNumber", &["Option"]),
  ("ToText", &["Result"]),
  ("Strip", &["Option"]),
  ("Extremes", &["Option"]),
  ("Edges", &["Option"]),
];

/// The names of the prelude's items, its modules' parts included.
pub(crate) const ITEMS: &[&str] = &[
  "Result",
  "Option",
  "Error",
  "Search",
  "TextError",
  "ToText",
  "Replace",
  "ToNumber",
  "Parts",
  "Strip",
  "Find",
  "IgnoringCase",
  "Shape",
  "CodePoint",
  "from_code",
  "Digits",
  "__hex_of",
  "Get",
  "Sequence",
  "Sort",
  "Lookup",
  "Update",
  "Pairs",
  "Flatten",
  "Grouping",
  "Extremes",
  "Edges",
  "Runs",
  "Chunks",
  "Set",
  "ToSet",
  "Members",
  "FileError",
  "NetError",
  "HttpError",
  "SqliteError",
  "ProcessError",
  "WebSocketError",
  "Pair",
];

/// The prelude's types (and its one trait without impls for built-in types) that a
/// program's own may stand in for, if it's declared the same. Any other item of the
/// program's hides the prelude's.
const REPLACEABLE: &[&str] = &["Result", "Option", "Error", "TextError", "Pair"];

/// What the name of a prelude item that the program's own hides starts with, as if it were
/// the item of a module. (Not `prelude/`, which the items of a `prelude.ds` start with.)
pub const HIDDEN_PRELUDE: &str = "__ds_prelude/";

/// What the program's own items of the prelude's names do to the prelude's.
#[derive(Debug, Default)]
pub(crate) struct Redefined {
  /// What each of the prelude's items that's hidden is called instead, as a module's item
  /// would be (`__ds_prelude/Option`, and `__ds_prelude/Option::Some`): the prelude's code and the
  /// modules' still mean it, and the program can't.
  pub hidden: FxHashMap<String, String>,
  /// The program's items declared as the prelude's are, which take their place.
  pub replaced: FxHashSet<String>,
  /// The program's own `Result` or `Option`, hiding the prelude's, that `?` and loops
  /// without a starting value work with in its code: it has their variants.
  pub usable: FxHashSet<String>,
}

impl Redefined {
  pub(crate) fn by(program: &ast::Root) -> Self {
    let mut own: Vec<(String, ast::Stmt)> = Vec::new();
    for stmt in program.stmts() {
      if let Some(name) = item_name(&stmt).filter(|n| ITEMS.contains(&n.as_str())) {
        own.push((name, stmt));
      }
    }
    let mut redefined = Self::default();
    if own.is_empty() {
      return redefined;
    }
    let source: String = std::iter::once(PRELUDE)
      .chain(MODULE_PRELUDES.iter().map(|(_, part)| *part))
      .collect();
    let Some(prelude) = ast::Root::cast(parser::parse(&source).syntax()) else {
      return redefined;
    };
    // (One defined twice is told about when the program is checked; the last counts.)
    let own: FxHashMap<String, Vec<Stmt>> = own
      .into_iter()
      .map(|(name, stmt)| (name, Database::default().lower_stmts(stmt)))
      .collect();
    for stmt in prelude.stmts() {
      let Some((name, own)) = item_name(&stmt).and_then(|n| own.get(&n).map(|own| (n, own))) else {
        continue;
      };
      let theirs = Database::default().lower_stmts(stmt);
      if REPLACEABLE.contains(&name.as_str()) && declared_the_same(own, &theirs) {
        redefined.replaced.insert(name);
        continue;
      }
      if has_the_variants(&name, own) {
        redefined.usable.insert(name.clone());
      }
      redefined.hide(&name);
      for variant in theirs.iter().filter_map(struct_name) {
        redefined.hide(variant);
      }
    }
    redefined
  }

  fn hide(&mut self, name: &str) {
    self
      .hidden
      .insert(name.to_string(), format!("{HIDDEN_PRELUDE}{name}"));
  }

  /// What keeps the program from using the prelude's trait named `name` (as it's called in
  /// the program): its own item of that name, or of one the trait's methods give.
  pub(crate) fn keeps_from(&self, name: &str) -> Option<&str> {
    let trait_name = crate::link::own_name(name);
    // `Error`'s method is there whatever the program's own `Error` is: an error of the
    // prelude's or a module's has a message.
    if trait_name == "Error" {
      return None;
    }
    let is_hidden = |n: &&str| self.hidden.contains_key(*n);
    ITEMS
      .iter()
      .copied()
      .find(|n| *n == trait_name && is_hidden(n))
      .or_else(|| {
        USES
          .iter()
          .filter(|(item, _)| *item == trait_name)
          .flat_map(|(_, uses)| uses.iter().copied())
          .find(is_hidden)
      })
  }
}

/// The name a top-level statement of a program's defines (an enum's own).
fn item_name(stmt: &ast::Stmt) -> Option<String> {
  let name = match stmt {
    ast::Stmt::EnumDef(def) => def.name(),
    ast::Stmt::StructDef(def) => def.name(),
    ast::Stmt::TraitDef(def) => def.name(),
    ast::Stmt::VariableDef(def) => def.name(),
    ast::Stmt::FunctionDef(def) => def.name(),
    _ => None,
  };
  name.map(|n| n.text().to_string())
}

fn struct_name(stmt: &Stmt) -> Option<&str> {
  match stmt {
    Stmt::StructDef { name, .. } => Some(name),
    _ => None,
  }
}

/// Whether the statements a declaration of the program's is lowered to declare the same as
/// `theirs`, the prelude's: the same variants and fields, whatever its type parameters are
/// called, or the same methods.
fn declared_the_same(own: &[Stmt], theirs: &[Stmt]) -> bool {
  own.len() == theirs.len()
    && own.iter().zip(theirs).all(|pair| match pair {
      (
        Stmt::StructDef {
          name,
          type_params,
          fields,
          ..
        },
        Stmt::StructDef {
          name: their_name,
          type_params: their_params,
          fields: their_fields,
          ..
        },
      ) => {
        name == their_name
          && type_params.len() == their_params.len()
          && fields.len() == their_fields.len()
          && fields.iter().zip(their_fields).all(|(f, t)| {
            f.name == t.name
              && f.default.is_none()
              && match (&f.ty, &t.ty) {
                (
                  TypeExpr::Named { path, args, .. },
                  TypeExpr::Named {
                    path: their_path, ..
                  },
                ) => {
                  let place = |params: &[String], path: &[String]| {
                    params.iter().position(|p| path == std::slice::from_ref(p))
                  };
                  let (ours, theirs) = (place(type_params, path), place(their_params, their_path));
                  args.is_empty() && ours == theirs && (ours.is_some() || path == their_path)
                }
                _ => false,
              }
          })
      }
      (Stmt::TraitDef { methods, .. }, Stmt::TraitDef { .. }) => is_errors(methods),
      _ => false,
    })
}

/// Whether `methods` are what the prelude's `Error` requires: `f message(self): string`,
/// with or without its type.
fn is_errors(methods: &[TraitMethodSig]) -> bool {
  matches!(methods, [m] if m.name == "message"
  && m.params == ["self"]
  && match &m.ret {
    None => true,
    Some(TypeExpr::Named { path, .. }) => path == &["string"],
    Some(_) => false,
  })
}

/// Whether the program's `name`, lowered to `own`, has the variants of the prelude's
/// `Result` or `Option` with the fields the compiler reads and makes.
fn has_the_variants(name: &str, own: &[Stmt]) -> bool {
  let variants: &[(&str, &[&str])] = match name {
    "Result" => &[("Result::Ok", &["value"]), ("Result::Err", &["error"])],
    "Option" => &[("Option::Some", &["value"]), ("Option::None", &[])],
    _ => return false,
  };
  own.len() == variants.len()
    && variants.iter().all(|(variant, needs)| {
      own.iter().any(|stmt| {
        matches!(stmt, Stmt::StructDef { name, fields, .. }
          if name == variant && fields.iter().map(|f| f.name.as_str()).eq(needs.iter().copied()))
      })
    })
}

/// What a program that uses the `file` module has too (as has the module): why a file
/// couldn't be read or written.
pub const FILE_PRELUDE: &str = r#"
enum FileError {
  NotFound { path: string },
  Denied { path: string },
  Exists { path: string },
  NotEmpty { path: string },
  NotFolder { path: string },
  IsFolder { path: string },
  Failed { path: string, code: string },
  NotText { path: string, at: number },
  Closed { path: string },
}
impl Error for FileError {
  f message(self) = match self {
    FileError::NotFound { path } => "file not found: " + path,
    FileError::Denied { path } => "permission denied: " + path,
    FileError::Exists { path } => "already exists: " + path,
    FileError::NotEmpty { path } => "folder isn't empty: " + path,
    FileError::NotFolder { path } => "not a folder: " + path,
    FileError::IsFolder { path } => "is a folder: " + path,
    FileError::Failed { path, code } => "couldn't use file: " + path + (if code.length() == 0 { "" } else { " (" + code + ")" }),
    FileError::NotText { path, at } => "not UTF-8 text: " + path + ", from byte " + at,
    FileError::Closed { path } => "the file is closed: " + path,
  }
}
"#;

/// The `net` module's part of the prelude: `NetError`, for programs that use the module.
pub const NET_PRELUDE: &str = r#"
enum NetError {
  InvalidAddress { address: string },
  NotFound { host: string },
  Refused { address: string },
  Unreachable { address: string },
  TimedOut { address: string },
  Reset { address: string },
  InUse { address: string },
  Denied { address: string },
  Closed,
  NotText { at: number },
  Untrusted { host: string, reason: string },
  Insecure { address: string, problem: string },
  Failed { address: string, code: string },
}
impl Error for NetError {
  f message(self) = match self {
    NetError::InvalidAddress { address } => "not an address: " + address,
    NetError::NotFound { host } => "no such host: " + host,
    NetError::Refused { address } => "connection refused by " + address,
    NetError::Unreachable { address } => "can't reach " + address,
    NetError::TimedOut { address } => "timed out waiting for " + address,
    NetError::Reset { address } => "connection reset by " + address,
    NetError::InUse { address } => "address already in use: " + address,
    NetError::Denied { address } => "not allowed to use " + address,
    NetError::Closed => "the socket is closed",
    NetError::NotText { at } => "not UTF-8 text, from byte " + at,
    NetError::Untrusted { host, reason } => "can't trust " + host + ": " + reason,
    NetError::Insecure { address, problem } => "no secure connection to " + address + ": " + problem,
    NetError::Failed { address, code } => "network error " + code + " with " + address,
  }
}
"#;

/// The `http` module's part of the prelude, after `net`'s: `HttpError`, why a `Client` got no
/// response.
pub const HTTP_PRELUDE: &str = r#"
enum HttpError {
  Network { error: NetError },
  InvalidUrl { url: string },
  InvalidRequest { problem: string },
  BadResponse { url: string, problem: string },
  TooLarge { url: string },
  TooManyRedirects { url: string },
  File { error: FileError },
}
impl Error for HttpError {
  f message(self) = match self {
    HttpError::Network { error } => error.message(),
    HttpError::InvalidUrl { url } => "not an http:// or https:// URL: " + url,
    HttpError::InvalidRequest { problem } => problem,
    HttpError::BadResponse { url, problem } => "bad response from " + url + ": " + problem,
    HttpError::TooLarge { url } => "the response is too large: " + url,
    HttpError::TooManyRedirects { url } => "too many redirects, the last from " + url,
    HttpError::File { error } => error.message(),
  }
}
"#;

/// The `sqlite` module's part of the prelude: `SqliteError`, for programs that use the
/// module.
pub const SQLITE_PRELUDE: &str = r#"
enum SqliteError {
  Failed { code: number, message: string },
  TooLarge { column: string },
  Mismatch { column: string, expected: string, found: string },
  Closed,
}
impl Error for SqliteError {
  f message(self) = match self {
    SqliteError::Failed { code, message } => message,
    SqliteError::TooLarge { column } => "column " + column + ": an integer too large for a number",
    SqliteError::Mismatch { column, expected, found } => "column " + column + ": expected " + expected + ", found " + found,
    SqliteError::Closed => "the database is closed",
  }
}
"#;

/// The `os` module's part of the prelude: `ProcessError`, why a program couldn't be run.
pub const OS_PRELUDE: &str = r#"
enum ProcessError {
  NotFound { program: string },
  Denied { program: string },
  NoFolder { path: string },
  NotText { program: string, at: number },
  Closed { program: string },
  Failed { program: string, code: string },
}
impl Error for ProcessError {
  f message(self) = match self {
    ProcessError::NotFound { program } => "no such program: " + program,
    ProcessError::Denied { program } => "not allowed to run " + program,
    ProcessError::NoFolder { path } => "not a folder to run in: " + path,
    ProcessError::NotText { program, at } => "not UTF-8 text from " + program + ", from byte " + at,
    ProcessError::Closed { program } => "can't use " + program + ": it's closed, or that isn't a pipe",
    ProcessError::Failed { program, code } => "couldn't run " + program + ": " + code,
  }
}
"#;

/// The `websocket` module's part of the prelude: `WebSocketError`, for programs that use the
/// module.
pub const WEBSOCKET_PRELUDE: &str = r#"
enum WebSocketError {
  InvalidUrl { url: string },
  Refused { url: string, problem: string },
  Network { error: NetError },
  BadMessage { url: string, problem: string },
  Dropped { url: string },
  Finished { url: string },
}
impl Error for WebSocketError {
  f message(self) = match self {
    WebSocketError::InvalidUrl { url } => "not a ws:// or wss:// URL: " + url,
    WebSocketError::Refused { url, problem } => "no WebSocket at " + url + ": " + problem,
    WebSocketError::Network { error } => error.message(),
    WebSocketError::BadMessage { url, problem } => "bad message from " + url + ": " + problem,
    WebSocketError::Dropped { url } => "the connection to " + url + " ended without being closed",
    WebSocketError::Finished { url } => "the WebSocket to " + url + " is closed",
  }
}
"#;

/// The `url` module's part of the prelude: `Pair`, a query's or a header's name and value,
/// which `http` and `mime` give too (each declares it the same, so it's this one).
pub const URL_PRELUDE: &str = r#"
struct Pair { name: string, value: string }
"#;

/// The parts of the prelude a standard library module adds to the programs that use it
/// (and to the module itself): each module's name, and its part.
pub const MODULE_PRELUDES: &[(&str, &str)] = &[
  ("file", FILE_PRELUDE),
  ("net", NET_PRELUDE),
  ("http", HTTP_PRELUDE),
  ("sqlite", SQLITE_PRELUDE),
  ("os", OS_PRELUDE),
  ("websocket", WEBSOCKET_PRELUDE),
  ("url", URL_PRELUDE),
];

#[cfg(test)]
mod tests {
  use super::*;

  fn redefined(program: &str) -> Redefined {
    Redefined::by(&ast::Root::cast(parser::parse(program).syntax()).expect("a root"))
  }

  #[test]
  fn items_are_all_the_preludes() {
    let source: String = std::iter::once(PRELUDE)
      .chain(MODULE_PRELUDES.iter().map(|(_, part)| *part))
      .collect();
    let root = ast::Root::cast(parser::parse(&source).syntax()).expect("a root");
    let names: Vec<String> = root.stmts().filter_map(|s| item_name(&s)).collect();
    assert_eq!(names, ITEMS);
  }

  #[test]
  fn one_declared_the_same_replaces_the_preludes() {
    let same = redefined(
      "enum Option<A> { Some { value: A }, None }\nenum Result<T, E> { Ok { value: T }, Err { error: E } }\nstruct TextError { at: number, byte: number }\ntrait Error { f message(self); }",
    );
    assert!(same.hidden.is_empty(), "{same:?}");
    assert_eq!(same.replaced.len(), 4);
  }

  #[test]
  fn any_other_hides_it() {
    for (program, usable) in [
      ("enum Option { Some { value: number }, None }", true),
      (
        "enum Result<T> { Ok { value: T }, Err { error: string } }",
        true,
      ),
      (
        "enum Result<T, E> { Ok { value: E }, Err { error: T } }",
        true,
      ),
      ("enum Option<T> { Some { value: T }, None, Maybe }", false),
      ("enum Option<T> { Some { it: T }, None }", false),
      ("struct Result { home: number, away: number }", false),
      ("let Option = 1", false),
      ("f Result(n) = n", false),
    ] {
      let own = redefined(program);
      assert!(own.replaced.is_empty(), "{program}: {own:?}");
      assert!(own.hidden.len() == 3, "{program}: {own:?}");
      assert_eq!(!own.usable.is_empty(), usable, "{program}: {own:?}");
    }
    assert_eq!(
      redefined("enum Option { A }").hidden["Option::Some"],
      "__ds_prelude/Option::Some"
    );
  }

  #[test]
  fn a_trait_is_out_of_reach_when_what_it_gives_is() {
    let own = redefined("enum Option { A }\nstruct Replace { a: number }");
    assert_eq!(own.keeps_from("Get"), Some("Option"));
    assert_eq!(own.keeps_from("__ds_prelude/Replace"), Some("Replace"));
    assert_eq!(own.keeps_from("ToText"), None);
    assert_eq!(
      redefined("struct Error {}").keeps_from("__ds_prelude/Error"),
      None
    );
  }
}
