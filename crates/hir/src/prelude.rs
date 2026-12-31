//! The prelude: types every program has without a `use`, written in duckstruct and lowered
//! into each program before its own code is checked (see docs/design/errors.md). A program
//! that defines an item of the same name (its own `Option`, say) keeps its own, and the
//! prelude's is hidden from it, though not from the modules it uses ([`Redefined`]).

use data_structures::{FxHashMap, FxHashSet};

use crate::stmt::{Stmt, TraitMethodSig};
use crate::ty::{TypeExpr, HELD};
use crate::Database;

/// The prelude's source.
pub const PRELUDE: &str = include_str!("../ds/prelude/core.ds");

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
  ("Expect", &["Option"]),
  ("ChannelMethods", &["Option"]),
];

/// The names of the prelude's items, its modules' parts included.
pub(crate) const ITEMS: &[&str] = &[
  "Result",
  "Option",
  "Error",
  "Add",
  "Sub",
  "Mul",
  "Div",
  "Rem",
  "Neg",
  "Compare",
  "ToString",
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
  "Bits",
  "ToBytes",
  "__width",
  "__raw_bits",
  "__bytes_of",
  "ReadNumbers",
  "__read",
  "ReadManyNumbers",
  "__fits",
  "__hex_of",
  "Get",
  "Sequence",
  "Sort",
  "Lookup",
  "Update",
  "Change",
  "Pairs",
  "Flatten",
  "Grouping",
  "Extremes",
  "Edges",
  "Expect",
  "Runs",
  "Chunks",
  "Set",
  "ToSet",
  "Members",
  "ChannelMethods",
  "FileError",
  "NetError",
  "HttpError",
  "SqliteError",
  "ProcessError",
  "WebSocketError",
  "Pair",
  "BrowserError",
  "Ptr",
  "Buffer",
];

/// The prelude's types (and its traits without impls for built-in types) that a
/// program's own may stand in for, if it's declared the same. Any other item of the
/// program's hides the prelude's.
const REPLACEABLE: &[&str] = &[
  "Result",
  "Option",
  "Error",
  "TextError",
  "Pair",
  "Add",
  "Sub",
  "Mul",
  "Div",
  "Rem",
  "Neg",
  "Compare",
];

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
    let Some(prelude) = parsed(&source) else {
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
      // Its own functions (`impl Set { f of(..) }`), which are named `Set::of`.
      for stmt in prelude.stmts() {
        let ast::Stmt::ImplDef(def) = stmt else {
          continue;
        };
        if def.trait_name().is_some() || def.target_type().is_none_or(|t| t.text() != name) {
          continue;
        }
        for method in def.methods() {
          if let Some(f) = method.function_def().and_then(|f| f.name()) {
            redefined.hide(&format!("{}::{}", name, f.text()));
          }
        }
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
      (
        Stmt::TraitDef { name, methods, .. },
        Stmt::TraitDef {
          methods: theirs, ..
        },
      ) => match name.as_str() {
        "Error" => is_errors(methods),
        _ => is_operators(methods, theirs),
      },
      _ => false,
    })
}

/// Whether `methods` are what `theirs`, an operator's trait of the prelude's, requires: one with as
/// many parameters, and the type it gives if it says one.
fn is_operators(methods: &[TraitMethodSig], theirs: &[TraitMethodSig]) -> bool {
  let ret = |m: &TraitMethodSig| match &m.ret {
    Some(TypeExpr::Named { path, .. }) => Some(path.clone()),
    _ => None,
  };
  matches!((methods, theirs), ([own], [their])
  if own.name == their.name
    && own.params.first() == their.params.first()
    && own.params.len() == their.params.len()
    && own.param_types.iter().all(Option::is_none)
    && own.defaults.iter().all(Option::is_none)
    && own.ret.is_some() == their.ret.is_some()
    && ret(own) == ret(their))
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
    "Result" => &[("Result::Ok", &[HELD]), ("Result::Err", &[HELD])],
    "Option" => &[("Option::Some", &[HELD]), ("Option::None", &[])],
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
pub const FILE_PRELUDE: &str = include_str!("../ds/prelude/file.ds");

/// The `net` module's part of the prelude: `NetError`, for programs that use the module.
pub const NET_PRELUDE: &str = include_str!("../ds/prelude/net.ds");

/// The `http` module's part of the prelude, after `net`'s: `HttpError`, why a `Client` got no
/// response.
pub const HTTP_PRELUDE: &str = include_str!("../ds/prelude/http.ds");

/// The `sqlite` module's part of the prelude: `SqliteError`, for programs that use the
/// module.
pub const SQLITE_PRELUDE: &str = include_str!("../ds/prelude/sqlite.ds");

/// The `os` module's part of the prelude: `ProcessError`, why a program couldn't be run.
pub const OS_PRELUDE: &str = include_str!("../ds/prelude/os.ds");

/// The `websocket` module's part of the prelude: `WebSocketError`, for programs that use the
/// module.
pub const WEBSOCKET_PRELUDE: &str = include_str!("../ds/prelude/websocket.ds");

/// The `url` module's part of the prelude: `Pair`, a query's or a header's name and value,
/// which `http` and `mime` give too (each declares it the same, so it's this one).
pub const URL_PRELUDE: &str = include_str!("../ds/prelude/url.ds");

/// The part of the prelude for programs with an `extern` block: `Ptr`
/// (docs/design/ffi.md). It's added as if they used a module named `extern`.
pub const FFI_PRELUDE: &str = include_str!("../ds/prelude/ffi.ds");

/// The `browser` module's part of the prelude: `BrowserError`, why something the browser promised
/// didn't come.
pub const BROWSER_PRELUDE: &str = include_str!("../ds/prelude/browser.ds");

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
  ("browser", BROWSER_PRELUDE),
  ("extern", FFI_PRELUDE),
];

/// The names of the items in the part of the prelude that's `module`'s.
pub(crate) fn items_of(module: &str) -> Vec<String> {
  let part = MODULE_PRELUDES.iter().find(|(m, _)| *m == module);
  let root = part.and_then(|(_, part)| parsed(part));
  let stmts = root.iter().flat_map(|root| root.stmts());
  stmts.filter_map(|stmt| item_name(&stmt)).collect()
}

/// The syntax of `source`, some parts of the prelude, which is parsed once.
pub(crate) fn parsed(source: &str) -> Option<ast::Root> {
  use std::sync::{Mutex, PoisonError};
  static PARSED: Mutex<Vec<(String, parser::Parse)>> = Mutex::new(Vec::new());
  let mut all = PARSED.lock().unwrap_or_else(PoisonError::into_inner);
  let at = all
    .iter()
    .position(|(s, _)| s == source)
    .unwrap_or_else(|| {
      let parse = parser::parse(source);
      debug_assert!(
        parse.errors.is_empty(),
        "the prelude parses: {:?}",
        parse.errors
      );
      all.push((source.to_string(), parse));
      all.len() - 1
    });
  ast::Root::cast(all[at].1.syntax())
}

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
      "enum Option<A> { Some(A), None }\nenum Result<T, E> { Ok(T), Err(E) }\nstruct TextError { at: number, byte: number }\ntrait Error { f message(self); }",
    );
    assert!(same.hidden.is_empty(), "{same:?}");
    assert_eq!(same.replaced.len(), 4);
  }

  #[test]
  fn any_other_hides_it() {
    for (program, usable) in [
      ("enum Option { Some(number), None }", true),
      ("enum Result<T> { Ok(T), Err(string) }", true),
      ("enum Result<T, E> { Ok(E), Err(T) }", true),
      ("enum Option<T> { Some(T), None, Maybe }", false),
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
