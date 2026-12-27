//! Standard library `browser` module (`use browser::{ document }`): what a page has
//! (docs/design/browser.md). JavaScript only: a native program has no page.
//!
//! All of it is declared in the module's `extern "js"` block, which tools/browser writes from the
//! W3C's definitions: there's nothing here to run, and what the declarations say is what's written
//! in the output.
//!
//! That's 1,000 types, with over 7,000 members, and a page uses a few of them. So a program's
//! `browser` is the part of it that its words can reach ([`excerpt`]): the types it names, and those
//! its members lead to, where a member whose name isn't a word of the program's can't be one it
//! uses. The files have each on a line of its own, so that finding them takes no parser.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::sync::OnceLock;

use crate::registry::{BackendSet, ModuleDescriptor};

/// A file for each specification, one after another: each is a block of its own.
const SOURCE: &str = include!("../browser/files.rs");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "browser",
  backends: BackendSet::JS,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};

const OPENS: &str = "pub extern \"js\" {\n";

/// Something `browser` declares: a type and its members, or a value.
struct Declared {
  name: &'static str,
  /// Its first line, or the only one.
  head: &'static str,
  /// The lines in its `{ }`, and whether they're the members of a type rather than the cases of
  /// a `match`.
  body: &'static str,
  has_members: bool,
}

fn declarations() -> &'static (Vec<Declared>, HashMap<&'static str, usize>) {
  static ALL: OnceLock<(Vec<Declared>, HashMap<&str, usize>)> = OnceLock::new();
  ALL.get_or_init(|| {
    let mut all = Vec::new();
    let mut rest = SOURCE;
    while let Some((head, after)) = rest.split_once('\n') {
      // (Between the declarations are the blocks' first and last lines, and comments.)
      let Some(declared) = head.strip_prefix("  ") else {
        rest = after;
        continue;
      };
      let name = declared.trim_start_matches("let ");
      let name = first_word(name.trim_start_matches("type ").trim_start_matches("f "));
      rest = after;
      let mut body = "";
      if head.ends_with('{') {
        let end = after.find("\n  }\n").map_or(0, |at| at + 1);
        body = &after[..end];
        rest = &after[end..];
        rest = rest.split_once('\n').map_or("", |(_, rest)| rest);
      }
      all.push(Declared {
        name,
        head,
        body,
        has_members: !head.ends_with("match {"),
      });
    }
    let named = all.iter().enumerate().map(|(i, d)| (d.name, i)).collect();
    (all, named)
  })
}

fn is_word(c: char) -> bool {
  c.is_ascii_alphanumeric() || c == '_'
}

fn first_word(text: &str) -> &str {
  &text[..text.find(|c| !is_word(c)).unwrap_or(text.len())]
}

/// The words of a program, or of anything: what could be a name.
pub fn words(text: &str) -> impl Iterator<Item = &str> {
  text.split(|c| !is_word(c)).filter(|word| !word.is_empty())
}

/// The name a member's line declares.
fn member_name(line: &str) -> &str {
  let line = line.trim_start();
  let line = line.strip_prefix("let ").unwrap_or(line);
  let line = line.strip_prefix("::").unwrap_or(line);
  first_word(line.strip_prefix("f ").unwrap_or(line))
}

/// The part of `browser` that a program with these words can use.
pub fn excerpt(program: &HashSet<&str>) -> String {
  let (all, named) = declarations();
  let mut reached = BTreeSet::new();
  let mut to_do: Vec<usize> = Vec::new();
  for word in program {
    if let Some(&at) = named.get(word) {
      if reached.insert(at) {
        to_do.push(at);
      }
    }
  }
  let mut lines: HashMap<usize, Vec<&str>> = HashMap::new();
  while let Some(at) = to_do.pop() {
    let declared = &all[at];
    // (Options that have to be given are there for a program that doesn't name them.)
    let options = declared.head.ends_with("= {");
    let kept = declared.body.lines().filter(|line| {
      !declared.has_members
        || program.contains(member_name(line))
        || options && !line.contains("?: ")
    });
    let kept: Vec<&str> = kept.collect();
    for line in kept.iter().chain([&declared.head]) {
      // (A type's name starts with a capital, and nothing else in a line that does is one.)
      let types = words(line).filter(|w| w.starts_with(|c: char| c.is_ascii_uppercase()));
      for &of in types.filter_map(|w| named.get(w)) {
        if reached.insert(of) {
          to_do.push(of);
        }
      }
    }
    lines.insert(at, kept);
  }
  let mut out = String::from(OPENS);
  for at in reached {
    out.push_str(all[at].head);
    out.push('\n');
    if all[at].head.ends_with('{') {
      for line in &lines[&at] {
        out.push_str(line);
        out.push('\n');
      }
      out.push_str("  }\n");
    }
  }
  out.push_str("}\n");
  out
}

/// Whether `browser` has something called `name`.
pub fn declares(name: &str) -> bool {
  declarations().1.contains_key(name)
}

/// The names of a type's own members, each with the browser's for it: for telling a program that
/// has one wrong.
pub fn members(name: &str) -> Vec<(&'static str, &'static str)> {
  let (all, named) = declarations();
  let Some(&at) = named.get(name) else {
    return Vec::new();
  };
  let member = |line: &'static str| {
    let name = member_name(line);
    let js = line.rsplit_once(" = \"").map(|(_, js)| own_js(js));
    (name, js.map_or(name, |js| js.trim_end_matches('"')))
  };
  all[at].body.lines().map(member).collect()
}

/// The longest declaration of options or strings shown whole, in lines and in characters.
const MOST_LINES: usize = 24;
const MOST_CHARS: usize = 400;

/// Which browsers have each member, and its page on MDN: only for an editor.
const HOVER: &str = include_str!("../browser/hover.tsv");
const MDN: &str = "https://developer.mozilla.org/docs/";

/// What an editor shows of something in `browser`: its declaration, and what else there is to say
/// of it. `name` is a type, a function or a value, or a member of the type `of` or of one it
/// inherits from: its own (`Response::json`), or its values' (`r.json`).
pub fn shown(of: Option<(&str, bool)>, name: &str) -> Option<(String, String)> {
  let (all, named) = declarations();
  let Some((of, own)) = of else {
    let declared = &all[*named.get(name)?];
    let about = match declared.head.trim_start().starts_with("type ") {
      true => about(&[js_type(declared)], None, false),
      false if name == "attempt" => {
        "Calls `work`: what it gives, or what the browser threw instead.".to_string()
      }
      false if name == "beside" => {
        "The address of `file`, which is beside the program's own JavaScript.".to_string()
      }
      false => about(&["Window"], Some(name), false),
    };
    return Some((whole(declared), about));
  };
  let mut at = named.get(of).copied();
  while let Some(declared) = at.map(|at| &all[at]) {
    let lines: Vec<&str> = declared
      .body
      .lines()
      .filter(|line| declared.has_members && member_name(line) == name)
      .map(str::trim_start)
      .filter(|line| match line.strip_prefix("f ") {
        Some(function) => own != function.contains("(self"),
        None => own == line.starts_with("let ::") || name.starts_with(char::is_uppercase),
      })
      .collect();
    if let Some(first) = lines.first() {
      let shown: Vec<&str> = lines.iter().map(|line| without_js(line).0).collect();
      let js = without_js(first).1.unwrap_or(name);
      let about = match is_options(declared) {
        true => String::new(),
        false => about(&lineage(declared), Some(js), own),
      };
      return Some((shown.join("\n"), about));
    }
    at = parent(declared).and_then(|parent| named.get(parent).copied());
  }
  None
}

fn is_options(declared: &Declared) -> bool {
  declared.head.contains(" = {")
}

/// What `declared`, a type, inherits from.
fn parent(declared: &Declared) -> Option<&'static str> {
  let (_, parent) = declared.head.split_once(": ")?;
  Some(first_word(parent))
}

/// What JavaScript calls `declared`, a type, and each it inherits from.
fn lineage(declared: &Declared) -> Vec<&'static str> {
  let (all, named) = declarations();
  let above = |d: &&Declared| parent(d).and_then(|p| Some(&all[*named.get(p)?]));
  let types = std::iter::successors(Some(declared), above);
  types.map(js_type).collect()
}

/// What JavaScript calls what's declared as `js`: one that the runtime does something else for has a
/// `!` before it.
fn own_js(js: &'static str) -> &'static str {
  js.trim_start_matches('!')
}

/// A line without what JavaScript calls it, and that.
fn without_js(line: &'static str) -> (&'static str, Option<&'static str>) {
  match line.rsplit_once(" = \"") {
    Some((line, js)) => (line, js.strip_suffix('"').map(own_js)),
    None => (line, None),
  }
}

/// What JavaScript calls `declared`, a type.
fn js_type(declared: &Declared) -> &'static str {
  let quoted = declared.head.split_once(" = \"").map(|(_, js)| js);
  let js = quoted.and_then(|js| js.split_once("\" {")).map(|(js, _)| js);
  js.unwrap_or(declared.name)
}

/// `declared` as it's written: options and strings whole, unless they're long, and a type without
/// its members.
fn whole(declared: &Declared) -> String {
  let head = declared.head.trim();
  let Some(open) = head.strip_suffix('{') else {
    let end = head.char_indices().nth(MOST_CHARS).map(|(at, _)| at);
    return match end {
      Some(end) => format!("{}...", &head[..end]),
      None => head.trim_end_matches(" {}").to_string(),
    };
  };
  if !is_options(declared) {
    return without_js(open.trim_end()).0.to_string();
  }
  let mut out = String::from(head);
  for (i, line) in declared.body.lines().enumerate() {
    out.push('\n');
    if i == MOST_LINES {
      out.push_str("  ...");
      break;
    }
    out.push_str(&line[2..]);
  }
  out + "\n}"
}

/// What JavaScript calls the first of `types`, or its member `js`, which browsers have it, and its
/// page on MDN. Some members are declared again, more exactly, for a type that inherits them:
/// what's known of one is then what is of the one it inherits.
fn about(types: &[&'static str], js: Option<&str>, own: bool) -> String {
  let mut lines = HOVER.lines().skip_while(|line| line.starts_with('#'));
  let looked: Vec<&str> = lines.next().unwrap_or("").split('\t').collect();
  let find = |key: &str| {
    let mut lines = lines.clone();
    lines.find_map(|line| line.strip_prefix(key)?.strip_prefix('\t'))
  };
  let known = types.iter().find_map(|&ty| {
    let Some(js) = js else {
      return Some((ty, find(ty)?));
    };
    let the_types = own.then(|| find(&format!("{}.static {}", ty, js))).flatten();
    Some((ty, the_types.or_else(|| find(&format!("{}.{}", ty, js)))?))
  });
  let ty = known.map_or(types[0], |(ty, _)| ty);
  let known = known.map(|(_, known)| known);
  let (has, page) = known.and_then(|k| k.split_once('\t')).unwrap_or(("", ""));
  let name = match js {
    Some("new") => format!("new {}()", ty),
    Some(js) => format!("{}.{}", ty, js),
    None => ty.to_string(),
  };
  let mut out = format!("`{}` in JavaScript", name);
  if !page.is_empty() {
    let page = match (page, js) {
      ("=", None) => format!("Web/API/{}", ty),
      ("=", Some(js)) => format!("Web/API/{}/{}", ty, if js == "new" { ty } else { js }),
      (page, _) => page.to_string(),
    };
    out.push_str(&format!(": [MDN]({}{})", MDN, page));
  }
  out.push('.');
  if js.is_some() && known.is_some() {
    let (with, without): (Vec<&str>, Vec<&str>) = looked.iter().partition(|browser| {
      let first = browser.to_ascii_lowercase();
      first.chars().next().is_some_and(|first| has.contains(first))
    });
    let list = |of: &[&str], word: &str| match of {
      [one] => one.to_string(),
      [one, other] => format!("{} {} {}", one, word, other),
      _ => format!("{}, {} {} {}", of[0], of[1], word, of[2]),
    };
    out.push_str("\n\n");
    out.push_str(&match (with.is_empty(), without.is_empty()) {
      (true, _) => format!("Not in {}.", list(&without, "or")),
      (_, true) => format!("In {}.", list(&with, "and")),
      _ => format!("In {}, but not in {}.", list(&with, "and"), list(&without, "or")),
    });
  }
  out
}

#[cfg(test)]
mod tests {
  use super::*;

  fn for_program(program: &str) -> String {
    excerpt(&words(program).collect())
  }

  #[test]
  fn a_program_gets_what_it_can_reach() {
    let text = for_program("use browser::{ document }\nprint(document.title)");
    assert!(text.contains("  let document: Document\n"), "{text}");
    assert!(text.contains("  type Document: Node {\n    title: string\n  }\n"), "{text}");
    // What `Document` is, without the members that aren't named.
    assert!(text.contains("  type Node: EventTarget {\n  }\n"), "{text}");
    assert!(!text.contains("Element"), "{text}");
    // And what a member that is leads to.
    let text = for_program("document.body");
    assert!(text.contains("type HTMLElement: Element {"), "{text}");
    assert_eq!(for_program("1 + 2"), "pub extern \"js\" {\n}\n");
  }

  #[test]
  fn every_line_is_read() {
    let (all, _) = declarations();
    let lines = |d: &Declared| match d.head.ends_with('{') {
      true => d.body.lines().count() + 2,
      false => 1,
    };
    let read: usize = all.iter().map(lines).sum();
    let between = |line: &&str| {
      line.is_empty() || line.starts_with("//") || *line == OPENS.trim_end() || *line == "}"
    };
    let others = SOURCE.lines().filter(between).count();
    assert_eq!(read + others, SOURCE.lines().count());
    assert!(all.iter().all(|d| !d.name.is_empty()));
  }

  #[test]
  fn an_editor_shows_what_a_member_is() {
    let (text, about) = shown(Some(("HTMLParagraphElement", false)), "scroll_to").unwrap();
    assert_eq!(
      text,
      "f scroll_to(self, options?: ScrollToOptions)\nf scroll_to(self, x: f64, y: f64)"
    );
    let page = "https://developer.mozilla.org/docs/Web/API/Element/scrollTo";
    assert!(about.starts_with(&format!("`Element.scrollTo` in JavaScript: [MDN]({page}).")), "{about}");
    assert!(about.contains("\n\nIn Chromium "), "{about}");
    // A type's own, and its values' of the same name.
    let json = |own| shown(Some(("Response", own)), "json").unwrap().0;
    assert!(json(true).starts_with("f json(data: "));
    assert!(json(false).starts_with("f json(self)"));
    // A constant is both's.
    for own in [true, false] {
      let (text, _) = shown(Some(("Element", own)), "ELEMENT_NODE").unwrap();
      assert_eq!(text, "let ELEMENT_NODE: i32");
    }
    assert_eq!(shown(None, "document").unwrap().0, "let document: Document");
    assert_eq!(shown(None, "Element").unwrap().0, "type Element: Node");
    let (options, _) = shown(None, "ScrollToOptions").unwrap();
    assert_eq!(options, "type ScrollToOptions: ScrollOptions = {\n  left?: f64\n  top?: f64\n}");
    assert!(shown(Some(("Element", false)), "wobble").is_none());
  }

  /// All of it, which no program is checked with.
  #[test]
  fn has_no_mistakes() {
    crate::check_stdlib_module("browser", crate::Backend::Js).expect("checks");
  }
}
