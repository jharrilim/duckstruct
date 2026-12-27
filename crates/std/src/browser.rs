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
//! uses. The file has each on a line of its own, so that finding them takes no parser.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::sync::OnceLock;

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../browser/browser.ds");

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
    let start = SOURCE.find(OPENS).map_or(0, |at| at + OPENS.len());
    let mut rest = &SOURCE[start..];
    while let Some((head, after)) = rest.split_once('\n') {
      let Some(declared) = head.strip_prefix("  ") else {
        break;
      };
      let name = declared.trim_start_matches("let ");
      let name = first_word(name.trim_start_matches("type "));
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
    let kept = declared
      .body
      .lines()
      .filter(|line| !declared.has_members || program.contains(member_name(line)));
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
    let js = line.rsplit_once(" = \"").map(|(_, js)| js);
    (name, js.map_or(name, |js| js.trim_end_matches('"')))
  };
  all[at].body.lines().map(member).collect()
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
    let start = SOURCE.find(OPENS).unwrap();
    // (The block's first and last lines are neither's.)
    assert_eq!(read + 2, SOURCE[start..].lines().count());
    assert!(all.iter().all(|d| !d.name.is_empty()));
  }

  /// All of it, which no program is checked with.
  #[test]
  fn has_no_mistakes() {
    crate::check_stdlib_module("browser", crate::Backend::Js).expect("checks");
  }
}
