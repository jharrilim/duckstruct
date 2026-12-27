//! What a program gets of a project it depends on with `artifact = "js"`
//! (docs/design/workspaces.md): a module with the files that project builds to.

/// The module's source, with `files`: each one's path in the folder it's built to, and what's in it.
/// Without them (`ds check` builds nothing), what it declares is the same.
///
/// Everything goes through `__artifact`, which gives back the bytes it's given and which the checker
/// knows nothing of. Otherwise it would work out what's in the files, and whether a program has
/// mistakes would depend on what a page last came to.
pub(crate) fn module(files: Option<&[(String, Vec<u8>)]>) -> String {
  let mut cases = String::new();
  for (i, (path, body)) in files.unwrap_or_default().iter().enumerate() {
    cases.push_str(&format!(
      "  {i} => __made({}, {}),\n",
      literal(path.as_bytes()),
      literal(body)
    ));
  }
  let count = literal(&vec![b'.'; files.unwrap_or_default().len()]);
  format!(
    r#"use mime::{{ type_of as __type_of }}

// A file that a project builds to: `path` is where, in the folder it's built to (`index.js`), and
// `kind` its media type (`text/javascript; charset=utf-8`).
pub struct File {{ path: string, kind: string, body: bytes }}

// Every file that the project builds to.
pub f files(): [File] = for i in 0..__artifact({count}).length() {{ __file(i) }}

// The file at `path`, if the project builds to one.
pub f file(path: string): Option<File> = files().find(f(file) = file.path == path)

f __file(i: i32): File = match i {{
{cases}  _ => __made(b"", b""),
}}

f __made(path: bytes, body: bytes): File = {{
  let path = __artifact(path).to_text_lossy()
  let kind = match __type_of(path) {{
    Option::Some {{ value }} => value,
    Option::None => "application/octet-stream",
  }}
  File {{ path, kind, body: __artifact(body) }}
}}
"#
  )
}

/// `bytes` as a program writes them.
fn literal(bytes: &[u8]) -> String {
  use std::fmt::Write;
  let mut out = String::with_capacity(bytes.len() + bytes.len() / 8 + 3);
  out.push_str("b\"");
  for &b in bytes {
    match b {
      b'"' | b'\\' | b'$' => {
        out.push('\\');
        out.push(b as char);
      }
      b' '..=b'~' => out.push(b as char),
      _ => write!(out, "\\x{b:02x}").expect("a string takes it"),
    }
  }
  out.push('"');
  out
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn bytes_are_written_as_they_can_be_read() {
    assert_eq!(literal(b"a \"$\\\n\xff"), r#"b"a \"\$\\\x0a\xff""#);
  }

  #[test]
  fn the_module_can_be_parsed_with_and_without_files() {
    let every: Vec<u8> = (0..=255).collect();
    let files = [
      ("index.js".to_string(), every),
      ("a/b.css".to_string(), vec![]),
    ];
    for source in [module(None), module(Some(&files))] {
      let errors = parser::parse(&source).errors;
      assert!(errors.is_empty(), "{:?}\n{}", errors, source);
    }
  }
}
