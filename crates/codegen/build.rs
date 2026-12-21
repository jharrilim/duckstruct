//! Lists the files of the bundled Mbed TLS for `llvm::mbedtls`, with the text of each, and
//! works out the tables `llvm::string_methods` changes a string's case by.

use std::fmt::Write;
use std::path::{Path, PathBuf};

fn main() {
  println!("cargo:rerun-if-changed=build.rs");
  println!("cargo:rerun-if-changed=vendor/mbedtls");
  if std::env::var_os("CARGO_FEATURE_LLVM").is_none() {
    return;
  }
  let var = |name: &str| PathBuf::from(std::env::var_os(name).expect("cargo sets it"));
  let root = var("CARGO_MANIFEST_DIR").join("vendor/mbedtls");
  let mut files = Vec::new();
  find(&root, &mut files);
  files.sort();
  let mut list = String::from("&[\n");
  for file in files {
    let name = file.strip_prefix(&root).expect("inside the root");
    let name = name.to_str().expect("UTF-8");
    writeln!(list, "  ({name:?}, include_str!({file:?})),").expect("writes");
  }
  list.push(']');
  std::fs::write(var("OUT_DIR").join("mbedtls_files.rs"), list).expect("writes the list");
  let tables = format!("[{}, {}]", case_table(false), case_table(true));
  std::fs::write(var("OUT_DIR").join("case_tables.rs"), tables).expect("writes the tables");
}

/// A `CaseTable` of `llvm::string_methods`, as Rust: the characters whose upper (or lower)
/// case differs from them, and what it is. Worked out here from every character there is,
/// which takes too long to do each time a program is compiled.
fn case_table(upper: bool) -> String {
  let (mut keys, mut offsets, mut lens, mut bytes) = (vec![], vec![], vec![], Vec::<u8>::new());
  for c in (0..=char::MAX as u32).filter_map(char::from_u32) {
    let mapped: String = match upper {
      true => c.to_uppercase().collect(),
      false => c.to_lowercase().collect(),
    };
    // Nearly every character is its own upper and lower case: nothing is made for those.
    if mapped.chars().eq(std::iter::once(c)) {
      continue;
    }
    keys.push(c as u32);
    offsets.push(bytes.len() as u32);
    lens.push(mapped.len() as u8);
    bytes.extend(mapped.bytes());
  }
  format!(
    "CaseTable {{ keys: &{keys:?}, offsets: &{offsets:?}, lens: &{lens:?}, bytes: &{bytes:?} }}"
  )
}

/// The C files and headers in `dir` and the folders in it.
fn find(dir: &Path, files: &mut Vec<PathBuf>) {
  for entry in std::fs::read_dir(dir).expect("reads the folder") {
    let path = entry.expect("reads the folder").path();
    if path.is_dir() {
      find(&path, files);
    } else if path.extension().is_some_and(|x| x == "c" || x == "h") {
      files.push(path);
    }
  }
}
