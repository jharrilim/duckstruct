//! Lists the files of the bundled Mbed TLS for `llvm::mbedtls`, with the text of each.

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
