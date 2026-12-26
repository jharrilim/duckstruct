//! Large blocks have large pages asked for (docs/design/large-pages.md): seen in a running
//! program's own memory, as nothing it prints shows it.
#![cfg(all(feature = "llvm", target_os = "linux", target_arch = "x86_64"))]

use std::io::{BufRead, BufReader};
use std::path::Path;
use std::process::{Command, Stdio};

/// An array made whole, one that `push` grows, one made whole that then grows, a string and a
/// map, each past 4 MB, and an array that isn't. It waits after for a line.
const BLOCKS_DS: &str = r#"use os::{ args, stdin }

let n = args().length() as i32 + 700000
let made = for i in 0..n { (i as i64) * 3 }
let pushed = for i in 0..n |[]| |xs| if i % 5 == 4 { xs } else { xs.push(i as i64) }
let grown = for i in 0..n |(for i in 0..n { i as i64 })| |xs| xs.push(i as i64)
let text = for i in 0..n |""| |t| t + "word ${i % 10} "
let map = for i in 0..200000 |[:]| |m| m.set(i, i as i64)
let small = for i in 0..n / 10 { i as i64 }
print("${made[n - 1]} ${pushed.length()} ${grown[n + 5]} ${text.length()} ${map[777]} ${small.length()}")
stdin().read_line().await
"#;
const PRINTS: &str = "2099997 560000 5 4900000 777 70000";

/// What the program at `exe` prints, and the bytes in each of its mappings of 4 MB or more, with
/// whether large pages are asked for there (`hg` in `/proc/<pid>/smaps`).
fn large_mappings(exe: &Path, setting: Option<&str>) -> (String, Vec<(u64, bool)>) {
  let mut cmd = Command::new(exe);
  cmd.env_remove("DUCKSTRUCT_LARGE_PAGES");
  cmd.envs(setting.map(|s| ("DUCKSTRUCT_LARGE_PAGES", s)));
  let mut child = cmd
    .stdin(Stdio::piped())
    .stdout(Stdio::piped())
    .spawn()
    .unwrap();
  let mut line = String::new();
  let mut out = BufReader::new(child.stdout.take().unwrap());
  out.read_line(&mut line).unwrap();
  let maps = std::fs::read_to_string(format!("/proc/{}/smaps", child.id())).unwrap();
  drop(child.stdin.take());
  assert!(child.wait().unwrap().success());
  let mut found = Vec::new();
  let mut bytes = 0;
  for l in maps.lines() {
    if let Some(size) = l.strip_prefix("Size:") {
      bytes = size.trim().trim_end_matches(" kB").parse::<u64>().unwrap() * 1024;
    } else if let Some(flags) = l.strip_prefix("VmFlags:") {
      // (Only what can be written: not the C library's own code.)
      let has = |flag| flags.split(' ').any(|f| f == flag);
      if bytes >= 4 << 20 && has("wr") {
        found.push((bytes, has("hg")));
      }
    }
  }
  (line.trim_end().to_string(), found)
}

#[test]
fn large_blocks_ask_for_large_pages_whole() {
  let dir = tempfile::tempdir().unwrap();
  let root = dir.path();
  std::fs::create_dir(root.join("src")).unwrap();
  std::fs::write(root.join("src/main.ds"), BLOCKS_DS).unwrap();
  let manifest = "entrypoint = \"src/main.ds\"\nname = \"blocks\"\noutput = \"output\"\n\n[target]\nbackend = \"llvm\"\nlink = true\n";
  std::fs::write(root.join("duckstruct.toml"), manifest).unwrap();
  let built = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(["compile", "."])
    .current_dir(root)
    .env("DUCKSTRUCT_CACHE", root.join("cache"))
    .output()
    .unwrap();
  let said = String::from_utf8_lossy(&built.stderr);
  assert!(built.status.success(), "{}", said);
  let exe = root.join("output/llvm/blocks");

  let (off_line, off) = large_mappings(&exe, Some("0"));
  assert_eq!(off_line, PRINTS);
  assert!(off.iter().all(|(_, asked)| !asked), "{:?}", off);
  if !Path::new("/sys/kernel/mm/transparent_hugepage/enabled").exists() {
    eprintln!("this Linux has no large pages: nothing shows that they're asked for");
    return;
  }
  for setting in [None, Some("1")] {
    let (line, on) = large_mappings(&exe, setting);
    assert_eq!(line, PRINTS);
    let asked: Vec<u64> = on.iter().filter(|(_, a)| *a).map(|(b, _)| *b).collect();
    // Every block that large, and all of it: had only the middle of one been asked for, what's
    // at its ends would be mappings of their own, and it would be smaller than its block: by some 2 MB
    // each. (Without, small blocks next to them are part of the same mappings.)
    let all: u64 = asked.iter().sum();
    let without: u64 = off.iter().map(|(b, _)| b).sum();
    let apart = without.abs_diff(all);
    assert!(apart < 1 << 20, "asked {:?}, and without {:?}", on, off);
  }
}
