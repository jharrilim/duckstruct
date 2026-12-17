//! The servers in server.py, for the tests that talk to one.

use std::collections::HashMap;
use std::io::{BufRead, BufReader};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};

/// The servers, stopped when dropped, and the folder their certificates are in.
pub struct Servers {
  process: Child,
  pub ports: HashMap<String, String>,
  #[cfg_attr(not(feature = "llvm"), allow(dead_code))]
  dir: tempfile::TempDir,
}

impl Servers {
  pub fn start() -> Self {
    let dir = tempfile::tempdir().expect("temp dir");
    let mut process = Command::new("python3")
      .arg("-Wignore")
      .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/tls/server.py"))
      .current_dir(dir.path())
      .stdout(Stdio::piped())
      .spawn()
      .expect("python3 runs");
    let mut ports = HashMap::new();
    for line in BufReader::new(process.stdout.take().unwrap()).lines() {
      let line = line.expect("reads a line");
      let (name, port) = line.split_once(' ').expect("a name and a port");
      if name == "ready" {
        break;
      }
      ports.insert(name.to_string(), port.to_string());
    }
    Servers {
      process,
      ports,
      dir,
    }
  }

  pub fn port(&self, name: &str) -> &str {
    &self.ports[name]
  }

  /// One of the files the servers made, such as `ca.pem`.
  #[cfg_attr(not(feature = "llvm"), allow(dead_code))]
  pub fn path(&self, file: &str) -> PathBuf {
    self.dir.path().join(file)
  }
}

impl Drop for Servers {
  fn drop(&mut self) {
    let _ = self.process.kill();
    let _ = self.process.wait();
  }
}
