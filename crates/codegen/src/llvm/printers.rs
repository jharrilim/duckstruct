//! The scripts that make gdb and lldb show a program's values as `print` writes them
//! (`debug/printers/`; see docs/design/debug-info.md, "Printing values"). A build with
//! variables described (`debug = "full"`) writes them beside the program.

const CORE: &str = include_str!("debug/printers/core.py");
const GDB: &str = include_str!("debug/printers/gdb.py");
const LLDB: &str = include_str!("debug/printers/lldb.py");

/// What gdb's script beside `program` is called: `<program>-gdb.py`, which gdb loads by
/// itself from a folder it trusts.
pub fn gdb_script_name(program: &str) -> String {
  format!("{program}-gdb.py")
}

/// What lldb's script is called, beside the program: lldb loads it as a module of this name.
pub const LLDB_SCRIPT: &str = "duckstruct_lldb.py";

/// gdb's script: pretty-printers.
pub fn gdb_script() -> String {
  format!("{CORE}{GDB}")
}

/// lldb's script: summaries, loaded with `command script import`.
pub fn lldb_script() -> String {
  format!("{CORE}{LLDB}")
}
