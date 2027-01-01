//! The mid-level IR (MIR) between the typed HIR and LLVM. See
//! docs/design/mid-level-ir.md.
//!
//! A [`Function`] is one function version: its values are SSA variables, each with a
//! [`Kind`], and its body is a list of [`Block`]s. Every instruction defines at most one
//! variable, and every block ends in one [`Terminator`]. Joins (the end of an `if`/`else`,
//! a loop header) take their incoming values as block parameters rather than phi nodes.

mod ahead;
mod builder;
mod by_pointer;
mod choose;
mod effects;
mod emit;
mod fields;
mod in_place;
mod last;
mod lookups;
mod lower;
mod merge;
mod ownership;
mod print;
mod ranges;
mod recursion;
mod room;
mod sizes;
mod split;
mod taken;
mod totals;
mod unique;
mod verify;
mod versions;
mod wide;

#[cfg(test)]
mod tests;

pub(crate) use ahead::check_ahead;
pub(crate) use builder::FunctionBuilder;
pub(crate) use choose::choose_arms;
pub(crate) use emit::build_module;
pub(crate) use last::keep_last;
pub(crate) use lookups::share_lookups;
pub(crate) use lower::lower_program;
pub(crate) use merge::merge_loops;
pub(crate) use ownership::insert_rc_program;
pub(crate) use recursion::{loop_awaits, loop_recursion};
pub(crate) use room::make_room;
pub(crate) use sizes::check_after;
pub(crate) use split::stream_splits;
pub(crate) use totals::pass_totals;
pub(crate) use unique::ask_once;
#[cfg(test)]
pub(crate) use verify::verify;
pub(crate) use verify::verify_program;
pub(crate) use versions::make_versions;
pub(crate) use wide::widen_loops;
pub use wide::WideLoops;

use std::collections::{HashMap, HashSet};

use super::Kind;

/// A whole program: its globals, every function version it uses, and `main`.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Program {
  pub(crate) globals: Vec<Global>,
  pub(crate) functions: Vec<Function>,
  /// The program's top level: computes the globals that need it and runs the top-level
  /// expressions, in source order. Declared to return a number, which is ignored (the
  /// emitted `main` returns 0).
  pub(crate) main: Function,
  /// The name each function version has in the source, by LLVM name, for backtraces:
  /// `area` for `f_area__o0`. Absent for what the program has no name for.
  pub(crate) source_names: HashMap<String, String>,
  /// The functions C calls (callbacks' trampolines), by LLVM name, with the C types of
  /// their parameters and result: C widens a narrow one as its calling convention says.
  pub(crate) c_functions: HashMap<String, (Vec<hir::CType>, hir::CType)>,
  /// The functions C calls by their names (`export f`): kept, and not made the module's own.
  pub(crate) exported: std::collections::HashSet<String>,
  /// For each function, by LLVM name, the variables that something else holds for as long as it runs
  /// (see `ownership`): none until the `dup`s and `drop`s are written.
  pub(crate) lent: HashMap<String, HashSet<Var>>,
  /// The source files [`Place`]s are in, by number: empty unless debug info is being
  /// written.
  pub(crate) files: Vec<std::path::PathBuf>,
  /// Which of them is the program's own.
  pub(crate) main_file: Option<u32>,
}

/// Where code is written, for debug info: a file (its number in [`Program::files`]), and a
/// line and column, counted from 1.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Place {
  pub(crate) file: u32,
  pub(crate) line: u32,
  pub(crate) column: u32,
}

impl Program {
  /// Whether anything in the program starts a thread.
  pub(crate) fn starts_threads(&self) -> bool {
    let functions = self.functions.iter().chain([&self.main]);
    let mut insts = functions.flat_map(|f| &f.blocks).flat_map(|b| &b.insts);
    insts.any(|i| matches!(i.op, Op::Thread(ThreadOp::Start(..), _)))
  }

  /// Whether the program can come to cancel a task: from its top level, whether some
  /// `Op::Within` or `Op::Race` can be reached. (Calls through function values are by name too.)
  pub(crate) fn can_cancel(&self) -> bool {
    let by_name: HashMap<&str, &Function> = self
      .functions
      .iter()
      .map(|f| (f.name.as_str(), f))
      .collect();
    let mut seen: HashSet<&str> = HashSet::new();
    let mut left = vec![&self.main];
    while let Some(f) = left.pop() {
      for inst in f.blocks.iter().flat_map(|b| &b.insts) {
        let called = match &inst.op {
          Op::Within { .. } | Op::Race => return true,
          Op::Call { func, .. } => Some(func.as_str()),
          Op::Thread(ThreadOp::Start(entry, _), _) => Some(entry.as_str()),
          _ => None,
        };
        if let Some(name) = called.filter(|name| seen.insert(name)) {
          left.extend(by_name.get(name).copied());
        }
      }
    }
    false
  }
}

/// A top-level `let`. Literal numbers and booleans are its initial value; anything else
/// starts zeroed (a null pointer, for strings) and `main` stores it.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Global {
  pub(crate) name: String,
  pub(crate) kind: Kind,
  pub(crate) init: GlobalInit,
}

/// What some processors have that others of their architecture don't, each with what's before it: x86-64's, then ARM's.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Wide {
  /// AVX2: 256 bits at a time.
  W256,
  /// AVX-VNNI as well: products of bytes added up in one instruction. Only what comes to a `dot4` is made for it, and
  /// for the rest it's as AVX2: a vector is given in the same registers.
  W256Vnni,
  /// AVX-512, on those that aren't slower for using it: 512.
  W512,
  /// `dotprod`: products of signed bytes added up in one instruction, or of unsigned ones. The registers are those that
  /// all have, so only what comes to a `dot4` is made for it.
  Dot,
  /// `i8mm`: products of an unsigned byte and a signed one too, as `dot4` has them.
  I8mm,
}

impl Wide {
  pub(crate) fn bits(self) -> u32 {
    match self {
      Wide::W256 | Wide::W256Vnni => 256,
      Wide::W512 => 512,
      Wide::Dot | Wide::I8mm => 128,
    }
  }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum GlobalInit {
  Number(f64),
  /// A number of another type, as that type holds it.
  Num(tycheck::typed_hir::Num),
  Bool(bool),
  Zero,
}

/// An SSA variable: an index into its function's [`Function::vars`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub(crate) struct Var(pub(crate) u32);

/// A block: an index into its function's [`Function::blocks`]. `BlockId(0)` is the entry.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub(crate) struct BlockId(pub(crate) u32);

/// What is known about a variable: its kind, and the source name it came from, if any
/// (for printing and debugging only).
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct VarInfo {
  pub(crate) kind: Kind,
  pub(crate) name: Option<String>,
}

/// One function version.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Function {
  /// The LLVM-level name, e.g. `f_area__o0`.
  pub(crate) name: String,
  /// Parameters, in order. A closure version's captures struct, if any, comes first.
  pub(crate) params: Vec<Var>,
  /// What the body returns. For a coroutine, what its task holds: calling it gives the
  /// task (`Kind::Task`).
  pub(crate) ret: Kind,
  pub(crate) vars: Vec<VarInfo>,
  pub(crate) blocks: Vec<Block>,
  /// An async function version, emitted as an LLVM coroutine (see `llvm::tasks`): calling
  /// it starts it and gives its task, and `Op::Await` suspends it.
  pub(crate) coroutine: bool,
  /// Where its body is written, when debug info is being written.
  pub(crate) at: Option<Place>,
  /// Compiled for processors with this, which not all have, so it's only called where there's one
  /// (`Op::HasWide`).
  pub(crate) wide: Option<Wide>,
  /// Whether that's all it's called by functions for any processor, and not by others of its kind: it then says
  /// when it's done with the wider registers (`cpu::end_wide`).
  pub(crate) from_narrow: bool,
}

impl Function {
  pub(crate) fn kind(&self, var: Var) -> Kind {
    self.vars[var.0 as usize].kind
  }

  pub(crate) fn block(&self, id: BlockId) -> &Block {
    &self.blocks[id.0 as usize]
  }

  /// Whether little is done where nothing fails, and no loop. LLVM counts what's there for a failure
  /// towards a function's size, though it's hardly ever run, and wouldn't put one that checks two
  /// indexes (`xs.swap(i, j)`) where it's called.
  pub(crate) fn is_small_but_for_failures(&self) -> bool {
    /// `swap` is 24.
    const MOST: usize = 32;
    let order = self.reverse_postorder();
    let mut place = vec![usize::MAX; self.blocks.len()];
    for (at, b) in order.iter().enumerate() {
      place[b.0 as usize] = at;
    }
    let (mut size, mut fails) = (0, false);
    for (at, b) in order.iter().enumerate() {
      let Block { insts, term, .. } = self.block(*b);
      if matches!(term, Terminator::Fail(..) | Terminator::FailWith { .. }) {
        fails = true;
        continue;
      }
      size += insts.len();
      let targets = term.targets();
      if size > MOST || targets.iter().any(|t| place[t.block.0 as usize] <= at) {
        return false;
      }
    }
    fails && !self.coroutine
  }

  /// Blocks reachable from the entry, each after every block that dominates it (reverse
  /// postorder), so definitions are emitted before their uses.
  pub(crate) fn reverse_postorder(&self) -> Vec<BlockId> {
    let mut seen = vec![false; self.blocks.len()];
    let mut order = Vec::new();
    // Iterative DFS: (block, next successor to visit).
    let mut stack = vec![(BlockId(0), 0usize)];
    seen[0] = true;
    while let Some((block, i)) = stack.pop() {
      let targets = self.block(block).term.targets();
      if let Some(t) = targets.get(i) {
        stack.push((block, i + 1));
        let next = t.block;
        if !seen[next.0 as usize] {
          seen[next.0 as usize] = true;
          stack.push((next, 0));
        }
      } else {
        order.push(block);
      }
    }
    order.reverse();
    order
  }

  /// For each block, the nearest other that dominates it: none for the entry, and for one that
  /// can't be reached. `order` is [`Function::reverse_postorder`].
  pub(crate) fn immediate_dominators(&self, order: &[BlockId]) -> Vec<Option<usize>> {
    let mut place = vec![usize::MAX; self.blocks.len()];
    let mut before: Vec<Vec<usize>> = vec![Vec::new(); self.blocks.len()];
    for (i, b) in order.iter().enumerate() {
      place[b.0 as usize] = i;
      for t in self.block(*b).term.targets() {
        before[t.block.0 as usize].push(b.0 as usize);
      }
    }
    // (Cooper, Harvey and Kennedy's: the entry's its own until the end.)
    let mut above: Vec<Option<usize>> = vec![None; self.blocks.len()];
    above[0] = Some(0);
    let mut changed = true;
    while changed {
      changed = false;
      for b in order.iter().skip(1) {
        let b = b.0 as usize;
        let known = before[b].iter().copied().filter(|p| above[*p].is_some());
        let nearest = known.reduce(|mut x, mut y| {
          while x != y {
            while place[x] > place[y] {
              x = above[x].expect("a block with one above it");
            }
            while place[y] > place[x] {
              y = above[y].expect("a block with one above it");
            }
          }
          x
        });
        if above[b] != nearest {
          above[b] = nearest;
          changed = true;
        }
      }
    }
    above[0] = None;
    above
  }

  /// Takes out the blocks that can't be reached.
  pub(crate) fn drop_unreachable(&mut self) {
    let mut kept = self.reverse_postorder();
    kept.sort_by_key(|b| b.0);
    let mut place = vec![0; self.blocks.len()];
    for (i, b) in kept.iter().enumerate() {
      place[b.0 as usize] = i as u32;
    }
    let mut blocks = std::mem::take(&mut self.blocks);
    for b in kept {
      let mut block = std::mem::replace(&mut blocks[b.0 as usize], Block::empty());
      for t in block.term.targets_mut() {
        t.block = BlockId(place[t.block.0 as usize]);
      }
      self.blocks.push(block);
    }
  }

  /// Which blocks dominate which: every way to it from the entry goes through them. One that nothing goes to is as an entry
  /// of its own.
  pub(crate) fn dominators(&self) -> Dominators {
    let next: Vec<Vec<usize>> = self
      .blocks
      .iter()
      .map(|b| {
        b.term
          .targets()
          .into_iter()
          .map(|t| t.block.0 as usize)
          .collect()
      })
      .collect();
    Dominators::of(&next)
  }
}

pub(crate) struct Dominators {
  /// For each block that's come to from an entry, when a walk down the tree of those that each directly dominates came to it
  /// first, and when it had been to all under it.
  spans: Vec<Option<(usize, usize)>>,
}

impl Dominators {
  /// Whether every way to `block` goes through `by`, which is so of the block itself. (And so it is of what's in a loop that
  /// nothing goes to, as there's no way to it.)
  pub(crate) fn has(&self, block: usize, by: usize) -> bool {
    match (self.spans[block], self.spans[by]) {
      (None, _) => true,
      (Some(_), None) => false,
      (Some((at, _)), Some((from, to))) => from <= at && at < to,
    }
  }

  /// Of a graph, by where each goes on to, the first of them being the entry: as in "A Simple, Fast Dominance Algorithm"
  /// (Cooper, Harvey and Kennedy).
  fn of(next: &[Vec<usize>]) -> Dominators {
    let n = next.len();
    // (One more goes to each entry.)
    let root = n;
    let mut from: Vec<Vec<usize>> = vec![Vec::new(); n];
    for (b, next) in next.iter().enumerate() {
      for t in next.iter().filter(|t| **t < n) {
        from[*t].push(b);
      }
    }
    let entries: Vec<usize> = (0..n).filter(|b| *b == 0 || from[*b].is_empty()).collect();
    // When each was left, by a walk that leaves one after all that it goes to.
    let mut left_at: Vec<Option<usize>> = vec![None; n + 1];
    let mut order: Vec<usize> = Vec::new();
    let mut seen = vec![false; n];
    for entry in &entries {
      seen[*entry] = true;
      let mut path = vec![(*entry, 0)];
      while let Some((b, i)) = path.last_mut() {
        if let Some(t) = next[*b].get(*i) {
          *i += 1;
          if *t < n && !std::mem::replace(&mut seen[*t], true) {
            path.push((*t, 0));
          }
        } else {
          left_at[*b] = Some(order.len());
          order.push(*b);
          path.pop();
        }
      }
    }
    left_at[root] = Some(order.len());
    let mut above: Vec<Option<usize>> = vec![None; n + 1];
    above[root] = Some(root);
    for entry in &entries {
      above[*entry] = Some(root);
    }
    let mut changed = true;
    while changed {
      changed = false;
      for b in order.iter().rev() {
        if above[*b] == Some(root) {
          continue;
        }
        let known = from[*b].iter().copied().filter(|p| above[*p].is_some());
        let closest = known.reduce(|mut x, mut y| {
          while x != y {
            let first = if left_at[x] < left_at[y] {
              &mut x
            } else {
              &mut y
            };
            *first = above[*first].expect("what's above one that's known is too");
          }
          x
        });
        if closest.is_some() && above[*b] != closest {
          above[*b] = closest;
          changed = true;
        }
      }
    }
    let mut under: Vec<Vec<usize>> = vec![Vec::new(); n + 1];
    for b in &order {
      under[above[*b].expect("it's come to")].push(*b);
    }
    let mut spans = vec![None; n + 1];
    let mut count = 0;
    let mut left = vec![(root, false)];
    while let Some((b, done)) = left.pop() {
      if done {
        spans[b] = spans[b].map(|(from, _)| (from, count));
        continue;
      }
      spans[b] = Some((count, count));
      count += 1;
      left.push((b, true));
      left.extend(under[b].iter().map(|u| (*u, false)));
    }
    Dominators { spans }
  }
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Block {
  /// Values passed in by the jumps and branches that target this block.
  pub(crate) params: Vec<Var>,
  pub(crate) insts: Vec<Inst>,
  pub(crate) term: Terminator,
}

impl Block {
  /// One with nothing in it yet.
  pub(crate) fn empty() -> Block {
    Block {
      params: Vec::new(),
      insts: Vec::new(),
      term: Terminator::Unset,
    }
  }
}

/// The `net` module's leaves (`__net_connect`, ...), which the C socket runtime implements
/// (`llvm::net`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum NetOp {
  Connect,
  ConnectTls,
  StartTls,
  /// Connects to, or listens on, a Unix socket's path.
  ConnectUnix,
  ListenUnix,
  /// A write with file descriptors, and what's done with file descriptors (`net::Fd`).
  WriteFds,
  Fd,
  Lookup,
  Listen,
  Accept,
  Read,
  Write,
  CloseWrite,
  Close,
  Address,
  /// Has a listener take TLS connections, with a certificate chain and its key.
  Secure,
  Bind,
  SendTo,
  Receive,
  Log,
  Limit,
  Keep,
  Take,
  /// The `time` module's: a timer, which the same runtime waits for.
  Sleep,
  /// The `testing` module's: waiting for a test's turn, saying it's over, going into or out of
  /// a `with let`, saying how long rounds of a benchmark took, whether it takes turns with another
  /// build of it, and waiting for its turn (`testing.c`).
  Turn,
  Turned,
  Within,
  Sample,
  Paired,
  AwaitTurn,
  /// The `os` module's, about a child (`process.c`): starting it, why that failed, its
  /// stdin's, stdout's or stderr's handle, waiting for its end, asking it to, and ending it.
  Spawn,
  Problem,
  Stream,
  Ended,
  Stop,
  End,
  /// The `os` module's handle of the program's own stdin, which the others read.
  Stdin,
  /// The `os` module's signals (`signals.c`): what to do with one, waiting for the next of
  /// one with a handler, that its handler is done, sending one to a child, and ending the
  /// program by one.
  SignalSet,
  SignalNext,
  SignalDone,
  SignalChild,
  ExitBy,
  /// The `file` module's folders and paths (`files.c`): `__fs(what, path, arg, data)`. And
  /// its open files: `__fh(what, file, a, b, data)`, something done with one, and
  /// `__fh_close(file)`.
  Fs,
  Fh,
  FhClose,
  /// The `websocket` module's (`websocket.c`): making a connection one, sending a frame,
  /// closing it, a request's key, and what a server must answer that with. (Its reads are
  /// `Read`, of a kind of their own.)
  WsOpen,
  WsWrite,
  WsEnd,
  WsKey,
  WsAnswer,
  /// The `crypto` module's password hashing (`crypto.c`): a job for its helper thread.
  Kdf,
  /// The `hid` module's (`hid.c`): what's done with a device, and what needn't be waited for.
  Hid,
  HidNow,
  /// The `usb` module's (`usb.c`): the same two.
  Usb,
  UsbNow,
}

impl NetOp {
  /// What only the main thread can do, as the system has one of it for the whole program: said of
  /// this one, if it's of that.
  pub(crate) fn main_threads(self) -> Option<&'static str> {
    match self {
      NetOp::Turn | NetOp::Turned | NetOp::Sample | NetOp::Paired | NetOp::AwaitTurn => {
        Some("`testing`")
      }
      NetOp::Spawn | NetOp::Problem | NetOp::Stream | NetOp::Ended | NetOp::Stop | NetOp::End => {
        Some("other programs")
      }
      NetOp::Stdin => Some("stdin"),
      NetOp::SignalSet
      | NetOp::SignalNext
      | NetOp::SignalDone
      | NetOp::SignalChild
      | NetOp::ExitBy => Some("signals"),
      _ => None,
    }
  }

  pub(crate) const ALL: &'static [NetOp] = &[
    NetOp::Connect,
    NetOp::ConnectTls,
    NetOp::StartTls,
    NetOp::ConnectUnix,
    NetOp::ListenUnix,
    NetOp::WriteFds,
    NetOp::Fd,
    NetOp::Lookup,
    NetOp::Listen,
    NetOp::Accept,
    NetOp::Read,
    NetOp::Write,
    NetOp::CloseWrite,
    NetOp::Close,
    NetOp::Address,
    NetOp::Secure,
    NetOp::Bind,
    NetOp::SendTo,
    NetOp::Receive,
    NetOp::Log,
    NetOp::Limit,
    NetOp::Keep,
    NetOp::Take,
    NetOp::Sleep,
    NetOp::Turn,
    NetOp::Turned,
    NetOp::Within,
    NetOp::Sample,
    NetOp::Paired,
    NetOp::AwaitTurn,
    NetOp::Spawn,
    NetOp::Problem,
    NetOp::Stream,
    NetOp::Ended,
    NetOp::Stop,
    NetOp::End,
    NetOp::Stdin,
    NetOp::SignalSet,
    NetOp::SignalNext,
    NetOp::SignalDone,
    NetOp::SignalChild,
    NetOp::ExitBy,
    NetOp::Fs,
    NetOp::Fh,
    NetOp::FhClose,
    NetOp::WsOpen,
    NetOp::WsWrite,
    NetOp::WsEnd,
    NetOp::WsKey,
    NetOp::WsAnswer,
    NetOp::Kdf,
    NetOp::Hid,
    NetOp::HidNow,
    NetOp::Usb,
    NetOp::UsbNow,
  ];

  /// The leaf `name` is (`__net_read` is `Read`, and `__time_sleep` is `Sleep`).
  pub(crate) fn leaf(name: &str) -> Option<NetOp> {
    match name {
      "__time_sleep" => return Some(NetOp::Sleep),
      "__test_turn" => return Some(NetOp::Turn),
      "__test_ended" => return Some(NetOp::Turned),
      "__test_within" => return Some(NetOp::Within),
      "__test_sample" => return Some(NetOp::Sample),
      "__test_paired" => return Some(NetOp::Paired),
      "__test_await_turn" => return Some(NetOp::AwaitTurn),
      "__os_spawn" => return Some(NetOp::Spawn),
      "__os_problem" => return Some(NetOp::Problem),
      "__os_stream" => return Some(NetOp::Stream),
      "__os_ended" => return Some(NetOp::Ended),
      "__os_stop" => return Some(NetOp::Stop),
      "__os_end" => return Some(NetOp::End),
      "__os_stdin" => return Some(NetOp::Stdin),
      "__os_signal_set" => return Some(NetOp::SignalSet),
      "__os_signal_next" => return Some(NetOp::SignalNext),
      "__os_signal_done" => return Some(NetOp::SignalDone),
      "__os_signal_child" => return Some(NetOp::SignalChild),
      "__os_exit_by" => return Some(NetOp::ExitBy),
      "__fs" => return Some(NetOp::Fs),
      "__fh" => return Some(NetOp::Fh),
      "__fh_close" => return Some(NetOp::FhClose),
      "__crypto_kdf" => return Some(NetOp::Kdf),
      "__hid" => return Some(NetOp::Hid),
      "__hid_now" => return Some(NetOp::HidNow),
      "__usb" => return Some(NetOp::Usb),
      "__usb_now" => return Some(NetOp::UsbNow),
      _ => {}
    }
    let name = name.strip_prefix("__net_")?;
    NetOp::ALL.iter().copied().find(|op| op.name() == name)
  }

  /// Its name: the leaf's without `__net_`, and the C function's without `ds_net_`.
  pub(crate) fn name(self) -> &'static str {
    match self {
      NetOp::Connect => "connect",
      NetOp::ConnectTls => "connect_tls",
      NetOp::StartTls => "start_tls",
      NetOp::ConnectUnix => "connect_unix",
      NetOp::ListenUnix => "listen_unix",
      NetOp::WriteFds => "write_fds",
      NetOp::Fd => "fd",
      NetOp::Lookup => "lookup",
      NetOp::Listen => "listen",
      NetOp::Accept => "accept",
      NetOp::Read => "read",
      NetOp::Write => "write",
      NetOp::CloseWrite => "close_write",
      NetOp::Close => "close",
      NetOp::Address => "address",
      NetOp::Secure => "secure",
      NetOp::Bind => "bind",
      NetOp::SendTo => "send_to",
      NetOp::Receive => "receive",
      NetOp::Log => "log",
      NetOp::Limit => "limit",
      NetOp::Keep => "keep",
      NetOp::Take => "take",
      NetOp::Sleep => "sleep",
      NetOp::Turn => "turn",
      NetOp::Turned => "turned",
      NetOp::Within => "within",
      NetOp::Sample => "sample",
      NetOp::Paired => "paired",
      NetOp::AwaitTurn => "await_turn",
      NetOp::Spawn => "spawn",
      NetOp::Problem => "problem",
      NetOp::Stream => "stream",
      NetOp::Ended => "ended",
      NetOp::Stop => "stop",
      NetOp::End => "end",
      NetOp::Stdin => "stdin",
      NetOp::SignalSet => "signal_set",
      NetOp::SignalNext => "signal_next",
      NetOp::SignalDone => "signal_done",
      NetOp::SignalChild => "signal_child",
      NetOp::ExitBy => "exit_by",
      NetOp::Fs => "fs",
      NetOp::Fh => "fh",
      NetOp::FhClose => "fh_close",
      NetOp::WsOpen => "ws_open",
      NetOp::WsWrite => "ws_write",
      NetOp::WsEnd => "ws_end",
      NetOp::WsKey => "ws_key",
      NetOp::WsAnswer => "ws_answer",
      NetOp::Kdf => "kdf",
      NetOp::Hid => "hid",
      NetOp::HidNow => "hid_now",
      NetOp::Usb => "usb",
      NetOp::UsbNow => "usb_now",
    }
  }

  /// What it takes.
  pub(crate) fn params(self) -> &'static [Kind] {
    match self {
      NetOp::Connect | NetOp::ConnectTls => &[Kind::Str, Kind::Str, Kind::Number],
      NetOp::StartTls => &[Kind::Number, Kind::Str],
      NetOp::Listen | NetOp::Bind => &[Kind::Str, Kind::Str],
      NetOp::Lookup | NetOp::Log | NetOp::WsAnswer => &[Kind::Str],
      NetOp::Accept
      | NetOp::CloseWrite
      | NetOp::Close
      | NetOp::Receive
      | NetOp::Sleep
      | NetOp::Ended
      | NetOp::Stop
      | NetOp::End
      | NetOp::Within
      | NetOp::SignalNext
      | NetOp::SignalDone
      | NetOp::ExitBy
      | NetOp::FhClose => &[Kind::Number],
      NetOp::SignalSet | NetOp::SignalChild | NetOp::Sample => &[Kind::Number, Kind::Number],
      NetOp::Turn => &[Kind::Str, Kind::Number],
      NetOp::Turned
      | NetOp::Paired
      | NetOp::AwaitTurn
      | NetOp::Problem
      | NetOp::WsKey
      | NetOp::Stdin => &[],
      // The program, its arguments and how many, its environment and how many, its folder, and
      // what its stdin, stdout and stderr are, and its limits on CPU time and memory.
      NetOp::Spawn => &[
        Kind::Str,
        Kind::Bytes,
        Kind::Number,
        Kind::Bytes,
        Kind::Number,
        Kind::Str,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
      ],
      NetOp::SendTo => &[Kind::Number, Kind::Bytes, Kind::Str, Kind::Str],
      NetOp::Fs => &[Kind::Number, Kind::Bytes, Kind::Bytes, Kind::Bytes],
      NetOp::Hid => &[Kind::Number, Kind::Number, Kind::Str, Kind::Bytes],
      NetOp::HidNow => &[Kind::Number, Kind::Number, Kind::Bytes],
      NetOp::Usb => &[
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Bytes,
      ],
      NetOp::UsbNow => &[Kind::Number, Kind::Number, Kind::Number, Kind::Bytes],
      NetOp::Fh => &[
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Bytes,
      ],
      NetOp::Read | NetOp::Limit => &[Kind::Number, Kind::Number, Kind::Number],
      NetOp::Write | NetOp::WsEnd => &[Kind::Number, Kind::Bytes],
      NetOp::Secure => &[Kind::Number, Kind::Bytes, Kind::Bytes],
      NetOp::WsWrite => &[Kind::Number, Kind::Number, Kind::Bytes],
      NetOp::Address | NetOp::Stream | NetOp::WsOpen => &[Kind::Number, Kind::Number],
      NetOp::Keep => &[Kind::Number, Kind::Str],
      NetOp::ConnectUnix => &[Kind::Str, Kind::Number],
      NetOp::ListenUnix => &[Kind::Str],
      NetOp::WriteFds => &[Kind::Number, Kind::Bytes, Kind::Str],
      NetOp::Fd => &[Kind::Number, Kind::Number],
      NetOp::Take => &[Kind::Str, Kind::Number, Kind::Number],
      // What (PBKDF2 or scrypt), the password, the salt, three parameters, and the length.
      NetOp::Kdf => &[
        Kind::Number,
        Kind::Bytes,
        Kind::Bytes,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
      ],
    }
  }

  /// Whether it gives a task (of the leaves' `{ ok, n, data, code }`): all but `close`,
  /// the others that give a number, and those that give a string.
  pub(crate) fn is_async(self) -> bool {
    !self.gives_number() && !self.gives_text()
  }

  pub(crate) fn gives_text(self) -> bool {
    matches!(
      self,
      NetOp::Address | NetOp::Secure | NetOp::Problem | NetOp::WsKey | NetOp::WsAnswer
    )
  }

  pub(crate) fn gives_number(self) -> bool {
    matches!(
      self,
      NetOp::Close
        | NetOp::HidNow
        | NetOp::UsbNow
        | NetOp::Fd
        | NetOp::Log
        | NetOp::Limit
        | NetOp::Keep
        | NetOp::Take
        | NetOp::Turned
        | NetOp::Within
        | NetOp::Sample
        | NetOp::Paired
        | NetOp::AwaitTurn
        | NetOp::Spawn
        | NetOp::Stream
        | NetOp::Stop
        | NetOp::End
        | NetOp::Stdin
        | NetOp::SignalSet
        | NetOp::SignalDone
        | NetOp::SignalChild
        | NetOp::ExitBy
        | NetOp::FhClose
        | NetOp::WsOpen
        | NetOp::WsEnd
    )
  }
}

/// The `sqlite` module's leaves (`__sqlite_open`, ...), which a C runtime over SQLite
/// implements (`llvm::sqlite`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SqliteOp {
  Open,
  Close,
  Code,
  Message,
  Exec,
  Prepare,
  BindNull,
  BindNumber,
  BindText,
  BindBytes,
  Step,
  Columns,
  Name,
  TooLarge,
  Kind,
  Number,
  Text,
  Bytes,
  Changes,
  LastId,
  Finish,
}

impl SqliteOp {
  const ALL: [SqliteOp; 21] = [
    SqliteOp::Open,
    SqliteOp::Close,
    SqliteOp::Code,
    SqliteOp::Message,
    SqliteOp::Exec,
    SqliteOp::Prepare,
    SqliteOp::BindNull,
    SqliteOp::BindNumber,
    SqliteOp::BindText,
    SqliteOp::BindBytes,
    SqliteOp::Step,
    SqliteOp::Columns,
    SqliteOp::Name,
    SqliteOp::TooLarge,
    SqliteOp::Kind,
    SqliteOp::Number,
    SqliteOp::Text,
    SqliteOp::Bytes,
    SqliteOp::Changes,
    SqliteOp::LastId,
    SqliteOp::Finish,
  ];

  /// The leaf `name` is (`__sqlite_step` is `Step`).
  pub(crate) fn leaf(name: &str) -> Option<SqliteOp> {
    let name = name.strip_prefix("__sqlite_")?;
    SqliteOp::ALL.into_iter().find(|op| op.name() == name)
  }

  /// Its name: the leaf's without `__sqlite_`, and the C function's without `ds_sqlite_`.
  pub(crate) fn name(self) -> &'static str {
    match self {
      SqliteOp::Open => "open",
      SqliteOp::Close => "close",
      SqliteOp::Code => "code",
      SqliteOp::Message => "message",
      SqliteOp::Exec => "exec",
      SqliteOp::Prepare => "prepare",
      SqliteOp::BindNull => "bind_null",
      SqliteOp::BindNumber => "bind_number",
      SqliteOp::BindText => "bind_text",
      SqliteOp::BindBytes => "bind_bytes",
      SqliteOp::Step => "step",
      SqliteOp::Columns => "columns",
      SqliteOp::Name => "name",
      SqliteOp::TooLarge => "too_large",
      SqliteOp::Kind => "kind",
      SqliteOp::Number => "number",
      SqliteOp::Text => "text",
      SqliteOp::Bytes => "bytes",
      SqliteOp::Changes => "changes",
      SqliteOp::LastId => "last_id",
      SqliteOp::Finish => "finish",
    }
  }

  /// What it takes: the database's handle first, for all but `open`.
  pub(crate) fn params(self) -> &'static [Kind] {
    match self {
      SqliteOp::Open => &[Kind::Str],
      SqliteOp::Close
      | SqliteOp::Code
      | SqliteOp::Message
      | SqliteOp::Step
      | SqliteOp::Columns
      | SqliteOp::TooLarge
      | SqliteOp::Changes
      | SqliteOp::LastId
      | SqliteOp::Finish => &[Kind::Number],
      SqliteOp::Exec | SqliteOp::Prepare => &[Kind::Number, Kind::Str],
      SqliteOp::BindNull
      | SqliteOp::Name
      | SqliteOp::Kind
      | SqliteOp::Number
      | SqliteOp::Text
      | SqliteOp::Bytes => &[Kind::Number, Kind::Number],
      SqliteOp::BindNumber => &[Kind::Number, Kind::Number, Kind::Number],
      SqliteOp::BindText => &[Kind::Number, Kind::Number, Kind::Str],
      SqliteOp::BindBytes => &[Kind::Number, Kind::Number, Kind::Bytes],
    }
  }

  /// What it gives.
  pub(crate) fn gives(self) -> Kind {
    match self {
      SqliteOp::Message | SqliteOp::Name | SqliteOp::Text => Kind::Str,
      SqliteOp::Bytes => Kind::Bytes,
      _ => Kind::Number,
    }
  }
}

/// The `window` module's leaves (`__window_open`, ...), which a C runtime over SDL
/// implements (`llvm::window`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum WindowOp {
  Open,
  Hidden,
  Why,
  Message,
  Close,
  IsOpen,
  Gather,
  Next,
  Field,
  Text,
  Send,
  Down,
  Show,
  Shown,
  ShownSize,
  Size,
  Preference,
  Title,
  Typing,
  TypingAt,
  SetCursor,
  Cursor,
  SetVisible,
  Visible,
  Clipboard,
  Copy,
  Describes,
  Describe,
  Described,
  KeepDescribed,
  Descriptions,
  System,
  Pad,
  PadName,
  Rumble,
  Wait,
  Frame,
}

impl WindowOp {
  const ALL: [WindowOp; 37] = [
    WindowOp::Open,
    WindowOp::Hidden,
    WindowOp::Why,
    WindowOp::Message,
    WindowOp::Close,
    WindowOp::IsOpen,
    WindowOp::Gather,
    WindowOp::Next,
    WindowOp::Field,
    WindowOp::Text,
    WindowOp::Send,
    WindowOp::Down,
    WindowOp::Show,
    WindowOp::Shown,
    WindowOp::ShownSize,
    WindowOp::Size,
    WindowOp::Preference,
    WindowOp::Title,
    WindowOp::Typing,
    WindowOp::TypingAt,
    WindowOp::SetCursor,
    WindowOp::Cursor,
    WindowOp::SetVisible,
    WindowOp::Visible,
    WindowOp::Clipboard,
    WindowOp::Copy,
    WindowOp::Describes,
    WindowOp::Describe,
    WindowOp::Described,
    WindowOp::KeepDescribed,
    WindowOp::Descriptions,
    WindowOp::System,
    WindowOp::Pad,
    WindowOp::PadName,
    WindowOp::Rumble,
    WindowOp::Wait,
    WindowOp::Frame,
  ];

  /// The leaf `name` is (`__window_show` is `Show`).
  pub(crate) fn leaf(name: &str) -> Option<WindowOp> {
    let name = name.strip_prefix("__window_")?;
    WindowOp::ALL.into_iter().find(|op| op.name() == name)
  }

  /// Its name: the leaf's without `__window_`, and the C function's without `ds_window_`.
  pub(crate) fn name(self) -> &'static str {
    match self {
      WindowOp::Open => "open",
      WindowOp::Hidden => "hidden",
      WindowOp::Why => "why",
      WindowOp::Message => "message",
      WindowOp::Close => "close",
      WindowOp::IsOpen => "is_open",
      WindowOp::Gather => "gather",
      WindowOp::Next => "next",
      WindowOp::Field => "field",
      WindowOp::Text => "text",
      WindowOp::Send => "send",
      WindowOp::Down => "down",
      WindowOp::Show => "show",
      WindowOp::Shown => "shown",
      WindowOp::ShownSize => "shown_size",
      WindowOp::Size => "size",
      WindowOp::Preference => "preference",
      WindowOp::Title => "title",
      WindowOp::Typing => "typing",
      WindowOp::TypingAt => "typing_at",
      WindowOp::SetCursor => "set_cursor",
      WindowOp::Cursor => "cursor",
      WindowOp::SetVisible => "set_visible",
      WindowOp::Visible => "visible",
      WindowOp::Clipboard => "clipboard",
      WindowOp::Copy => "copy",
      WindowOp::Describes => "describes",
      WindowOp::Describe => "describe",
      WindowOp::Described => "described",
      WindowOp::KeepDescribed => "keep_described",
      WindowOp::Descriptions => "descriptions",
      WindowOp::System => "system",
      WindowOp::Pad => "pad",
      WindowOp::PadName => "pad_name",
      WindowOp::Rumble => "rumble",
      WindowOp::Wait => "wait",
      WindowOp::Frame => "frame",
    }
  }

  /// What it takes: the window's handle first, for all but the two that open one and the two
  /// that say why it couldn't be.
  pub(crate) fn params(self) -> &'static [Kind] {
    match self {
      WindowOp::Open => &[
        Kind::Str,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
      ],
      WindowOp::Hidden | WindowOp::Pad => &[Kind::Number, Kind::Number, Kind::Number],
      WindowOp::Rumble => &[
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
      ],
      WindowOp::Field
      | WindowOp::Down
      | WindowOp::ShownSize
      | WindowOp::Size
      | WindowOp::Preference
      | WindowOp::Typing
      | WindowOp::SetCursor
      | WindowOp::System
      | WindowOp::PadName
      | WindowOp::SetVisible => &[Kind::Number, Kind::Number],
      WindowOp::TypingAt => &[Kind::Number, Kind::Number, Kind::Number, Kind::Number],
      WindowOp::Why | WindowOp::Message => &[],
      WindowOp::Close
      | WindowOp::IsOpen
      | WindowOp::Gather
      | WindowOp::Next
      | WindowOp::Text
      | WindowOp::Shown
      | WindowOp::Clipboard
      | WindowOp::Describes
      | WindowOp::Described
      | WindowOp::KeepDescribed
      | WindowOp::Descriptions
      | WindowOp::Cursor
      | WindowOp::Visible
      | WindowOp::Wait
      | WindowOp::Frame => &[Kind::Number],
      WindowOp::Send => &[
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Str,
      ],
      WindowOp::Show => &[
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Bytes,
        Kind::Number,
      ],
      WindowOp::Title | WindowOp::Copy | WindowOp::Describe => &[Kind::Number, Kind::Str],
    }
  }

  /// What it gives.
  pub(crate) fn gives(self) -> Kind {
    match self {
      WindowOp::Message | WindowOp::Text | WindowOp::Described | WindowOp::PadName => Kind::Str,
      WindowOp::Shown | WindowOp::Clipboard => Kind::Bytes,
      _ => Kind::Number,
    }
  }
}

/// The `audio` module's leaves (`__audio_open`, ...), which a C runtime over SDL
/// implements (`llvm::audio`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum AudioOp {
  Open,
  Hidden,
  Why,
  Message,
  Devices,
  Close,
  IsOpen,
  Play,
  Push,
  Stop,
  Playing,
  Left,
  Wait,
  Volume,
  VoiceVolume,
  Speed,
  Pause,
  Pass,
  Next,
  Given,
  GivenPcm,
  MicOpen,
  MicHidden,
  MicHear,
  MicTake,
  MicWait,
  MicIsOpen,
  MicClose,
}

impl AudioOp {
  const ALL: [AudioOp; 28] = [
    AudioOp::Open,
    AudioOp::Hidden,
    AudioOp::Why,
    AudioOp::Message,
    AudioOp::Devices,
    AudioOp::Close,
    AudioOp::IsOpen,
    AudioOp::Play,
    AudioOp::Push,
    AudioOp::Stop,
    AudioOp::Playing,
    AudioOp::Left,
    AudioOp::Wait,
    AudioOp::Volume,
    AudioOp::VoiceVolume,
    AudioOp::Speed,
    AudioOp::Pause,
    AudioOp::Pass,
    AudioOp::Next,
    AudioOp::Given,
    AudioOp::GivenPcm,
    AudioOp::MicOpen,
    AudioOp::MicHidden,
    AudioOp::MicHear,
    AudioOp::MicTake,
    AudioOp::MicWait,
    AudioOp::MicIsOpen,
    AudioOp::MicClose,
  ];

  /// The leaf `name` is (`__audio_play` is `Play`).
  pub(crate) fn leaf(name: &str) -> Option<AudioOp> {
    let name = name.strip_prefix("__audio_")?;
    AudioOp::ALL.into_iter().find(|op| op.name() == name)
  }

  /// Its name: the leaf's without `__audio_`, and the C function's without `ds_audio_`.
  pub(crate) fn name(self) -> &'static str {
    match self {
      AudioOp::Open => "open",
      AudioOp::Hidden => "hidden",
      AudioOp::Why => "why",
      AudioOp::Message => "message",
      AudioOp::Devices => "devices",
      AudioOp::Close => "close",
      AudioOp::IsOpen => "is_open",
      AudioOp::Play => "play",
      AudioOp::Push => "push",
      AudioOp::Stop => "stop",
      AudioOp::Playing => "playing",
      AudioOp::Left => "left",
      AudioOp::Wait => "wait",
      AudioOp::Volume => "volume",
      AudioOp::VoiceVolume => "voice_volume",
      AudioOp::Speed => "speed",
      AudioOp::Pause => "pause",
      AudioOp::Pass => "pass",
      AudioOp::Next => "next",
      AudioOp::Given => "given",
      AudioOp::GivenPcm => "given_pcm",
      AudioOp::MicOpen => "mic_open",
      AudioOp::MicHidden => "mic_hidden",
      AudioOp::MicHear => "mic_hear",
      AudioOp::MicTake => "mic_take",
      AudioOp::MicWait => "mic_wait",
      AudioOp::MicIsOpen => "mic_is_open",
      AudioOp::MicClose => "mic_close",
    }
  }

  /// What it takes: the handle of the speakers, of what's playing or of the microphone first, for all but those that open some or
  /// say something of them all.
  pub(crate) fn params(self) -> &'static [Kind] {
    match self {
      AudioOp::Open => &[Kind::Str],
      AudioOp::Why | AudioOp::Message => &[],
      AudioOp::MicOpen => &[Kind::Str, Kind::Number, Kind::Number],
      AudioOp::Hidden
      | AudioOp::Devices
      | AudioOp::Close
      | AudioOp::IsOpen
      | AudioOp::Stop
      | AudioOp::Playing
      | AudioOp::Left
      | AudioOp::Wait
      | AudioOp::Next
      | AudioOp::GivenPcm
      | AudioOp::MicIsOpen
      | AudioOp::MicClose => &[Kind::Number],
      AudioOp::Play => &[
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Bytes,
        Kind::Number,
        Kind::Number,
        Kind::Number,
        Kind::Number,
      ],
      AudioOp::Push | AudioOp::MicHear => &[Kind::Number, Kind::Bytes],
      AudioOp::Volume
      | AudioOp::VoiceVolume
      | AudioOp::Speed
      | AudioOp::Pause
      | AudioOp::Pass
      | AudioOp::Given
      | AudioOp::MicHidden
      | AudioOp::MicTake
      | AudioOp::MicWait => &[Kind::Number, Kind::Number],
    }
  }

  /// What it gives.
  pub(crate) fn gives(self) -> Kind {
    match self {
      AudioOp::Message | AudioOp::Devices => Kind::Str,
      AudioOp::GivenPcm | AudioOp::MicTake => Kind::Bytes,
      _ => Kind::Number,
    }
  }
}

/// The `compress` module's leaves (`__compress_deflate`, ...), which a C runtime over zlib
/// implements (`llvm::compress`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CompressOp {
  Deflate,
  Inflate,
  InflateAt,
  Used,
  Failure,
  Crc32,
  Adler32,
}

impl CompressOp {
  pub(crate) const ALL: [CompressOp; 7] = [
    CompressOp::Deflate,
    CompressOp::Inflate,
    CompressOp::InflateAt,
    CompressOp::Used,
    CompressOp::Failure,
    CompressOp::Crc32,
    CompressOp::Adler32,
  ];

  /// The leaf `name` is (`__compress_inflate` is `Inflate`).
  pub(crate) fn leaf(name: &str) -> Option<CompressOp> {
    let name = name.strip_prefix("__compress_")?;
    CompressOp::ALL.into_iter().find(|op| op.name() == name)
  }

  /// Its name: the leaf's without `__compress_`, and the C function's without
  /// `ds_compress_`.
  pub(crate) fn name(self) -> &'static str {
    match self {
      CompressOp::Deflate => "deflate",
      CompressOp::Inflate => "inflate",
      CompressOp::InflateAt => "inflate_at",
      CompressOp::Used => "used",
      CompressOp::Failure => "failure",
      CompressOp::Crc32 => "crc32",
      CompressOp::Adler32 => "adler32",
    }
  }

  /// What it takes: the data, then for `deflate` the level and format, and for `inflate`
  /// the format and the most bytes it may give (none when below 0); `inflate_at` takes where
  /// to start before those.
  pub(crate) fn params(self) -> &'static [Kind] {
    match self {
      CompressOp::Deflate => &[Kind::Bytes, Kind::Number, Kind::Number],
      CompressOp::Inflate => &[Kind::Bytes, Kind::Number, Kind::Number],
      CompressOp::InflateAt => &[Kind::Bytes, Kind::Number, Kind::Number, Kind::Number],
      CompressOp::Failure | CompressOp::Used => &[],
      CompressOp::Crc32 | CompressOp::Adler32 => &[Kind::Bytes],
    }
  }

  /// What it gives.
  pub(crate) fn gives(self) -> Kind {
    match self {
      CompressOp::Deflate | CompressOp::Inflate | CompressOp::InflateAt => Kind::Bytes,
      CompressOp::Failure => Kind::Str,
      CompressOp::Crc32 | CompressOp::Adler32 | CompressOp::Used => Kind::Number,
    }
  }
}

/// The `big` module's leaves (`__big_add`, ...), which a C runtime implements (`llvm::big`). A
/// `BigInt`'s digits are bytes.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum BigOp {
  Of,
  OfU64,
  Add,
  Sub,
  Mul,
  Div,
  Rem,
  Neg,
  Compare,
  Sign,
  Bits,
  Shift,
  Near,
  Pow,
  PowMod,
  Gcd,
  Inverse,
  Sqrt,
  Misread,
  Parse,
  Text,
  FromBytes,
  ToBytes,
  ToI64,
  ToF64,
}

impl BigOp {
  pub(crate) const ALL: [BigOp; 25] = [
    BigOp::Of,
    BigOp::OfU64,
    BigOp::Add,
    BigOp::Sub,
    BigOp::Mul,
    BigOp::Div,
    BigOp::Rem,
    BigOp::Neg,
    BigOp::Compare,
    BigOp::Sign,
    BigOp::Bits,
    BigOp::Shift,
    BigOp::Near,
    BigOp::Pow,
    BigOp::PowMod,
    BigOp::Gcd,
    BigOp::Inverse,
    BigOp::Sqrt,
    BigOp::Misread,
    BigOp::Parse,
    BigOp::Text,
    BigOp::FromBytes,
    BigOp::ToBytes,
    BigOp::ToI64,
    BigOp::ToF64,
  ];

  /// The leaf `name` is (`__big_add` is `Add`).
  pub(crate) fn leaf(name: &str) -> Option<BigOp> {
    let name = name.strip_prefix("__big_")?;
    BigOp::ALL.into_iter().find(|op| op.name() == name)
  }

  /// Its name: the leaf's without `__big_`, and the C function's without `ds_big_`.
  pub(crate) fn name(self) -> &'static str {
    match self {
      BigOp::Of => "of",
      BigOp::OfU64 => "of_u64",
      BigOp::Add => "add",
      BigOp::Sub => "sub",
      BigOp::Mul => "mul",
      BigOp::Div => "div",
      BigOp::Rem => "rem",
      BigOp::Neg => "neg",
      BigOp::Compare => "compare",
      BigOp::Sign => "sign",
      BigOp::Bits => "bits",
      BigOp::Shift => "shift",
      BigOp::Near => "near",
      BigOp::Pow => "pow",
      BigOp::PowMod => "pow_mod",
      BigOp::Gcd => "gcd",
      BigOp::Inverse => "inverse",
      BigOp::Sqrt => "sqrt",
      BigOp::Misread => "misread",
      BigOp::Parse => "parse",
      BigOp::Text => "text",
      BigOp::FromBytes => "from_bytes",
      BigOp::ToBytes => "to_bytes",
      BigOp::ToI64 => "to_i64",
      BigOp::ToF64 => "to_f64",
    }
  }

  /// What it takes.
  pub(crate) fn params(self) -> &'static [Kind] {
    match self {
      BigOp::Of => &[Kind::Num(tycheck::typed_hir::NumTy::I64)],
      BigOp::OfU64 => &[Kind::Num(tycheck::typed_hir::NumTy::U64)],
      BigOp::Add
      | BigOp::Sub
      | BigOp::Mul
      | BigOp::Div
      | BigOp::Rem
      | BigOp::Compare
      | BigOp::Gcd
      | BigOp::Inverse => &[Kind::Bytes, Kind::Bytes],
      BigOp::Neg | BigOp::Sign | BigOp::Bits | BigOp::Sqrt | BigOp::ToI64 | BigOp::ToF64 => {
        &[Kind::Bytes]
      }
      BigOp::PowMod => &[Kind::Bytes, Kind::Bytes, Kind::Bytes],
      BigOp::Shift | BigOp::Near | BigOp::Pow | BigOp::Text | BigOp::FromBytes => {
        &[Kind::Bytes, Kind::Number]
      }
      BigOp::Misread | BigOp::Parse => &[Kind::Str, Kind::Number],
      BigOp::ToBytes => &[Kind::Bytes, Kind::Number, Kind::Number],
    }
  }

  /// What it gives.
  pub(crate) fn gives(self) -> Kind {
    match self {
      BigOp::Compare | BigOp::Sign | BigOp::Bits | BigOp::Misread | BigOp::ToF64 => Kind::Number,
      BigOp::Text => Kind::Str,
      BigOp::ToI64 => Kind::Num(tycheck::typed_hir::NumTy::I64),
      _ => Kind::Bytes,
    }
  }
}

/// The `crypto` module's leaves (`__crypto_sha256`, ...), which a C runtime over Mbed TLS
/// implements (`llvm::crypto`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CryptoOp {
  Sha256,
  Sha512,
  HmacSha256,
  HmacSha512,
  Equal,
  Sha1,
  Start,
  StartChecked,
  Add,
  End,
  Attacked,
}

impl CryptoOp {
  pub(crate) const ALL: [CryptoOp; 11] = [
    CryptoOp::Sha256,
    CryptoOp::Sha512,
    CryptoOp::HmacSha256,
    CryptoOp::HmacSha512,
    CryptoOp::Equal,
    CryptoOp::Sha1,
    CryptoOp::Start,
    CryptoOp::StartChecked,
    CryptoOp::Add,
    CryptoOp::End,
    CryptoOp::Attacked,
  ];

  /// The leaf `name` is (`__crypto_sha256` is `Sha256`).
  pub(crate) fn leaf(name: &str) -> Option<CryptoOp> {
    let name = name.strip_prefix("__crypto_")?;
    CryptoOp::ALL.into_iter().find(|op| op.name() == name)
  }

  /// Its name: the leaf's without `__crypto_`, and the C function's without `ds_crypto_`.
  pub(crate) fn name(self) -> &'static str {
    match self {
      CryptoOp::Sha256 => "sha256",
      CryptoOp::Sha512 => "sha512",
      CryptoOp::HmacSha256 => "hmac_sha256",
      CryptoOp::HmacSha512 => "hmac_sha512",
      CryptoOp::Equal => "equal",
      CryptoOp::Sha1 => "sha1",
      CryptoOp::Start => "start",
      CryptoOp::StartChecked => "start_checked",
      CryptoOp::Add => "add",
      CryptoOp::End => "end",
      CryptoOp::Attacked => "attacked",
    }
  }

  /// What it takes.
  pub(crate) fn params(self) -> &'static [Kind] {
    match self {
      CryptoOp::Sha1 | CryptoOp::Sha256 | CryptoOp::Sha512 | CryptoOp::End | CryptoOp::Attacked => {
        &[Kind::Bytes]
      }
      CryptoOp::HmacSha256 | CryptoOp::HmacSha512 | CryptoOp::Equal | CryptoOp::Add => {
        &[Kind::Bytes, Kind::Bytes]
      }
      CryptoOp::Start => &[Kind::Number],
      CryptoOp::StartChecked => &[],
    }
  }

  /// What it gives: bytes, or for `equal` and `attacked` 1 or 0.
  pub(crate) fn gives(self) -> Kind {
    match self {
      CryptoOp::Equal | CryptoOp::Attacked => Kind::Number,
      _ => Kind::Bytes,
    }
  }
}

/// One instruction, defining `dest` if it produces a value.
/// What's done to a map (`maps.rs`). `set`, `remove` and `emptied` change it in place when
/// nothing else holds it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum MapOp {
  /// How many keys, an integer.
  Len,
  /// Where the key is, an integer, or -1.
  Find,
  /// The hash of the key, an integer.
  Hash,
  /// `Find`, with the key's hash after it.
  FindHashed,
  /// The value where `Find` said.
  ValueAt,
  /// The map with the value at the key.
  Set,
  /// `Set`, with the key's hash after the value, then where `Find` said the key is.
  SetAt,
  /// The map without the key.
  Remove,
  /// The map without its hold on the value at the key, until it's set. Every key stays where
  /// `Find` said it is.
  Emptied,
  /// `Emptied`, given where `Find` said the key is rather than the key.
  EmptiedAt,
  /// Arrays of its keys, values, and `{ key, value }`s. The last two take the map: when nothing else
  /// holds it, what's in it moves to the array.
  Keys,
  Values,
  Entries,
}

impl MapOp {
  pub(crate) fn name(self) -> &'static str {
    match self {
      MapOp::Len => "len",
      MapOp::Find => "find",
      MapOp::Hash => "hash",
      MapOp::FindHashed => "find_hashed",
      MapOp::ValueAt => "value_at",
      MapOp::Set => "set",
      MapOp::SetAt => "set_at",
      MapOp::Remove => "remove",
      MapOp::Emptied => "emptied",
      MapOp::EmptiedAt => "emptied_at",
      MapOp::Keys => "keys",
      MapOp::Values => "values",
      MapOp::Entries => "entries",
    }
  }
}

/// What's done to a channel (`channels.rs`, and the C runtime `channel.c`). The channel is
/// the first operand.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ChannelOp {
  /// A new, empty channel. No operands.
  New,
  /// How many values are in it, an integer.
  Len,
  /// Puts the value (the second operand, which it takes) at the back: a boolean, false if
  /// the channel is closed and the value dropped.
  Send,
  /// Claims the value at the front for the `Take` after it: a boolean, false if there's none
  /// that isn't claimed already.
  Claim,
  /// Takes the value at the front, which must be there, claimed.
  Take,
  /// Whether it's closed, a boolean.
  Closed,
  /// Closes it: a boolean, false if it was already.
  Close,
  /// A task that ends when a value is sent or it's closed (at once if either is so).
  Wait,
  /// The channel as one of another kind: one made without saying what it carries
  /// (`channel()`'s), where it's said. The same pointer; it takes the operand.
  As,
  /// For `Shared`, whose value is one in a channel: before it's read, or changed (`true`), waits until
  /// nothing changes it, or uses it at all. A boolean, false if this thread is using a `Shared` already.
  Enter(bool),
  /// After it's been read, or changed: a boolean, always true.
  Leave(bool),
  /// The value at the front, which stays. There must be one, and nothing taking it.
  Peek,
}

impl ChannelOp {
  pub(crate) fn name(self) -> &'static str {
    match self {
      ChannelOp::New => "new",
      ChannelOp::Len => "length",
      ChannelOp::Send => "send",
      ChannelOp::Claim => "claim",
      ChannelOp::Take => "take",
      ChannelOp::Closed => "closed",
      ChannelOp::Close => "close",
      ChannelOp::Wait => "wait",
      ChannelOp::As => "as",
      ChannelOp::Enter(false) => "enter_reading",
      ChannelOp::Enter(true) => "enter_changing",
      ChannelOp::Leave(false) => "leave_reading",
      ChannelOp::Leave(true) => "leave_changing",
      ChannelOp::Peek => "peek",
    }
  }
}

/// What's done for the `thread` module (`llvm::threads`, and the C runtime `thread.c`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum ThreadOp {
  /// Starts function version `entry` (a thread's entry: `lower::thread_entry`) on a thread,
  /// with the function value, which it takes: a task for what the function returns. The thread is
  /// one of the pool's, or if the second is true, one apart from it.
  Start(String, bool),
  /// How many processors the program may use: a number.
  Processors,
  /// In a thread's entry, the function value `Start` was given, from the integer address the
  /// entry was given (which it frees).
  Take,
  /// In a thread's entry, whether its task has been cancelled (the id, a number): a boolean.
  Stopping,
  /// In a thread's entry, runs the thread's tasks until none are left: all that the function
  /// started. (With the function's own task, if it gave one.)
  Loop,
  /// In a thread's entry, whether a task (that's over) has a value: a boolean, false if it was
  /// cancelled.
  Ended,
  /// In a thread's entry, the value (the second operand, which it takes) put in the job's
  /// task (the job's address, an integer), or dropped if the task's been cancelled.
  Done,
}

impl ThreadOp {
  pub(crate) fn name(&self) -> &'static str {
    match self {
      ThreadOp::Start(..) => "start",
      ThreadOp::Processors => "processors",
      ThreadOp::Take => "take",
      ThreadOp::Stopping => "stopping",
      ThreadOp::Done => "done",
      ThreadOp::Loop => "loop",
      ThreadOp::Ended => "ended",
    }
  }
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Inst {
  pub(crate) dest: Option<Var>,
  pub(crate) op: Op,
  /// Where the code it's lowered from is written, when debug info is being written. One
  /// without a place (as the reference counting inserted later) is at the place before it.
  pub(crate) at: Option<Place>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum ArithOp {
  Add,
  Sub,
  Mul,
  Div,
  Rem,
  /// The bitwise operators, on integers only. A shift's amount is of the left side's
  /// kind, and checked to be less than its width before.
  And,
  Or,
  Xor,
  Shl,
  Shr,
}

/// What's done with `simd`'s vectors, and the masks that comparing them gives (docs/design/simd.md). What's read or
/// written is known to be there, and what's worked out to fit: lowering checks it first.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum VectorOp {
  /// `(x)`: that number, as many times as the destination has.
  Splat,
  /// As many numbers as the destination has: those.
  Of,
  /// `(xs, i)`: the numbers of an array, or `u8`s of bytes, from an integer index.
  Load,
  /// `(v, i)`: the number, or a mask's answer, at an integer index.
  At,
  /// `(a, b)`: of each two numbers. Integers wrap, as they do in [`Op::Arith`]. Shifts are by a vector as well, of amounts
  /// that are known to be fewer than there are bits. `And`, `Or` and `Xor` take two masks too.
  Arith(ArithOp),
  /// `(a, b)`: whether `Arith` of these integers (`Add`, `Sub` or `Mul`) fits, for each two.
  Fits(ArithOp),
  /// `(a, b)`: `Add` or `Sub` of each two integers, or the end of the type that it goes past.
  Saturating(ArithOp),
  /// `(v)`: of floats.
  Neg,
  /// `(a, b, c)`: `a * b + c` of each three. It's rounded once in a function for processors that can, and twice in
  /// others.
  MulAdd,
  /// `(v)`: all of its numbers added up. Floats are in an order that's the same everywhere (`llvm::vectors`). Integers
  /// wrap.
  Sum,
  /// `(v)`: whether the sum of these integers fits their type.
  SumFits,
  /// `(a, b)`: the smaller of each two, as `math`'s `min` has it.
  Min,
  Max,
  /// `(v)`: each without its sign.
  Abs,
  Sqrt,
  /// `(v)`: the smallest of them.
  MinLane,
  MaxLane,
  /// `(a, b)`: a mask of whether each is less than the other.
  Less,
  AtMost,
  Same,
  /// `(mask)`: each answer the other way.
  Not,
  /// `(mask)`: whether any is `true`.
  Any,
  All,
  /// `(mask)`: how many are, an `i32`.
  Count,
  /// `(mask, a, b)`: each number of `a` where the answer is `true`, and that of `b` where it isn't.
  Choose,
  /// `(v)`: each number as the destination's type, as [`Op::Convert`] makes it.
  Convert,
  /// `(v)`: the first half of its numbers.
  Low,
  High,
  /// `(a, b)`: the numbers of one and then the other.
  Join,
  /// `(a, b)`: the first of one, the first of the other, the second of one, and so on.
  Interleave,
  /// `(v)`: its numbers at these places, which it has.
  Swizzle(Box<[u8]>),
  /// `(a, b)`: the products of each four `u8`s with four `i8`s, added up as an `i32`.
  Dot4,
  /// `(a, b)`: the products of each two `i16`s with two others, added up as an `i32`. The one sum that doesn't fit wraps
  /// to the least there is, which no other gives.
  Dot2,
  /// `(table, places)`: which of 16 numbers of a byte is at each of these `u8`s, all under 16.
  Lookup,
}

/// A comparison. On numbers, booleans (`Eq`/`Ne` only) or strings, by the operands' kind.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CmpOp {
  Eq,
  Ne,
  Lt,
  Le,
  Gt,
  Ge,
}

/// The steps of cutting a string at another that isn't empty, one piece at a time (see
/// [`stream_splits`]). Where a piece starts and ends are in bytes.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SplitOp {
  /// `(text, by)`: how many pieces there are.
  Count,
  /// `(text, by, from)`: where the piece that starts at `from` ends, which is the string's end
  /// for the last. With what it's cut at, if that's one byte.
  End(Option<u8>),
  /// `(text, from, end)`: the piece, as a new string.
  Piece,
  /// `(text, by, end)`: where the piece after the one that ends at `end` starts, or -1 if
  /// there's none.
  Next,
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) enum Op {
  /// Debug info only: the source name `.0` is `.1` from here on, for debuggers to show. It
  /// reads nothing as far as other passes are concerned (it's no use of the value, and
  /// keeps nothing alive), and gives nothing.
  DebugBind(String, Var),
  // Constants. A string constant is static: never counted or freed.
  Number(f64),
  /// A number of the destination's number kind (an integer's value, or an `f32`'s).
  NumConst(tycheck::typed_hir::Num),
  Bool(bool),
  Str(String),
  /// Bytes known while compiling, static as a string constant is.
  Bytes(Vec<u8>),

  // Numbers and booleans.
  /// On two numbers of one kind. On integers it wraps: lowering checks `ArithOk` first,
  /// and only works it out where that holds (a division by zero is never made).
  Arith(ArithOp, Var, Var),
  /// Whether `Arith` on two integers gives what it means: no overflow, and for `/` and `%`
  /// no division by zero (nor the smallest value over -1).
  ArithOk(ArithOp, Var, Var),
  /// A number as the destination's number kind, as `as` makes it: a float to an integer
  /// truncates and saturates (`NaN` is 0), an integer to a narrower one wraps.
  Convert(Var),
  /// A float's bits as the destination's unsigned integer kind of its width, or an
  /// unsigned integer's as the float: `to_bits` and `from_bits`. A NaN's bits are the one
  /// NaN with only its quiet bit set.
  BitCast(Var),
  Neg(Var),
  /// The place of the highest bit that's set in an integer that isn't 0, from 0.
  TopBit(Var),
  /// The same integer, as one that LLVM knows nothing about.
  Opaque(Var),
  /// The same value, of any kind, with nothing known about it or what it points to (`bench`'s
  /// `hidden`). Unlike `Opaque` it counts as doing something, so that it's done where it's
  /// written, as many times as that is.
  Hidden(Var),
  /// A calculation on numbers LLVM has an intrinsic for: `llvm.sqrt.f64` of one number,
  /// or `llvm.pow.f64` of two (the `math` module's leaves).
  NumberIntrinsic(&'static str, Vec<Var>),
  Not(Var),
  /// The second if the first, a boolean, is true, or else the third: two numbers of a kind, two
  /// lengths or indexes, or two booleans. Both are there already, so there's no branch.
  Choose(Var, Var, Var),
  /// Numbers, booleans or strings, by the operands' kind; bytes, only `==` and `!=`.
  Compare(CmpOp, Var, Var),

  // Strings.
  /// `a + b` on strings, or on bytes.
  Concat(Var, Var),
  /// A number as a new string, written as JavaScript writes it (`"count: " + 3`).
  NumberToString(Var),
  /// A step of cutting a string as a loop comes to its pieces.
  Split(SplitOp, Vec<Var>),
  /// A string's built-in method (`llvm::string_methods`): the string, then its arguments.
  StrMethod {
    method: crate::llvm::string_methods::StrMethod,
    args: Vec<Var>,
  },
  /// How many bytes, as an integer.
  BytesLen(Var),
  /// The byte at an integer index, as a number. Not checked, as for `ArrayGet`.
  ByteAt(Var, Var),
  /// A bytes method (`llvm::bytes_methods`): the bytes (or for `xs.to_bytes()`'s steps,
  /// the array), then the arguments.
  BytesMethod {
    method: crate::llvm::bytes_methods::BytesMethod,
    args: Vec<Var>,
  },
  /// Deep equality of two arrays or objects of the same kind (`llvm::values`).
  Equal(Var, Var),
  /// A new array of the first array's elements, then the second's (`[1] + [2]`).
  ArrayJoin(Var, Var),
  /// A new array of an array's elements from an integer index up to an integer count from
  /// the end (`...rest`).
  ArrayRest(Var, Var, Var),
  /// The positions of an array's elements (numbers, or strings) in order, as a new array:
  /// largest first if the bool is true.
  ArrayOrder(Var, Var),
  /// An array's elements, all numbers, in that order, as a new array of the same kind.
  ArraySorted(Var, Var),
  /// The dot product of two arrays of the same float, which are of the same length.
  ArrayDot(Var, Var),
  /// The dot product of `count` elements of an array of floats from `at` with those of another
  /// of the same from `from`. The numbers are integers, and not checked.
  ArrayDotAt {
    a: Var,
    at: Var,
    b: Var,
    from: Var,
    count: Var,
  },
  /// The products of matrices of the same float, as a new array. The arrays that they're parts of,
  /// and then, all integers and not checked: where in each they start, how many products there are,
  /// how much further the right-hand matrix of the next is, and their rows, what's added up, and
  /// their columns.
  ArrayMatmul([Var; 9]),
  /// A new array of an array's numbers, laid out as a tensor's: the array, the integers where it
  /// starts and how many there are, and the arrays of the tensor's sizes and of how far apart the
  /// numbers are in each dimension. Nothing's checked.
  ArrayLaid([Var; 5]),
  /// Asks for an array's elements from an integer index, as many as an integer count, to be
  /// brought closer than memory. There needn't be any. Always true.
  ArrayFetch(Var, Var, Var),
  /// The unsigned integer `ty` that the bytes from an integer index are, the most significant first if
  /// `big`. Not checked.
  WordAt {
    bytes: Var,
    at: Var,
    ty: tycheck::typed_hir::NumTy,
    big: bool,
  },
  /// New bytes: those of each number of an array, the most significant first if `big`.
  BytesOfNumbers {
    xs: Var,
    big: bool,
  },
  /// A new array of `count` numbers from the byte at `at`, both integers. Not checked.
  NumbersOfBytes {
    bytes: Var,
    at: Var,
    count: Var,
    ty: tycheck::typed_hir::NumTy,
    big: bool,
  },

  /// A call to a function version (by LLVM name), with any captures struct first.
  Call {
    func: String,
    args: Vec<Var>,
  },
  /// The `print` builtin; its operand's kind decides how it prints.
  Print(Var),
  /// `os`'s stdout and stderr (`__os_write`): `value` (a number, a bool or a string) as
  /// `print` writes it, to the file descriptor `fd` (a number), then a newline if `line` (a
  /// bool) is true.
  Write {
    value: Var,
    fd: Var,
    line: Var,
  },
  /// `file::read(path)`: the text, or a null string if it couldn't be read.
  ReadFile(Var),
  /// `file::write(path, contents)` (a string, or bytes): the number of bytes written, or
  /// -1 if it failed.
  WriteFile(Var, Var),
  /// Whether a string is null (a failed read).
  IsNull(Var),
  /// Why the file at a path couldn't be used, as an integer: 0 it isn't there, 1 it can't
  /// be read (or written, if `write`), 2 something else.
  FileErrorKind {
    path: Var,
    write: bool,
  },

  // Tasks (`llvm::tasks`).
  /// `await task` in a coroutine: suspends until the task is done (always giving other
  /// tasks a turn), then its result.
  Await(Var),
  /// `Await` in three steps, in a program that can cancel tasks: suspends until the task has
  /// ended; whether to leave, as the coroutine's own task has been cancelled, or this one
  /// was; and its result, if not.
  Suspend(Var),
  Stopped(Var),
  TaskResult(Var),
  /// Nobody will wait for this task: it isn't cancelled with the one that started it.
  LetGo(Var),
  /// Keeps `result`, which was just read from `task`, and lets go of the task: with nothing else holding that, what it
  /// held is ours now, and nothing is counted.
  TakeResult {
    task: Var,
    result: Var,
  },
  /// The running task takes this one as one it started, so cancelling it cancels this one:
  /// for a task that only converts this one's result (`convert_task`).
  Adopt(Var),
  /// A task (of what the `net` runtime's give) that ends when `task` does, or after `ms`
  /// milliseconds with `task` cancelled (`llvm::cancel`).
  Within {
    ms: Var,
    task: Var,
  },
  /// `task::race`'s: a task (of what the `net` runtime's give) that ends when the first of
  /// those `Op::RaceAdd` puts in it does, with the others cancelled (`llvm::cancel`), and
  /// gives which that was as its `n`.
  Race,
  /// Puts `task` in race `race`, as its `index`th (a number).
  RaceAdd {
    race: Var,
    task: Var,
    index: Var,
  },
  /// `await task` outside a coroutine (in a blocking version, for `sync`): runs the
  /// scheduler until the task is done, then its result.
  AwaitBlocking(Var),
  /// `file::read(path)` in async code: a task for a read the file helper thread does.
  ReadFileAsync(Var),
  /// `file::write(path, contents)` in async code: a task for a write the helper does.
  WriteFileAsync(Var, Var),
  /// A `net` module leaf (`llvm::net`): for most, a task the socket runtime finishes.
  Net(NetOp, Vec<Var>),
  /// A `sqlite` module leaf (`llvm::sqlite`).
  Sqlite(SqliteOp, Vec<Var>),
  /// A `window` module leaf (`llvm::window`).
  Window(WindowOp, Vec<Var>),
  /// An `audio` module leaf (`llvm::audio`).
  Audio(AudioOp, Vec<Var>),
  /// A call of the C function `symbol` (docs/design/ffi.md), each argument crossing as its
  /// `CType` says (an address, `Int`, for a handle or a `Ptr`; with `true`, an `out`'s slot
  /// from `ForeignSlot`); it only reads them. Gives a number or a boolean as its kind, a
  /// pointer as an `Int`, a string or bytes the runtime made, or nothing.
  Foreign {
    symbol: String,
    args: Vec<(Var, hir::CType, bool)>,
    ret: hir::CType,
  },
  /// `Foreign`, of the function at `address` (an `Int`, a C function pointer), `symbol`
  /// naming its type.
  ForeignThrough {
    address: Var,
    symbol: String,
    args: Vec<(Var, hir::CType, bool)>,
    ret: hir::CType,
  },
  /// A slot an `out` of a C function is written to, set to zero: its address, an `Int`.
  ForeignSlot(hir::CType),
  /// What's in the slot at the address `slot` after the call (`ForeignSlot`).
  ForeignLoad(Var, hir::CType),
  /// The same 64 bits as another kind: an address (`Int`) as a `u64`, or back.
  SameBits(Var),
  /// The address of the function `name` (a callback's trampoline), as an `Int`, for C to
  /// call.
  CallbackAddress(String),
  /// The function value in the box at the address `Var` (an `Int`, the `context` C handed
  /// back), read out: the box is the C call's that gave it, or kept.
  CallbackContext(Var, usize),
  /// A box of a callback's captures that C keeps: counted once more, and released when
  /// the program ends, after its last use.
  KeepCallback(Var),
  /// A box of a value C holds as a handle (`export type`): counted once more, for C, which
  /// lets go of it with the type's `_free`. Its address, an `Int`.
  HandOver(Var),
  /// C letting go of the handle at the address `Var` (an `Int`, never 0), a box of kind
  /// `Boxed(usize)`: counted once less.
  ReleaseHandle(Var, usize),
  /// Memory of the function's own for a value C lays out, `size` bytes aligned to `align`,
  /// set to zero here: its address, an `Int`. A struct given to C, or one C fills.
  CMemory {
    size: u64,
    align: u64,
  },
  /// What's `offset` bytes past the address `address` (an `Int`), as C has it: a number of
  /// its kind, a `bool`, or an address (`CType::Ptr`) as an `Int`.
  CLoad(Var, u64, hir::CType),
  /// `value` stored `offset` bytes past `address`, as C has it (as `CLoad` reads it).
  CStore(Var, u64, hir::CType, Var),
  /// The `n` numbers of a C struct's array `offset` bytes past `address`, as a new array.
  CArrayOut(Var, u64, tycheck::typed_hir::NumTy, u64),
  /// The elements of `array` copied `offset` bytes past `address`: no more than fit there,
  /// which is checked before.
  CArrayIn(Var, u64, tycheck::typed_hir::NumTy, Var),
  /// `address + index * size`: the address `index` (an `i64`) values of `size` bytes on.
  COffset(Var, Var, u64),
  /// The NUL-terminated text at an address C gave (an integer, not 0), copied into a new
  /// string; a null string when it isn't UTF-8 (`llvm::ffi`).
  ForeignText(Var),
  /// A `crypto` module leaf (`llvm::crypto`).
  Crypto(CryptoOp, Vec<Var>),
  Compress(CompressOp, Vec<Var>),
  /// One of the `big` module's leaves.
  Big(BigOp, Vec<Var>),

  // Objects and function values (by-value structs; `shape` indexes the generator's
  // object or function-shape registry).
  MakeObject {
    shape: usize,
    fields: Vec<Var>,
  },
  /// Field `index` of an object, in its layout's order, or capture `index` of a function
  /// value.
  Field(Var, usize),
  MakeFunc {
    shape: usize,
    captures: Vec<Var>,
  },

  /// Whether the processor has what a function that's this `wide` uses.
  HasWide(Wide),

  /// An operation of `simd`'s, on one or two vectors, or that makes one.
  Vector(VectorOp, Vec<Var>),

  // Machine integers (`Kind::Int`): lengths, loop counters, indices.
  Int(i64),
  IntAdd(Var, Var),
  /// `a - b` on integers.
  IntSub(Var, Var),
  /// `a < b` on integers.
  IntLt(Var, Var),
  /// `a == b` on integers.
  IntEq(Var, Var),
  /// Whether an integer is an index into this many elements: `0 <= a < b`.
  IntWithin(Var, Var),
  /// An integer as a language number (`.length()`, a loop's index).
  IntToNumber(Var),
  /// A language number as an integer, toward zero. Only for a number known to be in an
  /// integer's range (an index checked against an array's length).
  NumberToInt(Var),

  // Arrays (`arr` indexes the generator's array registry).
  MakeArray {
    arr: usize,
    elems: Vec<Var>,
  },
  /// The length, as an integer.
  ArrayLen(Var),
  /// A new array: the old one's elements, then the value.
  ArrayPush(Var, Var),
  /// A new array: the old one's elements, with another at an integer index. (Lowering checks that
  /// it's within the array first.) Or, in an array of numbers, a vector of such numbers in place of as many from
  /// that index (`simd`'s `store`).
  ArraySet(Var, Var, Var),
  /// The same, of an array that's known to be held by nothing else, so it's done in place (see
  /// `unique`).
  ArrayPut(Var, Var, Var),
  /// The same array, held by nothing else (a copy, if something does), if the boolean is this
  /// one. Otherwise it's as it was.
  ArrayOwnIf(Var, Var, bool),
  /// Whether nothing else holds an array.
  ArrayLone(Var),
  /// Makes `x`, just read from `xs` at `i`, the function's own: taken out of the array, which is left
  /// with a zero value there, if it's `lone`, and otherwise `dup`ed (see `taken`).
  ArrayTake {
    xs: Var,
    i: Var,
    x: Var,
    lone: Var,
  },
  /// A new array of this many elements, none of them written yet: an `ArrayInit` follows
  /// for each, in order, before anything reads it.
  ArrayReserve(Var),
  /// Write the element at an integer index of an `ArrayReserve`d array, in place.
  ArrayInit(Var, Var, Var),
  /// The map first, then a key (or a place, for `ValueAt`) and a value.
  Map(MapOp, Vec<Var>),
  /// The channel first (none for `New`), then the value for `Send`.
  Channel(ChannelOp, Vec<Var>),
  /// See `ThreadOp`.
  Thread(ThreadOp, Vec<Var>),
  /// The element at an integer index. Not checked: lowering branches to an `abort` block
  /// first where the index might be out of range.
  ArrayGet(Var, Var),

  /// The zero value of the destination's kind (0, false, a null string, an empty array,
  /// an object of zeros): what a `for` loop that never runs produces.
  Zero,

  // Unions (`union` indexes the generator's union registry).
  /// A union holding `value` as its member `member` (which must be `value`'s kind).
  MakeUnion {
    union: usize,
    member: usize,
    value: Var,
  },
  /// Which member a union holds, as an integer (its position among the members).
  UnionTag(Var),
  /// A new box (`Kind::Boxed(boxed)`) holding `value`, the struct value it boxes.
  MakeBox {
    boxed: usize,
    value: Var,
  },
  /// The struct value a box holds.
  Unbox(Var),
  /// Member `index` of a union. Only meaningful when the tag says it's that one.
  UnionMember(Var, usize),

  // Globals (by source name).
  LoadGlobal(String),
  StoreGlobal(String, Var),
  /// The same for one that may have a value already, which is released.
  ReplaceGlobal(String, Var),

  // Reference counting of strings and arrays, inserted by the ownership pass.
  Dup(Var),
  Drop(Var),
}

/// A jump target and the values passed to its parameters.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Target {
  pub(crate) block: BlockId,
  pub(crate) args: Vec<Var>,
}

/// Part of a message for a program stopping partway (`Terminator::FailWith`).
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum MessagePart {
  Text(String),
  /// A `Kind::Number`, written as `print` writes it.
  Number(Var),
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) enum Terminator {
  Ret(Var),
  Jump(Target),
  Branch {
    cond: Var,
    then: Target,
    otherwise: Target,
  },
  /// End a coroutine whose task has been cancelled, without a value.
  Cancelled,
  /// Stop the program (a failed bounds check).
  Abort,
  /// End the program with status 1, writing the string to stderr first (a failed check; a
  /// `?` at the top level whose `Result` is an `Err`), then where it failed, if that's in the
  /// program's own code (`Some`: see `FunctionBuilder::fail`).
  Fail(Var, Option<Place>),
  /// `Fail` with a message that has numbers in it, joined from its parts by a function of
  /// its own (`Rc::fail_with`), so that a check costs the function it's in one call.
  FailWith {
    parts: Vec<MessagePart>,
    /// Where it failed: as `Fail`'s, and the place of its debug location.
    at: Option<Place>,
  },
  /// End the program with this status, a whole number from 0 to 255 (`os::exit`).
  Exit(Var),
  /// A block still being built. Never valid in a finished function.
  Unset,
}

/// The variables an operation reads, in order, each as `$var` has it.
macro_rules! operands_of {
  ($op:expr, $iter:ident, $var:ident) => {
    match $op {
      Op::Number(_)
      | Op::ForeignSlot(_)
      | Op::CMemory { .. }
      | Op::CallbackAddress(_)
      | Op::NumConst(_)
      | Op::Bool(_)
      | Op::Str(_)
      | Op::Bytes(_)
      | Op::Int(_)
      | Op::LoadGlobal(_)
      | Op::Zero
      | Op::HasWide(_)
      | Op::DebugBind(..)
      | Op::Race => Vec::new(),
      Op::Neg(v)
      | Op::TopBit(v)
      | Op::Opaque(v)
      | Op::Hidden(v)
      | Op::Convert(v)
      | Op::BitCast(v)
      | Op::Not(v)
      | Op::Print(v)
      | Op::ReadFile(v)
      | Op::Field(v, _)
      | Op::ArrayLen(v)
      | Op::BytesLen(v)
      | Op::IntToNumber(v)
      | Op::NumberToInt(v)
      | Op::ArrayReserve(v)
      | Op::NumberToString(v)
      | Op::UnionTag(v)
      | Op::UnionMember(v, _)
      | Op::MakeUnion { value: v, .. }
      | Op::MakeBox { value: v, .. }
      | Op::Unbox(v)
      | Op::StoreGlobal(_, v)
      | Op::ReplaceGlobal(_, v)
      | Op::Dup(v)
      | Op::Drop(v)
      | Op::Await(v)
      | Op::Suspend(v)
      | Op::Stopped(v)
      | Op::TaskResult(v)
      | Op::LetGo(v)
      | Op::Adopt(v)
      | Op::AwaitBlocking(v)
      | Op::ReadFileAsync(v)
      | Op::ForeignText(v)
      | Op::ForeignLoad(v, _)
      | Op::CLoad(v, _, _)
      | Op::CArrayOut(v, _, _, _)
      | Op::SameBits(v)
      | Op::CallbackContext(v, _)
      | Op::KeepCallback(v)
      | Op::HandOver(v)
      | Op::ReleaseHandle(v, _)
      | Op::IsNull(v)
      | Op::FileErrorKind { path: v, .. } => vec![$var!(v)],
      Op::TakeResult { task, result } => vec![$var!(task), $var!(result)],
      Op::Choose(c, a, b) => vec![$var!(c), $var!(a), $var!(b)],
      Op::Arith(_, a, b)
      | Op::ArithOk(_, a, b)
      | Op::Compare(_, a, b)
      | Op::Concat(a, b)
      | Op::Equal(a, b)
      | Op::ArrayJoin(a, b)
      | Op::WriteFile(a, b)
      | Op::WriteFileAsync(a, b)
      | Op::IntAdd(a, b)
      | Op::CStore(a, _, _, b)
      | Op::CArrayIn(a, _, _, b)
      | Op::COffset(a, b, _)
      | Op::IntSub(a, b)
      | Op::IntLt(a, b)
      | Op::IntEq(a, b)
      | Op::IntWithin(a, b)
      | Op::ArrayGet(a, b)
      | Op::ByteAt(a, b)
      | Op::ArrayOrder(a, b)
      | Op::ArraySorted(a, b)
      | Op::ArrayDot(a, b)
      | Op::ArrayPush(a, b) => vec![$var!(a), $var!(b)],
      Op::Within { ms, task } => vec![$var!(ms), $var!(task)],
      Op::RaceAdd { race, task, index } => vec![$var!(race), $var!(task), $var!(index)],
      Op::ArrayOwnIf(xs, cond, _) => vec![$var!(xs), $var!(cond)],
      Op::ArrayLone(xs) => vec![$var!(xs)],
      Op::ArrayTake { xs, i, x, lone } => {
        vec![$var!(xs), $var!(i), $var!(x), $var!(lone)]
      }
      Op::ArraySet(xs, i, v) | Op::ArrayPut(xs, i, v) | Op::ArrayInit(xs, i, v) => {
        vec![$var!(xs), $var!(i), $var!(v)]
      }
      Op::BytesOfNumbers { xs, .. } => vec![$var!(xs)],
      Op::WordAt { bytes, at, .. } => vec![$var!(bytes), $var!(at)],
      Op::NumbersOfBytes {
        bytes, at, count, ..
      } => vec![$var!(bytes), $var!(at), $var!(count)],
      Op::ArrayDotAt {
        a,
        at,
        b,
        from,
        count,
      } => vec![$var!(a), $var!(at), $var!(b), $var!(from), $var!(count)],
      Op::ArrayFetch(a, at, count) => vec![$var!(a), $var!(at), $var!(count)],
      Op::ArrayMatmul([a, b, at, from, count, step, rows, mid, cols]) => vec![
        $var!(a),
        $var!(b),
        $var!(at),
        $var!(from),
        $var!(count),
        $var!(step),
        $var!(rows),
        $var!(mid),
        $var!(cols),
      ],
      Op::ArrayLaid([xs, at, count, sizes, steps]) => vec![
        $var!(xs),
        $var!(at),
        $var!(count),
        $var!(sizes),
        $var!(steps),
      ],
      Op::ArrayRest(a, from, trailing) => vec![$var!(a), $var!(from), $var!(trailing)],
      Op::Write { value, fd, line } => vec![$var!(value), $var!(fd), $var!(line)],
      Op::Call { args, .. }
      | Op::StrMethod { args, .. }
      | Op::BytesMethod { args, .. }
      | Op::NumberIntrinsic(_, args)
      | Op::Net(_, args)
      | Op::Split(_, args)
      | Op::Map(_, args)
      | Op::Channel(_, args)
      | Op::Thread(_, args)
      | Op::Sqlite(_, args)
      | Op::Window(_, args)
      | Op::Audio(_, args)
      | Op::Crypto(_, args)
      | Op::Vector(_, args)
      | Op::Big(_, args)
      | Op::Compress(_, args) => args.$iter().map(|v| $var!(v)).collect(),
      Op::Foreign { args, .. } => args.$iter().map(|(v, _, _)| $var!(v)).collect(),
      Op::ForeignThrough { address, args, .. } => std::iter::once($var!(address))
        .chain(args.$iter().map(|(v, _, _)| $var!(v)))
        .collect(),
      Op::MakeObject { fields: vs, .. }
      | Op::MakeFunc { captures: vs, .. }
      | Op::MakeArray { elems: vs, .. } => vs.$iter().map(|v| $var!(v)).collect(),
    }
  };
}

macro_rules! value {
  ($var:expr) => {
    *$var
  };
}

macro_rules! place {
  ($var:expr) => {
    $var
  };
}

impl Op {
  /// What the result is a part of, for an operation that only reads it out.
  pub(crate) fn read_out_of(&self) -> Option<Var> {
    match self {
      Op::Field(from, _)
      | Op::UnionMember(from, _)
      | Op::Unbox(from)
      | Op::ArrayGet(from, _)
      | Op::ArrayRest(from, _, _) => Some(*from),
      _ => None,
    }
  }

  /// The variables this operation reads, in order.
  pub(crate) fn operands(&self) -> Vec<Var> {
    operands_of!(self, iter, value)
  }

  /// [`Op::operands`], to change.
  pub(crate) fn operands_mut(&mut self) -> Vec<&mut Var> {
    operands_of!(self, iter_mut, place)
  }
}

impl Terminator {
  /// The variables this terminator reads (including values passed to blocks).
  pub(crate) fn operands(&self) -> Vec<Var> {
    match self {
      Terminator::Ret(v) | Terminator::Fail(v, _) | Terminator::Exit(v) => vec![*v],
      Terminator::FailWith { parts, .. } => parts
        .iter()
        .filter_map(|p| match p {
          MessagePart::Number(v) => Some(*v),
          MessagePart::Text(_) => None,
        })
        .collect(),
      Terminator::Jump(t) => t.args.clone(),
      Terminator::Branch {
        cond,
        then,
        otherwise,
      } => std::iter::once(*cond)
        .chain(then.args.iter().copied())
        .chain(otherwise.args.iter().copied())
        .collect(),
      Terminator::Cancelled | Terminator::Abort | Terminator::Unset => Vec::new(),
    }
  }

  /// [`Terminator::operands`], to change.
  pub(crate) fn operands_mut(&mut self) -> Vec<&mut Var> {
    match self {
      Terminator::Ret(v) | Terminator::Fail(v, _) | Terminator::Exit(v) => vec![v],
      Terminator::FailWith { parts, .. } => parts
        .iter_mut()
        .filter_map(|p| match p {
          MessagePart::Number(v) => Some(v),
          MessagePart::Text(_) => None,
        })
        .collect(),
      Terminator::Jump(t) => t.args.iter_mut().collect(),
      Terminator::Branch {
        cond,
        then,
        otherwise,
      } => std::iter::once(cond)
        .chain(&mut then.args)
        .chain(&mut otherwise.args)
        .collect(),
      Terminator::Cancelled | Terminator::Abort | Terminator::Unset => Vec::new(),
    }
  }

  /// [`Terminator::targets`], to change.
  pub(crate) fn targets_mut(&mut self) -> Vec<&mut Target> {
    match self {
      Terminator::Jump(t) => vec![t],
      Terminator::Branch {
        then, otherwise, ..
      } => vec![then, otherwise],
      _ => Vec::new(),
    }
  }

  /// The blocks this terminator can continue to.
  pub(crate) fn targets(&self) -> Vec<&Target> {
    match self {
      Terminator::Jump(t) => vec![t],
      Terminator::Branch {
        then, otherwise, ..
      } => vec![then, otherwise],
      _ => Vec::new(),
    }
  }
}
