//! Checking that a [`Function`] is well-formed, so lowering and passes can be tested
//! mechanically: every block terminated, every variable defined once and before its uses
//! (by dominance), jumps passing the right number and kinds of values, and operands of
//! sensible kinds.

use std::collections::HashMap;

use super::lower::debug_kind;
use super::{
  ArithOp, BlockId, ChannelOp, Function, Kind, MapOp, Op, Program, SplitOp, Terminator, ThreadOp,
  Var, VectorOp,
};
use crate::llvm::LlvmGenerator;

/// Two kinds a value can flow between: equal, or any two arrays (an empty array of
/// unknown element kind joins with any array, and both have the same LLVM type; a function
/// on its own doesn't say which array is which: [`verify_program`] tells them apart).
fn compatible(a: Kind, b: Kind) -> bool {
  a == b
    || matches!(
      (a, b),
      (Kind::Array(_), Kind::Array(_)) | (Kind::Map(_), Kind::Map(_))
    )
}

/// All problems with `program`, or `Ok` if there are none: those [`verify`] finds in each
/// function, and values going where another layout is expected, which takes knowing what
/// arrays, tasks and objects hold (`generator`'s registries) and what the functions called
/// take and give. LLVM can't see most of these: an array or a task is a pointer to it,
/// whatever its elements' or result's layout.
pub(crate) fn verify_program(
  program: &Program,
  generator: &LlvmGenerator<'_>,
) -> Result<(), String> {
  let layouts = Layouts {
    generator,
    functions: program
      .functions
      .iter()
      .map(|f| (f.name.as_str(), f))
      .collect(),
    globals: program
      .globals
      .iter()
      .map(|g| (g.name.as_str(), g.kind))
      .collect(),
  };
  for f in program.functions.iter().chain([&program.main]) {
    let mut errors = verify(f).err().unwrap_or_default();
    if errors.is_empty() {
      layouts.check(f, &mut errors);
    }
    if !errors.is_empty() {
      return Err(format!(
        "MIR for {} is malformed:\n{}\n{}",
        f.name,
        errors.join("\n"),
        f
      ));
    }
  }
  Ok(())
}

/// What a program's values hold and its functions take, for [`verify_program`].
struct Layouts<'p, 'g, 't> {
  generator: &'g LlvmGenerator<'t>,
  functions: HashMap<&'p str, &'p Function>,
  globals: HashMap<&'p str, Kind>,
}

impl Layouts<'_, '_, '_> {
  /// Whether a value of kind `a` can be used as one of kind `b` as it is: the same kind, or
  /// an empty array (or map) not known to hold anything with any other.
  fn same(&self, a: Kind, b: Kind) -> bool {
    a == b
      || matches!(
        (a, b),
        (Kind::Array(_), Kind::Array(_)) | (Kind::Map(_), Kind::Map(_))
      ) && self.generator.join_kinds(a, b).is_some()
  }

  fn check(&self, func: &Function, errors: &mut Vec<String>) {
    for block in &func.blocks {
      for inst in &block.insts {
        for (what, got, want) in self.flows(func, &inst.op, inst.dest) {
          if !self.same(got, want) {
            errors.push(format!(
              "`{}` has {} for {}, which is {}",
              inst.op,
              debug_kind(self.generator, got, 0),
              what,
              debug_kind(self.generator, want, 0)
            ));
          }
        }
      }
      if let Terminator::Ret(v) = &block.term {
        if !self.same(func.kind(*v), func.ret) {
          errors.push(format!(
            "returns {} ({}) from a function returning {}",
            v,
            func.kind(*v),
            func.ret
          ));
        }
      }
      for t in block.term.targets() {
        for (arg, param) in t.args.iter().zip(&func.block(t.block).params) {
          if !self.same(func.kind(*arg), func.kind(*param)) {
            errors.push(format!(
              "passes {} ({}) to bb{}'s {} ({})",
              arg,
              func.kind(*arg),
              t.block.0,
              param,
              func.kind(*param)
            ));
          }
        }
      }
    }
  }

  /// Each place a value goes into or comes out of something that says what's in it: what
  /// that is, the value's kind, and the kind that's there.
  fn flows(&self, func: &Function, op: &Op, dest: Option<Var>) -> Vec<(String, Kind, Kind)> {
    let mut flows = Vec::new();
    let mut flow = |what: String, got: Kind, want: Kind| flows.push((what, got, want));
    let elem = |array: Kind| match array {
      Kind::Array(id) => self.generator.array_elem(id),
      _ => None,
    };
    let dest = dest.map(|d| func.kind(d));
    match op {
      Op::MakeArray { arr, elems } => {
        if let Some(d) = dest {
          flow("the array".to_string(), d, Kind::Array(*arr));
        }
        if let Some(want) = self.generator.array_elem(*arr) {
          for v in elems {
            flow(format!("element {}", v), func.kind(*v), want);
          }
        }
      }
      Op::ArrayPush(xs, v) => {
        if let Some(d) = dest {
          flow("the array".to_string(), func.kind(*xs), d);
          if let Some(want) = elem(d) {
            flow(format!("element {}", v), func.kind(*v), want);
          }
        }
      }
      Op::ArraySet(xs, _, v) | Op::ArrayPut(xs, _, v) => {
        if let Some(d) = dest {
          flow("the array".to_string(), func.kind(*xs), d);
          if let Some(want) = elem(d) {
            // (Or a vector of what the array is of, by `simd`'s `store`.)
            let got = match func.kind(*v) {
              Kind::Vector(num, _) if want.is_number() => Kind::number(num),
              got => got,
            };
            flow(format!("element {}", v), got, want);
          }
        }
      }
      Op::ArrayOwnIf(xs, _, _) => {
        if let Some(d) = dest {
          flow("the array".to_string(), func.kind(*xs), d);
        }
      }
      Op::ArrayInit(xs, _, v) => {
        if let Some(want) = elem(func.kind(*xs)) {
          flow(format!("element {}", v), func.kind(*v), want);
        }
      }
      Op::ArrayGet(xs, _) => {
        if let (Some(d), Some(have)) = (dest, elem(func.kind(*xs))) {
          flow("the element".to_string(), d, have);
        }
      }
      Op::ArrayRest(xs, ..) => {
        if let Some(d) = dest {
          flow("the array".to_string(), d, func.kind(*xs));
        }
      }
      Op::Vector(VectorOp::Load, args) => {
        if let (Some(Kind::Vector(num, _)), Some(have)) = (dest, elem(func.kind(args[0]))) {
          flow("a number".to_string(), Kind::number(num), have);
        }
      }
      Op::MakeObject { shape, fields } => {
        for (v, (name, want)) in fields.iter().zip(self.generator.shape(*shape).fields) {
          flow(format!("field `{}`", name), func.kind(*v), want);
        }
      }
      Op::Field(v, i) => {
        let held = match func.kind(*v) {
          Kind::Object(id) => self.generator.shape(id).fields,
          Kind::Func(id) => self.generator.func_shape(id).captures,
          _ => Vec::new(),
        };
        if let (Some(d), Some((name, have))) = (dest, held.get(*i)) {
          flow(format!("field `{}`", name), d, *have);
        }
      }
      Op::MakeFunc { shape, captures } => {
        let held = self.generator.func_shape(*shape).captures;
        for (v, (name, want)) in captures.iter().zip(held) {
          flow(format!("capture `{}`", name), func.kind(*v), want);
        }
      }
      Op::MakeUnion {
        union,
        member,
        value,
      } => {
        if let Some(want) = self.generator.members(Kind::Union(*union)).get(*member) {
          flow(format!("member {}", member), func.kind(*value), *want);
        }
      }
      Op::UnionMember(v, member) => {
        if let (Some(d), Some(have)) = (dest, self.generator.members(func.kind(*v)).get(*member)) {
          flow(format!("member {}", member), d, *have);
        }
      }
      Op::Await(t) | Op::TaskResult(t) | Op::AwaitBlocking(t) => {
        if let (Some(d), Kind::Task(id)) = (dest, func.kind(*t)) {
          flow("the result".to_string(), d, self.generator.task_result(id));
        }
      }
      Op::LoadGlobal(name) => {
        if let (Some(d), Some(have)) = (dest, self.globals.get(name.as_str())) {
          flow("the global".to_string(), d, *have);
        }
      }
      Op::StoreGlobal(name, v) | Op::ReplaceGlobal(name, v) => {
        if let Some(want) = self.globals.get(name.as_str()) {
          flow("the global".to_string(), func.kind(*v), *want);
        }
      }
      Op::Call { func: name, args } => {
        if let Some(called) = self.functions.get(name.as_str()) {
          for (v, p) in args.iter().zip(&called.params) {
            flow(format!("argument {}", v), func.kind(*v), called.kind(*p));
          }
          if let Some(d) = dest {
            let gives = if called.coroutine {
              Kind::Task(self.generator.intern_task(called.ret))
            } else {
              called.ret
            };
            flow("the result".to_string(), d, gives);
          }
        }
      }
      _ => {}
    }
    flows
  }
}

/// All problems with `func`, or `Ok` if there are none.
pub(crate) fn verify(func: &Function) -> Result<(), Vec<String>> {
  let mut errors = Vec::new();
  let block_name = |b: BlockId| format!("bb{}", b.0);

  // Where each variable is defined: (block, position), position -1 for parameters.
  let mut defined: HashMap<Var, (usize, isize)> = HashMap::new();
  let mut define = |v: Var, at: (usize, isize), errors: &mut Vec<String>| {
    if v.0 as usize >= func.vars.len() {
      errors.push(format!("{} is not a variable of {}", v, func.name));
    } else if defined.insert(v, at).is_some() {
      errors.push(format!("{} is defined more than once", v));
    }
  };
  for p in &func.params {
    define(*p, (0, -1), &mut errors);
  }
  for (b, block) in func.blocks.iter().enumerate() {
    for p in &block.params {
      define(*p, (b, -1), &mut errors);
    }
    for (i, inst) in block.insts.iter().enumerate() {
      if let Some(d) = inst.dest {
        define(d, (b, i as isize), &mut errors);
      }
    }
  }
  if !func.blocks[0].params.is_empty() {
    errors.push("the entry block bb0 can't have parameters".to_string());
  }

  let dom = func.dominators();

  // A use at (block, position) is fine if its definition dominates it.
  let check_use = |v: Var, at: (usize, isize), errors: &mut Vec<String>| match defined.get(&v) {
    None => errors.push(format!(
      "{} is used in {} but never defined",
      v,
      block_name(BlockId(at.0 as u32))
    )),
    Some(&(db, di)) => {
      let ok = if db == at.0 {
        di < at.1
      } else {
        dom.has(at.0, db)
      };
      if !ok {
        errors.push(format!(
          "{} is used in {} where its definition doesn't dominate the use",
          v,
          block_name(BlockId(at.0 as u32))
        ));
      }
    }
  };

  let kind = |v: Var| func.vars.get(v.0 as usize).map(|i| i.kind);
  for (b, block) in func.blocks.iter().enumerate() {
    for (i, inst) in block.insts.iter().enumerate() {
      for v in inst.op.operands() {
        check_use(v, (b, i as isize), &mut errors);
      }
      check_kinds(&inst.op, inst.dest, &kind, &mut errors);
    }
    let end = block.insts.len() as isize;
    for v in block.term.operands() {
      check_use(v, (b, end), &mut errors);
    }
    match &block.term {
      Terminator::Unset => errors.push(format!(
        "{} has no terminator",
        block_name(BlockId(b as u32))
      )),
      Terminator::FailWith { .. } => {
        for v in block.term.operands() {
          if kind(v).is_some_and(|k| k != Kind::Number) {
            errors.push(format!(
              "{} fails with {} in its message, which isn't a number",
              block_name(BlockId(b as u32)),
              v
            ));
          }
        }
      }
      Terminator::Ret(v) => {
        if let Some(k) = kind(*v) {
          if !compatible(k, func.ret) {
            errors.push(format!(
              "{} returns {} from a function returning {}",
              block_name(BlockId(b as u32)),
              k,
              func.ret
            ));
          }
        }
      }
      Terminator::Branch { cond, .. } if kind(*cond).is_some_and(|k| k != Kind::Bool) => {
        errors.push(format!(
          "{} branches on {}, which isn't a bool",
          block_name(BlockId(b as u32)),
          cond
        ));
      }
      _ => {}
    }
    for t in block.term.targets() {
      let Some(target) = func.blocks.get(t.block.0 as usize) else {
        errors.push(format!(
          "{} jumps to missing block {}",
          block_name(BlockId(b as u32)),
          block_name(t.block)
        ));
        continue;
      };
      if t.block.0 == 0 {
        errors.push(format!(
          "{} jumps to the entry block",
          block_name(BlockId(b as u32))
        ));
      }
      if target.params.len() != t.args.len() {
        errors.push(format!(
          "{} passes {} values to {}, which takes {}",
          block_name(BlockId(b as u32)),
          t.args.len(),
          block_name(t.block),
          target.params.len()
        ));
      }
      for (arg, param) in t.args.iter().zip(&target.params) {
        if let (Some(a), Some(p)) = (kind(*arg), kind(*param)) {
          if !compatible(a, p) {
            errors.push(format!(
              "{} passes {} ({}) to {}'s {} ({})",
              block_name(BlockId(b as u32)),
              arg,
              a,
              block_name(t.block),
              param,
              p
            ));
          }
        }
      }
    }
  }

  if errors.is_empty() {
    Ok(())
  } else {
    Err(errors)
  }
}

fn check_kinds(
  op: &Op,
  dest: Option<Var>,
  kind: &impl Fn(Var) -> Option<Kind>,
  errors: &mut Vec<String>,
) {
  let mut expect = |v: Var, want: &str, ok: fn(Kind) -> bool| {
    if let Some(k) = kind(v) {
      if !ok(k) {
        errors.push(format!(
          "`{}` needs {} for {}, but it is {}",
          op, want, v, k
        ));
      }
    }
  };
  match op {
    Op::Arith(_, a, b) | Op::ArithOk(_, a, b) => {
      expect(*a, "a number", Kind::is_number);
      expect(*b, "a number", Kind::is_number);
      if let (Some(ka), Some(kb)) = (kind(*a), kind(*b)) {
        if ka != kb {
          errors.push(format!("`{}` works on {} and {}", op, ka, kb));
        }
      }
      if let (Op::Arith(..), Some(ka), Some(d)) = (op, kind(*a), dest.and_then(kind)) {
        if ka != d {
          errors.push(format!(
            "{} holds {} but `{}` produces {}",
            dest.unwrap(),
            d,
            op,
            ka
          ));
        }
      }
    }
    Op::Neg(v) => expect(*v, "a number", Kind::is_number),
    Op::Hidden(v) => {
      if dest.and_then(kind) != kind(*v) {
        errors.push(format!("`{}` makes another kind", op));
      }
    }
    Op::TopBit(v) | Op::Opaque(v) => {
      expect(*v, "an integer", Kind::is_integer);
      if dest.and_then(kind) != kind(*v) {
        errors.push(format!("`{}` makes another kind", op));
      }
    }
    Op::Convert(v) => {
      // (Or a length or index, an `int`, as a number type.)
      expect(*v, "a number", |k| k.is_number() || k == Kind::Int);
      if let Some(d) = dest.and_then(kind) {
        if !d.is_number() && d != Kind::Int {
          errors.push(format!("`{}` makes {}, not a number", op, d));
        }
      }
    }
    Op::BitCast(v) => {
      expect(*v, "a number", Kind::is_number);
      if let Some(d) = dest.and_then(kind) {
        if !d.is_number() {
          errors.push(format!("`{}` makes {}, not a number", op, d));
        }
      }
    }
    Op::NumConst(_) => {
      if let Some(d) = dest.and_then(kind) {
        if !d.is_number() {
          errors.push(format!("`{}` makes {}, not a number", op, d));
        }
      }
    }
    Op::NumberIntrinsic(_, args) => {
      for a in args {
        expect(*a, "a number", |k| k == Kind::Number);
      }
    }
    Op::Not(v) => expect(*v, "a bool", |k| k == Kind::Bool),
    Op::Choose(c, a, b) => {
      expect(*c, "a bool", |k| k == Kind::Bool);
      expect(*a, "a number or a bool", |k| {
        k.is_number() || matches!(k, Kind::Bool | Kind::Int)
      });
      let kinds = [kind(*a), kind(*b), dest.and_then(kind)];
      let mut known = kinds.iter().flatten();
      if let Some(first) = known.next() {
        if known.any(|k| k != first) {
          errors.push(format!("`{}` chooses between different kinds", op));
        }
      }
    }
    Op::Concat(a, b) => {
      expect(*a, "a string or bytes", |k| {
        matches!(k, Kind::Str | Kind::Bytes)
      });
      if let (Some(ka), Some(kb)) = (kind(*a), kind(*b)) {
        if ka != kb {
          errors.push(format!("`{}` joins {} with {}", op, ka, kb));
        }
      }
      if let (Some(ka), Some(d)) = (kind(*a), dest.and_then(kind)) {
        if ka != d {
          errors.push(format!(
            "{} holds {} but `{}` produces {}",
            dest.expect("a destination"),
            d,
            op,
            ka
          ));
        }
      }
    }
    Op::BytesLen(v) => expect(*v, "bytes", |k| k == Kind::Bytes),
    Op::WordAt { bytes, at, .. } => {
      expect(*bytes, "bytes", |k| k == Kind::Bytes);
      expect(*at, "an int index", |k| k == Kind::Int);
    }
    Op::ByteAt(a, i) => {
      expect(*a, "bytes", |k| k == Kind::Bytes);
      expect(*i, "an int index", |k| k == Kind::Int);
    }
    Op::NumberToString(v) => expect(*v, "a number", Kind::is_number),
    Op::Equal(a, b) => {
      if let (Some(ka), Some(kb)) = (kind(*a), kind(*b)) {
        if ka != kb {
          errors.push(format!("`{}` compares {} with {}", op, ka, kb));
        }
      }
    }
    Op::BytesMethod { method, args } => {
      if let Some(s) = args.first() {
        if method.takes_an_array() {
          expect(*s, "an array", |k| matches!(k, Kind::Array(_)));
        } else {
          expect(*s, "bytes", |k| k == Kind::Bytes);
        }
      }
      for a in args.iter().skip(1) {
        if method.takes_numbers() {
          expect(*a, "a number", |k| k == Kind::Number);
        } else {
          expect(*a, "bytes", |k| k == Kind::Bytes);
        }
      }
    }
    Op::Split(op, args) => {
      // The strings first, then places in the first.
      let strings = match op {
        SplitOp::Piece => 1,
        SplitOp::Count | SplitOp::End(_) | SplitOp::Next => 2,
      };
      for (i, a) in args.iter().enumerate() {
        if i < strings {
          expect(*a, "a string", |k| k == Kind::Str);
        } else {
          expect(*a, "an int place", |k| k == Kind::Int);
        }
      }
    }
    Op::StrMethod { method, args } => {
      if let Some(s) = args.first() {
        if method.takes_an_array() {
          expect(*s, "an array", |k| matches!(k, Kind::Array(_)));
        } else if method.takes_a_number_first() {
          expect(*s, "a number", |k| k == Kind::Number);
        } else {
          expect(*s, "a string", |k| k == Kind::Str);
        }
      }
      for (i, a) in args.iter().enumerate().skip(1) {
        if method.number_at(i) {
          expect(*a, "a number", |k| k == Kind::Number);
        } else if method.bytes_at(i) {
          expect(*a, "bytes", |k| k == Kind::Bytes);
        } else {
          expect(*a, "a string", |k| k == Kind::Str);
        }
      }
    }
    Op::ArrayOrder(a, descending) | Op::ArraySorted(a, descending) => {
      expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*descending, "a bool", |k| k == Kind::Bool);
    }
    Op::BytesOfNumbers { xs, .. } => expect(*xs, "an array", |k| matches!(k, Kind::Array(_))),
    Op::NumbersOfBytes {
      bytes, at, count, ..
    } => {
      expect(*bytes, "bytes", |k| k == Kind::Bytes);
      expect(*at, "an int position", |k| k == Kind::Int);
      expect(*count, "an int count", |k| k == Kind::Int);
    }
    Op::ArrayDot(a, b) => {
      expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*b, "an array", |k| matches!(k, Kind::Array(_)));
    }
    Op::ArrayDotAt {
      a,
      at,
      b,
      from,
      count,
    } => {
      expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*b, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*at, "an int index", |k| k == Kind::Int);
      expect(*from, "an int index", |k| k == Kind::Int);
      expect(*count, "an int count", |k| k == Kind::Int);
    }
    Op::ArrayFetch(a, at, count) => {
      expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*at, "an int index", |k| k == Kind::Int);
      expect(*count, "an int count", |k| k == Kind::Int);
    }
    Op::ArrayMatmul([a, b, ints @ ..]) => {
      expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*b, "an array", |k| matches!(k, Kind::Array(_)));
      for i in ints {
        expect(*i, "an int", |k| k == Kind::Int);
      }
    }
    Op::ArrayLaid([xs, at, count, sizes, steps]) => {
      for a in [xs, sizes, steps] {
        expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      }
      expect(*at, "an int index", |k| k == Kind::Int);
      expect(*count, "an int count", |k| k == Kind::Int);
    }
    Op::ArrayRest(a, from, trailing) => {
      expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*from, "an int index", |k| k == Kind::Int);
      expect(*trailing, "an int count", |k| k == Kind::Int);
    }
    Op::Await(t)
    | Op::Suspend(t)
    | Op::Stopped(t)
    | Op::TaskResult(t)
    | Op::LetGo(t)
    | Op::Adopt(t)
    | Op::AwaitBlocking(t) => {
      expect(*t, "a task", |k| matches!(k, Kind::Task(_)));
    }
    Op::TakeResult { task, .. } => {
      expect(*task, "a task", |k| matches!(k, Kind::Task(_)));
    }
    Op::Within { ms, task } => {
      expect(*ms, "a number", |k| k == Kind::Number);
      expect(*task, "a task", |k| matches!(k, Kind::Task(_)));
    }
    Op::RaceAdd { race, task, index } => {
      expect(*race, "a task", |k| matches!(k, Kind::Task(_)));
      expect(*task, "a task", |k| matches!(k, Kind::Task(_)));
      expect(*index, "a number", |k| k == Kind::Number);
    }
    Op::ReadFileAsync(p) => expect(*p, "a string path", |k| k == Kind::Str),
    Op::Net(..)
    | Op::Sqlite(..)
    | Op::Window(..)
    | Op::Audio(..)
    | Op::Crypto(..)
    | Op::Compress(..)
    | Op::Big(..) => {
      let (params, args) = match op {
        Op::Net(net, args) => (net.params(), args),
        Op::Sqlite(sqlite, args) => (sqlite.params(), args),
        Op::Window(window, args) => (window.params(), args),
        Op::Audio(audio, args) => (audio.params(), args),
        Op::Crypto(crypto, args) => (crypto.params(), args),
        Op::Compress(compress, args) => (compress.params(), args),
        Op::Big(big, args) => (big.params(), args),
        _ => return,
      };
      if args.len() != params.len() {
        errors.push(format!(
          "`{}` takes {} arguments, not {}",
          op,
          params.len(),
          args.len()
        ));
      }
      for (a, want) in args.iter().zip(params) {
        if let Some(k) = kind(*a) {
          if k != *want {
            errors.push(format!(
              "`{}` needs {} for {}, but it is {}",
              op, want, a, k
            ));
          }
        }
      }
    }
    Op::WriteFileAsync(p, c) => {
      expect(*p, "a string path", |k| k == Kind::Str);
      expect(*c, "string or bytes contents", |k| {
        matches!(k, Kind::Str | Kind::Bytes)
      });
    }
    Op::ArrayJoin(a, b) => {
      expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*b, "an array", |k| matches!(k, Kind::Array(_)));
    }
    Op::Compare(_, a, b) => {
      if let (Some(ka), Some(kb)) = (kind(*a), kind(*b)) {
        if ka != kb || !(ka.is_number() || matches!(ka, Kind::Bool | Kind::Str | Kind::Bytes)) {
          errors.push(format!("`{}` compares {} with {}", op, ka, kb));
        }
      }
    }
    Op::ReadFile(v) | Op::IsNull(v) | Op::FileErrorKind { path: v, .. } => {
      expect(*v, "a string", |k| k == Kind::Str)
    }
    Op::Write { value, fd, line } => {
      expect(*value, "a number, a bool or a string", |k| {
        matches!(k, Kind::Number | Kind::Bool | Kind::Str)
      });
      expect(*fd, "a number", |k| k == Kind::Number);
      expect(*line, "a bool", |k| k == Kind::Bool);
    }
    Op::WriteFile(a, b) => {
      expect(*a, "a string", |k| k == Kind::Str);
      expect(*b, "a string or bytes", |k| {
        matches!(k, Kind::Str | Kind::Bytes)
      });
    }
    // A closure version reads its captures from its function value the same way.
    Op::Field(v, _) => expect(*v, "an object", |k| {
      matches!(k, Kind::Object(_) | Kind::Func(_))
    }),
    Op::UnionTag(v) | Op::UnionMember(v, _) => {
      expect(*v, "a union", |k| matches!(k, Kind::Union(_)))
    }
    Op::Unbox(v) => expect(*v, "a box", |k| matches!(k, Kind::Boxed(_))),
    Op::IntAdd(a, b)
    | Op::IntSub(a, b)
    | Op::IntLt(a, b)
    | Op::IntEq(a, b)
    | Op::IntWithin(a, b) => {
      expect(*a, "an int", |k| k == Kind::Int);
      expect(*b, "an int", |k| k == Kind::Int);
    }
    Op::IntToNumber(v) => expect(*v, "an int", |k| k == Kind::Int),
    Op::NumberToInt(v) => expect(*v, "a number", |k| k == Kind::Number),
    // Which objects and function values are counted depends on the registries, which the
    // verifier can't see; numbers, booleans and ints never are.
    Op::Dup(v) | Op::Drop(v) => expect(*v, "a counted value", |k| {
      !matches!(k, Kind::Number | Kind::Num(_) | Kind::Bool | Kind::Int)
    }),
    Op::ArrayLen(v) | Op::ArrayPush(v, _) => {
      expect(*v, "an array", |k| matches!(k, Kind::Array(_)))
    }
    Op::Map(op, args) => {
      let count = match op {
        MapOp::Len | MapOp::Keys | MapOp::Values | MapOp::Entries => 1,
        MapOp::Find
        | MapOp::Hash
        | MapOp::ValueAt
        | MapOp::Remove
        | MapOp::Emptied
        | MapOp::EmptiedAt => 2,
        MapOp::Set | MapOp::FindHashed => 3,
        MapOp::SetAt => 5,
      };
      expect(args[0], "a map", |k| matches!(k, Kind::Map(_)));
      if args.len() != count {
        errors.push(format!("`{}` takes {} operands", op.name(), count));
        return;
      }
      let ints = match op {
        MapOp::ValueAt | MapOp::EmptiedAt => 1..,
        MapOp::FindHashed => 2..,
        MapOp::SetAt => 3..,
        _ => return,
      };
      for v in &args[ints] {
        expect(*v, "an int", |k| k == Kind::Int);
      }
    }
    Op::Channel(op, args) => {
      let count = match op {
        ChannelOp::New => 0,
        ChannelOp::Send => 2,
        _ => 1,
      };
      if args.len() != count {
        errors.push(format!("`channel.{}` takes {} operands", op.name(), count));
      } else if count > 0 {
        expect(args[0], "a channel", |k| matches!(k, Kind::Channel(_)));
      }
    }
    Op::Thread(op, args) => {
      let count = match op {
        ThreadOp::Done => 2,
        ThreadOp::Loop => args.len().min(1),
        ThreadOp::Processors => 0,
        _ => 1,
      };
      if args.len() != count {
        errors.push(format!("`thread.{}` takes {} operands", op.name(), count));
      } else {
        match op {
          ThreadOp::Start(..) => expect(args[0], "a function", |k| matches!(k, Kind::Func(_))),
          ThreadOp::Take | ThreadOp::Done => expect(args[0], "an int", |k| k == Kind::Int),
          ThreadOp::Stopping => expect(args[0], "a number", |k| k == Kind::Number),
          ThreadOp::Processors => {}
          ThreadOp::Loop | ThreadOp::Ended => {
            for task in args {
              expect(*task, "a task", |k| matches!(k, Kind::Task(_)));
            }
          }
        }
      }
    }
    // (`simd`'s `store` of `u8`s in bytes.)
    Op::ArraySet(a, i, v) | Op::ArrayPut(a, i, v) if kind(*a) == Some(Kind::Bytes) => {
      let u8s = |k| matches!(k, Kind::Vector(tycheck::typed_hir::NumTy::U8, _));
      expect(*v, "a vector of `u8`s", u8s);
      expect(*i, "an int index", |k| k == Kind::Int);
    }
    Op::ArrayGet(a, i) | Op::ArraySet(a, i, _) | Op::ArrayPut(a, i, _) | Op::ArrayInit(a, i, _) => {
      expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*i, "an int index", |k| k == Kind::Int);
    }
    Op::ArrayOwnIf(a, cond, _) => {
      expect(*a, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*cond, "a boolean", |k| k == Kind::Bool);
    }
    Op::ArrayLone(a) => expect(*a, "an array", |k| matches!(k, Kind::Array(_))),
    Op::ArrayTake { xs, i, lone, .. } => {
      expect(*xs, "an array", |k| matches!(k, Kind::Array(_)));
      expect(*i, "an int index", |k| k == Kind::Int);
      expect(*lone, "a boolean", |k| k == Kind::Bool);
    }
    Op::ArrayReserve(n) => expect(*n, "an int", |k| k == Kind::Int),
    Op::Vector(what, args) => {
      let gives = dest.and_then(kind);
      let of = |i: usize| args.get(i).copied().and_then(kind);
      let number_of = |v: Option<Kind>| match v {
        Some(Kind::Vector(num, _)) => Some(Kind::number(num)),
        Some(Kind::Mask(_)) => Some(Kind::Bool),
        _ => None,
      };
      let count_of = |v: Option<Kind>| match v {
        Some(Kind::Vector(_, count) | Kind::Mask(count)) => count,
        _ => 0,
      };
      let is_vector = matches!(of(0), Some(Kind::Vector(..)));
      let is_mask = matches!(of(0), Some(Kind::Mask(_)));
      let has_ints = is_vector && number_of(of(0)).is_some_and(|k| k.is_integer());
      let has_floats = is_vector && !has_ints;
      let is_int = |i: usize| of(i) == Some(Kind::Int);
      // Each argument is of the first's kind, and so is what it gives.
      let alike = (0..args.len()).all(|i| of(i) == of(0));
      let keeps = alike && gives == of(0);
      let gives_bool = gives == Some(Kind::Bool);
      let half_of = |whole: Option<Kind>, half: Option<Kind>| {
        number_of(whole) == number_of(half) && count_of(whole) == 2 * count_of(half)
      };
      let (count, fits) = match what {
        VectorOp::Splat => (1, of(0).is_some() && of(0) == number_of(gives)),
        VectorOp::Of => {
          let is_one = of(0).is_some() && of(0) == number_of(gives);
          (count_of(gives) as usize, is_one && alike)
        }
        VectorOp::Load => {
          let bytes = Some(Kind::Num(tycheck::typed_hir::NumTy::U8));
          let is_there = match of(0) {
            Some(Kind::Array(_)) => number_of(gives).is_some(),
            Some(Kind::Bytes) => number_of(gives) == bytes,
            _ => false,
          };
          (2, is_there && is_int(1))
        }
        VectorOp::At => {
          let is_one = is_vector || is_mask;
          (2, is_one && is_int(1) && gives == number_of(of(0)))
        }
        VectorOp::Arith(ArithOp::And | ArithOp::Or | ArithOp::Xor) => {
          (2, (has_ints || is_mask) && keeps)
        }
        VectorOp::Arith(ArithOp::Add | ArithOp::Sub | ArithOp::Mul) => (2, is_vector && keeps),
        VectorOp::Arith(ArithOp::Div) => (2, has_floats && keeps),
        VectorOp::Arith(ArithOp::Shl | ArithOp::Shr) => (2, has_ints && keeps),
        VectorOp::Arith(ArithOp::Rem) => (2, false),
        VectorOp::Fits(op) => {
          let is_checked = matches!(op, ArithOp::Add | ArithOp::Sub | ArithOp::Mul);
          (2, is_checked && has_ints && alike && gives_bool)
        }
        VectorOp::Saturating(op) => (
          2,
          matches!(op, ArithOp::Add | ArithOp::Sub) && has_ints && keeps,
        ),
        VectorOp::Sum | VectorOp::MinLane | VectorOp::MaxLane => {
          (1, is_vector && gives == number_of(of(0)))
        }
        VectorOp::SumFits => (1, has_ints && gives_bool),
        VectorOp::MulAdd => (3, has_floats && keeps),
        VectorOp::Neg | VectorOp::Sqrt => (1, has_floats && keeps),
        VectorOp::Abs => (1, is_vector && keeps),
        VectorOp::Min | VectorOp::Max => (2, is_vector && keeps),
        VectorOp::Less | VectorOp::AtMost | VectorOp::Same => (
          2,
          is_vector && alike && gives == Some(Kind::Mask(count_of(of(0)))),
        ),
        VectorOp::Not => (1, is_mask && keeps),
        VectorOp::Any | VectorOp::All => (1, is_mask && gives_bool),
        VectorOp::Count => (
          1,
          is_mask && gives == Some(Kind::Num(tycheck::typed_hir::NumTy::I32)),
        ),
        VectorOp::Choose => {
          let is_one = matches!(gives, Some(Kind::Vector(..)));
          let same = of(1) == gives && of(2) == gives;
          (
            3,
            is_mask && is_one && same && count_of(of(0)) == count_of(gives),
          )
        }
        VectorOp::Convert => {
          let is_one = matches!(gives, Some(Kind::Vector(..)));
          (1, is_vector && is_one && count_of(of(0)) == count_of(gives))
        }
        VectorOp::Low | VectorOp::High => (1, is_vector && half_of(of(0), gives)),
        VectorOp::Join | VectorOp::Interleave => (2, is_vector && alike && half_of(gives, of(0))),
        VectorOp::Swizzle(places) => {
          let count = count_of(of(0));
          let there = places.iter().all(|p| u32::from(*p) < count);
          let is_whole = places.len() == count as usize;
          (1, is_vector && keeps && there && is_whole)
        }
        VectorOp::Dot4 | VectorOp::Dot2 => {
          use tycheck::typed_hir::NumTy::{I16, I32, I8, U8};
          let (a, b, each) = match what {
            VectorOp::Dot4 => (U8, I8, 4),
            _ => (I16, I16, 2),
          };
          let count = count_of(of(0));
          let takes =
            of(0) == Some(Kind::Vector(a, count)) && of(1) == Some(Kind::Vector(b, count));
          (2, takes && gives == Some(Kind::Vector(I32, count / each)))
        }
        VectorOp::Lookup => {
          use tycheck::typed_hir::NumTy::{I8, U8};
          let is_table = matches!(of(0), Some(Kind::Vector(I8 | U8, 16)));
          let places = matches!(of(1), Some(Kind::Vector(U8, _)));
          let as_many = count_of(gives) == count_of(of(1));
          (
            2,
            is_table && places && as_many && number_of(gives) == number_of(of(0)),
          )
        }
      };
      if args.len() != count || !fits {
        errors.push(format!("`{}` doesn't take or give these", op));
      }
    }
    _ => {}
  }
  // Operations with a fixed result kind.
  let result = match op {
    Op::Number(_) | Op::NumberIntrinsic(..) | Op::IntToNumber(_) => Some(Kind::Number),
    Op::ByteAt(..) => Some(Kind::Num(tycheck::typed_hir::NumTy::U8)),
    Op::WordAt { ty, .. } => Some(Kind::Num(*ty)),
    Op::Int(_)
    | Op::IntAdd(..)
    | Op::IntSub(..)
    | Op::ArrayLen(_)
    | Op::Split(SplitOp::Count | SplitOp::End(_) | SplitOp::Next, _)
    | Op::Map(MapOp::Len | MapOp::Find | MapOp::Hash | MapOp::FindHashed, _)
    | Op::Channel(ChannelOp::Len, _)
    | Op::BytesLen(_)
    | Op::UnionTag(_)
    | Op::NumberToInt(_) => Some(Kind::Int),
    Op::Bool(_)
    | Op::HasWide(_)
    | Op::Not(_)
    | Op::ArithOk(..)
    | Op::Compare(..)
    | Op::IntLt(..)
    | Op::IntEq(..)
    | Op::IntWithin(..)
    | Op::Equal(..)
    | Op::Channel(
      ChannelOp::Send
      | ChannelOp::Claim
      | ChannelOp::Closed
      | ChannelOp::Close
      | ChannelOp::Enter(_)
      | ChannelOp::Leave(_),
      _,
    )
    | Op::Thread(ThreadOp::Stopping | ThreadOp::Ended, _)
    | Op::IsNull(_) => Some(Kind::Bool),
    Op::FileErrorKind { .. } => Some(Kind::Int),
    Op::MakeUnion { union, .. } => Some(Kind::Union(*union)),
    Op::MakeBox { boxed, .. } => Some(Kind::Boxed(*boxed)),
    Op::Split(SplitOp::Piece, _) | Op::Str(_) | Op::NumberToString(_) | Op::ReadFile(_) => {
      Some(Kind::Str)
    }
    Op::Bytes(_) => Some(Kind::Bytes),
    Op::WriteFile(..) => Some(Kind::Number),
    _ => None,
  };
  if let (Some(want), Some(d)) = (result, dest) {
    if let Some(k) = kind(d) {
      if k != want {
        errors.push(format!("{} holds {} but `{}` produces {}", d, k, op, want));
      }
    }
  }
}
