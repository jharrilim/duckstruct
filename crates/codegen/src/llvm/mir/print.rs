//! A readable text form of MIR, for tests and debugging:
//!
//! ```text
//! fn f_area__o0(v0 (s): object#0) -> number {
//! bb0:
//!   v1: number = field v0.0
//!   v2: number = field v0.1
//!   v3: number = mul v1 v2
//!   ret v3
//! }
//! ```
//!
//! Variables print as `vN`, with their source name in parentheses where they're defined.
//! Kinds print as `number`, `bool`, `string`, or `object#N` / `func#N` / `array#N` for an
//! entry in the generator's registries.

use std::fmt::{self, Display, Formatter, Write};

use super::{
  ArithOp, CmpOp, Function, GlobalInit, Kind, MessagePart, Op, Program, SplitOp, Target,
  Terminator, ThreadOp, Var, VectorOp, Wide,
};

impl Display for Var {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    write!(f, "v{}", self.0)
  }
}

impl Display for Kind {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    match self {
      Kind::Number => write!(f, "number"),
      Kind::Num(t) => write!(f, "{}", t),
      Kind::Bool => write!(f, "bool"),
      Kind::Str => write!(f, "string"),
      Kind::Bytes => write!(f, "bytes"),
      Kind::Object(id) => write!(f, "object#{}", id),
      Kind::Func(id) => write!(f, "func#{}", id),
      Kind::Array(id) => write!(f, "array#{}", id),
      Kind::Map(id) => write!(f, "map#{}", id),
      Kind::Int => write!(f, "int"),
      Kind::Vector(num, count) => write!(f, "{}x{}", num, count),
      Kind::Mask(count) => write!(f, "mask{}", count),
      Kind::Union(id) => write!(f, "union#{}", id),
      Kind::Task(id) => write!(f, "task#{}", id),
      Kind::Boxed(id) => write!(f, "box#{}", id),
      Kind::Channel(id) => write!(f, "channel#{}", id),
    }
  }
}

impl Display for VectorOp {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      VectorOp::Arith(op) => return write!(f, "{}", op),
      VectorOp::Fits(op) => return write!(f, "{}_ok", op),
      VectorOp::Saturating(op) => return write!(f, "saturating_{}", op),
      VectorOp::Splat => "splat",
      VectorOp::Swizzle(places) => return write!(f, "swizzle{:?}", places),
      VectorOp::Interleave => "interleave",
      VectorOp::Dot4 => "dot4",
      VectorOp::Dot2 => "dot2",
      VectorOp::Lookup => "lookup",
      VectorOp::Of => "of",
      VectorOp::Load => "load",
      VectorOp::At => "at",
      VectorOp::Neg => "neg",
      VectorOp::MulAdd => "mul_add",
      VectorOp::Sum => "sum",
      VectorOp::SumFits => "sum_ok",
      VectorOp::Min => "min",
      VectorOp::Max => "max",
      VectorOp::Abs => "abs",
      VectorOp::Sqrt => "sqrt",
      VectorOp::MinLane => "min_lane",
      VectorOp::MaxLane => "max_lane",
      VectorOp::Less => "less",
      VectorOp::AtMost => "at_most",
      VectorOp::Same => "same",
      VectorOp::Not => "not",
      VectorOp::Any => "any",
      VectorOp::All => "all",
      VectorOp::Count => "count",
      VectorOp::Choose => "choose",
      VectorOp::Convert => "convert",
      VectorOp::Low => "low",
      VectorOp::High => "high",
      VectorOp::Join => "join",
    })
  }
}

impl Display for ArithOp {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      ArithOp::Add => "add",
      ArithOp::Sub => "sub",
      ArithOp::Mul => "mul",
      ArithOp::Div => "div",
      ArithOp::Rem => "rem",
      ArithOp::And => "and",
      ArithOp::Or => "or",
      ArithOp::Xor => "xor",
      ArithOp::Shl => "shl",
      ArithOp::Shr => "shr",
    })
  }
}

impl Display for CmpOp {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      CmpOp::Eq => "eq",
      CmpOp::Ne => "ne",
      CmpOp::Lt => "lt",
      CmpOp::Le => "le",
      CmpOp::Gt => "gt",
      CmpOp::Ge => "ge",
    })
  }
}

fn list(vars: &[Var]) -> String {
  vars
    .iter()
    .map(|v| v.to_string())
    .collect::<Vec<_>>()
    .join(", ")
}

impl Display for Op {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    match self {
      Op::Number(n) => write!(f, "number {}", n),
      Op::DebugBind(name, v) => write!(f, "debug_bind {:?} {}", name, v),
      Op::Bool(b) => write!(f, "bool {}", b),
      Op::Str(s) => write!(f, "string {:?}", s),
      Op::Bytes(bytes) => write!(f, "bytes {}", tycheck::typed_hir::bytes_text(bytes)),
      Op::BytesLen(v) => write!(f, "bytes_len {}", v),
      Op::ByteAt(v, i) => write!(f, "byte_at {} {}", v, i),
      Op::Arith(op, a, b) => write!(f, "{} {} {}", op, a, b),
      Op::Neg(v) => write!(f, "neg {}", v),
      Op::TopBit(v) => write!(f, "top_bit {}", v),
      Op::Opaque(v) => write!(f, "opaque {}", v),
      Op::Hidden(v) => write!(f, "hidden {}", v),
      Op::NumConst(n) => write!(f, "num {}", n.text()),
      Op::ArithOk(op, a, b) => write!(f, "{}_ok {} {}", op, a, b),
      Op::Convert(v) => write!(f, "convert {}", v),
      Op::BitCast(v) => write!(f, "bitcast {}", v),
      Op::NumberIntrinsic(name, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "{} {}", name, args.join(" "))
      }
      Op::Choose(c, a, b) => write!(f, "choose {} {} {}", c, a, b),
      Op::Not(v) => write!(f, "not {}", v),
      Op::Compare(op, a, b) => write!(f, "cmp.{} {} {}", op, a, b),
      Op::Concat(a, b) => write!(f, "concat {} {}", a, b),
      Op::NumberToString(v) => write!(f, "number_to_string {}", v),
      Op::Equal(a, b) => write!(f, "equal {} {}", a, b),
      Op::BytesMethod { method, args } => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "bytes.{} {}", method.name(), args.join(" "))
      }
      Op::StrMethod { method, args } => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "str.{} {}", method.name(), args.join(" "))
      }
      Op::Split(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        let name = match op {
          SplitOp::Count => "count",
          SplitOp::End(_) => "end",
          SplitOp::Piece => "piece",
          SplitOp::Next => "next",
        };
        write!(f, "split_{} {}", name, args.join(" "))
      }
      Op::ArrayJoin(a, b) => write!(f, "array_join {} {}", a, b),
      Op::Await(t) => write!(f, "await {}", t),
      Op::Suspend(t) => write!(f, "suspend {}", t),
      Op::Stopped(t) => write!(f, "stopped {}", t),
      Op::TaskResult(t) => write!(f, "task_result {}", t),
      Op::LetGo(t) => write!(f, "let_go {}", t),
      Op::TakeResult { task, result } => write!(f, "take_result {} {}", task, result),
      Op::Adopt(t) => write!(f, "adopt {}", t),
      Op::Within { ms, task } => write!(f, "within {} {}", ms, task),
      Op::Race => write!(f, "race"),
      Op::RaceAdd { race, task, index } => write!(f, "race_add {} {} {}", race, task, index),
      Op::AwaitBlocking(t) => write!(f, "await_blocking {}", t),
      Op::ReadFileAsync(p) => write!(f, "read_file_async {}", p),
      Op::WriteFileAsync(p, c) => write!(f, "write_file_async {} {}", p, c),
      Op::Net(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "net.{} {}", op.name(), args.join(" "))
      }
      Op::Sqlite(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "sqlite.{} {}", op.name(), args.join(" "))
      }
      Op::Window(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "window.{} {}", op.name(), args.join(" "))
      }
      Op::Audio(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "audio.{} {}", op.name(), args.join(" "))
      }
      Op::Foreign { symbol, args, .. } => {
        let args: Vec<String> = args.iter().map(|(a, _, _)| a.to_string()).collect();
        write!(f, "foreign.{} {}", symbol, args.join(" "))
      }
      Op::ForeignThrough {
        address,
        symbol,
        args,
        ..
      } => {
        let args: Vec<String> = args.iter().map(|(a, _, _)| a.to_string()).collect();
        write!(
          f,
          "foreign_through.{} {} {}",
          symbol,
          address,
          args.join(" ")
        )
      }
      Op::ForeignSlot(c) => write!(f, "foreign_slot {:?}", c),
      Op::ForeignLoad(a, _) => write!(f, "foreign_load {}", a),
      Op::SameBits(a) => write!(f, "same_bits {}", a),
      Op::CMemory { size, align } => write!(f, "c_memory {} align {}", size, align),
      Op::CallbackAddress(name) => write!(f, "callback_address {}", name),
      Op::CallbackContext(v, boxed) => write!(f, "callback_context {} box#{}", v, boxed),
      Op::KeepCallback(v) => write!(f, "keep_callback {}", v),
      Op::HandOver(v) => write!(f, "hand_over {}", v),
      Op::ReleaseHandle(v, boxed) => write!(f, "release_handle {} box#{}", v, boxed),
      Op::CLoad(a, offset, c) => write!(f, "c_load {}+{} {:?}", a, offset, c),
      Op::CStore(a, offset, c, v) => write!(f, "c_store {}+{} {:?} {}", a, offset, c, v),
      Op::CArrayOut(a, offset, t, n) => {
        write!(f, "c_array_out {}+{} [{}; {}]", a, offset, t.name(), n)
      }
      Op::CArrayIn(a, offset, t, v) => write!(f, "c_array_in {}+{} {} {}", a, offset, t.name(), v),
      Op::COffset(a, i, size) => write!(f, "c_offset {} {} * {}", a, i, size),
      Op::ForeignText(a) => write!(f, "foreign_text {}", a),
      Op::Crypto(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "crypto.{} {}", op.name(), args.join(" "))
      }
      Op::Big(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "big.{} {}", op.name(), args.join(" "))
      }
      Op::Compress(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "compress.{} {}", op.name(), args.join(" "))
      }
      Op::BytesOfNumbers { xs, big } => {
        write!(
          f,
          "bytes_of_numbers.{} {}",
          if *big { "be" } else { "le" },
          xs
        )
      }
      Op::WordAt { bytes, at, ty, big } => {
        let order = if *big { "be" } else { "le" };
        write!(f, "{}_at.{} {} {}", ty.name(), order, bytes, at)
      }
      Op::NumbersOfBytes {
        bytes,
        at,
        count,
        ty,
        big,
      } => {
        let order = if *big { "be" } else { "le" };
        write!(
          f,
          "{}s_of_bytes.{} {} {} {}",
          ty.name(),
          order,
          bytes,
          at,
          count
        )
      }
      Op::Vector(op, args) => write!(f, "vector.{} {}", op, list(args)),
      Op::ArrayDot(a, b) => write!(f, "dot {} {}", a, b),
      Op::ArrayDotAt {
        a,
        at,
        b,
        from,
        count,
      } => write!(f, "dot {}[{}..] {}[{}..] {}", a, at, b, from, count),
      Op::ArrayFetch(a, at, count) => write!(f, "fetch {}[{}..] {}", a, at, count),
      Op::ArrayMatmul(args) => write!(f, "array_matmul {}", list(args)),
      Op::ArrayLaid(args) => write!(f, "array_laid {}", list(args)),
      Op::ArraySorted(a, descending) => write!(f, "array_sorted {} {}", a, descending),
      Op::ArrayOrder(a, descending) => write!(f, "array_order {} {}", a, descending),
      Op::ArrayRest(a, from, trailing) => write!(f, "array_rest {} {} {}", a, from, trailing),
      Op::Call { func, args } => write!(f, "call {}({})", func, list(args)),
      Op::Print(v) => write!(f, "print {}", v),
      Op::Write { value, fd, line } => write!(f, "write {} to {} line {}", value, fd, line),
      Op::ReadFile(v) => write!(f, "read_file {}", v),
      Op::IsNull(v) => write!(f, "is_null {}", v),
      Op::FileErrorKind { path, write } => write!(
        f,
        "file_error_kind {} {}",
        path,
        if *write { "write" } else { "read" }
      ),
      Op::WriteFile(a, b) => write!(f, "write_file {} {}", a, b),
      Op::MakeObject { shape, fields } => write!(f, "object#{} {{ {} }}", shape, list(fields)),
      Op::Field(v, i) => write!(f, "field {}.{}", v, i),
      Op::MakeFunc { shape, captures } => write!(f, "func#{} [{}]", shape, list(captures)),
      Op::MakeArray { arr, elems } => write!(f, "array#{} [{}]", arr, list(elems)),
      Op::Int(n) => write!(f, "int {}", n),
      Op::IntAdd(a, b) => write!(f, "int_add {} {}", a, b),
      Op::IntSub(a, b) => write!(f, "int_sub {} {}", a, b),
      Op::IntLt(a, b) => write!(f, "int_lt {} {}", a, b),
      Op::IntWithin(a, b) => write!(f, "int_within {} {}", a, b),
      Op::IntEq(a, b) => write!(f, "int_eq {} {}", a, b),
      Op::MakeUnion {
        union,
        member,
        value,
      } => write!(f, "union#{}.{} {}", union, member, value),
      Op::UnionTag(v) => write!(f, "tag {}", v),
      Op::MakeBox { boxed, value } => write!(f, "box#{} {}", boxed, value),
      Op::Unbox(v) => write!(f, "unbox {}", v),
      Op::UnionMember(v, i) => write!(f, "member {}.{}", v, i),
      Op::IntToNumber(v) => write!(f, "int_to_number {}", v),
      Op::NumberToInt(v) => write!(f, "number_to_int {}", v),
      Op::ArrayLen(v) => write!(f, "len {}", v),
      Op::ArrayReserve(n) => write!(f, "reserve {}", n),
      Op::ArraySet(xs, i, v) => write!(f, "set {}[{}] = {}", xs, i, v),
      Op::ArrayPut(xs, i, v) => write!(f, "put {}[{}] = {}", xs, i, v),
      Op::ArrayLone(xs) => write!(f, "lone {}", xs),
      Op::ArrayTake { xs, i, x, lone } => {
        write!(f, "take {} from {}[{}] if {}", x, xs, i, lone)
      }
      Op::ArrayOwnIf(xs, cond, is) => write!(f, "own {} if {} is {}", xs, cond, is),
      Op::ArrayInit(xs, i, v) => write!(f, "init {}[{}] = {}", xs, i, v),
      Op::ArrayPush(a, b) => write!(f, "push {} {}", a, b),
      Op::Map(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "map.{} {}", op.name(), args.join(" "))
      }
      Op::Channel(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        write!(f, "channel.{} {}", op.name(), args.join(" "))
      }
      Op::Thread(op, args) => {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        match op {
          ThreadOp::Start(entry, apart) => {
            let apart = if *apart { "_apart" } else { "" };
            write!(f, "thread.start{} {} {}", apart, entry, args.join(" "))
          }
          op => write!(f, "thread.{} {}", op.name(), args.join(" ")),
        }
      }
      Op::ArrayGet(v, i) => write!(f, "get {}[{}]", v, i),
      Op::LoadGlobal(name) => write!(f, "load_global {}", name),
      Op::StoreGlobal(name, v) => write!(f, "store_global {} {}", name, v),
      Op::ReplaceGlobal(name, v) => write!(f, "replace_global {} {}", name, v),
      Op::Zero => write!(f, "zero"),
      Op::HasWide(wide) => match wide {
        Wide::W256 | Wide::W512 => write!(f, "has_wide {}", wide.bits()),
        Wide::W256Vnni | Wide::Dot | Wide::I8mm => write!(f, "has_wide {wide:?}"),
      },
      Op::Dup(v) => write!(f, "dup {}", v),
      Op::Drop(v) => write!(f, "drop {}", v),
    }
  }
}

impl Display for Target {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    if self.args.is_empty() {
      write!(f, "bb{}", self.block.0)
    } else {
      write!(f, "bb{}({})", self.block.0, list(&self.args))
    }
  }
}

impl Display for Terminator {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    match self {
      Terminator::Ret(v) => write!(f, "ret {}", v),
      Terminator::Jump(t) => write!(f, "jump {}", t),
      Terminator::Branch {
        cond,
        then,
        otherwise,
      } => write!(f, "branch {} {} {}", cond, then, otherwise),
      Terminator::Abort => write!(f, "abort"),
      Terminator::Cancelled => write!(f, "cancelled"),
      Terminator::Fail(v, None) => write!(f, "fail {}", v),
      Terminator::Fail(v, Some(at)) => {
        write!(f, "fail {} at {}:{}:{}", v, at.file, at.line, at.column)
      }
      Terminator::FailWith { parts, .. } => {
        write!(f, "fail")?;
        for part in parts {
          match part {
            MessagePart::Text(t) => write!(f, " {:?}", t)?,
            MessagePart::Number(v) => write!(f, " {}", v)?,
          }
        }
        Ok(())
      }
      Terminator::Exit(v) => write!(f, "exit {}", v),
      Terminator::Unset => write!(f, "<unterminated>"),
    }
  }
}

impl Display for Program {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    for g in &self.globals {
      match g.init {
        GlobalInit::Number(n) => writeln!(f, "global {}: {} = {}", g.name, g.kind, n)?,
        GlobalInit::Num(n) => writeln!(f, "global {}: {} = {}", g.name, g.kind, n.text())?,
        GlobalInit::Bool(b) => writeln!(f, "global {}: {} = {}", g.name, g.kind, b)?,
        GlobalInit::Zero => writeln!(f, "global {}: {}", g.name, g.kind)?,
      }
    }
    if !self.globals.is_empty() {
      writeln!(f)?;
    }
    for func in &self.functions {
      writeln!(f, "{}\n", func)?;
    }
    write!(f, "{}", self.main)
  }
}

impl Function {
  /// `v3 (x): number`, as at a definition.
  fn decl(&self, v: Var) -> String {
    let info = &self.vars[v.0 as usize];
    match &info.name {
      Some(name) => format!("{} ({}): {}", v, name, info.kind),
      None => format!("{}: {}", v, info.kind),
    }
  }
}

impl Display for Function {
  fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
    let params = self
      .params
      .iter()
      .map(|p| self.decl(*p))
      .collect::<Vec<_>>()
      .join(", ");
    let coroutine = if self.coroutine { "async " } else { "" };
    writeln!(
      f,
      "{}fn {}({}) -> {} {{",
      coroutine, self.name, params, self.ret
    )?;
    for (i, block) in self.blocks.iter().enumerate() {
      let mut header = format!("bb{}", i);
      if !block.params.is_empty() {
        let ps = block
          .params
          .iter()
          .map(|p| self.decl(*p))
          .collect::<Vec<_>>()
          .join(", ");
        write!(header, "({})", ps)?;
      }
      writeln!(f, "{}:", header)?;
      for inst in &block.insts {
        match inst.dest {
          Some(d) => writeln!(f, "  {} = {}", self.decl(d), inst.op)?,
          None => writeln!(f, "  {}", inst.op)?,
        }
      }
      writeln!(f, "  {}", block.term)?;
    }
    write!(f, "}}")
  }
}
