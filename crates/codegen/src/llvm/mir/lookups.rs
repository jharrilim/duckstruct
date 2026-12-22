//! One lookup for several operations on a map's key: `m.set(k, m.get_or(k, 0) + 1)` finds `k`
//! once, and so does `m.update(k, ...)` (see docs/design/map-speed.md).
//!
//! What `find` gave stays right for as long as there's the same map to ask. A map only changes
//! when an operation that takes it holds the only reference, and one that's used again later is
//! held for that, so whatever is done in between is done to a copy. So all this looks for is
//! an earlier `find` of the same key in the same map that's always run first. Run before the
//! ownership pass, which then counts what the operations it leaves use.

use std::collections::HashMap;

use super::{ArithOp, Function, Inst, Kind, MapOp, Op, Program, Var, VarInfo};

pub(crate) fn share_lookups(program: &mut Program) {
  for f in program.functions.iter_mut().chain([&mut program.main]) {
    share(f);
  }
}

/// A `find`, which later operations may use.
struct Found {
  block: usize,
  inst: usize,
  /// Its result.
  at: Var,
  /// The key's hash, once something needs it.
  hash: Option<Var>,
}

fn share(func: &mut Function) {
  let count = |wanted: fn(&MapOp) -> bool| {
    let insts = func.blocks.iter().flat_map(|b| &b.insts);
    let ops = insts.filter(|i| matches!(&i.op, Op::Map(op, _) if wanted(op)));
    ops.count()
  };
  let finds = count(|op| *op == MapOp::Find);
  if finds == 0 || finds + count(|op| matches!(op, MapOp::Set | MapOp::Emptied)) < 2 {
    return;
  }
  let dominators = func.dominators();
  let mut same = Same::default();
  let mut found: Vec<Found> = Vec::new();
  let mut by_key: HashMap<(Var, Var), Vec<usize>> = HashMap::new();
  // Each block after those that dominate it, so an operation comes after any it can use.
  for block in func.reverse_postorder() {
    let b = block.0 as usize;
    for i in 0..func.blocks[b].insts.len() {
      let inst = &func.blocks[b].insts[i];
      if let Some(dest) = inst.dest {
        same.define(dest, func.kind(dest), &inst.op);
      }
      let Op::Map(op @ (MapOp::Find | MapOp::Set | MapOp::Emptied), args) = &inst.op else {
        continue;
      };
      let (op, args, dest) = (*op, args.clone(), inst.dest);
      // `[:]` set to something is a map of another kind, whose keys are hashed as its own.
      if op == MapOp::Set && dest.is_none_or(|d| func.kind(d) != func.kind(args[0])) {
        continue;
      }
      let key = (same.of(args[0]), same.of(args[1]));
      let before = by_key.get(&key).and_then(|there| {
        let always_run = |f: &&usize| dominators[b].contains(&found[**f].block);
        there.iter().find(always_run).copied()
      });
      let Some(before) = before else {
        if let (MapOp::Find, Some(at)) = (op, dest) {
          by_key.entry(key).or_default().push(found.len());
          found.push(Found {
            block: b,
            inst: i,
            at,
            hash: None,
          });
        }
        continue;
      };
      let at = found[before].at;
      func.blocks[b].insts[i].op = match op {
        MapOp::Find => Op::SameBits(at),
        MapOp::Emptied => Op::Map(MapOp::EmptiedAt, vec![args[0], at]),
        _ => {
          let hash = *found[before].hash.get_or_insert_with(|| {
            func.vars.push(VarInfo {
              kind: Kind::Int,
              name: None,
            });
            Var(func.vars.len() as u32 - 1)
          });
          Op::Map(MapOp::SetAt, vec![args[0], args[1], args[2], hash, at])
        }
      };
    }
  }
  // Last first, so that those before are still where they were.
  found.sort_by_key(|f| std::cmp::Reverse((f.block, f.inst)));
  for Found {
    block, inst, hash, ..
  } in found
  {
    let Some(hash) = hash else { continue };
    let insts = &mut func.blocks[block].insts;
    let find = &mut insts[inst];
    let Op::Map(op, args) = &mut find.op else {
      continue;
    };
    let hashing = Inst {
      dest: Some(hash),
      op: Op::Map(MapOp::Hash, args.clone()),
      at: find.at,
    };
    *op = MapOp::FindHashed;
    args.push(hash);
    insts.insert(inst, hashing);
  }
}

/// What a variable holds, by the variables it's made of: the same for two that must be equal.
#[derive(PartialEq, Eq, Hash)]
enum Value {
  Constant(String),
  Field(Var, usize),
  Member(Var, usize),
  Unbox(Var),
  Convert(Var),
  Neg(Var),
  Arith(ArithOp, Var, Var),
  Text(Var),
  Concat(Var, Var),
  Object(usize, Vec<Var>),
  Union(usize, usize, Var),
}

/// Which variables hold the same: for each that holds what an earlier one does, that one.
///
/// Maps are the same only if they're one block, not only equal ones, as places are a
/// block's. They are: a map isn't among what's worked out again here, only what it's read
/// from.
#[derive(Default)]
struct Same {
  first: HashMap<(Kind, Value), Var>,
  earlier: HashMap<Var, Var>,
}

impl Same {
  fn of(&self, v: Var) -> Var {
    self.earlier.get(&v).copied().unwrap_or(v)
  }

  fn define(&mut self, dest: Var, kind: Kind, op: &Op) {
    let of = |v: &Var| self.of(*v);
    let value = match op {
      Op::Number(_) | Op::NumConst(_) | Op::Bool(_) | Op::Str(_) | Op::Bytes(_) | Op::Int(_) => {
        Value::Constant(format!("{:?}", op))
      }
      Op::Field(v, i) => Value::Field(of(v), *i),
      Op::UnionMember(v, i) => Value::Member(of(v), *i),
      Op::Unbox(v) => Value::Unbox(of(v)),
      Op::Convert(v) => Value::Convert(of(v)),
      Op::Neg(v) => Value::Neg(of(v)),
      Op::Arith(op, a, b) => Value::Arith(*op, of(a), of(b)),
      Op::NumberToString(v) => Value::Text(of(v)),
      Op::Concat(a, b) => Value::Concat(of(a), of(b)),
      Op::MakeObject { shape, fields } => Value::Object(*shape, fields.iter().map(of).collect()),
      Op::MakeUnion {
        union,
        member,
        value,
      } => Value::Union(*union, *member, of(value)),
      // The map it was given, as far as where its keys are goes.
      Op::Map(MapOp::Emptied, args) => {
        let map = of(&args[0]);
        self.earlier.insert(dest, map);
        return;
      }
      _ => return,
    };
    let first = *self.first.entry((kind, value)).or_insert(dest);
    if first != dest {
      self.earlier.insert(dest, first);
    }
  }
}
