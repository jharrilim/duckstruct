//! Maps, `Map<K, V>` (see docs/design/map.md). They're kept by a C runtime, `map.c`, which a
//! program that uses them is linked with: it finds, adds and removes keys without knowing
//! what they are. For each kind of map, the program gives it a `Types`, generated here:
//! the sizes of a key and a value, and functions that hash and compare keys and that `dup`
//! and `drop` both, each taking a pointer to one.

use inkwell::builder::Builder;
use inkwell::module::Linkage;
use inkwell::types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum, StructType};
use inkwell::values::{
  BasicMetadataValueEnum, BasicValueEnum, FunctionValue, IntValue, PointerValue, ValueKind,
};
use inkwell::{AddressSpace, IntPredicate};

use super::mir::MapOp;
use super::rc::Rc;
use super::runtime::{ALLOC_MAP, ALLOC_RC, FREE};
use super::Kind;

/// The C runtime, which a program using maps is linked with.
pub const RUNTIME_C: &str = include_str!("map.c");

/// Its functions: a program that uses one needs it.
pub(crate) const FUNCTIONS: [&str; 18] = [
  "ds_map_length",
  "ds_map_find",
  "ds_map_find_hashed",
  "ds_map_value",
  "ds_map_set",
  "ds_map_set_at",
  "ds_map_remove",
  "ds_map_emptied",
  "ds_map_emptied_at",
  "ds_map_list",
  "ds_map_equal",
  "ds_map_clear",
  "ds_map_hash_text",
  "ds_map_hash_number",
  "ds_map_hash_int",
  "ds_map_hash_both",
  "ds_map_same_number",
  "ds_map_make_seed",
];

pub(super) fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

impl<'ctx> Rc<'_, 'ctx> {
  /// Emits `op` on `map`, of kind `kind` (of what it gives, for `set`). `args` are its other
  /// operands.
  pub(crate) fn map_op(
    &self,
    b: &Builder<'ctx>,
    op: MapOp,
    kind: Kind,
    map: PointerValue<'ctx>,
    args: &[BasicValueEnum<'ctx>],
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    if self.fast_maps() {
      if let Some(made) = self.fast_map_op(b, op, kind, map, args)? {
        return Ok(made);
      }
    }
    if op == MapOp::Len {
      return self.map_call(b, "ds_map_length", i64_t.into(), &[map.into()]);
    }
    let types = self.map_types(kind)?;
    // A key or value is passed by its address.
    let at = |v: &BasicValueEnum<'ctx>| -> Result<BasicMetadataValueEnum<'ctx>, String> {
      let slot = self.slot(b, v.get_type())?;
      e(b.build_store(slot, *v))?;
      Ok(slot.into())
    };
    let (key, value) = self.parts_of(kind)?;
    match op {
      MapOp::Len => unreachable!("above"),
      MapOp::Find => {
        let key = at(&args[0])?;
        let args = [map.into(), types.into(), key];
        self.map_call(b, "ds_map_find", i64_t.into(), &args)
      }
      MapOp::Hash => {
        let at = at(&args[0])?;
        self.result(b, self.hash_at(key)?, &[at])
      }
      MapOp::FindHashed => {
        let key = at(&args[0])?;
        let args = [map.into(), types.into(), key, args[1].into()];
        self.map_call(b, "ds_map_find_hashed", i64_t.into(), &args)
      }
      MapOp::ValueAt => {
        let args = [map.into(), types.into(), args[0].into()];
        let at = self.map_call(b, "ds_map_value", ptr_t.into(), &args)?;
        let ty = self.generator.kind_type(value, self.context);
        e(b.build_load(ty, at.into_pointer_value(), "value"))
      }
      MapOp::Set => {
        let (key, value) = (at(&args[0])?, at(&args[1])?);
        let args = [map.into(), types.into(), key, value];
        self.map_call(b, "ds_map_set", ptr_t.into(), &args)
      }
      MapOp::SetAt => {
        let (key, value) = (at(&args[0])?, at(&args[1])?);
        let (hash, place) = (args[2].into(), args[3].into());
        let args = [map.into(), types.into(), key, value, hash, place];
        self.map_call(b, "ds_map_set_at", ptr_t.into(), &args)
      }
      MapOp::EmptiedAt => {
        let args = [map.into(), types.into(), args[0].into()];
        self.map_call(b, "ds_map_emptied_at", ptr_t.into(), &args)
      }
      MapOp::Remove | MapOp::Emptied => {
        let name = match op {
          MapOp::Remove => "ds_map_remove",
          _ => "ds_map_emptied",
        };
        let key = at(&args[0])?;
        self.map_call(b, name, ptr_t.into(), &[map.into(), types.into(), key])
      }
      MapOp::Keys | MapOp::Values | MapOp::Entries => {
        let what = match op {
          MapOp::Entries => 0,
          MapOp::Keys => 1,
          _ => 2,
        };
        let what = i64_t.const_int(what, false);
        let args = [map.into(), types.into(), what.into()];
        // (First, as the map may be gone after.)
        let len = self.map_call(b, "ds_map_length", i64_t.into(), &[map.into()])?;
        let data = self.map_call(b, "ds_map_list", ptr_t.into(), &args)?;
        let array = super::array::array_type(self.context).get_undef();
        let array = e(b.build_insert_value(array, data, 0, "array"))?;
        let array = e(b.build_insert_value(array, len, 1, "array"))?;
        Ok(array.into_struct_value().into())
      }
    }
  }

  /// `map_op` with what's generated for the kind of map (`map_paths.rs`), if it's one of those.
  fn fast_map_op(
    &self,
    b: &Builder<'ctx>,
    op: MapOp,
    kind: Kind,
    map: PointerValue<'ctx>,
    args: &[BasicValueEnum<'ctx>],
  ) -> Result<Option<BasicValueEnum<'ctx>>, String> {
    if op == MapOp::Len {
      return self.result(b, self.map_live()?, &[map.into()]).map(Some);
    }
    let key_kind = self.parts_of(kind)?.0;
    let hash = |key: BasicValueEnum<'ctx>| {
      let slot = self.slot(b, key.get_type())?;
      e(b.build_store(slot, key))?;
      self.result(b, self.hash_at(key_kind)?, &[slot.into()])
    };
    let find = |key: BasicValueEnum<'ctx>, hash: BasicValueEnum<'ctx>| {
      let args = [map.into(), key.into(), hash.into()];
      self.result(b, self.map_find(kind)?, &args)
    };
    let set_at = |[key, value, hash, at]: [BasicValueEnum<'ctx>; 4]| {
      let args = [map.into(), key.into(), value.into(), hash.into(), at.into()];
      self.result(b, self.map_set_at(kind)?, &args)
    };
    let emptied = |at: BasicValueEnum<'ctx>| match self.map_emptied_at(kind)? {
      Some(f) => self.result(b, f, &[map.into(), at.into()]),
      None => Ok(map.into()),
    };
    let made = match op {
      MapOp::Find => find(args[0], hash(args[0])?)?,
      MapOp::FindHashed => find(args[0], args[1])?,
      MapOp::ValueAt => self.map_value(b, map, kind, args[0].into_int_value())?,
      MapOp::Set => {
        let hash = hash(args[0])?;
        set_at([args[0], args[1], hash, find(args[0], hash)?])?
      }
      MapOp::SetAt => set_at([args[0], args[1], args[2], args[3]])?,
      MapOp::EmptiedAt => emptied(args[0])?,
      MapOp::Emptied => emptied(find(args[0], hash(args[0])?)?)?,
      _ => return Ok(None),
    };
    Ok(Some(made))
  }

  /// A key and its value, as an entry has them.
  pub(super) fn map_pair(&self, kind: Kind) -> Result<StructType<'ctx>, String> {
    let (key, value) = self.parts_of(kind)?;
    let pair = self.generator.map_entry(key, value);
    let pair = self.generator.kind_type(pair, self.context);
    Ok(pair.into_struct_type())
  }

  /// Lets go of what a map of kind `kind` holds, as its last reference goes.
  pub(super) fn clear_map(
    &self,
    b: &Builder<'ctx>,
    map: PointerValue<'ctx>,
    kind: Kind,
  ) -> Result<(), String> {
    // (`[:]` holds nothing, and is null.)
    if self.generator.map_parts(kind).is_none() {
      return Ok(());
    }
    let types = self.map_types(kind)?;
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let void_t = self.context.void_type();
    let clear = self.external("ds_map_clear", void_t.fn_type(&[ptr_t.into(); 2], false));
    e(b.build_call(clear, &[map.into(), types.into()], "")).map(|_| ())
  }

  /// `a == b`, for two maps of kind `kind`.
  pub(super) fn maps_equal(
    &self,
    b: &Builder<'ctx>,
    kind: Kind,
    x: PointerValue<'ctx>,
    y: PointerValue<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let yes = match self.generator.map_parts(kind) {
      // Neither holds anything.
      None => return Ok(self.context.bool_type().const_int(1, false)),
      Some((_, value)) => {
        let equal = self.same_at("ds_map_value_eq", value)?;
        let args = [
          x.into(),
          y.into(),
          self.map_types(kind)?.into(),
          equal.as_global_value().as_pointer_value().into(),
        ];
        self.map_call(b, "ds_map_equal", i64_t.into(), &args)?
      }
    };
    e(b.build_int_compare(
      IntPredicate::NE,
      yes.into_int_value(),
      i64_t.const_zero(),
      "equal",
    ))
  }

  pub(super) fn parts_of(&self, kind: Kind) -> Result<(Kind, Kind), String> {
    self
      .generator
      .map_parts(kind)
      .ok_or_else(|| format!("LLVM backend: {} without the kinds it holds", kind))
  }

  /// Room on the stack for a value of type `ty`, made where the function starts: one made
  /// in a loop would be another each time round.
  pub(super) fn slot(
    &self,
    b: &Builder<'ctx>,
    ty: BasicTypeEnum<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let entry = b
      .get_insert_block()
      .and_then(|block| block.get_parent())
      .and_then(|f| f.get_first_basic_block())
      .ok_or("LLVM backend: no function to make room in")?;
    let at_entry = self.context.create_builder();
    match entry.get_first_instruction() {
      Some(first) => at_entry.position_before(&first),
      None => at_entry.position_at_end(entry),
    }
    e(at_entry.build_alloca(ty, "slot"))
  }

  pub(super) fn external(
    &self,
    name: &str,
    ty: inkwell::types::FunctionType<'ctx>,
  ) -> FunctionValue<'ctx> {
    self
      .module
      .get_function(name)
      .unwrap_or_else(|| self.module.add_function(name, ty, Some(Linkage::External)))
  }

  /// A call of the C function `name`, which gives a `ret`.
  pub(super) fn map_call(
    &self,
    b: &Builder<'ctx>,
    name: &str,
    ret: BasicTypeEnum<'ctx>,
    args: &[BasicMetadataValueEnum<'ctx>],
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let params: Vec<BasicMetadataTypeEnum<'ctx>> = args
      .iter()
      .map(|a| match a {
        BasicMetadataValueEnum::IntValue(v) => v.get_type().into(),
        BasicMetadataValueEnum::FloatValue(v) => v.get_type().into(),
        _ => self.context.ptr_type(AddressSpace::default()).into(),
      })
      .collect();
    let f = self.external(name, ret.fn_type(&params, false));
    match e(b.build_call(f, args, "map"))?.try_as_basic_value() {
      ValueKind::Basic(v) => Ok(v),
      _ => Err(format!("LLVM backend: `{}` returned no value", name)),
    }
  }

  /// The `Types` of maps of kind `kind` (see `map.c`), a constant.
  pub(super) fn map_types(&self, kind: Kind) -> Result<PointerValue<'ctx>, String> {
    let name = format!("ds_map_types_{}", self.generator.code(kind));
    if let Some(g) = self.module.get_global(&name) {
      return Ok(g.as_pointer_value());
    }
    let (key, value) = self.parts_of(kind)?;
    let (i64_t, ptr_t) = (
      self.context.i64_type(),
      self.context.ptr_type(AddressSpace::default()),
    );
    let pair = self.map_pair(kind)?;
    let size = |k: Kind| {
      let ty = self.generator.kind_type(k, self.context);
      ty.size_of()
        .ok_or_else(|| format!("LLVM backend: {} has no size", k))
    };
    let zero = self.context.i32_type().const_zero();
    let second = self.context.i32_type().const_int(1, false);
    // Where the value is in a pair at address 0.
    let value_at = unsafe { ptr_t.const_null().const_gep(pair, &[zero, second]) };
    let function = |f: FunctionValue<'ctx>| f.as_global_value().as_pointer_value();
    let counts = |f: Option<FunctionValue<'ctx>>| f.map_or(ptr_t.const_null(), function);
    let runtime = |name: &str| {
      self
        .module
        .get_function(name)
        .map(function)
        .ok_or_else(|| format!("LLVM module is missing the runtime's {}", name))
    };
    let parts: Vec<BasicValueEnum<'ctx>> = vec![
      pair
        .size_of()
        .ok_or("LLVM backend: a map's pair has no size")?
        .into(),
      size(key)?.into(),
      size(value)?.into(),
      value_at.const_to_int(i64_t).into(),
      function(self.hash_at(key)?).into(),
      function(self.same_at("ds_map_key_eq", key)?).into(),
      counts(self.counted_at("ds_map_dup", key, |rc, k| rc.dup(k))?).into(),
      counts(self.counted_at("ds_map_drop", key, |rc, k| rc.drop(k))?).into(),
      counts(self.counted_at("ds_map_dup", value, |rc, k| rc.dup(k))?).into(),
      counts(self.counted_at("ds_map_drop", value, |rc, k| rc.drop(k))?).into(),
      runtime(ALLOC_MAP)?.into(),
      runtime(ALLOC_RC)?.into(),
      runtime(FREE)?.into(),
    ];
    let types = self.context.const_struct(&parts, false);
    let global = self.module.add_global(types.get_type(), None, &name);
    global.set_initializer(&types);
    global.set_constant(true);
    global.set_linkage(Linkage::Private);
    Ok(global.as_pointer_value())
  }

  /// The private function `name`, defined the first time with `body`, which returns.
  pub(super) fn map_fn(
    &self,
    name: &str,
    ty: inkwell::types::FunctionType<'ctx>,
    body: impl FnOnce(&Builder<'ctx>, FunctionValue<'ctx>) -> Result<(), String>,
  ) -> Result<FunctionValue<'ctx>, String> {
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let f = self.module.add_function(name, ty, Some(Linkage::Private));
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    body(&b, f)?;
    Ok(f)
  }

  fn load_at(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    param: u32,
    kind: Kind,
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let at = f
      .get_nth_param(param)
      .expect("an address")
      .into_pointer_value();
    e(b.build_load(self.generator.kind_type(kind, self.context), at, "v"))
  }

  /// `dup` or `drop` (`of`) of the value of `kind` at an address. `None` if it isn't counted.
  fn counted_at(
    &self,
    prefix: &str,
    kind: Kind,
    of: impl Fn(&Self, Kind) -> Result<Option<FunctionValue<'ctx>>, String>,
  ) -> Result<Option<FunctionValue<'ctx>>, String> {
    let Some(of_value) = of(self, kind)? else {
      return Ok(None);
    };
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let ty = self.context.void_type().fn_type(&[ptr_t.into()], false);
    let f = self.map_fn(
      &format!("{}_{}", prefix, self.generator.code(kind)),
      ty,
      |b, f| {
        let v = self.load_at(b, f, 0, kind)?;
        e(b.build_call(of_value, &[v.into()], ""))?;
        e(b.build_return(None)).map(|_| ())
      },
    )?;
    Ok(Some(f))
  }

  /// Whether the values of `kind` at two addresses are equal, as an `i64`: as keys (where
  /// NaN is NaN) or as values, by `prefix`.
  pub(super) fn same_at(&self, prefix: &str, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (i64_t, ptr_t) = (
      self.context.i64_type(),
      self.context.ptr_type(AddressSpace::default()),
    );
    let ty = i64_t.fn_type(&[ptr_t.into(); 2], false);
    let name = format!("{}_{}", prefix, self.generator.code(kind));
    let as_keys = prefix == "ds_map_key_eq";
    self.map_fn(&name, ty, |b, f| {
      let (x, y) = (self.load_at(b, f, 0, kind)?, self.load_at(b, f, 1, kind)?);
      match kind {
        Kind::Number if as_keys => {
          let args = [x.into(), y.into()];
          let same = self.map_call(b, "ds_map_same_number", i64_t.into(), &args)?;
          e(b.build_return(Some(&same)))?;
        }
        // The same member, and the same there.
        Kind::Union(_) if as_keys => {
          let tag = |v: BasicValueEnum<'ctx>| {
            e(b.build_extract_value(v.into_struct_value(), 0, "tag")).map(|t| t.into_int_value())
          };
          let (tx, ty) = (tag(x)?, tag(y)?);
          let same = e(b.build_int_compare(IntPredicate::EQ, tx, ty, "same"))?;
          let (check, differ) = (
            self.context.append_basic_block(f, "check"),
            self.context.append_basic_block(f, "differ"),
          );
          e(b.build_conditional_branch(same, check, differ))?;
          b.position_at_end(differ);
          e(b.build_return(Some(&i64_t.const_zero())))?;
          b.position_at_end(check);
          self.each_member(b, f, kind, tx, |member, i| {
            let same = self.same_at(prefix, member)?;
            let args = [
              self.part_at(b, f, 0, kind, i + 1)?.into(),
              self.part_at(b, f, 1, kind, i + 1)?.into(),
            ];
            self.return_call(b, same, &args)
          })?;
        }
        // Every field the same.
        Kind::Object(shape) if as_keys => {
          let fields = self.generator.shape(shape).fields;
          for (i, (_, field)) in fields.into_iter().enumerate() {
            let same = self.same_at(prefix, field)?;
            let args = [
              self.part_at(b, f, 0, kind, i as u32)?.into(),
              self.part_at(b, f, 1, kind, i as u32)?.into(),
            ];
            let same = self.result(b, same, &args)?.into_int_value();
            let (next, differ) = (
              self.context.append_basic_block(f, "next"),
              self.context.append_basic_block(f, "differ"),
            );
            let same = e(b.build_int_compare(IntPredicate::NE, same, i64_t.const_zero(), "same"))?;
            e(b.build_conditional_branch(same, next, differ))?;
            b.position_at_end(differ);
            e(b.build_return(Some(&i64_t.const_zero())))?;
            b.position_at_end(next);
          }
          e(b.build_return(Some(&i64_t.const_int(1, false))))?;
        }
        // What they hold, the same: a box is its address.
        Kind::Boxed(id) if as_keys => {
          let same = self.same_at(prefix, self.generator.box_inner(id))?;
          self.return_call(b, same, &[x.into(), y.into()])?;
        }
        _ => {
          let args = [x.into(), y.into()];
          let ValueKind::Basic(same) =
            e(b.build_call(self.equal(kind)?, &args, "eq"))?.try_as_basic_value()
          else {
            return Err("LLVM backend: `==` returned no value".to_string());
          };
          let same = e(b.build_int_z_extend(same.into_int_value(), i64_t, "same"))?;
          e(b.build_return(Some(&same)))?;
        }
      }
      Ok(())
    })
  }

  /// The hash of the key of `kind` at an address.
  fn hash_at(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (i64_t, ptr_t) = (
      self.context.i64_type(),
      self.context.ptr_type(AddressSpace::default()),
    );
    let ty = i64_t.fn_type(&[ptr_t.into()], false);
    self.map_fn(
      &format!("ds_map_hash_{}", self.generator.code(kind)),
      ty,
      |b, f| {
        let v = self.load_at(b, f, 0, kind)?;
        let of_float = |n: BasicValueEnum<'ctx>| {
          if self.fast_maps() {
            return self.result(b, self.map_hash_f64()?, &[n.into()]);
          }
          self.map_call(b, "ds_map_hash_number", i64_t.into(), &[n.into()])
        };
        let hash = match kind {
          Kind::Number => of_float(v)?,
          // Another type of float: hashed as the f64 it is.
          Kind::Num(t) if t.is_float() => {
            let f64_t = self.context.f64_type();
            let n = e(b.build_float_ext(v.into_float_value(), f64_t, "n"))?;
            of_float(n.into())?
          }
          Kind::Num(t) => {
            let n = if t.is_signed() {
              e(b.build_int_s_extend(v.into_int_value(), i64_t, "n"))?
            } else {
              e(b.build_int_z_extend(v.into_int_value(), i64_t, "n"))?
            };
            if self.fast_maps() {
              self.result(b, self.map_hash_8()?, &[n.into()])?
            } else {
              self.map_call(b, "ds_map_hash_int", i64_t.into(), &[n.into()])?
            }
          }
          Kind::Str | Kind::Bytes => {
            self.map_call(b, "ds_map_hash_text", i64_t.into(), &[v.into()])?
          }
          // (Its low bits aren't used.)
          Kind::Bool => {
            let n = e(b.build_int_z_extend(v.into_int_value(), i64_t, "n"))?;
            e(b.build_left_shift(n, i64_t.const_int(2, false), "hash"))?.into()
          }
          // Its member's, with which it is: those of an enum may have nothing else.
          Kind::Union(_) => {
            let tag = e(b.build_extract_value(v.into_struct_value(), 0, "tag"))?.into_int_value();
            return self.each_member(b, f, kind, tag, |member, i| {
              let args = [self.part_at(b, f, 0, kind, i + 1)?.into()];
              let hash = self.result(b, self.hash_at(member)?, &args)?;
              let which = i64_t.const_int(i.into(), false);
              let args = [which.into(), hash.into()];
              let both = self.map_call(b, "ds_map_hash_both", i64_t.into(), &args)?;
              e(b.build_return(Some(&both))).map(|_| ())
            });
          }
          Kind::Object(shape) => {
            let mut hash: BasicValueEnum<'ctx> = i64_t.const_zero().into();
            let fields = self.generator.shape(shape).fields;
            for (i, (_, field)) in fields.into_iter().enumerate() {
              let args = [self.part_at(b, f, 0, kind, i as u32)?.into()];
              let part = self.result(b, self.hash_at(field)?, &args)?;
              let args = [hash.into(), part.into()];
              hash = self.map_call(b, "ds_map_hash_both", i64_t.into(), &args)?;
            }
            hash
          }
          Kind::Boxed(id) => {
            self.result(b, self.hash_at(self.generator.box_inner(id))?, &[v.into()])?
          }
          _ => return Err(format!("LLVM backend: {} can't be a map's key", kind)),
        };
        e(b.build_return(Some(&hash))).map(|_| ())
      },
    )
  }

  /// `body` for each member of union `kind`, run for the one `tag` says. Each returns.
  fn each_member(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    kind: Kind,
    tag: IntValue<'ctx>,
    body: impl Fn(Kind, u32) -> Result<(), String>,
  ) -> Result<(), String> {
    let i64_t = self.context.i64_type();
    for (i, member) in self.generator.members(kind).into_iter().enumerate() {
      let (this, next) = (
        self.context.append_basic_block(f, "member"),
        self.context.append_basic_block(f, "next"),
      );
      let index = i64_t.const_int(i as u64, false);
      let is_this = e(b.build_int_compare(IntPredicate::EQ, tag, index, "is_this"))?;
      e(b.build_conditional_branch(is_this, this, next))?;
      b.position_at_end(this);
      body(member, i as u32)?;
      b.position_at_end(next);
    }
    e(b.build_unreachable()).map(|_| ())
  }

  /// The address of part `i` of the struct at parameter `param`: an object's field, or after
  /// its tag, a union's member.
  fn part_at(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    param: u32,
    kind: Kind,
    i: u32,
  ) -> Result<PointerValue<'ctx>, String> {
    let at = f
      .get_nth_param(param)
      .expect("an address")
      .into_pointer_value();
    if let Kind::Union(_) = kind {
      return self.generator.member_address(b, self.context, at);
    }
    let ty = self.generator.kind_type(kind, self.context);
    e(b.build_struct_gep(ty, at, i, "part"))
  }

  pub(super) fn result(
    &self,
    b: &Builder<'ctx>,
    callee: FunctionValue<'ctx>,
    args: &[BasicMetadataValueEnum<'ctx>],
  ) -> Result<BasicValueEnum<'ctx>, String> {
    match e(b.build_call(callee, args, "r"))?.try_as_basic_value() {
      ValueKind::Basic(v) => Ok(v),
      _ => Err("LLVM backend: a call that should return a value didn't".to_string()),
    }
  }

  pub(super) fn return_call(
    &self,
    b: &Builder<'ctx>,
    callee: FunctionValue<'ctx>,
    args: &[BasicMetadataValueEnum<'ctx>],
  ) -> Result<(), String> {
    let v = self.result(b, callee, args)?;
    e(b.build_return(Some(&v))).map(|_| ())
  }
}
