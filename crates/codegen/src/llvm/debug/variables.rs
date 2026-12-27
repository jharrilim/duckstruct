//! Debug info for variables (`debug = "full"`): each kind of value described as the C-like
//! type it is in memory, and each source name bound in a function (`Op::DebugBind`) as a
//! variable of that type, kept in a stack slot of its own (see docs/design/debug-info.md).

use std::cell::RefCell;
use std::collections::HashMap;

use inkwell::context::Context;
use inkwell::debug_info::{AsDIScope, DIFlags, DIFlagsConstants, DILocalVariable, DIType};
use inkwell::targets::TargetData;
use inkwell::types::{BasicTypeEnum, StructType};
use inkwell::values::{AsValueRef, GlobalValue};
use inkwell::AddressSpace;

use super::{Described, Emitting};
use crate::llvm::kinds::Kind;
use crate::llvm::mir::Place;
use crate::llvm::LlvmGenerator;

// DWARF's encodings of base types.
const DW_ATE_BOOLEAN: u32 = 0x02;
const DW_ATE_FLOAT: u32 = 0x04;
const DW_ATE_SIGNED: u32 = 0x05;
const DW_ATE_SIGNED_CHAR: u32 = 0x06;
const DW_ATE_UNSIGNED: u32 = 0x07;
const DW_ATE_UNSIGNED_CHAR: u32 = 0x08;

/// The types described so far, and what describing them needs.
pub(crate) struct Types<'ctx> {
  /// Sizes, alignments and field offsets, as the target lays values out.
  target: TargetData,
  described: RefCell<HashMap<Kind, DIType<'ctx>>>,
  /// Each struct type's name, given once: by name, the kind it's the name of.
  names: RefCell<HashMap<String, Kind>>,
  /// The boxes being described, innermost last: a box met again inside itself is a pointer
  /// to its struct declared by name, which debuggers find the definition of.
  boxing: RefCell<Vec<usize>>,
  /// The maps being described: one met again inside itself is left a declaration.
  mapping: RefCell<Vec<Kind>>,
  /// Each function's variables, by function, name and kind.
  variables: RefCell<HashMap<(usize, String, Kind), DILocalVariable<'ctx>>>,
}

impl Types<'_> {
  pub(crate) fn new(target: TargetData) -> Self {
    Types {
      target,
      described: RefCell::new(HashMap::new()),
      names: RefCell::new(HashMap::new()),
      boxing: RefCell::new(Vec::new()),
      mapping: RefCell::new(Vec::new()),
      variables: RefCell::new(HashMap::new()),
    }
  }
}

/// A variable of a function: its name and kind, its parameter number (from 1) if it's
/// one, and where it's first bound.
pub(crate) struct Variable<'a> {
  pub(crate) name: &'a str,
  pub(crate) kind: Kind,
  pub(crate) parameter: Option<u32>,
  pub(crate) at: Place,
}

/// What a kind is called in the source, as debuggers show it: `number`, `[string]`,
/// `Map<string, number>`, a struct's name.
fn kind_name(generator: &LlvmGenerator<'_>, kind: Kind) -> String {
  let name = |k: Option<Kind>| k.map_or("?".to_string(), |k| kind_name(generator, k));
  match kind {
    Kind::Number => "number".to_string(),
    Kind::Num(t) => t.name().to_string(),
    Kind::Bool => "boolean".to_string(),
    Kind::Str => "string".to_string(),
    Kind::Bytes => "bytes".to_string(),
    Kind::Int => "i64".to_string(),
    Kind::Vector(num, count) => tycheck::vectors::vector_name((num, count)),
    Kind::Mask(count) => tycheck::vectors::mask_name(count),
    Kind::Object(id) => generator
      .shape(id)
      .name
      .unwrap_or_else(|| "object".to_string()),
    Kind::Func(_) => "closure".to_string(),
    Kind::Array(id) => format!("[{}]", name(generator.array_elem(id))),
    Kind::Map(_) => match generator.map_parts(kind) {
      Some((k, v)) => format!("Map<{}, {}>", name(Some(k)), name(Some(v))),
      None => "Map".to_string(),
    },
    Kind::Task(id) => format!("Task<{}>", name(Some(generator.task_result(id)))),
    Kind::Channel(_) => format!("Channel<{}>", name(generator.channel_carries(kind))),
    Kind::Union(_) => generator
      .members(kind)
      .into_iter()
      .map(|k| kind_name(generator, k))
      .collect::<Vec<_>>()
      .join(" | "),
    Kind::Boxed(id) => kind_name(generator, generator.box_inner(id)),
  }
}

/// A struct kind's name as `print` writes it, for its debug type's name: `Color::Rgb`, `{}`
/// for a struct without a name, `()` for a tuple and `f(_, _)` for a closure. Other kinds
/// go by `kind_name`.
fn written_name(generator: &LlvmGenerator<'_>, kind: Kind) -> String {
  match kind {
    Kind::Object(id) => match generator.shape(id).name {
      Some(name) => tycheck::own_name(&name).to_string(),
      None => "{}".to_string(),
    },
    Kind::Func(id) => {
      let def = generator.func_shape(id).def;
      let count = match generator.tycheck().ty_db.expr(&def) {
        tycheck::typed_hir::TypedExpr::FunctionDef(def) => def.params.len(),
        _ => 0,
      };
      format!("f({})", vec!["_"; count].join(", "))
    }
    _ => kind_name(generator, kind),
  }
}

/// Where a field of a struct's debug type is.
#[derive(Clone, Copy)]
enum Start {
  /// Where this field of the LLVM struct is.
  Field(u32),
  /// So many bits from its start.
  Bits(u64),
}

/// A union member's field name: a struct's own name (`Some` for `Option::Some`), or its
/// kind's (`number`), made a name a debugger can be given.
fn member_name(generator: &LlvmGenerator<'_>, kind: Kind) -> String {
  let name = kind_name(generator, generator.seen_through(kind));
  let last = name.rsplit("::").next().unwrap_or(&name);
  let word: String = last
    .chars()
    .map(|c| {
      if c.is_alphanumeric() || c == '_' {
        c
      } else {
        '_'
      }
    })
    .collect();
  if word.starts_with(|c: char| c.is_alphabetic() || c == '_') {
    word
  } else {
    format!("m{word}")
  }
}

impl<'ctx> Emitting<'ctx> {
  fn types(&self) -> &Types<'ctx> {
    self.types.as_ref().expect("variables are described")
  }

  /// The type values of `kind` are, as debuggers are told.
  pub(crate) fn type_of(
    &self,
    generator: &LlvmGenerator<'_>,
    context: &'ctx Context,
    kind: Kind,
  ) -> DIType<'ctx> {
    if let Some(ty) = self.types().described.borrow().get(&kind) {
      return *ty;
    }
    if let Kind::Boxed(id) = kind {
      if self.types().boxing.borrow().contains(&id) {
        let inner = generator.box_inner(id);
        let declared = self.declared(&self.struct_name(generator, inner));
        return self.pointer(&kind_name(generator, inner), declared);
      }
    }
    let ty = self.describe_kind(generator, context, kind);
    self.types().described.borrow_mut().insert(kind, ty);
    ty
  }

  fn describe_kind(
    &self,
    generator: &LlvmGenerator<'_>,
    context: &'ctx Context,
    kind: Kind,
  ) -> DIType<'ctx> {
    let llvm = generator.kind_type(kind, context);
    let name = kind_name(generator, kind);
    match kind {
      Kind::Number => self.basic("number", 64, DW_ATE_FLOAT),
      Kind::Num(t) => {
        let encoding = if t.is_float() {
          DW_ATE_FLOAT
        } else if t.is_signed() {
          DW_ATE_SIGNED
        } else {
          DW_ATE_UNSIGNED
        };
        self.basic(t.name(), u64::from(t.bits()), encoding)
      }
      Kind::Bool => self.basic("boolean", 8, DW_ATE_BOOLEAN),
      Kind::Int => self.basic("i64", 64, DW_ATE_SIGNED),
      // As C has an array of its numbers.
      Kind::Vector(num, count) => {
        let number = self.type_of(generator, context, Kind::number(num));
        let bits = u64::from(num.bits());
        let numbers = self.builder.create_array_type(
          number,
          bits * u64::from(count),
          num.bits(),
          std::slice::from_ref(&(0..i64::from(count))),
        );
        self.typedef(numbers.as_type(), &name)
      }
      // The bits of an integer.
      Kind::Mask(count) => {
        let bits = u64::from(crate::llvm::vectors::mask_bits(count));
        let whole = self.basic(&format!("u{bits}"), bits, DW_ATE_UNSIGNED);
        self.typedef(whole, &name)
      }
      Kind::Str => {
        let char_t = self.basic("char", 8, DW_ATE_SIGNED_CHAR);
        let pointer = self.pointer("", char_t);
        self.typedef(pointer, "string")
      }
      Kind::Bytes => {
        let byte = self.basic("byte", 8, DW_ATE_UNSIGNED_CHAR);
        let pointer = self.pointer("", byte);
        self.typedef(pointer, "bytes")
      }
      Kind::Object(id) => {
        // In the order they're declared, as `print` writes them.
        let shape = generator.shape(id);
        let names: Vec<String> = shape.fields.iter().map(|(f, _)| f.clone()).collect();
        let declared = match &shape.name {
          Some(name) => generator.tycheck().fields_as_declared(name, names.clone()),
          None => names.clone(),
        };
        let order: Vec<usize> = declared
          .iter()
          .filter_map(|f| names.iter().position(|n| n == f))
          .collect();
        let name = self.struct_name(generator, kind);
        self.structure_in(generator, context, &name, llvm, &shape.fields, &order)
      }
      Kind::Func(id) => {
        let captures = generator.func_shape(id).captures;
        let name = self.struct_name(generator, kind);
        self.structure(generator, context, &name, llvm, &captures)
      }
      Kind::Union(_) => {
        let mut fields = vec![("tag".to_string(), Kind::Int)];
        for member in generator.members(kind) {
          let mut field = member_name(generator, member);
          if fields.iter().any(|(f, _)| *f == field) {
            field = format!("{field}_{}", fields.len());
          }
          fields.push((field, member));
        }
        let name = self.struct_name(generator, kind);
        // The members are all at the same place, after the tag.
        let target = &self.types().target;
        let fields: Vec<(&str, DIType<'ctx>, u64, Start)> = fields
          .iter()
          .enumerate()
          .map(|(i, (field, kind))| {
            let ty = self.type_of(generator, context, *kind);
            let bits = target.get_bit_size(&generator.kind_type(*kind, context));
            (field.as_str(), ty, bits, Start::Bits(i.min(1) as u64 * 64))
          })
          .collect();
        self.structure_of(&name, llvm, &fields)
      }
      Kind::Array(id) => {
        // `{ data, length }`: `*xs.data@xs.length` is its elements.
        let element = match generator.array_elem(id) {
          Some(element) => self.type_of(generator, context, element),
          None => self.basic("byte", 8, DW_ATE_UNSIGNED_CHAR),
        };
        let data = self.pointer("", element);
        let length = self.basic("i64", 64, DW_ATE_SIGNED);
        let name = self.struct_name(generator, kind);
        self.structure_of(
          &name,
          llvm,
          &[
            ("data", data, 64, Start::Field(0)),
            ("length", length, 64, Start::Field(1)),
          ],
        )
      }
      Kind::Boxed(id) => {
        // A pointer to its value.
        self.types().boxing.borrow_mut().push(id);
        let inner = self.type_of(generator, context, generator.box_inner(id));
        self.types().boxing.borrow_mut().pop();
        self.pointer(&name, inner)
      }
      Kind::Map(_) => match generator.map_parts(kind) {
        Some((key, value)) if !self.types().mapping.borrow().contains(&kind) => {
          self.types().mapping.borrow_mut().push(kind);
          let block = self.map_block(generator, context, &name, key, value);
          self.types().mapping.borrow_mut().pop();
          self.pointer(&name, block)
        }
        _ => {
          let declared = self.declared(&name);
          self.pointer(&name, declared)
        }
      },
      // What's in them is the runtime's: a pointer to a block it keeps.
      Kind::Task(_) | Kind::Channel(_) => {
        let declared = self.declared(&name);
        self.pointer(&name, declared)
      }
    }
  }

  /// The name a struct kind's type is given: as `print` writes its kind (`Color::Rgb`, `{}`
  /// for a struct without a name, `()` for a tuple, `f(_)` for a closure), made unique with
  /// `#2`, `#3` (two instances of a generic struct share their name), so a debugger looking a
  /// declaration up by name finds this one. The debugger scripts read it (see
  /// `printers/core.py`).
  fn struct_name(&self, generator: &LlvmGenerator<'_>, kind: Kind) -> String {
    let kind = generator.seen_through(kind);
    let base = written_name(generator, kind);
    let mut names = self.types().names.borrow_mut();
    let mut name = base.clone();
    let mut n = 1;
    loop {
      match names.get(&name) {
        Some(k) if *k == kind => return name,
        None => {
          names.insert(name.clone(), kind);
          return name;
        }
        Some(_) => {
          n += 1;
          name = format!("{base}#{n}");
        }
      }
    }
  }

  fn basic(&self, name: &str, bits: u64, encoding: u32) -> DIType<'ctx> {
    self
      .builder
      .create_basic_type(name, bits, encoding, DIFlags::PUBLIC)
      .expect("a base type with a name and a size")
      .as_type()
  }

  fn pointer(&self, name: &str, to: DIType<'ctx>) -> DIType<'ctx> {
    self
      .builder
      .create_pointer_type(name, to, 64, 64, AddressSpace::default())
      .as_type()
  }

  fn typedef(&self, ty: DIType<'ctx>, name: &str) -> DIType<'ctx> {
    let file = self.unit.get_file();
    self
      .builder
      .create_typedef(ty, name, file, 0, file.as_debug_info_scope(), 64)
      .as_type()
  }

  /// What a map of `key`s to `value`s points to (see `map.c`): how many keys it has, how many
  /// buckets, and the one whose value isn't held just now (or -1), then each bucket's key and
  /// value. After the last are the buckets' tags and the order, which the printers read
  /// (`debug/printers/core.py`).
  fn map_block(
    &self,
    generator: &LlvmGenerator<'_>,
    context: &'ctx Context,
    name: &str,
    key: Kind,
    value: Kind,
  ) -> DIType<'ctx> {
    let target = &self.types().target;
    let file = self.unit.get_file();
    let scope = file.as_debug_info_scope();
    let pair = generator.kind_type(generator.map_entry(key, value), context);
    let BasicTypeEnum::StructType(pair) = pair else {
      unreachable!("a map's pair is an LLVM struct");
    };
    let i64_t = self.basic("i64", 64, DW_ATE_SIGNED);
    let member = |field: &str, ty: DIType<'ctx>, bits: u64, align: u32, offset: u64| {
      self
        .builder
        .create_member_type(
          scope,
          field,
          file,
          0,
          bits,
          align,
          offset,
          DIFlags::PUBLIC,
          ty,
        )
        .as_type()
    };
    let pair_bits = target.get_bit_size(&pair);
    let pair_align = target.get_abi_alignment(&pair) * 8;
    let mut parts = Vec::new();
    for (i, (field, kind)) in [("key", key), ("value", value)].into_iter().enumerate() {
      let ty = self.type_of(generator, context, kind);
      let llvm = generator.kind_type(kind, context);
      let offset = target.offset_of_element(&pair, i as u32).unwrap_or(0) * 8;
      parts.push(member(
        field,
        ty,
        target.get_bit_size(&llvm),
        target.get_abi_alignment(&llvm) * 8,
        offset,
      ));
    }
    let entry = self
      .builder
      .create_struct_type(
        scope,
        &format!("{name} entry"),
        file,
        0,
        pair_bits,
        pair_align,
        DIFlags::PUBLIC,
        None,
        &parts,
        0,
        None,
        "",
      )
      .as_type();
    // One dimension, of no number known: `buckets` says how many.
    #[allow(clippy::single_range_in_vec_init)]
    let pairs = self
      .builder
      .create_array_type(entry, 0, pair_align, &[0..0])
      .as_type();
    let fields = [
      member("live", i64_t, 64, 64, 0),
      member("buckets", i64_t, 64, 64, 64),
      member("emptied", i64_t, 64, 64, 128),
      member("pairs", pairs, 0, pair_align, 192),
    ];
    self
      .builder
      .create_struct_type(
        scope,
        &format!("{name} block"),
        file,
        0,
        192,
        64,
        DIFlags::PUBLIC,
        None,
        &fields,
        0,
        None,
        "",
      )
      .as_type()
  }

  /// A struct declared by `name`, defined elsewhere (or never: what a map holds).
  fn declared(&self, name: &str) -> DIType<'ctx> {
    let file = self.unit.get_file();
    self
      .builder
      .create_struct_type(
        file.as_debug_info_scope(),
        name,
        file,
        0,
        0,
        0,
        DIFlags::FWD_DECL,
        None,
        &[],
        0,
        None,
        "",
      )
      .as_type()
  }

  /// The struct `llvm` (a kind's LLVM type) with `fields` of these kinds, in this order:
  /// `order` gives each one's place in `fields`, which is its place in `llvm`.
  fn structure(
    &self,
    generator: &LlvmGenerator<'_>,
    context: &'ctx Context,
    name: &str,
    llvm: BasicTypeEnum<'ctx>,
    fields: &[(String, Kind)],
  ) -> DIType<'ctx> {
    let order: Vec<usize> = (0..fields.len()).collect();
    self.structure_in(generator, context, name, llvm, fields, &order)
  }

  /// `structure`, with the fields listed in `order` (indexes into `fields`).
  fn structure_in(
    &self,
    generator: &LlvmGenerator<'_>,
    context: &'ctx Context,
    name: &str,
    llvm: BasicTypeEnum<'ctx>,
    fields: &[(String, Kind)],
    order: &[usize],
  ) -> DIType<'ctx> {
    let target = &self.types().target;
    let fields: Vec<(&str, DIType<'ctx>, u64, Start)> = order
      .iter()
      .map(|&i| {
        let (field, kind) = &fields[i];
        let ty = self.type_of(generator, context, *kind);
        let bits = target.get_bit_size(&generator.kind_type(*kind, context));
        (field.as_str(), ty, bits, Start::Field(i as u32))
      })
      .collect();
    self.structure_of(name, llvm, &fields)
  }

  /// The struct `llvm` with fields of these names, types, sizes in bits and starts in
  /// `llvm`, listed in this order.
  fn structure_of(
    &self,
    name: &str,
    llvm: BasicTypeEnum<'ctx>,
    fields: &[(&str, DIType<'ctx>, u64, Start)],
  ) -> DIType<'ctx> {
    let target = &self.types().target;
    let file = self.unit.get_file();
    let scope = file.as_debug_info_scope();
    let BasicTypeEnum::StructType(st) = llvm else {
      unreachable!("a struct kind is an LLVM struct");
    };
    let st: StructType<'ctx> = st;
    let members: Vec<DIType<'ctx>> = fields
      .iter()
      .map(|(field, ty, bits, start)| {
        let (offset, align) = match *start {
          Start::Field(i) => (
            target.offset_of_element(&st, i).unwrap_or(0) * 8,
            st.get_field_type_at_index(i)
              .map_or(8, |t| target.get_abi_alignment(&t) * 8),
          ),
          Start::Bits(bits) => (bits, 64),
        };
        self
          .builder
          .create_member_type(
            scope,
            field,
            file,
            0,
            *bits,
            align,
            offset,
            DIFlags::PUBLIC,
            *ty,
          )
          .as_type()
      })
      .collect();
    self
      .builder
      .create_struct_type(
        scope,
        name,
        file,
        0,
        target.get_bit_size(&st),
        target.get_abi_alignment(&st) * 8,
        DIFlags::PUBLIC,
        None,
        &members,
        0,
        None,
        "",
      )
      .as_type()
  }

  /// The variable `variable` says, in the function `function` describes.
  pub(crate) fn variable(
    &self,
    generator: &LlvmGenerator<'_>,
    context: &'ctx Context,
    function: &Described<'ctx>,
    variable: Variable<'_>,
  ) -> DILocalVariable<'ctx> {
    let Variable {
      name,
      kind,
      parameter,
      at,
    } = variable;
    let key = (function.number, name.to_string(), kind);
    if let Some(variable) = self.types().variables.borrow().get(&key) {
      return *variable;
    }
    let ty = self.type_of(generator, context, kind);
    let scope = function.subprogram.as_debug_info_scope();
    let file = self.files[function.at.file as usize];
    let line = if at.file == function.at.file {
      at.line
    } else {
      function.at.line
    };
    let variable = match parameter {
      Some(n) => {
        self
          .builder
          .create_parameter_variable(scope, name, n, file, line, ty, true, DIFlags::ZERO)
      }
      None => {
        self
          .builder
          .create_auto_variable(scope, name, file, line, ty, true, DIFlags::ZERO, 0)
      }
    };
    self.types().variables.borrow_mut().insert(key, variable);
    variable
  }

  /// Says that `global` is the top-level variable `name`, of `kind`.
  pub(crate) fn global(
    &self,
    generator: &LlvmGenerator<'_>,
    context: &'ctx Context,
    global: GlobalValue<'ctx>,
    name: &str,
    kind: Kind,
  ) {
    use inkwell::llvm_sys::core::LLVMGlobalSetMetadata;
    let ty = self.type_of(generator, context, kind);
    let file = self.unit.get_file();
    let _ = global.get_name();
    let name = name.replace('/', "::");
    let expression = self.builder.create_expression(Vec::new());
    // (Its linkage name is its name: for C, gdb looks a global up by its linkage name.)
    let described = self.builder.create_global_variable_expression(
      self.unit.as_debug_info_scope(),
      &name,
      &name,
      file,
      0,
      ty,
      true,
      Some(expression),
      None,
      0,
    );
    let dbg = context.get_kind_id("dbg");
    // SAFETY: `global` is a global of the module, and `described` metadata of its context.
    unsafe { LLVMGlobalSetMetadata(global.as_value_ref(), dbg, described.as_mut_ptr()) };
  }
}
