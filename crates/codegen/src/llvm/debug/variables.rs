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
        let fields = generator.shape(id).fields;
        let name = self.struct_name(generator, kind);
        self.structure(generator, context, &name, llvm, &fields)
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
        self.structure(generator, context, &name, llvm, &fields)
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
        self.structure_of(&name, llvm, &[("data", data, 64), ("length", length, 64)])
      }
      Kind::Boxed(id) => {
        // A pointer to its value.
        self.types().boxing.borrow_mut().push(id);
        let inner = self.type_of(generator, context, generator.box_inner(id));
        self.types().boxing.borrow_mut().pop();
        self.pointer(&name, inner)
      }
      // What's in them is the runtime's: a pointer to a block it keeps.
      Kind::Map(_) | Kind::Task(_) | Kind::Channel(_) => {
        let declared = self.declared(&name);
        self.pointer(&name, declared)
      }
    }
  }

  /// The name a struct kind's type is given: its own, made unique (two instances of a
  /// generic struct share their name), so a debugger looking a declaration up by name finds
  /// this one.
  fn struct_name(&self, generator: &LlvmGenerator<'_>, kind: Kind) -> String {
    let kind = generator.seen_through(kind);
    let base = kind_name(generator, kind);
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
          name = format!("{base}_{n}");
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

  /// The struct `llvm` (a kind's LLVM type) with `fields` of these kinds.
  fn structure(
    &self,
    generator: &LlvmGenerator<'_>,
    context: &'ctx Context,
    name: &str,
    llvm: BasicTypeEnum<'ctx>,
    fields: &[(String, Kind)],
  ) -> DIType<'ctx> {
    let target = &self.types().target;
    let fields: Vec<(&str, DIType<'ctx>, u64)> = fields
      .iter()
      .map(|(field, kind)| {
        let ty = self.type_of(generator, context, *kind);
        let bits = target.get_bit_size(&generator.kind_type(*kind, context));
        (field.as_str(), ty, bits)
      })
      .collect();
    self.structure_of(name, llvm, &fields)
  }

  /// The struct `llvm` with fields of these names, types and sizes in bits.
  fn structure_of(
    &self,
    name: &str,
    llvm: BasicTypeEnum<'ctx>,
    fields: &[(&str, DIType<'ctx>, u64)],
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
      .enumerate()
      .map(|(i, (field, ty, bits))| {
        let offset = target.offset_of_element(&st, i as u32).unwrap_or(0) * 8;
        let align = st
          .get_field_type_at_index(i as u32)
          .map_or(8, |t| target.get_abi_alignment(&t) * 8);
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
