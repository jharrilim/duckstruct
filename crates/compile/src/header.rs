//! The C header of a shared library (`kind = "library"`, docs/design/ffi.md, phase 4): a
//! prototype for each `export f`, after what they use of the `extern` blocks: each C
//! `struct` laid out as the library lays it out, each `type` an incomplete struct, and each
//! C function pointer's type a `typedef`.

use std::collections::{BTreeMap, BTreeSet};

use ast::num::NumTy;
use ast::Root;
use hir::ty::TypeExpr;
use hir::{CField, CType, ExportSig, ExportTypeSig};

/// A C function pointer's type of an `extern` block: each parameter's mode (`out`, `take`)
/// and type, and what it gives.
#[derive(Debug, Clone)]
pub(crate) struct PointerType {
  params: Vec<(Option<String>, TypeExpr)>,
  ret: Option<TypeExpr>,
}

/// The C function pointer types declared in `program`'s `extern` blocks, by name.
pub(crate) fn pointer_types(program: &Root) -> BTreeMap<String, PointerType> {
  let mut out = BTreeMap::new();
  for stmt in program.stmts() {
    let ast::Stmt::Extern(block) = stmt else {
      continue;
    };
    if block.is_js() {
      continue;
    }
    for ty in block.types() {
      let (Some(name), Some(signature)) = (ty.name(), ty.signature()) else {
        continue;
      };
      let function = signature.function();
      let modes = signature.modes();
      let params = function
        .param_types()
        .into_iter()
        .enumerate()
        .map(|(i, t)| {
          let mode = modes.get(i).cloned().flatten().map(|(m, _)| m);
          (mode, TypeExpr::lower(t))
        })
        .collect();
      let ret = function.return_type().map(|t| TypeExpr::lower(Some(t)));
      out.insert(name.text().to_string(), PointerType { params, ret });
    }
  }
  out
}

/// What the header declares, found from the exports' types.
struct Header<'a> {
  db: &'a hir::Database,
  pointers: &'a BTreeMap<String, PointerType>,
  /// `struct`s, in the order they're needed (one another uses goes first).
  structs: Vec<String>,
  /// `type`s, declared as incomplete structs.
  handles: BTreeSet<String>,
  /// C function pointer types, in the order they're needed.
  typedefs: Vec<String>,
  /// The module of the export being declared, `None` for the entry file's.
  module: Option<String>,
}

/// The header of the library `name`, whose `exports` are declared with what they use: the
/// entry file's, then each module's under its file, as `files` has them (each module's
/// name and file, in the order they're linked).
pub(crate) fn library_header(
  name: &str,
  exports: &[ExportSig],
  export_types: &[ExportTypeSig],
  db: &hir::Database,
  pointers: &BTreeMap<String, PointerType>,
  files: &[(String, String)],
) -> Result<String, String> {
  let mut h = Header {
    db,
    pointers,
    structs: Vec::new(),
    handles: BTreeSet::new(),
    typedefs: Vec::new(),
    module: None,
  };
  let mut prototypes: Vec<(Option<String>, String)> = Vec::new();
  let freer = db.string_taker().unwrap_or("free").to_string();
  for export in exports {
    h.module = export.module.clone();
    let mut params = Vec::new();
    let mut notes = Vec::new();
    for p in &export.params {
      // Bytes (docs/design/ffi.md, phase 4d): where, and how many.
      if let Some(optional) = p.bytes {
        let len = format!("{}_len", p.name);
        if p.out {
          params.push(format!("uint8_t **{}", p.name));
          params.push(format!("size_t *{}", len));
          notes.push(format!(
            "`{}` is set to a copy the caller frees with `free`{}, and `{}` to how many bytes it has.",
            p.name,
            if optional { ", or NULL" } else { "" },
            len
          ));
        } else {
          params.push(format!("const uint8_t *{}", p.name));
          params.push(format!("size_t {}", len));
          notes.push(format!(
            "`{}` is how many bytes `{}` points to{}.",
            len,
            p.name,
            if optional {
              "; NULL is none at all"
            } else {
              " (it may be NULL when that's 0)"
            }
          ));
        }
        continue;
      }
      let written = match (&p.handle, p.c) {
        (Some(h), _) if p.out => format!("{} **", h.c_name),
        // Given back to let go of (`take`): C mustn't use it after.
        (Some(h), _) if p.take => {
          notes.push(format!(
            "`{}` is let go of{}: don't use it after.",
            p.name,
            if h.optional {
              " (NULL does nothing)"
            } else {
              ""
            }
          ));
          format!("{} *", h.c_name)
        }
        (Some(h), _) => format!("const {} *", h.c_name),
        (None, _) if p.take => {
          notes.push(format!(
            "`{}` must be a string this library gave, and is freed{}.",
            p.name,
            if p.c == CType::OptionalText {
              " (NULL does nothing)"
            } else {
              ""
            }
          ));
          "char *".to_string()
        }
        (None, c) if p.out => {
          if let Some(note) = given_note(c, &freer) {
            notes.push(format!("`{}` is set to {}.", p.name, note));
          }
          format!("{}*", pointer_to(&h.given(c, &p.ty)?))
        }
        (None, CType::Text | CType::OptionalText) => "const char *".to_string(),
        (None, CType::Struct) => format!("const {} *", h.c_type(&p.ty)?),
        (None, _) => h.c_type(&p.ty)?,
      };
      match (&p.handle, p.out) {
        (Some(handle), true) => notes.push(format!(
          "`{}` is set to one the caller lets go of with `{}`{}.",
          p.name,
          letting_go(db, handle),
          if handle.optional { ", or NULL" } else { "" }
        )),
        (Some(handle), false) if handle.optional && !p.take => {
          notes.push(format!("`{}` may be NULL.", p.name))
        }
        _ => {}
      }
      params.push(declared(&written, &p.name));
    }
    if let Some(optional) = export.ret_bytes {
      params.push(format!("size_t *{}", hir::RESULT_LEN));
      notes.insert(
        0,
        format!(
          "Gives a copy the caller frees with `free`{}, and sets `{}` to how many bytes it has.",
          if optional { ", or NULL" } else { "" },
          hir::RESULT_LEN
        ),
      );
    }
    let params = if params.is_empty() {
      "void".to_string()
    } else {
      params.join(", ")
    };
    let ret = match (export.ret, &export.ret_type, &export.ret_handle) {
      (CType::Nothing, _, _) | (_, None, _) => "void".to_string(),
      (CType::Bytes, _, _) => "uint8_t *".to_string(),
      (_, _, Some(handle)) => {
        notes.insert(
          0,
          format!(
            "Gives one the caller lets go of with `{}`{}.",
            letting_go(db, handle),
            if handle.optional { ", or NULL" } else { "" }
          ),
        );
        format!("{} *", handle.c_name)
      }
      (c, Some(ty), None) => {
        if let Some(note) = given_note(c, &freer) {
          notes.insert(0, format!("Gives {}.", note));
        }
        h.given(c, ty)?
      }
    };
    let mut prototype = String::new();
    if !notes.is_empty() {
      prototype.push_str(&format!("/* {} */\n", notes.join(" ")));
    }
    prototype.push_str(&format!(
      "{};\n",
      declared(&ret, &format!("{}({})", export.name, params))
    ));
    prototypes.push((export.module.clone(), prototype));
  }
  let guard: String = name
    .chars()
    .map(|c| {
      if c.is_ascii_alphanumeric() {
        c.to_ascii_uppercase()
      } else {
        '_'
      }
    })
    .collect();
  let mut out = format!(
    "/* The C interface of the Duckstruct library `{name}`: written by `ds build`. */\n\
     #ifndef {guard}_H\n\
     #define {guard}_H\n\n\
     #include <stdbool.h>\n\
     #include <stddef.h>\n\
     #include <stdint.h>\n\n\
     #ifdef __cplusplus\n\
     extern \"C\" {{\n\
     #endif\n\n"
  );
  for handle in &h.handles {
    out.push_str(&format!("typedef struct {0} {0};\n", handle));
  }
  if !h.handles.is_empty() {
    out.push('\n');
  }
  // The library's own types C holds, each with the function that lets go of one.
  for exported in export_types {
    let takers = db.takers_of(&exported.ty);
    if takers.is_empty() {
      out.push_str(&format!(
        "/* A Duckstruct `{ty}`, held until it's given to `{free}` (NULL does nothing). */\n\
         typedef struct {c} {c};\n\
         void {free}({c} *value);\n\n",
        ty = hir::own_name(&exported.ty),
        c = exported.c_name,
        free = exported.free_name(),
      ));
    } else {
      // Let go of through the library's own exports, declared below.
      let by: Vec<String> = takers.iter().map(|t| format!("`{}`", t)).collect();
      out.push_str(&format!(
        "/* A Duckstruct `{ty}`, held until it's given to {by}. */\n\
         typedef struct {c} {c};\n\n",
        ty = hir::own_name(&exported.ty),
        c = exported.c_name,
        by = by.join(" or "),
      ));
    }
  }
  for name in &h.structs.clone() {
    let fields = db
      .c_struct(name)
      .ok_or_else(|| format!("the header: `{}` isn't a C struct", name))?;
    out.push_str(&format!("struct {} {{\n", hir::own_name(name)));
    for (field, layout) in fields {
      let line = match layout {
        CField::Num(t) => declared(num(t)?, &field),
        CField::Bool => declared("bool", &field),
        CField::Ptr | CField::OptionalPtr => declared("void *", &field),
        CField::Struct(s) => declared(&format!("struct {}", hir::own_name(&s)), &field),
        CField::Array(t, n) => format!("{} {}[{}]", num(t)?, field, n),
      };
      out.push_str(&format!("  {};\n", line));
    }
    out.push_str("};\n\n");
  }
  for name in &h.typedefs.clone() {
    let pointer = &pointers[name];
    let mut params = Vec::new();
    for (mode, ty) in &pointer.params {
      let written = h.c_type(ty)?;
      params.push(match mode.as_deref() {
        Some("out") => format!("{} *", written),
        _ => written,
      });
    }
    let params = if params.is_empty() {
      "void".to_string()
    } else {
      params.join(", ")
    };
    let ret = match &pointer.ret {
      Some(t) => h.c_type(t)?,
      None => "void".to_string(),
    };
    out.push_str(&format!("typedef {} (*{})({});\n\n", ret, name, params));
  }
  // The entry file's, then each module's, under its file when there are any of those.
  let by_module = prototypes.iter().any(|(m, _)| m.is_some());
  let groups = std::iter::once((None, None)).chain(
    files
      .iter()
      .map(|(module, file)| (Some(module.as_str()), Some(file.as_str()))),
  );
  for (module, file) in groups {
    let mut first = true;
    for (_, prototype) in prototypes.iter().filter(|(m, _)| m.as_deref() == module) {
      if first && by_module {
        let from = file.unwrap_or(name);
        out.push_str(&match file {
          Some(_) => format!("/* From {}. */\n\n", from),
          None => "/* From the entry file. */\n\n".to_string(),
        });
      }
      first = false;
      out.push_str(prototype);
      out.push('\n');
    }
  }
  out.push_str("#ifdef __cplusplus\n}\n#endif\n\n");
  out.push_str(&format!("#endif /* {}_H */\n", guard));
  Ok(out)
}

/// What a string an export gives C is, for its note: a copy the caller frees, with `free`
/// or the library's export that takes one (`freer`).
fn given_note(c: CType, freer: &str) -> Option<String> {
  match c {
    CType::Str => Some(format!("a copy the caller frees with `{}`", freer)),
    CType::OptionalText => Some(format!("a copy the caller frees with `{}`, or NULL", freer)),
    _ => None,
  }
}

/// The function C lets go of a handle of `handle`'s type with: an export that takes one,
/// or its `_free`.
fn letting_go(db: &hir::Database, handle: &hir::ExportHandle) -> String {
  db.export_types()
    .iter()
    .find(|t| t.ty == handle.ty)
    .map(|t| db.letting_go_of(t))
    .unwrap_or_else(|| format!("{}_free", handle.c_name))
}

/// `ty` with one more `*`: `int32_t *`, `char **`.
fn pointer_to(ty: &str) -> String {
  if ty.ends_with('*') {
    ty.to_string()
  } else {
    format!("{} ", ty)
  }
}

/// `ty` declaring `name`: `int32_t n`, `char *s`.
fn declared(ty: &str, name: &str) -> String {
  if ty.ends_with('*') {
    format!("{}{}", ty, name)
  } else {
    format!("{} {}", ty, name)
  }
}

/// C's name for a number type with a width.
fn num(t: NumTy) -> Result<&'static str, String> {
  Ok(match t {
    NumTy::I8 => "int8_t",
    NumTy::I16 => "int16_t",
    NumTy::I32 => "int32_t",
    NumTy::I64 => "int64_t",
    NumTy::U8 => "uint8_t",
    NumTy::U16 => "uint16_t",
    NumTy::U32 => "uint32_t",
    NumTy::U64 => "uint64_t",
    NumTy::F32 => "float",
    NumTy::F64 => "double",
    other => return Err(format!("the header: C has no type for `{:?}`", other)),
  })
}

impl Header<'_> {
  /// C's name for what an export gives C as the C type `c` (its result, or an `out`'s):
  /// a string is C's to free.
  fn given(&mut self, c: CType, ty: &TypeExpr) -> Result<String, String> {
    match c {
      CType::Str | CType::OptionalText => Ok("char *".to_string()),
      _ => self.c_type(ty),
    }
  }

  /// C's name for the type `ty` crosses as, declaring what it uses.
  fn c_type(&mut self, ty: &TypeExpr) -> Result<String, String> {
    let TypeExpr::Named { path, args, .. } = ty else {
      return Err("the header: a type that doesn't cross into C".to_string());
    };
    let [name] = path.as_slice() else {
      return Err(format!(
        "the header: `{}` doesn't cross into C",
        path.join("::")
      ));
    };
    match (name.as_str(), args.as_slice()) {
      ("boolean", []) => Ok("bool".to_string()),
      ("string", []) => Ok("const char *".to_string()),
      ("Ptr", [to]) => {
        let to = self.c_type(to)?;
        Ok(if to.ends_with('*') {
          format!("{}*", to)
        } else {
          format!("{} *", to)
        })
      }
      // NULL is `None`: the same pointer.
      ("Option", [inner]) => self.c_type(inner),
      (n, []) if self.pointers.contains_key(n) => {
        self.typedef(n)?;
        Ok(n.to_string())
      }
      (n, []) if self.linked_c_struct(n).is_some() => {
        let linked = self.linked_c_struct(n).expect("a C struct");
        self.c_struct(&linked)?;
        Ok(format!("struct {}", n))
      }
      (n, []) => match NumTy::from_name(n) {
        Some(t) => num(t).map(str::to_string),
        // A `type`: C sees a pointer to an incomplete struct.
        None => {
          self.handles.insert(n.to_string());
          Ok(format!("{} *", n))
        }
      },
      _ => Err(format!("the header: `{}` doesn't cross into C", name)),
    }
  }

  /// The C struct `n` names where the export being declared is written, as it's linked:
  /// a module's is qualified (`lib/geo/Point`).
  fn linked_c_struct(&self, n: &str) -> Option<String> {
    if self.db.c_struct(n).is_some() {
      return Some(n.to_string());
    }
    let q = hir::qualified(self.module.as_deref()?, n);
    self.db.c_struct(&q).map(|_| q)
  }

  /// Declares the C struct `name` (as it's linked), after the structs it holds.
  fn c_struct(&mut self, name: &str) -> Result<(), String> {
    if self.structs.iter().any(|s| s == name) {
      return Ok(());
    }
    let fields = self.db.c_struct(name).unwrap_or_default();
    for (_, layout) in &fields {
      if let CField::Struct(inner) = layout {
        let inner = self.linked_c_struct(inner).unwrap_or(inner.clone());
        self.c_struct(&inner)?;
      }
    }
    self.structs.push(name.to_string());
    Ok(())
  }

  /// Declares the C function pointer type `name`, after what its signature uses.
  fn typedef(&mut self, name: &str) -> Result<(), String> {
    if self.typedefs.iter().any(|s| s == name) {
      return Ok(());
    }
    let pointer = self.pointers[name].clone();
    for (_, ty) in &pointer.params {
      self.c_type(ty)?;
    }
    if let Some(ret) = &pointer.ret {
      self.c_type(ret)?;
    }
    self.typedefs.push(name.to_string());
    Ok(())
  }
}
