//! Hover types and go-to-definition (used by `ds ide` and the language server).

mod resolve;

use std::path::Path;

use ast::{Root, Stmt};
use diagnostics::{
  byte_offset_to_line_character_utf16, line_character_utf16_to_byte_offset, TextRange,
};
use parser::parse;
use syntax::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxToken, TextSize};
use tycheck::typed_db::TypedDatabaseIdx;
use tycheck::typed_hir::{HostOp, Ty, TypedExpr};
use tycheck::TyCheck;

use resolve::{Origin, Site, Source};

use crate::manifest::{self, Backend as ManifestBackend};
use crate::modules;

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct LspPositionJson {
  pub line: u32,
  pub character: u32,
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct LspRangeJson {
  pub start: LspPositionJson,
  pub end: LspPositionJson,
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct IdeLocationJson {
  pub uri: String,
  pub range: LspRangeJson,
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct IdeQueryResult {
  pub hover: Option<String>,
  pub definition: Option<IdeLocationJson>,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub error: Option<String>,
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct IdeSymbol {
  pub module: String,
  pub name: String,
  pub kind: String,
  pub ty: String,
  pub file: String,
  pub range: LspRangeJson,
}

fn text_range_to_lsp_range(source: &str, range: TextRange) -> LspRangeJson {
  let s = u32::from(range.start()) as usize;
  let e = u32::from(range.end()) as usize;
  let (sl, sc) = byte_offset_to_line_character_utf16(source, s);
  let (el, ec) = byte_offset_to_line_character_utf16(source, e);
  LspRangeJson {
    start: LspPositionJson {
      line: sl,
      character: sc,
    },
    end: LspPositionJson {
      line: el,
      character: ec,
    },
  }
}

fn path_to_file_uri(path: &Path) -> String {
  let abs = path.canonicalize().unwrap_or_else(|_| path.to_path_buf());
  format!("file://{}", abs.display())
}

fn std_backend_from_manifest_dir(project_root: Option<&Path>) -> ManifestBackend {
  let Some(root) = project_root else {
    return ManifestBackend::Js;
  };
  manifest::load_manifest(root)
    .map(|m| m.backend())
    .unwrap_or(ManifestBackend::Js)
}

/// The standard library's backend for a manifest's.
fn std_backend(backend: ManifestBackend) -> duckstruct_std::Backend {
  match backend {
    ManifestBackend::Js => duckstruct_std::Backend::Js,
    ManifestBackend::Llvm => duckstruct_std::Backend::Llvm,
  }
}

/// First line: module path; second: type in a `duckstruct` fence (editor highlighting when supported).
/// If `documentation` is non-empty, a horizontal rule and the doc follow.
fn format_hover_markdown(module: &str, ty: &str, documentation: Option<&str>) -> String {
  let mut s = String::new();
  s.push_str("**");
  s.push_str(module);
  s.push_str("**\n\n");
  s.push_str("```duckstruct\n");
  s.push_str(ty);
  s.push_str("\n```");
  if let Some(doc) = documentation {
    let doc = doc.trim();
    if !doc.is_empty() {
      s.push_str("\n\n---\n\n");
      s.push_str(doc);
    }
  }
  s
}

/// Project-relative path as `a::b::file` (file stem), or the file stem when `project_root` is missing.
fn duckstruct_module_display(file_path: &Path, project_root: Option<&Path>) -> String {
  if let Some(root) = project_root {
    if let Ok(rel) = file_path.strip_prefix(root) {
      let path = rel.with_extension("");
      let parts: Vec<String> = path
        .components()
        .filter_map(|c| match c {
          std::path::Component::Normal(os) => os.to_str().map(str::to_string),
          _ => None,
        })
        .filter(|s| !s.is_empty())
        .collect();
      if !parts.is_empty() {
        return parts.join("::");
      }
    }
  }
  file_path
    .file_stem()
    .and_then(|s| s.to_str())
    .unwrap_or("main")
    .to_string()
}

/// The name at `offset`, or ending there.
fn name_at(root: &Root, offset: usize) -> Option<SyntaxToken> {
  let offset = TextSize::try_from(offset).ok()?;
  let around = root.syntax().token_at_offset(offset);
  let is_name = |t: &SyntaxToken| t.kind() == SyntaxKind::Identifier;
  around
    .clone()
    .right_biased()
    .filter(is_name)
    .or_else(|| around.left_biased().filter(is_name))
}

/// The comment right above `declaration`, without its `//`s. Not one that ends a line of
/// code, which is about that line.
fn docs_of(declaration: &SyntaxNode) -> Option<String> {
  let mut lines: Vec<String> = Vec::new();
  let mut token = declaration.first_token()?;
  while let Some(before) = token.prev_token() {
    match before.kind() {
      SyntaxKind::Whitespace if before.text().matches('\n').count() < 2 => {}
      SyntaxKind::Comment => {
        let own_line = before
          .prev_token()
          .is_none_or(|t| t.kind() == SyntaxKind::Whitespace && t.text().contains('\n'));
        if !own_line {
          break;
        }
        let text = before.text().trim();
        let text = match text.strip_prefix("//") {
          Some(line) => line,
          None => text.trim_start_matches("/*").trim_end_matches("*/"),
        };
        lines.push(text.trim().to_string());
      }
      _ => break,
    }
    token = before;
  }
  lines.reverse();
  let docs = lines.join("\n");
  (!docs.trim().is_empty()).then_some(docs)
}

/// The longest declaration shown whole, in lines.
const MOST_LINES: usize = 24;

/// A type's declaration, a field's or a variant's as it's written.
fn written_declaration(site: &Site) -> Option<String> {
  let declaration = site.declaration()?;
  // What comes after it (the next one's comment) is in its node, too.
  let end = declaration
    .descendants_with_tokens()
    .filter_map(SyntaxElement::into_token)
    .filter(|t| !matches!(t.kind(), SyntaxKind::Whitespace | SyntaxKind::Comment))
    .last()?
    .text_range()
    .end();
  let start = declaration.text_range().start();
  let text = declaration.text().to_string();
  let text = &text[..u32::from(end - start) as usize];
  if let Some(Stmt::StructDef(def)) = Stmt::cast(declaration.clone()) {
    if def.opaque().is_some() {
      // What's in it is its module's own business.
      return Some(text.split(['{', '(']).next()?.trim_end().to_string());
    }
  }
  match declaration.kind() {
    SyntaxKind::StructStatement | SyntaxKind::EnumStatement | SyntaxKind::TraitStatement => {
      if text.lines().count() <= MOST_LINES {
        return Some(text.to_string());
      }
      let shown: Vec<&str> = text.lines().take(MOST_LINES).collect();
      Some(format!("{}\n  // ...", shown.join("\n")))
    }
    SyntaxKind::StructField | SyntaxKind::TraitMethodSignature => Some(text.to_string()),
    SyntaxKind::EnumVariant => {
      let Some(Stmt::EnumDef(owner)) = Stmt::cast(declaration.parent()?) else {
        return None;
      };
      Some(format!("{}::{}", owner.name()?.text(), text))
    }
    _ => None,
  }
}

/// The longest string shown with the name it's bound to.
const LONGEST_VALUE: usize = 60;

/// What `value`, called `name`, is, as it'd be declared: `f grow(c: Circle): Circle`,
/// `count: number`, or `most: number = 100` for a value that's always the same.
fn shown_value(tycheck: &TyCheck, name: &str, value: TypedDatabaseIdx) -> String {
  let expr = tycheck.ty_db.expr(&value);
  let ty = expr.ty();
  if let (TypedExpr::FunctionDef(def), Ty::Function { ret, .. }) = (expr, &ty) {
    let params: Vec<String> = def
      .params
      .iter()
      .map(|(name, param)| match name.as_str() {
        "self" => name.clone(),
        // A pattern, which has no name.
        name if name.starts_with(ast::ty::HIDDEN_PARAMETER) => {
          typed("_", &tycheck.ty_db.expr(param).ty())
        }
        name => typed(name, &tycheck.ty_db.expr(param).ty()),
      })
      .collect();
    let declared = tycheck
      .declared_results()
      .find(|(body, _)| *body == def.body);
    let ret = match (declared, ret.as_deref()) {
      (Some((_, declared)), Some(Ty::Task(_))) => Ty::Task(Box::new(declared.clone())),
      (Some((_, declared)), _) => declared.clone(),
      (None, ret) => ret.cloned().unwrap_or(Ty::Void),
    };
    let gives = match ret {
      Ty::Void | Ty::Generic | Ty::Error => String::new(),
      ret => format!(": {}", ret.written()),
    };
    return format!("f {}({}){}", name, params.join(", "), gives);
  }
  let known = match &ty {
    Ty::Number(_, Some(_)) | Ty::Boolean(Some(_)) => Some(ty.to_string()),
    Ty::String(Some(text)) if text.len() <= LONGEST_VALUE => Some(format!("{:?}", text)),
    _ => None,
  };
  match known {
    Some(known) => format!("{} = {}", typed(name, &ty), known),
    None => typed(name, &ty),
  }
}

/// `name: Type`, or only the name when nothing's known of its type.
fn typed(name: &str, ty: &Ty) -> String {
  match ty {
    Ty::Generic | Ty::Error => name.to_string(),
    ty => format!("{}: {}", name, ty.written()),
  }
}

/// `root` (the file at `file_path`, maybe unsaved) checked linked with the modules it uses,
/// and the modules' sources.
fn typecheck_from_root(
  root: Root,
  file_path: &Path,
  project_root: Option<&Path>,
) -> Result<(TyCheck, diagnostics::SourceFiles), String> {
  let backend = std_backend(std_backend_from_manifest_dir(project_root));
  modules::check_file(root, file_path, project_root, backend).map_err(String::from)
}

/// Hover + definition at LSP `(line, character)` in `source`.
///
/// `file_path` is the on-disk path of the document (module resolution). `source` is the text
/// to parse and typecheck (may be unsaved editor content).
///
/// What's shown of a name is what holds wherever the code it's in runs: a parameter's type,
/// not the argument of some call.
pub fn ide_query_at_position(
  source: &str,
  file_path: &Path,
  project_root: Option<&Path>,
  line: u32,
  character: u32,
) -> IdeQueryResult {
  let nothing = |error: Option<String>| IdeQueryResult {
    hover: None,
    definition: None,
    error,
  };
  let Some(byte_offset) = line_character_utf16_to_byte_offset(source, line, character) else {
    return nothing(Some("invalid position (line out of range)".into()));
  };
  let parse = parse(source);
  if !parse.errors.is_empty() {
    return nothing(Some("parse errors".into()));
  }
  let Some(root) = Root::cast(parse.syntax()) else {
    return nothing(Some("failed to build AST".into()));
  };
  let Some(name) = name_at(&root, byte_offset) else {
    return nothing(None);
  };
  let (tycheck, files) = match typecheck_from_root(root.clone(), file_path, project_root) {
    Ok(t) => t,
    Err(e) => return nothing(Some(e)),
  };
  if let Some(found) = method_query(&tycheck, &files, source, file_path, project_root, &name) {
    return found;
  }

  if let Some((text, about)) = browser_member(&tycheck, &name) {
    return IdeQueryResult {
      hover: Some(format_hover_markdown("browser", &text, Some(&about))),
      definition: None,
      error: None,
    };
  }

  let backend = std_backend(std_backend_from_manifest_dir(project_root));
  let site = resolve::declaration_of(&name, &root, source, file_path, project_root, backend)
    .or_else(|| field_read(&tycheck, &files, &name, source, file_path));
  // What `browser` has, by its name.
  let of_browser = site.as_ref().is_some_and(|site| match &site.source.origin {
    Origin::Std(module) => module == "browser",
    _ => false,
  });
  let shown = of_browser.then(|| duckstruct_std::browser_shown(None, name.text()));
  if let Some((text, about)) = shown.flatten() {
    return IdeQueryResult {
      hover: Some(format_hover_markdown("browser", &text, Some(&about))),
      definition: None,
      error: None,
    };
  }
  let value = value_at(&tycheck, &files, &name, site.as_ref());
  let hover = site
    .as_ref()
    .and_then(written_declaration)
    // A field read has a type of its own, which a generic struct's declaration doesn't say.
    .or_else(|| {
      let value = value?;
      let ty = tycheck.ty_db.expr(&value).ty();
      // One of the compiler's own, such as `push`: it has no declaration to go by.
      let built_in = site.is_none() && matches!(ty, Ty::Function { .. });
      match ty.written().to_string().strip_prefix("f(") {
        Some(rest) if built_in => Some(format!("f {}({}", name.text(), rest)),
        _ => Some(shown_value(&tycheck, name.text(), value)),
      }
    })
    .map(|text| {
      let module = match site.as_ref().map(|s| &s.source.origin) {
        Some(Origin::File(path)) => duckstruct_module_display(path, project_root),
        Some(Origin::Std(module)) => module.clone(),
        Some(Origin::Prelude) => "prelude".to_string(),
        None => duckstruct_module_display(file_path, project_root),
      };
      let docs = site.as_ref().and_then(Site::declaration);
      let docs = docs.and_then(|d| docs_of(&d));
      let text = tycheck.diagnostics.unqualified(&text);
      format_hover_markdown(&module, &text, docs.as_deref())
    });
  let definition = site.and_then(|site| match &site.source.origin {
    Origin::File(path) => Some(IdeLocationJson {
      uri: path_to_file_uri(path),
      range: text_range_to_lsp_range(&site.source.text, site.span),
    }),
    Origin::Std(_) | Origin::Prelude => None,
  });
  IdeQueryResult {
    hover,
    definition,
    error: None,
  }
}

/// The declaration of the browser's member that `name` is, and what there is to say of it: one of a
/// value's (`el.scroll_to`), or a type's own (`Response::json`).
fn browser_member(tycheck: &TyCheck, name: &SyntaxToken) -> Option<(String, String)> {
  let of_browser = |ty: &str| ty.strip_prefix("browser/").map(str::to_string);
  if let Some(read) = tycheck.named_at(name.text_range()) {
    let expr = tycheck.ty_db.expr(&read);
    if let TypedExpr::Host { op, args, .. } = expr {
      let owned = matches!(
        op,
        HostOp::Get(_) | HostOp::Set(_) | HostOp::Method { .. } | HostOp::CallMethod(_)
      );
      let object = tycheck.ty_db.expr(args.first().filter(|_| owned)?).ty();
      return object.each().iter().find_map(|ty| match ty {
        Ty::Host(lineage) => {
          let of = of_browser(&lineage[0])?;
          duckstruct_std::browser_shown(Some((&of, false)), name.text())
        }
        _ => None,
      });
    }
  }
  let path: Vec<SyntaxToken> = name
    .parent()?
    .children_with_tokens()
    .filter_map(SyntaxElement::into_token)
    .filter(|t| t.kind() == SyntaxKind::Identifier)
    .collect();
  let at = path.iter().position(|t| t == name)?;
  let of = path.get(at.checked_sub(1)?)?.text();
  tycheck.hosts().get(&format!("browser/{}", of))?;
  duckstruct_std::browser_shown(Some((of, true)), name.text())
}

/// Where the field `name` reads is declared, when it's a struct's.
fn field_read(
  tycheck: &TyCheck,
  files: &diagnostics::SourceFiles,
  name: &SyntaxToken,
  source: &str,
  file_path: &Path,
) -> Option<Site> {
  let read = tycheck.named_at(name.text_range())?;
  let TypedExpr::ObjectFieldAccess { object, .. } = tycheck.ty_db.expr(&read) else {
    return None;
  };
  let Ty::Instance(owner, ..) = tycheck.ty_db.expr(object).ty() else {
    return None;
  };
  let here = Origin::File(file_path.to_path_buf());
  // A linked module's is named with its module (`lib/shapes/Circle`).
  let (origin, text, owner) = match owner.rsplit_once('/') {
    None => (here, source.to_string(), &owner[..]),
    Some((module, owner)) => {
      let file = files.get(&module.replace('/', "::"))?;
      let origin = match (file.path.strip_prefix("std::"), &file.uri) {
        (Some(module), _) => Origin::Std(module.to_string()),
        (None, Some(uri)) => Origin::File(uri.strip_prefix("file://")?.into()),
        (None, None) => return None,
      };
      (origin, file.source.clone(), owner)
    }
  };
  Source::new(origin, text)?.field(owner, name.text())
}

/// What the checker made of `name`, declared at `site`.
fn value_at(
  tycheck: &TyCheck,
  files: &diagnostics::SourceFiles,
  name: &SyntaxToken,
  site: Option<&Site>,
) -> Option<TypedDatabaseIdx> {
  let is_function =
    |value: &TypedDatabaseIdx| matches!(tycheck.ty_db.expr(value), TypedExpr::FunctionDef(_));
  // A function is what its definition says, also where it calls itself, before all of that
  // is known.
  let declared = site.and_then(|site| match &site.source.origin {
    Origin::File(path) => {
      // (However each path is written.)
      let is_it = |uri: &str| {
        let file = uri.strip_prefix("file://").map(Path::new);
        file.is_some_and(|file| path_to_file_uri(file) == path_to_file_uri(path))
      };
      match files
        .iter()
        .find(|(_, f)| f.uri.as_deref().is_some_and(is_it))
      {
        Some((module, _)) => defined_in(tycheck, module, name.text()),
        None => tycheck.named_at(site.span),
      }
    }
    Origin::Std(module) => defined_in(tycheck, module, name.text()),
    Origin::Prelude => None,
  });
  if let Some(function) = declared.filter(is_function) {
    return Some(function);
  }
  let used = || {
    // A path is its last name's value.
    let parent = name.parent()?;
    let is_last = parent
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .filter(|t| t.kind() == SyntaxKind::Identifier)
      .last()
      .as_ref()
      == Some(name);
    let is_use = matches!(
      parent.kind(),
      SyntaxKind::VariableReference | SyntaxKind::PathExpression
    );
    if !is_last || !is_use {
      return None;
    }
    let offset = u32::from(name.text_range().start()) as usize;
    tycheck.referred_to(&tycheck.hir_db.ref_hir_idx_at_byte_offset(offset)?)
  };
  tycheck
    .named_at(name.text_range())
    .or_else(used)
    .or(declared)
}

/// What the item `name` of the linked module `module` is.
fn defined_in(tycheck: &TyCheck, module: &str, name: &str) -> Option<TypedDatabaseIdx> {
  let definition = tycheck.ty_db.definition(&hir::qualified(module, name))?;
  Some(*definition.value())
}

/// Hover and definition for a trait method call (`area` in `c.area()`) the checker resolved:
/// the impl's type, and where the impl's method is written (in this file or a module's).
fn method_query(
  tycheck: &TyCheck,
  files: &diagnostics::SourceFiles,
  source: &str,
  file_path: &Path,
  project_root: Option<&Path>,
  name: &SyntaxToken,
) -> Option<IdeQueryResult> {
  let (impl_fn, hir_fn) = tycheck.method_call_at(name.text_range())?;
  let db = &tycheck.hir_db;
  let shown = shown_value(tycheck, name.text(), impl_fn);
  let shown = tycheck.diagnostics.unqualified(&shown);
  let written = match db.get_expr(&hir_fn) {
    hir::expr::Expr::Function { ast, .. } => ast.name(),
    _ => None,
  };
  let docs = written
    .as_ref()
    .and_then(|name| docs_of(&name.parent()?))
    .filter(|_| !db.is_from_prelude(hir_fn));
  let location = |uri: String, source: &str| {
    written.as_ref().map(|name| IdeLocationJson {
      uri,
      range: text_range_to_lsp_range(source, name.text_range()),
    })
  };
  // Where the impl is: the prelude, a linked module (its file, if it has one), or here.
  let (module, definition) = if db.is_from_prelude(hir_fn) {
    ("prelude".to_string(), None)
  } else if let Some(module) = db.module_of(hir_fn) {
    let file = files.get(module)?;
    let shown = match file.path.strip_prefix("std::") {
      Some(std_module) => std_module.to_string(),
      None => duckstruct_module_display(Path::new(&file.path), project_root),
    };
    let definition = file.uri.clone().and_then(|uri| location(uri, &file.source));
    (shown, definition)
  } else {
    (
      duckstruct_module_display(file_path, project_root),
      location(path_to_file_uri(file_path), source),
    )
  };
  Some(IdeQueryResult {
    hover: Some(format_hover_markdown(&module, &shown, docs.as_deref())),
    definition,
    error: None,
  })
}

fn module_name_for_path(path: &Path) -> String {
  path
    .file_stem()
    .and_then(|s| s.to_str())
    .unwrap_or("")
    .to_string()
}

fn ty_display_for_def(tycheck: &TyCheck, name: &str) -> String {
  tycheck
    .ty_db
    .definition_expr(name)
    .map(|e| e.ty().written().to_string())
    .unwrap_or_default()
}

fn collect_top_level_symbols_ast(
  root: &Root,
  file: &Path,
  source: &str,
  module: &str,
  tycheck: &TyCheck,
) -> Vec<IdeSymbol> {
  let mut out = Vec::new();
  for stmt in root.stmts() {
    match stmt {
      Stmt::VariableDef(def) => {
        if let Some(nt) = def.name() {
          let n = nt.text().to_string();
          out.push(IdeSymbol {
            module: module.to_string(),
            name: n.clone(),
            kind: "variable".into(),
            ty: ty_display_for_def(tycheck, &n),
            file: file.display().to_string(),
            range: text_range_to_lsp_range(source, nt.text_range()),
          });
        }
      }
      Stmt::FunctionDef(def) => {
        if let Some(nt) = def.name() {
          let n = nt.text().to_string();
          out.push(IdeSymbol {
            module: module.to_string(),
            name: n.clone(),
            kind: "function".into(),
            ty: ty_display_for_def(tycheck, &n),
            file: file.display().to_string(),
            range: text_range_to_lsp_range(source, nt.text_range()),
          });
        }
      }
      Stmt::StructDef(def) => {
        if let Some(nt) = def.name() {
          let n = nt.text().to_string();
          out.push(IdeSymbol {
            module: module.to_string(),
            name: n.clone(),
            kind: "struct".into(),
            ty: ty_display_for_def(tycheck, &n),
            file: file.display().to_string(),
            range: text_range_to_lsp_range(source, nt.text_range()),
          });
        }
      }
      Stmt::EnumDef(def) => {
        if let Some(nt) = def.name() {
          let n = nt.text().to_string();
          out.push(IdeSymbol {
            module: module.to_string(),
            name: n.clone(),
            kind: "enum".into(),
            ty: n,
            file: file.display().to_string(),
            range: text_range_to_lsp_range(source, nt.text_range()),
          });
        }
      }
      Stmt::TraitDef(def) => {
        if let Some(nt) = def.name() {
          let n = nt.text().to_string();
          out.push(IdeSymbol {
            module: module.to_string(),
            name: n.clone(),
            kind: "trait".into(),
            ty: ty_display_for_def(tycheck, &n),
            file: file.display().to_string(),
            range: text_range_to_lsp_range(source, nt.text_range()),
          });
        }
      }
      _ => {}
    }
  }
  out
}

/// Top-level symbols for the project entrypoint and all `use`-loaded modules (from disk).
pub fn ide_symbols_project(project_root: &Path) -> Result<Vec<IdeSymbol>, String> {
  let m = manifest::load_manifest(project_root)?;
  let entry_path = manifest::entry_path(project_root)?;
  let entry_src = std::fs::read_to_string(&entry_path)
    .map_err(|e| format!("Failed to read {}: {}", entry_path.display(), e))?;
  let entry_parse = parse(&entry_src);
  let entry_root = Root::cast(entry_parse.syntax()).ok_or_else(|| "entry AST".to_string())?;
  let backend = std_backend(m.backend());
  let (imports, deps) =
    modules::load_modules(&entry_path, Some(project_root), &entry_root, backend)?;
  let entry_tycheck = modules::check_linked(
    entry_root.clone(),
    "main.ds",
    &imports,
    &deps,
    backend,
    hir::Tests::Checked,
  );

  let mut symbols = collect_top_level_symbols_ast(
    &entry_root,
    &entry_path,
    &entry_src,
    &module_name_for_path(&entry_path),
    &entry_tycheck,
  );

  for dep in &deps {
    if dep.name.contains("::") {
      // synthetic std path segment
    }
    // The standard library's have no file, and aren't checked on their own.
    let Some(dep_tycheck) = &dep.tycheck else {
      continue;
    };
    let dep_path = std::path::PathBuf::from(&dep.file.path);
    let dep_src = std::fs::read_to_string(&dep_path)
      .map_err(|e| format!("Failed to read {}: {}", dep_path.display(), e))?;
    let dep_parse = parse(&dep_src);
    if dep_parse.errors.is_empty() {
      if let Some(dep_root) = Root::cast(dep_parse.syntax()) {
        symbols.extend(collect_top_level_symbols_ast(
          &dep_root,
          &dep_path,
          &dep_src,
          &dep.name,
          dep_tycheck,
        ));
      }
    }
  }

  Ok(symbols)
}

#[cfg(test)]
mod tests {
  use std::fs;
  use std::sync::atomic::{AtomicUsize, Ordering};
  use std::sync::Arc;

  use diagnostics::byte_offset_to_line_character_utf16;
  use tempfile::tempdir;

  use super::*;

  #[test]
  fn ide_hover_and_goto_local_let() {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    let src = "let x = 1\nx\n";
    fs::write(&main_ds, src).unwrap();
    let r = ide_query_at_position(src, &main_ds, None, 1, 0);
    assert!(r.error.is_none(), "{:?}", r.error);
    assert_eq!(
      r.hover.as_deref(),
      Some("**main**\n\n```duckstruct\nx: number = 1\n```")
    );
    let def = r.definition.expect("goto x");
    assert!(def.uri.contains("main.ds"));
    assert_eq!(def.range.start.line, 0);
  }

  #[test]
  fn ide_hover_and_goto_a_c_function() {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    let src = "extern \"c\" {\n  f strlen(s: string): u64\n}\nstrlen(\"duck\")\n";
    fs::write(&main_ds, src).unwrap();
    let r = ide_query_at_position(src, &main_ds, None, 3, 0);
    assert!(r.error.is_none(), "{:?}", r.error);
    assert_eq!(
      r.hover.as_deref(),
      Some("**main**\n\n```duckstruct\nf strlen(s: string): u64\n```")
    );
    let def = r.definition.expect("goto strlen");
    assert!(def.uri.contains("main.ds"));
    assert_eq!(def.range.start.line, 1);
  }

  #[test]
  fn ide_goto_cross_file_pub_use() {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    let helper_ds = dir.path().join("helper.ds");
    fs::write(
      &helper_ds,
      r#"pub let ONE = 1;
"#,
    )
    .unwrap();
    let main_src = "use helper::{ONE}\nONE\n";
    fs::write(&main_ds, main_src).unwrap();
    // Second line: `ONE` path ref at column 0
    let r = ide_query_at_position(main_src, &main_ds, None, 1, 0);
    assert!(r.error.is_none(), "{:?}", r.error);
    // Shown with the module it's from.
    assert_eq!(
      r.hover.as_deref(),
      Some("**helper**\n\n```duckstruct\nONE: number = 1\n```")
    );
    let def = r.definition.expect("goto ONE");
    assert!(def.uri.contains("helper.ds"));
  }

  /// Go to definition through a renamed import (`ONE as one`), and through a whole module
  /// `use`d by a longer path (`units::double` after `use geometry::units`).
  #[test]
  fn ide_goto_through_a_rename_and_a_whole_module() {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    fs::create_dir_all(dir.path().join("geometry")).unwrap();
    fs::write(dir.path().join("helper.ds"), "pub let ONE = 1;\n").unwrap();
    fs::write(
      dir.path().join("geometry/units.ds"),
      "pub f double(x: number) = x * 2\n",
    )
    .unwrap();
    let main_src = "use helper::{ ONE as one }\nuse geometry::units\none\nunits::double(2)\n";
    fs::write(&main_ds, main_src).unwrap();
    let r = ide_query_at_position(main_src, &main_ds, None, 2, 0);
    assert!(r.error.is_none(), "{:?}", r.error);
    assert!(r.definition.expect("goto one").uri.contains("helper.ds"));
    let r = ide_query_at_position(main_src, &main_ds, None, 3, 8);
    assert!(r.error.is_none(), "{:?}", r.error);
    assert!(r.definition.expect("goto double").uri.contains("units.ds"));
    // The `ONE` of `ONE as one`: the item itself.
    let r = ide_query_at_position(main_src, &main_ds, None, 0, 14);
    assert!(r.definition.expect("goto ONE").uri.contains("helper.ds"));
  }

  /// Go to definition of a name that a parameter's pattern binds.
  #[test]
  fn ide_goto_a_name_in_a_parameters_pattern() {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    let main_src = "let b = 1\nf g(a, (b, { c: d })) = b + d\ng(1, (2, { c: 3 }))\n";
    fs::write(&main_ds, main_src).unwrap();
    for (at, defined_at) in [(24, 8), (28, 16)] {
      let r = ide_query_at_position(main_src, &main_ds, None, 1, at);
      let range = r.definition.expect("a definition").range;
      assert_eq!((range.start.line, range.start.character), (1, defined_at));
    }
    let r = ide_query_at_position(main_src, &main_ds, None, 1, 2);
    let hover = r.hover.expect("a hover");
    assert!(hover.contains("f g(a, _)"), "{hover}");
  }

  /// Hover names a type defined in a function as it's written.
  #[test]
  fn ide_hover_on_a_value_of_a_functions_type() {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    let main_src =
      "f a(n) {\n  struct P { x: number }\n  let p: P = P { x: n }\n  p\n}\nlet r = a(1)\n";
    fs::write(&main_ds, main_src).unwrap();
    let r = ide_query_at_position(main_src, &main_ds, None, 5, 4);
    let hover = r.hover.expect("a hover");
    assert!(hover.contains("r: P"), "{hover}");
  }

  /// Hover on the `r` of `let r = ...` in `main_src` (a project with `helper.ds`).
  fn hover_on_r(helper_src: &str, main_src: &str) -> IdeQueryResult {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    fs::write(dir.path().join("helper.ds"), helper_src).unwrap();
    fs::write(&main_ds, main_src).unwrap();
    let at = main_src.find("let r").expect("let r") + "let ".len();
    let (line, col) = byte_offset_to_line_character_utf16(main_src, at);
    ide_query_at_position(main_src, &main_ds, None, line, col)
  }

  const HELPER_WITH_ADD: &str = "pub let ONE = 1;\npub f add(a, b) { a + b }\n";

  /// `helper::add(...)` is the module's `add`, typed the same as a call of the imported
  /// `add`, even though `add` itself isn't imported.
  #[test]
  fn ide_qualified_call_types_like_an_imported_call() {
    let imported = hover_on_r(HELPER_WITH_ADD, "use helper::{add}\nlet r = add(1, 2)\n");
    let qualified = hover_on_r(
      HELPER_WITH_ADD,
      "use helper::{ONE}\nlet r = helper::add(1, 2)\n",
    );
    assert!(qualified.error.is_none(), "{:?}", qualified.error);
    assert_eq!(qualified.hover, imported.hover);
  }

  /// A local function with the same name as the module's must not be what
  /// `helper::add(...)` calls. It used to be: each call inlined the local `add` again, 64
  /// levels deep, and two calls in its body made that 2^64 bodies, which ran the
  /// language server's hover out of memory.
  #[test]
  fn ide_qualified_call_ignores_a_local_function_of_the_same_name() {
    let imported = hover_on_r(HELPER_WITH_ADD, "use helper::{add}\nlet r = add(1, 2)\n");
    let main_src = "use helper::{ONE}\n\
       f add(a, b) { helper::add(a, b) + helper::add(a, b) }\n\
       let r = add(1, 2)\n";
    let r = hover_on_r(HELPER_WITH_ADD, main_src);
    assert!(r.error.is_none(), "{:?}", r.error);
    // Same as adding two of the module's results.
    let one_call = hover_on_r(
      HELPER_WITH_ADD,
      "use helper::{add}\nlet a = add(1, 2)\nlet r = a + a\n",
    );
    assert!(imported.hover.is_some());
    assert_eq!(r.hover, one_call.hover);
  }

  /// Hover and definition at the first `needle` in `main_src`, in a project of `files`
  /// (path, source) with its `main.ds` in `src/`.
  fn query_in_project(files: &[(&str, &str)], main_src: &str, needle: &str) -> IdeQueryResult {
    let dir = tempdir().unwrap();
    let root = dir.path();
    fs::write(
      root.join("duckstruct.toml"),
      "entrypoint = \"src/main.ds\"\n",
    )
    .unwrap();
    for (path, source) in files {
      let path = root.join(path);
      fs::create_dir_all(path.parent().unwrap()).unwrap();
      fs::write(path, source).unwrap();
    }
    let main_ds = root.join("src/main.ds");
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(&main_ds, main_src).unwrap();
    let at = main_src.find(needle).expect("needle");
    let (line, col) = byte_offset_to_line_character_utf16(main_src, at);
    ide_query_at_position(main_src, &main_ds, Some(root), line, col)
  }

  const SHAPES: &str = "pub struct Circle { r: number }\npub trait Area { f area(self); }\nimpl Area for Circle { f area(self) = self.r * self.r * 3 }\npub f grow(c: Circle, by: number) = Circle { r: c.r * by }\n";

  /// A method call goes to the impl's method, in the module's file.
  #[test]
  fn ide_method_from_a_module_goes_to_its_impl() {
    let r = query_in_project(
      &[("lib/shapes.ds", SHAPES)],
      "use root::lib::shapes::{ Circle, Area }\nlet c = Circle { r: 2 }\nprint(c.area())\n",
      "area()",
    );
    assert!(r.error.is_none(), "{:?}", r.error);
    let hover = r.hover.expect("hover");
    assert!(hover.starts_with("**lib::shapes**"), "{hover}");
    let def = r.definition.expect("goto area");
    assert!(def.uri.ends_with("lib/shapes.ds"), "{}", def.uri);
    assert_eq!((def.range.start.line, def.range.start.character), (2, 25));
  }

  /// A name in a struct field's default is a use like any other.
  #[test]
  fn ide_hover_and_goto_in_a_default() {
    let src = "let limit = 5\nstruct S { a: number = limit }\nprint(S {}.a)\n";
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    fs::write(&main_ds, src).unwrap();
    let (line, col) = byte_offset_to_line_character_utf16(src, src.rfind("limit").unwrap());
    let r = ide_query_at_position(src, &main_ds, None, line, col);
    assert_eq!(
      r.hover.as_deref(),
      Some("**main**\n\n```duckstruct\nlimit: number = 5\n```")
    );
    assert_eq!(r.definition.expect("goto limit").range.start.line, 0);
  }

  /// So is one in a parameter's default, and in an argument given by name.
  #[test]
  fn ide_hover_and_goto_in_a_parameters_default() {
    let src = "let limit = 5\nf g(of: string, n: number = limit) = n\nlet other = 1\nprint(g(\"a\", n=other))\n";
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    fs::write(&main_ds, src).unwrap();
    for (name, hover, line) in [("limit", "5", 0), ("other", "1", 2)] {
      let (at_line, at_col) = byte_offset_to_line_character_utf16(src, src.rfind(name).unwrap());
      let r = ide_query_at_position(src, &main_ds, None, at_line, at_col);
      assert_eq!(
        r.hover,
        Some(format!(
          "**main**\n\n```duckstruct\n{name}: number = {hover}\n```"
        ))
      );
      assert_eq!(r.definition.expect("goto").range.start.line, line);
    }
  }

  /// In one file, a method call goes to the impl's method there.
  #[test]
  fn ide_method_in_the_same_file_goes_to_its_impl() {
    let src = "trait Double { f double(self); }\nimpl Double for number { f double(self) = self * 2 }\nprint((4).double())\n";
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    fs::write(&main_ds, src).unwrap();
    let (line, col) = byte_offset_to_line_character_utf16(src, src.rfind("double").unwrap());
    let r = ide_query_at_position(src, &main_ds, None, line, col);
    let def = r.definition.expect("goto double");
    assert!(def.uri.ends_with("main.ds"), "{}", def.uri);
    assert_eq!((def.range.start.line, def.range.start.character), (1, 27));
  }

  /// A module's types are shown by their own names, with the module they're from.
  #[test]
  fn ide_hover_shows_a_modules_types_by_their_own_names() {
    let r = query_in_project(
      &[("lib/shapes.ds", SHAPES)],
      "use root::lib::shapes::{ Circle, grow }\nprint(grow(Circle { r: 1 }, 2))\n",
      "grow(",
    );
    let hover = r.hover.expect("hover");
    assert!(hover.starts_with("**lib::shapes**"), "{hover}");
    assert!(
      hover.contains("f grow(c: Circle, by: number): Circle"),
      "{hover}"
    );
  }

  /// The prelude's own code isn't the file's: its references don't answer for the file's
  /// positions (a long file reaches the offsets they were written at).
  #[test]
  fn ide_prelude_references_dont_shadow_the_files() {
    let src = format!("let total = 5\n{}", "print(total)\n".repeat(300));
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    fs::write(&main_ds, &src).unwrap();
    for (at, _) in src.match_indices("total").skip(1) {
      let (line, col) = byte_offset_to_line_character_utf16(&src, at);
      let r = ide_query_at_position(&src, &main_ds, None, line, col);
      assert_eq!(
        r.hover.as_deref(),
        Some("**main**\n\n```duckstruct\ntotal: number = 5\n```")
      );
    }
  }

  #[test]
  fn ide_hover_on_reference_shows_declaration_doc() {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    let src = "// About x\nlet x = 1\nx\n";
    fs::write(&main_ds, src).unwrap();
    // Line 2: reference to `x`
    let r = ide_query_at_position(src, &main_ds, None, 2, 0);
    assert!(r.error.is_none(), "{:?}", r.error);
    let h = r.hover.expect("hover on ref");
    assert!(
      h.contains("About x"),
      "expected declaration doc on reference hover, got: {h}"
    );
  }

  #[test]
  fn ide_hover_includes_preceding_line_doc() {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    let src = "// doc line\nlet x = 1\n";
    fs::write(&main_ds, src).unwrap();
    let pos = src.find("let x").expect("let x") + "let ".len();
    let (line, col) = byte_offset_to_line_character_utf16(src, pos);
    let r = ide_query_at_position(src, &main_ds, None, line, col);
    assert!(r.error.is_none(), "{:?}", r.error);
    let h = r.hover.expect("hover");
    assert!(h.contains("---\n\n"), "expected ruler + doc, got: {h}");
    assert!(h.contains("doc line"), "got: {h}");
  }

  #[test]
  fn ide_hover_on_let_p_binding_shows_structured_object() {
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    let src = "let Person = f(name) = {\n  name: name,\n};\n\nlet p = Person(\"duck\");\n";
    fs::write(&main_ds, src).unwrap();
    let p_name_offset = src.find("let p =").expect("let p") + 4;
    let (line, col) = byte_offset_to_line_character_utf16(src, p_name_offset);
    let r = ide_query_at_position(src, &main_ds, None, line, col);
    assert!(r.error.is_none(), "{:?}", r.error);
    let h = r.hover.expect("hover on p");
    assert!(
      h.contains("p: { name: string }"),
      "expected structured object hover, got: {h}"
    );
  }

  /// What hover shows of the `nth` whole word `name` in `source` (without its module and
  /// docs), and the line and column its definition is at.
  fn at(source: &str, name: &str, nth: usize) -> (Option<String>, Option<(u32, u32)>) {
    let dir = tempdir().unwrap();
    let path = dir.path().join("main.ds");
    fs::write(&path, source).unwrap();
    let is_word = |c: Option<char>| c.is_some_and(|c| c.is_alphanumeric() || c == '_');
    let found = source
      .match_indices(name)
      .map(|(at, _)| at)
      .filter(|at| {
        !is_word(source[..*at].chars().next_back())
          && !is_word(source[at + name.len()..].chars().next())
      })
      .nth(nth)
      .expect("the name");
    let (line, col) = byte_offset_to_line_character_utf16(source, found);
    let r = ide_query_at_position(source, &path, None, line, col);
    assert!(r.error.is_none(), "{:?}", r.error);
    let shown = r.hover.map(|h| {
      let code = h.split("```duckstruct\n").nth(1).expect("a fence");
      code.split("\n```").next().unwrap_or_default().to_string()
    });
    let start = r.definition.map(|d| d.range.start);
    (shown, start.map(|s| (s.line, s.character)))
  }

  fn shown(source: &str, name: &str, nth: usize) -> String {
    at(source, name, nth).0.expect("a hover")
  }

  /// A call's argument isn't what its parameter is: it's one call's, and only there.
  #[test]
  fn ide_a_parameter_isnt_shown_as_a_calls_argument() {
    let source = "let MOST = 100\n\
      f can_buy(quantity: number) = quantity >= 1 && quantity <= MOST\n\
      test \"t\" {\n  assert(can_buy(1) && !can_buy(101))\n}\n";
    for nth in 0..3 {
      assert_eq!(
        at(source, "quantity", nth),
        (Some("quantity: number".to_string()), Some((1, 10)))
      );
    }
    assert_eq!(shown(source, "MOST", 1), "MOST: number = 100");
    let function = "f can_buy(quantity: number): boolean";
    assert_eq!(shown(source, "can_buy", 0), function);
    assert_eq!(shown(source, "can_buy", 2), function);
  }

  /// A function is shown whole where it calls itself, and where it's used before it.
  #[test]
  fn ide_a_function_is_the_same_wherever_its_named() {
    let source = "f first() = fact(3)\n\
      f fact(n: number): number = if n < 2 { 1 } else { n * fact(n - 1) }\n";
    for nth in 0..3 {
      assert_eq!(
        at(source, "fact", nth),
        (Some("f fact(n: number): number".to_string()), Some((1, 2)))
      );
    }
  }

  /// The comment above a function is about it, not about the names in it.
  #[test]
  fn ide_docs_are_the_names_own() {
    let dir = tempdir().unwrap();
    let path = dir.path().join("main.ds");
    let source = "let a = 1   // Of a.\nf g(x: number) = x\n// Of h.\nf h(y: number) = y + g(y)\n";
    fs::write(&path, source).unwrap();
    let hover = |line, character| {
      let r = ide_query_at_position(source, &path, None, line, character);
      r.hover.expect("a hover")
    };
    assert!(hover(3, 2).contains("Of h."));
    assert!(!hover(3, 4).contains("Of h."));
    assert!(!hover(3, 17).contains("Of h."));
    assert!(!hover(1, 2).contains("Of a."));
  }

  /// Names are found in every construct that binds them, and by every one that uses them.
  #[test]
  fn ide_definitions_of_names_bound_by_patterns_and_loops() {
    for (source, name, nth, definition) in [
      (
        "f g(v: number | string) = match v { number n => n, string s => s }",
        "n",
        1,
        (0, 43),
      ),
      (
        "f g(v: number | string) = match v { number n => n, string s => s }",
        "v",
        1,
        (0, 4),
      ),
      (
        "let { x, at: [first, ...rest] } = { x: 1, at: [2, 3] }\nprint(rest)",
        "rest",
        1,
        (0, 24),
      ),
      (
        "for { w, h } in [{ w: 1, h: 2 }] where w > 0 { h }",
        "h",
        2,
        (0, 9),
      ),
      ("let w = 1\nfor w in [w] { w }", "w", 2, (0, 4)),
      ("let w = 1\nfor w in [w] { w }", "w", 3, (1, 4)),
      ("for x in [1] |0| |acc, i| acc + i", "acc", 1, (0, 18)),
      ("while n > 1 |100| |n| n / 2", "n", 0, (0, 19)),
      (
        "f g(r: Option<number>) = {\n  let Option::Some(value) = r else { 0 }\n  value\n}",
        "value",
        1,
        (1, 19),
      ),
      (
        "trait T { f t(self): number; }\nimpl T for number { f t(self) = self }",
        "self",
        2,
        (1, 24),
      ),
      ("f g(a: number, b = 1) = a + b\ng(1, b=2)", "b", 2, (0, 15)),
    ] {
      let (hover, found) = at(source, name, nth);
      assert_eq!(found, Some(definition), "{name} {nth} in {source}");
      assert!(hover.is_some(), "{name} {nth} in {source}");
    }
  }

  /// Types: in annotations, in literals and patterns, and where they're declared.
  #[test]
  fn ide_types_show_their_declaration() {
    let source = "struct Duck { name: string }\n// After it.\n\
      enum Pond { Dry, Wet { ducks: [Duck] } }\n\
      f g(p: Pond) = match p { Pond::Wet { ducks } => ducks, Pond::Dry => [] }\n";
    let duck = "struct Duck { name: string }";
    for nth in 0..2 {
      assert_eq!(
        at(source, "Duck", nth),
        (Some(duck.to_string()), Some((0, 7)))
      );
    }
    assert_eq!(at(source, "Pond", 1).1, Some((2, 5)));
    assert_eq!(
      at(source, "Wet", 1),
      (
        Some("Pond::Wet { ducks: [Duck] }".to_string()),
        Some((2, 17))
      )
    );
    assert_eq!(shown(source, "ducks", 1), "ducks: [Duck]");
    assert_eq!(
      shown("let a = Option::None", "Option", 0),
      "enum Option<T> { Some(T), None }"
    );
  }

  /// A field that's read goes to the struct's.
  #[test]
  fn ide_a_field_goes_to_its_declaration() {
    let source = "struct Duck { name: string, quacks: number }\nf g(d: Duck) = d.quacks\n";
    assert_eq!(
      at(source, "quacks", 1),
      (Some("quacks: number".to_string()), Some((0, 28)))
    );
    let r = query_in_project(
      &[("lib/shapes.ds", SHAPES)],
      "use root::lib::shapes::{ Circle }\nf g(c: Circle) = c.r\n",
      "r\n",
    );
    let def = r.definition.expect("goto r");
    assert!(def.uri.ends_with("lib/shapes.ds"), "{}", def.uri);
    assert_eq!((def.range.start.line, def.range.start.character), (0, 20));
  }

  /// The names in a `use`, and an enum it imports with its variants.
  #[test]
  fn ide_imports_go_to_the_module() {
    let module = "pub enum Shape { Dot, Square { side: number } }\npub f ring(r: number) = r\n";
    let files = [("lib/shapes.ds", module)];
    let main = "use root::lib::shapes::{ Shape, ring }\nprint(ring(1))\nlet d = Shape::Dot\n";
    for (needle, start) in [
      ("ring }", (1, 6)),
      ("ring(1", (1, 6)),
      ("Shape,", (0, 9)),
      ("Dot", (0, 17)),
      ("shapes::", (0, 0)),
    ] {
      let r = query_in_project(&files, main, needle);
      let def = r.definition.unwrap_or_else(|| panic!("goto {needle}"));
      assert!(def.uri.ends_with("lib/shapes.ds"), "{}", def.uri);
      assert_eq!(
        (def.range.start.line, def.range.start.character),
        start,
        "{needle}"
      );
    }
    let hover = query_in_project(&files, main, "ring }")
      .hover
      .expect("hover");
    assert!(hover.contains("f ring(r: number): number"), "{hover}");
  }

  /// The standard library has no file to go to, but says what its items are.
  #[test]
  fn ide_standard_library_items_are_shown() {
    let r = query_in_project(
      &[],
      "use json::{ stringify, Json }\nprint(stringify(Json::Null))\n",
      "stringify(",
    );
    let hover = r.hover.expect("hover");
    assert!(hover.starts_with("**json**"), "{hover}");
    assert!(
      hover.contains("f stringify(value: Json): string"),
      "{hover}"
    );
    assert!(r.definition.is_none());
  }

  /// `with let` closes what it opens with a call nobody wrote, which isn't what's hovered.
  /// What `browser` has is shown as it's declared, with the browser's name for it and its page.
  #[test]
  fn ide_shows_what_the_browser_has() {
    let source = "use browser::{ document, window, Response, Element }
let el = document.create_element(\"p\")
el.scroll_to(0, 5)
el.text_content = \"x\"
f go(e: Element) { e.class_list }
let made = Response::json(5)
let given = made.json()
let elements = window.custom_elements
elements.define(\"x-a\", {})
";
    let dir = tempdir().unwrap();
    let main_ds = dir.path().join("main.ds");
    fs::write(&main_ds, source).unwrap();
    let hover = |text: &str, name: &str| {
      let at = source.find(text).expect("is there") + text.find(name).expect("is in it");
      let (line, col) = byte_offset_to_line_character_utf16(source, at);
      let found = ide_query_at_position(source, &main_ds, None, line, col);
      found
        .hover
        .unwrap_or_else(|| panic!("nothing for {name}: {:?}", found.error))
    };
    let both = hover("el.scroll_to", "scroll_to");
    assert!(both.starts_with("**browser**"), "{both}");
    assert!(both.contains("f scroll_to(self, options?: ScrollToOptions)\nf scroll_to(self, x: "));
    assert!(both.contains("`Element.scrollTo` in JavaScript: [MDN](https://"));
    assert!(hover("el.text_content", "text_content").contains("`Node.textContent` in"));
    assert!(hover("e.class_list", "class_list").contains("let class_list: DOMTokenList"));
    assert!(hover("e: Element", "Element").contains("type Element: Node"));
    assert!(hover("document.create", "document").contains("let document: Document"));
    assert!(hover("elements.define", "define").contains("`CustomElementRegistry.define` in"));
    // A type's own, and its values'.
    assert!(hover("Response::json", "json").contains("f json(data: JsValue"));
    assert!(hover("made.json", "json").contains("f json(self): Task<"));
  }

  #[test]
  fn ide_with_lets_hidden_call_isnt_shown() {
    let source = "struct Door { name: string }\ntrait Closes { f close(self); }\n\
      impl Closes for Door { f close(self) = print(self.name) }\n\
      f open(name: string) = Door { name }\nwith let d = open(\"a\") { d.name }\n";
    assert_eq!(shown(source, "open", 1), "f open(name: string): Door");
    assert_eq!(shown(source, "d", 1), "d: Door");
  }

  /// Names all through the test programs can be asked about.
  #[test]
  fn ide_queries_never_panic() {
    let programs = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/programs");
    // (In order of their names: a directory lists them in its own, so which are asked about would differ.)
    let mut paths: Vec<_> = fs::read_dir(programs).unwrap().flatten().collect();
    paths.sort_by_key(|entry| entry.file_name());
    let paths: Vec<_> = paths.iter().step_by(19).map(|entry| entry.path()).collect();
    let mut questions = Vec::new();
    for path in paths {
      if path.extension().is_none_or(|e| e != "ds") {
        continue;
      }
      let source = Arc::new(fs::read_to_string(&path).unwrap());
      let parsed = parse(&source);
      let names = parsed.syntax().descendants_with_tokens();
      let names = names.filter_map(SyntaxElement::into_token);
      let names = names.filter(|t| t.kind() == SyntaxKind::Identifier);
      let names: Vec<_> = names.collect();
      for name in names.iter().step_by((names.len() / 30).max(13)) {
        let offset = u32::from(name.text_range().start()) as usize;
        let at = byte_offset_to_line_character_utf16(&source, offset);
        questions.push((path.clone(), source.clone(), at));
      }
    }
    // Each question checks the program, and what it uses, again: as many at a time as there
    // are cores.
    let next = AtomicUsize::new(0);
    let jobs = std::thread::available_parallelism().map_or(1, |n| n.get());
    std::thread::scope(|scope| {
      for _ in 0..jobs {
        scope.spawn(|| {
          while let Some((path, source, (line, col))) =
            questions.get(next.fetch_add(1, Ordering::Relaxed))
          {
            ide_query_at_position(source, path, None, *line, *col);
          }
        });
      }
    });
    let asked = questions.len();
    assert!(asked > 20, "{asked}");
  }
}
