//! Turns a syntax tree into a [`Doc`].
//!
//! Every token is printed with the comments that belong to it, so none are lost. The
//! parser gives some line breaks meaning, and this keeps to them: a call's `(`, an index's
//! `[`, a struct literal's `{` and a `break`'s value stay on the line of what's before
//! them, and a loop's or branch's body that was kept apart from its head by a line break
//! still is ([`Printer::body`]).
//!
//! Where the code was written over several lines, a `{ ... }`, a chain of calls and an
//! `if` with each branch on its own line stay so, even if they'd fit on one.

use syntax::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxToken};

use crate::comments::{clean, code_tokens, is_trivia, Comments};
use crate::doc::{
  blank_line, break_last_group, concat, first_fit, flow, group, group_broken_if, hardline,
  if_broken, indent, line, nil, softline, text, Doc,
};
use crate::Options;

pub fn file(root: &SyntaxNode, options: &Options) -> Doc {
  let printer = Printer {
    comments: Comments::new(root),
    options,
  };
  let mut docs = vec![printer.statements(&statements_of(root), false)];
  for (blank_before, comment) in printer.comments.at_end() {
    docs.push(if blank_before {
      blank_line()
    } else {
      hardline()
    });
    docs.push(text(comment));
  }
  concat(docs)
}

struct Printer<'o> {
  comments: Comments,
  options: &'o Options,
}

/// What's directly inside `node`, without spaces and comments.
fn parts(node: &SyntaxNode) -> Vec<SyntaxElement> {
  node
    .children_with_tokens()
    .filter(|e| !is_trivia(e.kind()))
    .collect()
}

fn first_token(node: &SyntaxNode) -> Option<SyntaxToken> {
  code_tokens(node).next()
}

fn first_token_of(element: &SyntaxElement) -> Option<SyntaxToken> {
  match element {
    SyntaxElement::Node(node) => first_token(node),
    SyntaxElement::Token(token) => Some(token.clone()),
  }
}

/// The only node inside `node`, such as the expression in an `ElseCondition`.
fn inner(node: &SyntaxNode) -> Option<SyntaxNode> {
  node.children().next()
}

/// Whether `node` has a token of the kind `kind` itself.
fn has(node: &SyntaxNode, kind: SyntaxKind) -> bool {
  let mut tokens = node.children_with_tokens();
  tokens.any(|t| t.as_token().is_some_and(|t| t.kind() == kind))
}

fn is_function(kind: SyntaxKind) -> bool {
  matches!(
    kind,
    SyntaxKind::NamedFunction
      | SyntaxKind::NamedFunctionExpression
      | SyntaxKind::AnonymousFunction
      | SyntaxKind::AnonymousFunctionExpression
  )
}

/// Whether a value of this kind opens a bracket early on its first line and ends with the
/// closer, so it reads well starting in the middle of a line even when it spans several.
fn opens_early(kind: SyntaxKind) -> bool {
  is_function(kind)
    || matches!(
      kind,
      SyntaxKind::BlockExpression
        | SyntaxKind::MatchExpression
        | SyntaxKind::ForExpression
        | SyntaxKind::WhileExpression
        | SyntaxKind::WithExpression
        | SyntaxKind::ConditionalExpression
        | SyntaxKind::ObjectExpression
        | SyntaxKind::ArrayExpression
        | SyntaxKind::TupleExpression
        | SyntaxKind::MapExpression
        | SyntaxKind::StructLiteralExpression
    )
}

/// The same, for a value inside other brackets or after an operator.
fn can_hug(kind: SyntaxKind) -> bool {
  opens_early(kind)
    || matches!(
      kind,
      SyntaxKind::FunctionCallExpression
        | SyntaxKind::TryExpression
        | SyntaxKind::AwaitExpression
        | SyntaxKind::ParenExpression
    )
}

/// Operators that chain with each other: `a + b - c` is laid out as three parts in a row.
fn chains_with(a: SyntaxKind, b: SyntaxKind) -> bool {
  let class = |kind| match kind {
    SyntaxKind::Plus | SyntaxKind::Minus => 1,
    SyntaxKind::Asterisk | SyntaxKind::ForwardSlash | SyntaxKind::Percent => 2,
    SyntaxKind::And => 3,
    SyntaxKind::Or => 4,
    SyntaxKind::Ampersand => 5,
    SyntaxKind::Pipe => 6,
    SyntaxKind::Caret => 7,
    SyntaxKind::ShiftLeft | SyntaxKind::ShiftRight => 8,
    _ => 0,
  };
  class(a) != 0 && class(a) == class(b)
}

/// A statement, and the `;`s after it (one, unless it's a `use`, which can take two).
struct Statement {
  node: SyntaxNode,
  semicolons: Vec<SyntaxToken>,
}

impl Statement {
  fn first_token(&self) -> Option<SyntaxToken> {
    first_token(&self.node)
  }

  /// Whether a `-` on the line after it would carry it on, as a subtraction.
  fn minus_would_continue_it(&self) -> bool {
    !matches!(
      self.node.kind(),
      SyntaxKind::UseStatement
        | SyntaxKind::StructStatement
        | SyntaxKind::EnumStatement
        | SyntaxKind::TraitStatement
        | SyntaxKind::ExternBlock
        | SyntaxKind::ImplStatement
        | SyntaxKind::GuardStatement
        | SyntaxKind::LetElseStatement
        | SyntaxKind::NamedFunction
    ) && !(self.node.kind() == SyntaxKind::NamedFunctionExpression && has_block_body(&self.node))
  }

  /// Whether it ends with a `;` in the style that writes them. The value a block ends with
  /// (`is_block_value`) doesn't.
  fn takes_semicolon(&self, is_block_value: bool) -> bool {
    match self.node.kind() {
      SyntaxKind::UseStatement | SyntaxKind::LetStatement | SyntaxKind::LetElseStatement => true,
      SyntaxKind::StructStatement
      | SyntaxKind::EnumStatement
      | SyntaxKind::TraitStatement
      | SyntaxKind::ExternBlock
      | SyntaxKind::ImplStatement
      | SyntaxKind::GuardStatement
      | SyntaxKind::NamedFunction
      | SyntaxKind::NamedFunctionExpression => false,
      _ => {
        !is_block_value
          && code_tokens(&self.node)
            .last()
            .is_some_and(|t| t.kind() != SyntaxKind::RightBrace)
      }
    }
  }
}

fn has_block_body(function: &SyntaxNode) -> bool {
  function
    .children()
    .any(|c| c.kind() == SyntaxKind::BlockExpression)
}

/// The statements directly inside `parent`.
fn statements_of(parent: &SyntaxNode) -> Vec<Statement> {
  let mut statements: Vec<Statement> = Vec::new();
  for part in parts(parent) {
    match part {
      SyntaxElement::Node(node) => {
        // A `use` has its `;` inside it.
        let own = (node.kind() == SyntaxKind::UseStatement)
          .then(|| code_tokens(&node).last())
          .flatten()
          .filter(|t| t.kind() == SyntaxKind::Semicolon);
        statements.push(Statement {
          node,
          semicolons: own.into_iter().collect(),
        });
      }
      SyntaxElement::Token(token) if token.kind() == SyntaxKind::Semicolon => {
        if let Some(statement) = statements.last_mut() {
          statement.semicolons.push(token);
        }
      }
      SyntaxElement::Token(_) => {}
    }
  }
  statements
}

/// One of the things in a comma-separated list.
struct Item {
  doc: Doc,
  first: Option<SyntaxToken>,
  /// The commas after it. A pattern or array can have more than one, or none.
  commas: Vec<SyntaxToken>,
}

/// How a bracketed list is laid out.
#[derive(Default)]
struct ListStyle {
  /// A space inside each bracket when it's on one line: `{ a }`, not `(a)`.
  spaced: bool,
  /// Over several lines, the last item has a comma too.
  trailing_comma: bool,
  /// It stays over several lines if its first item was on a line of its own.
  stays_open: bool,
  /// On one line, the last item has a comma (`{ n, }` is an object, `{ n }` a block).
  always_comma: bool,
}

const BRACES: ListStyle = ListStyle {
  spaced: true,
  trailing_comma: true,
  stays_open: true,
  always_comma: false,
};

const BRACKETS: ListStyle = ListStyle {
  spaced: false,
  trailing_comma: true,
  stays_open: false,
  always_comma: false,
};

/// Where an `if` is.
#[derive(Clone, Copy, PartialEq)]
enum Place {
  Statement,
  /// After `=` or `=>`, or a loop's head.
  AfterEquals,
  /// Inside another expression.
  Inside,
}

/// One `if`, `else if` or `else` of a conditional.
struct Branch {
  /// Its `else`.
  else_token: Option<SyntaxToken>,
  /// The comments before its `else`.
  before: Doc,
  /// `if condition`, `else if condition` or `else`.
  head: Doc,
  /// What follows the head, with the space between them. A block isn't in a group, so the
  /// branches' blocks can all break together.
  body: Doc,
  /// Its block was written over several lines.
  open: bool,
}

impl Printer<'_> {
  fn token(&self, token: &SyntaxToken) -> Doc {
    self.comments.around_token(token, token.text())
  }

  fn part(&self, part: &SyntaxElement) -> Doc {
    match part {
      SyntaxElement::Node(node) => self.node(node),
      SyntaxElement::Token(token) => self.token(token),
    }
  }

  /// The parts of `node` one after another, with `separator` between them.
  fn joined(&self, node: &SyntaxNode, separator: &'static str) -> Doc {
    let mut docs = Vec::new();
    for part in parts(node) {
      if !docs.is_empty() {
        docs.push(text(separator));
      }
      docs.push(self.part(&part));
    }
    concat(docs)
  }

  fn node(&self, node: &SyntaxNode) -> Doc {
    use SyntaxKind::*;
    match node.kind() {
      // Statements
      UseStatement => self.use_statement(node),
      UseItem => self.joined(node, " "),
      LetStatement | LetElseStatement => self.let_statement(node),
      GuardStatement | TestStatement | BenchStatement => self.joined(node, " "),
      StructStatement | EnumStatement | EnumVariant => self.declaration(node),
      // An `extern` block's functions are laid out as a trait's methods are.
      TraitStatement | ExternBlock => self.trait_statement(node),
      // `type Name: Parent { ... }`, and `type Name = match { ... }`, in an `extern "js"` block.
      ExternType if has(node, Match) => self.after_head(node, BRACES),
      ExternType if has(node, LeftBrace) => self.trait_statement(node),
      // `let name: Type = "itsName"`
      ExternProperty => self.let_statement(node),
      // `target = value`
      SetStatement => self.let_statement(node),
      // `: ...Type`
      TypeAnnotation if node.children().any(|n| n.kind() == ExternVariadic) => {
        let parts = parts(node);
        concat([
          self.part(&parts[0]),
          text(" "),
          concat(parts[1..].iter().map(|p| self.part(p))),
        ])
      }
      // `from "lib"`, `type Name`, `unsafe { ... }`, `export type cname = Type`, `"a" => Type`
      ExternCase | ExternSymbol => self.joined(node, " "),
      ExternFrom | ExternType | UnsafeExpression | ExportType => self.joined(node, " "),
      Export => self.joined(node, ""),
      ImplStatement => self.impl_statement(node),
      NamedFunction
      | NamedFunctionExpression
      | AnonymousFunction
      | AnonymousFunctionExpression
      | TraitMethodSignature
      | ExternFunction
      | FunctionType => self.function(node),

      // Lists
      ArgumentList
        if node
          .parent()
          .is_some_and(|p| p.kind() == FunctionCallExpression) =>
      {
        self.arguments(node)
      }
      // `[:]`
      MapExpression if node.children().next().is_none() => self.joined(node, ""),
      ArgumentList | ArrayExpression | MapExpression | ArrayPattern => {
        self.list(&parts(node), BRACKETS)
      }
      // `(a,)` keeps its comma, which makes it a tuple.
      TupleExpression | TuplePattern | TupleType => self.list(
        &parts(node),
        ListStyle {
          always_comma: is_lone_item(node) && !is_tuple_structs(node),
          ..BRACKETS
        },
      ),
      TypeParams | TypeArgs => self.list(
        &parts(node),
        ListStyle {
          trailing_comma: false,
          ..BRACKETS
        },
      ),
      StructPattern | ShapeType => self.list(
        &parts(node),
        ListStyle {
          stays_open: false,
          ..BRACES
        },
      ),
      ObjectExpression => self.list(
        &parts(node),
        ListStyle {
          always_comma: is_lone_shorthand(node),
          ..BRACES
        },
      ),
      StructLiteralExpression => self.after_head(node, BRACES),

      // Expressions
      BlockExpression => {
        let (doc, open) = self.block(node);
        group_broken_if(open, doc)
      }
      MatchExpression => self.after_head(node, BRACES),
      MatchCase => self.match_case(node),
      ConditionalExpression => self.conditional(node, Place::Inside),
      ForExpression | WhileExpression | WithExpression => self.loop_(node),
      InfixExpression => self.infix(node),
      FunctionCallExpression | ObjectFieldAccessExpression | IndexExpression | TryExpression => {
        self.chain(node)
      }
      AwaitExpression if matches!(parts(node).first(), Some(SyntaxElement::Node(_))) => {
        self.chain(node)
      }
      // A C struct's array, with its length: `[u8; 16]`.
      ArrayType
        if parts(node)
          .iter()
          .any(|p| p.kind() == SyntaxKind::Semicolon) =>
      {
        concat(parts(node).iter().map(|p| match p.kind() {
          SyntaxKind::Semicolon => text("; "),
          _ => self.part(p),
        }))
      }
      ParenExpression | ParenType | ArrayType => self.bracketed(&parts(node)),
      UnionType | MatchLiteral | LiteralPattern => self.union(node),
      InterpolatedString => self.as_written(node),

      // `a is T`, `await a`, `where a`, `Type name`, `: Type`
      IsExpression | CastExpression | AwaitExpression | SyncExpression | BreakExpression
      | ForInExpression | ForWhereCondition | MatchGuard | TypeAnnotation => self.joined(node, " "),
      // `Type name`, `Type { x }`, and `Type(x)`
      MatchPattern | TypedPattern => concat(self.head(&parts(node))),
      // `key: value`, `name: Type`, `T: Trait`
      ObjectField | MapEntry | ShapeTypeField | TypeParam => self.field(node),
      // `name: Type = default`, laid out as a `let`'s value is
      StructField => self.let_statement(node),
      // ` = default`, after a parameter
      ParameterDefault => concat([text(" "), self.let_statement(node)]),
      // `|acc, i|`
      ForFoldParams => self.fold_parameters(node),

      // Names, literals, `-a`, `a..b`, `...rest`, `|init|`, and nodes around one other
      _ => self.joined(node, ""),
    }
  }

  // Statements

  /// Statements in a row: one to a line, or with `;` between them on one line if the block
  /// around them is.
  fn statements(&self, statements: &[Statement], in_block: bool) -> Doc {
    let mut docs = Vec::new();
    for (i, statement) in statements.iter().enumerate() {
      if i > 0 {
        docs.push(self.line_before(statement.first_token().as_ref()));
      }
      docs.push(match statement.node.kind() {
        SyntaxKind::ConditionalExpression => self.conditional(&statement.node, Place::Statement),
        _ => self.node(&statement.node),
      });
      docs.push(self.semicolon(statement, statements.get(i + 1), in_block));
    }
    concat(docs)
  }

  /// The line break before `token`, keeping an empty line there.
  fn line_before(&self, token: Option<&SyntaxToken>) -> Doc {
    Doc::Line {
      flat: " ",
      blank: token.is_some_and(|t| self.comments.blank_before(t)),
    }
  }

  /// The `;` after `statement`, if it has one, and the comments of any there were.
  fn semicolon(&self, statement: &Statement, next: Option<&Statement>, in_block: bool) -> Doc {
    let before_minus = next
      .and_then(Statement::first_token)
      .is_some_and(|t| t.kind() == SyntaxKind::Minus);
    let is_block_value = in_block && next.is_none();
    let written = (before_minus && statement.minus_would_continue_it())
      || (self.options.semicolons && statement.takes_semicolon(is_block_value));
    let printed = if written {
      text(";")
    } else if next.is_some() {
      if_broken("", ";")
    } else {
      nil()
    };
    let tokens = &statement.semicolons;
    concat(
      tokens
        .iter()
        .map(|t| self.comments.leading(t))
        .chain([printed])
        .chain(tokens.iter().map(|t| self.comments.trailing(t))),
    )
  }

  fn use_statement(&self, node: &SyntaxNode) -> Doc {
    let mut docs = Vec::new();
    let mut list = Vec::new();
    let mut has_list = false;
    for part in parts(node) {
      match part.kind() {
        SyntaxKind::Use => docs.extend([self.part(&part), text(" ")]),
        SyntaxKind::UsePath | SyntaxKind::DoubleColon => docs.push(self.part(&part)),
        SyntaxKind::Semicolon => {}
        SyntaxKind::UseList => {
          has_list = true;
          list.extend(part.as_node().map(parts).unwrap_or_default());
        }
        _ => list.push(part),
      }
    }
    // `use helper`: the module itself, with no list.
    if !has_list {
      return concat(docs);
    }
    docs.push(self.list(
      &list,
      ListStyle {
        stays_open: false,
        ..BRACES
      },
    ));
    concat(docs)
  }

  /// `let pattern: Type = value`, and perhaps `else { ... }`; or a struct's field,
  /// `name: Type = value`.
  fn let_statement(&self, node: &SyntaxNode) -> Doc {
    let mut docs: Vec<Doc> = Vec::new();
    let mut after_equals = false;
    let mut after_colons = false;
    for part in parts(node) {
      match part {
        SyntaxElement::Node(value) if after_equals => {
          docs.push(self.hang(&value));
          after_equals = false;
        }
        part => {
          // (`let ::max: i32` and `name?: string` in an `extern` block.)
          let adjoins = matches!(
            part.kind(),
            SyntaxKind::TypeAnnotation | SyntaxKind::ExternOptional
          );
          if !docs.is_empty() && !adjoins && !after_colons {
            docs.push(text(" "));
          }
          after_colons = part.kind() == SyntaxKind::DoubleColon;
          after_equals = part.kind() == SyntaxKind::Equals;
          docs.push(self.part(&part));
        }
      }
    }
    concat(docs)
  }

  /// `struct Name<T> { ... }`, `enum Name { ... }`, or an enum's `Variant { ... }`.
  fn declaration(&self, node: &SyntaxNode) -> Doc {
    // `struct Meters(f64)`: its types in brackets, right after its name.
    let parts = parts(node);
    let bracket = parts
      .iter()
      .position(|p| p.kind() == SyntaxKind::LeftParenthesis);
    if let Some(bracket) = bracket {
      let mut docs = self.head(&parts[..bracket]);
      docs.push(self.list(&parts[bracket..], BRACKETS));
      return concat(docs);
    }
    self.after_head(node, BRACES)
  }

  /// A head, then a list in `{ ... }`: `struct P { ... }`, `P { ... }`, `match x { ... }`.
  fn after_head(&self, node: &SyntaxNode, style: ListStyle) -> Doc {
    let parts = parts(node);
    let brace = parts
      .iter()
      .position(|p| p.kind() == SyntaxKind::LeftBrace)
      .unwrap_or(parts.len());
    let mut docs = self.head(&parts[..brace]);
    if brace < parts.len() {
      docs.push(text(" "));
      docs.push(self.list(&parts[brace..], style));
    }
    concat(docs)
  }

  /// Words with spaces between them, but none before type parameters.
  fn head(&self, parts: &[SyntaxElement]) -> Vec<Doc> {
    let mut docs = Vec::new();
    for part in parts {
      let adjoins = matches!(
        part.kind(),
        SyntaxKind::TypeParams | SyntaxKind::TypeAnnotation | SyntaxKind::TuplePattern
      );
      if !docs.is_empty() && !adjoins {
        docs.push(text(" "));
      }
      docs.push(self.part(part));
    }
    docs
  }

  fn trait_statement(&self, node: &SyntaxNode) -> Doc {
    let parts = parts(node);
    let Some(brace) = parts.iter().position(|p| p.kind() == SyntaxKind::LeftBrace) else {
      return self.joined(node, " ");
    };
    let (Some(open), Some(close)) = (parts[brace].as_token(), parts[parts.len() - 1].as_token())
    else {
      return self.joined(node, " ");
    };
    let methods = &parts[brace + 1..parts.len() - 1];
    let mut body = Vec::new();
    for (i, part) in methods.iter().enumerate() {
      match part {
        SyntaxElement::Token(semicolon) => {
          body.push(self.comments.around_token(semicolon, ""));
        }
        SyntaxElement::Node(method) => {
          if !body.is_empty() {
            body.push(self.line_before(first_token(method).as_ref()));
          }
          body.push(self.node(method));
          let is_last = !methods[i + 1..].iter().any(|m| m.as_node().is_some());
          body.push(if self.options.semicolons {
            text(";")
          } else if is_last {
            nil()
          } else {
            if_broken("", ";")
          });
        }
      }
    }
    let mut docs = self.head(&parts[..brace]);
    docs.push(text(" "));
    docs.push(group_broken_if(
      self.is_open(&methods.iter().collect::<Vec<_>>()),
      self.enclosed(open, concat(body), close, true),
    ));
    concat(docs)
  }

  /// Nothing can separate methods on one line, so only a single one can be.
  fn impl_statement(&self, node: &SyntaxNode) -> Doc {
    let parts = parts(node);
    let Some(brace) = parts.iter().position(|p| p.kind() == SyntaxKind::LeftBrace) else {
      return self.joined(node, " ");
    };
    let (Some(open), Some(close)) = (parts[brace].as_token(), parts[parts.len() - 1].as_token())
    else {
      return self.joined(node, " ");
    };
    let methods = &parts[brace + 1..parts.len() - 1];
    let mut body = Vec::new();
    for method in methods {
      if !body.is_empty() {
        body.push(self.line_before(first_token_of(method).as_ref()));
      }
      body.push(self.part(method));
    }
    let several = methods.len() > 1;
    let mut docs = self.head(&parts[..brace]);
    docs.push(text(" "));
    docs.push(group_broken_if(
      several || self.is_open(&methods.iter().collect::<Vec<_>>()),
      self.enclosed(open, concat(body), close, true),
    ));
    concat(docs)
  }

  /// A function, or the type of one: `pub f name<T>(a: A): R`, then `= value` or a block.
  fn function(&self, node: &SyntaxNode) -> Doc {
    let parts = parts(node);
    // In a function's type, the parameters aren't in a node of their own.
    if node.kind() == SyntaxKind::FunctionType {
      let close = parts
        .iter()
        .position(|p| p.kind() == SyntaxKind::RightParenthesis)
        .map_or(parts.len(), |i| i + 1);
      // A C function pointer's, `extern f(...)`, has its `extern` first.
      let start = match &parts[0] {
        SyntaxElement::Token(t) if t.kind() == SyntaxKind::Identifier => 1,
        _ => 0,
      };
      let mut docs: Vec<Doc> = parts[..start]
        .iter()
        .flat_map(|p| [self.part(p), text(" ")])
        .collect();
      docs.extend([
        self.part(&parts[start]),
        self.list(&parts[start + 1..close], BRACKETS),
      ]);
      docs.extend(parts[close..].iter().map(|p| self.part(p)));
      return concat(docs);
    }

    let block_body = has_block_body(node);
    let mut docs: Vec<Doc> = Vec::new();
    let mut after_equals = false;
    for part in &parts {
      match part {
        SyntaxElement::Token(equals) if equals.kind() == SyntaxKind::Equals => {
          after_equals = true;
          docs.push(text(" "));
          // `f g() = { a }` is written `f g() { a }`.
          docs.push(if block_body {
            self.comments.around_token(equals, "")
          } else {
            self.token(equals)
          });
        }
        SyntaxElement::Node(body) if body.kind() == SyntaxKind::BlockExpression => {
          // (A test's block is a function with nothing before it.)
          if !after_equals && !docs.is_empty() {
            docs.push(text(" "));
          }
          docs.push(self.node(body));
        }
        SyntaxElement::Node(body) if after_equals => docs.push(self.hang(body)),
        SyntaxElement::Token(name) if name.kind() == SyntaxKind::Identifier => {
          docs.extend([text(" "), self.token(name)]);
        }
        SyntaxElement::Token(word) if word.kind() == SyntaxKind::Pub => {
          docs.extend([self.token(word), text(" ")]);
        }
        // `export f name(...)`
        SyntaxElement::Node(word) if word.kind() == SyntaxKind::Export => {
          docs.extend([self.joined(word, ""), text(" ")]);
        }
        // ` = "symbol"`
        SyntaxElement::Node(symbol) if symbol.kind() == SyntaxKind::ExternSymbol => {
          docs.extend([text(" "), self.joined(symbol, " ")]);
        }
        // The parameters go on lines of their own before the result's type does.
        SyntaxElement::Node(result) if result.kind() == SyntaxKind::TypeAnnotation => {
          let result = self.node(result);
          let parameters = docs.pop().unwrap_or_else(nil);
          let spread = break_last_group(&parameters);
          docs.push(first_fit(
            [parameters]
              .into_iter()
              .chain(spread)
              .map(|p| concat([p, result.clone()])),
          ));
        }
        part => docs.push(self.part(part)),
      }
    }
    concat(docs)
  }

  // Lists and blocks

  /// Whether the first of the things in brackets was on a line of its own, or any after it.
  fn is_open(&self, contents: &[&SyntaxElement]) -> bool {
    contents
      .iter()
      .filter_map(|c| first_token_of(c))
      .any(|t| self.comments.newline_before(&t))
  }

  /// `contents` between brackets, not in a group: a line break inside each, if the group
  /// around it is broken.
  fn enclosed(&self, open: &SyntaxToken, contents: Doc, close: &SyntaxToken, spaced: bool) -> Doc {
    let is_empty = matches!(&contents, Doc::Concat(docs) if docs.is_empty());
    if is_empty && !self.comments.trails(open) && !self.comments.leads(close) {
      return concat([self.token(open), self.token(close)]);
    }
    let edge = if spaced && !is_empty { line } else { softline };
    let first_edge = if is_empty { nil() } else { edge() };
    concat([
      self.token(open),
      indent(concat([
        first_edge,
        contents,
        self.comments.before_closer(close),
      ])),
      edge(),
      text(close.text()),
      self.comments.trailing(close),
    ])
  }

  fn block(&self, node: &SyntaxNode) -> (Doc, bool) {
    let parts = parts(node);
    let (Some(SyntaxElement::Token(open)), Some(SyntaxElement::Token(close))) =
      (parts.first(), parts.last())
    else {
      return (self.as_written(node), false);
    };
    let statements = statements_of(node);
    let is_open = statements
      .iter()
      .filter_map(Statement::first_token)
      .any(|t| self.comments.newline_before(&t));
    let contents = self.statements(&statements, true);
    (self.enclosed(open, contents, close, true), is_open)
  }

  /// Splits what's between two brackets into items. A `,` ends one, and so does the start
  /// of the next, since some lists can go without commas. What follows a `:` is still the
  /// same item.
  fn items(&self, contents: &[SyntaxElement]) -> Vec<Item> {
    let mut items: Vec<(Vec<Doc>, Item)> = Vec::new();
    let mut continues = false;
    for part in contents {
      if let (SyntaxKind::Comma, Some(token), Some((_, item))) =
        (part.kind(), part.as_token(), items.last_mut())
      {
        item.commas.push(token.clone());
        continue;
      }
      let is_colon = part.kind() == SyntaxKind::Colon;
      match items.last_mut() {
        Some((docs, _))
          if continues
            || is_colon
            || matches!(
              part.kind(),
              SyntaxKind::TypeAnnotation
                | SyntaxKind::ParameterDefault
                | SyntaxKind::ExternOptional
            ) =>
        {
          docs.push(self.part(part));
        }
        _ => items.push((
          vec![self.part(part)],
          Item {
            doc: nil(),
            first: first_token_of(part),
            commas: Vec::new(),
          },
        )),
      }
      if let (true, Some((docs, _))) = (is_colon, items.last_mut()) {
        docs.push(text(" "));
      }
      continues = is_colon;
    }
    items
      .into_iter()
      .map(|(docs, item)| Item {
        doc: concat(docs),
        ..item
      })
      .collect()
  }

  /// The comma after `item`, as `printed`, with the comments of any there were.
  fn comma(&self, item: &Item, printed: Doc) -> Doc {
    concat(
      item
        .commas
        .iter()
        .map(|t| self.comments.leading(t))
        .chain([printed])
        .chain(item.commas.iter().map(|t| self.comments.trailing(t))),
    )
  }

  /// A bracketed list, `parts` being everything from the opening bracket to the closing.
  fn list(&self, parts: &[SyntaxElement], style: ListStyle) -> Doc {
    let (Some(SyntaxElement::Token(open)), Some(SyntaxElement::Token(close))) =
      (parts.first(), parts.last())
    else {
      return concat(parts.iter().map(|p| self.part(p)));
    };
    let items = self.items(&parts[1..parts.len() - 1]);
    self.list_of(open, &items, close, &style)
  }

  fn list_of(
    &self,
    open: &SyntaxToken,
    items: &[Item],
    close: &SyntaxToken,
    style: &ListStyle,
  ) -> Doc {
    let is_open = style.stays_open
      && items
        .first()
        .and_then(|i| i.first.as_ref())
        .is_some_and(|t| self.comments.newline_before(t));
    let contents = self.listed(items, style);
    group_broken_if(is_open, self.enclosed(open, contents, close, style.spaced))
  }

  /// The items of a list with their commas, each on its own line if the group is broken.
  fn listed(&self, items: &[Item], style: &ListStyle) -> Doc {
    let mut docs = Vec::new();
    for (i, item) in items.iter().enumerate() {
      if i > 0 {
        docs.push(self.line_before(item.first.as_ref()));
      }
      docs.push(item.doc.clone());
      let is_last = i + 1 == items.len();
      docs.push(self.comma(
        item,
        if !is_last || style.always_comma {
          text(",")
        } else if style.trailing_comma {
          if_broken(",", "")
        } else {
          nil()
        },
      ));
    }
    concat(docs)
  }

  /// A call's arguments. The last one can span lines with the brackets close around it:
  /// `xs.map(f(x) {` ... `})`.
  fn arguments(&self, node: &SyntaxNode) -> Doc {
    let parts = parts(node);
    let (Some(SyntaxElement::Token(open)), Some(SyntaxElement::Token(close))) =
      (parts.first(), parts.last())
    else {
      return self.as_written(node);
    };
    // Each argument is printed once, for every way of laying them out: printing one twice
    // would double the work at each level of calls in calls.
    let items = self.items(&parts[1..parts.len() - 1]);
    let spread = self.list_of(open, &items, close, &BRACKETS);
    let Some((last, rest)) = items.split_last() else {
      return spread;
    };
    // What a named argument's value is decides, as for one without a name.
    let last_kind = node.children().last().map(|n| match n.kind() {
      SyntaxKind::NamedArgument => n.children().last().map_or(n.kind(), |v| v.kind()),
      kind => kind,
    });
    if !self.can_close_around(open, last, last_kind, close)
      || !rest
        .iter()
        .all(|i| flow(&i.doc).is_inline() && flow(&self.comma(i, nil())).is_inline())
    {
      return spread;
    }

    let close_around = |last: Doc| {
      let mut docs = vec![self.token(open)];
      for item in rest {
        docs.extend([item.doc.clone(), self.comma(item, text(",")), text(" ")]);
      }
      docs.extend([last, self.token(close)]);
      concat(docs)
    };
    let last_doc = concat([last.doc.clone(), self.comma(last, nil())]);
    if is_only_a_string(node) {
      return close_around(last_doc);
    }
    let mut options = vec![close_around(last_doc)];
    if last_kind.is_some_and(opens_early) && last.commas.is_empty() {
      options.extend(break_last_group(&last.doc).map(close_around));
    }
    options.push(spread);
    first_fit(options)
  }

  /// Whether `item` can have `open` and `close` right beside it.
  fn can_close_around(
    &self,
    open: &SyntaxToken,
    item: &Item,
    kind: Option<SyntaxKind>,
    close: &SyntaxToken,
  ) -> bool {
    let item_flow = flow(&concat([item.doc.clone(), self.comma(item, nil())]));
    !self.comments.trails(open)
      && !self.comments.leads(close)
      && !item_flow.leads
      && !item_flow.trails
      && (!item_flow.broken || kind.is_some_and(can_hug))
  }

  /// One thing in brackets: `(a)`, `[Type]`, or the `[i]` of an index.
  fn bracketed(&self, parts: &[SyntaxElement]) -> Doc {
    let [SyntaxElement::Token(open), contents, SyntaxElement::Token(close)] = parts else {
      return concat(parts.iter().map(|p| self.part(p)));
    };
    let item = Item {
      doc: self.part(contents),
      first: None,
      commas: Vec::new(),
    };
    let spread = group(self.enclosed(open, item.doc.clone(), close, false));
    if !self.can_close_around(open, &item, Some(contents.kind()), close) {
      return spread;
    }
    let close_around = concat([self.token(open), item.doc, self.token(close)]);
    let is_word = matches!(
      contents.kind(),
      SyntaxKind::Number | SyntaxKind::String | SyntaxKind::VariableReference
    );
    if is_word || opens_early(contents.kind()) {
      return close_around;
    }
    first_fit([close_around, spread])
  }

  /// `name: value`, or a name alone.
  fn field(&self, node: &SyntaxNode) -> Doc {
    let mut docs = Vec::new();
    for part in parts(node) {
      let is_colon = part.kind() == SyntaxKind::Colon;
      docs.push(self.part(&part));
      if is_colon {
        docs.push(text(" "));
      }
    }
    concat(docs)
  }

  fn fold_parameters(&self, node: &SyntaxNode) -> Doc {
    let mut docs = Vec::new();
    for part in parts(node) {
      let is_comma = part.kind() == SyntaxKind::Comma;
      docs.push(self.part(&part));
      if is_comma {
        docs.push(text(" "));
      }
    }
    concat(docs)
  }

  // Expressions

  /// `value` after `=` or `=>`, with the space or line break before it. One that opens a
  /// bracket early starts on the same line, unless it was written on the next and fits
  /// there.
  fn hang(&self, value: &SyntaxNode) -> Doc {
    let first = first_token(value);
    if first.as_ref().is_some_and(|t| self.comments.lines_lead(t)) {
      return self.on_next_line(value);
    }
    let kind = value.kind();
    let doc = match kind {
      SyntaxKind::ConditionalExpression => self.conditional(value, Place::AfterEquals),
      _ => self.node(value),
    };
    if matches!(doc, Doc::Ladder { .. }) {
      return doc;
    }
    let below = first.is_some_and(|t| self.comments.newline_before(&t));
    if opens_early(kind) && (!below || kind == SyntaxKind::BlockExpression) {
      return concat([text(" "), doc]);
    }
    Doc::Hang {
      doc: doc.into(),
      prefer_next_line: kind == SyntaxKind::InfixExpression,
    }
  }

  fn on_next_line(&self, value: &SyntaxNode) -> Doc {
    indent(concat([hardline(), self.node(value)]))
  }

  /// The body after the head of a loop or branch. On the head's line, a `(` would call the
  /// head's last value, a `[` index it, and an object make a struct literal of it: one
  /// written on the next line stays there.
  fn body(&self, value: &SyntaxNode) -> Doc {
    let reads_on = first_token(value).is_some_and(|t| {
      self.comments.newline_before(&t)
        && match t.kind() {
          SyntaxKind::LeftParenthesis | SyntaxKind::LeftBracket => true,
          SyntaxKind::LeftBrace => starts_with_object(value),
          _ => false,
        }
    });
    if reads_on {
      self.on_next_line(value)
    } else {
      self.hang(value)
    }
  }

  fn match_case(&self, node: &SyntaxNode) -> Doc {
    let mut docs: Vec<Doc> = Vec::new();
    let mut after_arrow = false;
    for part in parts(node) {
      match part {
        SyntaxElement::Node(value) if after_arrow => docs.push(self.hang(&value)),
        part => {
          if !docs.is_empty() {
            docs.push(text(" "));
          }
          after_arrow = part.kind() == SyntaxKind::FatArrow;
          docs.push(self.part(&part));
        }
      }
    }
    concat(docs)
  }

  fn loop_(&self, node: &SyntaxNode) -> Doc {
    let mut docs: Vec<Doc> = Vec::new();
    for part in parts(node) {
      match part {
        SyntaxElement::Node(body)
          if matches!(body.kind(), SyntaxKind::ForBody | SyntaxKind::WhileBody) =>
        {
          docs.extend(inner(&body).map(|b| self.body(&b)));
        }
        SyntaxElement::Node(body)
          if node.kind() == SyntaxKind::WithExpression
            && body.kind() == SyntaxKind::BlockExpression =>
        {
          docs.push(self.body(&body));
        }
        part => {
          if !docs.is_empty() {
            docs.push(text(" "));
          }
          docs.push(self.part(&part));
        }
      }
    }
    concat(docs)
  }

  /// On a line of its own, or after `=`, each branch can keep a line of its own.
  fn conditional(&self, node: &SyntaxNode, place: Place) -> Doc {
    let branches = self.branches(node);
    let own_lines = branches
      .get(1)
      .and_then(|b| b.else_token.as_ref())
      .is_some_and(|t| self.comments.newline_before(t));

    let open = branches.iter().any(|b| b.open);
    let mut docs = Vec::new();
    for (i, branch) in branches.iter().enumerate() {
      if i > 0 {
        let after_comment = flow(&branches[i - 1].body).trails || flow(&branch.before).leads;
        docs.push(if after_comment { hardline() } else { text(" ") });
        docs.push(branch.before.clone());
      }
      docs.extend([branch.head.clone(), branch.body.clone()]);
    }
    let together = group_broken_if(open, concat(docs));

    let lines: Vec<(Doc, Doc)> = branches
      .iter()
      .map(|b| {
        let line = concat([b.head.clone(), b.body.clone()]);
        (b.before.clone(), group_broken_if(b.open, line))
      })
      .collect();
    let one_line_each = lines[..lines.len() - 1]
      .iter()
      .all(|(_, line)| !flow(line).broken);
    if own_lines && one_line_each && place != Place::Inside {
      Doc::Ladder {
        lines: lines.into(),
        hang: place == Place::AfterEquals,
        otherwise: together.into(),
      }
    } else {
      together
    }
  }

  fn branches(&self, node: &SyntaxNode) -> Vec<Branch> {
    let mut branches = Vec::new();
    let mut else_token: Option<SyntaxToken> = None;
    let mut next = Some(node.clone());
    while let Some(conditional) = next.take() {
      let mut head = Vec::new();
      for part in parts(&conditional) {
        match part {
          SyntaxElement::Token(word) if word.kind() == SyntaxKind::Else => else_token = Some(word),
          SyntaxElement::Token(word) => {
            head.extend(self.else_word(&else_token));
            head.extend([self.token(&word), text(" ")]);
          }
          SyntaxElement::Node(part) => match (part.kind(), inner(&part)) {
            (SyntaxKind::IfCondition, Some(body)) => {
              let head = concat(std::mem::take(&mut head));
              branches.push(self.branch(else_token.take(), head, &body));
            }
            (SyntaxKind::ElseCondition, Some(body)) => {
              if body.kind() == SyntaxKind::ConditionalExpression {
                next = Some(body);
              } else {
                let head = text("else");
                let trailing = else_token.as_ref().map(|t| self.comments.trailing(t));
                let head = concat([head].into_iter().chain(trailing));
                branches.push(self.branch(else_token.take(), head, &body));
              }
            }
            _ => head.push(self.node(&part)),
          },
        }
      }
    }
    branches
  }

  /// The `else ` of an `else if`.
  fn else_word(&self, token: &Option<SyntaxToken>) -> Vec<Doc> {
    token.as_ref().map_or(Vec::new(), |t| {
      vec![text("else"), self.comments.trailing(t), text(" ")]
    })
  }

  fn branch(&self, else_token: Option<SyntaxToken>, head: Doc, body: &SyntaxNode) -> Branch {
    let before = else_token
      .as_ref()
      .map_or(nil(), |t| self.comments.leading(t));
    let (body, open) = if body.kind() == SyntaxKind::BlockExpression {
      let (block, open) = self.block(body);
      (concat([text(" "), block]), open)
    } else {
      (self.body(body), false)
    };
    Branch {
      else_token,
      before,
      head,
      body,
      open,
    }
  }

  /// `a + b - c`: on one line, or each operator at the start of its own.
  fn infix(&self, node: &SyntaxNode) -> Doc {
    // From the last operator back to the first.
    let mut operations: Vec<(SyntaxToken, SyntaxNode)> = Vec::new();
    let mut left = node.clone();
    loop {
      let parts = parts(&left);
      let [SyntaxElement::Node(a), SyntaxElement::Token(operator), SyntaxElement::Node(b)] =
        &parts[..]
      else {
        break;
      };
      if left.kind() != SyntaxKind::InfixExpression
        || operations
          .last()
          .is_some_and(|(o, _)| !chains_with(o.kind(), operator.kind()))
      {
        break;
      }
      operations.push((operator.clone(), b.clone()));
      left = a.clone();
    }
    operations.reverse();

    let first = self.node(&left);
    let rest: Vec<(Doc, SyntaxKind)> = operations
      .iter()
      .map(|(operator, operand)| {
        let doc = concat([self.token(operator), text(" "), self.node(operand)]);
        (doc, operand.kind())
      })
      .collect();
    let spread = concat([
      first.clone(),
      indent(concat(
        rest.iter().flat_map(|(doc, _)| [hardline(), doc.clone()]),
      )),
    ]);

    let first_flow = flow(&first);
    let one_line = !first_flow.broken
      && !first_flow.trails
      && rest.iter().enumerate().all(|(i, (doc, kind))| {
        let flow = flow(doc);
        let is_last = i + 1 == rest.len();
        !flow.leads && (!flow.trails || is_last) && (!flow.broken || (is_last && can_hug(*kind)))
      });
    if !one_line {
      return spread;
    }
    first_fit([
      concat(
        [first]
          .into_iter()
          .chain(rest.into_iter().flat_map(|(doc, _)| [text(" "), doc])),
      ),
      spread,
    ])
  }

  /// A value and what's done to it: `.field`, `.method(...)`, `(...)`, `[...]`, `?` and
  /// `.await`. With two method calls or more, each can go on its own line.
  fn chain(&self, node: &SyntaxNode) -> Doc {
    struct Link {
      doc: Doc,
      dot: Option<SyntaxToken>,
      is_call: bool,
    }

    // From the last link back to the first.
    let mut links: Vec<Link> = Vec::new();
    let mut base = node.clone();
    loop {
      let parts = parts(&base);
      let Some((SyntaxElement::Node(value), link)) = parts.split_first() else {
        break;
      };
      let doc = match base.kind() {
        SyntaxKind::IndexExpression => self.bracketed(link),
        SyntaxKind::FunctionCallExpression
        | SyntaxKind::ObjectFieldAccessExpression
        | SyntaxKind::TryExpression
        | SyntaxKind::AwaitExpression => concat(link.iter().map(|p| self.part(p))),
        _ => break,
      };
      links.push(Link {
        doc,
        dot: link
          .first()
          .and_then(|p| p.as_token())
          .filter(|t| t.kind() == SyntaxKind::Period)
          .cloned(),
        is_call: base.kind() == SyntaxKind::FunctionCallExpression,
      });
      base = value.clone();
    }
    links.reverse();

    // Where each method call starts.
    let calls: Vec<usize> = (1..links.len())
      .filter(|&i| links[i].is_call && links[i - 1].dot.is_some())
      .map(|i| i - 1)
      .collect();
    let first = self.node(&base);
    let one_line = concat(
      [first.clone()]
        .into_iter()
        .chain(links.iter().map(|l| l.doc.clone())),
    );
    if calls.len() < 2 {
      return one_line;
    }

    let until_first_call = links[..calls[0]].iter().map(|l| l.doc.clone());
    let spread = concat([
      concat([first].into_iter().chain(until_first_call)),
      indent(concat(calls.iter().enumerate().flat_map(|(n, &start)| {
        let end = calls.get(n + 1).copied().unwrap_or(links.len());
        [hardline()]
          .into_iter()
          .chain(links[start..end].iter().map(|l| l.doc.clone()))
          .collect::<Vec<_>>()
      }))),
    ]);
    let dots = || calls.iter().filter_map(|&i| links[i].dot.as_ref());
    let written_spread = dots().any(|dot| self.comments.newline_before(dot));
    // Only the last call can span lines without the others moving to their own.
    let last_call = calls[calls.len() - 1];
    let breaks_early = links[..last_call].iter().any(|l| {
      let flow = flow(&l.doc);
      flow.broken || flow.trails
    });
    if written_spread || (breaks_early && calls.len() > 2) {
      return spread;
    }
    first_fit([one_line, spread])
  }

  /// `A | B`, or each on its own line.
  fn union(&self, node: &SyntaxNode) -> Doc {
    let mut docs = Vec::new();
    let mut rest = Vec::new();
    for part in parts(node) {
      if part.kind() == SyntaxKind::Pipe {
        rest.extend([line(), self.part(&part), text(" ")]);
      } else if rest.is_empty() {
        docs.push(self.part(&part));
      } else {
        rest.push(self.part(&part));
      }
    }
    docs.push(indent(concat(rest)));
    group(concat(docs))
  }

  /// A string with values in it, exactly as it is.
  fn as_written(&self, node: &SyntaxNode) -> Doc {
    let tokens: Vec<SyntaxToken> = code_tokens(node).collect();
    let (Some(first), Some(last)) = (tokens.first(), tokens.last()) else {
      return nil();
    };
    let mut code = String::new();
    let mut token = Some(first.clone());
    while let Some(t) = token {
      match t.kind() {
        SyntaxKind::Whitespace => code.push_str(&t.text().replace('\r', "")),
        SyntaxKind::Comment => code.push_str(&clean(t.text())),
        _ => code.push_str(t.text()),
      }
      token = if &t == last { None } else { t.next_token() };
    }
    concat([
      self.comments.leading(first),
      text(code),
      self.comments.trailing(last),
    ])
  }
}

/// Whether a call's arguments are one string, perhaps in calls of its own
/// (`print(decode("..."))`): breaking the line couldn't make it any shorter.
fn is_only_a_string(arguments: &SyntaxNode) -> bool {
  let mut values = arguments.children();
  let (Some(value), None) = (values.next(), values.next()) else {
    return false;
  };
  match value.kind() {
    SyntaxKind::String | SyntaxKind::InterpolatedString | SyntaxKind::Bytes | SyntaxKind::Regex => {
      true
    }
    SyntaxKind::FunctionCallExpression => {
      let mut parts = value.children();
      let is_name = |n: SyntaxNode| {
        matches!(
          n.kind(),
          SyntaxKind::VariableReference | SyntaxKind::PathExpression
        )
      };
      parts.next().is_some_and(is_name) && parts.next().is_some_and(|a| is_only_a_string(&a))
    }
    _ => false,
  }
}

/// Whether a tuple's pattern is what a tuple struct's has after its name: the `(x)` of
/// `Meters(x)`.
fn is_tuple_structs(pattern: &SyntaxNode) -> bool {
  pattern.kind() == SyntaxKind::TuplePattern
    && pattern.parent().is_some_and(|p| {
      matches!(
        p.kind(),
        SyntaxKind::MatchPattern | SyntaxKind::TypedPattern
      ) && p.children().next().as_ref() != Some(pattern)
    })
}

/// Whether a tuple has one element: `(a,)`.
fn is_lone_item(tuple: &SyntaxNode) -> bool {
  tuple
    .children_with_tokens()
    .filter(|el| {
      !matches!(
        el.kind(),
        SyntaxKind::LeftParenthesis
          | SyntaxKind::RightParenthesis
          | SyntaxKind::Comma
          | SyntaxKind::Whitespace
          | SyntaxKind::Comment
      )
    })
    .count()
    == 1
}

/// Whether an object has one field, given by its name alone: `{ n, }`.
fn is_lone_shorthand(object: &SyntaxNode) -> bool {
  let mut fields = object.children();
  let lone = fields.next().filter(|_| fields.next().is_none());
  lone.is_some_and(|f| {
    f.kind() != SyntaxKind::StructBase
      && !f.children().any(|c| c.kind() == SyntaxKind::ObjectFieldKey)
  })
}

/// Whether the `{` that `value` starts with is an object's.
fn starts_with_object(value: &SyntaxNode) -> bool {
  first_token(value)
    .and_then(|t| t.parent())
    .is_some_and(|p| p.kind() == SyntaxKind::ObjectExpression)
}
