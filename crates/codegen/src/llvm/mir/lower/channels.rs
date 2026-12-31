//! Lowering channels (docs/design/channels.md): `channel()`, and their built-in methods,
//! which the prelude's `send`, `recv` and `close` are written with.
//!
//! What a channel carries is in its kind. One made where that isn't said (`channel()`'s own
//! body) has a kind that doesn't say, and is the same pointer as one that does: where the
//! checker knows what it carries, it's given that kind ([`Lowerer::channel_as`]).

use tycheck::typed_db::TypedDatabaseIdx;
use tycheck::typed_hir::Ty;
use tycheck::TyCheck;

use super::super::{ChannelOp, FunctionBuilder, Kind, Op, Var};
use super::{Lowerer, Scope};

impl Lowerer<'_, '_> {
  /// `__task_channel()`: a new channel, of the kind `ty` says.
  pub(super) fn make_channel(&mut self, b: &mut FunctionBuilder, ty: &Ty) -> Result<Var, String> {
    let kind = match self.generator.kind_from_ty(ty) {
      Some(kind @ Kind::Channel(_)) => kind,
      _ => self.generator.channel_kind(None),
    };
    Ok(b.emit(kind, Op::Channel(ChannelOp::New, Vec::new())))
  }

  /// `__task_errors(body)`: a new channel of the first type argument of what `body`'s first
  /// parameter is declared (`f(g: Group<FetchError>) ...`): a group's errors, which nothing
  /// else in the group's own generic code says.
  pub(super) fn make_errors_channel(
    &mut self,
    b: &mut FunctionBuilder,
    body: Var,
  ) -> Result<Var, String> {
    let carries = match b.kind(body) {
      Kind::Func(id) => {
        let tycheck = self.generator.tycheck();
        let def = self.generator.func_shape(id).def;
        match tycheck.ty_db.expr(&def) {
          tycheck::typed_hir::TypedExpr::FunctionDef(def) => def
            .params
            .values()
            .next()
            .and_then(|p| match tycheck.ty_db.expr(p).ty() {
              Ty::Instance(_, args, _) => args.first().cloned(),
              _ => None,
            })
            .and_then(|e| self.generator.kind_from_ty(&e)),
          _ => None,
        }
      }
      _ => None,
    };
    let carries = carries.ok_or(
      "LLVM backend: a group's block has to say what its errors are: `f(g: Group<FetchError>) ...`",
    )?;
    let kind = self.generator.channel_kind(Some(carries));
    Ok(b.emit(kind, Op::Channel(ChannelOp::New, Vec::new())))
  }

  /// `v` as a channel carrying what type `ty` says, when `v`'s kind doesn't say.
  ///
  /// It's an error if `ty` says and that has no layout: left as it is, each use of the channel would go by
  /// what it puts in it or takes itself, and what's taken would be read as something it isn't.
  pub(super) fn channel_as(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    ty: &Ty,
  ) -> Result<Var, String> {
    let open =
      matches!(b.kind(v), Kind::Channel(_)) && self.generator.channel_carries(b.kind(v)).is_none();
    match (open, self.generator.kind_from_ty(ty)) {
      (true, Some(kind @ Kind::Channel(_))) if self.generator.channel_carries(kind).is_some() => {
        Ok(b.emit(kind, Op::Channel(ChannelOp::As, vec![v])))
      }
      (true, None) if !ty.has_unknown() && !TyCheck::mentions_param(ty) => Err(format!(
        "LLVM backend: a `{}` can't be made: what it carries has no layout of its own, as a function, or a struct with one in it, doesn't",
        ty.written()
      )),
      _ => Ok(v),
    }
  }

  /// A channel's built-in `method`. `None` if it isn't one.
  pub(super) fn channel_method(
    &mut self,
    b: &mut FunctionBuilder,
    channel: Var,
    method: &str,
    args: &[TypedDatabaseIdx],
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Option<Var>, String> {
    if !crate::llvm::builtins::CHANNEL_METHODS.contains(&method) {
      return Ok(None);
    }
    let mut vars = Vec::with_capacity(args.len());
    for a in args {
      let v = self.expr(b, a, scope)?;
      if self.nevers.contains(&v) {
        return Ok(Some(v));
      }
      vars.push(v);
    }
    // One whose kind doesn't say what it carries: what's sent, or taken, does.
    let channel = match (
      self.generator.channel_carries(b.kind(channel)),
      method,
      &vars[..],
    ) {
      (None, "__send", [value]) => {
        let kind = self.generator.channel_kind(Some(b.kind(*value)));
        b.emit(kind, Op::Channel(ChannelOp::As, vec![channel]))
      }
      (None, "__take" | "__peek", []) => match self.generator.kind_from_ty(ty) {
        Some(carried) => {
          let kind = self.generator.channel_kind(Some(carried));
          b.emit(kind, Op::Channel(ChannelOp::As, vec![channel]))
        }
        None => channel,
      },
      _ => channel,
    };
    let carries = self.generator.channel_carries(b.kind(channel));
    let simple = |op: ChannelOp, kind: Kind, b: &mut FunctionBuilder| {
      b.emit(kind, Op::Channel(op, vec![channel]))
    };
    Ok(Some(match (method, &vars[..]) {
      ("length", []) => {
        let len = simple(ChannelOp::Len, Kind::Int, b);
        Self::int_as_i32(b, len)
      }
      ("__claim", []) => simple(ChannelOp::Claim, Kind::Bool, b),
      ("__closed", []) => simple(ChannelOp::Closed, Kind::Bool, b),
      ("__close", []) => simple(ChannelOp::Close, Kind::Bool, b),
      ("__send", [value]) => {
        let carries = carries.ok_or("LLVM backend: a channel that carries nothing known")?;
        let value = self.coerce(b, *value, carries)?;
        b.emit(
          Kind::Bool,
          Op::Channel(ChannelOp::Send, vec![channel, value]),
        )
      }
      ("__read", []) => simple(ChannelOp::Enter(false), Kind::Bool, b),
      ("__change", []) => simple(ChannelOp::Enter(true), Kind::Bool, b),
      ("__done_reading", [_]) => simple(ChannelOp::Leave(false), Kind::Bool, b),
      ("__done_changing", []) => simple(ChannelOp::Leave(true), Kind::Bool, b),
      ("__take" | "__peek", []) => {
        let carries = carries.ok_or_else(|| {
          "LLVM backend: what a channel carries isn't known where it's used: say where it's \
           made (`let ch: Channel<string> = channel()`)"
            .to_string()
        })?;
        let op = match method {
          "__take" => ChannelOp::Take,
          _ => ChannelOp::Peek,
        };
        simple(op, carries, b)
      }
      ("__wait", []) => {
        // A leaf's `{ ok, n, data, text }`, as the `net` runtime ends it.
        let kind = super::super::emit::outcome_task(self.generator);
        let _ = ty;
        simple(ChannelOp::Wait, kind, b)
      }
      _ => {
        return Err(format!(
          "LLVM backend: channels' `{}` doesn't take {} arguments",
          method,
          vars.len()
        ))
      }
    }))
  }
}
