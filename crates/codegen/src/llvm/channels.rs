//! Channels, `Channel<T>` (see docs/design/channels.md). They're kept by a C runtime,
//! `channel.c`, which a program that makes one is linked with: it moves values in and out
//! without knowing what they are. For what each kind of channel carries, the program gives
//! it a `Types`, generated here: the size of one, and how to drop and copy one (the copy for
//! a channel threads share, see `threads.rs`).

use inkwell::builder::Builder;
use inkwell::module::Linkage;
use inkwell::types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum};
use inkwell::values::{
  BasicMetadataValueEnum, BasicValueEnum, FunctionValue, PointerValue, ValueKind,
};
use inkwell::{AddressSpace, IntPredicate};

use super::mir::ChannelOp;
use super::rc::Rc;
use super::runtime::ALLOC_RC;
use super::Kind;

/// The C runtime, which a program making channels is linked with.
pub const RUNTIME_C: &str = include_str!("channel.c");

/// Its functions: a program that uses one needs it.
pub(crate) const FUNCTIONS: [&str; 11] = [
  "ds_chan_new",
  "ds_chan_length",
  "ds_chan_closed",
  "ds_chan_send",
  "ds_chan_claim",
  "ds_chan_take",
  "ds_chan_close",
  "ds_chan_wait",
  "ds_chan_clear",
  "ds_chan_share",
  "ds_chan_block",
];

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

impl<'ctx> Rc<'_, 'ctx> {
  /// Emits `op` on `channel` (absent for `New`), which carries `carries`, with the value
  /// `args` holds for `Send`. `task` is the leaf for `Wait`.
  pub(crate) fn channel_op(
    &self,
    b: &Builder<'ctx>,
    op: ChannelOp,
    carries: Option<Kind>,
    channel: Option<PointerValue<'ctx>>,
    args: &[BasicValueEnum<'ctx>],
    task: Option<PointerValue<'ctx>>,
  ) -> Result<Option<BasicValueEnum<'ctx>>, String> {
    let i64_t = self.context.i64_type();
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let channel = || channel.ok_or_else(|| format!("channel.{} without a channel", op.name()));
    let carried = || {
      carries.ok_or_else(|| {
        "LLVM backend: what a channel carries isn't known where it's used: say where it's made \
         (`let ch: Channel<string> = channel()`)"
          .to_string()
      })
    };
    let boolean = |v: BasicValueEnum<'ctx>| -> Result<BasicValueEnum<'ctx>, String> {
      Ok(
        e(b.build_int_compare(
          IntPredicate::NE,
          v.into_int_value(),
          i64_t.const_zero(),
          "yes",
        ))?
        .into(),
      )
    };
    Ok(match op {
      ChannelOp::New => {
        let alloc = self
          .module
          .get_function(ALLOC_RC)
          .ok_or("ds_alloc_rc isn't defined")?
          .as_global_value()
          .as_pointer_value();
        Some(self.channel_call(b, "ds_chan_new", Some(ptr_t.into()), &[alloc.into()])?)
      }
      // The same pointer.
      ChannelOp::As => Some(channel()?.into()),
      ChannelOp::Len => Some(self.channel_call(
        b,
        "ds_chan_length",
        Some(i64_t.into()),
        &[channel()?.into()],
      )?),
      ChannelOp::Claim | ChannelOp::Closed | ChannelOp::Close | ChannelOp::Block => {
        let name = match op {
          ChannelOp::Claim => "ds_chan_claim",
          ChannelOp::Closed => "ds_chan_closed",
          ChannelOp::Block => "ds_chan_block",
          _ => "ds_chan_close",
        };
        let got = self.channel_call(b, name, Some(i64_t.into()), &[channel()?.into()])?;
        Some(boolean(got)?)
      }
      ChannelOp::Send => {
        let kind = carried()?;
        let value = args.first().ok_or("channel.send without a value")?;
        let slot = self.channel_slot(b, value.get_type())?;
        e(b.build_store(slot, *value))?;
        let types = self.channel_types(kind)?;
        let got = self.channel_call(
          b,
          "ds_chan_send",
          Some(i64_t.into()),
          &[channel()?.into(), types.into(), slot.into()],
        )?;
        Some(boolean(got)?)
      }
      ChannelOp::Take => {
        let ty = self.generator.kind_type(carried()?, self.context);
        let slot = self.channel_slot(b, ty)?;
        self.channel_call(b, "ds_chan_take", None, &[channel()?.into(), slot.into()])?;
        Some(e(b.build_load(ty, slot, "taken"))?)
      }
      ChannelOp::Wait => {
        let task = task.ok_or("channel.wait without its task")?;
        self.channel_call(b, "ds_chan_wait", None, &[channel()?.into(), task.into()])?;
        Some(task.into())
      }
    })
  }

  /// Lets go of what a channel holds, as its last reference goes.
  pub(super) fn clear_channel(
    &self,
    b: &Builder<'ctx>,
    channel: PointerValue<'ctx>,
  ) -> Result<(), String> {
    self
      .channel_call(b, "ds_chan_clear", None, &[channel.into()])
      .map(|_| ())
  }

  /// Room on the stack for a value of type `ty`, made where the function starts.
  fn channel_slot(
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

  /// A call of the C function `name`, which gives a `ret` (or nothing).
  fn channel_call(
    &self,
    b: &Builder<'ctx>,
    name: &str,
    ret: Option<BasicTypeEnum<'ctx>>,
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
    let ty = match ret {
      Some(ret) => ret.fn_type(&params, false),
      None => self.context.void_type().fn_type(&params, false),
    };
    let f = self
      .module
      .get_function(name)
      .unwrap_or_else(|| self.module.add_function(name, ty, Some(Linkage::External)));
    match e(b.build_call(f, args, "channel"))?.try_as_basic_value() {
      ValueKind::Basic(v) => Ok(v),
      // (Nothing to give: any value will do, as none is read.)
      _ => Ok(self.context.i64_type().const_zero().into()),
    }
  }

  /// The `Types` of what channels carrying `kind` carry (see `channel.c`), a constant.
  pub(crate) fn channel_types(&self, kind: Kind) -> Result<PointerValue<'ctx>, String> {
    let name = format!("ds_chan_types_{}", self.generator.code(kind));
    if let Some(g) = self.module.get_global(&name) {
      return Ok(g.as_pointer_value());
    }
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let size = self
      .generator
      .kind_type(kind, self.context)
      .size_of()
      .ok_or_else(|| format!("LLVM backend: {} has no size", kind))?;
    let drop = match self.dropped_at(kind)? {
      Some(f) => f.as_global_value().as_pointer_value(),
      None => ptr_t.const_null(),
    };
    // Made before what it points to, which can need it (a channel carrying channels).
    let ty = self
      .context
      .struct_type(&[size.get_type().into(), ptr_t.into(), ptr_t.into()], false);
    let global = self.module.add_global(ty, None, &name);
    let copy = match self.copied_at(kind)? {
      Some(f) => f.as_global_value().as_pointer_value(),
      None => ptr_t.const_null(),
    };
    let types = self
      .context
      .const_struct(&[size.into(), drop.into(), copy.into()], false);
    global.set_initializer(&types);
    global.set_constant(true);
    global.set_linkage(Linkage::Private);
    Ok(global.as_pointer_value())
  }

  /// `void f(void *at)`, which replaces the value of `kind` at `at` with a copy sharing
  /// nothing counted with anything else, and drops it: for a value sent on a channel threads
  /// share. `None` if it isn't counted, or can't be copied (and so can't be on a thread).
  fn copied_at(&self, kind: Kind) -> Result<Option<FunctionValue<'ctx>>, String> {
    if super::threads::uncopyable(self.generator, kind).is_some() {
      return Ok(None);
    }
    let Some(copy) = self.copy(kind)? else {
      return Ok(None);
    };
    let name = format!("ds_chan_copy_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(Some(f));
    }
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let ty = self.context.void_type().fn_type(&[ptr_t.into()], false);
    let f = self.module.add_function(&name, ty, Some(Linkage::Private));
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    let at = f.get_nth_param(0).expect("an address").into_pointer_value();
    let v = e(b.build_load(self.generator.kind_type(kind, self.context), at, "v"))?;
    let copied = match e(b.build_call(copy, &[v.into()], "copied"))?.try_as_basic_value() {
      ValueKind::Basic(c) => c,
      _ => return Err("LLVM backend: a copy that gives nothing".to_string()),
    };
    e(b.build_store(at, copied))?;
    if let Some(drop) = self.drop(kind)? {
      e(b.build_call(drop, &[v.into()], ""))?;
    }
    e(b.build_return(None))?;
    Ok(Some(f))
  }

  /// `void f(const void *at)`, which drops the value of `kind` at `at`. `None` if it isn't
  /// counted.
  fn dropped_at(&self, kind: Kind) -> Result<Option<FunctionValue<'ctx>>, String> {
    let Some(drop) = self.drop(kind)? else {
      return Ok(None);
    };
    let name = format!("ds_chan_drop_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(Some(f));
    }
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let ty = self.context.void_type().fn_type(&[ptr_t.into()], false);
    let f = self.module.add_function(&name, ty, Some(Linkage::Private));
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    let at = f.get_nth_param(0).expect("an address").into_pointer_value();
    let v = e(b.build_load(self.generator.kind_type(kind, self.context), at, "v"))?;
    e(b.build_call(drop, &[v.into()], ""))?;
    e(b.build_return(None))?;
    Ok(Some(f))
  }
}
