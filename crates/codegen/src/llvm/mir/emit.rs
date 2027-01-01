//! Emitting LLVM from MIR. Every decision was made in lowering, so this is a translation:
//! one LLVM function per version, one LLVM block per MIR block, block parameters as phi
//! nodes, and one or a few LLVM instructions per MIR instruction.

use std::cell::RefCell;
use std::collections::HashMap;

use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum};
use inkwell::values::{
  AggregateValueEnum, BasicMetadataValueEnum, BasicValue, BasicValueEnum, FunctionValue,
  InstructionOpcode, PhiValue, PointerValue, StructValue, ValueKind,
};
use inkwell::{AddressSpace, FloatPredicate, IntPredicate};

use super::by_pointer::ByPointer;
use super::{
  ArithOp, BlockId, CmpOp, Function, GlobalInit, Kind, Op, Place, Program, Terminator, Var,
};
use crate::llvm::array;
use crate::llvm::strings;
use crate::llvm::tasks::{self, Coroutine, Tasks};
use crate::llvm::LlvmGenerator;

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

/// Build the LLVM module for `program`.
pub(crate) fn build_module<'ctx>(
  generator: &LlvmGenerator<'_>,
  context: &'ctx Context,
  program: &Program,
) -> Result<Module<'ctx>, String> {
  let module = context.create_module("main");
  let builder = context.create_builder();
  // Line tables, when debug info is being written: the program has places then.
  let debug = if program.files.is_empty() {
    None
  } else {
    let optimized = generator.opt_level != crate::OptLevel::None;
    // Variables' types are laid out as the target lays out values.
    let variables = match generator.debug_variables() {
      true => {
        Some(crate::llvm::module::host_target_machine(generator.opt_level)?.get_target_data())
      }
      false => None,
    };
    Some(crate::llvm::debug::Emitting::new(
      context,
      &module,
      &program.files,
      program.main_file,
      optimized,
      variables,
    ))
  };
  // `"count: " + n` needs numbers as strings.
  let number_text = program
    .functions
    .iter()
    .chain([&program.main])
    .flat_map(|f| f.blocks.iter())
    .any(|b| {
      matches!(b.term, Terminator::FailWith { .. })
        || b
          .insts
          .iter()
          .any(|i| matches!(i.op, Op::NumberToString(_)))
    });
  let externals =
    crate::llvm::module::declare_runtime(generator, context, &module, &builder, number_text)?;

  let mut globals: HashMap<String, (PointerValue<'ctx>, Kind)> = HashMap::new();
  for g in &program.globals {
    let ty = generator.kind_type(g.kind, context);
    let global = module.add_global(ty, None, &format!("g_{}", g.name.replace('-', "_")));
    let init: BasicValueEnum = match g.init {
      GlobalInit::Number(n) => context.f64_type().const_float(n).into(),
      GlobalInit::Num(n) => match (n, ty) {
        (tycheck::typed_hir::Num::Int(i), BasicTypeEnum::IntType(t)) => {
          t.const_int(i as u64, i < 0).into()
        }
        (n, BasicTypeEnum::FloatType(t)) => t.const_float(n.as_f64()).into(),
        _ => {
          return Err(format!(
            "MIR: global `{}` of {} set to {:?}",
            g.name, g.kind, n
          ))
        }
      },
      GlobalInit::Bool(v) => context.bool_type().const_int(u64::from(v), false).into(),
      GlobalInit::Zero => ty.const_zero(),
    };
    global.set_initializer(&init);
    globals.insert(g.name.clone(), (global.as_pointer_value(), g.kind));
    if let Some(debug) = debug.as_ref().filter(|_| generator.debug_variables()) {
      if !holds_nothing(ty) {
        debug.global(generator, context, global, &g.name, g.kind);
      }
    }
  }

  // Declare every version first, so calls can refer to ones emitted later.
  let by_pointer = ByPointer::of(
    program,
    |k| generator.is_large(k),
    |k| generator.holds_wide_vector(k),
  );
  let mut functions: HashMap<String, FunctionValue<'ctx>> = HashMap::new();
  for f in &program.functions {
    let mut params: Vec<BasicMetadataTypeEnum> = Vec::new();
    let mut pointed_to: Vec<(u32, u64)> = Vec::new();
    for (i, p) in f.params.iter().enumerate() {
      let ty = generator.kind_type(f.kind(*p), context);
      if by_pointer.param(&f.name, i) {
        pointed_to.push((params.len() as u32, generator.size_of(f.kind(*p))));
        params.push(context.ptr_type(inkwell::AddressSpace::default()).into());
      } else if !holds_nothing(ty) {
        params.push(ty.into());
      }
    }
    // A coroutine gives its task.
    let ret = if f.coroutine {
      context.ptr_type(inkwell::AddressSpace::default()).into()
    } else {
      generator.kind_type(f.ret, context)
    };
    let function = module.add_function(&f.name, ret.fn_type(&params, false), None);
    // Nothing changes what these point to while the function runs, so reading it early, late or
    // not at all is the same.
    for (param, size) in pointed_to {
      for (name, value) in [
        ("noalias", 0),
        ("readonly", 0),
        ("nonnull", 0),
        ("dereferenceable", size),
      ] {
        let id = inkwell::attributes::Attribute::get_named_enum_kind_id(name);
        function.add_attribute(
          inkwell::attributes::AttributeLoc::Param(param),
          context.create_enum_attribute(id, value),
        );
      }
    }
    if f.is_small_but_for_failures() {
      let id = inkwell::attributes::Attribute::get_named_enum_kind_id("inlinehint");
      function.add_attribute(
        inkwell::attributes::AttributeLoc::Function,
        context.create_enum_attribute(id, 0),
      );
    }
    // One C calls: narrow values widened as C's calling convention says.
    if let Some((params, ret)) = program.c_functions.get(&f.name) {
      crate::llvm::ffi::widen(context, function, params, *ret);
    }
    if let Some(wide) = f.wide {
      match f.from_narrow {
        true => crate::llvm::cpu::widen_apart(context, function, wide),
        false => crate::llvm::cpu::widen(context, function, wide),
      }
    }
    // One C calls by its name: kept as the module's, for C to find.
    if program.exported.contains(&f.name) {
      function.add_attribute(
        inkwell::attributes::AttributeLoc::Function,
        context.create_string_attribute(crate::llvm::module::EXPORTED, ""),
      );
    }
    functions.insert(f.name.clone(), function);
  }
  // It takes the program's arguments if something reads them.
  let reads_arguments = program
    .functions
    .iter()
    .chain([&program.main])
    .flat_map(|f| f.blocks.iter())
    .flat_map(|b| b.insts.iter())
    .any(|i| matches!(i.op, Op::StrMethod { method, .. } if method.reads_arguments()));
  let main_params: &[BasicMetadataTypeEnum] = if reads_arguments {
    &[
      context.i32_type().into(),
      context.ptr_type(inkwell::AddressSpace::default()).into(),
    ]
  } else {
    &[]
  };
  let main = module.add_function("main", context.i32_type().fn_type(main_params, false), None);
  // A top level that awaits is a coroutine of its own, which `main` starts.
  let top = program.main.coroutine.then(|| {
    let ptr_t = context.ptr_type(inkwell::AddressSpace::default());
    module.add_function("ds_top", ptr_t.fn_type(&[], false), None)
  });
  if generator.cancels() {
    let tasks = Tasks {
      context,
      module: &module,
    };
    tasks.declare_cancelling()?;
  }
  // Background file I/O (`llvm::io`): its runtime is defined first, so the scheduler
  // (`ds_run`, `ds_run_until`) knows to wait for it.
  let uses_io = program
    .functions
    .iter()
    .chain([&program.main])
    .flat_map(|f| f.blocks.iter())
    .flat_map(|b| b.insts.iter())
    .any(|i| matches!(i.op, Op::ReadFileAsync(_) | Op::WriteFileAsync(..)));
  // Sockets (`llvm::net`): the kind of task the leaves give, if any does. The scheduler
  // waits for them in the same wait as for files, so that's generated for either.
  let net_task = program
    .functions
    .iter()
    .chain([&program.main])
    .flat_map(|f| f.blocks.iter().map(move |b| (f, b)))
    .flat_map(|(f, b)| b.insts.iter().map(move |i| (f, i)))
    .find_map(|(f, i)| match (&i.op, i.dest) {
      (Op::Net(op, _), Some(dest)) if op.is_async() => Some(f.kind(dest)),
      (Op::Within { .. } | Op::Race, Some(dest)) => Some(f.kind(dest)),
      (Op::Channel(super::ChannelOp::Wait, _), Some(dest)) => Some(f.kind(dest)),
      _ => None,
    });
  // A program can start others (`os::spawn`), or take its stdin (`os::stdin`), without ever
  // waiting. Both are in `net.c`, or need it, and that the tasks it would finish.
  let starts_alone = program
    .functions
    .iter()
    .chain([&program.main])
    .flat_map(|f| f.blocks.iter())
    .flat_map(|b| b.insts.iter())
    .any(|i| {
      matches!(
        i.op,
        Op::Net(super::NetOp::Spawn | super::NetOp::Stdin, _)
          | Op::Thread(super::ThreadOp::Start(..), _)
      )
    });
  let net_task = net_task.or_else(|| starts_alone.then(|| outcome_task(generator)));
  if let Some(task) = net_task {
    crate::llvm::net::Net {
      generator,
      context,
      module: &module,
    }
    .define(task)?;
  }
  let uses_files = uses_io;
  let uses_io = uses_io || net_task.is_some();
  if uses_io {
    let io = crate::llvm::io::Io {
      generator,
      context,
      module: &module,
    };
    // Without file work, only the wait: its pipe is never made, so it waits on sockets.
    if uses_files {
      io.submit()?;
    }
    io.wait()?;
  }
  // Tasks are run by the scheduler, which `main` runs once the top level is done.
  let uses_tasks = uses_io
    || program
      .functions
      .iter()
      .chain([&program.main])
      .any(|f| f.coroutine);

  let emitter = Emitter {
    generator,
    context,
    module: &module,
    builder: &builder,
    globals: &globals,
    externals: &externals,
    functions: &functions,
    coroutine: RefCell::new(None),
    uses_tasks,
    debug: debug.as_ref(),
    source_names: &program.source_names,
    by_pointer: &by_pointer,
    given: RefCell::new(HashMap::new()),
  };
  for f in &program.functions {
    // (What the backend writes for a wider one is for the same processors.)
    generator.written_for.set(f.wide);
    emitter.function(f, functions[&f.name], false)?;
  }
  generator.written_for.set(None);
  crate::llvm::cpu::widen_helpers(context, &module);
  match top {
    Some(top) => {
      emitter.function(&program.main, top, false)?;
      emitter.main_starting(top, &program.main, main)?;
    }
    None => emitter.function(&program.main, main, true)?,
  }
  if generator.kept_memory() {
    crate::llvm::runtime::keep_memory(context, &module, main)?;
  }
  if let Some(debug) = debug {
    debug.finish(&module);
  }
  if generator.threads() {
    crate::llvm::tasks::one_list_each_thread(&module);
  }
  crate::llvm::vectors::unalign(&module)?;
  Ok(module)
}

/// The kind of task the `net` runtime's leaves give: of `{ data, n, ok, text }`.
pub(super) fn outcome_task(generator: &LlvmGenerator<'_>) -> Kind {
  let fields = [
    ("data", Kind::Bytes),
    ("n", Kind::Number),
    ("ok", Kind::Bool),
    ("text", Kind::Str),
  ];
  let outcome = generator.intern_shape(crate::llvm::Shape {
    name: None,
    fields: fields.map(|(name, k)| (name.to_string(), k)).to_vec(),
  });
  Kind::Task(generator.intern_task(Kind::Object(outcome)))
}

/// Where a variable is bound: in which function, with which debug info, at which place.
struct BoundVar<'a, 'ctx> {
  debug: &'a crate::llvm::debug::Emitting<'ctx>,
  function: &'a crate::llvm::debug::Described<'ctx>,
  llvm: FunctionValue<'ctx>,
  place: super::Place,
}

/// How a coroutine's task ends: with its value, or cancelled.
enum TaskEnd {
  Finished,
  Stopped,
}

struct Emitter<'a, 'ctx> {
  generator: &'a LlvmGenerator<'a>,
  context: &'ctx Context,
  module: &'a Module<'ctx>,
  builder: &'a Builder<'ctx>,
  globals: &'a HashMap<String, (PointerValue<'ctx>, Kind)>,
  /// The stdlib functions (`print`, `read`, `write`), by source name.
  externals: &'a HashMap<String, FunctionValue<'ctx>>,
  /// Every function version, by LLVM name.
  functions: &'a HashMap<String, FunctionValue<'ctx>>,
  /// The coroutine being emitted, if the function is one.
  coroutine: RefCell<Option<Coroutine<'ctx>>>,
  /// Whether the program has tasks, so `main` runs the scheduler at the end.
  uses_tasks: bool,
  /// The debug info being written, if it is.
  debug: Option<&'a crate::llvm::debug::Emitting<'ctx>>,
  /// Each function's name in the source, by its LLVM name.
  source_names: &'a HashMap<String, String>,
  /// What's passed by pointer.
  by_pointer: &'a ByPointer,
  /// The function being emitted's room on the stack for what it copies to pass by pointer, by the kind
  /// and which of a call's arguments it's for. A call is done with it once it returns, so the next
  /// one uses the same.
  given: RefCell<HashMap<(Kind, usize), PointerValue<'ctx>>>,
}

impl<'ctx> Emitter<'_, 'ctx> {
  fn function(
    &self,
    func: &Function,
    llvm: FunctionValue<'ctx>,
    is_main: bool,
  ) -> Result<(), String> {
    let context = self.context;
    let builder = self.builder;
    let order = func.reverse_postorder();
    // Where it's written, for debug info: its body's place, or the first of its code's.
    let described = self.debug.and_then(|debug| {
      let at = func
        .at
        .or_else(|| func.blocks.iter().flat_map(|b| &b.insts).find_map(|i| i.at))?;
      let llvm_name = llvm.get_name().to_string_lossy().into_owned();
      let source = self.source_names.get(&llvm_name).map(String::as_str);
      let name = crate::llvm::debug::subprogram_name(&llvm_name, source, is_main);
      // (A version of the top level is the top level.)
      let name = match super::versions::is_top_level(&name) {
        true => "main".to_string(),
        false => name,
      };
      let described = debug.describe(llvm, &name, at);
      Some((debug, described))
    });
    match &described {
      Some((debug, f)) => builder.set_current_debug_location(debug.location(context, f, f.at())),
      None => builder.unset_current_debug_location(),
    }
    // A coroutine starts in a block of its own: its task and frame, then the body.
    let coro_entry = func
      .coroutine
      .then(|| context.append_basic_block(llvm, "coro_entry"));
    let blocks: HashMap<BlockId, BasicBlock<'ctx>> = order
      .iter()
      .map(|id| {
        (
          *id,
          context.append_basic_block(llvm, &format!("bb{}", id.0)),
        )
      })
      .collect();

    *self.coroutine.borrow_mut() = match coro_entry {
      Some(entry) => {
        builder.position_at_end(entry);
        let co = tasks::begin_coroutine(
          self.generator,
          context,
          self.module,
          builder,
          llvm,
          func.ret,
          func
            .vars
            .iter()
            .any(|v| self.generator.holds_vector(v.kind)),
        )?;
        e(builder.build_unconditional_branch(blocks[&BlockId(0)]))?;
        Some(co)
      }
      None => None,
    };
    let mut values: HashMap<Var, BasicValueEnum<'ctx>> = HashMap::new();
    // A parameter that holds nothing isn't passed (see `holds_nothing`): it's its one value.
    let mut passed = 0;
    self.given.borrow_mut().clear();
    for (i, p) in func.params.iter().enumerate() {
      let ty = self.generator.kind_type(func.kind(*p), context);
      let v = if holds_nothing(ty) {
        ty.const_zero()
      } else {
        passed += 1;
        let v = llvm.get_nth_param(passed - 1).expect("declared parameter");
        if self.by_pointer.param(&func.name, i) {
          // (LLVM leaves out reading what isn't used.)
          builder.position_at_end(blocks[&BlockId(0)]);
          e(builder.build_load(ty, v.into_pointer_value(), "given"))?
        } else {
          v
        }
      };
      values.insert(*p, v);
    }
    // Block parameters become phis, filled in once every block is emitted.
    let mut phis: HashMap<Var, Vec<(Vec<u32>, PhiValue<'ctx>)>> = HashMap::new();
    let optimized = self.generator.opt_level != crate::OptLevel::None;
    // (What a function calls last takes its place, as long as there's nothing to do after it. LLVM sees to the registers
    // before such a call.)
    let calls_last = || {
      func
        .blocks
        .iter()
        .any(|b| super::by_pointer::last_call(func, b).is_some())
    };
    let ends_wide = crate::llvm::cpu::MAY_HAVE_WIDE && func.from_narrow && !calls_last();
    if is_main {
      builder.position_at_end(blocks[&BlockId(0)]);
      self.keep_arguments(llvm)?;
    }
    for id in &order {
      builder.position_at_end(blocks[id]);
      for p in &func.block(*id).params {
        let ty = self.generator.kind_type(func.kind(*p), context);
        let mut parts = Vec::new();
        if !(optimized && parts_of(ty, &mut Vec::new(), &mut parts)) {
          parts = vec![(Vec::new(), ty)];
        }
        let name = format!("v{}", p.0);
        let mut made = Vec::new();
        for (path, ty) in parts {
          made.push((path, e(builder.build_phi(ty, &name))?));
        }
        phis.insert(*p, made);
      }
      // (After them all, as a block's phis come first.)
      for p in &func.block(*id).params {
        let whole = match &phis[p][..] {
          [(path, phi)] if path.is_empty() => phi.as_basic_value(),
          parts => {
            let ty = self.generator.kind_type(func.kind(*p), context);
            let mut whole = ty.into_struct_type().get_poison();
            for (path, phi) in parts {
              whole = put_part(builder, whole, path, phi.as_basic_value())?;
            }
            whole.into()
          }
        };
        values.insert(*p, or_nothing(whole));
      }
    }

    // Where this function stops with each message known now: checks that fail with the same
    // one (each integer overflow) share it, so another check costs only a branch. Not in an
    // unoptimized build with line tables, where a debugger is to show which check it was.
    let shares = described.is_none() || optimized;
    // Each stop takes where the check that went to it is (a phi of `where_text`s).
    let mut stops: HashMap<PointerValue<'ctx>, (BasicBlock<'ctx>, PhiValue<'ctx>)> = HashMap::new();
    let failed_in = || {
      let source = self.source_names.get(&func.name).map(String::as_str);
      crate::llvm::backtrace::failed_in(self.module, source)
    };
    // Where a failure is, as `ds_fail` writes it (`  at src/main.ds:3:5`): null when it's
    // not in the program's own code.
    let where_text = |at: Option<Place>| -> Result<PointerValue<'ctx>, String> {
      match at.and_then(|at| self.generator.own_place(at)) {
        Some(place) => {
          strings::string_literal(context, self.module, builder, &format!("  at {place}"))
        }
        None => Ok(context.ptr_type(AddressSpace::default()).const_null()),
      }
    };
    let mut incoming: Vec<(Var, BasicValueEnum<'ctx>, BasicBlock<'ctx>)> = Vec::new();
    // Each variable's stack slot, by name and kind (see `bind`).
    let mut slots: HashMap<(String, Kind), PointerValue<'ctx>> = HashMap::new();
    let mut at = described.as_ref().map(|(_, f)| f.at());
    for id in &order {
      let block = func.block(*id);
      builder.position_at_end(blocks[id]);
      for inst in &block.insts {
        if let (Some((debug, f)), Some(place)) = (&described, inst.at) {
          builder.set_current_debug_location(debug.location(context, f, place));
          at = Some(place);
        }
        if let Op::DebugBind(name, v) = &inst.op {
          if let (Some((debug, f)), Some(place)) = (&described, at) {
            let bound = BoundVar {
              debug,
              function: f,
              llvm,
              place,
            };
            self.bind(func, &bound, &mut slots, name, *v, &values)?;
          }
          continue;
        }
        let v = self.op(func, &inst.op, inst.dest, &values)?;
        // A variable's slot that's only written before a suspension isn't kept in the
        // coroutine's frame, so it's gone once the coroutine goes on: reading it, and
        // writing it back, keeps it there. (Slots are made in the entry block, so this is
        // a use wherever it is.)
        if matches!(inst.op, Op::Await(_) | Op::Suspend(_)) && !slots.is_empty() {
          let at = builder.get_current_debug_location();
          builder.unset_current_debug_location();
          for ((name, kind), slot) in &slots {
            let ty = self.generator.kind_type(*kind, context);
            let kept = e(builder.build_load(ty, *slot, name))?;
            e(builder.build_store(*slot, kept))?;
          }
          if let Some(at) = at {
            builder.set_current_debug_location(at);
          }
        }
        if let (Some(dest), Some(v)) = (inst.dest, v) {
          values.insert(dest, or_nothing(v));
        }
      }
      // Ops such as string comparison don't add blocks, but stay safe if one does.
      let end = builder.get_insert_block().expect("builder is positioned");
      match &block.term {
        Terminator::Cancelled => {
          let co = self.coroutine.borrow().expect("a coroutine");
          self.end_coroutine(&co, TaskEnd::Stopped)?;
        }
        Terminator::Ret(v) if func.coroutine => {
          // Done: the result goes into the task, whatever waits on it is queued, and the
          // coroutine lets go of its own reference to it.
          let co = self.coroutine.borrow().expect("a coroutine");
          tasks::write_result(
            self.generator,
            context,
            builder,
            co.task,
            co.result,
            values[v],
          )?;
          self.end_coroutine(&co, TaskEnd::Finished)?;
        }
        Terminator::Ret(v) => {
          if is_main {
            self.finish_main()?;
          } else {
            if ends_wide {
              crate::llvm::cpu::end_wide(context, self.module, builder)?;
            }
            e(builder.build_return(Some(&values[v])))?;
          }
        }
        Terminator::Jump(t) => {
          for (param, arg) in func.block(t.block).params.iter().zip(&t.args) {
            incoming.push((*param, values[arg], end));
          }
          e(builder.build_unconditional_branch(blocks[&t.block]))?;
        }
        Terminator::Branch {
          cond,
          then,
          otherwise,
        } => {
          for t in [then, otherwise] {
            for (param, arg) in func.block(t.block).params.iter().zip(&t.args) {
              incoming.push((*param, values[arg], end));
            }
          }
          e(builder.build_conditional_branch(
            values[cond].into_int_value(),
            blocks[&then.block],
            blocks[&otherwise.block],
          ))?;
        }
        Terminator::Fail(v, at) => {
          let message = values[v].into_pointer_value();
          let place = where_text(*at)?;
          let fail = self.rc().fail()?;
          let stop = match stops.get(&message) {
            Some(stop) => Some(*stop),
            None if message.is_const() && shares => {
              let stop = context.append_basic_block(llvm, "stop");
              builder.position_at_end(stop);
              let ptr_t = context.ptr_type(AddressSpace::default());
              let places = e(builder.build_phi(ptr_t, "at"))?;
              // Of no one line, as it's of several checks: line 0, as LLVM gives what it merges.
              let check = builder.get_current_debug_location();
              if let Some((debug, f)) = &described {
                let nowhere = Place {
                  line: 0,
                  column: 0,
                  ..f.at()
                };
                builder.set_current_debug_location(debug.location(context, f, nowhere));
              }
              let args = [
                message.into(),
                places.as_basic_value().into(),
                failed_in()?.into(),
              ];
              e(builder.build_call(fail, &args, ""))?;
              e(builder.build_unreachable())?;
              builder.position_at_end(end);
              if let Some(check) = check {
                builder.set_current_debug_location(check);
              }
              stops.insert(message, (stop, places));
              Some((stop, places))
            }
            None => None,
          };
          match stop {
            Some((stop, places)) => {
              places.add_incoming(&[(&place, end)]);
              e(builder.build_unconditional_branch(stop))?
            }
            None => {
              let args = [message.into(), place.into(), failed_in()?.into()];
              e(builder.build_call(fail, &args, ""))?;
              e(builder.build_unreachable())?
            }
          };
        }
        Terminator::FailWith { parts, at } => {
          if let (Some((debug, f)), Some(at)) = (&described, at) {
            builder.set_current_debug_location(debug.location(context, f, *at));
          }
          let fail = self.rc().fail_with(parts)?;
          let mut args: Vec<BasicMetadataValueEnum> = Vec::new();
          for v in block.term.operands() {
            args.push(converted_here(builder, values[&v])?.into());
          }
          args.push(where_text(*at)?.into());
          args.push(failed_in()?.into());
          e(builder.build_call(fail, &args, ""))?;
          e(builder.build_unreachable())?;
        }
        Terminator::Exit(v) => {
          // `exit`, as returning from `main` does: what's open is closed (a database).
          let i32_t = context.i32_type();
          let exit = self.module.get_function("exit").unwrap_or_else(|| {
            let ty = context.void_type().fn_type(&[i32_t.into()], false);
            let f = self.module.add_function("exit", ty, None);
            f.set_linkage(inkwell::module::Linkage::External);
            f
          });
          let status =
            e(builder.build_float_to_signed_int(values[v].into_float_value(), i32_t, "status"))?;
          e(builder.build_call(exit, &[status.into()], ""))?;
          e(builder.build_unreachable())?;
        }
        Terminator::Abort => {
          let module = self.module;
          let abort = module.get_function("abort").unwrap_or_else(|| {
            let f = module.add_function("abort", context.void_type().fn_type(&[], false), None);
            f.set_linkage(inkwell::module::Linkage::External);
            f
          });
          e(builder.build_call(abort, &[], ""))?;
          e(builder.build_unreachable())?;
        }
        Terminator::Unset => {
          return Err(format!(
            "MIR: block bb{} of {} has no terminator",
            id.0, func.name
          ))
        }
      }
    }
    builder.unset_current_debug_location();
    for (param, value, from) in incoming {
      for (path, phi) in &phis[&param] {
        if let Some(end) = from.get_terminator() {
          builder.position_before(&end);
        }
        let mut part = value;
        for i in path {
          part = e(builder.build_extract_value(part.into_struct_value(), *i, ""))?;
        }
        phi.add_incoming(&[(&part, from)]);
      }
    }
    Ok(())
  }

  /// Ends the task of a coroutine that has come to its end, and lets go of the coroutine's
  /// own reference to it.
  fn end_coroutine(&self, co: &tasks::Coroutine<'ctx>, how: TaskEnd) -> Result<(), String> {
    let tasks = Tasks {
      context: self.context,
      module: self.module,
    };
    let end = match how {
      TaskEnd::Finished => tasks.task_finish()?,
      TaskEnd::Stopped => tasks.task_stop()?,
    };
    e(self.builder.build_call(end, &[co.task.into()], ""))?;
    let task_kind = Kind::Task(self.generator.intern_task(co.result));
    if let Some(drop) = self.rc().drop(task_kind)? {
      e(self.builder.build_call(drop, &[co.task.into()], ""))?;
    }
    e(self.builder.build_unconditional_branch(co.cleanup)).map(|_| ())
  }

  /// At the start of `main`: its parameters, if it has them, where `os::args` reads them.
  fn keep_arguments(&self, main: FunctionValue<'ctx>) -> Result<(), String> {
    use crate::llvm::string_methods::{ARGC, ARGV};
    for (param, name) in main.get_param_iter().zip([ARGC, ARGV]) {
      let global = self.rc().argument_global(name, param.get_type());
      e(self.builder.build_store(global, param))?;
    }
    Ok(())
  }

  /// The end of `main`: run the tasks still to finish, release the globals (so the memory
  /// report's `live` counts only what leaked), report, and return 0.
  fn finish_main(&self) -> Result<(), String> {
    let (context, builder) = (self.context, self.builder);
    if self.uses_tasks {
      let run = Tasks {
        context,
        module: self.module,
      }
      .run()?;
      e(builder.build_call(run, &[], ""))?;
    }
    // A library's are reported as it's unloaded (`library_unload`): its globals live on.
    if self.generator.library() {
      e(builder.build_return(Some(&context.i32_type().const_zero())))?;
      return self.library_unload();
    }
    self.report_at_end()?;
    e(builder.build_return(Some(&context.i32_type().const_zero())))?;
    Ok(())
  }

  /// A library's `ds_library_unload`, which the loader runs as it unloads it: the memory
  /// report, when it's on, as at the end of a program's `main`.
  fn library_unload(&self) -> Result<(), String> {
    let (context, builder) = (self.context, self.builder);
    if self
      .module
      .get_function(crate::llvm::runtime::REPORT)
      .is_none()
    {
      return Ok(());
    }
    let unload = self.module.add_function(
      crate::llvm::module::LIBRARY_UNLOAD,
      context.void_type().fn_type(&[], false),
      Some(inkwell::module::Linkage::Internal),
    );
    builder.position_at_end(context.append_basic_block(unload, "entry"));
    self.report_at_end()?;
    e(builder.build_return(None))?;
    Ok(())
  }

  /// With the memory report on: release the globals and what C kept, then report.
  fn report_at_end(&self) -> Result<(), String> {
    let (context, builder) = (self.context, self.builder);
    if let Some(report) = self.module.get_function(crate::llvm::runtime::REPORT) {
      for (name, (ptr, kind)) in self.globals_in_order() {
        if let Some(drop) = self.rc().drop(kind)? {
          let ty = self.generator.kind_type(kind, context);
          let v = e(builder.build_load(ty, ptr, name))?;
          e(builder.build_call(drop, &[v.into()], ""))?;
        }
      }
      // What C kept (a callback's captures) is let go, as it would be if C let go of it.
      if let Some(release) = self.module.get_function("ds_ffi_keep").map(|_| {
        self
          .module
          .get_function("ds_ffi_release_kept")
          .unwrap_or_else(|| {
            self.module.add_function(
              "ds_ffi_release_kept",
              context.void_type().fn_type(&[], false),
              None,
            )
          })
      }) {
        e(builder.build_call(release, &[], ""))?;
      }
      e(builder.build_call(report, &[], ""))?;
    }
    Ok(())
  }

  /// The source name `name` is `v` from here on (`Op::DebugBind`): `v` is stored in the
  /// variable's stack slot, made the first time and declared to debuggers as the variable.
  /// A value the function no longer has (a constant nothing else read) is left out.
  fn bind(
    &self,
    func: &Function,
    bound: &BoundVar<'_, 'ctx>,
    slots: &mut HashMap<(String, Kind), PointerValue<'ctx>>,
    name: &str,
    v: Var,
    values: &HashMap<Var, BasicValueEnum<'ctx>>,
  ) -> Result<(), String> {
    let Some(value) = values.get(&v) else {
      return Ok(());
    };
    let kind = func.kind(v);
    let ty = self.generator.kind_type(kind, self.context);
    if holds_nothing(ty) {
      return Ok(());
    }
    let key = (name.to_string(), kind);
    let slot = match slots.get(&key) {
      Some(slot) => *slot,
      None => {
        // In the entry block, as every stack slot is.
        let entry = bound
          .llvm
          .get_first_basic_block()
          .expect("a function being emitted has blocks");
        let at_entry = self.context.create_builder();
        match entry.get_first_instruction() {
          Some(first) => at_entry.position_before(&first),
          None => at_entry.position_at_end(entry),
        }
        let slot = e(at_entry.build_alloca(ty, name))?;
        // A parameter, under its own name: another name for it is a variable of its own.
        let parameter = func
          .params
          .iter()
          .position(|p| *p == v && func.vars[v.0 as usize].name.as_deref() == Some(name))
          .map(|i| i as u32 + 1);
        let variable = bound.debug.variable(
          self.generator,
          self.context,
          bound.function,
          crate::llvm::debug::Variable {
            name,
            kind,
            parameter,
            at: bound.place,
          },
        );
        let location = bound
          .debug
          .location(self.context, bound.function, bound.place);
        let block = self
          .builder
          .get_insert_block()
          .expect("builder is positioned");
        bound.debug.declare(slot, variable, location, block);
        slots.insert(key, slot);
        slot
      }
    };
    // Without a location, as clang's stores of parameters are: a breakpoint at the
    // function, which LLVM puts after its first instructions without one, is then after
    // the parameters are stored.
    let at = self.builder.get_current_debug_location();
    self.builder.unset_current_debug_location();
    e(self.builder.build_store(slot, *value))?;
    if let Some(at) = at {
      self.builder.set_current_debug_location(at);
    }
    Ok(())
  }

  /// `main` for a top level that awaits: start `top` (the top level, a coroutine), let go
  /// of its task, and finish as `main` does.
  fn main_starting(
    &self,
    top: FunctionValue<'ctx>,
    top_mir: &Function,
    main: FunctionValue<'ctx>,
  ) -> Result<(), String> {
    let builder = self.builder;
    builder.position_at_end(self.context.append_basic_block(main, "entry"));
    self.keep_arguments(main)?;
    let task = e(builder.build_call(top, &[], "top"))?;
    let task = match task.try_as_basic_value() {
      ValueKind::Basic(v) => v,
      _ => return Err("LLVM backend: the top level gave no task".to_string()),
    };
    let task_kind = Kind::Task(self.generator.intern_task(top_mir.ret));
    if let Some(drop) = self.rc().drop(task_kind)? {
      e(builder.build_call(drop, &[task.into()], ""))?;
    }
    self.finish_main()
  }

  fn rc(&self) -> crate::llvm::rc::Rc<'_, 'ctx> {
    crate::llvm::rc::Rc {
      generator: self.generator,
      context: self.context,
      module: self.module,
    }
  }

  /// A `thread` module operation (`llvm::threads`).
  fn thread_op(
    &self,
    func: &Function,
    op: &super::ThreadOp,
    args: &[Var],
    dest_kind: impl Fn() -> Result<Kind, String>,
    values: &HashMap<Var, BasicValueEnum<'ctx>>,
  ) -> Result<Option<BasicValueEnum<'ctx>>, String> {
    use super::ThreadOp;
    let (context, module, builder) = (self.context, self.module, self.builder);
    let rc = self.rc();
    let (i64_t, f64_t, ptr_t) = (
      context.i64_type(),
      context.f64_type(),
      context.ptr_type(AddressSpace::default()),
    );
    let libc = |name: &str, ty: inkwell::types::FunctionType<'ctx>| rc.thread_runtime(name, ty);
    let returned = |site: inkwell::values::CallSiteValue<'ctx>| match site.try_as_basic_value() {
      ValueKind::Basic(v) => Ok(v),
      _ => Err("LLVM backend: a thread runtime call gave no value".to_string()),
    };
    Ok(match op {
      ThreadOp::Processors => {
        let count = libc(crate::llvm::threads::PROCESSORS, i64_t.fn_type(&[], false));
        let n = returned(e(builder.build_call(count, &[], "processors"))?)?;
        Some(e(builder.build_signed_int_to_float(n.into_int_value(), f64_t, "processors"))?.into())
      }
      ThreadOp::Start(entry, apart) => {
        let task_kind = dest_kind()?;
        let net = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        let task = net.new_task(builder, task_kind)?;
        let work = values[&args[0]];
        let work_ty = work.get_type();
        // What the function captured, in a block of its own the thread takes (and frees).
        let boxed = if work_ty.into_struct_type().count_fields() == 0 {
          ptr_t.const_null()
        } else {
          let size = work_ty
            .size_of()
            .ok_or("LLVM backend: a function value has no size")?;
          let malloc = libc("malloc", ptr_t.fn_type(&[i64_t.into()], false));
          let p =
            returned(e(builder.build_call(malloc, &[size.into()], "work"))?)?.into_pointer_value();
          e(builder.build_store(p, work))?;
          p
        };
        let entry = self
          .functions
          .get(entry)
          .ok_or_else(|| format!("LLVM backend: a thread's entry `{}` isn't defined", entry))?;
        let finish = rc.thread_finish(task_kind)?;
        crate::llvm::runtime::share_pool(context, self.module)?;
        let start = libc(
          crate::llvm::threads::START,
          context.void_type().fn_type(
            &[
              ptr_t.into(),
              ptr_t.into(),
              ptr_t.into(),
              ptr_t.into(),
              i64_t.into(),
            ],
            false,
          ),
        );
        e(builder.build_call(
          start,
          &[
            task.into(),
            entry.as_global_value().as_pointer_value().into(),
            finish.as_global_value().as_pointer_value().into(),
            boxed.into(),
            i64_t.const_int(*apart as u64, false).into(),
          ],
          "",
        ))?;
        Some(task.into())
      }
      ThreadOp::Take => {
        let kind = dest_kind()?;
        let ty = self.generator.kind_type(kind, context);
        if ty.into_struct_type().count_fields() == 0 {
          Some(ty.into_struct_type().get_undef().into())
        } else {
          let p = e(builder.build_int_to_ptr(values[&args[0]].into_int_value(), ptr_t, "work"))?;
          let v = e(builder.build_load(ty, p, "taken"))?;
          let free = libc("free", context.void_type().fn_type(&[ptr_t.into()], false));
          e(builder.build_call(free, &[p.into()], ""))?;
          Some(v)
        }
      }
      ThreadOp::Loop => {
        let tasks = Tasks { context, module };
        // (Its own task first, as it's an error if nothing's left that could end that.)
        if let Some(task) = args.first() {
          e(builder.build_call(tasks.run_until()?, &[values[task].into()], ""))?;
        }
        e(builder.build_call(tasks.run()?, &[], ""))?;
        None
      }
      ThreadOp::Ended => {
        let task = values[&args[0]].into_pointer_value();
        let state = e(builder.build_load(i64_t, task, "state"))?.into_int_value();
        let done = i64_t.const_int(1, false);
        Some(e(builder.build_int_compare(inkwell::IntPredicate::EQ, state, done, "ended"))?.into())
      }
      ThreadOp::Stopping => {
        let name = crate::llvm::threads::STOPPING;
        let stopping = libc(name, i64_t.fn_type(&[f64_t.into()], false));
        let n = returned(e(builder.build_call(
          stopping,
          &[values[&args[0]].into()],
          "stopping",
        ))?)?;
        Some(
          e(builder.build_int_compare(
            inkwell::IntPredicate::NE,
            n.into_int_value(),
            i64_t.const_zero(),
            "stopping",
          ))?
          .into(),
        )
      }
      ThreadOp::Done => {
        let done = rc.thread_done(func.kind(args[1]))?;
        e(builder.build_call(
          done,
          &[values[&args[0]].into(), values[&args[1]].into()],
          "",
        ))?;
        None
      }
    })
  }

  /// The globals, in a stable order (by name).
  fn globals_in_order(&self) -> Vec<(&str, (PointerValue<'ctx>, Kind))> {
    let mut globals: Vec<_> = self
      .globals
      .iter()
      .map(|(name, slot)| (name.as_str(), *slot))
      .collect();
    globals.sort_by(|a, b| a.0.cmp(b.0));
    globals
  }

  /// `print(value)` for a number, boolean or string, each followed by a newline.
  fn print(&self, kind: Kind, value: BasicValueEnum<'ctx>) -> Result<(), String> {
    let builder = self.builder;
    // `dprintf(1, …)`, declared with the number `print` (`stdlib::add_print_implementation`
    // says why it isn't `printf`).
    let print_line = |text: BasicValueEnum<'ctx>| -> Result<(), String> {
      let dprintf = self.module.get_function("dprintf").ok_or_else(|| {
        "LLVM backend: dprintf not declared (include print in externals)".to_string()
      })?;
      let fmt =
        crate::llvm::strings::c_string(self.module, "print_s_fmt", "%s\n")?.as_pointer_value();
      let stdout_fd = self.context.i32_type().const_int(1, false);
      e(builder.build_call(dprintf, &[stdout_fd.into(), fmt.into(), text.into()], ""))?;
      Ok(())
    };
    match kind {
      // Numbers print like JavaScript (`3`, `0.5`), which the stdlib's print does.
      Kind::Number => {
        let print = self
          .externals
          .get("print")
          .copied()
          .ok_or_else(|| "LLVM backend: print builtin missing".to_string())?;
        e(builder.build_call(print, &[value.into()], ""))?;
      }
      Kind::Str => {
        let write_text = self.rc().write_text()?;
        let stdout_fd = self.context.i32_type().const_int(1, false);
        let line = self.context.bool_type().const_all_ones();
        e(builder.build_call(
          write_text,
          &[stdout_fd.into(), value.into(), line.into()],
          "",
        ))?;
      }
      // An integer, in full: `%lld` or `%llu` of it widened to 64 bits.
      Kind::Num(t) if t.is_int() => {
        let dprintf = self.module.get_function("dprintf").ok_or_else(|| {
          "LLVM backend: dprintf not declared (include print in externals)".to_string()
        })?;
        let (name, fmt) = if t.is_signed() {
          ("print_lld_fmt", "%lld\n")
        } else {
          ("print_llu_fmt", "%llu\n")
        };
        let fmt = crate::llvm::strings::c_string(self.module, name, fmt)?.as_pointer_value();
        let i64_t = self.context.i64_type();
        let n = value.into_int_value();
        let wide = if t.is_signed() {
          e(builder.build_int_s_extend_or_bit_cast(n, i64_t, "wide"))?
        } else {
          e(builder.build_int_z_extend_or_bit_cast(n, i64_t, "wide"))?
        };
        let stdout_fd = self.context.i32_type().const_int(1, false);
        e(builder.build_call(dprintf, &[stdout_fd.into(), fmt.into(), wide.into()], ""))?;
      }
      Kind::Bool => {
        let true_str = crate::llvm::strings::c_string(self.module, "bool_true", "true")?;
        let false_str = crate::llvm::strings::c_string(self.module, "bool_false", "false")?;
        let text = e(builder.build_select(
          value.into_int_value(),
          true_str.as_pointer_value(),
          false_str.as_pointer_value(),
          "bool_str",
        ))?;
        print_line(text)?;
      }
      _ => {
        return Err("LLVM backend: print expects a number, boolean or string argument".to_string())
      }
    }
    Ok(())
  }

  /// `os`'s write of a number, boolean or string, as `print` writes it, to the file descriptor
  /// `fd` (a double), then a newline if `line`. Straight to it, as `print` is, so nothing is
  /// kept back: a prompt without a newline is on the screen at once.
  fn write(
    &self,
    kind: Kind,
    value: BasicValueEnum<'ctx>,
    fd: BasicValueEnum<'ctx>,
    line: BasicValueEnum<'ctx>,
  ) -> Result<(), String> {
    let builder = self.builder;
    let i32_t = self.context.i32_type();
    let fd = e(builder.build_float_to_signed_int(fd.into_float_value(), i32_t, "fd"))?;
    let with_line =
      crate::llvm::strings::c_string(self.module, "print_s_fmt", "%s\n")?.as_pointer_value();
    let alone =
      crate::llvm::strings::c_string(self.module, "write_s_fmt", "%s")?.as_pointer_value();
    let fmt = e(builder.build_select(line.into_int_value(), with_line, alone, "fmt"))?;
    let text = match kind {
      Kind::Number => {
        let write = crate::stdlib::write_number_function(self.context, self.module)?;
        e(builder.build_call(write, &[value.into(), fd.into(), fmt.into()], ""))?;
        return Ok(());
      }
      Kind::Str => {
        let write_text = self.rc().write_text()?;
        e(builder.build_call(write_text, &[fd.into(), value.into(), line.into()], ""))?;
        return Ok(());
      }
      Kind::Bool => {
        let true_str = crate::llvm::strings::c_string(self.module, "bool_true", "true")?;
        let false_str = crate::llvm::strings::c_string(self.module, "bool_false", "false")?;
        e(builder.build_select(
          value.into_int_value(),
          true_str.as_pointer_value(),
          false_str.as_pointer_value(),
          "bool_str",
        ))?
      }
      _ => {
        return Err("LLVM backend: `os` writes a number, boolean or string".to_string());
      }
    };
    let dprintf = self.module.get_function("dprintf").ok_or_else(|| {
      "LLVM backend: dprintf not declared (include print in externals)".to_string()
    })?;
    e(builder.build_call(dprintf, &[fd.into(), fmt.into(), text.into()], ""))?;
    Ok(())
  }

  /// `v`, as LLVM must take it to be anything: an instruction written by hand, which there's none
  /// of, is said to give it and to change any memory. A whole number of 32 or 64 bits or a pointer
  /// goes through a register, and anything else through the stack.
  fn hidden(&self, v: BasicValueEnum<'ctx>) -> Result<BasicValueEnum<'ctx>, String> {
    let (context, builder) = (self.context, self.builder);
    let ty = v.get_type();
    let in_register = match ty {
      BasicTypeEnum::IntType(t) => matches!(t.get_bit_width(), 32 | 64),
      BasicTypeEnum::PointerType(_) => true,
      _ => false,
    };
    if in_register {
      let asm_t = ty.fn_type(&[ty.into()], false);
      let how = "=r,0,~{memory}".to_string();
      let asm = context.create_inline_asm(asm_t, String::new(), how, true, false, None, false);
      let site = e(builder.build_indirect_call(asm_t, asm, &[v.into()], "hidden"))?;
      return match site.try_as_basic_value() {
        ValueKind::Basic(same) => Ok(same),
        _ => Err("MIR: hidden gave no value".to_string()),
      };
    }
    let slot = self.rc().slot(builder, ty)?;
    e(builder.build_store(slot, v))?;
    let asm_t = context
      .void_type()
      .fn_type(&[slot.get_type().into()], false);
    let how = "r,~{memory}".to_string();
    let asm = context.create_inline_asm(asm_t, String::new(), how, true, false, None, false);
    e(builder.build_indirect_call(asm_t, asm, &[slot.into()], ""))?;
    e(builder.build_load(ty, slot, "hidden"))
  }

  /// `n` as a constant of the number kind `kind`.
  fn num_const(&self, kind: Kind, n: tycheck::typed_hir::Num) -> BasicValueEnum<'ctx> {
    use tycheck::typed_hir::Num;
    match (kind, n) {
      (Kind::Num(t), Num::Int(i)) if t.is_int() => {
        crate::llvm::kinds::int_type(self.context, t.bits())
          .const_int(i as u64, false)
          .into()
      }
      (Kind::Num(t), n) => self
        .generator
        .kind_type(Kind::Num(t), self.context)
        .into_float_type()
        .const_float(n.as_f64())
        .into(),
      (_, n) => self.context.f64_type().const_float(n.as_f64()).into(),
    }
  }

  /// Whether `a <op> b` on integers of kind `kind` means what it says (see `Op::ArithOk`).
  fn arith_ok(
    &self,
    kind: Kind,
    op: ArithOp,
    a: BasicValueEnum<'ctx>,
    b: BasicValueEnum<'ctx>,
  ) -> Result<inkwell::values::IntValue<'ctx>, String> {
    let (context, builder) = (self.context, self.builder);
    let Kind::Num(t) = kind else {
      return Ok(context.bool_type().const_int(1, false));
    };
    if !t.is_int() {
      return Ok(context.bool_type().const_int(1, false));
    }
    let (a, b) = (a.into_int_value(), b.into_int_value());
    let int_t = a.get_type();
    let signed = t.is_signed();
    match op {
      ArithOp::Add | ArithOp::Sub | ArithOp::Mul => {
        let name = format!(
          "llvm.{}{}.with.overflow",
          if signed { "s" } else { "u" },
          match op {
            ArithOp::Add => "add",
            ArithOp::Sub => "sub",
            _ => "mul",
          }
        );
        let decl = tasks::intrinsic(self.module, &name, &[int_t.into()])?;
        let site = e(builder.build_call(decl, &[a.into(), b.into()], ""))?;
        let pair = match site.try_as_basic_value() {
          ValueKind::Basic(v) => v.into_struct_value(),
          _ => return Err(format!("{} gave nothing", name)),
        };
        let over = e(builder.build_extract_value(pair, 1, "overflowed"))?.into_int_value();
        Ok(e(builder.build_not(over, "fits"))?)
      }
      ArithOp::Div | ArithOp::Rem => {
        let nonzero = e(builder.build_int_compare(IntPredicate::NE, b, int_t.const_zero(), ""))?;
        if !signed || matches!(op, ArithOp::Rem) {
          return Ok(nonzero);
        }
        // The smallest value over -1 doesn't fit (and LLVM's `sdiv` and `srem` of it
        // aren't defined).
        let min = int_t.const_int(1u64 << (t.bits() - 1), false);
        let is_min = e(builder.build_int_compare(IntPredicate::EQ, a, min, ""))?;
        let minus_one =
          e(builder.build_int_compare(IntPredicate::EQ, b, int_t.const_all_ones(), ""))?;
        let both = e(builder.build_and(is_min, minus_one, ""))?;
        let not_both = e(builder.build_not(both, ""))?;
        Ok(e(builder.build_and(nonzero, not_both, ""))?)
      }
      // Checked before, in the amount's own kind.
      ArithOp::And | ArithOp::Or | ArithOp::Xor | ArithOp::Shl | ArithOp::Shr => {
        Ok(context.bool_type().const_int(1, false))
      }
    }
  }

  /// `v`, a number of kind `from`, as one of kind `to`, as `as` makes it.
  /// [`Op::BitCast`]: `v`'s bits as the kind `to`, a float's NaN as the quiet one.
  fn bit_cast(&self, v: BasicValueEnum<'ctx>, to: Kind) -> Result<BasicValueEnum<'ctx>, String> {
    let builder = self.builder;
    let to_type = self.generator.kind_type(to, self.context);
    let cast = e(builder.build_bit_cast(v, to_type, ""))?;
    if !v.is_float_value() {
      return Ok(cast);
    }
    let x = v.into_float_value();
    let is_nan = e(builder.build_float_compare(FloatPredicate::UNO, x, x, ""))?;
    let it = to_type.into_int_type();
    let quiet = match it.get_bit_width() {
      16 if x.get_type() == self.context.bf16_type() => it.const_int(0x7fc0, false),
      16 => it.const_int(0x7e00, false),
      32 => it.const_int(0x7fc0_0000, false),
      _ => it.const_int(0x7ff8_0000_0000_0000, false),
    };
    e(builder.build_select(is_nan, quiet, cast.into_int_value(), ""))
  }

  fn convert(
    &self,
    v: BasicValueEnum<'ctx>,
    from: Kind,
    to: Kind,
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let (context, builder) = (self.context, self.builder);
    // An `int` (a length or index) converts as the `i64` it is.
    let from_ty = match from {
      Kind::Int => Some(tycheck::typed_hir::NumTy::I64),
      _ => from.num_ty(),
    };
    let to_ty = match to {
      Kind::Int => Some(tycheck::typed_hir::NumTy::I64),
      _ => to.num_ty(),
    };
    let (Some(f), Some(t)) = (from_ty, to_ty) else {
      return Err(format!("MIR: converting {} to {}", from, to));
    };
    if from == to {
      return Ok(v);
    }
    let to_type = self.generator.kind_type(to, context);
    Ok(match (f.is_int(), t.is_int()) {
      // `f16` and `bf16`, alike in width: through an `f32`, which holds either exactly.
      (false, false) if t.bits() == f.bits() => {
        let wide = e(builder.build_float_ext(v.into_float_value(), context.f32_type(), ""))?;
        e(builder.build_float_trunc(wide, to_type.into_float_type(), ""))?.into()
      }
      (false, false) => {
        let ft = to_type.into_float_type();
        if t.bits() > f.bits() {
          e(builder.build_float_ext(v.into_float_value(), ft, ""))?.into()
        } else {
          e(builder.build_float_trunc(v.into_float_value(), ft, ""))?.into()
        }
      }
      (true, false) => {
        let ft = to_type.into_float_type();
        if f.is_signed() {
          e(builder.build_signed_int_to_float(v.into_int_value(), ft, ""))?.into()
        } else {
          e(builder.build_unsigned_int_to_float(v.into_int_value(), ft, ""))?.into()
        }
      }
      (false, true) => {
        // Saturating, with `NaN` as 0: as Rust's `as`.
        let name = if t.is_signed() {
          "llvm.fptosi.sat"
        } else {
          "llvm.fptoui.sat"
        };
        let decl = tasks::intrinsic(self.module, name, &[to_type, v.get_type()])?;
        let site = e(builder.build_call(decl, &[v.into()], ""))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => v,
          _ => return Err(format!("{} gave nothing", name)),
        }
      }
      (true, true) => {
        let it = to_type.into_int_type();
        let x = v.into_int_value();
        if t.bits() < f.bits() {
          e(builder.build_int_truncate(x, it, ""))?.into()
        } else if t.bits() == f.bits() {
          x.into()
        } else if f.is_signed() {
          e(builder.build_int_s_extend(x, it, ""))?.into()
        } else {
          e(builder.build_int_z_extend(x, it, ""))?.into()
        }
      }
    })
  }

  /// Where argument `i` of the call that gives `dest` is, to pass it by pointer: where it is already, if it
  /// stays there, or a copy.
  fn pointer_to(
    &self,
    func: &Function,
    values: &HashMap<Var, BasicValueEnum<'ctx>>,
    dest: Option<Var>,
    i: usize,
    arg: Var,
  ) -> Result<PointerValue<'ctx>, String> {
    if self.by_pointer.in_place(&func.name, dest, i) {
      return self.place(func, values, arg);
    }
    let slot = self.given.borrow().get(&(func.kind(arg), i)).copied();
    let slot = match slot {
      Some(slot) => slot,
      None => {
        // In the entry block, as every stack slot is.
        let block = self.builder.get_insert_block();
        let entry = block
          .and_then(|b| b.get_parent())
          .and_then(|f| f.get_first_basic_block())
          .ok_or("MIR: a call outside a function")?;
        let at_entry = self.context.create_builder();
        match entry.get_first_instruction() {
          Some(first) => at_entry.position_before(&first),
          None => at_entry.position_at_end(entry),
        }
        let slot = e(at_entry.build_alloca(values[&arg].get_type(), "given"))?;
        let mut given = self.given.borrow_mut();
        given.insert((func.kind(arg), i), slot);
        slot
      }
    };
    self.in_use(func, slot, "llvm.lifetime.start.p0")?;
    e(self.builder.build_store(slot, values[&arg]))?;
    Ok(slot)
  }

  /// Says that `slot` is used from here on, or no more. A coroutine keeps what it uses after a suspension that
  /// it used before in its frame, which this isn't, as a call that's given it is done with it before either.
  fn in_use(&self, func: &Function, slot: PointerValue<'ctx>, marker: &str) -> Result<(), String> {
    if !func.coroutine {
      return Ok(());
    }
    let ty = self
      .context
      .void_type()
      .fn_type(&[slot.get_type().into()], false);
    let marker = match self.module.get_function(marker) {
      Some(marker) => marker,
      None => self.module.add_function(marker, ty, None),
    };
    e(self.builder.build_call(marker, &[slot.into()], ""))?;
    Ok(())
  }

  /// The address of `v`, which `by_pointer` says is somewhere in memory.
  fn place(
    &self,
    func: &Function,
    values: &HashMap<Var, BasicValueEnum<'ctx>>,
    v: Var,
  ) -> Result<PointerValue<'ctx>, String> {
    let (b, context) = (self.builder, self.context);
    if let Some(i) = func.params.iter().position(|p| *p == v) {
      // (Those before it that hold nothing aren't passed.)
      let before = func.params[..i].iter();
      let passed = before.filter(|p| {
        let ty = self.generator.kind_type(func.kind(**p), context);
        !holds_nothing(ty)
      });
      let llvm = self.functions[&func.name];
      let param = llvm.get_nth_param(passed.count() as u32);
      return Ok(param.expect("declared parameter").into_pointer_value());
    }
    let mut insts = func.blocks.iter().flat_map(|b| &b.insts);
    let op = insts.find(|i| i.dest == Some(v)).map(|i| &i.op);
    match op {
      Some(Op::Unbox(from)) => Ok(values[from].into_pointer_value()),
      Some(Op::ArrayGet(from, i)) => {
        let (data, _) = array::array_parts(b, values[from].into_struct_value())?;
        let ty = self.generator.kind_type(func.kind(v), context);
        array::element_ptr(b, ty, data, values[i].into_int_value())
      }
      Some(Op::Field(from, i)) => {
        let ty = self.generator.kind_type(func.kind(*from), context);
        let from = self.place(func, values, *from)?;
        e(b.build_struct_gep(ty, from, *i as u32, "field"))
      }
      Some(Op::UnionMember(from, _)) => {
        let from = self.place(func, values, *from)?;
        self.generator.member_address(b, context, from)
      }
      _ => Err("MIR: the place of something that isn't anywhere".to_string()),
    }
  }

  fn op(
    &self,
    func: &Function,
    op: &Op,
    dest: Option<Var>,
    values: &HashMap<Var, BasicValueEnum<'ctx>>,
  ) -> Result<Option<BasicValueEnum<'ctx>>, String> {
    let dest_type = || {
      let d = dest.ok_or_else(|| format!("MIR: `{}` without a destination", op))?;
      Ok::<_, String>(self.generator.kind_type(func.kind(d), self.context))
    };
    let dest_kind = || {
      dest
        .map(|d| func.kind(d))
        .ok_or_else(|| format!("MIR: `{}` without a destination", op))
    };
    let elem_type = |array: &Var| match func.kind(*array) {
      Kind::Array(arr) => self
        .generator
        .array_elem(arr)
        .map(|k| self.generator.kind_type(k, self.context)),
      _ => None,
    };
    let (context, module, builder) = (self.context, self.module, self.builder);
    let (global_ptrs, externals) = (self.globals, self.externals);
    let f = |v: &Var| values[v].into_float_value();
    let value = |v: &Var| values[v];
    let call = |callee: FunctionValue<'ctx>, args: &[BasicMetadataValueEnum<'ctx>]| {
      let site = e(builder.build_call(callee, args, ""))?;
      match site.try_as_basic_value() {
        ValueKind::Basic(bv) => Ok(Some(bv)),
        _ => Err(format!(
          "LLVM backend: `{}` returned no value",
          callee.get_name().to_string_lossy()
        )),
      }
    };
    let external = |name: &str| {
      externals
        .get(name)
        .copied()
        .ok_or_else(|| format!("LLVM backend: {} builtin missing", name))
    };

    Ok(match op {
      // (Emitted by `function`, which knows the function's debug info.)
      Op::DebugBind(..) => None,
      Op::Number(n) => Some(context.f64_type().const_float(*n).into()),
      Op::Bool(v) => Some(context.bool_type().const_int(u64::from(*v), false).into()),
      Op::Int(n) => Some(context.i64_type().const_int(*n as u64, true).into()),
      Op::Str(s) => Some(strings::string_literal(context, module, builder, s)?.into()),
      Op::Bytes(bytes) => Some(strings::bytes_literal(context, module, builder, bytes)?.into()),
      Op::BytesLen(v) => {
        let site = e(builder.build_call(self.rc().str_len()?, &[value(v).into()], "bytes_len"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: ds_str_len returned no value".to_string()),
        }
      }
      Op::ByteAt(v, i) => {
        let i8_t = context.i8_type();
        let at = unsafe {
          e(builder.build_gep(
            i8_t,
            value(v).into_pointer_value(),
            &[value(i).into_int_value()],
            "byte_ptr",
          ))?
        };
        Some(e(builder.build_load(i8_t, at, "byte"))?)
      }
      Op::WordAt { bytes, at, ty, big } => {
        let (rc, bytes) = (self.rc(), value(bytes).into_pointer_value());
        let word = rc.word_at(builder, bytes, value(at).into_int_value(), *ty, *big)?;
        Some(word.into())
      }
      Op::NumConst(n) => Some(self.num_const(dest_kind()?, *n)),
      Op::Arith(a, l, r) => Some(match func.kind(*l) {
        Kind::Num(t) if t.is_int() => {
          let (l, r) = (values[l].into_int_value(), values[r].into_int_value());
          let signed = t.is_signed();
          e(match a {
            ArithOp::Add => builder.build_int_add(l, r, ""),
            ArithOp::Sub => builder.build_int_sub(l, r, ""),
            ArithOp::Mul => builder.build_int_mul(l, r, ""),
            ArithOp::Div if signed => builder.build_int_signed_div(l, r, ""),
            ArithOp::Div => builder.build_int_unsigned_div(l, r, ""),
            // `x % -1` is 0, as `x % 1` is: LLVM's of the smallest value isn't defined.
            ArithOp::Rem if signed => {
              let minus_one =
                builder.build_int_compare(IntPredicate::EQ, r, r.get_type().const_all_ones(), "");
              let one = r.get_type().const_int(1, false);
              let r = builder
                .build_select(e(minus_one)?, one, r, "")
                .map(|v| v.into_int_value());
              builder.build_int_signed_rem(l, e(r)?, "")
            }
            ArithOp::Rem => builder.build_int_unsigned_rem(l, r, ""),
            ArithOp::And => builder.build_and(l, r, ""),
            ArithOp::Or => builder.build_or(l, r, ""),
            ArithOp::Xor => builder.build_xor(l, r, ""),
            ArithOp::Shl => builder.build_left_shift(l, r, ""),
            // Arithmetic (keeping the sign) for a signed type, logical for an unsigned one.
            ArithOp::Shr => builder.build_right_shift(l, r, signed, ""),
          })?
          .into()
        }
        _ => e(match a {
          ArithOp::Add => builder.build_float_add(f(l), f(r), ""),
          ArithOp::Sub => builder.build_float_sub(f(l), f(r), ""),
          ArithOp::Mul => builder.build_float_mul(f(l), f(r), ""),
          ArithOp::Div => builder.build_float_div(f(l), f(r), ""),
          ArithOp::Rem => builder.build_float_rem(f(l), f(r), ""),
          op => {
            return Err(format!(
              "`{}` on {}, which isn't an integer",
              op,
              func.kind(*l)
            ))
          }
        })?
        .into(),
      }),
      Op::ArithOk(a, l, r) => Some(
        self
          .arith_ok(func.kind(*l), *a, values[l], values[r])?
          .into(),
      ),
      Op::Convert(v) => Some(self.convert(values[v], func.kind(*v), dest_kind()?)?),
      Op::BitCast(v) => Some(self.bit_cast(values[v], dest_kind()?)?),
      Op::Neg(v) => Some(match func.kind(*v) {
        Kind::Num(t) if t.is_int() => {
          let x = values[v].into_int_value();
          e(builder.build_int_sub(x.get_type().const_zero(), x, ""))?.into()
        }
        _ => e(builder.build_float_neg(f(v), ""))?.into(),
      }),
      Op::Opaque(v) => {
        // An instruction written by hand, which there's none of. (Those take registers of 32 bits or 64.)
        let x = values[v].into_int_value();
        let int_t = x.get_type();
        let held = if int_t.get_bit_width() > 32 {
          context.i64_type()
        } else {
          context.i32_type()
        };
        let x = e(builder.build_int_z_extend_or_bit_cast(x, held, ""))?;
        let asm_t = held.fn_type(&[held.into()], false);
        let asm = context.create_inline_asm(
          asm_t,
          String::new(),
          "=r,0".into(),
          false,
          false,
          None,
          false,
        );
        let site = e(builder.build_indirect_call(asm_t, asm, &[x.into()], ""))?;
        let inkwell::values::ValueKind::Basic(same) = site.try_as_basic_value() else {
          return Err("MIR: opaque gave no number".to_string());
        };
        let same = same.into_int_value();
        Some(e(builder.build_int_truncate_or_bit_cast(same, int_t, ""))?.into())
      }
      Op::Hidden(v) => Some(self.hidden(value(v))?),
      Op::TopBit(v) => {
        let x = values[v].into_int_value();
        let (int_t, bits) = (x.get_type(), x.get_type().get_bit_width());
        let name = format!("llvm.ctlz.i{}", bits);
        let decl = tasks::intrinsic(module, &name, &[int_t.into()])?;
        // (It isn't 0, so what that gives needn't be anything.)
        let any = context.bool_type().const_int(1, false);
        let call = e(builder.build_call(decl, &[x.into(), any.into()], ""))?;
        let inkwell::values::ValueKind::Basic(above) = call.try_as_basic_value() else {
          return Err(format!("{} gave no number", name));
        };
        let last = int_t.const_int(u64::from(bits - 1), false);
        Some(e(builder.build_int_sub(last, above.into_int_value(), ""))?.into())
      }
      Op::NumberIntrinsic(name, args) => {
        let decl = match *name {
          crate::llvm::exp::NAME => self.rc().exp_f32()?,
          name if name.starts_with("llvm.") => {
            tasks::intrinsic(module, name, &[context.f64_type().into()])?
          }
          name => c_math(context, module, name, args.len()),
        };
        let args: Vec<_> = args.iter().map(|a| f(a).into()).collect();
        let call = e(builder.build_call(decl, &args, ""))?;
        match call.try_as_basic_value() {
          inkwell::values::ValueKind::Basic(v) => Some(v),
          _ => return Err(format!("{} gave no number", name)),
        }
      }
      Op::Choose(c, a, b) => {
        let cond = values[c].into_int_value();
        let chosen = e(builder.build_select(cond, values[a], values[b], ""))?;
        // Or LLVM may make a branch of it. (One of booleans is whether two things are both so.)
        if let (true, Some(select)) = (
          func.kind(*a) != Kind::Bool,
          inkwell::values::BasicValue::as_instruction_value(&chosen),
        ) {
          let kind = context.get_kind_id("unpredictable");
          let _ = select.set_metadata(context.metadata_node(&[]), kind);
        }
        Some(chosen)
      }
      Op::Not(v) => Some(e(builder.build_not(values[v].into_int_value(), ""))?.into()),
      Op::Compare(c, l, r) => match func.kind(*l) {
        Kind::Num(t) if t.is_int() => {
          let signed = t.is_signed();
          let pred = match c {
            CmpOp::Eq => IntPredicate::EQ,
            CmpOp::Ne => IntPredicate::NE,
            CmpOp::Lt if signed => IntPredicate::SLT,
            CmpOp::Lt => IntPredicate::ULT,
            CmpOp::Le if signed => IntPredicate::SLE,
            CmpOp::Le => IntPredicate::ULE,
            CmpOp::Gt if signed => IntPredicate::SGT,
            CmpOp::Gt => IntPredicate::UGT,
            CmpOp::Ge if signed => IntPredicate::SGE,
            CmpOp::Ge => IntPredicate::UGE,
          };
          let (l, r) = (values[l].into_int_value(), values[r].into_int_value());
          Some(e(builder.build_int_compare(pred, l, r, ""))?.into())
        }
        Kind::Number | Kind::Num(_) => {
          let pred = match c {
            CmpOp::Eq => FloatPredicate::OEQ,
            // Unordered: `nan != x` is true, as in JavaScript (only `==` and the orderings
            // are false with a `nan`).
            CmpOp::Ne => FloatPredicate::UNE,
            CmpOp::Lt => FloatPredicate::OLT,
            CmpOp::Le => FloatPredicate::OLE,
            CmpOp::Gt => FloatPredicate::OGT,
            CmpOp::Ge => FloatPredicate::OGE,
          };
          Some(e(builder.build_float_compare(pred, f(l), f(r), ""))?.into())
        }
        Kind::Bool => {
          let pred = match c {
            CmpOp::Eq => IntPredicate::EQ,
            CmpOp::Ne => IntPredicate::NE,
            other => return Err(format!("MIR: `{}` on booleans", other)),
          };
          let (l, r) = (values[l].into_int_value(), values[r].into_int_value());
          Some(e(builder.build_int_compare(pred, l, r, ""))?.into())
        }
        Kind::Str => {
          let (l, r) = (
            values[l].into_pointer_value(),
            values[r].into_pointer_value(),
          );
          Some(strings::compare(&self.rc(), builder, *c, l, r)?.into())
        }
        // In order as strings are.
        Kind::Bytes if !matches!(c, CmpOp::Eq | CmpOp::Ne) => {
          let (l, r) = (
            values[l].into_pointer_value(),
            values[r].into_pointer_value(),
          );
          Some(strings::compare(&self.rc(), builder, *c, l, r)?.into())
        }
        Kind::Bytes => {
          let site = e(builder.build_call(
            self.rc().bytes_equal()?,
            &[value(l).into(), value(r).into()],
            "bytes_eq",
          ))?;
          let ValueKind::Basic(eq) = site.try_as_basic_value() else {
            return Err("MIR: ds_bytes_eq returned no value".to_string());
          };
          match c {
            CmpOp::Ne => Some(e(builder.build_not(eq.into_int_value(), "bytes_ne"))?.into()),
            _ => Some(eq),
          }
        }
        other => return Err(format!("MIR: comparing {}", other)),
      },
      Op::BytesMethod { method, args } => {
        let f = self.rc().bytes_method(*method)?;
        let vals: Vec<_> = args.iter().map(|a| value(a).into()).collect();
        let site = e(builder.build_call(f, &vals, method.name()))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err(format!("MIR: bytes.{} returned no value", method.name())),
        }
      }
      Op::Split(op, args) => {
        let args: Vec<_> = args.iter().map(value).collect();
        Some(self.rc().split_step(builder, *op, &args)?)
      }
      Op::StrMethod { method, args } => {
        let f = self.rc().string_method(*method)?;
        let vals: Vec<_> = args.iter().map(|a| value(a).into()).collect();
        let site = e(builder.build_call(f, &vals, method.name()))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err(format!("MIR: str.{} returned no value", method.name())),
        }
      }
      Op::Equal(l, r) => {
        let eq = self.rc().equal(func.kind(*l))?;
        let site = e(builder.build_call(eq, &[value(l).into(), value(r).into()], "equal"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: equal returned no value".to_string()),
        }
      }
      Op::ArrayOrder(arr, descending) | Op::ArraySorted(arr, descending) => {
        let Kind::Array(of) = func.kind(*arr) else {
          return Err("MIR: an order for something other than an array".to_string());
        };
        let elem = self
          .generator
          .array_elem(of)
          .ok_or("MIR: an order for an array of nothing")?;
        let order = match op {
          Op::ArraySorted(..) => self.rc().array_sorted(elem)?,
          _ => self.rc().array_order(elem)?,
        };
        let args = [value(arr).into(), value(descending).into()];
        let site = e(builder.build_call(order, &args, "order"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: array_order returned no value".to_string()),
        }
      }
      Op::BytesOfNumbers { xs, big } => {
        let elem = match func.kind(*xs) {
          Kind::Array(of) => self.generator.array_elem(of),
          _ => None,
        };
        let ty = elem
          .and_then(|k| k.num_ty())
          .ok_or("MIR: bytes of what isn't numbers")?;
        let f = self.rc().bytes_of_numbers(ty, *big)?;
        match e(builder.build_call(f, &[value(xs).into()], "bytes"))?.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: bytes_of_numbers returned no value".to_string()),
        }
      }
      Op::NumbersOfBytes {
        bytes,
        at,
        count,
        ty,
        big,
      } => {
        let f = self.rc().numbers_of_bytes(*ty, *big)?;
        let args = [value(bytes).into(), value(at).into(), value(count).into()];
        match e(builder.build_call(f, &args, "numbers"))?.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: numbers_of_bytes returned no value".to_string()),
        }
      }
      Op::ArrayDot(a, b) => {
        let Kind::Array(of) = func.kind(*a) else {
          return Err("MIR: a dot product of something other than arrays".to_string());
        };
        let elem = self
          .generator
          .array_elem(of)
          .ok_or("MIR: a dot product of arrays of nothing")?;
        let dot = self.rc().array_dot(elem)?;
        let parts = |xs| array::array_parts(builder, value(xs).into_struct_value());
        let ((a, n), (b, _)) = (parts(a)?, parts(b)?);
        let args = [a.into(), b.into(), n.into()];
        match e(builder.build_call(dot, &args, "dot"))?.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: dot returned no value".to_string()),
        }
      }
      Op::ArrayDotAt {
        a,
        at,
        b,
        from,
        count,
      } => {
        let elem = match func.kind(*a) {
          Kind::Array(of) => self.generator.array_elem(of),
          _ => None,
        };
        let elem = elem.ok_or("MIR: a dot product of something other than numbers")?;
        let dot = self.rc().array_dot(elem)?;
        let ty = self.generator.kind_type(elem, context);
        let place = |xs, i| {
          let (data, _) = array::array_parts(builder, value(xs).into_struct_value())?;
          unsafe { e(builder.build_gep(ty, data, &[value(i).into_int_value()], "part")) }
        };
        let args = [
          place(a, at)?.into(),
          place(b, from)?.into(),
          value(count).into(),
        ];
        match e(builder.build_call(dot, &args, "dot"))?.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: dot returned no value".to_string()),
        }
      }
      Op::ArrayMatmul([xs, ..]) | Op::ArrayLaid([xs, ..]) => {
        let elem = match func.kind(*xs) {
          Kind::Array(of) => self.generator.array_elem(of),
          _ => None,
        };
        let elem = elem.ok_or("MIR: a tensor of something other than numbers")?;
        let (f, vars) = match op {
          Op::ArrayMatmul(vars) => (self.rc().array_matmul(elem)?, &vars[..]),
          Op::ArrayLaid(vars) => (self.rc().array_laid(elem)?, &vars[..]),
          _ => unreachable!(),
        };
        let args: Vec<BasicMetadataValueEnum> = vars.iter().map(|v| value(v).into()).collect();
        match e(builder.build_call(f, &args, "tensor"))?.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: a tensor's function returned no value".to_string()),
        }
      }
      Op::ArrayFetch(xs, at, count) => {
        let elem = match func.kind(*xs) {
          Kind::Array(of) => self.generator.array_elem(of),
          _ => None,
        };
        // (`[]` has nothing to ask for.)
        if let Some(elem) = elem {
          let ty = self.generator.kind_type(elem, context);
          let (data, _) = array::array_parts(builder, value(xs).into_struct_value())?;
          let size = ty.size_of().ok_or("MIR: elements of no size")?;
          let bytes = e(builder.build_int_mul(value(count).into_int_value(), size, "bytes"))?;
          // (Not `inbounds`: it may be a place there's nothing at.)
          let from =
            unsafe { e(builder.build_gep(ty, data, &[value(at).into_int_value()], "from"))? };
          let fetch = self.rc().fetch()?;
          e(builder.build_call(fetch, &[from.into(), bytes.into()], ""))?;
        }
        // (It always is.)
        Some(context.bool_type().const_int(1, false).into())
      }
      Op::ArrayRest(arr, from, trailing) => {
        let rest = self.rc().array_rest(func.kind(*arr))?;
        let site = e(builder.build_call(
          rest,
          &[
            value(arr).into(),
            value(from).into(),
            value(trailing).into(),
          ],
          "rest",
        ))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: array_rest returned no value".to_string()),
        }
      }
      Op::ArrayJoin(l, r) => {
        let join = self
          .rc()
          .join_arrays_into(func.kind(*l), func.kind(*r), dest_kind()?)?;
        let site = e(builder.build_call(join, &[value(l).into(), value(r).into()], "joined"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: array_join returned no value".to_string()),
        }
      }
      Op::NumberToString(v) => {
        let (name, arg): (&str, Vec<BasicMetadataValueEnum>) = match func.kind(*v) {
          Kind::Num(t) if t.is_int() => {
            let x = values[v].into_int_value();
            let wide = if t.is_signed() {
              e(builder.build_int_s_extend_or_bit_cast(x, context.i64_type(), ""))?
            } else {
              e(builder.build_int_z_extend_or_bit_cast(x, context.i64_type(), ""))?
            };
            let unsigned = context
              .bool_type()
              .const_int(u64::from(!t.is_signed()), false);
            (
              crate::stdlib::INT_TO_STRING,
              vec![wide.into(), unsigned.into()],
            )
          }
          Kind::Num(_) => {
            let x = e(builder.build_float_ext(f(v), context.f64_type(), ""))?;
            (crate::stdlib::NUMBER_TO_STRING, vec![x.into()])
          }
          _ => (crate::stdlib::NUMBER_TO_STRING, vec![value(v).into()]),
        };
        let to_string = self
          .module
          .get_function(name)
          .ok_or("MIR: number formatting isn't defined")?;
        let site = e(builder.build_call(to_string, &arg, "text"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: number_to_string returned no value".to_string()),
        }
      }
      Op::Concat(l, r) => {
        // In place when nothing else holds the left string (see `updates`).
        let concat = self.rc().concat()?;
        let site = e(builder.build_call(concat, &[value(l).into(), value(r).into()], "joined"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: concat returned no value".to_string()),
        }
      }
      Op::Call { func: name, args } => {
        let callee = self
          .functions
          .get(name)
          .copied()
          .ok_or_else(|| format!("MIR: call to unknown version {}", name))?;
        let mut given: Vec<BasicMetadataValueEnum> = Vec::new();
        let mut copies = Vec::new();
        for (i, arg) in args.iter().enumerate() {
          if self.by_pointer.param(name, i) {
            let at = self.pointer_to(func, values, dest, i, *arg)?;
            if !self.by_pointer.in_place(&func.name, dest, i) {
              copies.push(at);
            }
            given.push(at.into());
          } else if !holds_nothing(value(arg).get_type()) {
            given.push(value(arg).into());
          }
        }
        let result = call(callee, &given)?;
        for copy in copies {
          self.in_use(func, copy, "llvm.lifetime.end.p0")?;
        }
        result
      }
      Op::Print(v) => {
        self.print(func.kind(*v), value(v))?;
        None
      }
      Op::Write { value: v, fd, line } => {
        self.write(func.kind(*v), value(v), value(fd), value(line))?;
        None
      }
      Op::ReadFile(p) => call(external("file/read")?, &[value(p).into()])?,
      Op::Await(t) => {
        let co = self
          .coroutine
          .borrow()
          .ok_or("MIR: `await` outside a coroutine")?;
        let Kind::Task(id) = func.kind(*t) else {
          return Err("MIR: `await` on something that isn't a task".to_string());
        };
        Some(tasks::emit_await(
          self.generator,
          context,
          module,
          builder,
          &co,
          value(t).into_pointer_value(),
          self.generator.task_result(id),
        )?)
      }
      Op::Suspend(t) => {
        let co = self
          .coroutine
          .borrow()
          .ok_or("MIR: `suspend` outside a coroutine")?;
        let task = value(t).into_pointer_value();
        tasks::emit_suspend(context, module, builder, &co, task)?;
        None
      }
      Op::Stopped(t) => {
        let task = value(t).into_pointer_value();
        Some(Tasks { context, module }.stopped(builder, task)?.into())
      }
      Op::TaskResult(t) => {
        let Kind::Task(id) = func.kind(*t) else {
          return Err("MIR: `task_result` on something that isn't a task".to_string());
        };
        Some(tasks::read_result(
          self.generator,
          context,
          builder,
          value(t).into_pointer_value(),
          self.generator.task_result(id),
        )?)
      }
      Op::Adopt(t) => {
        Tasks { context, module }.adopt(builder, value(t).into_pointer_value())?;
        None
      }
      Op::LetGo(t) => {
        Tasks { context, module }.let_go(builder, value(t).into_pointer_value())?;
        None
      }
      Op::Within { ms, task } => {
        let net = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        let leaf = net.new_task(builder, func.kind(dest.expect("a task")))?;
        Tasks { context, module }.within(
          builder,
          leaf,
          value(ms).into_float_value(),
          value(task).into_pointer_value(),
        )?;
        Some(leaf.into())
      }
      Op::Race => {
        let net = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        let leaf = net.new_task(builder, func.kind(dest.expect("a task")))?;
        Tasks { context, module }.race(builder, leaf)?;
        Some(leaf.into())
      }
      Op::RaceAdd { race, task, index } => {
        Tasks { context, module }.race_add(
          builder,
          value(race).into_pointer_value(),
          value(task).into_pointer_value(),
          value(index).into_float_value(),
        )?;
        None
      }
      Op::AwaitBlocking(t) => {
        let Kind::Task(id) = func.kind(*t) else {
          return Err("MIR: `await` on something that isn't a task".to_string());
        };
        let task = value(t).into_pointer_value();
        let run_until = Tasks { context, module }.run_until()?;
        e(builder.build_call(run_until, &[task.into()], ""))?;
        Tasks { context, module }.lost(builder, task)?;
        Some(tasks::read_result(
          self.generator,
          context,
          builder,
          task,
          self.generator.task_result(id),
        )?)
      }
      Op::ReadFileAsync(p) => Some(
        crate::llvm::io::submit_job(
          self.generator,
          context,
          module,
          builder,
          value(p).into_pointer_value(),
          None,
        )?
        .into(),
      ),
      Op::Net(op, args) => {
        let args: Vec<BasicValueEnum<'ctx>> = args.iter().map(&value).collect();
        Some(
          crate::llvm::net::Net {
            generator: self.generator,
            context,
            module,
          }
          .emit(builder, *op, dest_kind()?, &args)?,
        )
      }
      Op::Foreign { symbol, args, ret } => {
        let args: Vec<(BasicValueEnum<'ctx>, hir::CType, bool)> = args
          .iter()
          .map(|(v, t, slot)| (value(v), *t, *slot))
          .collect();
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        // (Whether it's been emitted yet or not: until then it looks like one that's C's.)
        if self.functions.contains_key(symbol) {
          return Err(crate::llvm::ffi::same_name(symbol));
        }
        crate::llvm::ffi::call(&c, builder, symbol, &args, *ret, None)?
      }
      Op::ForeignThrough {
        address,
        symbol,
        args,
        ret,
      } => {
        let args: Vec<(BasicValueEnum<'ctx>, hir::CType, bool)> = args
          .iter()
          .map(|(v, t, slot)| (value(v), *t, *slot))
          .collect();
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        crate::llvm::ffi::call(&c, builder, symbol, &args, *ret, Some(value(address)))?
      }
      Op::ForeignSlot(t) => {
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::ffi::slot(&c, builder, *t)?)
      }
      Op::ForeignLoad(address, t) => {
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::ffi::load(&c, builder, value(address), *t)?)
      }
      // An `i64` either way.
      Op::SameBits(v) => Some(value(v)),
      Op::CallbackAddress(name) => {
        let f = self
          .functions
          .get(name)
          .copied()
          .ok_or_else(|| format!("MIR: the address of unknown function {}", name))?;
        Some(
          e(builder.build_ptr_to_int(
            f.as_global_value().as_pointer_value(),
            context.i64_type(),
            "callback",
          ))?
          .into(),
        )
      }
      Op::CallbackContext(address, boxed) => {
        let inner = self
          .generator
          .kind_type(self.generator.box_inner(*boxed), context);
        let at = e(builder.build_int_to_ptr(
          value(address).into_int_value(),
          context.ptr_type(inkwell::AddressSpace::default()),
          "context",
        ))?;
        Some(e(builder.build_load(inner, at, "captures"))?)
      }
      Op::KeepCallback(bx) => {
        // Counted once more for C, which keeps it; with the memory report on, released
        // when the program ends, so what it captured isn't counted as live.
        let kind = func.kind(*bx);
        let rc = self.rc();
        let dup = rc
          .dup(kind)?
          .ok_or("MIR: a kept callback's captures that aren't counted")?;
        e(builder.build_call(dup, &[value(bx).into()], ""))?;
        if self.generator.memory_report() {
          let drop = rc
            .drop(kind)?
            .ok_or("MIR: a kept callback's captures that aren't counted")?;
          let ptr_t = context.ptr_type(inkwell::AddressSpace::default());
          let keep = module.get_function("ds_ffi_keep").unwrap_or_else(|| {
            let ty = context
              .void_type()
              .fn_type(&[ptr_t.into(), ptr_t.into()], false);
            module.add_function("ds_ffi_keep", ty, None)
          });
          e(builder.build_call(
            keep,
            &[
              value(bx).into(),
              drop.as_global_value().as_pointer_value().into(),
            ],
            "",
          ))?;
        }
        None
      }
      Op::HandOver(bx) => {
        let kind = func.kind(*bx);
        let dup = self
          .rc()
          .dup(kind)?
          .ok_or("MIR: a handle for C that isn't counted")?;
        e(builder.build_call(dup, &[value(bx).into()], ""))?;
        Some(
          e(builder.build_ptr_to_int(
            value(bx).into_pointer_value(),
            context.i64_type(),
            "handle",
          ))?
          .into(),
        )
      }
      Op::ReleaseHandle(address, boxed) => {
        let drop = self
          .rc()
          .drop(Kind::Boxed(*boxed))?
          .ok_or("MIR: a handle from C that isn't counted")?;
        let at = e(builder.build_int_to_ptr(
          value(address).into_int_value(),
          context.ptr_type(inkwell::AddressSpace::default()),
          "handle",
        ))?;
        e(builder.build_call(drop, &[at.into()], ""))?;
        None
      }
      Op::CMemory { size, align } => {
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::ffi::memory(&c, builder, *size, *align)?)
      }
      Op::CLoad(address, offset, t) => {
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        let at = crate::llvm::ffi::at(&c, builder, value(address), *offset)?;
        Some(crate::llvm::ffi::load(&c, builder, at, *t)?)
      }
      Op::CStore(address, offset, t, v) => {
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        let at = crate::llvm::ffi::at(&c, builder, value(address), *offset)?;
        crate::llvm::ffi::store(&c, builder, at, *t, value(v))?;
        None
      }
      Op::CArrayOut(address, offset, t, n) => {
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        let at = crate::llvm::ffi::at(&c, builder, value(address), *offset)?;
        Some(crate::llvm::ffi::array_out(&c, builder, at, *t, *n)?)
      }
      Op::CArrayIn(address, offset, t, array) => {
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        let at = crate::llvm::ffi::at(&c, builder, value(address), *offset)?;
        crate::llvm::ffi::array_in(&c, builder, at, *t, value(array))?;
        None
      }
      Op::COffset(address, index, size) => {
        let i64_t = context.i64_type();
        let step = builder
          .build_int_mul(
            value(index).into_int_value(),
            i64_t.const_int(*size, false),
            "c_step",
          )
          .map_err(|e| e.to_string())?;
        Some(
          builder
            .build_int_add(value(address).into_int_value(), step, "c_offset")
            .map_err(|e| e.to_string())?
            .into(),
        )
      }
      Op::ForeignText(address) => {
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::ffi::text(&c, builder, value(address))?)
      }
      Op::Sqlite(op, args) => {
        let args: Vec<BasicValueEnum<'ctx>> = args.iter().map(&value).collect();
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::sqlite::emit(&c, builder, *op, &args)?)
      }
      Op::Window(op, args) => {
        let args: Vec<BasicValueEnum<'ctx>> = args.iter().map(&value).collect();
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::window::emit(&c, builder, *op, &args)?)
      }
      Op::Audio(op, args) => {
        let args: Vec<BasicValueEnum<'ctx>> = args.iter().map(&value).collect();
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::audio::emit(&c, builder, *op, &args)?)
      }
      Op::Crypto(op, args) => {
        let args: Vec<BasicValueEnum<'ctx>> = args.iter().map(&value).collect();
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::crypto::emit(&c, builder, *op, &args)?)
      }
      Op::Big(op, args) => {
        let args: Vec<BasicValueEnum<'ctx>> = args.iter().map(&value).collect();
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::big::emit(&c, builder, *op, &args)?)
      }
      Op::Compress(op, args) => {
        let args: Vec<BasicValueEnum<'ctx>> = args.iter().map(&value).collect();
        let c = crate::llvm::net::Net {
          generator: self.generator,
          context,
          module,
        };
        Some(crate::llvm::compress::emit(&c, builder, *op, &args)?)
      }
      Op::WriteFileAsync(p, c) => Some(
        crate::llvm::io::submit_job(
          self.generator,
          context,
          module,
          builder,
          value(p).into_pointer_value(),
          Some(value(c).into_pointer_value()),
        )?
        .into(),
      ),
      Op::WriteFile(p, c) => call(
        external("file/__write")?,
        &[value(p).into(), value(c).into()],
      )?,
      Op::IsNull(v) => {
        Some(e(builder.build_is_null(value(v).into_pointer_value(), "is_null"))?.into())
      }
      Op::FileErrorKind { path, write } => {
        let i32_t = context.i32_type();
        let i64_t = context.i64_type();
        let ptr_t = context.ptr_type(inkwell::AddressSpace::default());
        let access = self.module.get_function("access").unwrap_or_else(|| {
          let f = self.module.add_function(
            "access",
            i32_t.fn_type(&[ptr_t.into(), i32_t.into()], false),
            None,
          );
          f.set_linkage(inkwell::module::Linkage::External);
          f
        });
        let check = |mode: u64, name: &str| -> Result<inkwell::values::IntValue<'ctx>, String> {
          let site = e(builder.build_call(
            access,
            &[value(path).into(), i32_t.const_int(mode, false).into()],
            name,
          ))?;
          let r = match site.try_as_basic_value() {
            inkwell::values::ValueKind::Basic(v) => v.into_int_value(),
            _ => return Err("access gave no value".to_string()),
          };
          e(builder.build_int_compare(inkwell::IntPredicate::NE, r, i32_t.const_zero(), name))
        };
        // F_OK, then W_OK or R_OK.
        let missing = check(0, "missing")?;
        let denied = check(if *write { 2 } else { 4 }, "denied")?;
        let denied_or_other = e(builder.build_select(
          denied,
          i64_t.const_int(1, false),
          i64_t.const_int(2, false),
          "denied_or_other",
        ))?;
        Some(e(builder.build_select(
          missing,
          i64_t.const_zero().into(),
          denied_or_other,
          "file_error_kind",
        ))?)
      }
      Op::LoadGlobal(name) => {
        let (ptr, kind) = global_ptrs
          .get(name)
          .ok_or_else(|| format!("MIR: unknown global {}", name))?;
        let ty = self.generator.kind_type(*kind, context);
        Some(e(builder.build_load(ty, *ptr, name))?)
      }
      Op::StoreGlobal(name, v) => {
        let (ptr, _) = global_ptrs
          .get(name)
          .ok_or_else(|| format!("MIR: unknown global {}", name))?;
        e(builder.build_store(*ptr, value(v)))?;
        None
      }
      Op::ReplaceGlobal(name, v) => {
        let (ptr, kind) = global_ptrs
          .get(name)
          .ok_or_else(|| format!("MIR: unknown global {}", name))?;
        // (Releasing one without a value yet, all zeros, does nothing.)
        let before = e(builder.build_load(self.generator.kind_type(*kind, context), *ptr, name))?;
        e(builder.build_store(*ptr, value(v)))?;
        if let Some(drop) = self.rc().drop(*kind)? {
          e(builder.build_call(drop, &[before.into()], ""))?;
        }
        None
      }
      Op::IntAdd(a, b) => Some(
        e(builder.build_int_add(values[a].into_int_value(), values[b].into_int_value(), ""))?
          .into(),
      ),
      Op::IntSub(a, b) => Some(
        e(builder.build_int_sub(values[a].into_int_value(), values[b].into_int_value(), ""))?
          .into(),
      ),
      Op::IntLt(a, b) => Some(
        e(builder.build_int_compare(
          IntPredicate::SLT,
          values[a].into_int_value(),
          values[b].into_int_value(),
          "",
        ))?
        .into(),
      ),
      // One unsigned comparison: a negative index is a huge one.
      Op::IntWithin(a, b) => Some(
        e(builder.build_int_compare(
          IntPredicate::ULT,
          values[a].into_int_value(),
          values[b].into_int_value(),
          "",
        ))?
        .into(),
      ),
      Op::IntToNumber(v) => Some(
        e(builder.build_signed_int_to_float(values[v].into_int_value(), context.f64_type(), ""))?
          .into(),
      ),
      Op::NumberToInt(v) => Some(
        e(builder.build_float_to_signed_int(values[v].into_float_value(), context.i64_type(), ""))?
          .into(),
      ),
      Op::Zero => Some(dest_type()?.const_zero()),
      Op::HasWide(wide) => {
        Some(crate::llvm::cpu::has_wide(context, module, builder, *wide)?.into())
      }
      Op::IntEq(a, b) => Some(
        e(builder.build_int_compare(
          IntPredicate::EQ,
          values[a].into_int_value(),
          values[b].into_int_value(),
          "",
        ))?
        .into(),
      ),
      // The tag, then the member's slot; the other slots stay zero.
      Op::MakeUnion {
        member, value: v, ..
      } => {
        let kind = func.kind(dest.ok_or("MIR: a union no one has")?);
        Some(
          self
            .generator
            .put_member(builder, context, kind, *member, value(v))?
            .into(),
        )
      }
      Op::MakeBox { boxed, value: v } => {
        // A counted block the size of the struct value, holding it.
        let inner = self
          .generator
          .kind_type(self.generator.box_inner(*boxed), context);
        let size = inner.size_of().ok_or("MIR: a box's value has no size")?;
        let zero = context.i64_type().const_zero();
        let alloc = module
          .get_function(crate::llvm::runtime::ALLOC_RC)
          .ok_or("the runtime's ds_alloc_rc isn't defined")?;
        let site = e(builder.build_call(alloc, &[size.into(), zero.into(), zero.into()], "box"))?;
        let p = match site.try_as_basic_value() {
          ValueKind::Basic(p) => p.into_pointer_value(),
          _ => return Err("MIR: ds_alloc_rc returned no value".to_string()),
        };
        e(builder.build_store(p, value(v)))?;
        Some(p.into())
      }
      Op::Unbox(bx) => {
        let Kind::Boxed(id) = func.kind(*bx) else {
          return Err("MIR: unbox of something that isn't a box".to_string());
        };
        let inner = self
          .generator
          .kind_type(self.generator.box_inner(id), context);
        Some(e(builder.build_load(
          inner,
          values[bx].into_pointer_value(),
          "unboxed",
        ))?)
      }
      Op::UnionTag(u) => Some(e(builder.build_extract_value(
        values[u].into_struct_value(),
        0,
        "tag",
      ))?),
      Op::UnionMember(u, i) => Some(self.generator.take_member(
        builder,
        context,
        func.kind(*u),
        *i,
        values[u].into_struct_value(),
      )?),
      Op::MakeObject { fields, .. } => {
        let mut agg: AggregateValueEnum = dest_type()?.into_struct_type().get_undef().into();
        for (i, v) in fields.iter().enumerate() {
          agg = e(builder.build_insert_value(agg, value(v), i as u32, ""))?;
        }
        Some(agg.into_struct_value().into())
      }
      Op::Field(obj, index) => Some(e(builder.build_extract_value(
        values[obj].into_struct_value(),
        *index as u32,
        "",
      ))?),
      Op::MakeArray { arr, elems } => {
        let elem_ty = self
          .generator
          .array_elem(*arr)
          .map(|k| self.generator.kind_type(k, context));
        let vals: Vec<BasicValueEnum> = elems.iter().map(value).collect();
        Some(array::build_array(context, module, builder, elem_ty, &vals)?.into())
      }
      Op::ArrayLen(xs) => Some(e(builder.build_extract_value(
        values[xs].into_struct_value(),
        1,
        "len",
      ))?),
      Op::ArrayPush(xs, x) => {
        // In place when nothing else holds the array (see `updates`).
        let result = dest.ok_or_else(|| "MIR: `push` without a destination".to_string())?;
        let push = self.rc().push(func.kind(result))?;
        let site = e(builder.build_call(push, &[value(xs).into(), value(x).into()], "pushed"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: push returned no value".to_string()),
        }
      }
      // In place when nothing else holds the array (see `updates`).
      Op::ArraySet(xs, i, x) | Op::ArrayPut(xs, i, x) => {
        let sure = matches!(op, Op::ArrayPut(..));
        let set = self.rc().set(dest_kind()?, func.kind(*x), sure)?;
        let args = [value(xs).into(), value(i).into(), value(x).into()];
        let site = e(builder.build_call(set, &args, "set"))?;
        let ValueKind::Basic(v) = site.try_as_basic_value() else {
          return Err("MIR: set returned no value".to_string());
        };
        // (Bytes have their length with them.)
        if v.is_pointer_value() {
          return Ok(Some(v));
        }
        // It's as long as before, which LLVM can't tell of a copy. So what was checked for the one
        // before needs no other check.
        let (_, len) = array::array_parts(builder, values[xs].into_struct_value())?;
        let same = e(builder.build_insert_value(v.into_struct_value(), len, 1, "as_long"))?;
        Some(same.into_struct_value().into())
      }
      Op::ArrayLone(xs) => {
        let lone = self.rc().lone(func.kind(*xs))?;
        let site = e(builder.build_call(lone, &[value(xs).into()], "lone"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: lone returned no value".to_string()),
        }
      }
      Op::ArrayTake { xs, i, x, lone } => {
        let kind = func.kind(*x);
        let dup = self.rc().dup(kind)?;
        let dup = dup.ok_or_else(|| format!("MIR: `{}` on {}, which isn't counted", op, kind))?;
        let within = builder.get_insert_block().and_then(|b| b.get_parent());
        let within = within.ok_or("MIR: nowhere to write to")?;
        let [taken, shared, next] =
          ["taken", "shared", "own"].map(|name| context.append_basic_block(within, name));
        let lone = value(lone).into_int_value();
        e(builder.build_conditional_branch(lone, taken, shared))?;
        builder.position_at_end(taken);
        let ty = self.generator.kind_type(kind, context);
        let (data, _) = array::array_parts(builder, values[xs].into_struct_value())?;
        let place = array::element_ptr(builder, ty, data, values[i].into_int_value())?;
        e(builder.build_store(place, ty.const_zero()))?;
        e(builder.build_unconditional_branch(next))?;
        builder.position_at_end(shared);
        e(builder.build_call(dup, &[value(x).into()], ""))?;
        e(builder.build_unconditional_branch(next))?;
        builder.position_at_end(next);
        None
      }
      Op::ArrayOwnIf(xs, cond, is) => {
        let own = self.rc().own_if(dest_kind()?, *is)?;
        let site = e(builder.build_call(own, &[value(xs).into(), value(cond).into()], "own"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: own returned no value".to_string()),
        }
      }
      Op::ArrayReserve(n) => {
        let reserve = self.rc().reserve(dest_kind()?)?;
        let site = e(builder.build_call(reserve, &[value(n).into()], "reserved"))?;
        match site.try_as_basic_value() {
          ValueKind::Basic(v) => Some(v),
          _ => return Err("MIR: reserve returned no value".to_string()),
        }
      }
      Op::ArrayInit(xs, i, x) => {
        let (data, _) = array::array_parts(builder, values[xs].into_struct_value())?;
        let i = values[i].into_int_value();
        array::store_element(builder, data, i, value(x))?;
        if self.generator.is_counted(func.kind(*x)) {
          self.rc().set_written(builder, data, i)?;
        }
        None
      }
      Op::Map(op, args) => {
        let map = values[&args[0]].into_pointer_value();
        let rest: Vec<_> = args[1..].iter().map(value).collect();
        // `[:]` has the kind of what it becomes.
        let kind = match (op, func.kind(args[0])) {
          (crate::llvm::mir::MapOp::Set | crate::llvm::mir::MapOp::SetAt, _) => dest_kind()?,
          (_, kind) => kind,
        };
        Some(self.rc().map_op(builder, *op, kind, map, &rest)?)
      }
      Op::Channel(op, args) => {
        let channel = args.first().map(|c| values[c].into_pointer_value());
        let carries = match args.first() {
          Some(c) => self.generator.channel_carries(func.kind(*c)),
          None => None,
        };
        let rest: Vec<_> = args.iter().skip(1).map(value).collect();
        let task = match op {
          crate::llvm::mir::ChannelOp::Wait => {
            let net = crate::llvm::net::Net {
              generator: self.generator,
              context,
              module,
            };
            Some(net.new_task(builder, dest_kind()?)?)
          }
          _ => None,
        };
        self
          .rc()
          .channel_op(builder, *op, carries, channel, &rest, task)?
      }
      Op::Thread(op, args) => self.thread_op(func, op, args, dest_kind, values)?,
      Op::ArrayGet(xs, i) => {
        let elem_ty = elem_type(xs).ok_or_else(|| "MIR: element of an empty array".to_string())?;
        let (data, _) = array::array_parts(builder, values[xs].into_struct_value())?;
        Some(array::load_element(
          builder,
          elem_ty,
          data,
          values[i].into_int_value(),
        )?)
      }
      Op::Vector(op, args) => {
        let vectors = crate::llvm::vectors::Vectors {
          module,
          b: builder,
          of: func.kind(args[0]),
          gives: dest_kind()?,
          ty: dest_type()?,
          wide: func.wide,
        };
        let args: Vec<BasicValueEnum> = args.iter().map(value).collect();
        Some(vectors.emit(op, &args)?)
      }
      // A function value is the struct of what it captured.
      Op::MakeFunc { captures, .. } => {
        let mut agg: AggregateValueEnum = dest_type()?.into_struct_type().get_undef().into();
        for (i, v) in captures.iter().enumerate() {
          agg = e(builder.build_insert_value(agg, value(v), i as u32, ""))?;
        }
        Some(agg.into_struct_value().into())
      }
      Op::TakeResult { task, .. } => {
        let take = self.rc().take_result(func.kind(*task))?;
        e(builder.build_call(take, &[value(task).into()], ""))?;
        None
      }
      Op::Dup(v) | Op::Drop(v) => {
        let rc = self.rc();
        let f = match op {
          Op::Dup(_) => rc.dup(func.kind(*v))?,
          _ => rc.drop(func.kind(*v))?,
        };
        let f =
          f.ok_or_else(|| format!("MIR: `{}` on {}, which isn't counted", op, func.kind(*v)))?;
        e(builder.build_call(f, &[value(v).into()], ""))?;
        None
      }
    })
  }
}

/// The C math library's function `name`, of `takes` numbers. It gives a number and does nothing else (what it
/// may leave in `errno` isn't read), so LLVM may leave out a call whose number isn't used, or make one of two.
fn c_math<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  name: &str,
  takes: usize,
) -> FunctionValue<'ctx> {
  module.get_function(name).unwrap_or_else(|| {
    let number = context.f64_type();
    let ty = number.fn_type(&vec![number.into(); takes], false);
    let f = module.add_function(name, ty, None);
    // (`memory` is a number of two bits for each kind of memory: 0 is none of them.)
    for kind in ["nounwind", "willreturn", "memory"] {
      let id = inkwell::attributes::Attribute::get_named_enum_kind_id(kind);
      f.add_attribute(
        inkwell::attributes::AttributeLoc::Function,
        context.create_enum_attribute(id, 0),
      );
    }
    f
  })
}

/// `v`, or the one value of its type if it holds nothing: a constant, which nothing has to keep. An
/// unoptimized coroutine's frame doesn't: LLVM's pass gives the value of another in its place, of another
/// type, once the coroutine goes on (so in LLVM 22).
fn or_nothing(v: BasicValueEnum<'_>) -> BasicValueEnum<'_> {
  let ty = v.get_type();
  match holds_nothing(ty) {
    true => ty.const_zero(),
    false => v,
  }
}

/// Whether a value of `ty` holds nothing: an empty struct (a function with nothing captured,
/// say), or one of only such. One isn't passed to a function of the program's, and its
/// parameter is left out: LLVM's x86 code generation could give a register to an empty
/// struct argument in one function's call and none to the parameter in the one it called,
/// once a coroutine's frame held the value, and every argument after it was read from the
/// wrong register.
fn holds_nothing(ty: BasicTypeEnum<'_>) -> bool {
  match ty {
    BasicTypeEnum::StructType(st) => st.get_field_types().into_iter().all(holds_nothing),
    BasicTypeEnum::ArrayType(at) => at.is_empty() || holds_nothing(at.get_element_type()),
    _ => false,
  }
}

/// The most parts a struct is passed to a block in.
const MOST_PARTS: usize = 16;

/// What `ty` is made of, if it's a struct of a few numbers and nothing else: how to come to each,
/// and its type.
///
/// Each is passed to a block by itself. LLVM leaves a struct whole where one way to the block
/// passes on one it was given, and then doesn't see that a loop's running values are each a
/// number it could work out several rounds of at a time. (With a string or an array in it there's
/// less to gain, and big functions took a third longer to compile with those split too.)
fn parts_of<'ctx>(
  ty: BasicTypeEnum<'ctx>,
  path: &mut Vec<u32>,
  parts: &mut Vec<(Vec<u32>, BasicTypeEnum<'ctx>)>,
) -> bool {
  match ty {
    BasicTypeEnum::StructType(of) => {
      let fields = of.get_field_types();
      let few = fields.into_iter().enumerate().all(|(i, ty)| {
        path.push(i as u32);
        let few = parts_of(ty, path, parts);
        path.pop();
        few
      });
      few && !parts.is_empty()
    }
    BasicTypeEnum::IntType(_) | BasicTypeEnum::FloatType(_) | BasicTypeEnum::VectorType(_) => {
      parts.push((path.clone(), ty));
      !path.is_empty() && parts.len() <= MOST_PARTS
    }
    _ => false,
  }
}

/// `whole` with `part` in it at `path`.
fn put_part<'ctx>(
  builder: &Builder<'ctx>,
  whole: StructValue<'ctx>,
  path: &[u32],
  part: BasicValueEnum<'ctx>,
) -> Result<StructValue<'ctx>, String> {
  let (i, rest) = path.split_first().expect("a part of a struct");
  let part = match rest {
    [] => part,
    rest => {
      let inner = e(builder.build_extract_value(whole, *i, ""))?;
      put_part(builder, inner.into_struct_value(), rest, part)?.into()
    }
  };
  Ok(e(builder.build_insert_value(whole, part, *i, ""))?.into_struct_value())
}

/// `v`, or if it's a whole number made a float, that number made one here. It's for a message as
/// the program stops: worked out ahead of the check, it would be each time that goes well too.
fn converted_here<'ctx>(
  builder: &Builder<'ctx>,
  v: BasicValueEnum<'ctx>,
) -> Result<BasicValueEnum<'ctx>, String> {
  let made = v
    .as_instruction_value()
    .filter(|made| made.get_opcode() == InstructionOpcode::SIToFP);
  let whole = made
    .and_then(|made| made.get_operand(0))
    .and_then(|from| from.value());
  match whole {
    Some(whole) => {
      let float_t = v.get_type().into_float_type();
      e(builder.build_signed_int_to_float(whole.into_int_value(), float_t, "said")).map(Into::into)
    }
    None => Ok(v),
  }
}
