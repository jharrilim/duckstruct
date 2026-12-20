---
title: Finishing work on a signal
description: Stopping a program cleanly on Ctrl-C or SIGTERM with os - tidying up, ending as the signal would have, handlers, and the programs it started.
---

This guide makes a long-running program, such as a server or a worker, stop cleanly when it's
asked to: when someone presses Ctrl-C, or a service manager stops it. It uses the signal
functions of the [`os`](../../docs/reference/os/) module.

`os` needs a native build, so build with LLVM: in `duckstruct.toml`, set

```toml
[target]
backend = "llvm"
link = true
```

(see [Targets](../../docs/cli/#targets)).

## 1) What a signal is

The system sends a program a [signal](../../docs/reference/os/#signal) to ask something of it:
Ctrl-C in a terminal sends `SIGINT`, and a service manager stopping it sends `SIGTERM`. Unless
the program says otherwise, most of them end it at once, wherever it is: halfway through
writing a file, or answering a request.

## 2) Stopping the work when asked

[`until_signal`](../../docs/reference/os/#until_signal) waits for a task, but only until one of
the signals comes. Then the task is cancelled, as
[`within`](../../docs/reference/time/#what-cancelling-does) cancels one: it stops at an
`await`, what it opened with `with let` is closed, and the tasks it started are cancelled too.
The result is then `Err`, with the signal:

```duckstruct
use os::{ until_signal, exit_by, Signal }
use time::{ sleep }

f serve() = {
  await sleep(10)   // the program's work, until it's asked to stop
  "served"
}

match until_signal([Signal::Int, Signal::Term], serve()).await {
  Result::Ok { value } => print(value),   // served
  Result::Err { error } => {
    print("tidying up")
    exit_by(error)
  },
}
```

While it waits, `SIGINT` and `SIGTERM` come to it, not to the system's default, so the program
isn't ended halfway through. Its tidying up, saving what it has or saying goodbye to clients, goes
in the `Err` arm.

## 3) Ending as the signal would have

Once it has tidied up, the program could just end. But then the shell or the service manager
that started it would see it end with status 0, or 1, as if it had finished or failed by
itself. [`exit_by(signal)`](../../docs/reference/os/#exit_by) ends it as the signal would have,
after what it's printed is out, so what started it sees that it was stopped.

Only the signals that end a program can be given to it: `Hup`, `Int`, `Quit`, `Kill`, `Usr1`,
`Usr2` and `Term`.

Try it: run the program, and press Ctrl-C before ten seconds are up.

```bash
ds run .
```

## 4) Answering signals while it runs

Some signals don't mean "stop". By custom, `SIGHUP` asks a server to read its settings again,
and `SIGUSR1` and `SIGUSR2` mean whatever the program says they do.
[`on_signal`](../../docs/reference/os/#on_signal) runs a function each time one comes, as a
task of its own, between the program's `await`s. It can be async:

```duckstruct
use os::{ on_signal, Signal }

on_signal(Signal::Hup, f(s: Signal) = print("reading the settings again"))
on_signal(Signal::Usr1, f(s: Signal) = print("still here"))
print("waiting")
```

A handler doesn't keep the program running: once there's nothing else to wait for, it ends, as
it would without one. So set handlers up before the work, and wait for the work with
`until_signal`. While `until_signal` waits, its signals go to it, not to a handler.

The same signal again, while its handler hasn't finished, isn't caught. Most end the program, so
pressing Ctrl-C a second time stops one that's slow to tidy up.

To make a signal do nothing, call
[`ignore_signal`](../../docs/reference/os/#ignore_signal), and to put back what it did when
the program was started, [`reset_signal`](../../docs/reference/os/#reset_signal). `SIGKILL`
and `SIGSTOP` can't be caught or ignored.

## 5) The programs it started

What your program catches or ignores isn't passed on to the programs it starts: they get each
signal's default. Ctrl-C in a terminal goes to every program it started, not only yours, so each
gets its own `SIGINT`. But a signal sent to your program alone, as `kill` sends one, reaches
only it, so stop the programs it [spawned](../../docs/reference/os/#spawn) yourself, and give
them some time to finish:

```duckstruct
use os::{ spawn, until_signal, exit_by, Signal }
use time::{ within }

with let worker = spawn("sleep", ["60"])? {
  match until_signal([Signal::Int, Signal::Term], worker.wait()).await {
    Result::Ok { value } => print("the worker ended"),
    Result::Err { error } => {
      worker.stop()
      let _ = within(2000, worker.wait()).await
      print("stopped the worker")
      exit_by(error)
    },
  }
}
```

`stop()` sends it `SIGTERM`, as `signal(Signal::Term)` would. `exit_by` ends the program at
once, as [`exit`](../../docs/reference/os/#exit) does, so the `with let` doesn't close the
worker: stop it before.

## Next steps

- [`os`](../../docs/reference/os/) has every signal function, and
  [How signals are handled](../../docs/reference/os/#how-signals-are-handled) has the rules.
- [Running other programs](../running-programs/) runs and talks to other programs.
