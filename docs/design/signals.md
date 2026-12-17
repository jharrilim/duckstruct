# Signals: `on_signal`, `until_signal` and `exit_by`

Status: built.

Asked for in [jharrilim/duckstruct#12](https://github.com/jharrilim/duckstruct/issues/12), so a
server can finish its requests on SIGTERM, and listed under "Later" in
[process.md](process.md). Native only, as all of `os` is. The user docs are the "Signals"
section of `site/src/content/docs/docs/reference/os.md`.

## The API

```duckstruct nocheck
use os::{ on_signal, ignore_signal, reset_signal, until_signal, exit_by, Signal }

enum Signal { Hup, Int, Quit, Kill, Usr1, Usr2, Term, Stop, Cont, Winch }

on_signal(signal: Signal, handler: f(Signal))
ignore_signal(signal: Signal)
reset_signal(signal: Signal)
until_signal<T>(signals: [Signal], task: Task<T>): Task<Result<T, Signal>>
exit_by(signal: Signal)               // never comes back
child.signal(signal: Signal): boolean // beside stop() and close()
```

## Decisions

- **A handler is a task, run between awaits,** never code run inside the C signal handler.
  The C handler only writes the signal's code to a pipe, which the event loop (`net.c`'s
  `ds_net_wait`) polls with everything else; so a handler sees the program as any other task
  does, and can be async.
- **Handlers don't keep the program running.** A handler waits for its next signal as a task
  that isn't counted as pending; when nothing else is, `ds_net_pending` ends those waits
  (`ds_signals_quiet`), their loops end, and so does the program, with nothing left
  allocated. A program that only waits for a signal sleeps, or awaits an `until_signal`.
- **`until_signal` is `within` with signals for a time,** a `Result<T, Signal>` as `within`
  gives `Result<T, TookTooLong>`. It's lowered as `within` is (`Op::Within`), with minus the
  signals' bit mask in place of the milliseconds, so `cancel.c` watches it and cancels the task
  as it would at a timeout, results on the way included. `time::within` makes a negative time
  0, so only `os` can ask for this.
- **Who gets a signal:** the latest `until_signal` waiting for it, then its handler, then what
  the system would do. An `until_signal` usually guards the part of a program where stopping
  means something different from the rest.
- **The same signal again, while its handler hasn't finished, isn't caught:** the second
  Ctrl-C ends a program that's slow to tidy up, as users expect. It's raised again with the
  default in place; one whose default doesn't end the program (`Winch`, `Cont`) is then caught
  again.
- **`exit_by(signal)`** puts the default back and raises it, after flushing stdout, so the
  parent sees "killed by SIGTERM" rather than a status. Only the signals that end a program:
  pausing (`Stop`) or nothing (`Winch`, `Cont`) isn't an exit, so they stop the program
  instead.
- **`Kill` and `Stop` can't be caught or ignored,** so asking to is a mistake that stops the
  program, as `exit(256)` is; `until_signal` with them too.
- **Ten signals, by name.** Those a program has a reason to catch or send. `SIGCHLD` is
  `process.c`'s, and `SIGPIPE` is ignored by the runtime, and SIGSEGV and its kind aren't
  catchable in a useful way.
- **Children don't inherit what the program set.** What it catches goes back to the default
  in a child on its own (`exec` does that); what it ignores is added to `posix_spawn`'s
  defaults. What the program was *started* ignoring stays ignored in it and its children, and
  `reset_signal` goes back to that, not to the system's default, so `nohup` keeps working.

## Later

- **A child in its own process group,** so Ctrl-C in a terminal reaches only the program, which
  can then decide what its children get. Today the terminal sends it to all of them.
- **Signals in the browser:** there are none; JavaScript output has no `os`.
