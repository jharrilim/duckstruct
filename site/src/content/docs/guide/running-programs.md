---
title: Running other programs
description: Running programs from duckstruct with os - checking how they ended, giving them input, pipelines, several at once, time limits, and talking to one while it runs.
---

This guide runs other programs from a duckstruct program, with the
[`os`](../../docs/reference/os/) module: running one to its end and reading what it wrote,
checking how it ended, giving it input, building a pipeline, running several at once,
stopping one that takes too long, and talking to one while it runs.

`os` needs a native build, so build with LLVM: in `duckstruct.toml`, set

```toml
[target]
backend = "llvm"
link = true
```

(see [Targets](../../docs/cli/#targets)).

## 1) Running one and reading what it wrote

[`run`](../../docs/reference/os/#run) starts a program, waits for it to end, and returns an
[`Output`](../../docs/reference/os/#output): how it ended, and what it wrote to stdout and
stderr. `ok()` says whether it ended with 0, and `text()` is its stdout as a `string`:

```duckstruct
use os::{ run }

let out = run("git", ["log", "-1", "--format=%s"]).await?
if out.ok() { print(out.text().trim()) }
```

`run` returns a `Result`: it's an `Err` holding a
[`ProcessError`](../../docs/reference/os/#processerror) when the program couldn't be run, with
a message such as `no such program: gti`, and `?` passes that on.

## 2) Checking how it ended

A status other than 0 isn't an `Err`, as what it means is up to each program. `grep` ends with
1 when nothing matches, and 2 when something went wrong, so match on the
[`Exit`](../../docs/reference/os/#exit-type):

```duckstruct
use os::{ run, Exit }

let found = run("grep", ["duck"], input="goose\n".to_bytes()).await?
match found.exit {
  Exit::Success => print(found.text().trim()),
  Exit::Code { code: 1 } => print("no ducks"),
  Exit::Code { code } => print("grep failed with ${code}"),
  Exit::Signal { name } => print("grep was stopped by ${name}"),
}
// no ducks
```

Nothing warns you if you never look at `out.exit`, so check it when it matters.

## 3) Giving it input, settings and a folder

Everything after the program's name is optional, and best given by name: `args`, the folder it
runs in as `cwd`, variables to set on top of your program's environment as `env`, and what it
reads from stdin as `input`:

```duckstruct
use os::{ run }

let sorted = run("sort", ["-r"], input="duck\ngoose\n".to_bytes(), env=["LC_ALL": "C"]).await?
print(sorted.text().trim().split("\n"))   // ["goose", "duck"]
```

## 4) Pipelines, wildcards and quoting

No shell is involved: arguments reach the program exactly as they are, so spaces, quotes and
`$` in them need no care. For a pipeline or a wildcard, run a shell yourself:

```duckstruct
use os::{ run }

let counted = run("sh", ["-c", "ls *.ds | wc -l"]).await?
print(counted.text().trim())   // e.g. 3
```

Don't put text from outside in such a command as it is. Put it in with
[`shell_quote`](../../docs/reference/os/#shell_quote), which writes it as one word that `sh`
reads back as it was, however it's written:

```duckstruct
use os::{ run, shell_quote }

let name = "it's a \"duck\"; rm -rf /"
let out = run("sh", ["-c", "printf %s " + shell_quote(name)]).await?
print(out.text() == name)   // true
```

To know before running it whether a program is there, and which file would be run, ask
[`which`](../../docs/reference/os/#which):

```duckstruct
use os::{ which }

match which("git") {
  Option::Some { value } => print("using " + value),   // e.g. using /usr/bin/git
  Option::None => print("install git first"),
}
```

## 5) Several at once

`run` is async, so several can run at once. Await them together:

```duckstruct
use os::{ run }

let [a, b] = await [run("sleep", ["0.1"]), run("sleep", ["0.1"])]   // 0.1 s, not 0.2 s
```

## 6) Programs that take too long

[`within`](../../docs/reference/time/#within) waits only so long for a program, and kills it
when its time is up. Only that program is killed, not others it started:

```duckstruct
use os::{ run }
use time::{ within }

match within(100, run("sleep", ["60"])).await {
  Result::Ok { value } => print("done"),
  Result::Err { error } => print(error.message()),   // took longer than 100 ms
}
```

A [`Limit`](../../docs/reference/os/#limit) holds a program to some CPU time and memory
instead. CPU time is what it spends computing, not waiting, so it stops a program stuck in a
loop, but not one that sleeps:

```duckstruct
use os::{ run, Limit, Exit }

let spun = run("sh", ["-c", "while :; do :; done"], limit=Limit { cpu: 1 }).await?
match spun.exit {
  Exit::Signal { name } => print(name),   // SIGXCPU
  _ => print("it ended"),
}
```

## 7) Talking to one while it runs

[`spawn`](../../docs/reference/os/#spawn) starts a program and returns a
[`Child`](../../docs/reference/os/#child) at once, to read from and write to while it runs.
Start it in a [`with let`](../../docs/syntax/#closing-what-you-open-with-let), which kills it
when the block ends, however it ends. Without that, or a `close()`, it goes on running after
your program has ended.

```duckstruct
use os::{ spawn }

with let child = spawn("sh", ["-c", "echo ready; sleep 60"])? {
  match child.read_line().await? {
    Option::Some { value } => print(value),   // ready
    Option::None => print("it ended"),
  }
}   // it's killed here
```

By default its stdout is a pipe to read, its stderr is your program's own, and there's nothing
on its stdin. To write to it, pass `stdin=Stdio::Pipe`. Many programs wait for the end of their
input before they finish, so call `close_write()` when you've written it all:

```duckstruct
use os::{ spawn, Stdio }

with let child = spawn("cat", stdin=Stdio::Pipe)? {
  child.write_text("quack\n").await?
  child.close_write().await?
  print(child.read_to_end().await?.to_text_lossy().trim())   // quack
}
```

A pipe holds only so much. A program that fills one waits until it's read, so if you don't mean
to read its stdout, pass `stdout=Stdio::Inherit` or `stdout=Stdio::Null`.

## 8) Letting it finish

Closing a `Child` kills it. To let a program finish what it's doing, ask it to stop with
`stop()`, which sends it `SIGTERM`, and give it some time to end before the `with let` kills it:

```duckstruct
use os::{ spawn }
use time::{ within }

with let child = spawn("sleep", ["60"])? {
  child.stop()
  match within(2000, child.wait()).await {
    Result::Ok { value } => print("it stopped"),
    Result::Err { error } => print("it's killed instead"),
  }
}
```

## Next steps

- [`os`](../../docs/reference/os/) has every function, type and method used here.
- [Finishing work on a signal](../graceful-shutdown/) stops your own program cleanly on Ctrl-C
  or `SIGTERM`, and the programs it started with it.
