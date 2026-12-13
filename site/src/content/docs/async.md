---
title: Async and files
description: Tasks, await and sync, with reading and writing files.
---

Reading a file takes time. Duckstruct lets a program wait for it without stopping
everything else, using tasks.

## Tasks and `await`

Calling an async function starts its work and gives a `Task`: a value that will be
ready later. `await` pauses until it is, and gives the value:

```duckstruct
use file::{ read, write }

await write("note.txt", "  remember the milk  ")
let text = await read("note.txt")
print(text.trim())
```

You don't mark functions as async. A function that uses `await` is async, and calling it
gives a task too:

```duckstruct
use file::{ read, write }

f load(path) {
  let text = await read(path)
  text.trim()
}

await write("name.txt", " Ada ")
print("hello, " + await load("name.txt"))
```

Annotations write a task's type as `Task<T>`. An async function's result annotation is
what its calls give, so `load` above would be declared `f load(path: string): Task<string>`.

`await` also comes after a value, as `.await`, which reads left to right in a chain:
`read(path).await.trim()` waits for the file, then trims its contents. The two forms mean
the same thing.

Using a task where its value is needed is an error that suggests `await`:

```duckstruct fails
use file::{ read }

let shout = read("name.txt") + "!"
```

## Waiting for several at once

Each call starts its task straight away, so starting several before awaiting them lets
them run at the same time. `await` on an array (or object) of tasks waits for all of
them and gives their values in the same shape:

```duckstruct
use file::{ read, write }

await write("a.txt", "first")
await write("b.txt", "second")
let [a, b] = await [read("a.txt"), read("b.txt")]
let both = await { a: read("a.txt"), b: read("b.txt") }
print(a + " " + b + " " + both.b)
```

## Fire and forget

Leaving out `await` starts the work and carries on without waiting for it. The program
ends only once every task has finished, so the work isn't cut short:

```duckstruct
use file::{ write }

write("log.txt", "saved in the background")
print("carrying on")
```

## Running async code blocking with `sync`

`sync` runs an async call to completion before going on, and gives its value directly,
not a task. It works on any async function, including your own, so there's no need for
blocking copies of them:

```duckstruct
use file::{ read, write }

f load(path) {
  let text = await read(path)
  text.trim()
}

sync write("config.txt", " debug ")
let config = sync load("config.txt")
print(config)
```

## Files

| Function | Gives |
|---|---|
| `read(path)` | a `Task` of the file's contents, as a string (`""` when it can't be read) |
| `write(path, contents)` | a `Task` that finishes once the file is written |

Tasks run one at a time on a single thread, taking turns while they wait, so they never
run in parallel and can't interfere with each other. (On the LLVM backend, the reading
and writing itself happens on a helper thread, so other tasks run meanwhile.)
