---
title: Workspaces
description: Several projects in one repository, such as a web page, its server, and the code they share.
---

A web app is at least two programs: a page, built to JavaScript, and a server, built natively. A
workspace keeps them together, with the code they share, and the server can have the page inside it:

```text
todo/
  duckstruct.toml          # the server, and the workspace
  duckstruct.lock          # one, for all of them
  src/main.ds
  web/duckstruct.toml      # the page
  web/src/main.ds
  web/public/index.html
  shared/duckstruct.toml   # used by both
  shared/src/list.ds
```

There's a whole one in
[`examples/todo-app`](https://github.com/jharrilim/duckstruct/tree/main/examples/todo-app).

## The project at the top

It's a project like any other, whose `[workspace]` lists the folders of the others:

```toml
entrypoint = "src/main.ds"
name = "todo"

[target]
backend = "llvm"
link = true

[workspace]
members = ["web", "shared"]

[dependencies]
shared = { path = "shared" }
web = { path = "web", artifact = "js" }
```

- **Members are inside its folder**, at any depth, and have no `[workspace]` of their own. A project in
  there that isn't listed is on its own. `ds init web` makes one and lists it.
- **Being a member gives no names.** A project says what it uses in its own
  [`[dependencies]`](../modules-and-imports/#dependencies).
- **There's one `duckstruct.lock`**, beside the top's `duckstruct.toml`, so every project uses the same
  commit of a git dependency. `ds fetch` and `ds update` are about all of them, from any.
- **`[fmt]` and `[profile]` at the top are the members' too.** A member can change any key of them in its
  own `duckstruct.toml`.

## A workspace without a project

A repository of packages may have no main one. Its top `duckstruct.toml` then only lists them,
with no `entrypoint`:

```toml
[workspace]
members = ["core", "text", "http"]
```

`ds test`, `ds bench` and `ds compile` there are about every member, as with `--workspace`. `ds run` needs to
be told which, such as `ds run http`. There's still one `duckstruct.lock`, at the top, and
`[fmt]` and `[profile]` there are the members' too. Anything else is a project's, so it goes in a
member's `duckstruct.toml`.

Others depend on a member, not on the list: see
[several packages in one repository](../modules-and-imports/#several-packages-in-one-repository).

## Commands

A command is about the project you're in, or the one you name by its folder:

```bash
ds run                   # the server
ds test                  # the server's tests
ds test shared           # shared's
ds compile web           # the page on its own, in web/output/js
```

`--workspace` is about all of them, from anywhere in it:

```bash
ds test --workspace
ds bench --workspace
ds compile --workspace
```

When one doesn't compile, or a test fails, the others are still done, and the exit status is 1.
`ds fmt` formats every file in the folder, members' too.

## Code for both

Code that both programs use is a project of its own, of modules:

```toml
# shared/duckstruct.toml
entrypoint = "src/list.ds"

[target]
kind = "modules"
```

```duckstruct
// shared/src/list.ds
pub struct Item { id: i32, text: string, done: boolean }

pub f left(items: [Item]): i32 = items.count(f(t) = !t.done)

test "what's done isn't left" {
  assert(left([Item { id: 0, text: "Milk", done: true }]) == 0)
}
```

It isn't a program, so it's built to nothing, and it's for both backends:

- `ds compile` checks it for both, and so does the editor. Using `os` or `browser` in it is an error, as
  the other program couldn't.
- `ds test` runs its tests on both. (On JavaScript only, with a `ds` built without LLVM.)

With a `backend` under its `[target]`, it's only for that one.

A struct one program writes as JSON the other reads, so the two can't disagree about what's sent:

```duckstruct nocheck
json(200, item)                         // in the server
Item::decode(response.text().await?)?   // in the page
```

## A page in its server

A dependency with `artifact = "js"` is a project for JavaScript whose output this one uses. `use` of
its name gives the files it's built to. They're in the program, so the server is one file to deploy:

```duckstruct nocheck
use web
use http::{ Server, Request, send, text }

f file(path: string) = match web::file(path) {
  Option::Some(value) => send(200, value.body, value.kind),
  Option::None => text(404, "there's no ${path}"),
}

Server {}
  .get("/", f(req: Request) = file("index.html"))
  .get("/:file", f(req: Request) = file(req.param("file")))
  .listen("127.0.0.1:8080").await?
```

| | |
|---|---|
| `web::file(path: string): Option<File>` | the file at `path`, such as `"index.js"` or `"css/page.css"` |
| `web::files(): [File]` | all of them |
| `File` | `path: string`, `kind: string` (its media type, for `content-type`) and `body: bytes` |

The files are those that `ds compile web` writes: the program, `index.js`; its
[workers](../reference/browser/#workers) and [packages](../calling-javascript/#packages); and what's in
its [`public` folder](../cli/#in-a-page), where the page's HTML and CSS go.

`ds run`, `ds test`, `ds bench` and `ds compile` build the page first when anything in it has changed. The editor
doesn't build it, so a mistake in the page isn't one in the server until it's built.

The page's modules can be used as any dependency's are: `use web::list::{ Item }` is `web/src/list.ds`,
compiled into the server.

Nothing needs a workspace for this. The page can be in any folder, or a git repository.
