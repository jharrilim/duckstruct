---
title: Building a JSON API
description: A small notes service over HTTP, with routes, JSON bodies, a file to keep them in, and middleware.
---

This guide builds a small HTTP service that keeps notes: clients add a note by sending
JSON, list them, read one, and delete one. It uses the [`http`](../../docs/reference/http/)
module for the server, [`json`](../../docs/reference/json/) for reading and writing
bodies, and [`file`](../../docs/reference/file/) to keep the notes between runs. It
assumes a project made with `ds init`, as in the [Quickstart](../quickstart/).

A server is a native program, so build it with LLVM: in `duckstruct.toml`, set

```toml
[target]
backend = "llvm"
link = true
name = "notes"
```

(see [Targets](../../docs/cli/#targets)).

## 1) The data

A note has an id, a title, and whether it's done. Everything saved lives in one file,
`notes.json`, as a `Saved`: the notes, and the id the next note gets.

```duckstruct nocheck
struct Note { id: string, title: string, done: boolean }
struct Saved { next: number, notes: [Note] }
```

Every struct can be read from and written as JSON as it's declared, so there's no code
to write for that: `Saved::decode(text)` reads one, and `Saved::encode(value)` writes
one (see [Reading into your own types](../../docs/reference/json/#reading-into-your-own-types)).

Loading and saving are two small functions. Before the first note is saved there is no
file, which `load` treats as nothing saved; any other error goes on out with `?`:

```duckstruct nocheck
let store = "notes.json"

f load() = match read(store).await {
  Result::Ok { value } => Saved::decode(value)?,
  Result::Err { error: FileError::NotFound { path } } => Saved { next: 1, notes: [] },
  Result::Err { error } => Result::Err { error }?,
}

f save(saved: Saved) = write(store, Saved::encode(saved)).await?
```

## 2) Handlers

A handler is a function from a `Request` to a `Response`. These read files, so they
`await`, and they use `?`, so they can fail: a failure is answered with a 500, and its
message goes to stderr. An answer the handler means to give, like a 404, is an ordinary
response.

Listing gives every note. A route parameter, `:id` in the route's path, is read with
`req.param`:

```duckstruct nocheck
struct Listing { notes: [Note] }

f list(req: Request) = {
  let saved = load().await?
  json(200, Listing::to_json(Listing { notes: saved.notes }))
}

f one(req: Request) = {
  let id = req.param("id")
  let saved = load().await?
  match saved.notes.find(f (n: Note) = n.id == id) {
    Option::Some { value } => json(200, Note::to_json(value)),
    Option::None => text(404, "no note " + id),
  }
}
```

Creating a note reads the body as a `NewNote`. A body that isn't one is the client's
mistake, so it gets a 400 saying what's wrong, rather than going out with `?` as a 500:

```duckstruct nocheck
struct NewNote { title: string }

f create(req: Request) = match NewNote::decode(req.text()?) {
  Result::Err { error } => text(400, error.message()),
  Result::Ok { value } => {
    let saved = load().await?
    let note = Note { id: "${saved.next}", title: value.title, done: false }
    save(Saved { next: saved.next + 1, notes: saved.notes.push(note) }).await?
    json(201, Note::to_json(note))
  },
}

f remove(req: Request) = {
  let id = req.param("id")
  let saved = load().await?
  if !saved.notes.any(f (n: Note) = n.id == id) { text(404, "no note " + id) }
  else {
    let kept = for n in saved.notes where n.id != id |[]| |acc| acc.push(n)
    save(Saved { next: saved.next, notes: kept }).await?
    text(200, "deleted " + id)
  }
}
```

## 3) Middleware

Middleware runs on every request before the routes. Each gives the request to pass on,
or a response, which answers the request there. This one prints each request, and the
next turns away a `POST` whose body isn't JSON:

```duckstruct nocheck
f logged(req: Request) = {
  print(req.method + " " + req.path)
  req
}

f json_bodies(req: Request) =
  if req.method != "POST" { req }
  else match req.header("content-type") {
    Option::Some { value } => if value.starts_with("application/json") { req } else { text(415, "send JSON") },
    Option::None => text(415, "send JSON"),
  }
```

## 4) The app

The app is the middleware and the routes, in order:

```duckstruct nocheck
let notes = app()
  .middleware(logged)
  .middleware(json_bodies)
  .get("/notes", list)
  .get("/notes/:id", one)
  .post("/notes", create)
  .delete("/notes/:id", remove)
```

A request for a path with no route is a 404, and one for a path with routes but not for
its method is a 405 (`PUT /notes`, say), without anything more to write.

## 5) Trying it without a server

`notes.handler()` is the whole app as one function: give it a `Request`, get back a task
of its `Result`. That's how to test an app, with no socket and no client. Here's the
whole program, with a few requests at the end:

```duckstruct
use http::{ app, text, json, Request, Pair }
use file::{ read, write }

struct Note { id: string, title: string, done: boolean }
struct Saved { next: number, notes: [Note] }
struct NewNote { title: string }
struct Listing { notes: [Note] }

let store = "notes.json"

// What's saved so far; nothing, before the first note.
f load() = match read(store).await {
  Result::Ok { value } => Saved::decode(value)?,
  Result::Err { error: FileError::NotFound { path } } => Saved { next: 1, notes: [] },
  Result::Err { error } => Result::Err { error }?,
}

f save(saved: Saved) = write(store, Saved::encode(saved)).await?

f list(req: Request) = {
  let saved = load().await?
  json(200, Listing::to_json(Listing { notes: saved.notes }))
}

f one(req: Request) = {
  let id = req.param("id")
  let saved = load().await?
  match saved.notes.find(f (n: Note) = n.id == id) {
    Option::Some { value } => json(200, Note::to_json(value)),
    Option::None => text(404, "no note " + id),
  }
}

f create(req: Request) = match NewNote::decode(req.text()?) {
  Result::Err { error } => text(400, error.message()),
  Result::Ok { value } => {
    let saved = load().await?
    let note = Note { id: "${saved.next}", title: value.title, done: false }
    save(Saved { next: saved.next + 1, notes: saved.notes.push(note) }).await?
    json(201, Note::to_json(note))
  },
}

f remove(req: Request) = {
  let id = req.param("id")
  let saved = load().await?
  if !saved.notes.any(f (n: Note) = n.id == id) { text(404, "no note " + id) }
  else {
    let kept = for n in saved.notes where n.id != id |[]| |acc| acc.push(n)
    save(Saved { next: saved.next, notes: kept }).await?
    text(200, "deleted " + id)
  }
}

f logged(req: Request) = {
  print(req.method + " " + req.path)
  req
}

f json_bodies(req: Request) =
  if req.method != "POST" { req }
  else match req.header("content-type") {
    Option::Some { value } => if value.starts_with("application/json") { req } else { text(415, "send JSON") },
    Option::None => text(415, "send JSON"),
  }

let notes = app()
  .middleware(logged)
  .middleware(json_bodies)
  .get("/notes", list)
  .get("/notes/:id", one)
  .post("/notes", create)
  .delete("/notes/:id", remove)

f call(method: string, path: string, body: string) = {
  let headers = [Pair { name: "Content-Type", value: "application/json" }]
  let req = Request { method, target: path, path, query: [], headers, body: body.to_bytes(), params: [], remote: "test" }
  match notes.handler()(req).await {
    Result::Ok { value } => print("  " + value.status + " " + value.body.to_text_lossy()),
    Result::Err { error } => print("  error: " + error.message()),
  }
}

call("POST", "/notes", "{\"title\": \"buy eggs\"}").await
call("POST", "/notes", "{\"title\": \"fix the bike\"}").await
call("POST", "/notes", "{\"name\": \"no title\"}").await
call("GET", "/notes/2", "").await
call("DELETE", "/notes/1", "").await
call("GET", "/notes", "").await
call("GET", "/notes/1", "").await
```

It prints:

```text
POST /notes
  201 {"id":"1","title":"buy eggs","done":false}
POST /notes
  201 {"id":"2","title":"fix the bike","done":false}
POST /notes
  400 missing field `title`
GET /notes/2
  200 {"id":"2","title":"fix the bike","done":false}
DELETE /notes/1
  200 deleted 1
GET /notes
  200 {"notes":[{"id":"2","title":"fix the bike","done":false}]}
GET /notes/1
  404 no note 1
```

## 6) Serving it

To serve it for real, end the program by listening instead of calling the handler:

```duckstruct nocheck
notes.listen("127.0.0.1:8080").await?
```

Compile and run it, then try it from another terminal with `curl`:

```bash
ds compile .
./output/llvm/notes
```

```bash
curl -X POST localhost:8080/notes -H 'content-type: application/json' -d '{"title": "buy eggs"}'
curl localhost:8080/notes
curl -X DELETE localhost:8080/notes/1
```


## Next steps

- Every function, method and limit of the module is in the [`http` reference](../../docs/reference/http/)
- How `?`, `Result` and error messages work is in [Errors](../../docs/errors/)
- How `await` and tasks work is in [Async](../../docs/async/)
