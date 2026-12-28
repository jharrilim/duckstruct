# Duckstruct examples

Each folder is a Duckstruct project: a `duckstruct.toml` and its `src/`. Build the `ds`
binary first, with `cargo build` from the repo root; it's at `target/debug/ds`.

## basic

A minimal Duckstruct project: a simple object type and string concatenation.

**Run from repo root:**

```bash
ds run examples/basic
```

Or from inside the example directory, `ds run`. It's built for JavaScript, which Node runs;
`ds compile examples/basic` writes it to `examples/basic/output/js/`.

**Scaffold a new project like this:**

```bash
ds init my-project
cd my-project
ds run
```

## reading-a-file

Reading a file with the `file` module: waiting with `.await` or `sync`, and handling a
file that isn't there. It's set up for the LLVM backend, so `ds compile` builds a native
program in `output/llvm/`; that needs a `ds` built with `cargo build --features llvm`.

## vector-db

A small vector database: a server that keeps vectors and finds the ones most like another,
as search by meaning does. It's the largest of these, in several modules with their tests
beside them, and [its own README](vector-db/README.md) says how to run it and how it's made.

## language-model

A small transformer that learns from a list of names, a letter at a time, and makes up new ones. Nothing in it
comes from a library but tensors: the way back through the model, the optimizer and the file it's saved in are all
there to read. [Its own README](language-model/README.md) says how to run it and how it's made.

## summary

A command-line program that sums up any CSV or JSON lines file, with the `dataframe` module: it filters, joins, groups and sorts by columns it's told
the names of. [Its own README](summary/README.md) says how to run it and how it's made.

## brick-breaker

A game in a window, with the `window`, `gfx` and `audio` modules: a paddle, a ball, and three levels of bricks. Its tests play
it with no window. [Its own README](brick-breaker/README.md) says how to play it and how it's made.

## todo

A to-do list in a window, with the `ui` module: a text input, buttons, and a list that scrolls.
[Its own README](todo/README.md) says how to run it and how it's made.

## screen-reader

A form in a native window that Linux's screen readers can read, by a package that's in its folder, over AccessKit. It's a trial, and shows how a package can use what
`window` has for that, load a library when it's there, and call C. [Its own README](screen-reader/README.md) says how to run it and what was found.

## todo-app

A to-do list with a server that keeps it: a page and a server in one [workspace](../site/src/content/docs/docs/workspaces.md),
with the list's rules shared between them, and the page inside the server's program.
[Its own README](todo-app/README.md) says how to run it and how it's made.

## todo-page

The same list in a web page, with the `browser` module: a form, a list that's drawn again when it changes, and
dragging. The browser keeps it for next time. [Its own README](todo-page/README.md) says how to run it and how it's
made.

## bird-book

Birds to search in a web page: a file that's fetched and read as it arrives, kept in IndexedDB for when there's no
network, with the search in the page's address. [Its own README](bird-book/README.md) says how to run it and how it's
made.

## piano

A piano in a web page, with Web Audio, and the sound drawn on a canvas. [Its own README](piano/README.md) says how to
run it and how it's made.

## api-server

A small JSON API with the `http` module that keeps ducks in a SQLite database with the
`sqlite` module. It shows:

- routes with path parameters (`/hello/:name`), and query parameters read as numbers
  (`/add?a=1&b=2`);
- a JSON body read into a struct and added to a table (`POST /ducks`);
- rows read into structs and answered as JSON (`GET /ducks`, `GET /ducks/:id`);
- a middleware that logs each request, and settings read from the environment.

It needs a native build, so it's set up for the LLVM backend; that takes a `ds` built with
`cargo build --features llvm`.

**Run it:**

```bash
ds run examples/api-server
```

It listens on `http://127.0.0.1:8080` until it's stopped. Then, from another terminal:

```bash
curl -d '{"name": "Daisy", "quacks": 3}' http://127.0.0.1:8080/ducks
```

```bash
curl http://127.0.0.1:8080/ducks
```

```bash
curl http://127.0.0.1:8080/ducks/1
```

```bash
curl "http://127.0.0.1:8080/add?a=1.5&b=2"
```

The first answers `{"id":1,"name":"Daisy","quacks":3}` (with status 201), the second
`{"ducks":[{"id":1,"name":"Daisy","quacks":3}]}`, and the last `{"a":1.5,"b":2,"sum":3.5}`.
A number that isn't one, or a body that isn't a duck, gets a `400` with the reason as JSON,
and a duck or a path that isn't there gets a `404`.

Two environment variables change how it runs:

- `DATABASE` is the database's file (`ducks.db` in the current directory if it isn't set).
- `PORT` is the port to listen on, for connections from anywhere rather than only this
  machine.

**Or run it in a container,** with nothing to install but Docker. This builds `ds` too:

```bash
docker build -f examples/api-server/Dockerfile -t ducks .
```

```bash
docker run --rm -p 8080:8080 ducks
```
