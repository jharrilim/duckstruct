# Duckstruct examples

Each folder is a Duckstruct project: a `duckstruct.toml` and its `src/`. Build the `ds`
binary first, with `cargo build` from the repo root; it's at `target/debug/ds`.

## basic

A minimal Duckstruct project: a simple object type and string concatenation.

**Run from repo root:**

```bash
# Compile to JavaScript (output in examples/basic/output/js/)
ds compile examples/basic
```

Or from inside the example directory:

```bash
cd examples/basic
ds compile .
```

**Scaffold a new project like this:**

```bash
ds init my-project
cd my-project
ds compile .
```

## reading-a-file

Reading a file with the `file` module: waiting with `.await` or `sync`, and handling a
file that isn't there. It's set up for the LLVM backend, so `ds compile` builds a native
program in `output/llvm/`; that needs a `ds` built with `cargo build --features llvm`.

## api-server

A small JSON API with the `http` module. It shows routes with path parameters
(`/hello/:name`), query parameters read as numbers (`/add?a=1&b=2`), a JSON body read
into a struct (`POST /ducks`), answers written as JSON, and a middleware that logs each
request.

It's set up for the LLVM backend, so it builds a native program; that needs a `ds` built
with `cargo build --features llvm`.

**Run it:**

```bash
ds compile examples/api-server
```

```bash
./examples/api-server/output/llvm/api-server
```

It listens on `http://127.0.0.1:8080` until it's stopped. Then, from another terminal:

```bash
curl http://127.0.0.1:8080/hello/duck
```

```bash
curl "http://127.0.0.1:8080/add?a=1.5&b=2"
```

```bash
curl -X POST -d '{"name": "Daisy", "quacks": 3}' http://127.0.0.1:8080/ducks
```

They answer `{"message":"hello, duck"}`, `{"a":1.5,"b":2,"sum":3.5}` and
`{"name":"Daisy","quacks":3}` (with status 201). A number that isn't one, or a body that
isn't a duck, gets a `400` with the reason as JSON, and a path with no route gets `404`.

To run it with Node instead, remove the `[target]` section from its `duckstruct.toml`, so
it compiles to JavaScript, then run `node examples/api-server/output/js/index.js`. It
answers the same.
