# To do, with a server

A list of things to do that a server keeps, so every page that's open on it has the same one. It's three projects in a
[workspace](../../site/src/content/docs/docs/workspaces.md): the server, the page, and the list's rules, which both use.

## Run it

It needs a `ds` built with `cargo build --release --features llvm`. From this directory:

```bash
ds run
```

It's at `http://127.0.0.1:8080`. That builds the page, then the server with the page inside it. `PORT` is another port
to listen on, for connections from anywhere rather than only this machine.

The list is kept only as long as the server runs.

## Give it to someone

`ds compile` makes one file, `output/llvm/todo-app`, with the page in it.

## How it's made

- **`shared/src/list.ds`** is the list, what can be done to it (`Change`), and what comes of that. It's compiled for both
  programs.
- **`src/main.ds`**, the server, keeps the list, and changes it with each `Change` the page sends.
- **`src/page.ds`** sends the page's files, which `use web` gives.
- **`web/src/main.ds`**, the page, sends a `Change` for each thing that's done, and draws the list it gets back.
- **`web/public`** has the page's HTML and CSS.

## Test it

```bash
ds test --workspace
```

The list's tests run twice, natively and in JavaScript, as it's for both.
