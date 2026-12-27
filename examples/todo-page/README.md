# To do, in a page

A list of things to do, in a web page, with the [`browser`](../../site/src/content/docs/docs/reference/browser.md)
module: type one and press Enter, mark it done, drag it onto another to put it before that one, or remove it. The
browser keeps it for the next time the page is opened.

## Run it

From this directory:

```bash
ds compile
```

That writes `output/js/index.js`, which `index.html` loads. A browser loads modules only from a server, so start one:

```bash
python3 -m http.server 8000
```

It's at `http://localhost:8000`.

## How it's made

- **`list.ds`** is the list itself. Every change to it is a `Change`, and `changed` takes a list and one of those and
  returns the next list.
- **`page.ds`** makes the elements, and turns what's done to them into what it means.
- **`main.ds`** goes round: it draws the list, waits for something to be done, and keeps what that makes of it in
  `window.local_storage`.

A handler can't change a variable, so it sends what happened on a channel, and the loop in `main.ds` has the one list
there is.

## Test it

```bash
ds test
```

The tests are of `list.ds`, which never touches the page, so they need no browser.
