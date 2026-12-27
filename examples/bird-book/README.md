# Bird book

Birds to look through, from a file that's fetched, with the
[`browser`](../../site/src/content/docs/docs/reference/browser.md) module. Type part of a name, or a place. With no
network, it has the birds it had last time.

## Run it

From this directory:

```bash
ds compile
```

That writes `output/js/index.js`, which `index.html` loads. It needs a server, for that and for `birds.json`:

```bash
python3 -m http.server 8000
```

It's at `http://localhost:8000`, and `http://localhost:8000/?q=ponds` is a search. To see it without a network, open it
once, and then have the browser's developer tools block `birds.json`.

## How it's made

- **`birds.ds`** is what a bird is, and how they're found.
- **`fetching.ds`** gets the file with `window.fetch`, and reads it as it arrives, so the page can say how far it is.
  It's then decoded into structs, with everything in it checked.
- **`shelf.ds`** keeps the birds in IndexedDB. Its requests tell a handler when they're done, and `got` makes a
  result to await out of that.
- **`page.ds`** shows them. What's searched for is in the page's address, so a search can be sent to someone, and the
  back button goes to the one before.
- **`main.ds`** puts these together.

## Test it

```bash
ds test
```

The tests are of `birds.ds`, which never touches the page, so they need no browser.
