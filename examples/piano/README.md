# Piano

A piano in a web page, played with the pointer or the letters on its keys, with the sound drawn as it's heard. It uses
Web Audio and a canvas, through the [`browser`](../../site/src/content/docs/docs/reference/browser.md) module.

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

- **`notes.ds`** is which notes there are, the key that plays each, and how high each is.
- **`sound.ds`** plays a note: an oscillator, through a gain that fades it, to the speakers.
- **`picture.ds`** draws the sound as a line, each time the browser draws the page. An array never changes here, so
  `get_float_time_domain_data` returns what it writes into one in JavaScript.
- **`main.ds`** makes the keys, and has the notes that are being played, by where each is.

A browser lets a page make sound only once someone has done something in it, so the piano is made when the first key is
pressed.

## Test it

```bash
ds test
```

The tests are of `notes.ds`, which never touches the page, so they need no browser.
