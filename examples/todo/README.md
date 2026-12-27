# To do

A list of things to do, in a window: type one and press Enter, mark it done, or remove it. It's forgotten when the
window closes.

## Run it

It needs a `ds` built with `cargo build --release --features llvm`, and
[SDL 3](../../site/src/content/docs/docs/reference/window.md#sdl), which on a Mac is `brew install sdl3`. From this
directory:

```bash
ds run
```

It writes with a font of the system's: DejaVu Sans, Liberation Sans or Arial. If it finds none, say where one is:

```bash
TODO_FONT=path/to/a/font.ttf ds run
```

Tab goes from one thing to the next, and Enter or the space bar presses a button.
What's typed can be copied, cut and pasted with the usual keys.

## How it's made

- **`list.ds`** is the list itself. Adding, finishing and removing each take a list and return the next.
- **`view.ds`** goes through every widget, once a frame. A button returns whether it was pressed, so what it does is an
  `if` beside it.
- **`fonts.ds`** finds a font.
- **`main.ds`** opens the window and goes round.

## Test it

```bash
ds test
```

The tests type, press Tab and press Enter in a window that's only in memory, so they need no screen, and no SDL.
