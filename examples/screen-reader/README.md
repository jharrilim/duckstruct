# A form that a screen reader reads

Ducks to order, in a native window, with [AccessKit](https://accesskit.dev) telling the system's screen reader what's in it. It's a trial, and works on
**Linux only** so far.

This isn't part of Duckstruct. The `window` module has [what a package needs](../../site/src/content/docs/docs/reference/window.md#a-package-for-screen-readers)
to do this, and `reader` here is such a package: copy its folder to use it in a program of your own. In a page nothing is needed, as `window` does it there.

## Run it

It needs a `ds` built with `cargo build --release --features llvm`, and
[SDL 3](../../site/src/content/docs/docs/reference/window.md#sdl). From this directory:

```bash
ds run
```

That's the form, which tells no one. To have it tell a screen reader, build the library for that, with Rust 1.87 or later:

```bash
cargo build --release --manifest-path reader/native/Cargo.toml
```

Then start Orca, and run it with the library's place:

```bash
DS_SCREEN_READER=reader/native/target/release/libds_screen_reader.so ds run
```

A program that's given to someone else finds the library beside itself, with no need for the variable.

It writes with a font of the system's. If it finds none, say where one is, with `ORDER_FONT=path/to/a/font.ttf`.

## How it's made

- **`src/order.ds`** is the form. All it does for a screen reader is to name what doesn't say what it is: the radio buttons, and a button that says "×".
- **`src/main.ds`** opens the window, and calls `told.update(events)` after each frame.
- **`reader/src/lib.ds`** gives the library what `ui` described, when that has changed, and gives the window what was asked for.
- **`reader/load.c`** finds the library when the program runs. So the program is built without it, and runs without it too.
- **`reader/native`** is the library: a few C functions over AccessKit's crates.

## Test it

```bash
ds test
```

The test orders ducks by what a screen reader would ask for, in a window that's only in memory. It needs no screen, library or screen reader.

## What was found

With Orca 46 and the AT-SPI bus, on a virtual X11 display with SDL 3.4.22, in December 2026:

- **It works.** Orca says each widget as Tab goes to it, with its name and state, the lines of a text area as the caret goes through them, and what's typed.
  A client of the bus presses, chooses, slides and writes.
- **It costs little:** a library of 2.0 MB, 2 MB more memory, 2 or 3 threads, and no more of the processor that could be measured. Nothing is described until a
  screen reader is there, and without an accessibility bus, or any D-Bus, the program runs as before.
- **Threads are no trouble.** AccessKit calls back on its own, which only fills a queue that the program empties once a frame.
- **Linux needs no window handle,** as it's all by D-Bus. It needs to know when the window has the keyboard, which `update` takes from the events.

What it doesn't do:

- macOS, which would need `Window::system()`, and Windows.
- Moving the caret or selecting from a screen reader, as `window`'s `Ask` has nothing for it. AccessKit passes on a whole text to put in an input, but not the bus's
  inserting and deleting.
- Say where the window is on the screen, so a magnifier can't follow it.
- Have Orca say which option of a select is chosen when Tab goes to it.
