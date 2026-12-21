---
title: term
description: The terminal, for programs that draw on it - raw mode, keys, its size, colours and the cursor.
tableOfContents:
  maxHeadingLevel: 4
---

The terminal, for programs that draw on it rather than print lines: pickers, progress bars,
editors, dashboards. It covers raw mode, reading keys as they're pressed (and the mouse, and
pastes), the terminal's size, and what to write to move the cursor and colour and style text.

```duckstruct nocheck
use term::{ raw, keys, size, Key }
```

**Backends:** native only. See [Targets](../../cli/#targets).

Keys are read from stdin, so [`keys`](#keys) is async. What draws on the screen is text: each
of the drawing functions returns a string that a terminal takes as an instruction rather than
showing, which you write with `print` or `os::stdout().write()`, along with what you draw.

```duckstruct
use term::{ raw, keys, Key }

// Shows each key as it's pressed, until q.
f show_keys(): Task<number> = match keys().await {
  Option::Some { value } => if value.contains(Key::Char { c: "q" }) { 0 } else {
    print(value)
    show_keys().await
  },
  Option::None => 0,
}

f main() = match raw() {
  Result::Ok { value } => {
    let _ = show_keys().await
    value.restore()
  },
  Result::Err { error } => { print(error.message()); false },
}

main().await   // stdin isn't a terminal, when it isn't one
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`bg`](#bg) | Returns what sets the background colour of the text written after it. |
| [`bold`](#bold) | Returns what makes the text written after it bold. |
| [`clear`](#clear) | Returns what clears the whole screen. |
| [`clear_line`](#clear_line) | Returns what clears the line the cursor is on. |
| [`decode`](#decode) | Returns the keys that bytes a terminal sent hold. |
| [`dim`](#dim) | Returns what makes the text written after it dim. |
| [`disable_mouse`](#disable_mouse) | Returns what stops the terminal reporting the mouse. |
| [`disable_paste`](#disable_paste) | Returns what stops the terminal marking pastes. |
| [`enable_mouse`](#enable_mouse) | Returns what has the terminal report the mouse, as keys. |
| [`enable_paste`](#enable_paste) | Returns what has the terminal mark pastes, so each comes as one key. |
| [`enter_alternate`](#enter_alternate) | Returns what switches to the alternate screen. |
| [`fg`](#fg) | Returns what sets the colour of the text written after it. |
| [`hide_cursor`](#hide_cursor) | Returns what hides the cursor. |
| [`italic`](#italic) | Returns what makes the text written after it italic. |
| [`keys`](#keys) | Returns the keys pressed since the last call, once there's at least one. |
| [`leave_alternate`](#leave_alternate) | Returns what switches back from the alternate screen. |
| [`move_to`](#move_to) | Returns what moves the cursor to `row` and `col`, counted from 0. |
| [`raw`](#raw) | Puts the terminal in raw mode. |
| [`reset`](#reset) | Returns what puts colours and styles back as they were. |
| [`reverse`](#reverse) | Returns what swaps the colour and background of the text written after it. |
| [`show_cursor`](#show_cursor) | Returns what shows the cursor. |
| [`size`](#size) | Returns how big the terminal is, if there's one. |
| [`strike`](#strike) | Returns what strikes through the text written after it. |
| [`underline`](#underline) | Returns what underlines the text written after it. |

### Types

| Name | Description |
| --- | --- |
| [`Color`](#color) | A colour of text or of its background. |
| [`Key`](#key) | A key pressed, or what the mouse did, or a paste, as `keys` and `decode` read them. |
| [`Mouse`](#mouse) | What the mouse did, and where. |
| [`MouseAction`](#mouseaction) | What the mouse did: a button pressed, let go, or held down while it moved, or the wheel turned up or down. |
| [`NotATerminal`](#notaterminal) | Says that stdin isn't a terminal, so it can't be put in raw mode. |
| [`Raw`](#raw-type) | The terminal in raw mode, until it's restored. |
| [`Size`](#size-type) | How big the terminal is, in characters. |

## Functions

### `bg`

```duckstruct nocheck
f bg(color: Color): string
```

Returns what sets the background colour of the text written after it. [`reset`](#reset) puts
it back.

```duckstruct
use term::{ bg, reset, Color }

print(bg(Color::Blue) + " blue " + reset())   // " blue " on blue
```

### `bold`

```duckstruct nocheck
f bold(): string
```

Returns what makes the text written after it bold. [`reset`](#reset) puts it back.

### `clear`

```duckstruct nocheck
f clear(): string
```

Returns what clears the whole screen. The cursor stays where it was: follow it with
[`move_to`](#move_to)`(0, 0)` to start again at the top.

### `clear_line`

```duckstruct nocheck
f clear_line(): string
```

Returns what clears the line the cursor is on. The cursor stays where it was.

### `decode`

```duckstruct nocheck
f decode(data: bytes): [Key]
```

Returns the keys that bytes a terminal sent hold. [`keys`](#keys) decodes what it reads with
it; it's here for reading keys from elsewhere, and for testing.

- Characters are whole UTF-8 characters, of one to four bytes.
- An Esc that's the last byte is the Esc key. One followed by `[` or `O` starts what another key
  sends (an arrow's `\x1b[A`), and one followed by a character is [`Key::Alt`](#key) with
  it. See [Esc](#esc).
- A key that isn't a character, sent with Shift, Ctrl or Alt held (Ctrl-Up's `\x1b[1;5A`), is
  [`Key::Mod`](#key) with the key and what was held.
- A mouse report (`\x1b[<0;3;2M`, after [`enable_mouse`](#enable_mouse)) is
  [`Key::Mouse`](#key).
- What's between the marks around a paste (`\x1b[200~` and `\x1b[201~`, after
  [`enable_paste`](#enable_paste)) is one [`Key::Paste`](#key), with its text as it was:
  an Esc or a newline in it is part of the text, not a key. A paste whose end isn't in `data`
  takes the rest of it.
- Bytes that aren't a key it knows are [`Key::Unknown`](#key), as are those of a sequence
  cut short.

```duckstruct
use term::{ decode }

print(decode(b"a\x1b[A\x03\x1b"))   // [Key::Char { c: "a" }, Key::Up, Key::Ctrl { c: "c" }, Key::Esc]
print(decode(b"\x1b[1;5A"))         // [Key::Mod { key: Key::Up, shift: false, ctrl: true, alt: false }]
```

### `dim`

```duckstruct nocheck
f dim(): string
```

Returns what makes the text written after it dim: fainter than the rest. [`reset`](#reset)
puts it back.

### `disable_mouse`

```duckstruct nocheck
f disable_mouse(): string
```

Returns what stops the terminal reporting the mouse, after [`enable_mouse`](#enable_mouse).

### `disable_paste`

```duckstruct nocheck
f disable_paste(): string
```

Returns what stops the terminal marking pastes, after [`enable_paste`](#enable_paste).

### `enable_mouse`

```duckstruct nocheck
f enable_mouse(): string
```

Returns what has the terminal report the mouse, as keys: a button pressed and let go, a drag,
and the wheel turned each come from [`keys`](#keys) as a [`Key::Mouse`](#key). Where it's on (wherever
the program draws), the terminal doesn't select text with the mouse; most let Shift-drag
select it all the same.

[`disable_mouse`](#disable_mouse) turns it off. A program that ends in [raw mode](#raw) has it
turned off for it, so the shell isn't sent the reports.

```duckstruct
use term::{ decode, Key, MouseAction }

// What a terminal sends for a left click at row 1, column 2, once `enable_mouse()` is written.
let clicked = match decode(b"\x1b[<0;3;2M")[0] {
  Key::Mouse { mouse } => mouse.action == MouseAction::Press,
  _ => false,
}
print(clicked)   // true
```

### `enable_paste`

```duckstruct nocheck
f enable_paste(): string
```

Returns what has the terminal mark pastes, so each comes as one key: a
[`Key::Paste`](#key) from [`keys`](#keys), rather than a key for each character. An editor can then put a
paste in as it is, rather than act on each newline in it as Enter.

[`disable_paste`](#disable_paste) turns it off. A program that ends in [raw mode](#raw) has it
turned off for it.

### `enter_alternate`

```duckstruct nocheck
f enter_alternate(): string
```

Returns what switches to the alternate screen: a blank screen of the program's own, which
[`leave_alternate`](#leave_alternate) leaves, showing what was on the screen before. Full-screen
programs (editors, pagers) draw on it, so the shell's lines are as they were when they end.

### `fg`

```duckstruct nocheck
f fg(color: Color): string
```

Returns what sets the colour of the text written after it. [`reset`](#reset) puts it back.

```duckstruct
use term::{ fg, reset, Color }

print(fg(Color::Red) + "error" + reset() + ": not found")   // "error" in red
```

### `hide_cursor`

```duckstruct nocheck
f hide_cursor(): string
```

Returns what hides the cursor. [`show_cursor`](#show_cursor) shows it again; a terminal doesn't
when the program ends.

### `italic`

```duckstruct nocheck
f italic(): string
```

Returns what makes the text written after it italic. [`reset`](#reset) puts it back.

### `keys`

```duckstruct nocheck
f keys(): Task<Option<[Key]>>
```

Returns the keys pressed since the last call, once there's at least one, or `Option::None`
once stdin has ended. In [raw mode](#raw) each key comes as soon as it's pressed. Otherwise
the terminal sends a line at a time, once Enter is pressed, with the Enter as a key.

It reads stdin as `os::stdin().read()` does, so other tasks run while it waits. Use one or
the other: what one reads, the other doesn't get.

What it reads is decoded with [`decode`](#decode). A paste whose end hasn't come, or a
sequence cut short after its first parameter (a mouse report, say), is waited for, so it comes
whole rather than as two halves.

### `leave_alternate`

```duckstruct nocheck
f leave_alternate(): string
```

Returns what switches back from the alternate screen, to what was on the screen before
[`enter_alternate`](#enter_alternate).

### `move_to`

```duckstruct nocheck
f move_to(row: number, col: number): string
```

Returns what moves the cursor to `row` and `col`, counted from 0. Row 0 is the top, and column
0 the left. A position past the edge is taken as the edge.

```duckstruct
use term::{ move_to, clear }

print(clear() + move_to(0, 0) + "top left")
```

### `raw`

```duckstruct nocheck
f raw(): Result<Raw, NotATerminal>
```

Puts the terminal in raw mode, and returns a [`Raw`](#raw-type) to put it back with. In raw
mode:

- what's typed isn't shown, and comes a key at a time ([`keys`](#keys)) rather than a line at
  a time;
- Ctrl-C, Ctrl-Z, Ctrl-S and Ctrl-\ are keys, rather than stopping or pausing the program: a
  program in raw mode decides what they do;
- output is as it was, so a `print` still ends its line.

The terminal is put back when the program ends, whether by returning, by `os::exit`, or by a
signal that ends it, so a program that stops in raw mode doesn't leave the shell without
echo. A program that handles a signal itself ([`os::on_signal`](../os/#on_signal)) puts it back in
its handler.

Calling it again while the terminal is raw returns another `Raw` for the same mode.

**Errors:** [`NotATerminal`](#notaterminal) when stdin isn't a terminal: a pipe, a file, or
nothing.

### `reset`

```duckstruct nocheck
f reset(): string
```

Returns what puts colours and styles back as they were: the terminal's own colours, and no
bold, dim, italic, underline, reverse or strike.

### `reverse`

```duckstruct nocheck
f reverse(): string
```

Returns what swaps the colour and background of the text written after it, as a selection is
often shown. [`reset`](#reset) puts it back.

### `show_cursor`

```duckstruct nocheck
f show_cursor(): string
```

Returns what shows the cursor, after [`hide_cursor`](#hide_cursor).

### `size`

```duckstruct nocheck
f size(): Option<Size>
```

Returns how big the terminal is, if there's one: stdout's, or else stdin's. `Option::None`
when neither is a terminal. A terminal can be resized at any time: `os`'s
[`Signal::Winch`](../os/#signal) comes when it is.

```duckstruct
use term::{ size }

print(size())   // e.g. Option::Some { value: Size { rows: 24, cols: 80 } }
```

### `strike`

```duckstruct nocheck
f strike(): string
```

Returns what strikes through the text written after it. [`reset`](#reset) puts it back.

### `underline`

```duckstruct nocheck
f underline(): string
```

Returns what underlines the text written after it. [`reset`](#reset) puts it back.

```duckstruct
use term::{ underline, italic, reset }

print(underline() + "title" + reset() + " " + italic() + "aside" + reset())
```

## Types

### `Color`

```duckstruct nocheck
pub enum Color {
  Black, Red, Green, Yellow, Blue, Magenta, Cyan, White,
  Default,                                  // the terminal's own colour
  Rgb { r: number, g: number, b: number },  // each 0 to 255
  Indexed { n: number },                    // 0 to 255
}
```

A colour of text or of its background, for [`fg`](#fg) and [`bg`](#bg). The eight named
colours are shown as each terminal's theme has them. `Rgb` is shown exactly by most terminals
today, and as the nearest colour they have by the others.

`Indexed` is one of the 256 colours nearly every terminal has: 0 to 7 are the eight named
colours, 8 to 15 bright ones, 16 to 231 a cube of 6 reds by 6 greens by 6 blues
(`16 + 36 * r + 6 * g + b`, each 0 to 5), and 232 to 255 greys from dark to light.

```duckstruct
use term::{ fg, reset, Color }

print(fg(Color::Indexed { n: 208 }) + "orange" + reset())
```

### `Key`

```duckstruct nocheck
pub enum Key {
  Char { c: string },       // a character typed, with or without Shift
  Ctrl { c: string },       // a letter (in lowercase), or one of @ [ \ ] ^ _ and space, with Ctrl
  Alt { c: string },        // a character typed with Alt
  Enter, Tab, BackTab, Backspace, Esc,
  Up, Down, Left, Right, Home, End, PageUp, PageDown, Insert, Delete,
  F { n: number },          // F1 to F12
  Mod { key: Key, shift: boolean, ctrl: boolean, alt: boolean },  // one of the above, held
  Mouse { mouse: Mouse },   // after enable_mouse()
  Paste { text: string },   // after enable_paste()
  Unknown { bytes: bytes }, // bytes that aren't a key it knows
}
```

A key pressed, or what the mouse did, or a paste, as [`keys`](#keys) and [`decode`](#decode)
read them. `BackTab` is Shift-Tab. Ctrl-I, Ctrl-M and Ctrl-H are `Tab`, `Enter` and `Backspace`,
as a terminal sends the same for each, and Ctrl-space is `Ctrl { c: " " }`.

`Mod` is a key that isn't a character (an arrow, Home, Delete, F5) with Shift, Ctrl or Alt
held: Shift-Up is `Key::Mod { key: Key::Up, shift: true, ctrl: false, alt: false }`. A pattern
can leave out what it doesn't care about, and [`plain`](#keyplain) drops the modifiers for a
program that doesn't care about any:

```duckstruct
use term::{ decode, Key }

let k = decode(b"\x1b[1;2A")[0]
print(match k {
  Key::Mod { key: Key::Up, shift: true } => "select up",
  _ => "something else",
})                  // select up
print(k.plain())    // Key::Up
```

#### `Key.plain`

```duckstruct nocheck
f plain(self): Key
```

Returns the key without the modifiers held with it: the `key` of a `Key::Mod`, and any other
key as it is.

### `Mouse`

```duckstruct nocheck
pub struct Mouse {
  action: MouseAction,
  button: number,     // 0 left, 1 middle, 2 right; 0 for the wheel
  row: number,        // from 0 at the top
  col: number,        // from 0 at the left
  shift: boolean,
  ctrl: boolean,
  alt: boolean,
}
```

What the mouse did, and where. It's in a [`Key::Mouse`](#key): which button, where (counted
as [`move_to`](#move_to) counts), and whether Shift, Ctrl or Alt was held. A drag is reported for
each character the mouse moves over with a button down.

### `MouseAction`

```duckstruct nocheck
pub enum MouseAction { Press, Release, Drag, ScrollUp, ScrollDown }
```

What the mouse did: a button pressed, let go, or held down while it moved, or the wheel turned
up or down. Turning the wheel sideways isn't one: it's [`Key::Unknown`](#key).

### `NotATerminal`

```duckstruct nocheck
pub struct NotATerminal {}
```

Says that stdin isn't a terminal, so it can't be put in raw mode. Its `message()` is "stdin
isn't a terminal".

### `Raw` (type)

```duckstruct nocheck
pub opaque struct Raw
```

The terminal in raw mode, until it's restored. [`raw`](#raw) returns one.

#### `Raw.restore`

```duckstruct nocheck
f restore(self): boolean
```

Puts the terminal back as it was before raw mode. Returns whether it was raw: `false` if it
had been put back already.

### `Size` (type)

```duckstruct nocheck
pub struct Size { rows: number, cols: number }
```

How big the terminal is, in characters: how many rows, and how many columns in each.

## Notes

### Esc

The Esc key and the keys a terminal sends as sequences (arrows, Home, F1) both start with the
same byte, `\x1b`. A terminal sends a key's whole sequence at once, so [`decode`](#decode)
takes an Esc with nothing after it as the Esc key, and one followed by more as the start of
what follows. Over a slow connection a sequence can come in two parts. [`keys`](#keys) waits for
the rest of one cut short after its parameters have started (`\x1b[1;`), but not of one cut
right after the Esc: that reads as Esc, and the rest as other keys.

## See also

- [`os`](../os/) for stdin, `stdout().write()`, and `Signal::Winch`.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/terminal.md).
