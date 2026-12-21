# Terminal: raw mode, keys and drawing

Status: built, natively (issue #57). Not in JavaScript. Flag parsing, which the issue also
asks for, is separate: see `flags.md`.

## Goal

`os` gets a program that reads lines and prints lines. A terminal UI (a picker, a progress
bar, an editor, a dashboard) owns the screen: it reads each key as it's pressed, knows how big
the screen is, and moves the cursor and colours text to draw. Many also take the mouse, and
pastes as text rather than as keys.

```duckstruct nocheck
use term::{ raw, keys, size, move_to, fg, reset, Color, Key }
```

## What you'd write

| | What it does |
|---|---|
| `raw()` | raw mode: no echo, a key at a time, Ctrl-C a key; a `Raw` whose `restore()` puts it back |
| `keys().await` | the keys pressed since the last call, as `Key`s: with modifiers (`Key::Mod`), the mouse (`Key::Mouse`) and pastes (`Key::Paste`) |
| `decode(bytes)` | the keys in bytes a terminal sent |
| `size()` | `Option<Size>`, its rows and columns |
| `k.plain()` | the key without its modifiers |
| `move_to`, `clear`, `fg`, `bg`, `bold`, `italic`, `underline`, `reset`, `enter_alternate`, `hide_cursor`, ... | text to write, that a terminal takes as an instruction |
| `enable_mouse()`, `enable_paste()` | text that has the terminal report the mouse, and mark pastes |

## Decisions

### 1. One `__term` leaf in C; everything else in Duckstruct

Only raw mode and the size need the C library (`termios`, `TIOCGWINSZ`). They're one leaf,
`__term(what)`, in `term.c`, linked into programs that call it. Reading keys is `os::stdin`'s
read, and decoding them, and the escape codes for drawing, are Duckstruct in `term.ds`, so
they're the same everywhere and tested without a terminal.

### 2. Raw mode keeps output as it was

`cfmakeraw` also turns off output processing, after which `\n` moves down without going back to
the left, and every `print` would need `\r\n`. Raw mode here changes only input: no echo, no
line editing, no signals from Ctrl-C, Ctrl-Z or Ctrl-\, no flow control from Ctrl-S, and
Enter arrives as `\r` (which `decode` reads as `Key::Enter`, as it does `\n`).

### 3. The terminal is put back, however the program ends

A program that ends in raw mode would leave the shell without echo. The first `raw()` saves
the terminal's settings and registers putting them back:

- at `exit`, which returning from `main` and `os::exit` both call (`atexit`);
- on a signal that would end the program (`SIGHUP`, `SIGINT`, `SIGQUIT`, `SIGTERM`, and the
  crashes `SIGABRT`, `SIGSEGV`, `SIGBUS`, `SIGFPE`): the handler puts it back, then lets the
  signal do what it would have. A signal the program already handles (`os::on_signal`) is
  left to its handler.

`restore()` puts it back sooner, for a program that goes on after its UI.

### 4. A lone Esc is the Esc key

Esc, and the sequences a terminal sends for arrows, Home or F1, all start with `\x1b`. Many
libraries wait a few milliseconds after an Esc to see whether more follows. A terminal writes a
key's sequence at once, so a read that ends with an Esc has the Esc key, and one with more
after it has a sequence: no timer. Over a slow link a sequence can arrive split, and its start
reads as Esc; the cost is small next to a delay on every Esc.

An Esc before a character is Alt with it (`Key::Alt`), as terminals send Alt.

What `keys()` reads can still end partway through a sequence, after its parameters have started
(`\x1b[<0;3`), or partway through a paste: then it reads again before decoding, so each comes
whole. That's safe to wait for, as the rest is on its way; an Esc alone isn't (above).

### 5. Modifiers wrap the key

Ctrl-Up comes as `\x1b[1;5A`: the key, then what was held. It's
`Key::Mod { key: Key::Up, shift: false, ctrl: true, alt: false }`, a variant holding the key
rather than three booleans on every variant, so `Key::Up` stays `Key::Up` and a pattern says
only what it needs (`Key::Mod { key: Key::Up, shift: true }`). Characters keep `Key::Ctrl` and
`Key::Alt`, as terminals send those differently (a control byte, an Esc before it). The cost:
a program matching only `Key::Up` no longer gets Shift-Up as Up, as it did when modifiers were
dropped; `k.plain()` gives that back.

### 6. The mouse and pastes come as keys

A terminal sends both on stdin, among the keys and in order with them, so they're `Key`
variants (`Mouse`, `Paste`) from the same `keys()` rather than a second stream. The mouse uses
the SGR reports (mode 1006: `\x1b[<b;col;row` then `M` or `m`), which have no limit on the
size of the screen and say which button was let go; with mode 1002, a drag is reported, but not
a mouse that moves with no button down. A paste is one `Key::Paste` with its text as sent, so
an Esc or newline in it isn't taken as a key.

Turning them on is text to write, like the rest of the drawing. If the program ends with them
on, the shell would be sent mouse reports, so `term.c` writes what turns both off when it puts
the terminal back at exit or on a signal, if stdout is a terminal. It does that only when the
program ends in raw mode: one that called `restore()` has said it's done with the terminal.

### 7. Drawing is text

The drawing functions return strings rather than writing: the program puts a frame together and
writes it once, with `os::stdout().write()` (no newline) or `print`. They don't keep the cursor
or colour state; a program that wants a screen buffer builds it on top. Styles (bold, dim,
italic, underline, reverse, strike) are one function each, and `reset()` turns them all off:
there's no function to turn off one, as the codes for that are the ones terminals agree on
least. `Color::Indexed` is the 256-colour palette, which terminals without 24-bit colour have.

### 8. Native only

A browser has no terminal. `use term` in a JavaScript build is the `module::native_only`
error, with its own help.

## How it works

- **`term.c`** (`ds_term`): `tcgetattr` and `tcsetattr` on stdin, saving the settings once;
  `atexit` and `sigaction` for putting them back; `ioctl(TIOCGWINSZ)` on stdout, then stdin, for
  the size. Linked when the program calls `ds_term` (`Needs.term`), beside `net.c`, which
  `keys()` reads stdin with.
- **Lowering:** `__term` is a `StrMethod` leaf, `Term`, a call of `ds_term`, as `os`'s
  `__os_info` calls `ds_system_info`.
- **`term.ds`:** `decode` walks the bytes with a `while` (no recursion, so a big paste can't run
  out of stack), each step reading one key and how many bytes it was.

## Tests

- `tests/programs/term_keys.ds`, without a terminal: decoding characters of one to four bytes,
  Enter, Tab, Backspace, Ctrl and Alt keys, a lone Esc, arrows in either cursor mode and with
  modifiers, each form of Home, End, Insert, Delete and the page keys, F1 to F12, Shift-Tab,
  unknown and cut-off sequences, and bytes that aren't UTF-8; modifiers on arrows, `~` keys and
  F1, and `plain()`; mouse presses, releases, drags, the wheel and Ctrl, and reports it doesn't
  know; pastes, with keys around them and one cut short; the drawing functions' text; and
  `size()` and `raw()` refused.
- `term_drives_a_real_terminal` (`tests/programs.rs`), on a pseudo-terminal of 24 by 80: the
  size, keys one at a time without echo, Ctrl-C as a key, a paste and a mouse report each split
  over two reads and still read whole, Ctrl-Up, `restore()`, and the terminal put back (with
  the mouse and pastes turned off) when the program exits in raw mode and when `SIGTERM` ends
  it.

## Later

- The mouse moving with no button down (mode 1003), and the wheel tipped sideways.
- Windows (`SetConsoleMode`), once there's a Windows build.
