# Windows: a window on the screen, and its input

Status: built, natively for Linux and macOS, and in a page. Asked for in
[#47](https://github.com/jharrilim/duckstruct/issues/47). Run on Linux only so far (X11, on a
virtual display): macOS uses the same code, but for where SDL is found, and hasn't been tried.
The user docs are `site/src/content/docs/docs/reference/window.md`.

## Goal

`gfx` draws pixels, but nothing showed them: a program could write a PNG. Games, and a GUI
toolkit ([#46](https://github.com/jharrilim/duckstruct/issues/46)), need a window on the screen,
what's done with the keyboard, mouse and gamepads in it, and a picture shown in it many times a second.
They also need tests that run with no screen.

## Decisions

### 1. SDL 3, loaded when the first window is opened

SDL has windows, keyboards, mice and text input on every system, so there's one runtime,
`window.c`, rather than one for each. (Finding and loading SDL is in `sdl.c`, which [audio](audio.md) has too.) It's a new third-party dependency, approved (December 2026).

| Choice | For | Against |
| --- | --- | --- |
| **SDL 3, with `dlopen`** | One C file. Building needs nothing. A program that opens no window doesn't need it, and one that can't be opened is an `Err` | It has to be installed where the program runs, and Ubuntu 24.04 and Debian 12 have no package |
| SDL 3, bundled as SQLite is | Nothing to install | A great many files to carry, built differently for each system |
| SDL 3, linked | The usual way | Building needs it too, in the test image as well |
| Our own code for X11 and Cocoa | Nothing to install, small for a game | Input methods, the clipboard, scaled screens and Wayland, each once per system |

Bundling it can come later with no change to programs.

A library in the program's own folder is taken before one that's installed, so a game can be
given to someone who has no SDL: a folder with two files in it. That's what most programs that
use SDL do. The folder is where the program's file really is (`/proc/self/exe`,
`_NSGetExecutablePath`), not where it was started from. One there that can't be loaded falls back
to the installed one, and its reason is only reported when there's neither. On macOS an app's
`Frameworks` folder counts too.

`window.c` declares what it uses of SDL itself, rather than including its headers, so those
aren't needed to build either. The declarations were compared with the headers of 3.4.22 by the C
compiler: each field's place, each constant, and each function's type. SDL keeps its ABI within
version 3, and nothing newer than 3.2 is used.

### 2. The program goes round the loop

`events()` never waits, `next_frame()` does, and the loop is a `while` with the program's state.
There are no callbacks. That's how Duckstruct programs keep state, and it's the shape an
immediate-mode toolkit wants.

`next_frame()` is a task that sleeps, so other tasks run meanwhile. It doesn't wait for the
display with vsync, which would hold up the thread's other tasks for most of each frame. Frames are
due a period apart, not a period after the last one ended, so a late one doesn't make the rest
late. On a virtual display, 600 frames came 16.667 ms apart on average, and at most 17.8.

It returns how long the last frame was, as nearly every caller needs that.

### 3. Events agree with what else is asked

`is_down()` and `size()` are as of the last `events()`, not as of now. `events()` takes each event
out of the window's queue, and that's what changes them. So a program never sees a key held whose
`KeyDown` it hasn't had, and a hidden window works the same way.

A key is tracked by where it is on the keyboard. What it was when it was pressed is what it is
when it's let go of, so changing the layout meanwhile leaves no key held for ever.

SDL has one queue for all windows. Reading any window's events puts each in its own window's queue.

### 4. Closing is up to the program

The close button is an event, so a program can ask whether to save first. The window stays open
until `close()`. A program that ignores it can't be closed that way, which the first example in the
docs shows how to avoid.

SDL would also turn Ctrl-C into such an event, and close-the-last-window into a second one: it's
told not to (`SDL_NO_SIGNAL_HANDLERS`, `SDL_QUIT_ON_LAST_WINDOW_CLOSE`), so Ctrl-C ends the program
or goes to `os::on_signal`, as in any other.

### 5. An image is fitted to the window

`show` draws an image as large as fits with its shape kept. So a game can draw a small picture in
a large window, and a toolkit one of the window's size. It's enlarged as squares unless asked
otherwise, as small pictures are mostly pixel art. At some sizes a row of the window falls right
between two of the image's, and rounding gave one part of it to each; it's read from 1/64 of a
pixel further on, so that the whole row goes one way. What was shown last is drawn again when the
system says it needs to be.

### 6. Keys are what they type without Shift

`Key::Char { c: "a" }` is the A key of the layout in use, which is what a shortcut wants. The
text typed is separate (`Event::Text`), and only comes when asked for: with SDL that turns on
input methods, which take keys a game wants. SDL's own options make the number pad's keys the
ones they stand for, and letters Latin on a keyboard whose aren't.

### 7. A hidden window is the same without SDL

`Window::hidden` has the same queue and state, in the same C, with no SDL window. `send` puts
events in, and `shown` returns the last picture. Its frames don't wait and are always a 60th of a
second, so a test of a game takes the same steps every time.

### 8. A window belongs to the program's first thread

macOS only lets a process's first thread have windows, so that's the rule everywhere: opening one
on another thread is an `Err`. A `Window` can't be given to a thread, which is a compile error, as
for a database.

### 9. The clipboard is a window's, and only read when asked

There's one clipboard for the whole system, but `clipboard()` and `set_clipboard(text)` are a `Window`'s methods:
SDL has to be started for either, and a hidden window then has one of its own, so a test neither reads nor changes
the user's. What's read comes as bytes, since another program may have put anything there, and any that aren't UTF-8
become `�`. There's no event for it changing, as reading it unasked is what systems warn people of.

### 10. A unit looks as large on every screen

Systems show things larger on a fine screen in two ways, and SDL passes both on. macOS and Wayland enlarge what a
window shows: a window of 640 is 640 of SDL's units there, and 1,280 pixels, if it asks for them. X11 and Windows
enlarge nothing, and tell a program by how much it should: 640 of SDL's units are 640 pixels, half as large as was
meant. So the module's unit is one that's as large on each: `scale()` pixels, SDL's "display scale". `window.c` turns
SDL's units into it, opens a window that many times larger on X11, and always asks for the pixels, as `show` fits an
image to them anyway. A program that doesn't ask for `pixels()` draws what it always did.

### 11. In a page, a window is a canvas

The same module, with the same queue and numbers, over the browser instead of SDL (`js/window.js`). So `ui`, and any
program written for a native window, runs in a page with nothing changed.

- **The frame is the browser's.** Natively the program sleeps until one is due. In a page `requestAnimationFrame` says
  when, which can't be put as a time to sleep for, so `next_frame` waits for another leaf there (`__window_turn`):
  `window.js.ds` and `window.native.ds` have a line each, and the rest of the module is shared.
- **A resizable window covers the page.** There's no border to drag, and a program that can be any size wants what
  there is. A page with more in it says where with `<canvas data-window>`, rather than the program, which is the same one
  natively. That's an attribute, and not an id for a program to give, for that reason.
- **Text comes by a hidden `<textarea>`,** which is what input methods, dead keys and a phone's keyboard work with. It has
  the focus only while `text_input` is on. The keys are heard on it and on the canvas alike.
- **Which key it is** is the browser's name for it, or what it types without Shift. The browser doesn't say that while
  Shift is held, so it's what the same key was seen to type before, or what `getLayoutMap` says (Chromium's), or else
  that of a US keyboard.
- **The browser keeps its shortcuts.** The window takes a key from the browser unless Ctrl or Cmd is held, and then only
  for selecting, undoing and moving in a text.
- **The clipboard is what was pasted.** Reading it needs a permission and a wait, which `clipboard()` has no way to say.
  Pasting needs neither. Its event comes in the same task as its key, so before any frame that reads that key.
- **Letting go of Cmd lets go of the other keys.** On a Mac, a browser says nothing of a key that's let go of while Cmd is held.
- **Pixels are the browser's count** (`devicePixelContentBoxSize`), as at 150% an edge of the canvas can be inside one, where
  rounding a size gives one more or less than there are, and the picture would be stretched by it.

`gfx` was too slow for it: the brick breaker took 80 ms for a frame of 960 by 720. It takes 9 (2 to 4 natively), in Node:
see [gfx.md](gfx.md).

### 12. Text that's being composed is the program's to show

An input method's half-made text comes as `Event::Composing`, and nothing else shows it. The other way is to leave it to the
input method, which puts it in a small window of its own, away from the text it's going into. But a page has only the first,
and it's what's expected of a text field. SDL is told so with a hint (`SDL_IME_IMPLEMENTED_UI`).

The systems differ in when they say it's over, so `window.c` and `window.js` see to it that programs needn't care:

- **An empty `Composing` always comes before the `Text`** that came of it, once, and when the window loses the keyboard or
  text input is turned off. One that ends nothing is left out.
- **Keys pressed meanwhile don't come.** A Mac tells of them as well as giving them to the input method, and Enter would then
  both settle a word and end the line.
- **The caret is always in the text.** Some systems don't say where it is, and it's then at the end.

In a locale that isn't UTF-8, X11 can't say what's composed, and passes SDL no text. SDL 3.4.22 crashes on that. So the hint
is only given in one that is, and in others the input method shows it itself.

Where the caret is comes from the program (`text_input_at`), since only it knows. In a page, the hidden `<textarea>` is put there.

### 13. The pointer's shape is a window's, and hiding one isn't closing it

SDL has one pointer for the whole program. Two windows would each have to set it again when the pointer comes in, so
`window.c` does. The shapes are the system's, by SDL's numbers, which are CSS's names as well.

`set_visible(false)` keeps everything, and a picture shown meanwhile is drawn when it's seen again. In a page it's the canvas's
`display`, so the page closes up around it. Its size is then 0, which isn't told: a hidden window natively keeps its own.

### 14. What's in the picture is told apart from it

A screen reader can't read a picture, so `describe` takes what's in it as nodes: a flat array, each with an id, a role and a place. They're the window's and not `ui`'s, so that a
game can say its score and its buttons too. In a page each is an element over the canvas, kept for as long as its id is, since a screen reader loses
its place when one is replaced. They're `opacity: 0`, and lie over the canvas: a phone's screen reader says what's under a finger, and asks the browser what that is. So they get what the mouse and fingers do, which is
taken as the canvas's. A press of one is the pointer's, and its click then says nothing more; a click with no pointer before it, or with one that's of no kind, is `Ask::Press`. A list that's open is
described after the rest, so it's on top as it is in the picture. A text input that has the keyboard is found by the `<textarea>`, which on a phone is as large as the input is. Elsewhere it's at the caret,
for input methods.

The browser's focus follows the program's, as that's what a screen reader follows. For a text input it's on the `<textarea>` that's typed into, which was
empty and now holds the program's text and what's selected. So what's typed is what's new in it, and any other change is `Ask::Write`.
The same goes for what's selected in it: neither keys nor the mouse get to it, so when that isn't as the program had it, something else moved it, and it's `Ask::Select`. That's looked for before
each frame puts the program's own back too, as the browser may only say so after.

Natively, SDL has nothing for this, and each system has its own interface. That's left to a package, so that neither those nor a library for them (AccessKit)
is the standard library's. The window gives it `system()`, the handle to attach to; opening out of sight, as some have to be attached to first; and what was described, once
`keep_described` asks for it, so a program without such a package pays nothing. It's asked for after each frame rather than called back, as everything else in the module is, and `descriptions()`
says cheaply whether it's another. The handle is numbers, so `window` needs none of the language's pointers.

The leaves take and give one text with the parts between separators, which is quick on both backends and needs no new kind of leaf.

### 15. How the user has their system set is one value

`preferences()` has all that's known of what the user wants programs to look like, as of the last `events()`, with one event for when any of it changes. What isn't known is as usual, rather
than an `Option`, as a program would do the same for both.

In a page they're CSS's (`prefers-color-scheme`, `prefers-contrast: more` or `forced-colors`), and the size of `font: medium` over 16, which is what the browser's own setting changes. They're looked
up at each `events()`, which takes about 5 µs in Chromium and needs no listeners.

Natively SDL says light or dark. It has nothing for contrast or the size of text (3.4), so `preferences.c` asks each system:

- **Linux:** the desktop portal's settings, over D-Bus, which is where SDL has dark from: `contrast` of `org.freedesktop.appearance`, and GNOME's own `text-scaling-factor`. libdbus is loaded with
  `dlopen`, as SDL is, and does without when it's not there. The connection is one of its own, as SDL's can't be had. It asks as the first window opens, and waits for up to 0.3 s, so that the first
  frame is right; an answer that's later comes as a change. After that it's told of changes. A look at each `events()` takes about 1 µs.
- **macOS:** `accessibilityDisplayShouldIncreaseContrast`, by the Objective-C runtime. There's nothing public to ask for the size of text.

On X11, GNOME puts the size of text into the screen's dots per inch (`Xft.dpi`), and SDL takes that for the window's scale. So all is larger there already, and `text_scale` stays 1, or text would be
larger twice.

### 16. Gamepads are the window's, as keys are

Asked for in [#51](https://github.com/jharrilim/duckstruct/issues/51), which is about USB devices in general. SDL and browsers both have the same "standard" gamepad already, and what's done with one goes with what's done
with keys: to whichever window has the keyboard, in order with the rest, as of the last `events()`, and sent to a hidden window by a test. So they're `window`'s, and not a module of their own.

- **They're always on.** Starting SDL's gamepads took 2 to 5 ms with none there, and a look at each `events()` less than 1 µs. A call to ask for them would be one to forget.
- **What happened is worked out from how they are.** A browser has no events for buttons, only a list of how each gamepad is now. So `window.js` compares that with what it has told, and `window.c` does the same, which
  gives both the same rules: losing the keyboard lets go of everything, and a stick moves at most once for each `events()`. SDL has events for buttons too, and those are taken first, so that a button pressed and let go of
  within a frame isn't missed. In a page it would be.
- **Buttons are by where they are,** with SDL's names (`South`), since A is on the right of a Nintendo's and at the bottom of an Xbox's.
- **The dead zone is the module's.** Every game needs one, and one that forgets drifts. It's round, not one for each axis, so a stick pushed nearly straight up isn't pulled to it, and what's left is stretched to 0 to 1.
- **Its number is the first that's free,** as browsers do it, rather than SDL's, which goes up each time one is connected.
- **One the browser has no mapping for is left out,** as SDL leaves out what it doesn't know as a gamepad. Its buttons could be in any order.

## How it works

- **`window.c`:** a table of windows with generations, as `sqlite.c` has of databases. Linked,
  with `-ldl` on Linux, into programs that use the module.
- **`preferences.c`:** what the system knows of the user's preferences and SDL doesn't, for `window.c`.
- **Lowering:** each leaf (`__window_open`, ...) is an `Op::Window(WindowOp, args)`, a call of
  `ds_window_<op>` (`llvm/window.rs`).
- **`window.ds`:** the types, and turning the runtime's numbers into them and back. An event
  is a kind, five numbers and a text.

## Tests

- `tests/programs/window_hidden.ds`: every event and key sent and read back, `is_down`, focus,
  size, what's shown, the clipboard, frames, and closed windows. `window_image_size.ds` and `window_no_size.ds`
  stop the program.
- `tests/programs/window_described.ds`: nodes and what's asked of them come back as they were, in a hidden window. `tests/browser/programs/window_described.ds`: their elements,
  where the focus is, and what's typed, put right and selected in a text input. By hand, over Linux's accessibility bus: the caret moved and text selected, in Chromium and in `examples/screen-reader`.
- `window_calls_sdl` (`tests/programs.rs`; its locale is `C.UTF-8`, and once `C`): a stand-in for SDL (`tests/sdl/sdl3.c`) that writes
  down what it's called with and plays events. It checks each of SDL's events, two windows, the
  layout changed while a key is held, where an image is drawn, and the errors: no screen, an SDL
  that's too old, and another thread; and screens as a Mac's and X11's are at 200%. Then an SDL beside the program, one there that can't be
  loaded, and a program started through a link. The test image has no SDL, and no screen.
- `tests/browser/programs/window_page.ds`: a page's events as the window's, what's drawn, text, pasting, the page's own
  canvas, and closing. Those in memory run on JavaScript too, as `ui`'s do.
- `tests/browser/programs/window_preferences.ds`: the browser turned dark with more contrast while a page is open. `window_calls_sdl` has the system's look turned.
- `tests/browser/programs/window_touched.ds`: what's found at a place, a real press of it, and a screen reader's. By hand, in Chromium: every widget of `ui` found by asking over Linux's accessibility
  bus what's at its place, and pressed, dragged and typed into by the mouse, and by a finger as a phone has it. Not on a phone, nor with VoiceOver or TalkBack.
- `tests/programs/window_gamepads.ds`: every button and axis sent and read back, and gamepads that come and go. `window_reads_gamepads`: the stand-in's, with a button pressed and let go of within a frame, sticks at rest,
  a trigger near half way, the keyboard lost, and one in another's place. `tests/browser/programs/window_gamepads.ds`: a page's, with a made-up `navigator.getGamepads`, as Chromium has none here.
- By hand: a virtual gamepad of SDL 3.4.22's own, connected, used, shaken and taken away while a program ran. Not with a real one, on any system or in any browser.
- By hand, in Chromium: a larger size of text, and forced colours. With SDL 3.4.22 on a virtual X11 display, and on a virtual Wayland one (Weston), and a script in place of the desktop portal: dark, more contrast and larger text from the start, and changed while a window is open. Not on macOS, where only
  the call to a made-up Objective-C runtime was tried, nor with a real desktop.
- `window_asks_the_desktop`: a stand-in for libdbus and the desktop (`tests/sdl/dbus.c`), on Wayland and X11, and a desktop that knows nothing or never answers.
- By hand, in Chromium with real input (Playwright): the brick breaker, at 150% a page that writes down each event, and at
  200% `examples/todo`. An input method's text, and copying to the system's clipboard and pasting from it, were among them. Not in
  Firefox or Safari, nor on a phone.
- By hand, with SDL 3.4.22 on a virtual X11 display, with `xdotool`: keys, modifiers, the number
  pad, text, clicks, the wheel, resizing, a request to close, two windows, and Ctrl-C; at 100%, 150% and 200% (`Xft.dpi`); and on a virtual Wayland one at 200% (Weston). Not on macOS.
- By hand, with the same SDL on X11 and IBus: Korean composed in a program that writes down each event, and in `examples/todo`; the same in a
  `C` locale, where SDL crashed before; and a window hidden, given another picture and shown again, seen from outside (`xwininfo`). In Chromium: composing in
  a `ui` text input, where the input method's list would go, and the pointer over each widget. Not on Wayland or macOS.

## Later

- A gamepad's lights, touchpad and tilt, and what's written on its buttons, for a game to show. Going about in `ui` with one.
- Pictures on the clipboard, pointers of a program's own, full screen, and hiding or holding the mouse.
- Drawing while a window is being resized, which on macOS holds up the loop.
- Copying in Safari, which may only allow it while the key is being handled, and not at the next frame.
- Bundling SDL, or having `ds` put it beside the program.
