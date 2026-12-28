---
title: ui
description: Labels, buttons, checkboxes, sliders, text inputs and lists that scroll, in a window or a page.
tableOfContents:
  maxHeadingLevel: 4
---

Labels, buttons, checkboxes, sliders, text to type into and lists to scroll, in a [`window`](../window/).

```duckstruct nocheck
use ui::{ Ui, Theme, Typed }
```

**Backends:** both. See [Targets](../../cli/#targets). `ui` is a builtin module: `use ui::...`
means this one, not a `ui.ds` of your own. It needs what [`window`](../window/) needs, natively or
[in a page](../window/#in-a-page), and a [font](../font/) to write with.

It's *immediate*: a program goes through its whole interface each frame, and each widget says then what was
done with it. So there are no callbacks: what a button does is an `if` beside it. A `Ui` is a value, as
everything is, so each widget returns the next one:

- One that only draws returns a `Ui`, so they chain: `ui.heading("To do").label("Nothing yet.")`.
- One that's used returns it in a pair, with what was done: `let (ui, pressed) = ui.button("Add")`.
- One that changes something is given how it is now, and returns how it is after, for the program to keep:
  `let (ui, loud) = ui.checkbox("Play a sound", loud)`.

```duckstruct nocheck
use file::{ read_bytes }
use font
use ui::{ Ui }
use window::{ Window, Event }

let sans = font::parse(read_bytes("DejaVuSans.ttf").await?)?
let win = Window::open("Counter", 320, 160)?
let _ = while win.is_open() |(Ui::new(sans), 0)| |(ui, count)| {
  win.next_frame().await
  let ui = ui.begin(win)
  if ui.events().any(f(e) = e == Event::CloseRequested) { win.close() }

  let (ui, add) = ui.heading("Counter").label("Pressed ${count} times.").button("Add one")

  (ui.end(win), if add { count + 1 } else { count })
}
```

In a page, a font comes from where the page does, with the [`browser`](../browser/) module:

```duckstruct nocheck
use browser::{ window }
use font

let sans = font::parse(window.fetch("DejaVuSans.ttf").await?.array_buffer().await?)?
```

The widgets are a picture in a canvas, not elements of the page, so a screen reader finds nothing in them. For a page
that's mostly text and forms, use the page's own elements, with `browser`.

<img src="/duckstruct/ui/todo.png" width="420" alt="A to-do list in a window: a text input with &quot;Half typed words&quot; in it, the last of them selected, a button that says &quot;Add&quot;, and a list of things to do, each with a button that says &quot;Remove&quot; and a checkbox, one of them ticked">

[A to-do list](https://github.com/jharrilim/duckstruct/tree/main/examples/todo) is the whole program that's
pictured, with its tests.

## Index

### Types

| Name | Description |
| --- | --- |
| [`Theme`](#theme) | How an interface looks: how large its text is, and its colours. |
| [`Typed`](#typed) | What a text input holds now, and whether Enter was pressed in it. |
| [`Ui`](#ui) | An interface: this frame's widgets so far, and what's kept from the last frame. |

## Types

### `Theme`

```duckstruct nocheck
pub struct Theme {
  size: f64,          // of the text
  background: Color,
  text: Color,
  faint: Color,       // a text input's hint
  button: Color,
  hover: Color,       // a button with the pointer over it
  press: Color,       // a button that's held, and a list's bar
  field: Color,       // what's typed into
  border: Color,
  accent: Color,      // around what has the keyboard, a ticked checkbox, and a slider's line up to its knob
  selection: Color,
}
```

How an interface looks: how large its text is, and its [colours](../gfx/#color). Change one by building
on another: `Theme { ...Theme::dark(), accent: Color::hex("#1baf7a") }`.

#### `Theme::dark`

```duckstruct nocheck
f dark(size: number = 16): Theme
```

Returns light text on a dark background.

#### `Theme::light`

```duckstruct nocheck
f light(size: number = 16): Theme
```

Returns dark text on a light background.

### `Typed`

```duckstruct nocheck
pub struct Typed { text: string, entered: boolean }
```

What a text input holds now, and whether Enter was pressed in it. See
[`Ui.text_input`](#uitext_input).

### `Ui`

```duckstruct nocheck
pub opaque struct Ui
```

An interface: this frame's widgets so far, and what's kept from the last frame. That's which widget has the
keyboard, where the caret is, and how far down each list is. So a program carries it from each frame to the
next. Widgets go between [`begin`](#uibegin) and [`end`](#uiend), down the window from its top.

**Stops the program** when a widget is used outside of those.

#### `Ui.available_width`

```duckstruct nocheck
f available_width(self): f64
```

Returns how much room there is for the next widget, up to the window's right side, or the list's. In a
row, it's what's left of it.

#### `Ui.begin`

```duckstruct nocheck
f begin(self, win: Window): Ui
```

Starts a frame, with what has happened in `win` since the last. It takes the window's
[events](../window/#windowevents), so a program that wants them too asks for [`events`](#uievents).

**Stops the program** when the last frame has had no [`end`](#uiend).

#### `Ui.begin_row`

```duckstruct nocheck
f begin_row(self): Ui
```

Puts the widgets up to [`end_row`](#uiend_row) side by side. A label in a row is one line, level with the
buttons.

```duckstruct nocheck
let (ui, yes) = ui.begin_row().button("Yes")
let (ui, no) = ui.button("No")
let ui = ui.end_row()
```

#### `Ui.begin_scroll`

```duckstruct nocheck
f begin_scroll(self, id: string, height: number = 0): Ui
```

Puts the widgets up to [`end_scroll`](#uiend_scroll) in a list, seen through a space `height` high. With 0,
it's as high as there's room for in the window. The mouse's wheel scrolls it, and so does the bar beside it,
which is there when it doesn't all fit. When Tab goes to a widget that's out of sight, the list scrolls to
it. See [Ids](#ids) for `id`.

Every widget in the list is gone through each frame, seen or not. A few thousand rows is as many as a frame
has time for.

#### `Ui.button`

```duckstruct nocheck
f button(self, text: string, id: string = ""): (Ui, boolean)
```

Returns whether the button was pressed, with the next `Ui`: with the mouse, or with Enter or the space bar when
it has the [keyboard](#the-keyboard). The mouse's button has to go down and up on it. Its id is its
`text` unless it's given one: see [Ids](#ids).

#### `Ui.checkbox`

```duckstruct nocheck
f checkbox(self, text: string, checked: boolean, id: string = ""): (Ui, boolean)
```

Shows a box that's ticked when `checked`, with `text` beside it, and returns whether it's ticked after this frame,
with the next `Ui`. A click on the box or its text turns it, and so do Enter and the space bar when it has the
[keyboard](#the-keyboard). Its id is its `text` unless it's given one: see [Ids](#ids).

```duckstruct nocheck
let (ui, loud) = ui.checkbox("Play a sound", app.loud)
let app = App { ...app, loud }
```

#### `Ui.end`

```duckstruct nocheck
f end(self, win: Window): Ui
```

Ends the frame, and shows it in `win` if it looks different from the last. Nothing is shown in a window
that's closed.

**Stops the program** when a row or a list hasn't been ended.

#### `Ui.end_row`

```duckstruct nocheck
f end_row(self): Ui
```

Ends the row that [`begin_row`](#uibegin_row) started. What's next goes below it.

**Stops the program** when there's none, or a list in it hasn't been ended.

#### `Ui.end_scroll`

```duckstruct nocheck
f end_scroll(self): Ui
```

Ends the list that [`begin_scroll`](#uibegin_scroll) started.

**Stops the program** when there's none, or a row in it hasn't been ended.

#### `Ui.events`

```duckstruct nocheck
f events(self): [Event]
```

Returns what happened in the window since the last frame, for what isn't a widget's: a request to
close it, or a shortcut. They're all there, those that widgets used too.

#### `Ui.heading`

```duckstruct nocheck
f heading(self, text: string): Ui
```

Writes `text`, half as large again as a [label](#uilabel).

#### `Ui.label`

```duckstruct nocheck
f label(self, text: string): Ui
```

Writes `text`, in as many lines as it takes to fit. In a row, it's in one line.

#### `Ui::new`

```duckstruct nocheck
f new(font: Font, theme: Theme = Theme::light()): Ui
```

Returns an interface that writes with `font`. Make one before the first frame.

#### `Ui.slider`

```duckstruct nocheck
f slider(self, id: string, value: number, from: number, to: number, step: number = 0, width: number = 0): (Ui, f64)
```

Shows a knob to slide between `from` and `to`, that's at `value`, and returns where it is after this frame, with the
next `Ui`. It goes by `step` from `from`, or with 0 anywhere between. With a `width` of 0 it's as wide as there's
room for. See [Ids](#ids) for `id`.

It shows no number, so put a label beside it:

```duckstruct nocheck
let (ui, volume) = ui.begin_row().label("Volume").slider("volume", app.volume, 0, 100, step=1, width=200)
let ui = ui.label("${volume}").end_row()
let app = App { ...app, volume }
```

The knob can be dragged, and a click beside it brings it there. When the slider has the
[keyboard](#the-keyboard):

| | |
| --- | --- |
| The right and up arrows, and the left and down ones | Go a step on, and back: with no `step`, a hundredth of the way |
| Page Up and Page Down | Go 10 steps |
| Home and End | Go to `from` and `to` |

A `value` that's outside the ends, or between two steps, is returned as it is until the knob is moved.

**Stops the program** when `to` is below `from`, or `step` is below 0.

#### `Ui.space`

```duckstruct nocheck
f space(self, size: number): Ui
```

Leaves room with nothing in it, `size` high, or `size` wide in a row.

#### `Ui.text_area`

```duckstruct nocheck
f text_area(self, id: string, text: string, height: number = 0, width: number = 0, hint: string = ""): (Ui, string)
```

Shows any number of lines of text to type into, that holds `text`, and returns what it holds after this frame, with
the next `Ui`. With a `height` or a `width` of 0 it's as large as there's room for. `hint` is shown when it's empty.
See [Ids](#ids) for `id`.

```duckstruct nocheck
let (ui, note) = ui.text_area("note", app.note, height=200, hint="Dear diary")
let app = App { ...app, note }
```

A line that's too long goes on in the next, broken [where lines of text are](../unicode/#line_breaks), after a space mostly, which changes nothing in the text. What doesn't fit
is scrolled to, with the wheel, the bar or the caret.

Its keys are those of [`text_input`](#uitext_input), and:

| | |
| --- | --- |
| Enter | Starts a new line |
| The up and down arrows, Page Up and Page Down | Go up and down |
| Home and End | Go to the ends of the line |
| Ctrl-Home and Ctrl-End, or Cmd with up and down | Go to the ends of the text |
| Three clicks | Select a paragraph |

Tab goes on to the next widget, so it can't be typed. A tab in the text, pasted say, is as wide as four spaces. Line
breaks are returned as `"\n"`, however they're given.

A long text is no slower to type in than a short one, up to a few hundred thousand characters, unless it's all one
paragraph.

#### `Ui.text_input`

```duckstruct nocheck
f text_input(self, id: string, text: string, width: number = 0, hint: string = ""): (Ui, Typed)
```

Shows a line of text to type into, that holds `text`, and returns what it holds after this frame, with the
next `Ui`. The program keeps the text, and gives it back in the next frame. With a `width` of 0 it's as wide as
there's room for. `hint` is shown when it's empty. See [Ids](#ids) for `id`.

```duckstruct nocheck
let (ui, name) = ui.text_input("name", app.name, hint="Your name")
let app = App { ...app, name: name.text }
if name.entered { print("Hello, ${app.name}") }
```

Its keys are the usual ones:

| | |
| --- | --- |
| The arrows, Home and End | Move the caret |
| Ctrl or Alt with an arrow | Moves it by a word |
| Shift with any of those, or dragging the mouse | Selects |
| Ctrl-A or Cmd-A, or three clicks | Selects all of it |
| Two clicks | Select a word |
| Ctrl or Cmd with C, X or V | Copies what's selected, cuts it, or pastes |
| Ctrl-Insert, Shift-Delete, Shift-Insert | The same three |
| Ctrl-Z or Cmd-Z | [Undoes](#undoing) what was done last |
| Shift with those, or Ctrl-Y | Does it again |

It holds one line, and [`text_area`](#uitext_area) any number. A line break that's given, typed or pasted becomes a space, but for those at the end of what's
pasted, which are left out.

## Notes

### Languages

Text is shown in the scripts that [`font`](../font/#how-text-is-placed) can place, if the interface's font has them. A label or a line of
text that starts with a letter of Arabic or Hebrew goes from right to left, and is put at the right of the room there is for it. The widgets
themselves stay where they are.

The caret goes by [characters as a person counts them](../unicode/#graphemes), so a letter and its accents, or an emoji of
several parts, are gone over and erased as one. In a line from right to left, the left arrow goes on in the text, and the right one
back. A word is as [`unicode`](../unicode/#words) has it, and going by words passes over the punctuation between them.

What an [input method](../window/#input-methods) is putting together, for Japanese say, is shown in the text with a line under it,
and is only part of the text once it's settled.

### Ids

A widget is known from one frame to the next by its id, which is any text. When an id is used
again in a frame, the second widget is told apart by coming second. That's fine for two buttons that say
"Browse", but in a list that things are taken out of, what was third becomes second, and would have the keyboard in
its place. So give widgets in a list ids of their own:

```duckstruct nocheck
let (ui, remove) = ui.button("Remove", id="remove ${item.id}")
```

### The pointer

It's a hand over a button, a checkbox and a slider, and a text cursor over a text input and a text area. Elsewhere it's an arrow.
For another shape over something of a program's own, call [`set_cursor`](../window/#windowset_cursor) after
[`end`](#uiend), in each frame that the pointer is over it.

### The keyboard

Tab goes on to the next widget that can be used, and Shift-Tab back to the one before. A click on a text input or a
slider goes to it, and a click anywhere else leaves it. The one that has the keyboard has a line around it.

### Undoing

What's typed is undone a word at a time, and what's erased in one go. Each text input and text area has its own, kept
for as long as it's there in every frame, and forgotten when the program gives it another text than it returned: when it's
cleared after Enter, say. The last 200 are kept, or fewer of a very long text.

### Testing

A [hidden window](../window/#windowhidden) needs no screen, so a test can
[`send`](../window/#windowsend) it clicks and keys, go round a frame, and look at the program's state. Its
[clipboard](../window/#windowset_clipboard) is its own, so a test can paste too. What
was drawn is in [`shown`](../window/#windowshown).

### What it doesn't do yet

- Bold and coloured text, line numbers, and finding text.
- Menus, choices of one from several, columns and images.
- Screen readers.

## See also

- [`window`](../window/), for what's done in the window besides.
- [`font`](../font/), for where the text's font comes from.
- [`unicode`](../unicode/), for the characters and words that the caret goes by.
- [`gfx`](../gfx/), for drawing of your own.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/ui.md).
