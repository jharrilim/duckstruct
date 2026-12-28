---
title: ui
description: Labels, buttons, choices, sliders, text inputs, menus, images, columns and lists that scroll, in a window or a page.
tableOfContents:
  maxHeadingLevel: 4
---

Labels, buttons, choices, sliders, text to type into, menus, images, columns and lists to scroll, in a [`window`](../window/).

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

The widgets are a picture in a canvas, with elements over it that only [a screen reader](#screen-readers) finds. For a page that's
mostly text and forms, use the page's own elements, with `browser`.

<img src="/duckstruct/ui/todo.png" width="420" alt="A to-do list in a window: a text input with &quot;Half typed words&quot; in it, the last of them selected, a button that says &quot;Add&quot;, and a list of things to do, each with a button that says &quot;Remove&quot; and a checkbox, one of them ticked">

[A to-do list](https://github.com/jharrilim/duckstruct/tree/main/examples/todo) is the whole program that's
pictured, with its tests.

<img src="/duckstruct/ui/widgets.png" width="460" alt="A window with two menus, File and Edit, and below them two columns. In the first are three radio buttons, with Medium chosen, and a select that's open, with PNG ticked and JPEG lit. In the second is a picture of a duck.">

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
  press: Color,       // a button that's held
  field: Color,       // what's typed into
  border: Color,      // around fields and checkboxes, and a list's bar
  accent: Color,      // around what has the keyboard, a ticked checkbox, and a slider's line up to its knob
  selection: Color,
  outline: Option<Color> = Option::None,   // around a button, when its own colour isn't enough to tell it by
}
```

How an interface looks: how large its text is, and its [colours](../gfx/#color). Change one by building
on another: `Theme { ...Theme::dark(), accent: Color::hex("#1baf7a") }`.

In those that `ui` has, whatever is read stands out from what's behind it by 4.5 to 1 or more, and the edges of fields and checkboxes by 3 to 1, as the
[accessibility guidelines for the web](https://www.w3.org/TR/WCAG22/#contrast-minimum) ask. Keep to that in colours of your own.

#### `Theme::dark`

```duckstruct nocheck
f dark(size: number = 16): Theme
```

Returns light text on a dark background.

#### `Theme::high_contrast`

```duckstruct nocheck
f high_contrast(size: number = 16, dark: boolean = false): Theme
```

Returns black text on white, or with `dark` white on black, for people who need things to stand out more. All that's read stands out by 7 to 1 or more, and buttons have a line around
them.

<img src="/duckstruct/ui/contrast.png" width="640" alt="The same to-do list twice: black on white, and white on black. Its buttons and checkboxes have black outlines in the first and white ones in the second, and the text input being typed into has a thick blue one in both.">

[`Theme::preferred`](#themepreferred) picks it for those who have their system set so.

#### `Theme::light`

```duckstruct nocheck
f light(size: number = 16): Theme
```

Returns dark text on a light background.

#### `Theme::preferred`

```duckstruct nocheck
f preferred(win: Window, size: number = 16): Theme
```

Returns the one of these themes that's as the user has their [system set](../window/#windowpreferences): light, dark or high contrast. `size` is made larger as they have text.

[Not every system says all of it](../window/#windowpreferences), so let people choose in the program too. Set it before each frame, for the interface to turn when the system does:

```duckstruct nocheck
let ui = ui.set_theme(Theme::preferred(win)).begin(win)
```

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

#### `Ui.begin_columns`

```duckstruct nocheck
f begin_columns(self, shares: [number]): Ui
```

Puts the widgets up to [`end_columns`](#uiend_columns) in columns side by side, each as wide as its share of the room. With
`[1, 1]` there are two of the same width, and with `[1, 2]` the second is twice as wide as the first. Widgets go down the first
column until [`next_column`](#uinext_column).

```duckstruct nocheck
let (ui, size) = ui.begin_columns([1, 2]).radios("size", ["Small", "Large"], app.size)
let ui = ui.next_column().image(app.picture).end_columns()
```

A column can have rows, lists and more columns in it. Its widgets are as wide as it at most, so a label goes on in the next line, and
[`available_width`](#uiavailable_width) is the column's.

**Stops the program** when `shares` is empty, or one isn't above 0.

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
f button(self, text: string, id: string = "", name: string = ""): (Ui, boolean)
```

Returns whether the button was pressed, with the next `Ui`: with the mouse, or with Enter or the space bar when
it has the [keyboard](#the-keyboard). The mouse's button has to go down and up on it. Its id is its
`text` unless it's given one: see [Ids](#ids). `name` is what a [screen reader](#screen-readers) calls it, if that's not its `text`.

#### `Ui.checkbox`

```duckstruct nocheck
f checkbox(self, text: string, checked: boolean, id: string = "", name: string = ""): (Ui, boolean)
```

Shows a box that's ticked when `checked`, with `text` beside it, and returns whether it's ticked after this frame,
with the next `Ui`. A click on the box or its text turns it, and so do Enter and the space bar when it has the
[keyboard](#the-keyboard). Its id is its `text` unless it's given one: see [Ids](#ids). `name` is what a
[screen reader](#screen-readers) calls it, if that's not its `text`.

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

**Stops the program** when a row, a list or columns haven't been ended.

#### `Ui.end_columns`

```duckstruct nocheck
f end_columns(self): Ui
```

Ends the columns that [`begin_columns`](#uibegin_columns) started. What's next goes below the tallest of them. There may be columns that
nothing was put in.

**Stops the program** when there are none, or a row or a list in the last one hasn't been ended.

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
close it, or a shortcut. Those that widgets used are there too, but for what's done with the mouse and the keyboard while the list of a
[`menu`](#uimenu) or a [`select`](#uiselect) is open: Esc closes that, and does nothing else.

#### `Ui.heading`

```duckstruct nocheck
f heading(self, text: string): Ui
```

Writes `text`, half as large again as a [label](#uilabel).

#### `Ui.image`

```duckstruct nocheck
f image(self, image: Image, width: number = 0, height: number = 0, smooth: boolean = true, name: string = ""): Ui
```

Shows an [`Image`](../gfx/#image), with a unit of the window for each of its pixels, or smaller when there's less room than that. With a
`width` or a `height` it's as large as fits in that, larger than it is too. Its shape is always kept.

Its pixels are blended when it's shown at another size, or are squares with `smooth=false`, for pixel art. On a screen that
[shows things larger](../window/#sizes), an image with twice as many pixels, given half its width, is sharper.

`name` says what's in it, for a [screen reader](#screen-readers). One without a name is passed over, which is right for one that only decorates.

```duckstruct nocheck
use file::{ read_bytes }
use image

let duck = image::decode(read_bytes("duck.png").await?)?
let ui = ui.image(duck, width=200, name="A duck on a pond")
```

Read the file once, before the first frame. The image is kept at the size it's drawn for as long as it's seen, so a large one takes longer in its
first frame.

**Stops the program** when the image is smaller than 1 by 1.

#### `Ui.label`

```duckstruct nocheck
f label(self, text: string): Ui
```

Writes `text`, in as many lines as it takes to fit. In a row, it's in one line.

#### `Ui.menu`

```duckstruct nocheck
f menu(self, text: string, items: [string], id: string = "", name: string = ""): (Ui, Option<string>)
```

Shows a button that opens a list of `items`, and returns the one that was picked in this frame, with the next `Ui`. It's
`Option::None` in every other frame. Its id is its `text` unless it's given one: see [Ids](#ids). `name` is what a
[screen reader](#screen-readers) calls it, if that's not its `text`.

```duckstruct nocheck
let (ui, file) = ui.begin_row().menu("File", ["Open", "Save", "Quit"])
let (ui, edit) = ui.menu("Edit", ["Undo", "Redo"])
let ui = ui.end_row()
match file {
  Option::Some { value: "Quit" } => { win.close() },
  Option::Some { value: "Save" } => { save(app) },
  _ => {},
}
```

The list is over the rest of the window, and has the mouse and the keyboard while it's [open](#open-lists).

#### `Ui::new`

```duckstruct nocheck
f new(font: Font, theme: Theme = Theme::light()): Ui
```

Returns an interface that writes with `font`. Make one before the first frame.

#### `Ui.next_column`

```duckstruct nocheck
f next_column(self): Ui
```

Goes to the top of the next of the columns that [`begin_columns`](#uibegin_columns) started.

**Stops the program** when it was the last, or there are none, or a row or a list in it hasn't been ended.

#### `Ui.radios`

```duckstruct nocheck
f radios(self, id: string, options: [string], chosen: i32, name: string = ""): (Ui, i32)
```

Shows `options`, each with a round box before it, that of the one at `chosen` filled, and returns which is chosen after this frame,
with the next `Ui`. The first is 0, and -1 is that none is chosen yet. See [Ids](#ids) for `id`, and
[Screen readers](#screen-readers) for `name`.

```duckstruct nocheck
let sizes = ["Small", "Medium", "Large"]
let (ui, size) = ui.radios("size", sizes, app.size)
let app = App { ...app, size }
```

They go below each other, or side by side in a [row](#uibegin_row). Tab goes to all of them as one, and then the arrows go from one to the
next. For more than a handful, a [`select`](#uiselect) takes less room.

#### `Ui.select`

```duckstruct nocheck
f select(self, id: string, options: [string], chosen: i32, width: number = 0, hint: string = "", name: string = ""): (Ui, i32)
```

Shows the one of `options` at `chosen`, which opens a list of them all to pick from, and returns which is chosen after this
frame, with the next `Ui`. The first is 0. When `chosen` is -1 none is, and it shows `hint`. With a `width` of 0 it's as wide as the widest
option. See [Ids](#ids) for `id`, and [Screen readers](#screen-readers) for `name`.

```duckstruct nocheck
let (ui, country) = ui.select("country", countries, app.country, hint="Where to?")
let app = App { ...app, country }
```

The list is over the rest of the window, and has the mouse and the keyboard while it's [open](#open-lists).

#### `Ui.set_theme`

```duckstruct nocheck
f set_theme(self, theme: Theme): Ui
```

Returns the interface, looking like `theme` from the next widget on. What it holds, such as where the keyboard is and how far lists are scrolled, stays.

#### `Ui.slider`

```duckstruct nocheck
f slider(self, id: string, value: number, from: number, to: number, step: number = 0, width: number = 0, name: string = ""): (Ui, f64)
```

Shows a knob to slide between `from` and `to`, that's at `value`, and returns where it is after this frame, with the
next `Ui`. It goes by `step` from `from`, or with 0 anywhere between. With a `width` of 0 it's as wide as there's
room for. See [Ids](#ids) for `id`, and [Screen readers](#screen-readers) for `name`.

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
f text_area(self, id: string, text: string, height: number = 0, width: number = 0, hint: string = "", name: string = ""): (Ui, string)
```

Shows any number of lines of text to type into, that holds `text`, and returns what it holds after this frame, with
the next `Ui`. With a `height` or a `width` of 0 it's as large as there's room for. `hint` is shown when it's empty.
See [Ids](#ids) for `id`, and [Screen readers](#screen-readers) for `name`.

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
f text_input(self, id: string, text: string, width: number = 0, hint: string = "", name: string = ""): (Ui, Typed)
```

Shows a line of text to type into, that holds `text`, and returns what it holds after this frame, with the
next `Ui`. The program keeps the text, and gives it back in the next frame. With a `width` of 0 it's as wide as
there's room for. `hint` is shown when it's empty. See [Ids](#ids) for `id`, and [Screen readers](#screen-readers) for `name`.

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

### Open lists

The list of a [`menu`](#uimenu) or a [`select`](#uiselect) opens under it, or over it when there's no room there, with as many of the options
as fit in the window. One is picked with a click, by letting go of the mouse on it when the button was held since the list opened, or with
the keyboard:

| | |
| --- | --- |
| Enter, the space bar, and the up and down arrows | Open the list |
| The up and down arrows, Page Up and Page Down, Home and End | Go through it |
| A letter | Goes to the next option that starts with it |
| Enter or the space bar | Picks the one that's lit |
| Esc or Tab | Close the list |

A click anywhere else closes it, and does nothing else. The mouse's wheel scrolls it.

### Screen readers

In a page, a screen reader finds each widget: what it is, what it's called, how it is, and where the keyboard is. What it does with one, or
another tool that helps someone use the page, comes to the widget as a click would, so a program does nothing for that. In a native window,
it takes [a package](../window/#a-package-for-screen-readers).

A widget is called what it says. One that says nothing itself is called by the first of these that there is:

1. The `name` it's given.
2. What the label just before it says.
3. Its `hint`.
4. Its id.

So a name is only needed where those don't say enough by themselves, as with a button in each row of a list, or one that says "×":

```duckstruct nocheck
let (ui, volume) = ui.label("Volume").slider("volume", app.volume, 0, 100)
let (ui, remove) = ui.button("×", id="remove ${item.id}", name="Remove ${item.text}")
```

In a test, [`described`](../window/#windowdescribed) is what a [hidden window](../window/#windowhidden) was told, and
[`Event::Asked`](../window/#ask) does what a screen reader would. A widget's id there is the one it has here.

### The pointer

It's a hand over whatever can be pressed, a slider and an open list's options too, and a text cursor over a text input and a text area. Elsewhere it's an arrow.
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
- Menus in menus, and a menu of the right button's.
- Telling a screen reader what's in a native window.

## See also

- [`window`](../window/), for what's done in the window besides.
- [`font`](../font/), for where the text's font comes from.
- [`unicode`](../unicode/), for the characters and words that the caret goes by.
- [`gfx`](../gfx/), for drawing of your own.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/ui.md).
