---
title: window
description: A window on the screen or in a page - showing images in it, and what's done with the keyboard, mouse and gamepads there.
tableOfContents:
  maxHeadingLevel: 4
---

A window on the screen, or in a web page, for games and other programs that draw what they show: opening one,
showing [`gfx`](../gfx/) images in it, and what's done with the keyboard, the mouse and gamepads there.

```duckstruct nocheck
use window::{ Window, Event, Key }
```

**Backends:** both. See [Targets](../../cli/#targets). A native program needs
[SDL 3](#sdl) where it runs, [beside it](#sdl-beside-the-program) or installed, though not where
it's built. In JavaScript, a window is [a canvas in the page](#in-a-page).

A program goes round a loop, once for each frame: it waits until it's time for one with
[`next_frame`](#windownext_frame), reads what has happened with [`events`](#windowevents), and
shows a picture with [`show`](#windowshow). What it keeps between frames is the loop's state.

```duckstruct nocheck
use window::{ Window, Event, Key }
use gfx::{ Surface, Color }

f play(win: Window): Task<f64> =
  while win.is_open() |160.0| |x| {
    let ms = win.next_frame().await
    for e in win.events() match e {
      Event::CloseRequested => win.close(),
      Event::KeyDown { key: Key::Esc } => win.close(),
      _ => false,
    }
    let left = if win.is_down(Key::Left) { ms * 0.2 } else { 0.0 }
    let right = if win.is_down(Key::Right) { ms * 0.2 } else { 0.0 }
    let x = x + right - left
    let picture = Surface::of(320, 240, background=Color::hex("#10131a")).fill_circle(x, 120, 12, Color::white())
    win.show(picture.to_image())
    x
  }

let win = Window::open("A ball", 640, 480)?
play(win).await
```

## Index

### Types

| Name | Description |
| --- | --- |
| [`Ask`](#ask) | What can be asked of a node. |
| [`Button`](#button) | A button of the mouse. |
| [`Cursor`](#cursor) | A shape of the pointer. |
| [`Event`](#event) | Something that happened in a window. |
| [`Gamepad`](#gamepad) | A gamepad that's connected, and how it is. |
| [`Key`](#key) | A key of the keyboard. |
| [`Modifiers`](#modifiers) | Which of Shift, Ctrl, Alt and the system's key were held. |
| [`Node`](#node) | Something in the picture that a window shows, for those who can't see it. |
| [`PadAxis`](#padaxis) | Something on a gamepad that can be anywhere from one end to the other. |
| [`PadButton`](#padbutton) | A button of a gamepad, by where it is. |
| [`Preferences`](#preferences) | How the user has their system set, for what programs look like. |
| [`Role`](#role) | What a node is, and how it is. |
| [`Size`](#size) | How big a window is, without the title bar and the border around it. |
| [`Stick`](#stick) | Where a gamepad's stick is. |
| [`SystemWindow`](#systemwindow) | A window as its system has it. |
| [`Window`](#window) | An open window. |
| [`WindowError`](#windowerror) | Why a window couldn't be opened. |

## Types

### `Ask`

```duckstruct nocheck
pub enum Ask {
  Press,
  Focus,                                       // have the keyboard go to it
  Slide { to: f64 },                           // put a slider there
  Write { from: i32, to: i32, text: string },  // put `text` in place of characters `from` up to `to`
  Select { anchor: i32, caret: i32 },          // put the caret there, with what's from `anchor` to it selected
}
```

What can be asked of a [node](#node). It comes as `Event::Asked`, from a screen reader say.

### `Button`

```duckstruct nocheck
pub enum Button { Left, Middle, Right, Other { n: i32 } }
```

A button of the mouse. `Other` is one on its side, say, numbered from 4.

### `Cursor`

```duckstruct nocheck
pub enum Cursor {
  Arrow,
  Text,         // over text that can be selected or typed into
  Hand,         // over what can be pressed
  Crosshair, Move,
  ResizeEw,     // over an edge that can be dragged left and right,
  ResizeNs,     // or up and down,
  ResizeNwse,   // or a corner: the top left or the bottom right,
  ResizeNesw,   // or the other two
  NotAllowed,
  Wait,         // the program is busy,
  Progress,     // or is, but can still be used
}
```

A shape of the pointer. [`set_cursor`](#windowset_cursor) picks one, and the system says how each looks.

### `Event`

```duckstruct nocheck
pub enum Event {
  KeyDown { key: Key, held: Modifiers, repeat: boolean },
  KeyUp { key: Key, held: Modifiers },
  Text { text: string },
  Composing { text: string, caret: i32 },
  PointerMoved { x: f64, y: f64 },
  PointerDown { x: f64, y: f64, button: Button, clicks: i32, held: Modifiers },
  PointerUp { x: f64, y: f64, button: Button, held: Modifiers },
  PointerLeft,
  Scroll { x: f64, y: f64, dx: f64, dy: f64, held: Modifiers },
  Resized { width: i32, height: i32 },
  Rescaled { scale: f64 },
  PreferencesChanged { preferences: Preferences },
  Focus { focused: boolean },
  CloseRequested,
  Asked { id: string, what: Ask },
  PadConnected { pad: i32, name: string },
  PadDisconnected { pad: i32 },
  PadDown { pad: i32, button: PadButton },
  PadUp { pad: i32, button: PadButton },
  PadMoved { pad: i32, axis: PadAxis, to: f64 },
}
```

Something that happened in a window. [`Window.events`](#windowevents) returns them. Positions
are from the top left corner, in the units of the window's [`Size`](#size).

| Event | When it comes |
| --- | --- |
| `KeyDown` | A key is pressed. With `repeat`, it's been held long enough for the system to press it again. |
| `KeyUp` | A key is let go of, or the window stops getting the keyboard's keys while it's held. |
| `Text` | Text is typed, after [`text_input(true)`](#windowtext_input). It's as typed: with Shift, accents and input methods. |
| `Composing` | The text that's being [put together with an input method](#input-methods) changes. `text` is what it is now, with the caret `caret` characters into it, or `""` once that's over. |
| `PointerMoved` | The mouse moves in the window, or out of it with a button held. |
| `PointerDown` | A button of the mouse is pressed. `clicks` is 1, or 2 for the second click of a double click, and so on. |
| `PointerUp` | A button of the mouse is let go of. |
| `PointerLeft` | The mouse leaves the window. |
| `Scroll` | The wheel is turned: `dy` notches away from you (below 0, toward you), and `dx` to the right. A touchpad turns it by parts of a notch. |
| `Resized` | The window has another size. |
| `Rescaled` | The window has another [scale](#windowscale): it went to another screen, say. |
| `PreferencesChanged` | The user has their system set to other [preferences](#preferences): a dark look, say. |
| `Focus` | The window starts getting the keyboard's keys, or stops. |
| `CloseRequested` | Someone asks to close the window, with its close button say. It stays open until the program [closes](#windowclose) it. |
| `Asked` | Something other than the keyboard and the mouse asks for [`what`](#ask) to be done with the [node](#node) `id`, of those that [`describe`](#windowdescribe) was given. |
| `PadConnected` | The [gamepad](#gamepad) number `pad` can be used: for each there is as the window opens, and when another is connected. |
| `PadDisconnected` | It no longer can. What was held of it is let go of first. |
| `PadDown` | A [button](#padbutton) of a gamepad is pressed. |
| `PadUp` | A button of a gamepad is let go of, or the window stops getting the keyboard's keys while it's held. |
| `PadMoved` | A gamepad's stick or trigger is somewhere else: `to` is where that [axis](#padaxis) is now. |

A pattern can leave out the fields it doesn't need:

```duckstruct
use window::{ Window, Event, Key, Modifiers }

let win = Window::hidden(320, 240)
win.send(Event::KeyDown { key: Key::Char { c: "s" }, held: Modifiers { ...Modifiers::none(), ctrl: true }, repeat: false })

for e in win.events() {
  print(match e {
    Event::KeyDown { key: Key::Char { c: "s" }, held: { ctrl: true } } => "save",
    Event::KeyDown { key } => "another key",
    _ => "something else",
  })
}   // save
```

### `Gamepad`

```duckstruct nocheck
pub struct Gamepad {
  id: i32,              // its number, from 1
  name: string,
  held: [PadButton],    // the buttons that are held down
  left: Stick,
  right: Stick,
  left_trigger: f64,    // from 0 to 1, pulled all the way
  right_trigger: f64,
}
```

A gamepad that's connected, and how it is. [`Window.gamepads`](#windowgamepads) returns them. See [Gamepads](#gamepads).

#### `Gamepad.is_down`

```duckstruct nocheck
f is_down(self, button: PadButton): boolean
```

Returns whether `button` is held down.

### `Key`

```duckstruct nocheck
pub enum Key {
  Char { c: string },
  Enter, Tab, Backspace, Esc,
  Up, Down, Left, Right, Home, End, PageUp, PageDown, Insert, Delete,
  F { n: i32 },          // F1 to F24
  Shift, Ctrl, Alt,      // either of the two
  Meta,                  // Cmd on a Mac, and the Windows key elsewhere
  Other { code: f64 },   // any other, by SDL's number for it
}
```

A key of the keyboard. `Char` is one that types a character: what it types without Shift, so
the A key is `Key::Char { c: "a" }` whether or not Shift is held, and the space bar is
`Key::Char { c: " " }`. For the text that's typed, use [`Event::Text`](#event).

- **Letters are those on the keys** of the layout in use, so `Key::Char { c: "w" }` is somewhere
  else on a French keyboard. On one whose letters aren't Latin, they're those of a US keyboard.
- **The number pad's keys** are those they stand for: `Key::Char { c: "4" }` with Num Lock on,
  `Key::Left` with it off, and `Key::Enter`.
- **A letter's case doesn't matter** in a key given to [`is_down`](#windowis_down) or
  [`send`](#windowsend). What [`events`](#windowevents) returns has it in lowercase.

### `Modifiers`

```duckstruct nocheck
pub struct Modifiers { shift: boolean, ctrl: boolean, alt: boolean, meta: boolean }
```

Which of Shift, Ctrl, Alt and the system's key were held. `meta` is Cmd on a Mac, and the
Windows key elsewhere.

#### `Modifiers::none`

```duckstruct nocheck
f none(): Modifiers
```

Returns what it is with none of them held.

### `Node`

```duckstruct nocheck
pub struct Node {
  id: string,           // its own, from one time to the next
  role: Role,
  name: string,
  x: f64, y: f64,       // where it is, in the units of the window's size
  width: f64, height: f64,
  inside: string = "",  // the `id` of the node it's in, or "" for none
}
```

Something in the picture that a window shows, for those who can't see it. [`describe`](#windowdescribe) takes them.

A screen reader says the `name`, and then what it is and how it is. One that keeps its `id` stays the same thing to it, whatever else of it changes. One with
no size is out of sight, scrolled past say, and can be gone to all the same.

### `PadAxis`

```duckstruct nocheck
pub enum PadAxis { LeftX, LeftY, RightX, RightY, LeftTrigger, RightTrigger }
```

Something on a gamepad that can be anywhere from one end to the other. The first four are its [sticks'](#stick), from -1 to 1, and a trigger goes from 0 to 1.

### `PadButton`

```duckstruct nocheck
pub enum PadButton {
  South, East, West, North,       // the four on the right
  Back, Start, Guide,             // those in the middle
  Up, Down, Left, Right,          // the four on the left
  LeftShoulder, RightShoulder,
  LeftTrigger, RightTrigger,      // pulled half way, or more
  LeftStick, RightStick,          // the stick itself, pressed in
  Other { n: i32 },               // any other, by SDL's number for it
}
```

A button of a gamepad, by where it is. What's written on it differs from one to another:

| | Xbox | PlayStation | Nintendo |
| --- | --- | --- | --- |
| `South` | A | Cross | B |
| `East` | B | Circle | A |
| `West` | X | Square | Y |
| `North` | Y | Triangle | X |
| `Back` | View | Create, or Share | - |
| `Start` | Menu | Options | + |
| `Guide` | Xbox | PS | Home |

The system may keep `Guide` for itself. `Other` is a paddle at the back or a touchpad pressed in, say.

### `Preferences`

```duckstruct nocheck
pub struct Preferences {
  dark: boolean,            // light text on dark, rather than dark on light
  high_contrast: boolean,   // for things to stand out more
  text_scale: f64,          // how many times larger than usual text is to be: 1 is as usual
}
```

How the user has their system set, for what programs look like. [`Window.preferences`](#windowpreferences) returns them.

### `Role`

```duckstruct nocheck
pub enum Role {
  Label,     // text, which is its name
  Heading,
  Image,
  Button,
  Checkbox { checked: boolean },
  Radios,    // what radio buttons are in
  Radio { chosen: boolean },
  Select { text: string, open: boolean },   // a choice from a list, and what it says
  Choices,   // the list of a select that's open
  Choice { chosen: boolean },
  Menu { open: boolean },                   // a button that opens a list
  MenuItems, // that list
  MenuItem,
  Slider { value: f64, from: f64, to: f64, step: f64 },
  TextInput { text: string, caret: i32, anchor: i32, lines: boolean, hint: string },
}
```

What a [node](#node) is, and how it is.

What's selected in a `TextInput` goes from the character `anchor` to `caret`, and with `lines` it holds more than one line. A `Slider` with a `step` of 0 can be
anywhere from `from` to `to`.

### `Size`

```duckstruct nocheck
pub struct Size { width: i32, height: i32 }
```

How big a window is, without the title bar and the border around it. On a screen that shows
everything enlarged, a unit is larger than a pixel: see [Sizes](#sizes).

### `Stick`

```duckstruct nocheck
pub struct Stick { x: f64, y: f64 }
```

Where a gamepad's stick is. `x` goes from -1, all the way left, to 1, and `y` from -1, all the way up, to 1, as places in a window do. [Let go of](#gamepads), it's just 0, 0.

### `SystemWindow`

```duckstruct nocheck
pub enum SystemWindow {
  Cocoa { window: u64 },                  // an `NSWindow *`
  X11 { display: u64, window: u64 },      // a `Display *` and a `Window`
  Wayland { display: u64, surface: u64 }, // a `struct wl_display *` and a `struct wl_surface *`
}
```

A window as its system has it. [`Window.system`](#windowsystem) returns it, for [calling C](../../calling-c/) with. They're addresses, and X11's
number for the window, and are good until the window is closed.

### `Window`

```duckstruct nocheck
pub opaque struct Window
```

An open window. Copies of it are the same window. [`Window::open`](#windowopen) opens one on the
screen, and [`Window::hidden`](#windowhidden) one for tests.

A window belongs to the thread that opened it, so it can't be given to
[another](../thread/), and only the program's first thread can open one on the screen.

#### `Window.clipboard`

```duckstruct nocheck
f clipboard(self): string
```

Returns the text on the clipboard, or `""` when there's none, or it isn't text. Any program may have put it
there, so take it as you would a stranger's input. A [hidden window](#windowhidden) has a clipboard of its own.
In a page, it's [what was pasted last](#in-a-page).

A program that reads the clipboard only when it's asked to paste is what people expect, and some systems tell them
when one does.

#### `Window.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the window. It returns `true`, or `false` if it was closed already.

A closed window does nothing: `events` returns `[]`, `show` returns `false`, and `size` is 0 by
0. The windows still open when the program ends are closed.

#### `Window.cursor`

```duckstruct nocheck
f cursor(self): Cursor
```

Returns the pointer's shape in the window, as [`set_cursor`](#windowset_cursor) set it last. It's `Cursor::Arrow` before
that.

#### `Window.describe`

```duckstruct nocheck
f describe(self, nodes: [Node], focus: string = ""): boolean
```

Says what's in the picture, for those who can't see it, and returns whether anything was told. `nodes` are in the order they're read, each after the one
it's in, and `focus` is the `id` of the one that has the keyboard. It holds until the next call. [`ui`](../ui/) does this by itself.

In a page, a screen reader finds [an element](#in-a-page) for each. What's asked of one comes as `Event::Asked`, and it's up to the program to do it. A native
window tells the system nothing by itself, and returns `false` unless a package [asked for it to be kept](#a-package-for-screen-readers).

```duckstruct
use window::{ Ask, Event, Node, Role, Window }

let win = Window::hidden(320, 240)
win.describe([
  Node { id: "score", role: Role::Label, name: "Score: 10", x: 10, y: 10, width: 80, height: 20 },
  Node { id: "again", role: Role::Button, name: "Play again", x: 10, y: 40, width: 80, height: 24 },
], "again")

win.send(Event::Asked { id: "again", what: Ask::Press })
for e in win.events() {
  print(match e { Event::Asked { id: "again", what: Ask::Press } => "a new game", _ => "" })
}   // a new game
```

#### `Window.described`

```duckstruct nocheck
f described(self): [Node]
```

Returns the nodes that the window was given last by [`describe`](#windowdescribe). A native window on the screen has none before
[`keep_described`](#windowkeep_described).

#### `Window.described_focus`

```duckstruct nocheck
f described_focus(self): string
```

Returns the `id` of the node that has the keyboard, of those that [`described`](#windowdescribed) returns, or `""`.

#### `Window.descriptions`

```duckstruct nocheck
f descriptions(self): i32
```

Returns how many times [`describe`](#windowdescribe) has kept something. While that's the same, so is what [`described`](#windowdescribed) returns, which takes longer to ask for.

#### `Window.events`

```duckstruct nocheck
f events(self): [Event]
```

Returns what has happened in the window since the last call, in order. It doesn't wait: `[]`
is that nothing has.

Call it for every frame, even to do nothing with what it returns. That's when a program answers
the system, which says that one that doesn't has stopped responding.

#### `Window.gamepads`

```duckstruct nocheck
f gamepads(self): [Gamepad]
```

Returns the [gamepads](#gamepads) that are connected, as of the last [`events`](#windowevents), in the order of their numbers.

```duckstruct
use window::{ Window, Event, PadButton, PadAxis }

let win = Window::hidden(320, 240)
win.send(Event::PadConnected { pad: 1, name: "A gamepad" })
win.send(Event::PadMoved { pad: 1, axis: PadAxis::LeftX, to: -0.5 })
win.send(Event::PadDown { pad: 1, button: PadButton::South })
let _ = win.events()

for pad in win.gamepads() {
  print("${pad.id}: ${pad.left.x}")        // 1: -0.5
  print(pad.is_down(PadButton::South))     // true
}
```

#### `Window::hidden`

```duckstruct nocheck
f hidden(width: i32, height: i32, scale: number = 1): Window
```

Returns a window that's only in memory. It needs no screen and no SDL, so a test can say what
happens in it with [`send`](#windowsend), and look at the picture it's [`shown`](#windowshown).

With a `scale`, it's as it would be on a screen that [shows things larger](#sizes).

Its frames don't wait, and are always a 60th of a second, so a test takes the same steps each
time it's run.

**Stops the program** when `width` or `height` is below 1, or `scale` isn't above 0.

```duckstruct
use window::{ Window, Event, Key, Modifiers }
use gfx::{ Surface, Color }

// One frame of a program: white while the space bar is held.
f frame(win: Window) = {
  let _ = win.events()
  let color = if win.is_down(Key::Char { c: " " }) { Color::white() } else { Color::black() }
  win.show(Surface::of(2, 2, background=color).to_image())
}

test "it's white while the space bar is held" {
  let win = Window::hidden(320, 240)
  win.send(Event::KeyDown { key: Key::Char { c: " " }, held: Modifiers::none(), repeat: false })
  frame(win)
  match win.shown() {
    Option::Some { value } => assert(value.rgba[0] == 255),
    Option::None => assert(false),
  }
}
```

#### `Window.is_down`

```duckstruct nocheck
f is_down(self, key: Key): boolean
```

Returns whether `key` is held down, as of the last [`events`](#windowevents). It's what moves
something for as long as a key is held.

A key pressed and let go of between two frames isn't down in either: look for its `KeyDown` to
do something once for each press.

#### `Window.is_open`

```duckstruct nocheck
f is_open(self): boolean
```

Returns whether the window is open: `true` until the program [closes](#windowclose) it.

#### `Window.is_visible`

```duckstruct nocheck
f is_visible(self): boolean
```

Returns whether the window is open, and [`set_visible`](#windowset_visible) hasn't hidden it. One that's behind another,
or that the user has minimized, is still visible in this sense.

#### `Window.keep_described`

```duckstruct nocheck
f keep_described(self): boolean
```

Has a native window keep what [`describe`](#windowdescribe) gives it from now on, and returns whether the window is open. Any other window always does. It's for [a package that tells
screen readers](#a-package-for-screen-readers).

#### `Window.next_frame`

```duckstruct nocheck
f next_frame(self): Task<f64>
```

Waits until it's time for the next frame, and returns how many milliseconds it's been since the
last one. Other tasks run while it waits.

Frames come as often as the window's display shows one: about 60 times a second on most, and 120
or more on some. So move things by how long it's been, rather than by the same amount each
frame.

#### `Window::open`

```duckstruct nocheck
f open(title: string, width: i32, height: i32, resizable: boolean = false, visible: boolean = true): Result<Window, WindowError>
```

Opens a window on the screen, `width` by `height` inside. With `resizable=true`, its size can be
changed with the mouse. With `visible=false` it's out of sight until [`set_visible(true)`](#windowset_visible).

In a page it's [a canvas](#in-a-page): with `resizable=true`, one as large as all that's seen of the page.

**Errors:** [`WindowError::NoSdl`](#windowerror) when there's no [SDL 3](#sdl), and
`WindowError::Failed` when there's no screen, or no page, or when it isn't the program's first thread that
opens it.

**Stops the program** when `width` or `height` is below 1.

#### `Window.pixels`

```duckstruct nocheck
f pixels(self): Size
```

Returns how many pixels the window has across and down, as of the last [`events`](#windowevents). An image of this
size is [shown](#windowshow) as it is, as sharp as the screen can be. See [Sizes](#sizes).

#### `Window.preferences`

```duckstruct nocheck
f preferences(self): Preferences
```

Returns how the user has their [system set](#preferences), as of the last [`events`](#windowevents).

`false` and 1 are for what isn't known, too:

| | `dark` | `high_contrast` | `text_scale` |
| --- | --- | --- | --- |
| On Linux | The desktop's | The desktop's | GNOME's, on Wayland |
| On macOS | The system's | The system's | Not known |
| In a page | The browser's | The browser's | The browser's size for text, as 1 for 16 pixels |

On Linux it's what the desktop says by its portal (`xdg-desktop-portal`). In a window on X11, `text_scale` stays 1: a desktop that has larger text there has it in the window's
[`scale`](#windowscale), which makes all that's in the window larger.

When the user changes one, an [`Event::PreferencesChanged`](#event) comes. A [hidden window](#windowhidden) has what [`send`](#windowsend) gave it last in one.

```duckstruct
use window::{ Window, Event, Preferences }

let win = Window::hidden(320, 240)
print(win.preferences().dark)   // false
win.send(Event::PreferencesChanged { preferences: Preferences { dark: true, high_contrast: false, text_scale: 1.25 } })
let _ = win.events()
print(win.preferences())        // Preferences { dark: true, high_contrast: false, text_scale: 1.25 }
```

[`ui`](../ui/#themepreferred) has a theme for them.

#### `Window.rumble`

```duckstruct nocheck
f rumble(self, pad: i32, strong: number, weak: number, ms: number): boolean
```

Has the gamepad number `pad` shake for `ms` milliseconds, and returns whether it can. `strong` is how hard its large motor goes, which is felt as a thud, and `weak` its small one, a buzz: each from 0 to 1. It takes the
place of what the gamepad was doing, so with 0 for both it stops.

It can't when there's no such gamepad, or it has no motors, or the browser doesn't do it. In a page it's for 5 seconds at most, and a minute natively. In a [hidden window](#windowhidden) every gamepad can.

#### `Window.scale`

```duckstruct nocheck
f scale(self): f64
```

Returns how many pixels each unit of the window's size is across, as of the last [`events`](#windowevents): 1 on most
screens, 2 on a Mac's Retina display, and 1.25 or 1.5 on some. See [Sizes](#sizes).

It changes, with an [`Event::Rescaled`](#event), when the window goes to a screen with another, or the user picks one.

#### `Window.send`

```duckstruct nocheck
f send(self, event: Event): boolean
```

Puts `event` with what has happened in the window, as if it had. The next
[`events`](#windowevents) returns it, and [`is_down`](#windowis_down), [`size`](#windowsize) and
[`gamepads`](#windowgamepads) then agree with it. It returns `false` if the window is closed.

#### `Window.set_clipboard`

```duckstruct nocheck
f set_clipboard(self, text: string): boolean
```

Puts `text` on the clipboard, for any program to paste, and returns whether it was. It isn't when the window is
closed. A [hidden window](#windowhidden) has a clipboard of its own.

On Linux the text may go when the program ends, as the program that copied it is asked for it at each paste. A
desktop with a clipboard manager keeps it.

#### `Window.set_cursor`

```duckstruct nocheck
f set_cursor(self, cursor: Cursor): boolean
```

Has the pointer look like `cursor` while it's in the window, until the next call. Each window has its own. It returns
`false` if the window is closed, or the system has no such shape.

```duckstruct
use window::{ Window, Cursor }

let win = Window::hidden(320, 240)
win.set_cursor(Cursor::Crosshair)
print(win.cursor())   // Cursor::Crosshair
```

#### `Window.set_title`

```duckstruct nocheck
f set_title(self, title: string): boolean
```

Changes the window's title. It returns `false` if the window is closed.

#### `Window.set_visible`

```duckstruct nocheck
f set_visible(self, on: boolean): boolean
```

Hides the window with `false`, and shows it again with `true`. It returns whether it did: `false` if the window is closed.

A window that's hidden is still open. It keeps its size, its title and its picture, and can be given another to
[`show`](#windowshow) once it's seen again. Nothing is typed or clicked in it meanwhile. Its
[frames](#windownext_frame) go on.

```duckstruct
use window::{ Window }

let win = Window::hidden(320, 240)
win.set_visible(false)
print(win.is_visible())   // false
print(win.is_open())      // true
```

#### `Window.show`

```duckstruct nocheck
f show(self, image: Image, smooth: boolean = false): boolean
```

Shows an [`Image`](../gfx/#image) in the window, until the next one. It returns `false` if the
window is closed.

The image is drawn as large as fits in the window with its shape kept, in the middle, with black
around it and behind what's transparent. One of the window's own size fills it. A smaller one is
enlarged with each pixel a square, or with `smooth=true` blended into those beside it.

**Stops the program** when the image's `rgba` isn't `width * height * 4` bytes long, or the image
is smaller than 1 by 1.

#### `Window.shown`

```duckstruct nocheck
f shown(self): Option<Image>
```

Returns the last image a [hidden](#windowhidden) window was given to show. It's `Option::None`
before the first, and for a window on the screen.

#### `Window.size`

```duckstruct nocheck
f size(self): Size
```

Returns how big the window is, as of the last [`events`](#windowevents), in units that look about as large on any
screen. [`pixels`](#windowpixels) is its size in pixels.

It may not be what [`open`](#windowopen) asked for: some systems choose for themselves.

#### `Window.system`

```duckstruct nocheck
f system(self): Option<SystemWindow>
```

Returns what the system knows the window by, for a package that calls the system about it. It's `Option::None` for a [hidden window](#windowhidden), a closed one, in a page,
and on a system that isn't one of [`SystemWindow`](#systemwindow)'s.

#### `Window.text_input`

```duckstruct nocheck
f text_input(self, on: boolean): boolean
```

With `true`, has what's typed come as [`Event::Text`](#event) as well as keys, until it's called
with `false`. It returns `false` if the window is closed.

Turn it on while there's somewhere to type, and off for a game. While it's on, an
[input method](#input-methods) may take keys for itself.

#### `Window.text_input_at`

```duckstruct nocheck
f text_input_at(self, x: number, y: number, height: number): boolean
```

Says where text is being typed: `x` and `y` are the top of the caret, and `height` is how high it is. An
[input method](#input-methods) shows what it has to choose from beside it, rather than over it. It returns `false` if the
window is closed.

Call it when text starts being typed, and whenever the caret moves.

### `WindowError`

```duckstruct nocheck
pub enum WindowError {
  NoSdl { message: string },
  Failed { message: string },
}
```

Why a window couldn't be opened. `NoSdl` is that there's no [SDL 3](#sdl), or it's too old. `Failed`
is anything else, with SDL's own reason: there's no screen, say. `message()` returns the message
of either.

```duckstruct nocheck
use window::{ Window }

match Window::open("Ducks", 640, 480) {
  Result::Ok { value: win } => print(win.size()),
  Result::Err { error } => print(error.message()),   // e.g. No available video device
}
```

## Notes

### SDL

[SDL 3](https://libsdl.org) is what opens windows on each system. It's looked for when a program
opens its first window, so a program that opens none doesn't need it. Any 3.2 or later will do.
The one [beside the program](#sdl-beside-the-program) is taken first, and then one that's
installed.

| System | How to install it |
| --- | --- |
| macOS | `brew install sdl3` |
| Debian 13, Ubuntu 25.04, and later | `apt install libsdl3-0` |
| Fedora | `dnf install SDL3` |
| Arch | `pacman -S sdl3` |

On an older system, [build it](https://wiki.libsdl.org/SDL3/Installation).

### SDL beside the program

To give a program to someone who may not have SDL, put its library in the same folder as the
program, under the name the program looks for:

| System | Name |
| --- | --- |
| Linux | `libSDL3.so.0` |
| macOS | `libSDL3.0.dylib`, there or in an app's `Frameworks` folder |

The folder is the program's own, even when it's started from another or through a link. SDL's
[license](https://github.com/libsdl-org/SDL/blob/main/LICENSE.txt) allows this. The library has to be for the same kind
of machine as the program, and on Linux, for a system as old as the oldest it's to run on. When
one there can't be loaded, one that's installed is used instead.

### Sizes

A window's size, and the positions of the mouse in it, are in the same units. On most screens a unit is a pixel. On
one that shows everything larger, such as a Mac's Retina display, or any that's set to 150% or 200%, a unit is
several pixels, so a window of 640 by 480 looks about as large on each.

There, a picture of the window's size is enlarged with the rest, and looks soft. To be sharp, draw one of the window's
[`pixels`](#windowpixels), with everything [`scale`](#windowscale) times as large:

```duckstruct
use window::{ Window }
use gfx::{ Surface, Color, Transform }

f draw(win: Window) = {
  let { width, height } = win.pixels()
  let picture = Surface::of(width, height, background=Color::black())
    .transform(Transform::scale(win.scale(), win.scale()))
    .fill_circle(160, 120, 40, Color::white())
  win.show(picture.to_image())
}

let win = Window::hidden(320, 240, scale=2)
draw(win)
print(win.size())     // Size { width: 320, height: 240 }
print(win.pixels())   // Size { width: 640, height: 480 }
```

[`ui`](../ui/) does this by itself.

An image needn't be the window's size, so positions in it are the window's scaled. In a window of
640 by 480 that shows an image of 320 by 240, the mouse at (100, 50) is at (50, 25) in the image.

### Input methods

Japanese, Chinese, Korean and others have more characters than a keyboard has keys. They're typed with an input method,
which takes the keys for itself, puts characters together from them, and shows a list to choose from. Accents are often
typed that way too. For that to work, a program that has [`text_input`](#windowtext_input) on:

- **Shows what's being composed** where it will go, as `Event::Composing` has it, with a line under it. It isn't part of
  the text yet: it may still change, or be given up.
- **Adds what comes as `Event::Text`** to the text, as for any key. A `Composing` with a `text` of `""` always comes
  before it.
- **Says where the caret is**, with [`text_input_at`](#windowtext_input_at).

```duckstruct
use window::{ Window, Event }

struct Line { text: string, composing: string }

let win = Window::hidden(320, 240)
win.text_input(true)
win.send(Event::Composing { text: "に", caret: 1 })
win.send(Event::Composing { text: "にほん", caret: 3 })
win.send(Event::Composing { text: "", caret: 0 })
win.send(Event::Text { text: "日本" })

let line = for e in win.events() |Line { text: "", composing: "" }| |line| match e {
  Event::Composing { text } => Line { ...line, composing: text },
  Event::Text { text } => Line { ...line, text: line.text + text },
  _ => line,
}
print(line)   // Line { text: "日本", composing: "" }
```

The keys that the input method takes don't come as `KeyDown`. On Linux without Wayland, `Composing` only comes when the user's
locale is a UTF-8 one, as nearly all are. The input method shows what's composed by itself in others. [`ui`](../ui/) does
all of this in its text widgets.

### Gamepads

Any gamepad that the system knows works, with a cable or without. A program finds out about them in two ways, as with keys: [`events`](#windowevents) for something done once for each press, and
[`gamepads`](#windowgamepads) for how they are now, to move something for as long as a stick is pushed.

```duckstruct nocheck
for e in win.events() match e {
  Event::PadDown { button: PadButton::South } => jump(),
  Event::PadDisconnected => pause(),
  _ => {},
}
let push = match win.gamepads().first() { Option::Some { value } => value.left.x, Option::None => 0.0 }
```

- **Its number** is the first, from 1, that no other had when it was connected. So one whose batteries are changed has the number it had, if no other came meanwhile, and a game for two can go by it.
- **A stick that's let go of** is just 0, 0, though no real one comes back to exactly the middle: the first 15% of the way counts as none, and it goes smoothly from there to 1.
- **A trigger is a button too,** which is down from half way, until it's back to 40%.
- **What's done with one** is for the window that has the keyboard. Any other has them all as let go of.
- **In a page,** a browser only tells of a gamepad once a button of it has been pressed while the page is seen. One that the browser doesn't know the buttons of isn't told of.

### In a page

Compiled to JavaScript, a window is a `<canvas>`. The same program does for both: `ds compile --target js` builds one
that's for native programs [for a page](../../cli/#in-a-page) too.

- **Where it is.** It's put at the end of the page, `width` by `height`, or with `resizable=true` it covers all that's
  seen of the page, however large that is. A page can have a canvas for it instead, with `data-window`:

  ```html
  <canvas data-window style="width: 100%; height: 30rem"></canvas>
  ```

  A resizable window has the size the page gives that one. Each window that's opened takes the next such canvas.
- **Frames** are the browser's, so they stop while the page is in a tab that isn't seen, and the first after that is a
  long one.
- **The keyboard** is the window's while its canvas has the focus, as it does from the start unless it's the page's own
  canvas. The window's keys then do nothing else in the page, Tab among them. The browser keeps F5, F11, F12 and its
  shortcuts with Ctrl or Cmd, though a program is told of those keys too, if the browser doesn't act on them first.
- **A page can't see the clipboard**, only what's pasted. So [`clipboard`](#windowclipboard) returns what was pasted in
  the window last, or put there by the program: what's on the clipboard by the time the key for pasting arrives. A
  browser may not let a page copy unless someone has just pressed a key or clicked, and
  [`set_clipboard`](#windowset_clipboard) can return `true` before the browser has said no.
- **What it [describes](#windowdescribe)** is elements over the canvas that aren't seen, with ARIA's roles. The browser's focus goes to the one that has the
  keyboard. For a text input that has it, that's the element that's typed into, which holds its text, so what a phone's keyboard or
  another tool puts right there comes as `Ask::Write`, and a caret that a screen reader moves as `Ask::Select`.
- **A finger** is the mouse, with its left button. With a phone's screen reader on, it finds what's been described where it is, and pressing that comes as
  the pointer's press or as `Ask::Press`, as the screen reader has it.
- **Hiding the window** takes its canvas out of sight, and the space it had with it.
- **There's no close button,** so `CloseRequested` never comes. Closing the window takes its canvas out of the page, or
  leaves the page's own as it was.

In a [worker](../browser/#workers), or run with Node, there's no page, so [`open`](#windowopen) returns an error, and
[hidden windows](#windowhidden) work as they do anywhere.

### A package for screen readers

Telling a system's screen readers what's in a native window is left to packages, as each system has an interface of its own for it. A package calls that, or a library for it, and
has what it needs from the window:

- **[`system`](#windowsystem)** is what to attach to. Some have to be attached to before they're first seen: open the window with `visible=false`, and show it after.
- **[`keep_described`](#windowkeep_described)**, once, has the window keep what it's told. Then, after each frame, [`described`](#windowdescribed) and
  [`described_focus`](#windowdescribed_focus) are what's in it, if [`descriptions`](#windowdescriptions) has changed.
- **[`send`](#windowsend)** gives the program what was asked for, as `Event::Asked`.

```duckstruct nocheck
pub f update(win: Window, seen: i32): i32 = {
  if win.descriptions() != seen { tell(win.system(), win.described(), win.described_focus()) }
  for (id, what) in asked() { win.send(Event::Asked { id, what }) }
  win.descriptions()
}
```

[An example](https://github.com/jharrilim/duckstruct/tree/main/examples/screen-reader) has one in its folder, for Linux, over AccessKit.

### What it doesn't do yet

- Knowing how large the user wants text on macOS.
- Pictures and files on the clipboard, pointers of a program's own, hiding the pointer, and full screen.
- A gamepad's lights, its touchpad and how it's tilted, and what's written on its buttons.

## See also

- [`gfx`](../gfx/), to draw the images.
- [`ui`](../ui/), for buttons, lists and text to type into.
- [`audio`](../audio/), for sounds.
- [A brick breaker](https://github.com/jharrilim/duckstruct/tree/main/examples/brick-breaker), a
  whole game with its tests.
- [`term`](../term/), for programs that draw in the terminal.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/window.md).
