---
title: browser
description: What a page has - its document, elements and events - for programs compiled to JavaScript.
tableOfContents:
  maxHeadingLevel: 4
---

What a page has, for a program that runs in one: its document, the elements in it, and what's done
to them.

```duckstruct nocheck
use browser::{ document, window, Element }
```

**Backends:** JavaScript only. See [Targets](../../cli/#targets) and [In a page](../../cli/#in-a-page).

It has what browsers' own specifications define: some 1,000 types, with over 7,000 properties, methods and
constants. [Browser APIs](../browser-apis/) lists each API, with how much of it is here and how much
of that is tested. What's missing is mostly what gives a promise or takes options, `fetch` among it.

```duckstruct
use browser::{ document }
use task::{ channel }

let clicks: Channel<number> = channel()

let button = document.create_element("button")
button.add_event_listener("click", f(e) = clicks.send(e.detail))
document.body.expect("the page has no body").append(button)

while true |0| |count| {
  button.text_content = "clicked ${count} times"
  match await clicks.recv() {
    Option::Some { value } => count + 1,
    Option::None => break count,
  }
}
```

Everything has the name it has in JavaScript, in snake_case: `textContent` is `text_content`, and
`document.querySelector` is `document.query_selector`. Types and constants keep theirs: `HTMLElement`,
`gl.COLOR_BUFFER_BIT`. So what's written about them elsewhere, on
[MDN](https://developer.mozilla.org/docs/Web/API) say, is true here, and writing the JavaScript name is
an error that says the one to use.

A program has only what it uses: one that sets an element's text has nothing of the rest in its
JavaScript.

## Index

### Constants

| Name | Description |
| --- | --- |
| [`document`](#document) | Is the page the program is in. |
| [`window`](#window) | Is the window, or the tab, that the page is in. |

The types are the browser's, and aren't listed here: `use browser::{ HTMLInputElement }` has the one that
MDN calls `HTMLInputElement`.

## Constants

| Name | Description |
| --- | --- |
| [`document`](#document) | Is the page the program is in. |
| [`window`](#window) | Is the window, or the tab, that the page is in. |

## Types

After a member is its name in JavaScript, where that's another. One with a `let` can only be read, and
the others can be [set](#setting-a-property).

### `Document` (type)

```duckstruct nocheck
type Document: Node {
  title: string
  let url: string = "URL"
  let ready_state: string = "readyState"
  let hidden: boolean
  let document_element: Option<Element> = "documentElement"
  let head: Option<HTMLElement>
  body: Option<HTMLElement>
  let active_element: Option<Element> = "activeElement"
  f create_element(self, local_name: string): ElementOf<local_name> = "createElement"
  f get_element_by_id(self, id: string): Option<Element> = "getElementById"
  f query_selector(self, selectors: string): Option<Element> = "querySelector"
  f has_focus(self): boolean = "hasFocus"
}
```

Holds the page.

It inherits from [`Node`](#node), and it's what [`document`](#document) is.

### `Element`

```duckstruct nocheck
type Element: Node {
  let tag_name: string = "tagName"
  let local_name: string = "localName"
  id: string
  class_name: string = "className"
  inner_html: string = "innerHTML"
  let outer_html: string = "outerHTML"
  // An element always has text, which a document doesn't.
  text_content: string = "textContent"
  let child_element_count: i32 = "childElementCount"
  let first_element_child: Option<Element> = "firstElementChild"
  let last_element_child: Option<Element> = "lastElementChild"
  let previous_element_sibling: Option<Element> = "previousElementSibling"
  let next_element_sibling: Option<Element> = "nextElementSibling"
  let client_width: i32 = "clientWidth"
  let client_height: i32 = "clientHeight"
  scroll_top: f64 = "scrollTop"
  scroll_left: f64 = "scrollLeft"
  f get_attribute(self, name: string): Option<string> = "getAttribute"
  f set_attribute(self, name: string, value: string) = "setAttribute"
  f has_attribute(self, name: string): boolean = "hasAttribute"
  f remove_attribute(self, name: string) = "removeAttribute"
  f toggle_attribute(self, name: string, force?: boolean): boolean = "toggleAttribute"
  f matches(self, selectors: string): boolean
  f closest(self, selectors: string): Option<Element>
  f query_selector(self, selectors: string): Option<Element> = "querySelector"
  f append(self, nodes: ...(Node | string))
  f prepend(self, nodes: ...(Node | string))
  f before(self, nodes: ...(Node | string))
  f after(self, nodes: ...(Node | string))
  f replace_with(self, nodes: ...(Node | string)) = "replaceWith"
  f replace_children(self, nodes: ...(Node | string)) = "replaceChildren"
  f remove(self)
}
```

Is one tag of the page, with what's in it.

It inherits from [`Node`](#node). Its `text_content` is always a string.

### `ElementOf`

```duckstruct nocheck
type ElementOf = match {
  "button" => HTMLButtonElement,
  "input" => HTMLInputElement,
  _ => HTMLElement,
}
```

Says which type of element a tag makes.

[`Document`](#document-type)'s `create_element` returns one: `document.create_element("input")` is an [`HTMLInputElement`](#htmlinputelement). With a name the checker doesn't know, it's an `HTMLElement`.

### `Event`

```duckstruct nocheck
type Event {
  f new(type: string): Event
  let type: string
  let target: Option<EventTarget>
  let current_target: Option<EventTarget> = "currentTarget"
  let bubbles: boolean
  let cancelable: boolean
  let default_prevented: boolean = "defaultPrevented"
  let is_trusted: boolean = "isTrusted"
  let time_stamp: f64 = "timeStamp"
  f prevent_default(self) = "preventDefault"
  f stop_propagation(self) = "stopPropagation"
  f stop_immediate_propagation(self) = "stopImmediatePropagation"
}
```

Says that something happened.

`Event::new("saved")` makes one of your own, for `dispatch_event`.

### `EventOf`

```duckstruct nocheck
type EventOf = match {
  "auxclick" => PointerEvent,
  "blur" => UIEvent,
  "click" => PointerEvent,
  "contextmenu" => PointerEvent,
  "dblclick" => MouseEvent,
  "focus" => UIEvent,
  "keydown" => KeyboardEvent,
  "keyup" => KeyboardEvent,
  "mousedown" => MouseEvent,
  "mouseenter" => MouseEvent,
  "mouseleave" => MouseEvent,
  "mousemove" => MouseEvent,
  "mouseout" => MouseEvent,
  "mouseover" => MouseEvent,
  "mouseup" => MouseEvent,
  "pointercancel" => PointerEvent,
  "pointerdown" => PointerEvent,
  "pointerenter" => PointerEvent,
  "pointerleave" => PointerEvent,
  "pointermove" => PointerEvent,
  "pointerout" => PointerEvent,
  "pointerover" => PointerEvent,
  "pointerup" => PointerEvent,
  _ => Event,
}
```

Says which type of event each name is of.

A handler given to `add_event_listener` is called with one: that for `"click"` gets a [`PointerEvent`](#pointerevent).

### `EventTarget`

```duckstruct nocheck
type EventTarget {
  f new(): EventTarget
  f add_event_listener(self, type: string, listener: f(EventOf<type>)) = "addEventListener"
  f remove_event_listener(self, type: string, listener: f(EventOf<type>)) = "removeEventListener"
  f dispatch_event(self, event: Event): boolean = "dispatchEvent"
}
```

Is anything events are sent to.

See [Handlers](#handlers).

### `HTMLButtonElement`

```duckstruct nocheck
type HTMLButtonElement: HTMLElement {
  type: string
  name: string
  value: string
  disabled: boolean
}
```

Is a `<button>`.

It inherits from [`HTMLElement`](#htmlelement).

### `HTMLElement`

```duckstruct nocheck
type HTMLElement: Element {
  title: string
  lang: string
  dir: string
  hidden: boolean
  inert: boolean
  draggable: boolean
  tab_index: i32 = "tabIndex"
  inner_text: string = "innerText"
  let offset_parent: Option<Element> = "offsetParent"
  let offset_top: i32 = "offsetTop"
  let offset_left: i32 = "offsetLeft"
  let offset_width: i32 = "offsetWidth"
  let offset_height: i32 = "offsetHeight"
  f click(self)
  f focus(self)
  f blur(self)
}
```

Is an element of HTML, rather than of a picture in it, say.

It inherits from [`Element`](#element).

### `HTMLInputElement`

```duckstruct nocheck
type HTMLInputElement: HTMLElement {
  type: string
  name: string
  value: string
  value_as_number: f64 = "valueAsNumber"
  placeholder: string
  checked: boolean
  disabled: boolean
  required: boolean
  read_only: boolean = "readOnly"
  selection_start: Option<i32> = "selectionStart"
  selection_end: Option<i32> = "selectionEnd"
  f select(self)
}
```

Is an `<input>`.

It inherits from [`HTMLElement`](#htmlelement). `value` is a string whatever its `type` is, and `value_as_number` is `NaN` where it isn't a number's.

### `KeyboardEvent`

```duckstruct nocheck
type KeyboardEvent: UIEvent {
  f new(type: string): KeyboardEvent
  let key: string
  let code: string
  let repeat: boolean
  let is_composing: boolean = "isComposing"
  let alt_key: boolean = "altKey"
  let ctrl_key: boolean = "ctrlKey"
  let meta_key: boolean = "metaKey"
  let shift_key: boolean = "shiftKey"
}
```

Says which key was pressed or let go.

It inherits from [`UIEvent`](#uievent). `key` is what the key writes (`"a"`, `"Enter"`), and `code` which key it is, whatever the layout (`"KeyA"`).

### `MouseEvent`

```duckstruct nocheck
type MouseEvent: UIEvent {
  f new(type: string): MouseEvent
  let client_x: f64 = "clientX"
  let client_y: f64 = "clientY"
  let page_x: f64 = "pageX"
  let page_y: f64 = "pageY"
  let offset_x: f64 = "offsetX"
  let offset_y: f64 = "offsetY"
  let button: i32
  let buttons: i32
  let alt_key: boolean = "altKey"
  let ctrl_key: boolean = "ctrlKey"
  let meta_key: boolean = "metaKey"
  let shift_key: boolean = "shiftKey"
  let related_target: Option<EventTarget> = "relatedTarget"
}
```

Says where the mouse was, and which buttons and keys were held.

It inherits from [`UIEvent`](#uievent).

### `Node`

```duckstruct nocheck
type Node: EventTarget {
  let node_name: string = "nodeName"
  let is_connected: boolean = "isConnected"
  let owner_document: Option<Document> = "ownerDocument"
  let parent_node: Option<Node> = "parentNode"
  let parent_element: Option<Element> = "parentElement"
  let first_child: Option<Node> = "firstChild"
  let last_child: Option<Node> = "lastChild"
  let previous_sibling: Option<Node> = "previousSibling"
  let next_sibling: Option<Node> = "nextSibling"
  text_content: Option<string> = "textContent"
  f has_child_nodes(self): boolean = "hasChildNodes"
  f contains(self, other: Option<Node>): boolean
  f clone_node(self, subtree?: boolean): Node = "cloneNode"
  f append_child(self, node: Node): Node = "appendChild"
  f insert_before(self, node: Node, child: Option<Node>): Node = "insertBefore"
  f replace_child(self, node: Node, child: Node): Node = "replaceChild"
  f remove_child(self, child: Node): Node = "removeChild"
}
```

Is anything in the page's tree: the document, an element, or some text.

It inherits from [`EventTarget`](#eventtarget).

### `PointerEvent`

```duckstruct nocheck
type PointerEvent: MouseEvent {
  f new(type: string): PointerEvent
  let pointer_id: i32 = "pointerId"
  let pointer_type: string = "pointerType"
  let is_primary: boolean = "isPrimary"
  let width: f64
  let height: f64
  let pressure: f64
}
```

Says what a mouse, a finger or a pen did.

It inherits from [`MouseEvent`](#mouseevent), and a click is one.

### `UIEvent`

```duckstruct nocheck
type UIEvent: Event {
  f new(type: string): UIEvent
  let view: Option<Window>
  let detail: i32
}
```

Is an event of the person using the page.

It inherits from [`Event`](#event). A click's `detail` is how many there were in a row.

### `Window` (type)

```duckstruct nocheck
type Window: EventTarget {
  let document: Document
  name: string
  let inner_width: i32 = "innerWidth"
  let inner_height: i32 = "innerHeight"
  let scroll_x: f64 = "scrollX"
  let scroll_y: f64 = "scrollY"
  let device_pixel_ratio: f64 = "devicePixelRatio"
  f alert(self, message?: string)
  f confirm(self, message?: string): boolean
  f prompt(self, message?: string, initial?: string): Option<string>
  f request_animation_frame(self, callback: f(f64)): i32 = "requestAnimationFrame"
  f cancel_animation_frame(self, handle: i32) = "cancelAnimationFrame"
  f scroll_to(self, x: f64, y: f64) = "scrollTo"
}
```

Is what the page is in: its size, how far it's scrolled, and its dialogs.

It inherits from [`EventTarget`](#eventtarget), and it's what [`window`](#window) is.

## Constants

### `document`

```duckstruct nocheck
let document: Document
```

Is the page the program is in.

```duckstruct
use browser::{ document }

document.title = "Ducks"
match document.query_selector("#go") {
  Option::Some { value } => value.set_attribute("class", "ready"),
  Option::None => print("no #go"),
}
```

### `window`

```duckstruct nocheck
let window: Window
```

Is the window, or the tab, that the page is in.

```duckstruct
use browser::{ window }

print("${window.inner_width} by ${window.inner_height}")
window.add_event_listener("resize", f() = print(window.inner_width))
```

What JavaScript has without saying where from is here too: `window.navigator`, `window.local_storage`,
`window.set_timeout(...)`.

## Notes

### Setting a property

`=` sets a property of a browser object, as a statement:

```duckstruct
use browser::{ document }

let el = document.create_element("p")
el.id = "greeting"
el.text_content = "hello"
```

CSS's properties are set the same way, on an element's `style`: `el.style.background_color = "gold"`.

Only a browser object has properties that can be set. The language's own values never change: for a
struct's or an object's, [make another](../../syntax/) with `{ ...point, x: 1 }`.

### Making one

`new URL(text)` is `URL::new(text)`, and `URL.canParse(text)`, a function of the type's own, is
`URL::can_parse(text)`:

```duckstruct
use browser::{ URL, Event }

print(URL::new("https://example.com/a?b=1").pathname)   // /a
print(Event::new("saved").type)                         // saved
```

What a page is given by name is a type of its own: `document.create_element("canvas")` is an
`HTMLCanvasElement`. With a name the checker doesn't know, it's an `HTMLElement`.

### Numbers

Whole numbers are `i32` or `u32`. Those of 64 bits are `f64`, as JavaScript has them.

### What may not be there

What JavaScript says is `null` or `undefined` is an [`Option`](../prelude/#option), and so is what may be given
as `null`. Where you know it's there, [`expect`](../prelude/#optionexpect) is the shortest:

```duckstruct
use browser::{ document }

let body = document.body.expect("the page has no body")
body.append("some text")
body.insert_before(document.create_element("hr"), Option::None)   // at the end
```

### Which type it is

A type has all that the one it inherits from has, and fits where that one is wanted. `is` and `match`
tell which it is:

```duckstruct
use browser::{ document, Element, HTMLInputElement }

f typed(el: Element): string = match el {
  HTMLInputElement input => input.value,
  _ => el.text_content,
}

print(typed(document.create_element("input")))
```

`==` is whether two are the same one, and so are a map's keys and a set's values. A trait can't be
implemented for a browser type: make a struct that has the object, and implement it for that.

### Handlers

A function given to `add_event_listener` is called with the event, whose type is known from the name.
It can leave the event out, and it can `await`. A name the checker doesn't know, or that different things
send different events for, is an `Event`: find which it is with `is`.

A handler can't change a variable, so it sends what happened on a
[channel](../task/#channel), and one loop has the state, as in the example at the top. Write that
as a `while`: a function that ends by awaiting itself keeps every round of it in memory in JavaScript.

Two things have to be done in the handler, as the browser looks right after it: `prevent_default()` and
`stop_propagation()`.

A property like `onclick` holds a function, or `Option::None` for none:

```duckstruct
use browser::{ document }

let el = document.create_element("button")
el.onclick = f(e) = print(e.client_x)
el.onclick = Option::None
```

`remove_event_listener` takes the function that was given, by its name:

```duckstruct
use browser::{ window }

let told = f(e) = print("pressed ${e.key}")
window.add_event_listener("keydown", told)
window.remove_event_listener("keydown", told)
```

### Methods are for calling

A method of a browser object can't be a value (`let find = document.query_selector`), as it needs its
object. Write a function that calls it: `f(s) = document.query_selector(s)`. Its arguments are given in
order, not by name.

### Running it

The program runs [in a page](../../cli/#in-a-page). [`ds run`](../../cli/#ds-run-path) and
[`ds test`](../../cli/#ds-test-path) use Node, which has none: `ds run` says so for a program that
reads `document` or `window`, and in a test reading them fails. The Playground has none either. A file's own statements run before
its tests, so keep what you test in a module that doesn't touch the page when it's loaded.

A method that throws in JavaScript, as `query_selector` does for a selector that isn't one, stops the code
that's running, as an index out of range does.

### Positions in text

The browser counts UTF-16 units where the language counts characters. So `selection_start` after an emoji is one
more than the number of characters before it.

## See also

- [Browser APIs](../browser-apis/): how much of each there is.
- [In a page](../../cli/#in-a-page): loading the program, and what stops it.
- [`task`](../task/): channels, for what handlers send.
- [`time`](../time/), [`websocket`](../websocket/), [`url`](../url/), [`json`](../json/): what works in a page and
  natively.
