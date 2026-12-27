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

It has what browsers' own specifications define: over 1,000 types, with nearly 9,000 properties, methods and
constants. [Browser APIs](../browser-apis/) lists each API, with how much of it is here and how much
of that is tested.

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
| [`worker`, `shared_worker`, `service_worker`, `audio_worklet`](#worker-shared_worker-service_worker-audio_worklet) | Is what a program that's a worker has instead of a window. |

### Functions

| Name | Description |
| --- | --- |
| [`attempt`](#attempt) | Returns what a function gives, or what the browser threw. |
| [`beside`](#beside) | Returns the address of a file that's beside the program. |

### Types

| Name | Description |
| --- | --- |
| [`BrowserError`](#browsererror) | Says why the browser couldn't do something. |
| [`JsValue`](#jsvalue) | Is any value of JavaScript's. |

The other types are the browser's, and aren't listed here: `use browser::{ HTMLInputElement }` has the one that
MDN calls `HTMLInputElement`. An editor shows how each member is declared, with a link to its page on MDN and
which browsers have it.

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

### `worker`, `shared_worker`, `service_worker`, `audio_worklet`

```duckstruct nocheck
let worker: DedicatedWorkerGlobalScope
let shared_worker: SharedWorkerGlobalScope
let service_worker: ServiceWorkerGlobalScope
let audio_worklet: AudioWorkletGlobalScope
```

Is what a program that's a worker has instead of a window: use the one for the kind of worker it is. Each has what
JavaScript has there without saying where from, as `self` does: `worker.post_message(...)`, `service_worker.clients`.
See [Workers](#workers).

## Functions

### `attempt`

```duckstruct nocheck
f attempt(work: f(): T): Result<T, BrowserError>
```

Returns what `work` gives, or an [`Err`](../prelude/#result) with what the browser threw while it ran.

A method that throws in JavaScript stops the program's code here, as an index out of range does. `attempt` is
for where that's to be expected, such as with a selector that someone typed. It doesn't catch the program's own
mistakes.

```duckstruct
use browser::{ document, attempt }

f find(selector: string) = attempt(f() = document.query_selector(selector))

match find("a[") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.name),   // SyntaxError
}
```

### `beside`

```duckstruct nocheck
f beside(file: string): string
```

Returns the address of `file`, which is beside the program's own JavaScript, wherever the page that loads it is.

```duckstruct
use browser::{ window, beside }

print(window.fetch(beside("birds.json")).await?.status)
```

A program that uses it has to be loaded as a module: `<script type="module">`.

## Types

### `BrowserError`

```duckstruct nocheck
struct BrowserError { name: string, message: string }
```

Says why the browser couldn't do something: `name` is what the browser calls the kind of error (`"AbortError"`,
`"NotAllowedError"`), and `message` what it says of this one.

It's what [`attempt`](#attempt) gives, and [a promise](#promises) that fails. It implements
[`Error`](../prelude/#error).

### `JsValue`

Is any value of JavaScript's, for what the specifications say nothing more of: what a page's JSON has, an event's
`detail`, what comes in a message.

A buffer comes as `bytes`, and a typed array as an array of its numbers, as
[anywhere else](#bytes-and-numbers). Where one is wanted, give anything. Where you're given one, find what it is with `is` or `match`, and then use it
as that. An object's fields are JavaScript's own, with the names they were made with:

```duckstruct
use browser::{ Response }

let answer = Response::new("{\"name\": \"Mallard\", \"seen\": [2, 5]}")
match answer.json().await? {
  object bird => print(bird.name),   // Mallard
  string text => print(text),
  _ => print("something else"),
}
```

To read JSON into a struct, with everything in it checked, `decode` its text instead:
[`json`](../json/).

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

One that JavaScript has a value on is written the same: `Node.ELEMENT_NODE` is `Node::ELEMENT_NODE`.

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

### Promises

What gives a promise in JavaScript gives a [`Task`](../task/) here, to [`await`](../task/). It comes to a
[`Result`](../prelude/#result): most promises fail in the ordinary course of things, as `fetch` does without a
network.

```duckstruct
use browser::{ window }

match window.fetch("/birds.json").await {
  Result::Ok { value } => print(value.status),
  Result::Err { error } => print("no answer: ${error.message()}"),
}
```

Where that's to stop the program, `?` is shorter: `window.fetch("/birds.json").await?.text().await?`.

### Options

An object of options is an object, with its names in snake_case. Each may be left out, unless the browser needs
it:

```duckstruct
use browser::{ document, window }

let body = document.body.expect("the page has no body")
body.add_event_listener("click", f() = print("the first click"), { once: true })
window.fetch("/birds", { method: "POST", body: "Mallard", headers: ["x-from": "the pond"] })
```

A function among them is called with what the browser says it is: in
`VideoDecoder::new({ output: f(frame) = frame.close(), error: f(e) = print(e.message) })`, `frame` is a `VideoFrame`.
Where a browser's own object has what the options do, it can be given for them, as JavaScript takes it: a `DOMRect` for
a `DOMRectInit`, or another request's `headers`.

A name that isn't one of them is an error, and so is a string where the browser takes one of a few:
`{ behavior: "smoth" }` says that it can be `"smooth"`.

### Several ways to call one

Some methods can be called in more than one way, and the one that fits is found from what's given:
`el.scroll_to(0, 100)`, or `el.scroll_to({ top: 100 })`.

One that takes any number of arguments takes an array of them after `...`:

```duckstruct
use browser::{ document }

let items = for name in ["Mallard", "Teal"] {
  let item = document.create_element("li")
  item.text_content = name
  item
}
document.create_element("ul").replace_children(...items)
```

### Lists

A `for` loop goes over what JavaScript's would: a `NodeList`, a `class_list`, the headers of a response. It goes
over what's there when it starts, so what's in it may be removed on the way:

```duckstruct
use browser::{ document, URL }

for link in document.query_selector_all("a") { print(link.text_content) }
for (name, value) in URL::new("https://example.com/?a=1&b=2").search_params {
  print("${name} is ${value}")
}
```

One that's a list has `length` and `item(i)` too, but can't be indexed with `[i]`. One that JavaScript goes over with
`for await`, as it does the files of a directory, has a method that gives them all at once, to await:
`(await folder.entries())?`.

### Things by name

What JavaScript has under names of the page's own, as `el.dataset.legs`, is read with `get`, set with `set` and taken
away with `delete`:

```duckstruct
use browser::{ document }

let el = document.create_element("p")
el.dataset.set("legs", "2")
print(el.dataset.get("legs"))          // Option::Some { value: "2" }
print(el.get_attribute("data-legs"))   // Option::Some { value: "2" }
let _ = el.dataset.delete("legs")
```

### Bytes and numbers

An `ArrayBuffer`, a `DataView` and a `Uint8Array` are `bytes`, and JavaScript's other typed arrays are arrays:
a `Float32Array` is a `[f32]`. They're copied as they cross, so a program's own never change. Where the browser
takes any of them, the numbers' type says which one it's given: `[1f32, 0f32]` is a `Float32Array`.

A method that writes to the array it's given returns that one instead:

```duckstruct
use browser::{ window }

let random = window.crypto.get_random_values([0u32, 0u32])
print(random)
```

An object with names of its own in JavaScript, whatever they are, is a `Map<string, T>`.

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

### Elements of your own

`custom_elements.define` takes an object of functions where JavaScript takes a class. The browser calls each with the
element: as it's made, put in the page, changed, and taken out.

```duckstruct
use browser::{ window }

window.custom_elements.define("x-duck", {
  observed: ["sound"],
  start: f(el) = {
    let shadow = el.attach_shadow({ mode: "open" })
    shadow.inner_html = "<b></b> says <slot></slot>"
    shadow
  },
  connected: f(el, _shadow) = { el.title = "a duck" },
  attribute_changed: f(_el, _name, _before, now, shadow) = {
    let sound = shadow.query_selector("b").expect("it's in the HTML")
    sound.text_content = match now { Option::Some { value } => value, Option::None => "" }
  },
})
```

| Function | Is called with | When |
| --- | --- | --- |
| `start` | The element | It's made |
| `connected`, `disconnected`, `moved` | The element | It's put in the page, taken out, or moved in it |
| `attribute_changed` | The element, the attribute's name, what it was, and what it is | One of the `observed` attributes changes |
| `adopted` | The element, the document it was in, and the one it's in | It goes to another document |
| `form_associated`, `form_disabled`, `form_reset`, `form_restored` | The element, and the form, whether it's disabled, nothing, or its state and why | It's a field of a form, as `is_form_associated: true` says |

- **All of them can be left out**, and so can a function's last parameters.
- **What `start` gives is kept for that element**, and given to each of the others last. It's the place for its shadow
  root, or a channel that a loop with the element's state reads. Without a `start` there's no such parameter.
- **`start` runs before the element has attributes or children**, as a constructor does in JavaScript. Read those in
  `connected`.
- **One that extends a kind there is** says so after: `{ extends: "a" }`. Safari has none of those.

### Workers

A worker is a program of its own, in a file of its own. `[workers]` in
[`duckstruct.toml`](../../cli/#duckstructtoml) names each, and `ds build` builds it beside the page's:

```toml
entrypoint = "src/main.ds"

[workers]
squares = "src/squares.ds"
```

```duckstruct
// src/squares.ds
use browser::{ worker }

worker.onmessage = f(e) = match e.data {
  array numbers => worker.post_message(for n in numbers { n * n }),
  _ => worker.close(),
}
```

```duckstruct
// src/main.ds
use browser::{ Worker, beside }

let squares = Worker::new(beside("squares.js"), { type: "module" })
squares.onmessage = f(e) = print(e.data)
squares.post_message([1, 2, 3])
```

- **It has to be a module:** `{ type: "module" }`, for a `SharedWorker` too, and where a service worker is registered.
- **They share the project's modules**, but no values: each has its own of everything, and they send each other
  messages. What comes in one is a [`JsValue`](#jsvalue), and a struct comes as an object with its fields.
- **A worker has no page.** `document` and `window` in the file of one are an error, and so is `worker` in the page's.
- **Set a worker's handlers before anything it awaits.** The browser looks for them as it starts, a service worker's
  above all.
- **A service worker** is for the pages under where its file is. Build it to the top of the site, or have the server send
  `Service-Worker-Allowed`.

### Audio worklets

An audio worklet is a worker too, that makes sound or changes it. `register_processor` takes an object of functions, as
`custom_elements.define` does:

```duckstruct
// src/tone.ds: `[workers]` has `tone = "src/tone.ds"`
use browser::{ audio_worklet }

audio_worklet.register_processor("steps", {
  parameters: [{ name: "level", default_value: 0.5 }],
  start: f(_port, _options) = 0.0,
  process: f(_inputs, outputs, parameters, at) = {
    let level = parameters.get("level").expect("it's a parameter")[0]
    let samples = for i in 0..outputs[0][0].length() {
      (((at + i as f64) % 100.0) / 100.0) as f32 * level
    }
    { outputs: [[samples]], state: at + samples.length() as f64 }
  },
})
```

The page adds it with `context.audio_worklet.add_module(beside("tone.js"))`, and makes an
`AudioWorkletNode::new(context, "steps")`.

- **`process` is called for each 128 samples**, with the channels of each input, those of each output (all zero), and each
  parameter's values. What it gives as `outputs` is heard: for each output, its channels, each an array of `f32`.
- **`start` gives what's kept**, and `process` is given it last. As nothing here changes, what `process` gives as `state` is
  what's kept for the next time. It has to be of the same type.
- **`done: true`** ends the processor.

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
that's running, as an index out of range does. [`attempt`](#attempt) gives the error instead.

### Positions in text

The browser counts UTF-16 units where the language counts characters. So `selection_start` after an emoji is one
more than the number of characters before it.

## See also

- [Browser APIs](../browser-apis/): how much of each there is.
- Programs that use it: [a page and its server](https://github.com/jharrilim/duckstruct/tree/main/examples/todo-app),
  [a to-do list](https://github.com/jharrilim/duckstruct/tree/main/examples/todo-page),
  [a bird book](https://github.com/jharrilim/duckstruct/tree/main/examples/bird-book) with `fetch` and IndexedDB, and
  [a piano](https://github.com/jharrilim/duckstruct/tree/main/examples/piano) with Web Audio and a canvas.
- [In a page](../../cli/#in-a-page): loading the program, and what stops it.
- [`task`](../task/): channels, for what handlers send.
- [Calling JavaScript](../../calling-javascript/): what a page or a package has that isn't the browser's.
- [`time`](../time/), [`websocket`](../websocket/), [`url`](../url/), [`json`](../json/): what works in a page and
  natively.
