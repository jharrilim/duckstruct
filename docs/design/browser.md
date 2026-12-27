# The `browser` module: every browser API

Status: done. `browser` is generated, with 8,919 of the 9,027 members there are, and
[a page](../../site/src/content/docs/docs/reference/browser-apis.md) counts them. Of the 5,274 that Chromium,
Firefox and WebKit all have, 4,359 are used by a test, in a page or a worker.
Asked for in [#54](https://github.com/jharrilim/duckstruct/issues/54), as a smaller module
(see [What #54 asks for](#what-54-asks-for)).

## Goal

A program compiled to JavaScript can use every API the browser gives JavaScript in the same page.
`use browser` is the one import, names are written as Duckstruct's are, and the checker knows every
type:

```duckstruct nocheck
use browser::{ document }
use task::{ channel }

let clicks: Channel<number> = channel()

let button = document.create_element("button")                    // an HTMLButtonElement
button.add_event_listener("click", f(e) = clicks.send(e.detail))  // e is a PointerEvent
document.body.expect("the page has no body").append(button)

while true |0| |count| {
  button.text_content = "clicked ${count} times"
  match await clicks.recv() {
    Option::Some { value } => count + 1,
    Option::None => break count,
  }
}
```

And a page in the docs says, for each browser API, how much of it works.

[targets.md](targets.md) already says a JavaScript-only module for "what only the browser has
(`fetch`, the DOM, timers)" is the direction this backend grows in.

Not goals:

- A UI framework, a virtual DOM, or anything for Node.
- **What's JavaScript's own rather than the browser's**: `Date`, `RegExp`, `Math`, `Map`, `Promise`,
  `Intl`. The definitions this is made from don't have them. Duckstruct has its own of nearly all
  (`time`, `regex`, `math`, `Map`, `Task`). `Intl` is the one it lacks: that's
  [#56](https://github.com/jharrilim/duckstruct/issues/56), which could use it in JavaScript.

## How much there is

Counted from the W3C's own machine-readable definitions (WebIDL, collected in the npm package
`@webref/idl` 3.88.3), and MDN's browser support data (`@mdn/browser-compat-data` 8.1.14):

| | |
|---|--:|
| Specifications | 349 |
| Interfaces | 1,167 |
| Their members (attributes, methods, constants, constructors) | about 8,200 |
| ... that Chrome, Firefox and Safari all have | about 5,100 |
| Dictionaries (options objects), enums, callbacks | 947, 404, 79 |

**So it's generated, not written by hand.** All 349 files parse with the W3C's parser
(`webidl2`). What the IDL leaves out is in three packages beside it, all MIT: which event each
name gives (`@webref/events`, 325 names), which element each tag makes (`@webref/elements`,
312), and the properties of `element.style` (`@webref/css`, about 840).

## What was tried first

**The direct way**: each interface an `opaque struct`, each member a method in its `impl`, as the
standard library's modules are written now. A throwaway version of all 1,167, and a page that
calls `querySelector`, then `getAttribute`:

| | Compile | JavaScript |
|---|--:|--:|
| A program without `browser` | 15 ms | |
| With only the interfaces `Document` leads to (130) | 66 ms | 360 KB |
| With all of them | 107 ms | 360 KB |

The time would do. The output wouldn't. Pruning ([reachable-modules.md](reachable-modules.md))
keeps an `impl` whole, and `Document` leads to 225 types and 1,629 members through its
signatures, as nearly every type of the page does. It also has no answer for inheritance: an
`HTMLInputElement` has 455 members, and 64 are its own. The others come from 4 types above it and
14 mixins.

**What went wrong**, the first three seen in Chromium and the last in Node. Step 1 put them right:

| | Before |
|---|---|
| `a == b` for a `<div>` and a `<p>` | `true`: it compares fields, and neither has any |
| `print(element)` | `{}` |
| An index out of range | its message, then `process is not defined`: there's no `process` in a page |
| `call() is string \| number` | runs `call()` twice when the first test fails |

The third was every runtime error, in programs without `browser` too.

## Decisions

### 1. A type of its own in the checker

`Ty::Host(name)`: a value the browser made. The checker looks its members up in a table, going up
through what it inherits from. Nothing is generated for the type. Using it is the same code in
JavaScript, by its name there: `el.textContent` for `el.text_content`, with a conversion around it
where decision 5 has one. So a page pays for no more than it uses, and an unused API costs nothing.

- **It fits where a type it inherits from is wanted**: an `HTMLElement` is a `Node`.
- **`is` and `match` go down again**, as `instanceof`:
  `match el { HTMLInputElement input => input.value, _ => "" }`.
- **`==` is whether it's the same one**, as for a channel.
- **Reading a property is never folded, repeated or left out.** It can change between two reads,
  and some reads do something (`offset_height` lays out the page).

`Channel` is the nearest thing there is: built into the checker, and handled in 36 places in
16 files outside LLVM. This is about that, plus the lookup.

### 2. Declared in `extern "js"` blocks, read only when named

[ffi.md](ffi.md) has the syntax and its rule: a module says what's on the other side, with types, and
the compiler checks each call. This is the same with another language on the other side.

```duckstruct nocheck
extern "js" {
  type Element: Node {
    id: string                                              // read, and set
    let tag_name: string = "tagName"                        // only read
    f new(): Element                                        // `Element::new()`
    f query_selector(self, selectors: string): Option<Element> = "querySelector"
    f toggle_attribute(self, name: string, force?: boolean): boolean = "toggleAttribute"
    f append(self, nodes: ...(Node | string))
  }
  type NodeList {
    let length: i32
    f for(self): [Node]                                     // what a loop goes over
  }
  type ScrollToOptions: ScrollOptions = {                   // options
    left?: f64
    top?: f64
  }
  type ScrollBehavior = "auto" | "instant" | "smooth"
  type Float32Array = [f32]                                 // crosses as an array of numbers
  type JsValue = _
  type WebAssemblyModule = "WebAssembly.Module" { ... }
  type ElementOf = match { "input" => HTMLInputElement, _ => HTMLElement }
  f create_element(local_name: string): ElementOf<local_name> = "createElement"
  let document: Document
}
```

This is the syntax, for good:

- `type Name: Parent { ... }` is a type the browser makes, and has what its parent has.
- `name: Type` in one is a property, and `let name: Type` one that can only be read.
- `f` with a `self` is a method. Without, it's a function on the type (`Element::name`), and `new` is
  `new Element()`.
- `name?: Type` can be left out, and `name: ...Type` is any number of them, as the last parameter.
- `= "itsName"` is what JavaScript calls it, where that's another name.
- `let ::name: Type` is a value on the type (`Type::name`). A `let` whose name starts with a capital is both that and
  a property, as constants are in JavaScript.
- **Several signatures for one name** are several ways to call it: the first that what's given fits is
  used, or the one it comes furthest with, for the message.
- `f for(self): [T]` says what a loop over one goes over.
- `type Name = { key: Type; other?: Type }` is options: a program makes one as an object, whose keys are
  checked and renamed. It can have a parent, that's options too.
- `type Name = "a" | "b"` is one of those strings.
- `type Name = Type` is what crosses as another type, and `Name` is JavaScript's class for it:
  `type ArrayBuffer = bytes`. `type JsValue = _` is any value.
- `type Name = "Its.Name" { ... }` is a type that JavaScript has by another name, or in another one.
- `Task<Result<T, BrowserError>>` is a promise the browser gives.
- `Filled<param>`, given back, says that the function writes to what it's given as `param`, and it gives
  that one: `f get_random_values(self, array: BufferSource): Filled<array>`.
- `type Name = match { "a" => A, _ => B }` is a type for each of some strings, and `Name<param>` is the one
  for what's given as `param`. That's how a handler's event and an element's type are known.
- Outside a type, `let` is a value and `f` a function.
- `pub` goes before `extern`, for the whole block.
- An `Option` can be anywhere in a type (`[Option<string>]`), and so can what else is made into another
  value as it crosses. Until step 4 it had to be the whole type.
- A name declared twice is an error, but for functions.

`browser`'s source is 840 KB of these, generated in `crates/std/browser`: a file for each specification that
defines a type, named as the W3C has it for short (`html.ds`, `dom.ds`, `webgpu.ds`), and `browser.ds` for `document`,
`window` and what else none of them defines. All of a type's members are in its one file, wherever they're from:
CSS's properties are in `cssom.ds`. `files.rs` puts them together, as one text. It isn't
parsed whole. Each member is on a line of its own, so finding a type takes no parser, and **a program is
given the part of it that its words can reach** (`excerpt`, in `crates/std/src/browser.rs`): the types
it names, and those that the members it names lead to, each with only those members (and the options that
have to be given). `document.title`
is two lines of `Document`, and what `Document` inherits from. A member whose name is nowhere in the
program can't be one it uses. That was simpler than an index beside the file and types parsed as the
checker asks for them, and nothing after the parser had to change.

- A name that's wrong isn't in the part, so the error that says what was meant asks the whole text for
  the type's members.
- The hint for a name that isn't defined asks it too.
- The Playground's download has all of it: 150 KB compressed.

A program can write such a block too, for what's a global in the page. `extern "js" from "pond"` is one for what the
package `pond` exports (step 6): `[packages]` in `duckstruct.toml` says where that is, as `[libraries]` does for C.
The output imports it, and `Duckstruct.From["pond"]` is what it has.
[Calling JavaScript](../../site/src/content/docs/docs/calling-javascript.md) is the page on both.

### 3. Names in `snake_case`

`document.query_selector`, as the rest of Duckstruct is written. (Decided. The browser's own names
were the other choice.) Types keep theirs, which start with a capital as Duckstruct's do:
`HTMLElement`, `URL`.

- **Constants keep their capitals**: `gl.COLOR_BUFFER_BIT`. In small letters 28 of WebGL's would be the
  names of its methods (`VIEWPORT` and `viewport`).
- **One rule makes the rest.** A capital starts a word, a run of capitals is one word, and so is `2D`:
  `inner_html`, `get_element_by_id`, `create_object_url`, `tex_image_2d`.
  No type gets two members of one name, inherited ones included, which the generator checks. Twelve are spelled by hand: `getBBox` is `get_bbox`, not `get_b_box`. One that's all small
  letters stays so: `onclick`.
- **CSS properties too**: `el.style.background_color`. None of the 840 clash.
- **What's in quotes is the browser's**: events, tags, attributes and enums.
  `document.add_event_listener("DOMContentLoaded", ...)`.
- **A declaration says the browser's name**, `= "querySelector"`, as a C function's can say its
  symbol. So the rule is the generator's, and the compiler doesn't have one.
- **Coming from MDN has to be easy.** `el.querySelector` is an error that says it's
  `query_selector` here. Hover shows the browser's name, links to its page, and says which
  browsers have it (`crates/std/browser/hover.tsv`, which only an editor reads).
- **Any word can follow a `.`, or be a key in `{ }`.** Now a keyword can't, and 11 of the names are
  keywords: `cache.match(...)`, `matrix.f`, `link.as`, `observer.root`, `CSS.in`.
- **`new URL(x)` is `URL::new(x)`**, and `URL.createObjectURL(b)` is `URL::create_object_url(b)`, as
  functions on a type are now.
- No type has the name of one of the prelude's. Of `window`'s 118 names only `print` is taken
  here: it's `window.print()`.

What this costs is in decision 9.

### 4. `el.text_content = "hi"` sets a property

About 1,500 properties can be set, and Duckstruct has no assignment. This adds one, for a property
of a browser object and nothing else. It's a statement, without a value.

Duckstruct's values still never change: `point.x = 1` is an error, which says to make another
with `{ ...point, x: 1 }`. A browser object isn't one of them. It's the browser's, as a file is the
system's.

The other choices are `el.set("text_content", "hi")`, whose name an editor can't complete, and
1,500 more methods like `el.set_text_content("hi")`, each a second name for what's already there.
Both keep `=` out of the language.

### 5. What crosses, and as what

| JavaScript | Duckstruct | Members that need it |
|---|---|--:|
| `string`, `boolean`, numbers | the same. Whole numbers are `i32` or `u32`, but 64-bit ones are `f64`: they aren't `BigInt`s, as an `i64` here is | most |
| May be `null` or `undefined` | `Option<T>`, both ways | 865 |
| Arguments that can be left out | left out | 902 |
| A `Promise` | `Task<Result<T, BrowserError>>`: failing is ordinary (`fetch` offline) | 551 |
| `onclick` and the like | a function, with the event's type | 467 |
| `any`, `object` | `JsValue`: taken as any value, and looked at with `is` | 259 |
| One of several types | a union: `Node \| string` | 132 or more |
| One of a few strings (404 enums) | a `string`. One the checker knows is checked: `"opne"` is an error | |
| Options (947 dictionaries) | an object: `{ once: true }`. A key it doesn't have is an error | |
| A function given to it | a function | 73 or more |
| Several signatures for one name | the one the arguments fit | 83 names |
| Any number of arguments | the same | 51 |
| Lists that can be looped over | `for x in list`, over a copy | 41 |
| `ArrayBuffer`, typed arrays | `bytes`, or an array of that number type: a copy, both ways | |
| An object with any names (`record`) | `Map<string, T>` | 20 |

The checker knows values, and that helps here. `create_element("canvas")` is an
`HTMLCanvasElement`, the handler for `add_event_listener("click", ...)` is given a `PointerEvent`, and
an enum's strings are checked where they're written.

**Each conversion is written where a value crosses**, and only what needs one has it: a string is given as it
is, and `{ once: true }` is that in the output too. Where the type of what's given isn't known, a function of
the runtime finds which it is (`crates/std/src/js/cross.js`, which only a program with some of these has).

Two things are still not taken, and the page counts them: a property that can be set to one of the trusted types
(`inner_html`) takes only a string, and seven methods that write to several buffers, or to one once a promise has
come, aren't declared, as nothing here can say so.

A program that's sure something is there needs a short way to say so. `Option` has no methods now, so
the prelude gets one: `expect(why)`, the value, or the program stops with `why`. It's on both
backends, and useful without `browser`.

### 6. A method that throws stops the program, unless it's asked not to

The IDL doesn't say which methods throw, so making each a `Result` would put a `?` on every line for
the few that do. `attempt(f() = el.query_selector(typed))` gives a `Result<T, BrowserError>`. It lets the
program's own mistakes go on: an index out of range in it still stops.

In a page "stops" can only mean the code that's running: the event's handler, or the task. The
message goes to the console, as an uncaught error's does. That has to be said in the docs, for all
runtime errors.

### 7. State is kept as it is now

A handler can't change a variable, so it sends on a channel, and one loop has the state, as in the
example at the top. That loop, over a channel, runs on JavaScript today.

**The loop has to be a `while`.** The other way to write it, a function that ends by awaiting itself
with the new state, never lets go of its rounds in JavaScript. A model of the two in Node, with
200,000 messages: 0.1 MB for the loop, 73 MB for the function. Natively this was fixed
([sharing.md](sharing.md)). The docs should say so until JavaScript has the same.

Two things have to be done in the handler itself rather than in the loop, as the browser looks right
after it: `prevent_default()` and `stop_propagation()`.

### 8. One module, called `browser`, for JavaScript alone

**The name.** The DOM's own specification is 509 of the 8,200 members, and `fetch`, IndexedDB, Web Audio
and WebGPU aren't in it, so `dom` would name a small part. `web` sounds like a module for servers,
and is a likely name for a program's own file, which a standard module's name hides. `browser` is
where it works.

**One, not one for each area.** Its types lead to each other (`Document` to 225), and have one set of
names in the browser, without two the same. What isn't used costs nothing, so dividing it would only
add where each one is to what has to be remembered.

**Beside the modules there are.** `websocket`, `crypto`, `url`, `time`, `random` and `json` work on both
backends and stay as they are. The docs say to use those for code that's for both, and `browser` for
what only a page has. It still has the browser's own `WebSocket`, `URL` and `crypto`.

**JavaScript alone.** `BackendSet::JS`, the first module that is. Using it in a native build is
`module::browser_only`: the message there is now says a module "can't be compiled to JavaScript".
`ds run` on such a program says that it needs a page, rather than Node's "document is not defined".

### 9. The output has to know what's a browser object

`el.text_content` can't go into the JavaScript as it is: on a browser object it's `el.textContent`, and
on a struct it's itself. (Decision 5 needs this too, whatever the names are.) Mostly the checker
knows. But `f label(el) = el.text_content` is one function in the output, for whatever it's given.

- **A function given a browser object gets a version of its own**, as one given an `i32` does now
  (`half__n1`, in `crates/codegen/src/js/versions.rs`), those that await included.
- **So does a function that's a value**, wherever it's kept. It carries its versions, and a call asks
  for the one it needs ([numeric-types.md](numeric-types.md#how-it-works-out)). Until step 1 it had none, which
  was wrong without `browser` too:
  ```duckstruct nocheck
  f half(n) = n / 2
  f call(by, n) = by(n)
  half(n)         // 3, with `n` an i32 of 7 that's only known when it runs
  call(half, n)   // 3.5, and now 3
  ```
- **Where the checker doesn't know what a value is** (one of a trait's type, say) the name is looked up
  when the program runs. The compiler writes the browser's name for the one that's there. Of all the
  names, only `url` stands for two: `URL` on a `Document`, `url` elsewhere.

And names in objects:

- **Options are renamed as they're given.** Of 3,415 keys, 1,681 change. `{ ignore_bom: true }` is
  written as `{ ignoreBOM: true }`, and one from a variable is copied with its keys renamed. Options
  the browser gives back are a browser object to the checker, so only what's read is renamed.
- **Data isn't.** What's given as any value (`post_message`, `history.push_state`) is the program's,
  with the keys it wrote.

## What #54 asks for

A `web` or `dom` module, JavaScript only, with the DOM, events, `fetch`, timers, `console`, and a
canvas. All of it is here: declared, and tested in the first two rows of step 5. (WebGL,
which it has as an option, is in the third.) Its names are in `snake_case` too. It's different in
three ways:

| #54 | Here |
|---|---|
| A chosen part, by hand | All of it, generated |
| Names of its own for some: `btn.on("click", ...)`, `btn.set_text("hello")` | The browser's in `snake_case`: `btn.add_event_listener("click", ...)`, `btn.text_content = "hello"` (decision 4) |
| A canvas shaped like `gfx` | The browser's own. `gfx` runs in JavaScript already, and a `Surface`'s `pixels()` are what `ImageData` holds, so it can be drawn on one |

Its `document.query_selector("#go")?` isn't allowed at the top level now, as a `None` has nothing to
report. That's what `expect` is for (decision 5).

Near it, and not part of this: [#47](https://github.com/jharrilim/duckstruct/issues/47) (windows),
[#50](https://github.com/jharrilim/duckstruct/issues/50) (audio),
[#51](https://github.com/jharrilim/duckstruct/issues/51) (USB and gamepads) and
[#68](https://github.com/jharrilim/duckstruct/issues/68) (GPU compute) are about native programs. A
page would have the browser's own of each through `browser`. If one of them becomes a module for both
backends, `browser` is what its JavaScript side would be written over.

## Tracking what's done

One page, `site/src/content/docs/docs/reference/browser-apis.md`, **generated, never edited**. A
status kept by hand wouldn't stay right, with 8,200 members and more in each release of the IDL.
It has a row for each API:

Each column is counted, not claimed:

- **Declared**: a program can use it, and its types are checked. From the generated declarations.
- **In browsers**: it's there in Chromium, Firefox and WebKit. A script opens each and looks.
- **Tested**: a program in `tests/browser` uses it, and does what's expected. The checker knows which
  members a program uses, so the tests say which these are.
- **Waits for**: why the others aren't declared, and how many each reason holds back. One left out for good
  is listed in `tools/browser/by-hand.mjs`, with everything else the definitions don't say.

An API with something declared is **Declared**. It is **Working** once a test uses it, and **Complete** once every member is declared, or left out
with a reason, and what MDN says all three browsers have was found in them. `cargo test` fails if
the page isn't what the generator would write.

It's made in these parts, all but the tests in `tools/browser`, and `runt browser-apis` runs them:

| | Reads | Writes |
|---|---|---|
| `generate.mjs` | the W3C's definitions, and MDN's data | `crates/std/browser/*.ds`, and `members/*.tsv`: every member, with what became of it, in a file for its specification |
| `look.mjs` | `members/*.tsv` | `found.tsv`: which browsers have each |
| `types.mjs` | `crates/std/browser/*.ds` | nothing: it says which members gave another type than they're declared with |
| `programs.mjs`, which `generate.mjs` runs | the definitions | the `browser_all_...` programs in `tests/browser` |
| `cargo test --test browser_apis` | the programs in `tests/browser` | `tested.txt`: the members the checker sees them use |
| `page.mjs` | those three | the page |

The last two are checked by `cargo test`, and need no packages. Updating to a new version of the IDL is one
command, and a diff to read: what's new in the platform shows up as members not declared.

## Steps

Each is useful, and can be merged, without the next.

1. **JavaScript output that's right in a page. Done.** The four problems above: one `stop` for all
   runtime errors that needs no `process`; `==`, `print` and JSON for objects that aren't
   Duckstruct's; `is` evaluating once. Functions given as values get versions, and those that await
   (decision 9). And `tests/browser`: programs run in headless Chromium, and compared with `.out`
   files as `tests/programs` are.
   The programs of `tests/programs` that run on JavaScript give the same in Chromium.
2. **The language's part, with a small `browser` by hand. Done.** `Ty::Host`, `extern "js"`, the browser's
   names in the output (decision 9), setting a property, keywords after `.`, `Option` and its
   `expect`, functions given as handlers, and `module::browser_only`. About 15 types: `Node`,
   `Element`, `Document`, `Event`, `Window` and what they need. A map tells its keys apart by their
   fields, so a browser object has to be told by which one it is (`textOf`, in `primitive/map.js`).
   The example at the top runs in Chromium. It compiles to 30 KB, which is 7.6 KB compressed as a
   server sends it. Nearly all of that is the runtime for channels, printing and errors, which any
   program like it has. The syntax is decided (decision 2): after this it's in thousands of
   generated lines.
   A trait can't be implemented for a browser type yet, and a browser method can't be a value.
3. **The generator, and the page that tracks it. Done.** 7,638 of the 8,932 members are declared (777 are
   CSS's properties), 578 of them without some of what they can take: an argument that can be left out
   is, where it can't be written yet. 5,153 were found in all three browsers, and 4,732 of those are
   declared. Of what MDN says all three have, 86% was found: most of the rest is WebGPU, WebRTC and the
   like, which WebKitGTK (it stands in for Safari) or Firefox on Linux is built without.
   A page that uses one type compiles in 2 ms more than a program without `browser`, and the example at
   the top in 5 ms more, channels and all.
   Two things that step 4 has are here already, as the syntax could say them: the type of an event by its
   name, and of an element by its tag. The names in the page are what elements are sent (`click` is a
   `PointerEvent`); anywhere else a name with different events for different things is what they
   have in common.
4. **The rest of the table in decision 5. Done.** Options objects, and enums checked where they're written;
   promises and `BrowserError`; `JsValue`; the other signatures of an overloaded method; lists that can be
   looped over; buffers; values on a type; and `attempt`. And hover with the browser's own name, a link to MDN,
   and which browsers have it.
   8,745 of the 9,027 members are declared (there are 95 more than before, as what a map or a set has is counted).
   Of the 282 left out, 219 are only for a worker, 56 have a name that's no word (`block-size`, which has
   another that is), and 7 write to several buffers. All but 38 of the 5,153 found in all three browsers are
   declared.
   A page that uses `fetch` compiles in 5 ms more than a program without `browser`, and the example at the top in
   5.5 ms more. Its output is 8 KB compressed.
5. **Tests, an area at a time. Done, for what every browser has.** All of it was declared by then: this shows
   that it works. It was divided so, by specification:

   | | Members | In all three browsers |
   |---|--:|--:|
   | The page: DOM, HTML, CSS, pointer and keyboard events, animations | 2,660 | 2,037 |
   | Data and network: fetch, URL, streams, files, IndexedDB, observers | 674 | 555 |
   | Graphics and media: SVG, WebGL, WebGPU, Web Audio, WebCodecs, WebRTC | 2,353 | 2,019 |
   | Service workers and push | 120 | 87 |
   | Everything else: Bluetooth, USB, WebXR, on-device AI, and so on | 2,349 | 418 |

   HTML's specification has the 2D canvas, `<audio>` and `<video>`, `localStorage` and dedicated
   workers in it, so they're counted in the first.

   4,299 of the 5,160 members that all three browsers have and are declared are used by a test, where 157 were
   before. Those that aren't are mostly ones that need a device, someone's permission or a finger (`geolocation`,
   `Gamepad`, touch), and the rest of WebGL, whose methods are much alike. The last row is declared, and marked
   where it's not in every browser. It isn't tested until someone needs it.

   An example goes with each of the first three rows: [`todo-page`](../../examples/todo-page/README.md),
   [`bird-book`](../../examples/bird-book/README.md) and [`piano`](../../examples/piano/README.md).

   Some of the tests are written by `programs.mjs`, from the same definitions: each property that follows an
   attribute, in HTML and SVG, each constant, each of CSS's properties and units, and each `on...` handler. The rest
   are by hand, with what they print checked by hand.

   What didn't work, and does now:

   - **Things by name**: what JavaScript has as `el.dataset.legs` is `get`, `set` and `delete` on `el.dataset`. A
     list that has to be awaited for each thing in it, as a directory's `entries()` has, gives a task of them all.
   - **An object of the browser's where options go.** JavaScript takes anything with the same in it, so a `DOMRect`
     does for a `DOMRectInit`, and `Headers` for the headers of a request. Which do is in `STAND_FOR`, by hand.
   - **What a name gives**: `get_context` and `get_extension` have the type of the name they're given.
   - **Functions in options**, as `VideoDecoder::new({ output: f(frame) = ... })` has: what they're called with is
     known.
   - **Buffers in a `JsValue`** come in as bytes, or as an array of numbers.
   - **What's always there.** The definitions let each part of what a browser gives be left out, as they do for what
     it's given. `reader.read()` always says whether it's `done`, so it isn't an `Option`. Which are is in `ALWAYS`,
     by hand, and `types.mjs` looks in the browsers.
   - **A word of the language after `::`**, as after `.`: `CSS::in(2)`.
   - Three faults of the checker that had nothing to do with browsers: a `match` that dropped a case for a type
     after one of its fields had been read, a number beside a string in a list (`[1, "b"]` where either will do), and
     a parameter whose type is learned from its use, given on to something that wants a whole one.
6. **What declarations can't do. Done.**
   - **An array for as many arguments as it has**: `list.replace_children(...items)`. Only for a function of
     JavaScript's that takes any number: the language's own take as many as they say.
   - **`extern "js"` for programs**, with where a package comes from (decision 2).
   - **Workers.** `[workers]` in `duckstruct.toml` names each with its file, a program of its own, which is built beside
     the page's. `beside("counter.js")` is its address, from the output's own. What a worker has, 174 members more, is
     declared as the rest is, and is reached through `worker`, `shared_worker`, `service_worker` or
     `audio_worklet`: JavaScript has one name for all four, `self`, which couldn't have one type. A worker's file that
     uses `document` or `window` is an error, and so is a page's that uses one of those. Splitting one program into
     both was the other way: what a function given to a worker closes over would have had to be sent there, and which
     code runs where would be hard to see.
   - **Classes the browser makes.** `custom_elements.define` and `audio_worklet.register_processor` are where they are in
     JavaScript, and take an object of functions for the class, which `classes.js` makes. An object of the class has
     state, and a value here can't change, so a `start` among the functions gives what's kept for each, and the
     others are given it last: `Kept` in the declarations, whose type is whatever `start` gives. An element's stays
     the same, a channel say. A processor's `process` gives the next.

   What a worklet that draws or lays out has isn't declared: 45 members, none of which MDN has in all three browsers.

   Of what didn't work before and does now, two had nothing to do with browsers' classes: a function among some options
   that may be left out wasn't checked for what it's called with, and a parameter whose type is learned from its use
   couldn't be kept in a struct's field, a `let` with a type, or given back, though it could be an argument.

## Tests

- **The checker**: a member that isn't there, a read-only one set, a sibling type given, an enum's
  string that isn't one, an options key that isn't one, a native build.
- **Names**: `text_content` read through a parameter without a type, in a function given as a value, in
  one that awaits, and in one kept in a struct, each given a browser object and a struct.
- **`tests/browser`**: as above. It drives a Chrome or Chromium itself, so it needs nothing else but
  Node. It's part of `cargo test`, and a command of its own (`runt browser`), and is skipped with a
  message where either is missing.
- **That unused types cost nothing**: the size of a small page's JavaScript is a snapshot.
- **Each member is there**, in three browsers, when the declarations are updated. And `types.mjs` makes what it can of
  each type there, reads its properties, calls the methods that need nothing, and compares what they give with what's
  declared: some 5,000 of them in each browser.

## Risks

- **Positions in text.** The browser counts UTF-16 units and Duckstruct characters, so
  `set_selection_range` after an emoji is off by one. The numbers are the browser's, and the docs say
  so.
- **A name that isn't renamed is `undefined`, not an error.** That's how JavaScript reads a property
  that isn't there. So any way a browser object can reach code that doesn't know it's one is a
  mistake that shows late. The tests for names are to find those.
- **Assignment spreads.** Once `=` is there for browser objects, it'll be asked for everywhere. The
  error message is where to hold the line.
- **The IDL is ahead of browsers.** By MDN's data, some 3,000 of its members aren't in all
  three. Hover should say so, and link to MDN. A warning for them could come later.
- **`docs/design/` and the reference pages** describe each function by hand. `browser` can't: its
  page is about the rules above, and each member's hover links to MDN.

## Decided before step 2

1. **`=` sets a property** (decision 4). It's the first assignment in the language.
2. **`Option` and `Result` at the boundary** (decision 5). Safer, and more to write:
   `document.get_element_by_id("x")` has to be matched, or `expect`ed. The other choice was TypeScript's
   `!`: a type that may be null and is used as if it weren't, which stops with JavaScript's own error.
