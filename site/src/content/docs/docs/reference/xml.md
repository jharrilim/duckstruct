---
title: xml
description: XML documents - feeds, property lists, SVG, SOAP - read into a tree, with namespaces and the DTD's entities, and written back.
tableOfContents:
  maxHeadingLevel: 4
---

[XML 1.0](https://www.w3.org/TR/xml/) (fifth edition) with
[namespaces](https://www.w3.org/TR/xml-names/), as feeds, property lists, SVG images and
SOAP messages are written. Text is read into a tree of elements, and a tree is written back
as text. It checks every well-formedness rule, and reads the DTD's internal subset for its
entities and attribute defaults. It never reads anything outside the text: see
[Safety](#safety).

```duckstruct nocheck
use xml::{ parse, stringify, element, attribute, Document, Element, Attribute, Node, XmlError }
```

**Backends:** both. `xml` is a builtin module: `use xml::...` means this one, not an
`xml.ds` of your own.

```duckstruct
use xml

let text = "<feed xmlns='http://www.w3.org/2005/Atom'>
  <title>Duck news</title>
  <entry><title>Quack</title><link href='/quack'/></entry>
  <entry><title>Waddle</title><link href='/waddle'/></entry>
</feed>"
match xml::parse(text) {
  Result::Ok { value } => {
    let feed = value.element
    print(feed.namespace)   // http://www.w3.org/2005/Atom
    for entry in feed.children_named("entry") {
      match entry.child("link") {
        Option::Some { value } => print(value.attribute("href")),   // Option::Some { value: "/quack" }, then "/waddle"
        Option::None => print("no link"),
      }
    }
  },
  Result::Err { error } => print(error.message()),
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`attribute`](#attribute) | Returns an attribute named `name`, with the value `value`. |
| [`element`](#element) | Returns an element named `name`, with its attributes and what's inside it. |
| [`parse`](#parse) | Returns the document XML text or bytes hold. |
| [`stringify`](#stringify) | Returns a document as XML text. |

### Types

| Name | Description |
| --- | --- |
| [`Attribute`](#attribute-1) | An attribute: its name, and the parts of the name, its namespace and its value. |
| [`Document`](#document) | A document: its root element, and what's before and after it. |
| [`Element`](#element-1) | An element: its name, and the parts of the name, its namespace, its attributes and what's inside it. |
| [`Node`](#node) | What an element holds: an element, text, a comment or a processing instruction. |
| [`XmlError`](#xmlerror) | What's wrong with XML text and where, or with a tree to be written. |

### Methods

| Name | Description |
| --- | --- |
| [`Element.attribute`](#elementattribute) | Returns the value of the attribute named `name`, as written (`xlink:href`), if the element has one. |
| [`Element.child`](#elementchild) | Returns the first element directly inside this one named `name`, as written, if there is one. |
| [`Element.children_named`](#elementchildren_named) | Returns the elements directly inside this one named `name`, as written, in order. |
| [`Element.text`](#elementtext) | Returns all the text inside this element, in the elements inside it too, joined in order. |

## Functions

### `attribute`

```duckstruct nocheck
f attribute(name: string, value: string): Attribute
```

Returns an attribute named `name`, with the value `value`, for writing with
[`stringify`](#stringify). Its `prefix` and `local` come from the name, and its `namespace`
is `""`: `stringify` uses only the name.

```duckstruct
use xml

let a = xml::attribute("xml:lang", "en")
print(a.prefix + " " + a.local)   // xml lang
```

### `element`

```duckstruct nocheck
f element(name: string, attributes: [Attribute], children: [Node]): Element
```

Returns an element named `name`, with its attributes and what's inside it, for writing with
[`stringify`](#stringify). Its `prefix` and `local` come from the name, and its `namespace`
is `""`: a namespace is declared with an `xmlns` attribute, as in text.

```duckstruct
use xml::{ Node }
use xml

let item = xml::element("item", [xml::attribute("id", "7")], [Node::Text { text: "Bread" }])
print(item.attribute("id"))   // Option::Some { value: "7" }
```

### `parse`

```duckstruct nocheck
f parse(input: string | bytes): Result<Document, XmlError>
```

Returns the document XML text or bytes hold. A string is text already. Bytes are read in the
encoding their start and XML declaration say: see [Encodings](#encodings).

What's read:
- **Line breaks:** `\r\n` and `\r` are read as `\n`.
- **References:** character references (`&#233;`, `&#xE9;`), XML's five entities (`&amp;`
  and the others), and the entities the DTD declares are replaced by what they stand for.
- **CDATA sections:** read as text. Text next to them, or next to references, is one
  [`Node::Text`](#node).
- **Attribute values:** line breaks and tabs become spaces, as XML says. A default the
  DTD gives an attribute is added to an element that doesn't have it.
- **Namespaces:** each element's and attribute's `namespace` is what its prefix is bound to,
  or the default namespace for an element without one.
- **Whitespace:** inside elements it's kept, as text. Before and after the root element it's
  dropped, as are the XML declaration and the DTD.

**Errors:** an [`XmlError`](#xmlerror), with the line and column, for any text that isn't
well-formed XML or isn't namespace-well-formed. These include:
- a tag that isn't closed, or is closed by another;
- an attribute given twice (by name, or by namespace and local name);
- `<` or an entity not declared in an attribute value;
- a character XML doesn't allow, written or by reference;
- a prefix not declared;
- more than one root element, or text outside it;
- a mistake in the DTD;
- anything [Safety](#safety) refuses.

```duckstruct
use xml

match xml::parse("<a><b>1</b><b>2</b></a>") {
  Result::Ok { value } => print(value.element.children_named("b").length()),   // 2
  Result::Err { error } => print(error.message()),
}

match xml::parse("<a>\n  <b></c>\n</a>") {
  Result::Ok { value } => print(value.element.name),
  Result::Err { error } => print(error.message()),   // the end tag `</c>` doesn't match the start tag `<b>` at line 2, column 6
}
```

### `stringify`

```duckstruct nocheck
f stringify(doc: Document): Result<string, XmlError>
```

Returns a document as XML text, which [`parse`](#parse) reads back as the same document.
- An XML declaration (`<?xml version="1.0" encoding="UTF-8"?>`) comes first.
- The nodes before the root element, the root element and those after it each start a line.
  Whitespace before or after the root element is left out.
- Elements, text and attributes are written as they are, with no indentation added.
- An element with nothing inside it is written `<name/>`.
- Text and attribute values are escaped so they read back the same: `&`, `<` and `>` in
  text, `&`, `<` and `"` in attribute values, and characters XML would otherwise read
  differently (`\r` anywhere, and line breaks and tabs in attribute values) as references.

Only the `name` of each element and attribute is written: `prefix`, `local` and `namespace`
are ignored. A namespace is declared by an `xmlns` or `xmlns:` attribute, as it is in text.

**Errors:** an [`XmlError`](#xmlerror) with line and column 0, whose reason names the element
(`/feed/entry`), when the document couldn't be read back. That's when:
- a name isn't one XML allows;
- an attribute is given twice;
- text or a value has a character XML doesn't allow;
- a comment has `--` or ends with `-`;
- a processing instruction is named `xml` or has `?>` in it;
- a prefix isn't declared;
- there's text or an element before or after the root element;
- elements are nested more than 512 deep.

```duckstruct
use xml::{ Document, Node }
use xml

let doc = Document {
  prolog: [],
  element: xml::element("note", [xml::attribute("lang", "en")], [Node::Text { text: "Fish & chips" }]),
  epilog: [],
}
match xml::stringify(doc) {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),
}
// <?xml version="1.0" encoding="UTF-8"?>
// <note lang="en">Fish &amp; chips</note>

let bad = Document { prolog: [], element: xml::element("p:note", [], []), epilog: [] }
match xml::stringify(bad) {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),   // the prefix `p` isn't declared (with `xmlns:p="..."`), in `/p:note`
}
```

## Types

### `Attribute`

```duckstruct nocheck
pub struct Attribute {
  name: string,        // as written: `xlink:href`
  prefix: string,      // `xlink`, or "" for none
  local: string,       // `href`
  namespace: string,   // what the prefix is bound to, or "" for none
  value: string,
}
```

An attribute: its name, and the parts of the name, its namespace and its value. An attribute
without a prefix is in no namespace, whatever the default namespace is. An `xmlns` or
`xmlns:` attribute, which declares a namespace, is kept, in the namespace
`http://www.w3.org/2000/xmlns/`.

### `Document`

```duckstruct nocheck
pub struct Document {
  prolog: [Node],    // the comments and processing instructions before the root element
  element: Element,  // the root element
  epilog: [Node],    // those after it
}
```

A document: its root element, and what's before and after it.

### `Element`

```duckstruct nocheck
pub struct Element {
  name: string,        // as written: `atom:link`
  prefix: string,      // `atom`, or "" for none
  local: string,       // `link`
  namespace: string,   // what the prefix (or the default namespace) is bound to, or ""
  attributes: [Attribute],
  children: [Node],
}
```

An element: its name, and the parts of the name, its namespace, its attributes and what's
inside it. The attributes are in the order written, then those the DTD gives defaults for.

#### `Element.attribute`

```duckstruct nocheck
f attribute(self, name: string): Option<string>
```

Returns the value of the attribute named `name`, as written (`xlink:href`), if the element
has one.

```duckstruct
use xml

match xml::parse("<a href='/x'/>") {
  Result::Ok { value } => {
    print(value.element.attribute("href"))   // Option::Some { value: "/x" }
    print(value.element.attribute("rel"))    // Option::None
  },
  Result::Err { error } => print(error.message()),
}
```

#### `Element.child`

```duckstruct nocheck
f child(self, name: string): Option<Element>
```

Returns the first element directly inside this one named `name`, as written, if there is
one.

```duckstruct
use xml

match xml::parse("<a><b>1</b><b>2</b></a>") {
  Result::Ok { value } => match value.element.child("b") {
    Option::Some { value } => print(value.text()),   // 1
    Option::None => print("none"),
  },
  Result::Err { error } => print(error.message()),
}
```

#### `Element.children_named`

```duckstruct nocheck
f children_named(self, name: string): [Element]
```

Returns the elements directly inside this one named `name`, as written, in order.

```duckstruct
use xml

match xml::parse("<list><item>a</item><other/><item>b</item></list>") {
  Result::Ok { value } => print(value.element.children_named("item").length()),   // 2
  Result::Err { error } => print(error.message()),
}
```

#### `Element.text`

```duckstruct nocheck
f text(self): string
```

Returns all the text inside this element, in the elements inside it too, joined in order.

```duckstruct
use xml

match xml::parse("<p>Ducks <b>can</b> fly</p>") {
  Result::Ok { value } => print(value.element.text()),   // Ducks can fly
  Result::Err { error } => print(error.message()),
}
```

### `Node`

```duckstruct nocheck
pub enum Node {
  Element { element: Element },
  Text { text: string },
  Comment { text: string },
  Instruction { target: string, data: string },   // <?target data?>
}
```

What an element holds: an element, text, a comment or a processing instruction. Text is
never empty, and two `Node::Text`s are never next to each other in what [`parse`](#parse)
returns.

### `XmlError`

```duckstruct nocheck
pub struct XmlError {
  reason: string,
  line: i32,       // counted from 1, or 0 for an error from `stringify`
  column: i32,     // which character of the line, counted from 1, or 0
}
```

What's wrong with XML text and where, or with a tree to be written. It implements `Error`:
its `message()` is `reason`, then ` at line `, the line, `, column ` and the column, or just
`reason` when the line is 0.

## Notes

### Safety

XML can ask a reader to fetch files and URLs, and to expand text without end. `parse`
does neither, so it's safe to read XML from anyone:
- **Nothing outside the text is read.** An external DTD (`<!DOCTYPE a SYSTEM "a.dtd">`) is
  never loaded, so an entity only it declares is an error that says so. A reference to an
  external entity (`<!ENTITY e SYSTEM "file:///etc/passwd">`) is an error.
- **Entities can't grow without end.** An entity that refers to itself, directly or not, is
  an error. Entities nest at most 16 deep. Expanding them makes at most 1,000,000 bytes of
  text, or 10 times the document's size if that's more, so "billion laughs" is an error.
- **Elements nest at most 512 deep**, as do groups in the DTD.
- Conditional sections (`<![INCLUDE[`) are an error, as XML allows them only in an external
  DTD.

### The DTD

The DTD's internal subset is read and checked: element, attribute list, entity and notation
declarations, comments and processing instructions. Elements aren't validated against it.
What it changes:
- **Entities** it declares can be referred to in text and attribute values. One can hold
  markup (`<!ENTITY sig "<b>Duck</b>">`), which must be well-formed itself.
- **Parameter entities** (`%name;`) can be used between declarations, as XML allows in the
  internal subset.
- **Attribute defaults** (`#FIXED` or a value) are added to elements without the attribute.
- **Tokenized types:** a value of any type other than `CDATA` has its spaces collapsed, as
  XML says.

### Encodings

Bytes are read in the encoding their start and the XML declaration say:

| Bytes | Read as |
| --- | --- |
| a UTF-8 byte order mark, or none | UTF-8, unless the declaration says another encoding below |
| a UTF-16 byte order mark (`FF FE` or `FE FF`) | UTF-16, either byte order |
| `encoding="UTF-16LE"` or `"UTF-16BE"`, from the first byte | UTF-16 without a byte order mark |
| `encoding="ISO-8859-1"` (or `latin1`) | each byte one character |
| `encoding="US-ASCII"` | bytes below 128, and any other is an error |

Any other encoding (`Shift_JIS`, `windows-1252`) is an error, as are bytes that aren't valid
in theirs.

### Conformance

`parse` passes every case of W3C's
[XML conformance test suite](https://www.w3.org/XML/Test/) for XML 1.0 (fifth edition) with
namespaces, for a reader that doesn't load external entities, except one. `rmt-e3e-13` refers to
an entity the document doesn't declare, which XML lets a reader skip when the internal subset has a
parameter entity reference. `parse` refuses it as an error instead, as it does an entity it
can't load. Every document the suite has that's read is also written with `stringify` and read back
the same. XML 1.1 isn't read.

## See also

- [`json`](../json/) for JSON.
- [`yaml`](../yaml/) and [`toml`](../toml/) for configuration files.
- [`file`](../file/) for reading and writing files.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/data-formats.md).
