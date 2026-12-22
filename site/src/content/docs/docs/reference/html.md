---
title: html
description: Text escaped for HTML and read back, and templates that escape each value by where it lands in the page.
tableOfContents:
  maxHeadingLevel: 4
---

Escaping text for HTML and reading character references back, as a browser reads them. Also
templates that check where each value lands in the HTML, escape it, and refuse the places
where escaping can't make it safe.

```duckstruct nocheck
use html
```

**Backends:** both. `html` is a builtin module: `use html` means this one, not an `html.ds`
of your own.

```duckstruct
use html::{ Template }

struct Duck { name: string, link: string }
struct Page { title: string, ducks: [Duck] }

let page = Page {
  title: "Ducks & geese",
  ducks: [Duck { name: "<dot>", link: "/ducks/dot" }, Duck { name: "mo", link: "javascript:alert(1)" }],
}
match Template::parse("<h1>{{ title }}</h1>{{ for duck in ducks }}<a href=\"{{ duck.link }}\">{{ duck.name }}</a>{{ end }}") {
  Result::Ok { value } => print(value.render(page)),
  Result::Err { error } => print(error.message()),
}
// Result::Ok { value: "<h1>Ducks &amp; geese</h1><a href=\"/ducks/dot\">&lt;dot&gt;</a><a href=\"#unsafe\">mo</a>" }
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`escape`](#escape) | Escapes the five characters that mean something in HTML. |
| [`unescape`](#unescape) | Replaces character references with the characters they stand for, as a browser reads text between tags. |

### Types

| Name | Description |
| --- | --- |
| [`Template`](#template) | A template, read and checked, ready to render. |
| [`TemplateError`](#templateerror) | What's wrong with a template, or with a value given to one, and where. |

## Functions

### `escape`

```duckstruct nocheck
f escape(text: string): string
```

Escapes the five characters that mean something in HTML.

Returns `text` with `&`, `<`, `>`, `"` and `'` written as `&amp;`, `&lt;`, `&gt;`, `&quot;`
and `&#39;`. The result is safe between tags and in an attribute value in either kind of
quotes. It isn't safe in an attribute value without quotes, nor inside `<script>` or `<style>`.
[Templates](#template) only put values where it is.

```duckstruct
use html

print(html::escape("<a title='x'>Ducks & \"geese\"</a>"))
// &lt;a title=&#39;x&#39;&gt;Ducks &amp; &quot;geese&quot;&lt;/a&gt;
```

### `unescape`

```duckstruct nocheck
f unescape(text: string): string
```

Replaces character references with the characters they stand for, as a browser reads text
between tags.

It follows the HTML standard's rules for text:

- **Numbers:** `&#233;` and `&#xE9;`, with or without the `;`. Zero, a surrogate, or a
  number past U+10FFFF is `�` (U+FFFD). From 128 to 159 a number is the character
  Windows-1252 has there, as browsers read it, so `&#150;` is `–`.
- **Names:** each of the standard's 2,231 named references, such as `&eacute;` and
  `&NotEqualTilde;`. A few old ones are read without their `;` (`&copy`, `&amp`, `&lt`), even
  before more letters: `&notit;` is `¬it;`.
- **Anything else:** an `&` that starts none of these stays as it is.

It never fails, as a browser's reading doesn't. `unescape(escape(text))` is `text`.

```duckstruct
use html

print(html::unescape("caf&eacute; &#x1F986; &amp;&lt;b&gt;"))   // café 🦆 &<b>
print(html::unescape("&copy 2026, &notit; &zzz;"))              // © 2026, ¬it; &zzz;
```

## Types

### `Template`

```duckstruct nocheck
pub opaque struct Template
```

A template, read and checked, ready to render.

It's HTML with tags in `{{ }}` for values:

| Tag | What it writes |
| --- | --- |
| `{{ name }}`, `{{ a.b.0 }}` | A value, escaped. A path is a name, then `.` and a field's name or an item's place. |
| `{{ . }}` | The whole value given to [`render`](#templaterender). |
| `{{ if name }}` … `{{ else }}` … `{{ end }}` | The first part if the value is true (see below), else the part after `else`, which can be left out. |
| `{{ for item in items }}` … `{{ end }}` | The part inside once for each item of a list, with `item` naming it. |
| `{{ raw name }}` | A value as it is, not escaped: HTML you trust. Only between tags. |
| `{{ "text" }}` | The text, escaped: `{{ "{{" }}` writes `{{`. |

- **Names:** a name is a loop's item, the innermost first, or else a field of the whole value.
- **True values:** `if` takes its first part unless the value is `false`, `null`, `0`, `""`,
  `[]` or `{}`.
- **Trimming:** a `-` just inside the braces trims the spaces and line breaks beside the tag on
  that side. `{{- end }}` trims the space before it, and `{{ end -}}` the space after.

See [Where a value can go](#where-a-value-can-go) for what [`parse`](#templateparse) checks.

#### `Template::parse`

```duckstruct nocheck
f parse(text: string): Result<Template, TemplateError>
```

Reads `text` as a template, and checks that each value is somewhere escaping makes it safe.

**Errors:**
- a tag that isn't one, isn't closed with `}}`, or is in the wrong place (an `end` with
  nothing to close, an `else` outside an `if`, or an `if` or `for` with no `end`);
- `if` and `for` nested more than 100 deep;
- a value in a place escaping can't make safe (see
  [Where a value can go](#where-a-value-can-go));
- `<!--` inside `<script>`, which changes where a browser ends the script.

```duckstruct
use html::{ Template }

match Template::parse("<script>let name = '{{ name }}'</script>") {
  Result::Ok { value } => print("read"),
  Result::Err { error } => print(error.message()),
}
// `{{ name }}` can't go here: it's inside `<script>`, where escaping for HTML doesn't make JavaScript safe at line 1, column 21
```

#### `Template.render`

```duckstruct nocheck
f render(self, value): Result<string, TemplateError>
```

Returns the template with the values from `value` in it.

`value` is any value JSON can hold: a struct, a map, a list, a [`Json`](../json/#json) you
have already. It's read as [`json::to_json`](../json/#to_json) returns it, so an
`Option::None` is `null`, which writes nothing.

Strings are written as they are, and numbers and booleans as [`print`](../prelude/#print)
writes them. Each is escaped, unless it's `raw`. A value at the start of a URL is checked
too (see [URLs](#urls)).

**Errors:**
- a value that isn't in `value` (a field, or an item past the end of a list);
- a list or an object in place of text;
- a `for` over something that isn't a list.

```duckstruct
use html::{ Template }

match Template::parse("<p>{{ titel }}</p>") {
  Result::Ok { value } => print(value.render(["title": "Ducks"])),
  Result::Err { error } => print(error.message()),
}
// Result::Err { error: TemplateError { reason: "`titel` isn't in the value given: it has no `titel`", line: 1, column: 4 } }
```

### `TemplateError`

```duckstruct nocheck
pub struct TemplateError {
  reason: string,
  line: i32,     // where the tag or the HTML is, counted from 1
  column: i32,   // in characters, counted from 1
}
```

What's wrong with a template, or with a value given to one, and where.

It implements [`Error`](../prelude/#error): `message()` is the reason, then
`at line …, column …`.

## Notes

### Where a value can go

[`Template::parse`](#templateparse) follows the template's HTML as a browser reads it (the
HTML standard's tokenizer), from text into tags, attribute values, comments and `<script>`. At
each value it knows where it is, so escaping is enough there, or the template is refused.

| Where | |
| --- | --- |
| Text between tags, `<title>`, `<textarea>` | Yes |
| An attribute value in `"` or `'` quotes | Yes, with [URLs](#urls) checked |
| An attribute value without quotes (`a={{ x }}`) | No: put it in quotes |
| Inside a tag, outside a value (`<a {{ x }}>`), or right after `<` | No |
| `on…` attributes, `style`, `srcdoc` | No: they hold JavaScript, CSS or a page |
| The attributes of `<animate>`, `<set>` and the like | No: they can set `href` |
| `<script>`, `<style>`, `<xmp>`, `<iframe>`, `<noscript>`, `<noembed>`, `<noframes>`, after `<plaintext>` | No |
| Comments, `<!...>`, `<?...>`, CDATA sections | No |

`raw` goes only between tags.

`if` and `for` can leave the HTML in more than one place. A branch can end inside an attribute
when the other doesn't, and a loop's body can end somewhere other than where it started. What
follows is checked from each of those places, and the value must be safe in all of them.

### URLs

In an attribute whose value is a URL (`href`, `src`, `action`, `formaction` and the like), a
value at the start is checked as it's written: one whose scheme is `javascript:`,
`vbscript:` or `data:` is written as `#unsafe`. The scheme is read as a browser reads it: in
any case, with tabs and line breaks dropped, and leading spaces and control characters
ignored.

A value after text that settles the scheme, a `/`, `?`, `#` or `:`, isn't checked, as it
can't change it. To keep a value and the text around it from making a scheme together,
[`parse`](#templateparse) refuses:

- a value after other text that could still be a scheme (`java{{ x }}` in `href`);
- two values with nothing between them (`{{ a }}{{ b }}` in `href`);
- a `:`, or a reference that could be one, right after a value at the start
  (`{{ x }}:y` in `href`).

```duckstruct
use html::{ Template }

match Template::parse("<a href=\"{{ to }}\">x</a> <a href=\"/search?q={{ to }}\">y</a>") {
  Result::Ok { value } => print(value.render(["to": " JavaScript:alert(1)"])),
  Result::Err { error } => print(error.message()),
}
// Result::Ok { value: "<a href=\"#unsafe\">x</a> <a href=\"/search?q= JavaScript:alert(1)\">y</a>" }
```

## See also

- [json](../json/): the values a template reads.
- [http](../http/): a server to send the pages from.
- [xml](../xml/): reading and writing XML.
