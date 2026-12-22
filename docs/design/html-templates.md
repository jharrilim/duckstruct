# HTML: escaping and templates

Issue #35. Server-rendered pages need two things the standard library didn't have:

- escaping text for HTML;
- templates whose values can't turn into markup or script.

The size to aim for is Go's: `html.EscapeString` and `html/template`, not Jinja.

## Decisions

1. **One module, `html`, written in Duckstruct with no leaves.** It's the same on both
   backends, and nothing in it needs the system.
2. **`escape`** writes the five characters that mean something in HTML (`& < > " '`) as
   references. That's safe between tags and in an attribute value in either quotes, and
   nowhere else. Templates only put values where it is.
3. **`unescape` follows the HTML standard's rules for text** (its "character reference
   state"), not a smaller set:
   - all 2,231 named references, from WHATWG's `entities.json`;
   - the old names that work without `;`, even before more letters;
   - numbers with or without `;`, where zero, surrogates and numbers past U+10FFFF are
     U+FFFD, and 128 to 159 map through Windows-1252 as browsers read them.

   The table is generated into `html.ds` as a top-level map, built once. The npm `entities`
   package (2.2.0) ships the same list as JSON: `entities.json` for the names with `;`, and
   `legacy.json` for those without it.
4. **`Template::parse(text)` and `template.render(value)`**, the issue's shape. This also
   leaves `html::parse` free for an HTML parser (#45).
   - `render` takes any value, read through `json::to_json`. A struct, a map or a `Json` the
     caller already has all work, and `Option::None` is `null`.
5. **Tags:**
   - `{{ path }}` writes a value. A path is `.`, or a name and then fields or list places.
   - `{{ if }}` … `{{ else }}` … `{{ end }}`, and `{{ for x in path }}` … `{{ end }}`.
   - `{{ raw path }}` writes trusted HTML, and `{{ "text" }}` writes literal text.
   - `{{-` and `-}}` trim the whitespace beside a tag.
   - A name is a loop's item, the innermost first, or else a field of the whole value.
   - A value that isn't there is a render error that names it, with its line and column. So
     is a list or an object where text goes.
6. **The template follows the HTML around each value, as a browser tokenizes it.**
   - `parse` runs the HTML standard's tokenizer states over the literal HTML: text, tags,
     attribute names and values in each kind of quotes, comments, `<!...>`, CDATA, and the
     raw text of `<script>` and the like up to its end tag.
   - A value is allowed only where escaping is safe: text, and an attribute value in quotes.
     It's refused, with the reason and the tag's line and column, anywhere else:
     - unquoted attribute values;
     - inside a tag or right after `<`;
     - `on…`, `style` and `srcdoc` attributes, and the attributes of `<animate>`, `<set>`
       and the like, which can set `href`;
     - raw text elements, after `<plaintext>`, comments, `<!...>`, and CDATA.
   - `raw` goes only in text.
7. **`if` and `for` give a set of places, not one.**
   - The places after an `if` are the union of its branches' places.
   - A `for` runs over its body until no new place turns up: those are where the body can
     start, and where what follows can.
   - Each value has to be safe from every place in the set. This allows
     `<input {{ if a }}checked{{ end }}>`, where the branches end in different places
     inside the tag. A rule that branches must end in the same place would refuse it, and the
     set is still sound.
8. **URLs:**
   - In a URL attribute (`href`, `src`, `action`, `formaction`, `xlink:href`, …), a value at
     the start is written as `#unsafe` if its scheme is `javascript:`, `vbscript:` or `data:`.
     The scheme is read as a URL parser reads it: in any case, with tabs and line breaks
     dropped and leading control characters and spaces ignored.
   - A value after a `/`, `?`, `#` or `:` in the literal text can't change the scheme, so it
     isn't checked.
   - So that literal text and values can't build a scheme together, `parse` refuses:
     - a value after literal text that could still be a scheme (`java{{ x }}`);
     - two values with nothing between them;
     - a `:` or `&` right after a value at the start.
9. **`<title>` and `<textarea>` are followed as ordinary HTML**, not as text without tags.
   Inside `<svg>` or `<math>` a browser reads tags there. Escaping is safe in their text
   either way, so this only makes the check see more, never less.
10. **A script's `<!--` is refused.** It moves where a browser ends the script (the
    standard's "script data escaped" states). Refusing it is simpler than following those
    states, and a template has no need for it.

## Costs

- Each loop builds its output in a map that's changed in place. Each loop body takes its
  accumulator apart first, as `xml.ds` does, so the map isn't shared and copied on each
  `set`.
- Line and column are kept as the lexer moves on, not counted from the start for each tag.
- A 236 KB template with 6,000 values parses and renders in under a second on either
  backend.

## Later

- Text templates, if wanted, as a module of their own. `"${}"` covers the common case.
- Loops over an object's fields, `else if`, and expressions other than paths.
- Contexts beyond HTML, such as values in JavaScript or CSS with their own escaping (Go's
  `html/template` does this). They're refused for now.
