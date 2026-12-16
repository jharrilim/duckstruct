// The `json` module's `parse` on JavaScript: the engine's own `JSON.parse`, its result
// turned into `Json` values. Wherever that could differ from the module's own parser
// (text that isn't JSON, a repeated key, a key that's a whole number, which JavaScript
// moves first, or a lone surrogate) it hands the text to that parser instead, so the two
// agree on every input, errors included. Loaded only when a program uses `json`. All
// assignments are idempotent so the same file may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Json =
  Duckstruct.Lib.Json ||
  (function () {
    var tag = Duckstruct.Lib.Traits.tag;
    var wholeNumber = /^(?:0|[1-9][0-9]*)$/;
    // Every string in the text, and whether a `:` follows it (a key).
    var strings = /"(?:[^"\\]|\\.)*"(\s*:)?/g;
    var differs = {};

    // `v` as a `Json` value, counting its keys in `count`.
    function convert(v, count) {
      switch (typeof v) {
        case "number":
          return tag({ value: v }, "json/Json::Number");
        case "boolean":
          return tag({ value: v }, "json/Json::Bool");
        case "string":
          if (!v.isWellFormed()) throw differs;
          return tag({ value: v }, "json/Json::String");
      }
      if (v === null) return tag({}, "json/Json::Null");
      if (Array.isArray(v)) {
        var items = new Array(v.length);
        for (var i = 0; i < v.length; i++) items[i] = convert(v[i], count);
        return tag({ items: items }, "json/Json::Array");
      }
      var keys = Object.keys(v);
      // Whole-number keys come first, so checking the first is enough.
      if (keys.length > 0 && wholeNumber.test(keys[0])) throw differs;
      count.keys += keys.length;
      var fields = new Array(keys.length);
      for (var k = 0; k < keys.length; k++) {
        if (!keys[k].isWellFormed()) throw differs;
        fields[k] = { key: keys[k], value: convert(v[keys[k]], count) };
      }
      return tag({ fields: fields }, "json/Json::Object");
    }

    // The keys in `text`: fewer objects' keys than these means one repeated.
    function keysIn(text) {
      var n = 0;
      var m;
      strings.lastIndex = 0;
      while ((m = strings.exec(text)) !== null) if (m[1] !== undefined) n++;
      return n;
    }

    return {
      // `text` parsed, by `JSON.parse` or else by `fallback`, the module's own parser.
      // `ok`: what `Result::Ok` is called, in a program with a `Result` of its own.
      parse: function (text, fallback, ok) {
        var raw;
        try {
          raw = JSON.parse(text);
        } catch (e) {
          return fallback(text);
        }
        var count = { keys: 0 };
        var value;
        try {
          value = convert(raw, count);
        } catch (e) {
          if (e === differs) return fallback(text);
          throw e;
        }
        if (count.keys > 0 && count.keys !== keysIn(text)) return fallback(text);
        return tag({ value: value }, ok || "Result::Ok");
      },
    };
  })();
