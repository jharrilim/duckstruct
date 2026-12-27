// Writes what `browser` declares, from the W3C's machine-readable definitions of what browsers
// have (docs/design/browser.md):
//
//   npm ci && node generate.mjs
//
// - crates/std/browser/browser.ds: the module, one member to a line, as the compiler reads it.
// - members.tsv: every member there is, with where it's defined, and whether it's declared, or
//   why it isn't. page.mjs counts these.
//
// Neither is edited. What's to be otherwise goes in by-hand.mjs.

import fs from "node:fs";
import path from "node:path";
import { createRequire } from "node:module";
import { AGAIN, EVENTS, HANDLERS, LEFT_OUT, NAMES, TYPES } from "./by-hand.mjs";

const require = createRequire(import.meta.url);
const webidl = require("webidl2");
const here = import.meta.dirname;
const OUT = path.join(here, "../../crates/std/browser/browser.ds");

// Reading the definitions.

const idlDir = path.dirname(require.resolve("@webref/idl"));
const specs = {}; // Each specification's title and address, by its short name.
const types = new Map(); // Interfaces and namespaces.
const mixins = new Map();
const includes = [];
const typedefs = new Map();
const callbacks = new Map();
const callbackInterfaces = new Set();
const enums = new Set();
const dictionaries = new Set();

const attr = (x, name) => (x.extAttrs || []).find((a) => a.name === name);

// Where something's to be found: `null` for wherever what it's in is.
function exposed(x) {
  const a = attr(x, "Exposed");
  if (!a) return null;
  if (a.rhs.type === "*") return true;
  const names = Array.isArray(a.rhs.value) ? a.rhs.value.map((v) => v.value) : [a.rhs.value];
  return names.includes("Window");
}

for (const file of fs.readdirSync(idlDir).filter((f) => f.endsWith(".idl")).sort()) {
  const spec = file.slice(0, -4);
  const text = fs.readFileSync(path.join(idlDir, file), "utf8");
  const [, title, url] = text.match(/^\/\/ Source: (.*) \((\S+)\)$/m);
  specs[spec] = { title, url };
  for (const def of webidl.parse(text)) {
    switch (def.type) {
      case "interface":
      case "namespace":
      case "interface mixin": {
        const into = def.type === "interface mixin" ? mixins : types;
        if (!into.has(def.name)) {
          into.set(def.name, { name: def.name, kind: def.type, members: [], parent: null, page: true });
        }
        const type = into.get(def.name);
        const page = exposed(def);
        if (!def.partial) {
          type.spec = spec;
          type.parent = def.inheritance || type.parent;
          type.page = page ?? true;
          type.unnamed = !!attr(def, "LegacyNoInterfaceObject");
          type.within = attr(def, "LegacyNamespace")?.rhs.value;
        }
        const members = def.members.map((m) => ({
          idl: m,
          spec,
          // (A mixin's members are where what includes it is, unless they say otherwise.)
          page: exposed(m) ?? (def.partial || into === mixins ? page : null) ?? true,
        }));
        // A constructor is written as one, or was before as an attribute of the type.
        type.members.push(...members);
        break;
      }
      case "includes":
        includes.push([def.target, def.includes]);
        break;
      case "typedef":
        typedefs.set(def.name, def.idlType);
        break;
      case "callback":
        callbacks.set(def.name, def);
        break;
      case "callback interface":
        callbackInterfaces.add(def.name);
        break;
      case "enum":
        enums.add(def.name);
        break;
      case "dictionary":
        dictionaries.add(def.name);
        break;
    }
  }
}

// Names.

function snake(name) {
  if (Object.hasOwn(NAMES, name)) return NAMES[name];
  return name
    .replace(/([A-Za-z])([123])D(?![a-z])/g, "$1_$2d")
    .replace(/([a-z0-9])([A-Z])/g, "$1_$2")
    .replace(/([A-Z]+)([A-Z][a-z])/g, "$1_$2")
    .toLowerCase();
}

const string = (text) => JSON.stringify(text);

// Types, each `{ ds }`, or `{ why }` when it can't be written yet. A `null` it may be makes it
// `{ ds, none: true }`, which is an `Option` where that's the whole type.

const NUMBERS = {
  byte: "i32",
  octet: "i32",
  short: "i32",
  "unsigned short": "i32",
  long: "i32",
  "unsigned long": "u32",
  "long long": "f64",
  "unsigned long long": "f64",
  float: "f64",
  "unrestricted float": "f64",
  double: "f64",
  "unrestricted double": "f64",
};
const STRINGS = new Set(["DOMString", "USVString", "ByteString", "CSSOMString"]);
const BUFFERS =
  /^(ArrayBuffer|SharedArrayBuffer|DataView|(Big)?(Ui|I)nt\d+(Clamped)?Array|Float\d+Array|ArrayBufferView|BufferSource|AllowSharedBufferSource)$/;

const WHY = {
  any: "any value",
  buffers: "bytes and arrays of numbers",
  dictionary: "options objects",
  promise: "promises",
  function: "functions with what they can't be given yet",
  bigint: "64-bit integers",
  name: "names that aren't words",
  worker: "only in a worker",
  static: "values on a type",
  within: "types inside another name",
  type: "types that aren't declared",
  iterable: "lists that can be looped over",
};

const declared = (name) => {
  const type = types.get(name);
  return type && type.kind === "interface" && type.page && !type.within;
};

// `t`, `way`: whether it's given to the browser (`in`), from it (`out`), or both, as a
// property that's set is.
function typed(t, way, inside = false) {
  let out = written(t, way, inside);
  if (out.why) return out;
  if (t.nullable) out = { ...out, none: true };
  // Only the whole of a type can be an `Option`.
  if (inside && out.none) return { why: "function" };
  return out;
}

function written(t, way, inside) {
  if (t.union) {
    const each = t.idlType.map((one) => typed(one, way, false));
    const known = each.filter((one) => !one.why);
    // Fewer than it takes can be given it; all that it may be has to be known.
    const trusted = t.idlType.filter((one) => /^Trusted/.test(one.idlType));
    const left = t.idlType.filter((one, i) => each[i].why && !trusted.includes(one));
    if (!known.length || (way !== "in" && left.length)) return each.find((one) => one.why);
    const names = [];
    t.idlType.forEach((one, i) => {
      if (each[i].why || trusted.includes(one)) return;
      for (const name of each[i].each || [each[i].ds]) if (!names.includes(name)) names.push(name);
    });
    // A number is one type, the widest of them.
    const numbers = names.filter((n) => /^[iuf]\d+$/.test(n));
    if (numbers.length > 1) {
      const others = names.filter((n) => !numbers.includes(n));
      names.splice(0, names.length, "f64", ...others);
    }
    if (!names.length) return { why: "type" };
    return {
      ds: names.join(" | "),
      each: names,
      none: each.some((one) => one.none),
      less: left.length + trusted.length > 0 || each.some((one) => one.less),
    };
  }
  const name = t.idlType;
  if (t.generic) {
    const [of] = t.idlType;
    if (t.generic === "sequence" || t.generic === "FrozenArray") {
      const one = typed(of, way, true);
      if (one.why) return one;
      return { ds: `[${one.ds}]`, less: one.less };
    }
    if (t.generic === "Promise") return { why: "promise" };
    if (t.generic === "record") return { why: "dictionary" };
    return { why: "iterable" };
  }
  if (NUMBERS[name]) return { ds: NUMBERS[name] };
  if (name === "boolean") return { ds: "boolean" };
  if (name === "undefined") return { ds: "", each: [], none: true };
  if (name === "bigint") return { why: "bigint" };
  if (name === "any" || name === "object" || name === "symbol") return { why: "any" };
  if (STRINGS.has(name) || enums.has(name)) return { ds: "string" };
  if (BUFFERS.test(name)) return { why: "buffers" };
  if (typedefs.has(name)) return typed(typedefs.get(name), way, inside);
  if (dictionaries.has(name)) return { why: "dictionary" };
  if (callbacks.has(name)) return called(callbacks.get(name), way);
  if (callbackInterfaces.has(name)) return { why: "function" };
  if (declared(name)) return { ds: name };
  return { why: types.has(name) && !types.get(name).page ? "worker" : "type" };
}

// The type of a function the browser calls. (Any function will do where one that takes and
// gives anything is wanted, so it's given nothing.)
function called(callback, way) {
  if (callback.name === "Function" || callback.name === "VoidFunction") return { ds: "f()" };
  if (way === "out") return { why: "function" };
  const params = [];
  for (const param of callback.arguments) {
    if (param.variadic) return { why: "function" };
    const type = typed(param.idlType, "out", true);
    if (type.why) return { why: "function" };
    params.push(type.ds);
  }
  const ret = callback.idlType;
  // (What a handler gives isn't looked at, where it may be anything.)
  if (ret.idlType === "undefined" || ret.idlType === "any") return { ds: `f(${params.join(", ")})` };
  const gives = typed(ret, "in", true);
  if (gives.why || gives.each?.length > 1) return { why: "function" };
  return { ds: `f(${params.join(", ")}): ${gives.ds}` };
}

const whole = (type) => (type.none ? `Option<${type.ds}>` : type.ds);

// Which event each name is of: the type of all with that name, or what they all inherit from.

const events = await require("@webref/events").listAll();
const lineage = (name) => {
  const out = [];
  for (let at = name; at && types.has(at); at = types.get(at).parent) out.push(at);
  return out;
};
const eventTypes = new Map();
for (const { type, interface: is, targets } of events) {
  if (!is || !lineage(is).includes("Event")) continue;
  if (!targets.some((t) => !types.has(t.target) || types.get(t.target).page)) continue;
  if (!eventTypes.has(type)) eventTypes.set(type, []);
  eventTypes.get(type).push({ is, targets: targets.map((t) => t.target) });
}
function shared(names) {
  const [first, ...rest] = names.map((n) => lineage(n).filter(declared));
  return first.find((n) => rest.every((r) => r.includes(n))) || "Event";
}
const eventOf = (type) => shared((eventTypes.get(type) || [{ is: "Event" }]).map((e) => e.is));

// In the page itself a name is of what elements are sent, or else the document or the window. A
// notification can be clicked too, say, which isn't a `PointerEvent`.
const IN_PAGE = ["Element", "Document", "Window"];
const inPage = (owner) => lineage(owner).some((n) => n === "Node" || n === "Window");
function eventInPage(type) {
  if (Object.hasOwn(EVENTS, type)) return EVENTS[type];
  const all = eventTypes.get(type) || [];
  for (const of of IN_PAGE) {
    const own = all.filter((e) => e.targets.some((t) => t === "GlobalEventHandlers" || lineage(t).includes(of)));
    if (own.length) return shared(own.map((e) => e.is));
  }
  return eventOf(type);
}
// The one an `on...` property of `owner` is given.
function eventOn(type, owner) {
  if (inPage(owner)) return eventInPage(type);
  const all = eventTypes.get(type) || [];
  const own = all.filter((e) => e.targets.some((t) => lineage(owner).includes(t)));
  return own.length ? shared(own.map((e) => e.is)) : eventOf(type);
}

// Members, each `{ line }`, or `{ why }`.

function params(args, owner, name) {
  const out = [];
  let less = [];
  for (const arg of args) {
    const by = HANDLERS[`${owner}.${name}`]?.[arg.name];
    const type = by ? { ds: by } : typed(arg.idlType, "in");
    if (type.why) {
      // (Of any number of them, all it's for: `console.log()` says nothing.)
      if (!arg.optional && !(arg.variadic && out.length)) return { why: type.why };
      // It, and what's after it, can be left out.
      less.push(type.why);
      break;
    }
    if (type.less) less.push("type");
    const ds = whole(type);
    const label = snake(arg.name);
    if (arg.variadic) out.push(`${label}: ...${type.each?.length > 1 ? `(${ds})` : ds}`);
    else out.push(`${label}${arg.optional ? "?" : ""}: ${ds}`);
  }
  return { ds: out, less };
}

function method(owner, name, m, self) {
  const js = m.name;
  const given = params(m.arguments, owner, js);
  if (given.why) return given;
  const known = TYPES[`${owner}.${js}`];
  let ret = "";
  if (known) ret = `: ${known}`;
  else if (m.type === "constructor") ret = `: ${owner}`;
  else {
    const type = typed(m.idlType, "out");
    if (type.why) return type;
    if (type.ds) ret = `: ${whole(type)}`;
  }
  const all = [...(self ? ["self"] : []), ...given.ds];
  const by = name === js || m.type === "constructor" ? "" : ` = ${string(js)}`;
  const line = (all) => `f ${name}(${all.join(", ")})${ret}${by}`;
  return { line: line(all), less: given.less, params: given.ds, all, ret, write: line };
}

// The member called `js` of `owner`: `all` are its definitions, several for an overloaded method.
function member(owner, js, all, kind) {
  const [{ idl: m }] = all;
  // A constant keeps its capitals: `VIEWPORT` and `viewport()` are both WebGL's.
  const name = m.type === "const" ? js : snake(js);
  const by = name === js ? "" : ` = ${string(js)}`;
  if (!/^\w+$/.test(js)) return { why: "name" };
  if (LEFT_OUT[`${owner}.${js}`]) return { why: LEFT_OUT[`${owner}.${js}`] };
  if (m.type === "const") {
    const type = typed(m.idlType, "out");
    return type.why ? type : { line: `let ${name}: ${type.ds}${by}` };
  }
  if (m.type === "attribute") {
    if (m.special === "static" || kind === "namespace") return { why: "static" };
    const set = !m.readonly;
    const known = TYPES[`${owner}.${js}`];
    let type = known ? { ds: known } : null;
    if (!type && m.idlType.idlType === "EventHandler") {
      type = { ds: `f(${eventOn(js.slice(2), owner)})`, none: true };
    }
    type ??= typed(m.idlType, set ? "both" : "out");
    if (type.why) return type;
    return { line: `${set ? "" : "let "}${name}: ${whole(type)}${by}`, less: type.less ? ["type"] : [] };
  }
  const self = m.special !== "static" && kind !== "namespace" && m.type !== "constructor";
  const each = all.map(({ idl }) => method(owner, name, idl, self));
  const can = each.filter((one) => one.line);
  if (!can.length) return each[0];
  // The first with all it takes, or the one that takes most.
  const most = [...can].sort((a, b) => b.params.length - a.params.length)[0];
  const one = can.find((c) => !c.less.length) || most;
  // Another that takes one thing more is the same, with that left out.
  let merged = 1;
  for (const more of can) {
    const n = one.params.length;
    if (more === one || more.less.length || more.params.length !== n + 1 || more.ret !== one.ret) continue;
    const [last] = more.params.slice(-1);
    if (one.params.some((p, i) => p !== more.params[i]) || !/^\w+: (?!\.\.\.)/.test(last)) continue;
    one.params.push(last.replace(":", "?:"));
    one.all.push(last.replace(":", "?:"));
    one.line = one.write(one.all);
    merged += 1;
  }
  const others = each.length > merged ? ["overloads"] : [];
  return { line: one.line, less: [...one.less, ...others] };
}

for (const [into, from] of includes) {
  const type = types.get(into);
  const mixin = mixins.get(from);
  if (!type || !mixin) continue;
  type.members.push(...mixin.members.map((m) => ({ ...m, from })));
}
for (const [into, all] of Object.entries(AGAIN)) {
  for (const [from, js] of all) {
    const again = types.get(from).members.find((m) => m.idl.name === js);
    if (!again) throw new Error(`by-hand.mjs: ${from} has no ${js}`);
    types.get(into).members.push({ ...again, again: true });
  }
}

// The properties of `element.style`, which the definitions have as "one for each CSS property".
const css = (await require("@webref/css").listAll()).properties.filter((p) => !p.legacyAliasOf);
specs["css-properties"] = {
  title: "CSS properties, in `element.style`",
  url: "https://drafts.csswg.org/cssom/#csspropertiesandvalues",
};
for (const { name, styleDeclaration } of css) {
  const js = styleDeclaration.find((n) => /^[a-z]\w*$/.test(n));
  if (!js || js === "float") continue;
  types.get("CSSStyleProperties").members.push({
    idl: { type: "attribute", name: js, idlType: { idlType: "CSSOMString" }, extAttrs: [] },
    spec: "css-properties",
    page: true,
    css: name,
  });
}

const COUNTED = new Set(["attribute", "operation", "const", "constructor"]);
const rows = new Map(); // Each member there is, by where it's defined.
const lines = [];
// The names each type has, and the browser's for them.
const named = new Map();
const clashes = [];

const names = [...types.keys()].sort((a, b) => (a < b ? -1 : 1));
for (const typeName of names) {
  const type = types.get(typeName);
  const groups = new Map();
  for (const m of type.members) {
    if (!COUNTED.has(m.idl.type)) continue;
    const js = m.idl.type === "constructor" ? "new" : m.idl.name;
    // (An operation without a name is `list[i]`, or how it's written as a string.)
    if (!js) continue;
    const key = `${m.idl.special === "static" ? "static " : ""}${js}`;
    if (!groups.has(key)) groups.set(key, []);
    groups.get(key).push(m);
  }
  const out = [];
  const seen = new Map();
  for (const [key, all] of groups) {
    const js = key.replace(/^static /, "");
    const onPage = all.filter((m) => m.page);
    let got;
    if (!type.page || !onPage.length) got = { why: "worker" };
    else if (type.within) got = { why: "within" };
    else got = member(typeName, js, onPage, type.kind);
    const name = got.line && (all[0].idl.type === "const" ? js : snake(js));
    if (name && seen.has(name)) {
      // One the page has twice, as a value on the type and as a method of its objects.
      clashes.push(`${typeName}.${js} and ${seen.get(name)}`);
      got = { why: "type" };
    }
    if (got.line) {
      seen.set(name, js);
      out.push(got.line);
    }
    const [first] = all;
    if (first.again) continue;
    const id = `${first.from || typeName}.${key}`;
    const row = {
      spec: first.spec,
      id,
      kind: first.idl.type,
      status: got.line ? (got.less?.length ? "partly" : "declared") : "left out",
      why: [...new Set(got.line ? got.less : [got.why])].filter(Boolean).join(", "),
      types: [typeName],
      css: first.css,
      declares: got.line ? name : "",
    };
    // A mixin's is one member, however many types have it: as it is in the one it's best in.
    const before = rows.get(id);
    if (!before) rows.set(id, row);
    else {
      const rank = ["left out", "partly", "declared"];
      const best = rank.indexOf(row.status) > rank.indexOf(before.status) ? row : before;
      rows.set(id, { ...best, types: [...before.types, typeName] });
    }
  }
  // How it's written as a string, which the definitions have without a name.
  if (type.members.some((m) => m.page && m.idl.special === "stringifier") && !seen.has("to_string")) {
    out.push('f to_string(self): string = "toString"');
  }
  const has = type.kind === "namespace" ? out.length > 0 : declared(typeName);
  if (!has) continue;
  named.set(typeName, seen);
  const parent = type.parent && declared(type.parent) ? `: ${type.parent}` : "";
  if (!out.length) lines.push(`  type ${typeName}${parent} {}`);
  else lines.push(`  type ${typeName}${parent} {`, ...out.map((l) => `    ${l}`), "  }");
}

// Nor may one have the name of another that the type inherits.
for (const [typeName, names] of named) {
  for (let up = types.get(typeName).parent; up; up = types.get(up)?.parent) {
    for (const [name, js] of names) {
      const theirs = named.get(up)?.get(name);
      if (theirs && theirs !== js) throw new Error(`${typeName}.${js} and ${up}.${theirs} are both ${name}`);
    }
  }
}

const elements = await require("@webref/elements").listAll();
const tags = elements.html.elements.filter((e) => declared(e.interface));
const table = (name, cases, other) => [
  `  type ${name} = match {`,
  ...cases.map(([text, ty]) => `    ${string(text)} => ${ty},`),
  `    _ => ${other},`,
  "  }",
];
const byName = (a, b) => (a[0] < b[0] ? -1 : 1);
const elementOf = tags
  .filter((e) => !e.obsolete || e.interface !== "HTMLUnknownElement")
  .map((e) => [e.name, e.interface])
  .filter(([, is]) => is !== "HTMLElement")
  .sort(byName);
const eventCases = (of) =>
  [...eventTypes.keys()]
    .map((type) => [type, of(type)])
    .filter(([, is]) => is !== "Event")
    .sort(byName);

fs.mkdirSync(path.dirname(OUT), { recursive: true });
fs.writeFileSync(
  OUT,
  `// Written by tools/browser/generate.mjs. Don't edit it: see docs/design/browser.md.
//
// What a page has, by the names JavaScript has for it in snake_case. What may be \`null\` is an
// \`Option\`, and what can't be set is a \`let\`. After a name is the browser's own for it, where
// that isn't the same. Each member is on a line of its own, which the compiler counts on: it
// reads those a program names (crates/std/src/browser.rs).

pub extern "js" {
  let document: Document
  let window: Window
${[...table("ElementOf", elementOf, "HTMLElement"), ...table("EventOf", eventCases(eventOf), "Event"), ...table("PageEventOf", eventCases(eventInPage), "Event"), ...lines].join("\n")}
}
`,
);

// What MDN has of each member in Chrome, Firefox and Safari: `yes`, `no`, or `?` where it
// doesn't have the member.
const mdn = JSON.parse(fs.readFileSync(require.resolve("@mdn/browser-compat-data"), "utf8"));
function inAll({ support }) {
  const has = (browser) => {
    const s = support[browser];
    const [now] = Array.isArray(s) ? s : [s];
    return !!now && !!now.version_added && now.version_added !== "preview" && !now.version_removed && !now.flags;
  };
  return ["chrome", "firefox", "safari"].every(has) ? "yes" : "no";
}
function supported(row) {
  const property = row.css && mdn.css.properties[row.css]?.__compat;
  if (row.css) return property ? inAll(property) : "?";
  const js = row.id.slice(row.id.indexOf(".") + 1).replace(/^static /, "");
  for (const type of row.types) {
    const api = mdn.api[type] || (type === "Window" && mdn.api);
    if (!api) continue;
    const key = row.kind === "constructor" ? type : js;
    const event = js.startsWith("on") && api[`${js.slice(2)}_event`];
    const entry = api[key] || api[`${key}_static`] || event || (type === "Window" && mdn.api[key]);
    if (entry?.__compat) return inAll(entry.__compat);
  }
  return "?";
}

const tsv = [...rows.values()].sort((a, b) => (a.spec === b.spec ? (a.id < b.id ? -1 : 1) : a.spec < b.spec ? -1 : 1));
fs.writeFileSync(
  path.join(here, "members.tsv"),
  [
    "# Written by generate.mjs: each member there is, with where it's defined, whether it's declared, what",
    "# that waits for, its name here, the types that have it, and whether MDN says all three browsers do.",
    "spec\tmember\tkind\tstatus\twaits for\tname\ttypes\tmdn",
    ...tsv.map((r) => [r.spec, r.id, r.kind, r.status, r.why, r.declares, r.types.join(" "), supported(r)].join("\t")),
    "",
  ].join("\n"),
);
const used = new Set(tsv.map((r) => r.spec));
fs.writeFileSync(
  path.join(here, "specs.json"),
  JSON.stringify(Object.fromEntries(Object.entries(specs).filter(([s]) => used.has(s))), null, 1) + "\n",
);

// One type's name for two of the browser's, one of them inherited.
for (const name of names.filter(declared)) {
  const known = new Map();
  for (const at of lineage(name)) {
    for (const m of types.get(at).members) {
      if (!COUNTED.has(m.idl.type) || m.idl.type === "constructor" || !m.idl.name) continue;
      const here = m.idl.type === "const" ? m.idl.name : snake(m.idl.name);
      if (known.has(here) && known.get(here) !== m.idl.name) {
        clashes.push(`${name}: ${m.idl.name} and ${known.get(here)}`);
      }
      known.set(here, m.idl.name);
    }
  }
}

const count = (status) => tsv.filter((r) => r.status === status).length;
console.log(`${tsv.length} members: ${count("declared")} declared, ${count("partly")} partly, ${count("left out")} left out`);
const reasons = {};
for (const r of tsv.filter((r) => r.status === "left out")) reasons[r.why] = (reasons[r.why] || 0) + 1;
for (const [why, n] of Object.entries(reasons).sort((a, b) => b[1] - a[1])) console.log(`  ${n}  ${WHY[why] || why}`);
if (clashes.length) console.log(`two with one name:\n  ${clashes.join("\n  ")}`);
