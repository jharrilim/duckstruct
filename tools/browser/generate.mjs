// Writes what `browser` declares, from the W3C's machine-readable definitions of what browsers
// have (docs/design/browser.md):
//
//   npm ci && node generate.mjs
//
// - crates/std/browser/*.ds: the module, one member to a line, as the compiler reads it. There's a
//   file for each specification that defines a type, and `browser.ds` for what none of them does.
//   `files.rs` puts them together.
// - members/*.tsv: every member there is, in a file for the specification that defines it: whether
//   it's declared, or what that waits for, its name here, the types that have it, whether MDN says
//   all three browsers do, and its page there (or each type's). page.mjs counts these.
//
// Neither is edited. What's to be otherwise goes in by-hand.mjs.

import fs from "node:fs";
import path from "node:path";
import { createRequire } from "node:module";
import { MEMBERS } from "./members.mjs";
import { writePrograms } from "./programs.mjs";
import { AGAIN, ALWAYS, CLASSES, EVENTS, FILLS, PARAMETERS, LEFT_OUT, LINES, STAND_FOR, CONTEXTS, MAYBE, NAMES, TYPES } from "./by-hand.mjs";

const require = createRequire(import.meta.url);
const webidl = require("webidl2");
const here = import.meta.dirname;
const OUT = path.join(here, "../../crates/std/browser");

// Reading the definitions.

const idlDir = path.dirname(require.resolve("@webref/idl"));
const specs = {}; // Each specification's title and address, by its short name.
const types = new Map(); // Interfaces and namespaces.
const mixins = new Map();
const includes = [];
const typedefs = new Map([["WindowProxy", { idlType: "Window" }]]);
const callbacks = new Map();
const callbackInterfaces = new Map();
const enums = new Map();
const dictionaries = new Map();
const definedIn = new Map(); // The specification that each name is from.

const attr = (x, name) => (x.extAttrs || []).find((a) => a.name === name);

// The workers there are for a program to be: what's for others, which draw or lay out, isn't declared.
const WORKERS = ["Worker", "DedicatedWorker", "SharedWorker", "ServiceWorker", "AudioWorklet"];

// Whether something's to be found in a page or one of those: `null` for wherever what it's in is.
function exposed(x) {
  const a = attr(x, "Exposed");
  if (!a) return null;
  if (a.rhs.type === "*") return true;
  const names = Array.isArray(a.rhs.value) ? a.rhs.value.map((v) => v.value) : [a.rhs.value];
  return names.some((name) => name === "Window" || WORKERS.includes(name));
}

for (const file of fs.readdirSync(idlDir).filter((f) => f.endsWith(".idl")).sort()) {
  const spec = file.slice(0, -4);
  const text = fs.readFileSync(path.join(idlDir, file), "utf8");
  const [, title, url] = text.match(/^\/\/ Source: (.*) \((\S+)\)$/m);
  specs[spec] = { title, url };
  for (const def of webidl.parse(text)) {
    if (def.name && !def.partial) definedIn.set(def.name, spec);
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
          // What it was called before: `SVGPoint`.
          const before = attr(def, "LegacyWindowAlias")?.rhs.value || [];
          for (const name of [before].flat()) typedefs.set(name.value ?? name, { idlType: def.name });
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
        callbackInterfaces.set(def.name, def.members.find((m) => m.type === "operation"));
        // What it has besides the function is constants: `NodeFilter::SHOW_ELEMENT`.
        types.set(def.name, {
          name: def.name,
          kind: def.type,
          spec,
          parent: null,
          page: exposed(def) ?? true,
          members: def.members.filter((m) => m.type === "const").map((idl) => ({ idl, spec, page: true })),
        });
        break;
      case "enum":
        enums.set(def.name, def.values.map((v) => v.value));
        break;
      case "dictionary": {
        if (!dictionaries.has(def.name)) dictionaries.set(def.name, { parent: null, members: [] });
        const options = dictionaries.get(def.name);
        options.parent = def.inheritance || options.parent;
        options.members.push(...def.members);
        break;
      }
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
// What crosses as bytes, or as an array of numbers: a copy.
const BUFFERS = {
  ArrayBuffer: "bytes",
  SharedArrayBuffer: "bytes",
  DataView: "bytes",
  Uint8Array: "bytes",
  Uint8ClampedArray: "bytes",
  Int8Array: "[i8]",
  Int16Array: "[i16]",
  Uint16Array: "[u16]",
  Int32Array: "[i32]",
  Uint32Array: "[u32]",
  BigInt64Array: "[i64]",
  BigUint64Array: "[u64]",
  Float16Array: "[f16]",
  Float32Array: "[f32]",
  Float64Array: "[f64]",
};
const VIEWS = Object.keys(BUFFERS).filter((n) => !/Buffer|DataView|Clamped/.test(n));
// Any of them.
const ANY_BUFFER = /^(ArrayBufferView|BufferSource|AllowSharedBufferSource)$/;

const WHY = {
  worklet: "only in a worklet that draws or lays out",
  name: "names that aren't words",
  fills: "writes to more than one thing it's given, or later",
  trusted: "trusted types",
  function: "functions that take any number of things",
  iterable: "lists that come bit by bit",
  type: "types that aren't declared",
};

const declared = (name) => {
  const type = types.get(name);
  return type && type.kind === "interface" && type.page;
};
// A type's name here: one that's in another's is called after both (`WebAssemblyModule`).
const dsName = (name) => `${types.get(name)?.within || ""}${name}`;
const jsName = (name) => (types.get(name)?.within ? `${types.get(name).within}.${name}` : name);

// What's declared besides the types, each once something has it: options, sets of strings and buffers.
const others = new Map();
function needs(name, make) {
  if (!others.has(name)) {
    others.set(name, []);
    others.set(name, make());
  }
  return name;
}

function options(name) {
  const { parent, members } = dictionaries.get(name);
  const own = members.flatMap((m) => {
    const type = typed(m.idlType, "both");
    const [here, by] = [snake(m.name), snake(m.name) === m.name ? "" : ` = ${string(m.name)}`];
    if (type.why || !/^\w+$/.test(m.name)) return [];
    const there = ALWAYS.has(name) || (m.required && !MAYBE.has(`${name}.${m.name}`));
    return [`    ${here}${there ? "" : "?"}: ${whole(type)}${by}`];
  });
  const from = parent ? `: ${needs(parent, () => options(parent))}` : "";
  return own.length ? [`  type ${name}${from} = {`, ...own, "  }"] : [`  type ${name}${from} = {}`];
}

const JS_VALUE = () => needs("JsValue", () => ["  type JsValue = _"]);

// `t`, `way`: whether it's given to the browser (`in`), from it (`out`), or both, as a
// property that's set is.
function typed(t, way) {
  const out = written(t, way);
  return !out.why && t.nullable ? { ...out, none: true } : out;
}

function written(t, way) {
  if (t.union) {
    const each = t.idlType.map((one) => typed(one, way));
    const known = each.filter((one) => !one.why);
    // Fewer than it takes can be given it; all that it may be has to be known.
    const trusted = t.idlType.filter((one) => way !== "in" && /^Trusted/.test(one.idlType));
    const left = t.idlType.filter((one, i) => each[i].why && !trusted.includes(one));
    if (!known.length || (way !== "in" && left.length)) return each.find((one) => one.why);
    const names = [];
    t.idlType.forEach((one, i) => {
      if (each[i].why || trusted.includes(one)) return;
      for (const name of each[i].each || [each[i].ds]) if (!names.includes(name)) names.push(name);
    });
    // (What nearly any program gives comes first.)
    if (names.some((n) => /^Trusted/.test(n))) names.sort((a, b) => /^Trusted/.test(a) - /^Trusted/.test(b));
    // A number is one type, the widest of them.
    const numbers = names.filter((n) => /^[iuf]\d+$/.test(n) && n !== "i64");
    if (numbers.length > 1) {
      const others = names.filter((n) => !numbers.includes(n));
      names.splice(0, names.length, "f64", ...others);
    }
    if (!names.length) return { why: "type" };
    // (Any value is one of any others.)
    if (names.includes("JsValue")) return { ds: "JsValue", each: ["JsValue"] };
    return {
      ds: names.join(" | "),
      each: names,
      none: each.some((one) => one.none),
      less: trusted.length ? "trusted" : left.length ? each.find((one) => one.why).why : each.find((one) => one.less)?.less,
    };
  }
  const name = t.idlType;
  if (t.generic) {
    const [of] = t.idlType;
    if (t.generic === "sequence" || t.generic === "FrozenArray") {
      const one = typed(of, way);
      if (one.why) return one;
      // (Lists of strings in a list are pairs, wherever there are any: a name and a value.)
      if (one.ds === "[string]") return { ds: "[(string, string)]" };
      return { ds: `[${whole(one)}]`, less: one.less };
    }
    if (t.generic === "ObservableArray") return written({ generic: "FrozenArray", idlType: [of] }, way);
    if (t.generic === "Promise") {
      const one = of.idlType === "undefined" ? { ds: "_" } : typed(of, way);
      if (one.why) return one;
      if (way !== "in") return { ds: `Task<Result<${whole(one)}, BrowserError>>`, less: one.less };
      // What a program gives has no error the browser knows of, and may be there already.
      const task = `Task<${whole(one)}>`;
      return one.ds === "_" || one.ds === "JsValue"
        ? { ds: task, less: one.less }
        : { ds: `${one.ds} | ${task}`, each: [...(one.each || [one.ds]), task], none: one.none, less: one.less };
    }
    if (t.generic === "record") {
      const one = typed(t.idlType[1], way);
      return one.why ? one : { ds: `Map<string, ${whole(one)}>`, less: one.less };
    }
    // (A list is one, all there at once.)
    if (way === "in") return written({ generic: "sequence", idlType: [of] }, way);
    return { why: "iterable" };
  }
  if (NUMBERS[name]) return { ds: NUMBERS[name] };
  if (name === "boolean") return { ds: "boolean" };
  if (name === "undefined") return { ds: "", each: [], none: true };
  if (name === "bigint") return { ds: "i64" };
  if (name === "any" || name === "object" || name === "symbol") return { ds: JS_VALUE() };
  if (STRINGS.has(name)) return { ds: "string" };
  if (enums.has(name)) {
    const words = enums.get(name).map(string).join(" | ");
    return { ds: needs(name, () => [`  type ${name} = ${words}`]) };
  }
  if (BUFFERS[name]) return { ds: needs(name, () => [`  type ${name} = ${BUFFERS[name]}`]) };
  if (ANY_BUFFER.test(name)) {
    for (const view of VIEWS) written({ idlType: view }, way);
    return { ds: needs("BufferSource", () => [`  type BufferSource = ${VIEWS.join(" | ")}`]) };
  }
  // (In options too, for a type that's only ever given.)
  const given = way === "in" || (way === "both" && typedefs.has(name));
  const others = given ? (STAND_FOR[name] || []).map((one) => written({ idlType: one }, "out")) : [];
  const withOthers = (own) => {
    const each = [...own, ...others.filter((one) => !one.why).map((one) => one.ds)];
    return { ds: each.join(" | "), each };
  };
  if (typedefs.has(name)) {
    const it = typed(typedefs.get(name), way);
    return it.why || !others.length ? it : withOthers(it.each || [it.ds]);
  }
  if (dictionaries.has(name)) return withOthers([needs(name, () => options(name))]);
  if (callbacks.has(name)) return called(callbacks.get(name));
  if (callbackInterfaces.has(name)) return called(callbackInterfaces.get(name));
  if (declared(name)) return { ds: dsName(name) };
  return { why: types.has(name) && !types.get(name).page ? "worklet" : "type" };
}

// The type of a function the browser calls. (Any function will do where one that takes and
// gives anything is wanted, so it's given nothing.)
function called(callback) {
  if (callback.name === "Function" || callback.name === "VoidFunction") return { ds: "f()" };
  const params = [];
  for (const param of callback.arguments) {
    if (param.variadic) return { why: "function" };
    const type = typed(param.idlType, "out");
    if (type.why) return type;
    params.push(whole(type));
  }
  const ret = callback.idlType;
  // (What a handler gives isn't looked at, where it may be anything.)
  // Nor where that's a promise of anything: one that has nothing to wait for gives it at once.
  const looked = ret.generic === "Promise" ? ret.idlType[0] : ret;
  if (looked.idlType === "undefined" || looked.idlType === "any") return { ds: `f(${params.join(", ")})` };
  const gives = typed(ret, "in");
  if (gives.why) return gives;
  return { ds: `f(${params.join(", ")}): ${gives.each?.length > 1 && !gives.none ? `(${gives.ds})` : whole(gives)}` };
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
  // (Those that only a worker itself is sent.)
  const ofWorker = targets.every((t) => /Worker(let)?GlobalScope$/.test(t.target));
  eventTypes.get(type).push({ is, targets: targets.map((t) => t.target), ofWorker });
}
function shared(names) {
  const [first, ...rest] = names.map((n) => lineage(n).filter(declared));
  return first.find((n) => rest.every((r) => r.includes(n))) || "Event";
}
const eventOf = (type) => {
  const all = eventTypes.get(type) || [{ is: "Event" }];
  const others = all.filter((e) => !e.ofWorker);
  return shared((others.length ? others : all).map((e) => e.is));
};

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
    const by = PARAMETERS[`${owner}.${name}`]?.[arg.name];
    if (by) for (const name of by.match(/\w+/g)) if (dictionaries.has(name)) typed({ idlType: name }, "in");
    const type = by ? { ds: by } : typed(arg.idlType, "in");
    if (type.why) {
      // (Of any number of them, all it's for: `console.log()` says nothing.)
      if (!arg.optional && !(arg.variadic && out.length)) return { why: type.why };
      // It, and what's after it, can be left out.
      less.push(type.why);
      break;
    }
    if (type.less) less.push(type.less);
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
  const fills = FILLS[`${owner}.${js}`];
  const filled = fills && m.arguments.find((a) => fills.includes(a.name));
  const known = filled ? `Filled<${snake(filled.name)}>` : TYPES[`${owner}.${js}`];
  let ret = "";
  if (known) ret = known === "nothing" ? "" : `: ${known}`;
  else if (m.type === "constructor") ret = `: ${dsName(owner)}`;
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
    const own = m.special === "static" || kind === "namespace";
    const set = !m.readonly && !own;
    const known = TYPES[`${owner}.${js}`];
    let type = known ? { ds: known } : null;
    if (!type && m.idlType.idlType === "EventHandler") {
      type = { ds: `f(${eventOn(js.slice(2), owner)})`, none: true };
    }
    type ??= typed(m.idlType, set ? "both" : "out");
    if (type.why) return type;
    return { line: `${own ? "let ::" : set ? "" : "let "}${name}: ${whole(type)}${by}`, less: type.less ? [type.less] : [] };
  }
  const self = m.special !== "static" && kind !== "namespace" && m.type !== "constructor";
  const each = all.map(({ idl }) => method(owner, name, idl, self));
  const can = each.filter((one) => one.line);
  if (!can.length) return each[0];
  // One that takes one thing more than another is the same, with that left out.
  const kept = [];
  for (const more of can) {
    const [last] = more.params.slice(-1);
    const less = kept.find(
      (one) =>
        !more.less.length &&
        !one.less.length &&
        more.params.length === one.params.length + 1 &&
        more.ret === one.ret &&
        one.params.every((p, i) => p === more.params[i]) &&
        /^\w+: (?!\.\.\.)/.test(last),
    );
    if (!less) {
      if (!kept.some((one) => one.line === more.line)) kept.push(more);
      continue;
    }
    less.params.push(last.replace(":", "?:"));
    less.all.push(last.replace(":", "?:"));
    less.line = less.write(less.all);
  }
  const without = each.filter((one) => !one.line).map((one) => one.why);
  return { line: kept.map((one) => one.line).join("\n"), less: [...kept.flatMap((one) => one.less), ...without] };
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

// What a type like a map or a set has, which the definitions say in one word. What a loop goes over
// isn't counted: JavaScript has it under names like `entries` and `forEach`.
const as = ({ idlType, generic, union, nullable }, but) => ({ idlType, generic, union, nullable, ...but });
const operation = (name, ret, args = {}) => ({
  type: "operation",
  name,
  idlType: typeof ret === "string" ? { idlType: ret } : ret,
  arguments: Object.entries(args).map(([name, idlType]) => ({ name, idlType, optional: false, variadic: false })),
  extAttrs: [],
});
for (const type of types.values()) {
  const [list] = type.members.filter((m) => /^(maplike|setlike)$/.test(m.idl.type));
  if (!list) continue;
  const [key, value] = list.idl.idlType;
  const has = [
    { type: "attribute", name: "size", idlType: { idlType: "unsigned long" }, readonly: true, extAttrs: [] },
    operation("has", "boolean", { key }),
  ];
  if (value) has.push(operation("get", as(value, { nullable: true }), { key }));
  if (!list.idl.readonly) {
    has.push(value ? operation("set", "undefined", { key, value }) : operation("add", "undefined", { key }));
    has.push(operation("delete", "boolean", { key }), operation("clear", "undefined"));
  }
  const own = new Set(type.members.map((m) => m.idl.name));
  type.members.push(...has.filter((m) => !own.has(m.name)).map((idl) => ({ ...list, idl })));
}
// What a loop over one of these goes over.
function loop(type) {
  const list = type.members.find((m) => m.page && /^(iterable|maplike|setlike)$/.test(m.idl.type) && !m.idl.async);
  if (list) {
    const each = list.idl.idlType.map((t) => typed(t, "out"));
    if (each.some((t) => t.why)) return [];
    const of = each.map(whole);
    return [`f for(self): [${of.length > 1 ? `(${of.join(", ")})` : of[0]}]`];
  }
  const at = type.members.find((m) => m.idl.special === "getter" && /^unsigned long/.test(m.idl.arguments[0].idlType.idlType));
  if (!at || !type.members.some((m) => m.idl.name === "length")) return [];
  // (There's one at each place.)
  const of = typed(as(at.idl.idlType, { nullable: false }), "out");
  return of.why ? [] : [`f for(self): [${of.ds}]`];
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
// What each file declares, by its name: a specification's, or `browser`.
const files = new Map([["browser", []]]);
function write(name, lines) {
  const file = definedIn.get(name) || "browser";
  if (!files.has(file)) files.set(file, []);
  files.get(file).push(...lines);
}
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
    if (!type.page || !onPage.length) got = { why: "worklet" };
    else got = member(typeName, js, onPage, type.kind);
    const lines = LINES[`${typeName}.${js}`];
    if (lines) got = { line: lines.join("\n") };
    // What's the type's own has names of its own.
    const isOwn = key !== js || js === "new";
    const name = got.line && `${isOwn ? "::" : ""}${all[0].idl.type === "const" ? js : snake(js)}`;
    if (name && seen.has(name)) {
      // One the page has twice, as a value on the type and as a method of its objects.
      clashes.push(`${typeName}.${js} and ${seen.get(name)}`);
      got = { why: "type" };
    }
    if (got.line) {
      seen.set(name, js);
      out.push(...got.line.split("\n"));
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
      types: [jsName(typeName)],
      css: first.css,
      idl: first.idl,
      declares: got.line ? name.replace("::", "") : "",
    };
    // A mixin's is one member, however many types have it: as it is in the one it's best in.
    const before = rows.get(id);
    if (!before) rows.set(id, row);
    else {
      const rank = ["left out", "partly", "declared"];
      const best = rank.indexOf(row.status) > rank.indexOf(before.status) ? row : before;
      rows.set(id, { ...best, types: [...before.types, jsName(typeName)] });
    }
  }
  // How it's written as a string, which the definitions have without a name.
  if (type.members.some((m) => m.page && m.idl.special === "stringifier") && !seen.has("to_string")) {
    out.push('f to_string(self): string = "toString"');
  }
  // What it's gone through with `for await`: a list of all of it, once it's all there.
  const later = type.members.find((m) => m.page && m.idl.type === "async_iterable");
  if (later) {
    const each = later.idl.idlType.map((t) => whole(typed(t, "out")));
    const [name, of] = each.length > 1 ? ["entries", `(${each.join(", ")})`] : ["values", each[0]];
    out.push(`f ${name}(self): Task<Result<[${of}], BrowserError>> = "for await ${name}"`);
  }
  // What it has by whatever name, or in each place, as `it[name]` reads and sets it, where no member
  // with a name does.
  const at = (kind) => type.members.find((m) => m.page && m.idl.special === kind && !m.idl.name);
  const [getter, setter, deleter] = ["getter", "setter", "deleter"].map(at);
  const inPlace = (getter || setter)?.idl.arguments[0].idlType.idlType !== "DOMString";
  if (setter || (getter && inPlace && !seen.has("item"))) {
    const by = inPlace ? "index: u32" : "name: string";
    const of = (idlType, way) => whole(typed(as(idlType, { nullable: false }), way));
    if (getter && !seen.has("item")) out.push(`f get(self, ${by}): Option<${of(getter.idl.idlType, "out")}> = "[]"`);
    if (setter) {
      const value = setter.idl.arguments[1].idlType;
      const none = value.nullable ? `Option<${of(value, "in")}>` : of(value, "in");
      out.push(`f set(self, ${by}, value: ${none}) = "[]="`);
    }
    if (deleter) out.push(`f delete(self, ${by}) = "delete []"`);
  }
  out.push(...loop(type));
  const has = type.kind === "interface" ? declared(typeName) : out.length > 0;
  if (!has) continue;
  named.set(typeName, seen);
  const parent = type.parent && declared(type.parent) ? `: ${dsName(type.parent)}` : "";
  const by = type.within ? ` = ${string(jsName(typeName))}` : "";
  const head = `  type ${dsName(typeName)}${parent}${by} {`;
  write(typeName, out.length ? [head, ...out.map((l) => `    ${l}`), "  }"] : [`${head}}`]);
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

// (What CLASSES names.)
for (const name of ["AudioParamDescriptor", "AudioWorkletNodeOptions", "Float32Array"]) typed({ idlType: name }, "out");
const taken = [...others.keys()].filter((name) => named.has(name));
if (taken.length) throw new Error(`both a type and options: ${taken}`);
for (const name of [...others.keys()].sort()) write(name, others.get(name));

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
// (Whose types aren't anywhere on a page, so nothing else can say what one is.)
const extensions = [...named.keys()]
  .filter((name) => /^(ANGLE|EXT|KHR|OES|OVR|WEBGL)_/.test(name))
  .map((name) => [name, name])
  .sort(byName);
const eventCases = (of) =>
  [...eventTypes.keys()]
    .map((type) => [type, of(type)])
    .filter(([, is]) => is !== "Event")
    .sort(byName);

files.get("browser").unshift(
  "  let document: Document",
  "  let window: Window",
  '  let worker: DedicatedWorkerGlobalScope = "globalThis"',
  '  let shared_worker: SharedWorkerGlobalScope = "globalThis"',
  '  let service_worker: ServiceWorkerGlobalScope = "globalThis"',
  '  let audio_worklet: AudioWorkletGlobalScope = "globalThis"',
  '  f beside(file: string): string = "!beside"',
  '  f attempt(work: f(): _): Result<_, BrowserError> = "!attempt"',
  ...table("ElementOf", elementOf, "HTMLElement"),
  ...Object.entries(CONTEXTS).flatMap(([name, of]) => table(name, Object.entries(of), "JsValue")),
  ...table("ExtensionOf", extensions, "JsValue"),
  ...table("EventOf", eventCases(eventOf), "Event"),
  ...table("PageEventOf", eventCases(eventInPage), "Event"),
  ...table("ServiceWorkerEventOf", eventCases((type) => eventOn(type, "ServiceWorkerGlobalScope")), "Event"),
  CLASSES,
);

const ABOUT = {
  browser: `// What a page has, by the names JavaScript has for it in snake_case. What may be \`null\` is an
// \`Option\`, and what can't be set is a \`let\`. After a name is the browser's own for it, where
// that isn't the same. Each member is on a line of its own, which the compiler counts on: it
// reads those a program names (crates/std/src/browser.rs).
//
// The types are in the files beside this one, each named after the specification that defines
// them. Here is what none of those does.`,
};
for (const file of fs.readdirSync(OUT)) if (file.endsWith(".ds")) fs.unlinkSync(path.join(OUT, file));
const inOrder = [...files.keys()].sort((a, b) => (b === "browser") - (a === "browser") || (a < b ? -1 : 1));
for (const file of inOrder) {
  const about = ABOUT[file] || `// ${specs[file].title}: ${specs[file].url}`;
  fs.writeFileSync(
    path.join(OUT, `${file}.ds`),
    `// Written by tools/browser/generate.mjs. Don't edit it: see docs/design/browser.md.
//
${about}

pub extern "js" {
${files.get(file).join("\n")}
}
`,
  );
}
fs.writeFileSync(
  path.join(OUT, "files.rs"),
  `// Written by tools/browser/generate.mjs: all of \`browser\`, in one text.
concat!(
${inOrder.map((file) => `  include_str!("${file}.ds"),`).join("\n")}
)
`,
);

// What MDN has of each member in Chrome, Firefox and Safari: `yes`, `no`, or `?` where it
// doesn't have the member. And its page there, for each of its types.
const mdn = JSON.parse(fs.readFileSync(require.resolve("@mdn/browser-compat-data"), "utf8"));
function inAll({ support }) {
  const has = (browser) => {
    const s = support[browser];
    const [now] = Array.isArray(s) ? s : [s];
    return !!now && !!now.version_added && now.version_added !== "preview" && !now.version_removed && !now.flags;
  };
  return ["chrome", "firefox", "safari"].every(has) ? "yes" : "no";
}
const MDN = "https://developer.mozilla.org/docs/";
const known = (entry) => [inAll(entry), (entry.mdn_url || "").replace(MDN, "")];
const UNKNOWN = ["?", ""];
function supported(row) {
  const property = row.css && mdn.css.properties[row.css]?.__compat;
  if (row.css) return property ? known(property) : UNKNOWN;
  const js = row.id.slice(row.id.indexOf(".") + 1).replace(/^static /, "");
  // (An event that any element has is listed as an `Element`'s, or an `HTMLElement`'s.)
  const types = js.startsWith("on") ? ["Element", "HTMLElement"] : [];
  const each = row.types.map((type) => listed(row, js, [type]));
  const [has] = each.find((e) => e !== UNKNOWN) || listed(row, js, types);
  const pages = each.map((e) => (e === UNKNOWN ? listed(row, js, types) : e)[1] || "-");
  return [has, pages.every((p) => p === "-") ? "" : pages.join(" ")];
}
function listed(row, js, types) {
  for (const type of types) {
    const api =
      mdn.api[type] || mdn.webassembly.api[type.split(".").pop()] || (type === "Window" && mdn.api);
    if (!api) continue;
    const key = row.kind === "constructor" ? type.split(".").pop() : js;
    const event = js.startsWith("on") && api[`${js.slice(2)}_event`];
    const own = api[`${key}_static`];
    const entry = (row.id.includes(".static ") && own) || api[key] || own || event || (type === "Window" && mdn.api[key]);
    if (entry?.__compat) return known(entry.__compat);
  }
  return UNKNOWN;
}

const tsv = [...rows.values()].sort((a, b) => (a.spec === b.spec ? (a.id < b.id ? -1 : 1) : a.spec < b.spec ? -1 : 1));
fs.mkdirSync(MEMBERS, { recursive: true });
for (const file of fs.readdirSync(MEMBERS)) if (file.endsWith(".tsv")) fs.unlinkSync(path.join(MEMBERS, file));
const used = new Set(tsv.map((r) => r.spec));
for (const spec of used) {
  const all = tsv.filter((r) => r.spec === spec);
  // (With nothing before the columns' names, GitHub shows it as a table.)
  const lines = [
    "member\tkind\tstatus\twaits for\tname\ttypes\tmdn\tpage",
    ...all.map((r) => [r.id, r.kind, r.status, r.why, r.declares, r.types.join(" "), ...supported(r)].join("\t")),
  ];
  fs.writeFileSync(path.join(MEMBERS, `${spec}.tsv`), `${lines.join("\n")}\n`);
}
fs.writeFileSync(
  path.join(here, "specs.json"),
  JSON.stringify(Object.fromEntries(Object.entries(specs).filter(([s]) => used.has(s))), null, 1) + "\n",
);

const shapes = ["SVG11", "SVG2", "css-masking-1", "filter-effects-1"].flatMap((spec) => elements[spec].elements);
writePrograms(tsv, elements.html.elements, shapes.filter((e) => e.interface));

const count = (status) => tsv.filter((r) => r.status === status).length;
console.log(`${tsv.length} members: ${count("declared")} declared, ${count("partly")} partly, ${count("left out")} left out`);
const reasons = {};
for (const r of tsv.filter((r) => r.status === "left out")) reasons[r.why] = (reasons[r.why] || 0) + 1;
for (const [why, n] of Object.entries(reasons).sort((a, b) => b[1] - a[1])) console.log(`  ${n}  ${WHY[why] || why}`);
if (clashes.length) console.log(`two with one name:\n  ${clashes.join("\n  ")}`);
