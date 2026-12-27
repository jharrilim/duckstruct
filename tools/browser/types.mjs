// Checks what `browser` declares of each type against what a browser gives, and prints what's wrong:
//
//   node types.mjs chromium=/path/to/chromium firefox=... webkit=...
//
// A page makes as many kinds of thing as it can (`make`, below), and reads every property of each, and
// of what those give. Each method is watched while that goes on: what it gives has to be what it's
// declared to. So a type that's wrong in the definitions, or that generate.mjs gets wrong, is found
// without a program that uses it.
//
// `--types` lists the types that nothing was made of, too.

import { ask, given, version } from "./in-browser.mjs";
import { declared } from "./declared.mjs";
import { make } from "./make.mjs";

// What's reported, and isn't the declarations' fault: by how it starts, and why.
const KNOWN = [
  // An older kind of error has a string there.
  ["DOMException.code: is a i32, and gave the string"],
  // `make` can't give what these are for.
  ["GamepadEvent.gamepad: is a Gamepad, and gave object null"],
  ["DeviceMotionEvent.interval: is a f64, and gave object null", "firefox"],
  ["BufferedChangeEvent.", "webkit"],
  ["ViewTimeline.subject: is a Element, and gave object null", "webkit"],
  // A browser behind the definitions, or ahead of them.
  ["Request.targetAddressSpace: gave", "chromium"],
  ["TimelineTriggerRange.", "chromium"],
  ["CSSFontFeatureValuesRule.fontFamily: can't be set", "webkit"],
  ["Document.readyState: gave \"uninitialized\"", "firefox"],
  ["RTCConfiguration.peerIdentity: is a string, and gave object null", "firefox"],
  // One browser's mistake.
  ["a loop over CSSStyleDeclaration: is a [string], and gave [undefined undefined]", "chromium"],
  ["DOMQuad.getBounds(): is a DOMRect, and gave DOMRectReadOnly", "firefox"],
  ["SVGFEImageElement.crossOrigin: is a SVGAnimatedString, and gave object null", "firefox"],
];

async function check({ types, make }) {
  const at = (js) => js.split(".").reduce((at, part) => at?.[part], globalThis);
  const byClass = new Map();
  for (const type of Object.values(types)) {
    if (type.words || type.any || type.crosses || type.options || type.cases) continue;
    const it = at(type.js);
    if (typeof it === "function") byClass.set(it, type);
  }
  const wrong = new Map();
  const seenOf = new Map();
  const reads = new Set();
  const calls = new Set();
  const report = (where, text) => {
    const key = `${where}: ${text}`;
    wrong.set(key, (wrong.get(key) || 0) + 1);
  };
  const show = (type) =>
    type.is === "list" ? `[${show(type.of)}]`
    : type.is === "pair" ? `(${type.of.map(show).join(", ")})`
    : type.is === "one of" ? type.of.map(show).join(" | ")
    : type.is === "function" ? "f()"
    : type.name + (type.of.length ? `<${type.of.map(show).join(", ")}>` : "");
  const what = (v) => {
    if (v === null || typeof v !== "object") return typeof v === "string" ? `the string "${v.slice(0, 30)}"` : `${typeof v} ${String(v).slice(0, 40)}`;
    return Array.isArray(v) ? `[${v.length ? what(v[0]) : ""}]` : Object.prototype.toString.call(v).slice(8, -1);
  };
  // What some browsers still call these, where SVG has one.
  const OLDER = { DOMPoint: "SVGPoint", DOMRect: "SVGRect", DOMMatrix: "SVGMatrix" };
  const WHOLE = { i8: 127, u8: 255, i16: 32767, u16: 65535, i32: 2147483647, u32: 4294967295 };
  // Whether `v` can be what's declared as `type`.
  function fits(v, type) {
    if (type.is === "one of") return type.of.some((one) => fits(v, one));
    if (type.is === "function") return typeof v === "function";
    if (type.is === "list") {
      if (v === null || typeof v !== "object" || typeof v[Symbol.iterator] !== "function") return false;
      return Array.from(v).slice(0, 20).every((one) => fits(one, type.of));
    }
    if (type.is === "pair") return Array.isArray(v) && v.length === type.of.length && type.of.every((of, i) => fits(v[i], of));
    const { name, of } = type;
    if (name === "Option") return v === null || v === undefined || fits(v, of[0]);
    if (name === "string" || name === "boolean") return typeof v === name;
    if (name === "f64" || name === "f32" || name === "f16") return typeof v === "number";
    if (name === "i64" || name === "u64") return typeof v === "bigint";
    if (WHOLE[name]) return Number.isInteger(v) && v <= WHOLE[name] && v >= (name[0] === "u" ? 0 : -WHOLE[name] - 1);
    if (name === "Task") return typeof v?.then === "function";
    if (name === "Map") return v !== null && typeof v === "object" && Object.values(v).every((one) => fits(one, of[1]));
    if (name === "_" || name === "Filled") return true;
    const known = types[name];
    if (!known) return false;
    if (known.any) return true;
    if (known.words) return typeof v === "string";
    if (known.cases) return Object.values(known.cases).some((name) => fits(v, { is: "name", name, of: [] }));
    if (known.options) {
      if (v === null || typeof v !== "object") return false;
      for (let t = known; t; t = types[t.parent]) {
        for (const m of t.members) {
          if (m.js in v && v[m.js] !== undefined) check(`${t.js}.${m.js}`, v[m.js], m.type);
          else if (!m.optional) report(`${t.js}.${m.js}`, "isn't there, and isn't optional");
        }
      }
      return true;
    }
    if (known.crosses) {
      const it = at(known.js);
      return typeof it === "function" ? v instanceof it : fits(v, known.crosses);
    }
    const it = at(known.js);
    if (typeof it !== "function") return typeof v === "object";
    // (One of a frame's own is of the frame's types.)
    const own = Object.prototype.toString.call(v).slice(8, -1);
    return v instanceof it || own === OLDER[known.js] || (known.js === "Document" && own === "HTMLDocument") || Object.prototype.toString.call(v) === `[object ${known.js.split(".").pop()}]`;
  }
  function check(where, v, type) {
    const words = type.is === "name" && types[type.name]?.words;
    if (words && typeof v === "string") {
      if (!words.includes(v)) report(where, `gave "${v}", which isn't one of ${type.name}'s`);
    } else if (!fits(v, type)) report(where, `is a ${show(type)}, and gave ${what(v)}`);
  }

  // Each method, watched.
  const queue = [];
  const watch = (on, where, method, types_) => {
    const own = Object.getOwnPropertyDescriptor(on, method.js);
    if (!own || !own.writable || typeof own.value !== "function") return;
    const is = own.value;
    const fitsOne = (v) => types_.some((t) => (t === null ? true : fits(v, t)));
    on[method.js] = function (...args) {
      const v = is.apply(this, args);
      calls.add(where);
      const task = types_.find((t) => t?.is === "name" && t.name === "Task");
      if (task && typeof v?.then === "function") {
        v.then(
          (came) => {
            const all = types_.map((t) => (t.of[0].name === "Result" ? t.of[0].of : t.of)[0]);
            if (all.length === 1 && all[0].name !== "_") check(`${where} (once it comes)`, came, all[0]);
            queue.push(came);
          },
          () => {},
        );
      } else if (types_.every((t) => t !== null)) {
        if (types_.length === 1) check(`${where}()`, v, types_[0]);
        else if (!fitsOne(v)) report(`${where}()`, `is ${types_.map(show).join(" or ")}, and gave ${what(v)}`);
      } else if (types_.length === 1 && v !== undefined && v !== this && !task) report(`${where}()`, `gives nothing, and gave ${what(v)}`);
      queue.push(v);
      return v;
    };
  };
  for (const type of Object.values(types)) {
    if (type.options || type.words) continue;
    const it = at(type.js);
    if (!it) continue;
    const all = new Map();
    for (const m of type.members) {
      if (m.kind !== "method" || m.name === "new" || m.js === "for") continue;
      const key = `${m.own}${m.js}`;
      if (!all.has(key)) all.set(key, []);
      all.get(key).push(m);
    }
    for (const same of all.values()) {
      const on = same[0].own ? it : it.prototype;
      // (An event's handler is given to those with a type for each event as well.)
      if (on) watch(on, `${type.js}.${same[0].js}`, same[0], same.map((m) => m.gives));
    }
    // What's declared to be set can be.
    for (const m of type.members) {
      if (m.kind !== "property" || m.own || !it.prototype) continue;
      const own = Object.getOwnPropertyDescriptor(it.prototype, m.js);
      if (own && !own.set && !own.writable && m.set) report(`${type.js}.${m.js}`, "can't be set");
    }
  }

  const visited = new WeakSet();
  const MOST = 25;
  function visit(v) {
    if (v === null || (typeof v !== "object" && typeof v !== "function") || visited.has(v)) return;
    visited.add(v);
    if (Array.isArray(v)) return v.slice(0, 20).forEach((one) => queue.push(one));
    let type;
    for (let of = Object.getPrototypeOf(v); of && !type; of = Object.getPrototypeOf(of)) type = byClass.get(of.constructor);
    if (!type) return;
    const n = seenOf.get(type.name) || 0;
    if (n >= MOST) return;
    seenOf.set(type.name, n + 1);
    // (One that's declared again, for a type that inherits it, is what that says.)
    const told = new Set();
    for (let t = type; t; t = types[t.parent]) {
      if (t !== type) seenOf.set(t.name, (seenOf.get(t.name) || 0) + 0);
      for (const m of t.members) {
        if (m.own || (m.kind === "property" && told.has(m.js))) continue;
        told.add(m.js);
        if (m.js === "for") {
          if (typeof v[Symbol.iterator] !== "function" && typeof v.length !== "number") report(`${t.js}`, "can't be looped over");
          else check(`a loop over ${t.js}`, typeof v[Symbol.iterator] === "function" ? [...v].slice(0, 20) : v, m.gives);
          continue;
        }
        if (m.kind !== "property" || !(m.js in v)) continue;
        let is;
        try {
          is = v[m.js];
        } catch {
          continue;
        }
        reads.add(`${t.js}.${m.js}`);
        check(`${t.js}.${m.js}`, is, m.type);
        if (typeof is?.then === "function") is.then((came) => queue.push(came), () => {});
        else queue.push(is);
      }
    }
  }
  const drain = async () => {
    for (let i = 0; i < 3; i++) {
      while (queue.length) visit(queue.shift());
      await new Promise((r) => setTimeout(r, 30));
    }
  };
  const failed = [];
  const steps = Object.entries(await (0, eval)(`(${make})`)());
  for (const type of byClass.values()) {
    const it = at(type.js);
    const news = type.members.filter((m) => m.name === "new");
    // (What has to be given something else isn't what a program gets: `make` has those.)
    if (!news.length || /Request$|Presentation|GamepadEvent|RTCSessionDescription|^Speech.*Error/.test(type.js)) continue;
    for (const args of [[], ["a"], ["a", {}]]) {
      try {
        queue.push(new it(...args));
      } catch {}
    }
  }
  for (const [name, step] of steps) {
    const late = new Promise((_, no) => setTimeout(() => no(new Error("took too long")), 4000));
    try {
      const got = await Promise.race([step((v) => queue.push(v)), late]);
      queue.push(got);
    } catch (e) {
      failed.push(`${name}: ${e}`);
    }
    await drain();
  }
  for (const [name, type] of Object.entries(types)) {
    if (!type.members.length || type.options || seenOf.has(name) || !at(type.js)) continue;
    seenOf.set(name, -1);
  }
  const none = [...seenOf].filter(([, n]) => n < 0).map(([name]) => name);
  const wrongs = [...wrong].map(([text, n]) => `${text}${n > 1 ? `  (${n} times)` : ""}`).sort();
  return { wrong: wrongs, failed, none, reads: reads.size, calls: calls.size, agent: navigator.userAgent };
}

const types = declared();
const all = process.argv.includes("--types");
let wrong = 0;
for (const argument of process.argv.slice(2).filter((a) => !a.startsWith("--"))) {
  const [browser, command] = given(argument);
  const got = await ask(browser, command, check, { types, make: String(make) });
  if (got.error) throw new Error(got.error);
  const known = (line) => KNOWN.some(([text, only]) => line.startsWith(text) && (!only || only === browser));
  got.wrong = got.wrong.filter((line) => !known(line));
  console.log(`${browser} ${version(browser, got.agent)}: ${got.reads} properties and ${got.calls} methods, ${got.wrong.length} wrong`);
  for (const line of got.wrong) console.log(`  ${line}`);
  for (const line of got.failed) console.log(`  couldn't: ${line}`);
  if (all) console.log(`  nothing of: ${got.none.join(" ")}`);
  wrong += got.wrong.length;
}
process.exit(wrong ? 1 : 0);
