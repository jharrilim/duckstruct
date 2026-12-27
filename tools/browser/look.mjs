// Looks for every member in the three browsers, and writes which has it to found.tsv:
//
//   node look.mjs chromium=/path/to/chromium firefox=/path/to/firefox webkit=/path/to/MiniBrowser
//
// Each opens a page, headless, that looks and posts what it found back: nothing has to be
// installed but the browsers. WebKit's is a window of WebKitGTK's own `MiniBrowser` (Safari only
// runs on a Mac), which needs a display: `xvfb-run node look.mjs ...` where there's none. One
// that isn't given keeps what was found in it before.

import fs from "node:fs";
import path from "node:path";
import { ask, BROWSERS, given, version } from "./in-browser.mjs";

const here = import.meta.dirname;
const FOUND = path.join(here, "found.tsv");

const rows = fs
  .readFileSync(path.join(here, "members.tsv"), "utf8")
  .split("\n")
  .filter((line) => line && !line.startsWith("#"))
  .slice(1)
  .map((line) => line.split("\t"));
const members = rows
  .filter(([, , , , why]) => why !== "worklet")
  .map(([, id, kind, , , , types]) => [id, kind, types.split(" ")]);

// The members there are where this is run, by their places in `members`.
function look(members) {
  const own = (object, name) => {
    try {
      return name in object;
    } catch {
      return false;
    }
  };
  const constructs = (type) => {
    try {
      new type();
      return true;
    } catch (e) {
      return !/illegal constructor|not a constructor/i.test(e.message);
    }
  };
  const at = (name) => {
    try {
      return name.split(".").reduce((at, part) => at?.[part], globalThis);
    } catch {
      return undefined;
    }
  };
  const found = [];
  members.forEach(([id, kind, types], i) => {
    const js = id.slice(id.indexOf(".") + 1);
    const name = js.replace(/^static /, "");
    const has = types.some((typeName) => {
      const type = at(typeName) ?? (typeName === "CSSStyleProperties" ? globalThis.CSSStyleDeclaration : undefined);
      if (type === undefined || type === null) return false;
      if (kind === "constructor") return typeof type === "function" && constructs(type);
      if (typeName === "Window") return own(globalThis, name);
      // (What a worker's own scope has is on it, not on its type.)
      if (/GlobalScope$/.test(typeName) && globalThis instanceof type && own(globalThis, name)) return true;
      // (Some browsers have CSS's properties on each style, rather than on their type.)
      if (typeName === "CSSStyleProperties") return own(document.documentElement.style, name);
      if (typeof type !== "function" || name !== js) return own(type, name);
      return own(type.prototype || {}, name) || (kind === "const" && own(type, name));
    });
    if (has) found.push(i);
  });
  return found;
}

// In a page: the members it has, and those that each kind of worker has.
async function everywhere(members) {
  const found = new Set(look(members));
  const answer = (port, start) =>
    Promise.race([
      new Promise((yes) => {
        port.onmessage = (e) => yes(e.data);
        start?.();
      }),
      new Promise((yes) => setTimeout(yes, 8000, [])),
    ]);
  const worker = async () => {
    const one = new Worker("/worker.js");
    return answer(one, () => one.postMessage(members));
  };
  const shared = async () => {
    const { port } = new SharedWorker("/worker.js");
    return answer(port, () => port.postMessage(members));
  };
  const service = async () => {
    const at = await navigator.serviceWorker.register("/worker.js");
    const { port1, port2 } = new MessageChannel();
    const one = at.installing || at.waiting || at.active;
    return answer(port1, () => one.postMessage(members, [port2]));
  };
  const sound = async () => {
    const context = new OfflineAudioContext(1, 128, 44100);
    await context.audioWorklet.addModule("/worklet.js");
    const { port } = new AudioWorkletNode(context, "look");
    return answer(port, () => port.postMessage(members));
  };
  const kinds = Object.entries({ worker, shared, service, sound });
  const more = await Promise.all(kinds.map(([, kind]) => kind().catch(() => [])));
  more.forEach((some) => some.forEach((i) => found.add(i)));
  return { found: [...found], agent: navigator.userAgent, also: kinds.map(([name], i) => `${more[i].length} in ${name}`) };
}
const WORKERS = {
  "/worker.js": `${look}
    onmessage = (e) => (e.ports[0] || globalThis).postMessage(look(e.data));
    onconnect = (e) => { const [port] = e.ports; port.onmessage = (e) => port.postMessage(look(e.data)); };`,
  "/worklet.js": `${look}
    registerProcessor("look", class extends AudioWorkletProcessor {
      constructor() { super(); this.port.onmessage = (e) => this.port.postMessage(look(e.data)); }
      process() { return true; }
    });`,
};

const versions = {};
const has = new Map(rows.map(([, id]) => [id, new Set()]));
if (fs.existsSync(FOUND)) {
  const [first, ...lines] = fs.readFileSync(FOUND, "utf8").trimEnd().split("\n").filter((l) => !l.startsWith("#"));
  first.split("\t").slice(1).forEach((v) => (versions[v.split(" ")[0]] = v.split(" ")[1]));
  for (const line of lines) {
    const [id, ...in_] = line.split("\t");
    in_.join("\t").split(" ").forEach((b) => b && has.get(id)?.add(b));
  }
}
for (const argument of process.argv.slice(2)) {
  const [browser, command] = given(argument);
  const { found, agent, also } = await ask(browser, command, `((members) => { ${look}\n${everywhere}\nreturn everywhere(members); })`, members, WORKERS);
  versions[browser] = version(browser, agent);
  for (const set of has.values()) set.delete(browser);
  for (const i of found) has.get(members[i][0]).add(browser);
  console.log(`${browser} ${versions[browser]}: ${found.length} of ${members.length} (${also.join(", ")})`);
}
fs.writeFileSync(
  FOUND,
  [
    "# Written by look.mjs: the browsers looked in, and those that each member was found in.",
    ["member", ...BROWSERS.filter((b) => versions[b]).map((b) => `${b} ${versions[b]}`)].join("\t"),
    ...[...has].filter(([, s]) => s.size).map(([id, s]) => `${id}\t${BROWSERS.filter((b) => s.has(b)).join(" ")}`),
    "",
  ].join("\n"),
);
