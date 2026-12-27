// Looks for every member in the three browsers, and writes which has it to found.tsv:
//
//   node look.mjs chromium=/path/to/chromium firefox=/path/to/firefox webkit=/path/to/MiniBrowser
//
// Each opens a page, headless, that looks and posts what it found back: nothing has to be
// installed but the browsers. WebKit's is a window of WebKitGTK's own `MiniBrowser` (Safari only
// runs on a Mac), which needs a display: `xvfb-run node look.mjs ...` where there's none. One
// that isn't given keeps what was found in it before.

import fs from "node:fs";
import http from "node:http";
import os from "node:os";
import path from "node:path";
import { spawn } from "node:child_process";

const here = import.meta.dirname;
const FOUND = path.join(here, "found.tsv");
const BROWSERS = ["chromium", "firefox", "webkit"];
const LIMIT = 60000;

const rows = fs
  .readFileSync(path.join(here, "members.tsv"), "utf8")
  .split("\n")
  .filter((line) => line && !line.startsWith("#"))
  .slice(1)
  .map((line) => line.split("\t"));
const members = rows
  .filter(([, , , , why]) => why !== "worker")
  .map(([, id, kind, , , , types]) => [id, kind, types.split(" ")]);

// In the page: the members it has, by their places in `members`.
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
      // (One in another name, `WebAssembly.Module`, is looked for there.)
      return globalThis[name] ?? globalThis.WebAssembly?.[name];
    } catch {
      return undefined;
    }
  };
  const found = [];
  members.forEach(([id, kind, types], i) => {
    const js = id.slice(id.indexOf(".") + 1);
    const name = js.replace(/^static /, "");
    const has = types.some((typeName) => {
      const type = at(typeName) ?? (typeName === "CSSStyleProperties" ? CSSStyleDeclaration : undefined);
      if (type === undefined || type === null) return false;
      if (kind === "constructor") return typeof type === "function" && constructs(type);
      if (typeName === "Window") return own(globalThis, name);
      // (Some browsers have CSS's properties on each style, rather than on their type.)
      if (typeName === "CSSStyleProperties") return own(document.documentElement.style, name);
      if (typeof type !== "function" || name !== js) return own(type, name);
      return own(type.prototype || {}, name) || (kind === "const" && own(type, name));
    });
    if (has) found.push(i);
  });
  return { found, agent: navigator.userAgent };
}

const page = `<!doctype html><meta charset="utf-8"><title>looking</title><script type="module">
const members = await (await fetch("/members")).json();
const got = (${look})(members);
await fetch("/found", { method: "POST", body: JSON.stringify(got) });
</script>`;

function within(ms, promise, what) {
  let timer;
  const late = new Promise((_, no) => (timer = setTimeout(() => no(new Error(what)), ms)));
  return Promise.race([promise, late]).finally(() => clearTimeout(timer));
}

async function ask(browser, command) {
  let answer;
  const answered = new Promise((yes) => (answer = yes));
  const server = http.createServer((req, res) => {
    if (req.url === "/members") return res.end(JSON.stringify(members));
    if (req.url === "/found") {
      let body = "";
      req.on("data", (d) => (body += d));
      return req.on("end", () => (res.end(), answer(JSON.parse(body))));
    }
    res.writeHead(200, { "content-type": "text/html" }).end(req.url === "/" ? page : "");
  });
  await new Promise((yes) => server.listen(0, "127.0.0.1", yes));
  const url = `http://127.0.0.1:${server.address().port}/`;
  const home = fs.mkdtempSync(path.join(os.tmpdir(), "ds-look-"));
  const args = {
    chromium: ["--headless", "--no-sandbox", "--disable-gpu", "--no-first-run", `--user-data-dir=${home}`, url],
    firefox: ["--headless", "--no-remote", "--profile", home, url],
    webkit: [url],
  }[browser];
  const env = { ...process.env, HOME: home, no_proxy: "127.0.0.1", NO_PROXY: "127.0.0.1" };
  // (It has processes of its own, which end with it as a group.)
  const child = spawn(command, args, { env, stdio: "ignore", detached: true });
  const failed = new Promise((_, no) => child.on("error", no));
  try {
    return await within(LIMIT, Promise.race([answered, failed]), `${browser} didn't answer`);
  } finally {
    try {
      process.kill(-child.pid, "SIGKILL");
    } catch {}
    server.close();
    server.closeAllConnections();
    fs.rmSync(home, { recursive: true, force: true, maxRetries: 10, retryDelay: 100 });
  }
}

// What the agent says it is: its name and version.
function version(browser, agent) {
  const [, v] =
    agent.match({ chromium: /Chrome\/(\d+)/, firefox: /Firefox\/(\d+)/, webkit: /Version\/([\d.]+)/ }[browser]) || [];
  return v || "?";
}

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
for (const given of process.argv.slice(2)) {
  const [browser, command] = [given.slice(0, given.indexOf("=")), given.slice(given.indexOf("=") + 1)];
  if (!BROWSERS.includes(browser)) throw new Error(`${browser} isn't one of ${BROWSERS.join(", ")}`);
  const { found, agent } = await ask(browser, command);
  versions[browser] = version(browser, agent);
  for (const set of has.values()) set.delete(browser);
  for (const i of found) has.get(members[i][0]).add(browser);
  console.log(`${browser} ${versions[browser]}: ${found.length} of ${members.length}`);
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
