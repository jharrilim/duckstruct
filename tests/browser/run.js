// Runs JavaScript programs in a headless Chrome or Chromium, each in a page of its own, for
// `mod.rs`. `node run.js <browser> <jobs.json> <results.json>`, where the first file has what to
// run (`{ jobs, programs: [{ js, classic, out, errors }] }`: how many pages at a time, and each
// one's file, and whether its script is one of those from before modules) and the second gets
// what each printed (`[{ stdout, stderr, uncaught }]`): `stderr` is what it gave
// `console.error`, and `uncaught` the message of each error that nothing caught, with those in
// promises.
//
// Nothing says when a page is done. So one is given until it has printed `out` (and its
// errors are `errors` lines), and then a little longer for anything there shouldn't be, or until
// `LIMIT` if it doesn't. One that prints `CLICK` is given a click, as a person's: a page may play
// nothing before that. One that prints `TURN` has the system set to a dark look with more contrast,
// and one that prints `(gamepads [...])` has those from then on.
//
// The browser is spoken to over its debugging protocol, through a pipe, so that nothing has to
// be installed but it and Node.

"use strict";
const { spawn } = require("node:child_process");
const fs = require("node:fs");
const http = require("node:http");
const os = require("node:os");
const path = require("node:path");

const LIMIT = 30000;
const LONGER = 50;
const CLICK = "(click here)\n";
const TURN = "(turn dark, with more contrast)\n";
const PADS = /^\(gamepads (.*)\)\n$/;

const [browser, jobsFile, resultsFile] = process.argv.slice(2);
const { jobs, programs } = JSON.parse(fs.readFileSync(jobsFile, "utf8"));

// The page of the `n`th program is `/n/`: its own origin's, as a site's is, so it can `fetch`.
const PAGE = '<!doctype html><meta charset="utf-8"><title>duckstruct</title>';
// A service worker for a program to register: it has the page at once, gives an answer of its own
// for `made`, and says back what it's told.
const WORKER = `
  onactivate = (e) => e.waitUntil(clients.claim());
  onmessage = (e) => e.source.postMessage(["heard", e.data]);
  onfetch = (e) => {
    if (new URL(e.request.url).pathname.endsWith("/made")) e.respondWith(new Response("made by the worker"));
  };
`;

const server = http.createServer((req, res) => {
  const [, n, ...rest] = req.url.split("?")[0].split("/");
  const file = rest.join("/");
  const program = programs[n];
  if (program && file === "worker.js") {
    res.writeHead(200, { "content-type": "text/javascript" }).end(WORKER);
  } else if (program && program.project && file !== "" && file !== "main.js") {
    // Another of the project's: a worker's, or a package.
    const beside = path.join(path.dirname(program.js), path.normalize(`/${file}`));
    if (!fs.existsSync(beside)) return res.writeHead(404).end();
    res.writeHead(200, { "content-type": "text/javascript; charset=utf-8" });
    fs.createReadStream(beside).pipe(res);
  } else if (!program || (file !== "" && file !== "main.js")) {
    res.writeHead(404).end();
  } else if (file === "") {
    res.writeHead(200, { "content-type": "text/html" });
    const type = program.classic ? "" : ' type="module"';
    res.end(`${PAGE}<script${type} src="main.js"></script>`);
  } else {
    res.writeHead(200, { "content-type": "text/javascript; charset=utf-8" });
    fs.createReadStream(program.js).pipe(res);
  }
});

// The browser: `send` a command, to a page's `session` or to it, and `heard[session]` is
// given a page's events.
function open() {
  const profile = fs.mkdtempSync(path.join(os.tmpdir(), "ds-browser-"));
  const args = [
    "--headless",
    "--remote-debugging-pipe",
    `--user-data-dir=${profile}`,
    "--no-first-run",
    "--no-default-browser-check",
    "--disable-gpu",
    "--disable-extensions",
    // Nothing over the network but from here.
    "--no-proxy-server",
    "--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE localhost, EXCLUDE 127.0.0.1",
    // (Two ends of a call find each other by address, as a name for one can't be looked up.)
    "--disable-features=WebRtcHideLocalIpsWithMdns",
    "--disable-background-networking",
    "--disable-component-update",
    "--disable-sync",
    // It has a microphone, which beeps, and nobody is asked for it.
    "--use-fake-device-for-media-stream",
    "--use-fake-ui-for-media-stream",
    // A page's timers go off when they're due, though it isn't the one in front.
    "--disable-background-timer-throttling",
    "--disable-backgrounding-occluded-windows",
    "--disable-renderer-backgrounding",
  ];
  // (Its sandbox can't be had by root, which a container's user is.)
  if (process.getuid && process.getuid() === 0) args.push("--no-sandbox");
  const child = spawn(browser, args, { stdio: ["ignore", "ignore", "pipe", "pipe", "pipe"] });
  const waiting = new Map();
  const heard = new Map();
  let said = "";
  let last = 0;
  let over = null;
  child.stderr.on("data", (data) => (said = (said + data).slice(-4000)));
  const gone = new Promise((resolve) => {
    const end = (why) => {
      over = new Error(`the browser ${why}\n${said}`);
      for (const { reject } of waiting.values()) reject(over);
      waiting.clear();
      resolve();
    };
    child.on("error", (e) => end(`didn't start: ${e.message}`));
    child.on("exit", (code) => end(`ended with ${code}`));
  });
  // Each message is JSON, with a zero byte after it.
  let parts = [];
  child.stdio[4].on("data", (data) => {
    let from = 0;
    for (let at; (at = data.indexOf(0, from)) >= 0; from = at + 1) {
      parts.push(data.subarray(from, at));
      const message = JSON.parse(Buffer.concat(parts).toString("utf8"));
      parts = [];
      const asked = waiting.get(message.id);
      if (asked) {
        waiting.delete(message.id);
        if (message.error) asked.reject(new Error(`${asked.method}: ${message.error.message}`));
        else asked.resolve(message.result);
      } else if (heard.has(message.sessionId)) {
        heard.get(message.sessionId)(message.method, message.params);
      }
    }
    parts.push(data.subarray(from));
  });
  child.stdio[3].on("error", () => {});
  const send = (method, params = {}, sessionId) =>
    new Promise((resolve, reject) => {
      if (over) return reject(over);
      waiting.set(++last, { method, resolve, reject });
      child.stdio[3].write(JSON.stringify({ id: last, method, params, sessionId }) + "\0");
    });
  const close = async () => {
    // (It may end before it answers.)
    await send("Browser.close").catch(() => {});
    await gone;
    // (What it started may still be writing there.)
    fs.rmSync(profile, { recursive: true, force: true, maxRetries: 10, retryDelay: 100 });
  };
  return { heard, send, close };
}

// What `console.log` writes for one of its arguments, which `print` has made a string, a
// number or a boolean.
function written(arg) {
  if ("unserializableValue" in arg) return arg.unserializableValue;
  if ("value" in arg) return String(arg.value);
  return arg.description || arg.type;
}

// An error's message, from what the console says of it: `Error: `, that, and where it's from.
function message(details) {
  const { exception, text } = details;
  if (!exception) return text;
  if (exception.subtype !== "error") return written(exception);
  return exception.description.replace(/\n {4}at [^]*$/, "").replace(/^Error: /, "");
}

// How many lines there are of its errors so far.
function lines({ stderr, uncaught }) {
  return (stderr + uncaught.map((one) => one + "\n").join("")).split("\n").length - 1;
}

async function run(chrome, n, origin) {
  const { targetId } = await chrome.send("Target.createTarget", { url: "about:blank" });
  const { sessionId } = await chrome.send("Target.attachToTarget", { targetId, flatten: true });
  const got = { stdout: "", stderr: "", uncaught: [] };
  let more = () => {};
  chrome.heard.set(sessionId, (method, params) => {
    if (method === "Runtime.consoleAPICalled") {
      const line = params.args.map(written).join(" ") + "\n";
      got[params.type === "error" ? "stderr" : "stdout"] += line;
      if (line === CLICK) {
        for (const type of ["mousePressed", "mouseReleased"]) {
          const mouse = { type, x: 5, y: 5, button: "left", clickCount: 1 };
          chrome.send("Input.dispatchMouseEvent", mouse, sessionId).catch(() => {});
        }
      }
      if (line === TURN) {
        const features = [{ name: "prefers-color-scheme", value: "dark" }, { name: "prefers-contrast", value: "more" }];
        chrome.send("Emulation.setEmulatedMedia", { features }, sessionId).catch(() => {});
      }
      // (Chromium has no gamepad to say what's done with, so the page's list of them is what the program says.)
      const pads = PADS.exec(line);
      if (pads) {
        const expression = `navigator.getGamepads = () => (${pads[1]}).map((p) => p && {
          connected: true, mapping: "standard", ...p, buttons: Array.from({ length: 17 }, (_, n) => ({ value: (p.down || {})[n] || 0, pressed: (p.down || {})[n] > 0 })),
          vibrationActuator: { playEffect: async (kind, how) => console.log(kind, JSON.stringify(how)) } })`;
        chrome.send("Runtime.evaluate", { expression }, sessionId).catch(() => {});
      }
      more();
    } else if (method === "Runtime.exceptionThrown") {
      got.uncaught.push(message(params.exceptionDetails));
      more();
    }
  });
  await chrome.send("Runtime.enable", {}, sessionId);
  // Each page is as the one in front is: seen, with what's typed going to it.
  await chrome.send("Emulation.setFocusEmulationEnabled", { enabled: true }, sessionId);
  const { out, errors } = programs[n];
  const finished = new Promise((resolve) => {
    let longer = null;
    const limit = setTimeout(resolve, LIMIT);
    more = () => {
      clearTimeout(longer);
      if (got.stdout !== out || lines(got) < errors) return;
      longer = setTimeout(() => {
        clearTimeout(limit);
        resolve();
      }, LONGER);
    };
  });
  const { errorText } = await chrome.send("Page.navigate", { url: `${origin}/${n}/` }, sessionId);
  if (errorText) throw new Error(`${origin}/${n}/: ${errorText}`);
  // (One that prints nothing.)
  more();
  await finished;
  chrome.heard.delete(sessionId);
  await chrome.send("Target.closeTarget", { targetId });
  return got;
}

async function main() {
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  const origin = `http://127.0.0.1:${server.address().port}`;
  const chrome = open();
  try {
    const results = [];
    let next = 0;
    const work = async () => {
      while (next < programs.length) {
        const n = next++;
        results[n] = await run(chrome, n, origin);
      }
    };
    await Promise.all(Array.from({ length: Math.min(jobs, programs.length) }, work));
    fs.writeFileSync(resultsFile, JSON.stringify(results));
  } finally {
    await chrome.close();
    server.close();
    server.closeAllConnections();
  }
}

main().catch((e) => {
  console.error(e.message);
  process.exit(1);
});
