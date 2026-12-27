// Runs JavaScript programs in a headless Chrome or Chromium, each in a page of its own, for
// `mod.rs`. `node run.js <browser> <jobs.json> <results.json>`, where the first file has what to
// run (`{ jobs, programs: [{ js, classic, out, fails }] }`: how many pages at a time, and each
// one's file, and whether its script is one of those from before modules) and the second gets
// what each printed (`[{ stdout, stderr, uncaught }]`): `stderr` is what it gave
// `console.error`, and `uncaught` the message of each error that nothing caught, with those in
// promises.
//
// Nothing says when a page is done. So one is given until it has printed `out` (and had an
// error, if it `fails`), and then a little longer for anything there shouldn't be, or until
// `LIMIT` if it doesn't.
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

const [browser, jobsFile, resultsFile] = process.argv.slice(2);
const { jobs, programs } = JSON.parse(fs.readFileSync(jobsFile, "utf8"));

// The page of the `n`th program is `/n/`: its own origin's, as a site's is, so it can `fetch`.
const PAGE = '<!doctype html><meta charset="utf-8"><title>duckstruct</title>';
const server = http.createServer((req, res) => {
  const [, n, file] = req.url.split("/");
  const program = programs[n];
  if (!program || (file !== "" && file !== "main.js")) {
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
    "--disable-background-networking",
    "--disable-component-update",
    "--disable-sync",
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

async function run(chrome, n, origin) {
  const { targetId } = await chrome.send("Target.createTarget", { url: "about:blank" });
  const { sessionId } = await chrome.send("Target.attachToTarget", { targetId, flatten: true });
  const got = { stdout: "", stderr: "", uncaught: [] };
  let more = () => {};
  chrome.heard.set(sessionId, (method, params) => {
    if (method === "Runtime.consoleAPICalled") {
      const line = params.args.map(written).join(" ") + "\n";
      got[params.type === "error" ? "stderr" : "stdout"] += line;
      more();
    } else if (method === "Runtime.exceptionThrown") {
      got.uncaught.push(message(params.exceptionDetails));
      more();
    }
  });
  await chrome.send("Runtime.enable", {}, sessionId);
  const { out, fails } = programs[n];
  const finished = new Promise((resolve) => {
    let longer = null;
    const limit = setTimeout(resolve, LIMIT);
    more = () => {
      clearTimeout(longer);
      if (got.stdout !== out || (fails && !got.uncaught.length)) return;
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
