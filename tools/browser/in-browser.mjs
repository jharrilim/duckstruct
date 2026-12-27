// Opens a page in a browser that's here, headless, and gives what a script in it posts back: nothing has
// to be installed but the browsers. WebKit's is a window of WebKitGTK's own `MiniBrowser` (Safari only
// runs on a Mac), which needs a display: `xvfb-run` gives one where there's none.

import fs from "node:fs";
import http from "node:http";
import os from "node:os";
import path from "node:path";
import { spawn } from "node:child_process";

export const BROWSERS = ["chromium", "firefox", "webkit"];
const LIMIT = 60000;

// `browser=/path/to/it`, as they're given to the scripts here.
export function given(argument) {
  const [browser, command] = [argument.slice(0, argument.indexOf("=")), argument.slice(argument.indexOf("=") + 1)];
  if (!BROWSERS.includes(browser)) throw new Error(`${browser} isn't one of ${BROWSERS.join(", ")}`);
  return [browser, command];
}

function within(ms, promise, what) {
  let timer;
  const late = new Promise((_, no) => (timer = setTimeout(() => no(new Error(what)), ms)));
  return Promise.race([promise, late]).finally(() => clearTimeout(timer));
}

// What `script`, a function, gives in a page of `browser`'s when it's given `data`. `files` are what else
// there is to load, JavaScript, by address.
export async function ask(browser, command, script, data, files = {}) {
  const page = `<!doctype html><meta charset="utf-8"><title>looking</title><body><script type="module">
const data = await (await fetch("/data")).json();
let got;
try { got = await (${script})(data); } catch (e) { got = { error: String(e && e.stack || e) }; }
await fetch("/got", { method: "POST", body: JSON.stringify(got) });
</script>`;
  let answer;
  const answered = new Promise((yes) => (answer = yes));
  const server = http.createServer((req, res) => {
    if (req.url === "/data") return res.end(JSON.stringify(data));
    if (req.url === "/got") {
      let body = "";
      req.on("data", (d) => (body += d));
      return req.on("end", () => (res.end(), answer(JSON.parse(body))));
    }
    if (Object.hasOwn(files, req.url)) return res.writeHead(200, { "content-type": "text/javascript" }).end(files[req.url]);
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
export function version(browser, agent) {
  const [, v] =
    agent.match({ chromium: /Chrome\/(\d+)/, firefox: /Firefox\/(\d+)/, webkit: /Version\/([\d.]+)/ }[browser]) || [];
  return v || "?";
}

