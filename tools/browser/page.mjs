// Writes the page that says how much of each browser API works, by counting:
//
//   node page.mjs            (`--check`: only say whether it's up to date)
//
// from members.tsv (generate.mjs), found.tsv (look.mjs) and tested.txt (`cargo test`, which says
// which members the programs in tests/browser use). It needs nothing but Node.

import fs from "node:fs";
import path from "node:path";

const here = import.meta.dirname;
const PAGE = path.join(here, "../../site/src/content/docs/docs/reference/browser-apis.md");
const read = (name) =>
  fs
    .readFileSync(path.join(here, name), "utf8")
    .trimEnd()
    .split("\n")
    .filter((line) => line && !line.startsWith("#"));

const members = read("members.tsv")
  .slice(1)
  .map((line) => {
    const [spec, id, kind, status, waits, , types, mdn] = line.split("\t");
    const js = kind === "constructor" ? "new" : id.slice(id.indexOf(".") + 1).replace(/^static /, "");
    return { spec, id, js, status, waits: waits ? waits.split(", ") : [], types: types.split(" "), mdn };
  });
const [head, ...lines] = read("found.tsv");
const browsers = head.split("\t").slice(1);
const found = new Map(lines.map((line) => line.split("\t")));
const tested = new Set(read("tested.txt"));
const specs = JSON.parse(fs.readFileSync(path.join(here, "specs.json"), "utf8"));

// What a member waits for, as the page says it, and those that wait for nothing: they won't be here.
const WAITS = {
  any: "any value",
  bigint: "64-bit integers",
  buffers: "buffers",
  dictionary: "options",
  function: "callbacks",
  iterable: "lists",
  name: "a name that's no word",
  overloads: "overloads",
  promise: "promises",
  static: "values on types",
  type: "other types",
  within: "types in others",
  worker: "a worker",
};
const FOR_GOOD = new Set(["worker", "name"]);

const rows = new Map();
for (const m of members) {
  if (!rows.has(m.spec)) rows.set(m.spec, []);
  rows.get(m.spec).push(m);
}
const isTested = (m) => m.types.some((t) => tested.has(`${t}.${m.js}`));
const everywhere = (m) => (found.get(m.id) || "").split(" ").length === browsers.length;
const n = (x) => x.toLocaleString("en-US");

function waiting(all) {
  const counts = new Map();
  for (const m of all) for (const why of m.waits) counts.set(why, (counts.get(why) || 0) + 1);
  return [...counts].sort((a, b) => b[1] - a[1] || (a[0] < b[0] ? -1 : 1));
}

function row(spec, all) {
  const declared = all.filter((m) => m.status !== "left out");
  const works = all.filter(isTested);
  const done = all.every(
    (m) =>
      (m.status === "declared" || (m.status === "left out" && m.waits.every((w) => FOR_GOOD.has(w)))) &&
      (m.mdn !== "yes" || everywhere(m)),
  );
  const status = !declared.length ? "Not started" : !works.length ? "Declared" : done ? "Complete" : "Working";
  const { title, url } = specs[spec];
  const waits = waiting(all).map(([why, count]) => `${WAITS[why] || why} (${count})`);
  const counts = [all.length, declared.length, all.filter(everywhere).length, works.length].map(n);
  return { status, line: `| [${title.replaceAll("|", "\\|")}](${url}) | ${counts.join(" | ")} | ${status} | ${waits.join(", ")} |` };
}

const title = ([spec]) => specs[spec].title.toLowerCase();
const all = [...rows].sort((a, b) => (title(a) < title(b) ? -1 : 1));
const anywhere = all.filter(([, all]) => all.some((m) => found.has(m.id)));
const nowhere = all.filter(([, all]) => !all.some((m) => found.has(m.id)));
const made = anywhere.map(([spec, all]) => row(spec, all));
const count = (status) => made.filter((r) => r.status === status).length;
const total = (test) => n(members.filter(test).length);
const names = { chromium: "Chromium", firefox: "Firefox", webkit: "WebKit" };
const looked = browsers.map((b) => b.split(" ")).map(([b, v]) => `${names[b]} ${v}`);

const HEAD = "| API | Members | Declared | In browsers | Tested | | Waits for |\n| --- | --: | --: | --: | --: | --- | --- |";
const page = `---
title: Browser APIs
description: How much of each browser API the browser module has, counted.
---

<!-- Written by tools/browser/page.mjs. Don't edit it: see docs/design/browser.md. -->

How much of each API the [\`browser\`](../browser/) module has. The browsers' own specifications define
${n(members.length)} members: properties, methods, constants and constructors, with each CSS property. Every number here is counted.

| | |
| --- | --: |
| Declared, so a program can use them | ${total((m) => m.status !== "left out")} |
| ... though without some of what they can take | ${total((m) => m.status === "partly")} |
| In ${looked.join(", ").replace(/, ([^,]*)$/, " and $1")} | ${total(everywhere)} |
| ... and declared | ${total((m) => everywhere(m) && m.status !== "left out")} |
| Used by a test, in a page | ${total(isTested)} |

- **Declared**: a program can use it, and what it's given and gives is checked.
- **In browsers**: a script found it in all three.
- **Tested**: a program in the compiler's tests uses it in a page, and does what's expected.

An API is **Working** once a test uses it, and **Complete** once all of it is declared too, apart from what only a
worker has. **Declared** alone means that nobody has shown it to work yet.

What the rest waits for, each to be a type that a declaration can say:

| | Members | In all three browsers |
| --- | --: | --: |
${waiting(members)
  .map(([why, count]) => {
    const in_ = members.filter((m) => m.waits.includes(why) && everywhere(m)).length;
    return `| ${WAITS[why] || why} | ${n(count)} | ${n(in_)} |`;
  })
  .join("\n")}

## In a browser

${n(anywhere.length)} APIs have something in at least one of the three: ${n(count("Complete"))} complete, ${n(count("Working"))} working and ${n(count("Declared"))}
declared. (WebKit here is WebKitGTK's, the nearest to Safari that runs on Linux. It's built without some of what
Safari has.)

${HEAD}
${made.map((r) => r.line).join("\n")}

## In none

These are drafts, or behind a setting, or only for a browser's extensions.

${HEAD}
${nowhere.map(([spec, all]) => row(spec, all).line).join("\n")}

## See also

- [\`browser\`](../browser/): how to use them.
`;

if (process.argv.includes("--check")) {
  if (!fs.existsSync(PAGE) || fs.readFileSync(PAGE, "utf8") !== page) {
    console.error("browser-apis.md isn't what tools/browser/page.mjs writes: run `runt browser-apis`");
    process.exit(1);
  }
} else fs.writeFileSync(PAGE, page);
