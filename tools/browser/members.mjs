// Reads what generate.mjs found: every member there is, from the file of each specification in
// `members`. It needs nothing but Node.

import fs from "node:fs";
import path from "node:path";

export const MEMBERS = path.join(import.meta.dirname, "members");

export function everyMember() {
  const specs = fs.readdirSync(MEMBERS).filter((file) => file.endsWith(".tsv")).map((file) => file.slice(0, -4));
  return specs.sort().flatMap((spec) => {
    const [, ...lines] = fs.readFileSync(path.join(MEMBERS, `${spec}.tsv`), "utf8").split("\n").filter(Boolean);
    return lines.map((line) => {
      const [id, kind, status, waits, name, types, mdn, page] = line.split("\t");
      return { spec, id, kind, status, waits: waits ? waits.split(", ") : [], name, types: types.split(" "), mdn, page };
    });
  });
}
