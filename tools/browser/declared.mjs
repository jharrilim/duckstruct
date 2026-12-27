// Reads what `browser` declares, as plain data. It takes no more of the syntax than the files have.

import fs from "node:fs";
import path from "node:path";

const DIR = path.join(import.meta.dirname, "../../crates/std/browser");

// `string | [Node]`, and what else a type may be:
//
//   { is: "name", name, of: [type] }   { is: "list", of }   { is: "pair", of: [type] }
//   { is: "function" }                 { is: "one of", of: [type] }
function typeAt(text) {
  let at = 0;
  const skip = () => {
    while (text[at] === " ") at += 1;
  };
  const eat = (c) => {
    skip();
    if (!text.startsWith(c, at)) return false;
    at += c.length;
    return true;
  };
  const until = (close) => {
    const of = [];
    while (!eat(close)) {
      of.push(any());
      eat(",");
    }
    return of;
  };
  function one() {
    skip();
    if (eat("f(")) {
      const takes = until(")");
      return { is: "function", takes, gives: eat(":") ? one() : null };
    }
    if (eat("[")) return { is: "list", of: until("]")[0] };
    if (eat("(")) {
      const of = until(")");
      return of.length === 1 ? of[0] : { is: "pair", of };
    }
    const [name] = text.slice(at).match(/^\w+/) || [""];
    if (!name) throw new Error(`no type at ${at} of ${text}`);
    at += name.length;
    return { is: "name", name, of: eat("<") ? until(">") : [] };
  }
  function any() {
    const of = [one()];
    while (eat("|")) of.push(one());
    return of.length === 1 ? of[0] : { is: "one of", of };
  }
  const type = any();
  return { type, rest: text.slice(at) };
}

// A member's line, with a type's name before the ones that are its own.
function member(line) {
  const [, , js] = line.match(/^(.*) = "([^"]*)"$/) || [];
  const text = js === undefined ? line : line.slice(0, line.lastIndexOf(' = "'));
  if (text.startsWith("f ")) {
    const name = text.match(/^f (\w+)/)[1];
    const self = text.startsWith(`f ${name}(self`);
    // (What it takes may have brackets of its own.)
    let depth = 0;
    let at = text.indexOf("(");
    const open = at;
    for (; at < text.length; at++) {
      if (text[at] === "(") depth += 1;
      if (text[at] === ")" && --depth === 0) break;
    }
    const after = text.slice(at + 1).replace(/^: /, "");
    return {
      kind: "method",
      name,
      js: js ?? name,
      own: !self,
      takes: text.slice(open + 1, at),
      gives: after ? typeAt(after).type : null,
    };
  }
  const [, set, own, name, optional, type] = text.match(/^(let )?(::)?(\w+)(\?)?: (.*)$/);
  return { kind: "property", name, js: js ?? name, set: !set, own: !!own, optional: !!optional, type: typeAt(type).type };
}

export function declared() {
  const types = {};
  const files = fs.readdirSync(DIR).filter((file) => file.endsWith(".ds"));
  const lines = files.flatMap((file) => fs.readFileSync(path.join(DIR, file), "utf8").split("\n"));
  for (let i = 0; i < lines.length; i++) {
    const head = lines[i].match(/^  type (\w+)(?:: (\w+))?(.*)$/);
    if (!head) continue;
    const [, name, parent, rest] = head;
    const type = { name, js: name, parent, members: [] };
    types[name] = type;
    const js = rest.match(/^ = "([^"]*)" \{/);
    if (js) type.js = js[1];
    if (js) type.parent = parent;
    else if (rest.startsWith(" = match")) type.cases = {};
    else if (rest.startsWith(" = {")) type.options = true;
    else if (rest.startsWith(' = "')) type.words = [...rest.matchAll(/"([^"]*)"/g)].map((m) => m[1]);
    else if (rest === " = _") type.any = true;
    else if (rest.startsWith(" = ")) type.crosses = typeAt(rest.slice(3)).type;
    if (!rest.endsWith("{")) continue;
    for (i += 1; lines[i] !== "  }"; i++) {
      const line = lines[i].trim();
      if (type.cases) {
        const [, word, of] = line.match(/^(?:"([^"]*)"|_) => (\w+),?$/);
        type.cases[word ?? "_"] = of;
      } else type.members.push(member(line));
    }
  }
  return types;
}
