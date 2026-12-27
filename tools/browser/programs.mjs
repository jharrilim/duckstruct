// Writes the programs of tests/browser that go through what there's too much of to do by hand, with
// what they're to print, which is from the definitions and not from a browser: each constant's value,
// each of CSS's properties set by its name here and read back by CSS's, and each of an element's that
// HTML says is one of its attributes, or hears of an event, and so on. Only what every browser has: which that is comes from found.tsv.

import fs from "node:fs";
import path from "node:path";

const here = import.meta.dirname;
const PROGRAMS = path.join(here, "../../tests/browser/programs");
const write = (name, lines) => fs.writeFileSync(path.join(PROGRAMS, name), lines.join("\n") + "\n");

export function writePrograms(rows, elements, svg) {
  const found = fs.readFileSync(path.join(here, "found.tsv"), "utf8").split("\n").map((l) => l.split("\t"));
  const everywhere = new Set(found.filter(([, has]) => has === "chromium firefox webkit").map(([id]) => id));
  const has = rows.filter((r) => everywhere.has(r.id) && r.declares);

  const types = new Map();
  for (const row of has.filter((r) => r.kind === "const")) {
    const [type] = row.types;
    if (!types.has(type)) types.set(type, []);
    types.get(type).push(row);
  }
  const names = [...types.keys()].sort();
  const constants = [
    "// Each constant there is, and its value. Written by tools/browser/programs.mjs.",
    "use browser::{",
    ...names.map((type) => `  ${type},`),
    "}",
  ];
  const values = [];
  for (const type of names) {
    constants.push("", `print("${type}")`);
    values.push(type);
    for (const { declares, idl: { value } } of types.get(type)) {
      constants.push(`print("  ${declares} \${${type}::${declares}}")`);
      values.push(`  ${declares} ${value.type === "number" ? Number(value.value) : value.value}`);
    }
  }
  write("browser_all_constants.ds", constants);
  write("browser_all_constants.out", values);

  const css = has.filter((r) => r.css);
  write("browser_all_css.ds", [
    "// Each of CSS's properties, set by its name here and read back by CSS's, one at a time. Written by",
    "// tools/browser/programs.mjs.",
    "use browser::{ document }",
    "",
    'let style = document.create_element("p").style',
    "",
    "f check(name: string, got: string) {",
    '  if got != "inherit" || style.get_property_value(name) != "inherit" { print("${name} is ${got}") }',
    '  style.css_text = ""',
    "}",
    "",
    ...css.flatMap(({ css, declares }) => [`style.${declares} = "inherit"`, `check("${css}", style.${declares})`]),
    `print("${css.length} properties")`,
  ]);
  write("browser_all_css.out", [`${css.length} properties`]);

  // [Reflect] in the definitions, with the attribute's name if it isn't the property's.
  const reflects = (row) => (row.idl.extAttrs || []).find((a) => /^Reflect(URL)?$/.test(a.name));
  const same = has.filter((r) => r.kind === "attribute" && reflects(r));
  const lines = [
    "// Each property of an element that is one of its attributes: set, and read back both ways. Written by",
    "// tools/browser/programs.mjs.",
    "use browser::{ document, Element }",
    "",
    "// Whether the attribute is `want`, and so is the property.",
    "f check(name: string, attribute: Option<string>, want: string, right: boolean) {",
    "  if attribute != (Option::Some { value: want }) || !right { print((name, attribute)) }",
    "}",
  ];
  const tags = new Map(elements.map((e) => [e.interface, e.name]).reverse());
  let count = 0;
  const byTag = new Map();
  for (const row of same) {
    const type = row.types.find((t) => tags.has(t) && t !== "HTMLElement");
    const tag = type ? tags.get(type) : row.types.some((t) => ["Element", "HTMLElement"].includes(t)) && "p";
    const attribute = reflects(row);
    const js = row.id.replace(/^.*\./, "");
    const named = attribute.rhs ? JSON.parse(attribute.rhs.value) : js.toLowerCase();
    const got = `it.get_attribute("${named}")`;
    const it = `it.${row.declares}`;
    const { idlType: ty, nullable } = row.idl.idlType;
    const tests = {
      DOMString: nullable
        ? [`${it} = "a"`, "a", `${it} == Option::Some { value: "a" }`]
        : [`${it} = "a"`, "a", `${it} == "a"`],
      boolean: [`${it} = true`, "", it],
      long: [`${it} = 5`, "5", `${it} == 5`],
      DOMTokenList: [`${it}.value = "a b"`, "a b", `${it}.length == 2`],
    };
    tests.USVString = tests.DOMString;
    tests["unsigned long"] = tests.long;
    const test =
      attribute.name === "ReflectURL"
        ? [`${it} = "/a"`, "/a", `${it} == "\${here}/a"`]
        : tests[ty];
    if (!tag || !test) continue;
    if (!byTag.has(tag)) byTag.set(tag, []);
    byTag.get(tag).push(test[0], `check("${type || "Element"}.${row.declares}", ${got}, "${test[1]}", ${test[2]})`);
    count += 1;
  }
  lines.push("let here = document.location.expect(\"it's a page\").origin");
  for (const [tag, tests] of byTag) {
    lines.push("", "{", `  let it = document.create_element("${tag}")`, ...tests.map((t) => "  " + t), "}");
  }
  write("browser_all_attributes.ds", [...lines, "", `print("${count} attributes")`]);
  write("browser_all_attributes.out", [`${count} attributes`]);

  // (Those that aren't of just any event: one that's told of an error is given more than the event,
  // and one before a page is left has a kind of event of its own.)
  const handlers = has.filter(
    (r) =>
      r.idl.idlType?.idlType === "EventHandler" &&
      // (Which a browser may keep from a page.)
      r.declares !== "onunload" && r.types.some((t) => t === "HTMLElement" || t === "Window"),
  );
  const camel = (_, what, when) => `webkit${what[0].toUpperCase()}${what.slice(1)}${when[0].toUpperCase()}${when.slice(1)}`;
  write("browser_all_handlers.ds", [
    "// Each property of an element or the window that hears of an event, told of one. Written by",
    "// tools/browser/programs.mjs.",
    "use browser::{ document, window, Event }",
    "",
    'let element = document.create_element("p")',
    "f check(name: string) {",
    "  if element.title != name { print((name, element.title)) }",
    '  element.title = ""',
    "}",
    "",
    ...handlers.flatMap((r) => {
      const of = r.types.includes("HTMLElement") ? "element" : "window";
      const name = r.id.replace(/^.*\.on/, "").replace(/^webkit(animation|transition)(.*)$/, camel);
      return [
        `${of}.${r.declares} = f(event: Event) { element.title = event.type }`,
        `let _ = ${of}.dispatch_event(Event::new("${name}"))`,
        `${of}.${r.declares} = Option::None`,
        `check("${name}")`,
      ];
    }),
    `print("${handlers.length} handlers")`,
  ]);
  write("browser_all_handlers.out", [`${handlers.length} handlers`]);

  // What SVG's elements have of their attributes, set as those are.
  const SVG_NAMED = { in1: "in", className: "class" };
  const svgTags = new Map(svg.map((e) => [e.interface, e.name]).reverse());
  const IN_SVG = {
    SVGAnimatedLength: ["5", (it) => `${it}.base_val.value == 5 && ${it}.anim_val.value == 5`],
    SVGAnimatedNumber: ["5", (it) => `${it}.base_val == 5 && ${it}.anim_val == 5`],
    SVGAnimatedInteger: ["5", (it) => `${it}.base_val == 5 && ${it}.anim_val == 5`],
    SVGAnimatedString: ["a", (it) => `${it}.base_val == "a" && ${it}.anim_val == "a"`],
    SVGAnimatedNumberList: ["1 2", (it) => `${it}.base_val.length == 2 && ${it}.anim_val.length == 2`],
    SVGAnimatedLengthList: ["1 2", (it) => `${it}.base_val.length == 2 && ${it}.anim_val.length == 2`],
    SVGAnimatedTransformList: ["scale(2)", (it) => `${it}.base_val.length == 1 && ${it}.anim_val.length == 1`],
  };
  const drawn = new Map();
  let shapes = 0;
  for (const row of has.filter((r) => IN_SVG[r.idl.idlType?.idlType] && r.kind === "attribute")) {
    const type = row.types.find((t) => svgTags.has(t));
    if (!type || row.id.startsWith("SVGURIReference.")) continue;
    const [value, test] = IN_SVG[row.idl.idlType.idlType];
    const js = row.id.replace(/^.*\./, "");
    // One attribute may have two numbers: `stdDeviation` is `stdDeviationX` and `stdDeviationY`.
    const both = type.startsWith("SVGFE") && js.length > 1 && /[XY]$/.test(js) && !/^(target|pointsAt)/.test(js);
    const name = SVG_NAMED[js] || (both ? js.slice(0, -1) : js);
    if (!drawn.has(type)) drawn.set(type, []);
    drawn.get(type).push(
      `it.set_attribute("${name}", "${both ? `${value} ${value}` : value}")`,
      `check("${type}.${row.declares}", ${test(`it.${row.declares}`)})`,
    );
    shapes += 1;
  }
  write("browser_all_shapes.ds", [
    "// Each property of SVG's elements that follows an attribute. Written by tools/browser/programs.mjs.",
    "use browser::{",
    "  document,",
    ...[...drawn.keys()].map((type) => `  ${type},`),
    "}",
    "",
    "f check(name: string, right: boolean) { if !right { print(name) } }",
    'f made(name: string) = document.create_element_ns("http://www.w3.org/2000/svg", name)',
    ...[...drawn].flatMap(([type, tests]) => [
      "",
      `match made("${svgTags.get(type)}") {`,
      `  ${type} it => {`,
      ...tests.map((t) => "    " + t),
      "  },",
      `  _ => print("${type}"),`,
      "}",
    ]),
    "",
    `print("${shapes} properties")`,
  ]);
  write("browser_all_shapes.out", [`${shapes} properties`]);

  // When each part of getting something was: a time, or none. And CSS's units, by its name for each.
  const timings = { PerformanceNavigationTiming: "page", PerformanceResourceTiming: "page", PerformanceTiming: "older" };
  const when = has.filter(
    (r) => timings[r.types[0]] && /^(DOMHighResTimeStamp|unsigned (long )?(long|short))$/.test(r.idl.idlType?.idlType),
  );
  const units = has.filter((r) => /^CSS\./.test(r.id) && r.spec === "css-typed-om" && r.kind === "operation");
  write("browser_all_measures.ds", [
    "// Each time there is of a page being got, and each of CSS's units. Written by",
    "// tools/browser/programs.mjs.",
    "use browser::{ window, PerformanceNavigationTiming, CSS, CSSUnitValue }",
    "",
    "f check(name: string, right: boolean) { if !right { print(name) } }",
    "f unit(name: string, of: CSSUnitValue) = check(name, of.value == 2 && of.unit.to_lowercase() == name)",
    "",
    "let older = window.performance.timing",
    'match window.performance.get_entries_by_type("navigation").get(0) {',
    "  Option::Some { value: PerformanceNavigationTiming page } => {",
    ...when.map((r) => `    check("${r.declares}", ${timings[r.types[0]]}.${r.declares} >= 0)`),
    "  },",
    '  _ => print("the page came from nowhere"),',
    "}",
    "",
    ...units.map((r) => `unit("${r.id.slice("CSS.".length).toLowerCase()}", CSS::${r.declares}(2))`),
    `print("${when.length} times and ${units.length} units")`,
  ]);
  write("browser_all_measures.out", [`${when.length} times and ${units.length} units`]);
}
