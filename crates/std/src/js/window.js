// The `window` module's leaves for a page (`Duckstruct.Lib.Window`), which natively are `window.c`'s,
// over SDL. Loaded only when a program uses it. All assignments are idempotent so the same file may
// be embedded multiple times.
//
// A window is a `<canvas>`: one the page has for it (`<canvas data-window>`), or one put at the end
// of the page. What's done in it goes into its queue as it happens. The rest is as `window.c` has it,
// event for event: the kinds, the numbers for keys, and that a key, or the window's size, is as of the
// last event taken out. A hidden window has the same queue, and no canvas, so it works in Node too.
//
// What's said to be in the picture is elements over the canvas that aren't seen, one for each node, by ARIA's roles. They're what
// a finger finds, for a phone's screen reader to say. So what the pointer does on one is taken as on the canvas. The
// browser's own focus goes to the one that has the keyboard: that's what a screen reader follows. For a text input it goes to
// the element that's typed into, which then holds its text and what's selected.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Window =
  Duckstruct.Lib.Window ||
  (function () {
    var KEY_DOWN = 1, KEY_UP = 2, TEXT = 3, POINTER_MOVED = 4, POINTER_DOWN = 5, POINTER_UP = 6, SCROLL = 7;
    var RESIZED = 8, FOCUS = 9, POINTER_LEFT = 11, RESCALED = 12, COMPOSING = 13, ASKED = 14, PREFERENCES_CHANGED = 15;
    var PAD_CONNECTED = 16, PAD_DISCONNECTED = 17, PAD_DOWN = 18, PAD_UP = 19, PAD_MOVED = 20;
    // The pointer's shapes, in SDL's order, by CSS's names.
    var CURSORS = ["default", "text", "wait", "crosshair", "progress", "nwse-resize", "nesw-resize", "ew-resize", "ns-resize", "move", "not-allowed", "pointer"];

    var windows = new Map();
    var last = 0;
    var message = "";

    function whole(n) {
      return n < 1 ? 1 : Math.floor(n + 0.5);
    }
    // A window of `w` by `h` units, each `scale` pixels large.
    function sized(w, h, scale) {
      if (!(scale > 0)) scale = 1;
      return { w: w, h: h, scale: scale, pixelsW: whole(w * scale), pixelsH: whole(h * scale) };
    }
    function add(w, h, scale) {
      var size = sized(w, h, scale);
      windows.set(++last, {
        canvas: null,
        queue: [],
        now: null,
        down: new Map(),
        size: size,
        latest: size,
        preferred: [0, 0, 1],
        latestPreferred: [0, 0, 1],
        // By their numbers, from 1.
        pads: [],
        latestPads: [],
        shown: null,
        copied: "",
        described: "",
        descriptions: 0,
        cursor: 0,
        visible: true,
        frame: 0,
        since: 0,
      });
      return last;
    }

    function put(s, kind, fields, more) {
      var e = { kind: kind, fields: fields, text: "", place: 0, size: null };
      s.queue.push(more ? Object.assign(e, more) : e);
    }
    function heldOf(e) {
      return (e.shiftKey ? 1 : 0) | (e.ctrlKey ? 2 : 0) | (e.altKey ? 4 : 0) | (e.metaKey ? 8 : 0);
    }

    // ---- Keys, by SDL's numbers for them ----

    var PLACED = 1073741824;
    var NAMED = {
      Enter: 13, Tab: 9, Backspace: 8, Escape: 27, Delete: 127,
      ArrowUp: PLACED + 82, ArrowDown: PLACED + 81, ArrowLeft: PLACED + 80, ArrowRight: PLACED + 79,
      Home: PLACED + 74, End: PLACED + 77, PageUp: PLACED + 75, PageDown: PLACED + 78, Insert: PLACED + 73,
      Control: PLACED + 224, Shift: PLACED + 225, Alt: PLACED + 226, AltGraph: PLACED + 226, Meta: PLACED + 227, OS: PLACED + 227,
      CapsLock: PLACED + 57, PrintScreen: PLACED + 70, ScrollLock: PLACED + 71, Pause: PLACED + 72, NumLock: PLACED + 83, ContextMenu: PLACED + 101,
    };
    for (var n = 1; n <= 24; n++) NAMED["F" + n] = PLACED + (n <= 12 ? 57 + n : 91 + n);
    // What the keys that aren't letters type without Shift, on the keyboard that's most common.
    var PLAIN = {
      Minus: "-", Equal: "=", BracketLeft: "[", BracketRight: "]", Backslash: "\\", Semicolon: ";",
      Quote: "'", Backquote: "`", Comma: ",", Period: ".", Slash: "/", Space: " ",
    };
    // What each has been seen to type without Shift, or the browser says it does.
    var types = new Map();
    function learn() {
      if (typeof navigator !== "object" || !navigator.keyboard || !navigator.keyboard.getLayoutMap) return;
      navigator.keyboard.getLayoutMap().then(
        function (map) {
          map.forEach(function (c, code) {
            types.set(code, c);
          });
        },
        function () {}
      );
    }
    function keyOf(e) {
      if (NAMED[e.key] !== undefined) return NAMED[e.key];
      var letter = /^Key([A-Z])$/.exec(e.code);
      var c = e.key;
      if (Array.from(c).length !== 1 || e.shiftKey || e.altKey || (e.getModifierState && e.getModifierState("AltGraph"))) {
        // With those held it's not what the key is.
        var digit = /^Digit([0-9])$/.exec(e.code);
        var isLetter = Array.from(c).length === 1 && c.toLowerCase() !== c.toUpperCase() && !e.altKey;
        c = types.get(e.code) || (isLetter ? c : letter ? letter[1] : digit ? digit[1] : PLAIN[e.code] || c);
      } else if (e.code && !e.ctrlKey && !e.metaKey) types.set(e.code, c.toLowerCase());
      if (Array.from(c).length !== 1) return 0;
      c = c.toLowerCase();
      // (A letter's is Latin, as shortcuts are.)
      if (letter && c.codePointAt(0) > 0x24f) c = letter[1].toLowerCase();
      return c.codePointAt(0);
    }

    // Whether the browser is to do nothing with a key. It keeps its own shortcuts, but for selecting, undoing and
    // doing again, and what goes about in a text. Without Ctrl or Cmd it keeps reloading, its tools and the
    // whole screen. What types text, or pastes it, does so by way of the browser.
    function isOurs(e, key, typesText) {
      if (e.ctrlKey || e.metaKey) {
        return !e.altKey && ([97, 121, 122].includes(key) || /^(Arrow|Home$|End$|Backspace$|Delete$|Enter$)/.test(e.key));
      }
      if (e.shiftKey && e.key === "Insert") return false;
      return !typesText && !/^(F5|F11|F12|Dead|Unidentified)$/.test(e.key);
    }

    // ---- Gamepads ----

    // As window.c has them: a gamepad's number, its buttons (a bit for each) and its axes. The browser's list is only as it was
    // when it was asked for, and has no events for buttons.
    var PADS = 16, BUTTONS = 30, AXES = 6, LEFT_TRIGGER = 28, REST = 0.15;
    // SDL's number for each of the browser's buttons, when it knows which is which. Those after these have no names.
    var STANDARD = [0, 1, 2, 3, 9, 10, LEFT_TRIGGER, LEFT_TRIGGER + 1, 4, 6, 7, 8, 11, 12, 13, 14, 5, 15, 16, 17, 18, 19];

    function atRest() {
      return { held: 0, axes: [0, 0, 0, 0, 0, 0] };
    }
    function pressPad(s, i, button, down) {
      var pad = s.latestPads[i];
      if (down === !!((pad.held >> button) & 1)) return;
      pad.held ^= 1 << button;
      put(s, down ? PAD_DOWN : PAD_UP, [i + 1, button]);
    }
    function tellPad(s, i, now) {
      for (var b = 0; b < BUTTONS; b++) pressPad(s, i, b, !!((now.held >> b) & 1));
      var was = s.latestPads[i].axes;
      for (var a = 0; a < AXES; a++) {
        if (now.axes[a] === was[a]) continue;
        was[a] = now.axes[a];
        put(s, PAD_MOVED, [i + 1, a, now.axes[a]]);
      }
    }
    // No stick comes back to just the middle: near it is the middle, and what's left goes from there to 1.
    function settled(x, y) {
      var far = Math.sqrt(x * x + y * y);
      var to = far > REST ? Math.min(1, (far - REST) / (1 - REST)) : 0;
      return to > 0 ? [(x * to) / far, (y * to) / far] : [0, 0];
    }
    function readPad(pad, held) {
      var trigger = function (n) {
        return pad.buttons[n] ? pad.buttons[n].value : 0;
      };
      var axes = settled(pad.axes[0] || 0, pad.axes[1] || 0).concat(settled(pad.axes[2] || 0, pad.axes[3] || 0), trigger(6), trigger(7));
      var now = 0;
      STANDARD.forEach(function (button, n) {
        var bit = 1 << button;
        var isDown = n === 6 || n === 7 ? trigger(n) >= (held & bit ? 0.4 : 0.5) : pad.buttons[n] && pad.buttons[n].pressed;
        if (isDown) now |= bit;
      });
      return { held: now, axes: axes };
    }
    // Whether what's done with them is for this window: it has the keyboard, or the page does and no other window in it.
    function hasPads(s) {
      if (!document.hasFocus()) return false;
      if (isFocused(s)) return true;
      return !Array.from(windows.values()).some(function (other) {
        return other.canvas && isFocused(other);
      });
    }
    function connected() {
      try {
        return navigator.getGamepads ? navigator.getGamepads() : [];
      } catch (e) {
        // (The page that this one is in doesn't let it.)
        return [];
      }
    }
    function tellPads(s) {
      var all = connected();
      for (var i = 0; i < PADS; i++) {
        var pad = all[i];
        // One that the browser doesn't know can have its buttons in any order.
        if (!pad || !pad.connected || pad.mapping !== "standard") pad = null;
        var was = s.latestPads[i];
        if (was && (!pad || was.name !== pad.id)) {
          tellPad(s, i, atRest());
          put(s, PAD_DISCONNECTED, [i + 1]);
          was = s.latestPads[i] = undefined;
        }
        if (!pad) continue;
        if (!was) {
          was = s.latestPads[i] = Object.assign(atRest(), { name: pad.id });
          put(s, PAD_CONNECTED, [i + 1], { text: pad.id });
        }
        tellPad(s, i, hasPads(s) ? readPad(pad, was.held) : atRest());
      }
    }
    // Keeps `pads` as they are after `e`.
    function holdPad(s, e) {
      var i = e.fields[0] - 1;
      if (!(i >= 0 && i < PADS)) return;
      if (e.kind === PAD_CONNECTED) s.pads[i] = Object.assign(atRest(), { name: e.text });
      else if (e.kind === PAD_DISCONNECTED) s.pads[i] = undefined;
      var pad = s.pads[i];
      var part = e.fields[1];
      if (!pad || !(part >= 0)) return;
      if (e.kind === PAD_MOVED && part < AXES) pad.axes[part] = e.fields[2];
      else if (e.kind === PAD_DOWN && part < BUTTONS) pad.held |= 1 << part;
      else if (e.kind === PAD_UP && part < BUTTONS) pad.held &= ~(1 << part);
    }

    // ---- How the user has their system set ----

    // Whether dark, whether with more contrast, and how many times larger text is than most browsers have it. (A system's own
    // few colours, as Windows' contrast themes have, are for more contrast too.)
    function preferences(s) {
      var is = function (query) {
        return matchMedia(query).matches;
      };
      return [
        is("(prefers-color-scheme: dark)") ? 1 : 0,
        is("(prefers-contrast: more)") || is("(forced-colors: active)") ? 1 : 0,
        parseFloat(getComputedStyle(s.letters).fontSize) / 16 || 1,
      ];
    }

    // ---- A window in the page ----

    function measure(s) {
      var now = sized(whole(s.canvas.clientWidth), whole(s.canvas.clientHeight), globalThis.devicePixelRatio);
      // The browser's own count, at 150% say, where a unit's edge can be inside a pixel.
      var d = s.device;
      if (d && Math.abs(d.inlineSize - now.pixelsW) < 2 && Math.abs(d.blockSize - now.pixelsH) < 2) {
        now.pixelsW = whole(d.inlineSize);
        now.pixelsH = whole(d.blockSize);
      }
      return now;
    }
    function remeasure(s) {
      s.moved = false;
      var was = s.latest;
      var now = (s.latest = measure(s));
      var isSame = now.w === was.w && now.h === was.h;
      if (now.scale !== was.scale) put(s, RESCALED, [now.scale], { size: now });
      else if (isSame && now.pixelsW === was.pixelsW && now.pixelsH === was.pixelsH) return;
      if (!isSame || now.scale === was.scale) put(s, RESIZED, [now.w, now.h], { size: now });
      draw(s);
    }

    // Draws what was shown last: as large as fits with its shape kept, in the middle, on black.
    function draw(s) {
      if (!s.image) return;
      var w = s.latest.pixelsW;
      var h = s.latest.pixelsH;
      if (s.canvas.width !== w) s.canvas.width = w;
      if (s.canvas.height !== h) s.canvas.height = h;
      var by = Math.min(w / s.image.width, h / s.image.height);
      var toW = Math.floor(s.image.width * by + 0.5);
      var toH = Math.floor(s.image.height * by + 0.5);
      s.context.fillStyle = "#000";
      s.context.fillRect(0, 0, w, h);
      s.context.imageSmoothingEnabled = s.smooth;
      s.context.drawImage(s.image, Math.trunc((w - toW) / 2), Math.trunc((h - toH) / 2), toW, toH);
    }

    // The element the keyboard goes to: the canvas, or while text is typed, one that text can be
    // typed into, which is what has input methods work, and a phone show its keyboard.
    // Or that of the node that has the keyboard, once they're described.
    function listener(s) {
      return s.typing || s.field ? s.box : s.focus && s.focus.isConnected ? s.focus : s.canvas;
    }
    function isIn(s, element) {
      return !!element && (element === s.canvas || element === s.box || s.tree.contains(element));
    }
    function isFocused(s) {
      return isIn(s, document.activeElement);
    }
    function takeKeys(s) {
      var to = listener(s);
      if (document.activeElement === to) return;
      s.moving = true;
      to.focus({ preventScroll: true });
      s.moving = false;
    }
    // Where the canvas has the top left of the window in the page, and how much larger the page makes it look.
    function corner(s) {
      var seen = s.canvas.getBoundingClientRect();
      var by = (s.canvas.offsetWidth && seen.width / s.canvas.offsetWidth) || 1;
      return { x: seen.left + s.canvas.clientLeft * by, y: seen.top + s.canvas.clientTop * by, by: by };
    }
    // An input method shows what it has to choose from beside the element. That's where the program says
    // text is typed, or else where the pointer went down. On a phone, which shows that elsewhere, the element is
    // all of the text input, for a finger to find.
    function placeBox(s, x, y) {
      var style = s.box.style;
      var field = s.field;
      var isAll = !!field && +field[6] > 0 && +field[7] > 0 && matchMedia("(pointer: coarse)").matches;
      var from = isAll || s.typedAt ? corner(s) : null;
      style.pointerEvents = isAll ? "auto" : "none";
      style.width = isAll ? field[6] * from.by + "px" : "1px";
      if (from) {
        var place = isAll ? [+field[4], +field[5], +field[7]] : s.typedAt;
        x = from.x + place[0] * from.by;
        y = from.y + place[1] * from.by;
        style.height = Math.max(1, place[2] * from.by) + "px";
      } else if (x === undefined) return;
      style.left = (isAll ? x : Math.max(0, x)) + "px";
      style.top = (isAll ? y : Math.max(0, y)) + "px";
    }
    // What's being composed is `text` now, or nothing any more.
    function compose(s, text, caret) {
      if (!text && !s.composing) return;
      s.composing = !!text;
      put(s, COMPOSING, [caret], { text: text });
    }

    // ---- What's in the picture ----

    var ROLES = [
      "", "heading", "img", "button", "checkbox", "radiogroup", "radio", "combobox", "listbox", "option", "button", "menu", "menuitem", "slider", "textbox",
    ];
    var SLIDER = 13, TEXT_INPUT = 14;
    var PRESS = 0, ASK_FOCUS = 1, SLIDE = 2, WRITE = 3, SELECT = 4;

    function ask(s, id, what, a, b, text) {
      put(s, ASKED, [what, a || 0, b || 0], { text: id + "\x1f" + (text || "") });
    }

    // `parts` are as window.ds has them: role, id, the one it's in, name, x, y, width, height and its role's own.
    function element(s, parts) {
      var role = +parts[0];
      var id = parts[1];
      // (A phone's screen reader only slides the browser's own.)
      var made = document.createElement(role === SLIDER ? "input" : "div");
      made.style.cssText = "position:absolute;margin:0;padding:0;border:0;white-space:pre;pointer-events:auto;cursor:inherit;outline:none";
      if (role === SLIDER) {
        made.type = "range";
        made.addEventListener("input", function () {
          ask(s, id, SLIDE, +made.value);
          // It's where the program says it is.
          made.value = made.dataset.value;
        });
      } else if (ROLES[role]) made.setAttribute("role", ROLES[role]);
      if (role < 2 || role === 7 || role === TEXT_INPUT) made.append("");
      if (role === 1) made.setAttribute("aria-level", "2");
      if (role === 7) made.setAttribute("aria-haspopup", "listbox");
      if (role === 10) made.setAttribute("aria-haspopup", "menu");
      // What nothing can be done with doesn't take the keyboard. Tab goes by the program, not the browser.
      if (role > 2 && role !== 5 && role !== 8 && role !== 11) {
        made.tabIndex = -1;
        made.addEventListener("click", function (e) {
          e.stopPropagation();
          // (The pointer's own click was a press already.)
          if (e.timeStamp - s.released < 100) return;
          if (role !== SLIDER) ask(s, id, PRESS);
          if (!isFocused(s)) takeKeys(s);
        });
        made.addEventListener("focus", function () {
          if (!s.moving) ask(s, id, ASK_FOCUS);
        });
      }
      return made;
    }
    function set(element, name, value) {
      if (value === null) element.removeAttribute(name);
      else if (element.getAttribute(name) !== value) element.setAttribute(name, value);
    }
    // `x` and `y` are where the one it's in is. `typed` is the id of the element that's typed into, for the text
    // input that has the keyboard: that's read in its place.
    function dress(e, parts, x, y, typed) {
      var role = +parts[0];
      var on = parts[8] === "1";
      e.style.left = parts[4] - x + "px";
      e.style.top = parts[5] - y + "px";
      // (Nothing may be made of one with no size: what's scrolled out of sight.)
      e.style.width = Math.max(1, parts[6]) + "px";
      e.style.height = Math.max(1, parts[7]) + "px";
      // What has text says that; what's told apart by more is called something.
      var isText = role === 0 || role === 1;
      if (!isText) set(e, "aria-label", (!typed && parts[3]) || null);
      var text = isText ? parts[3] : typed ? "" : role === 7 || role === TEXT_INPUT ? parts[9] : null;
      if (text !== null && e.firstChild.data !== text) e.firstChild.data = text;
      if (role === 4 || role === 6) set(e, "aria-checked", String(on));
      if (role === 9) set(e, "aria-selected", String(on));
      if (role === 7 || role === 10) set(e, "aria-expanded", String(on));
      if (role === SLIDER) {
        var step = +parts[11] || (parts[10] - parts[9]) / 100;
        e.min = parts[9];
        e.max = parts[10];
        e.step = step > 0 ? String(step) : "any";
        e.dataset.value = e.value = parts[8];
      }
      if (role === TEXT_INPUT) {
        set(e, "role", typed ? "group" : ROLES[role]);
        set(e, "aria-owns", typed || null);
        set(e, "aria-multiline", typed ? null : String(on));
        set(e, "aria-placeholder", (!typed && parts[12]) || null);
      }
    }

    // A screen reader shows where an element is, and a finger finds it there.
    function placeTree(s) {
      if (!s.nodes.size) return;
      var from = corner(s);
      var by = from.by;
      var now = [from.x, from.y, s.canvas.clientWidth, s.canvas.clientHeight, by].join();
      if (now === s.treeAt) return;
      s.treeAt = now;
      now = now.split(",");
      var style = s.tree.style;
      style.left = now[0] + "px";
      style.top = now[1] + "px";
      style.width = now[2] + "px";
      style.height = now[3] + "px";
      style.transform = by === 1 ? "" : "scale(" + by + ")";
      if (s.field) placeBox(s);
    }

    function describe(handle, said) {
      var s = windows.get(handle);
      if (!s) return 0;
      s.described = said;
      s.descriptions++;
      if (!s.canvas) return 1;
      var all = said.split("\x1e");
      var focus = all.shift();
      var was = s.nodes;
      // An element loses the keyboard when it's taken away or moved. The window has it all the same.
      var hadKeys = isFocused(s);
      s.arranging = true;
      all = all.map(function (text) {
        return { text: text, parts: text.split("\x1f") };
      });
      // What's gone goes first, so that what stays needn't move.
      var roles = new Map();
      all.forEach(function (node) {
        if (!roles.has(node.parts[1])) roles.set(node.parts[1], node.parts[0]);
      });
      was.forEach(function (old, id) {
        if (roles.get(id) !== old.role) old.element.remove();
      });
      s.nodes = new Map();
      // The last one put in each.
      var ends = new Map();
      var field = null;
      s.focus = null;
      all.forEach(function (node) {
        var text = node.text;
        var parts = node.parts;
        var id = parts[1];
        if (s.nodes.has(id)) return;
        var known = was.get(id);
        var e = known && known.role === parts[0] ? known.element : element(s, parts);
        var into = s.nodes.get(parts[2]) || { element: s.tree, x: 0, y: 0 };
        var typed = id === focus && +parts[0] === TEXT_INPUT ? s.box.id : "";
        if (!known || known.element !== e || known.text !== text || known.typed !== typed || known.inX !== into.x || known.inY !== into.y) {
          dress(e, parts, into.x, into.y, typed);
        }
        s.nodes.set(id, { element: e, text: text, role: parts[0], typed: typed, x: +parts[4], y: +parts[5], inX: into.x, inY: into.y });
        if (id === focus) {
          if (typed) field = parts;
          else s.focus = e;
        }
        var before = ends.get(into.element);
        // (What's in place stays: moving the one with the keyboard would take that from it.)
        var next = before ? before.nextSibling : into.element.firstElementChild;
        if (next !== e) into.element.insertBefore(e, next);
        ends.set(into.element, e);
      });
      placeTree(s);
      hold(s, field);
      if (hadKeys) takeKeys(s);
      s.arranging = false;
      return 1;
    }

    // The text input that has the keyboard is the element that's typed into: it's called the same, and holds its text.
    function hold(s, field) {
      s.field = field;
      var title = s.canvas.getAttribute("aria-label") || "";
      set(s.box, "aria-label", field ? field[3] : title);
      set(s.box, "aria-multiline", field ? String(field[8] === "1") : null);
      s.box.placeholder = field ? field[12] : "";
      hide(s);
      placeBox(s);
      fill(s);
    }
    // While nothing is typed it isn't for anyone to find.
    function hide(s) {
      set(s.box, "aria-hidden", s.typing || s.field ? null : "true");
    }
    // Where character `at` is in JavaScript's count, which has two for some.
    function unitsTo(text, at) {
      for (var i = 0; at > 0 && i < text.length; at--) i += text.codePointAt(i) > 0xffff ? 2 : 1;
      return i;
    }
    function lengthOf(text) {
      return Array.from(text).length;
    }
    // What's selected in it, and whether the caret is at the start of that.
    function selection(s) {
      var from = s.box.selectionStart, to = s.box.selectionEnd;
      return { from: from, to: to, back: from !== to && s.box.selectionDirection === "backward" };
    }
    function isSame(a, b) {
      return a.from === b.from && a.to === b.to && a.back === b.back;
    }
    // Asks for what's selected in it, if something else than the program has moved that. Whether it did.
    function selected(s) {
      var held = s.held;
      var now = selection(s);
      if (!s.field || held.id !== s.field[1] || s.composes || document.activeElement !== s.box || s.box.value !== held.text || isSame(now, held)) return false;
      s.held = Object.assign({}, held, now);
      var a = lengthOf(held.text.slice(0, now.from)), b = lengthOf(held.text.slice(0, now.to));
      if (now.back) ask(s, held.id, SELECT, b, a);
      else ask(s, held.id, SELECT, a, b);
      return true;
    }
    // Has it hold the program's text and what's selected, once the program has had all that was typed.
    function fill(s) {
      if (s.composes || s.queue.some(function (e) { return e.kind === TEXT || e.kind === ASKED || e.kind === KEY_DOWN; })) return;
      // (The browser may not have said so yet.)
      if (selected(s)) return;
      var text = s.field ? s.field[9] : "";
      var caret = s.field ? unitsTo(text, +s.field[10]) : 0;
      var anchor = s.field ? unitsTo(text, +s.field[11]) : 0;
      if (s.box.value !== text) s.box.value = text;
      var held = { id: s.field ? s.field[1] : "", text: text, from: Math.min(caret, anchor), to: Math.max(caret, anchor), back: caret < anchor };
      if (!isSame(selection(s), held)) s.box.setSelectionRange(held.from, held.to, held.back ? "backward" : "forward");
      s.held = held;
    }

    function open(title, w, h, resizable, visible) {
      if (typeof document !== "object" || !document || !document.createElement) {
        message = "there's no page to open a window in";
        return 0;
      }
      var given = Array.from(document.querySelectorAll("canvas[data-window]")).find(function (c) {
        return !Array.from(windows.values()).some(function (s) {
          return s.canvas === c;
        });
      });
      var canvas = given || document.createElement("canvas");
      var context = canvas.getContext("2d");
      if (!context) {
        message = "the page's canvas can't be drawn in";
        return 0;
      }
      var before = canvas.getAttribute("style");
      var style = canvas.style;
      var fix = function () {
        style.width = w + "px";
        style.height = h + "px";
      };
      if (!given) {
        style.display = "block";
        if (resizable) {
          // It's as large as what's seen of the page, as a window that has a whole screen is.
          style.position = "fixed";
          style.inset = "0";
          style.width = "100%";
          style.height = "100%";
        } else fix();
        (document.body || document.documentElement).append(canvas);
      } else {
        // One that the page says the size of keeps it, if it may be any.
        canvas.width = canvas.height = 1;
        if (!resizable || (canvas.clientWidth <= 1 && canvas.clientHeight <= 1)) fix();
      }
      style.touchAction = style.userSelect = style.webkitUserSelect = "none";
      style.outline = "none";
      var tabs = canvas.hasAttribute("tabindex");
      if (!tabs) canvas.tabIndex = 0;

      var box = document.createElement("textarea");
      box.tabIndex = -1;
      box.id = "duckstruct-window-" + (last + 1);
      box.autocomplete = "off";
      box.spellcheck = false;
      box.setAttribute("autocapitalize", "off");
      box.setAttribute("autocorrect", "off");
      // (Letters smaller than 16 have a phone zoom in on it.)
      box.style.cssText = "position:fixed;left:0;top:0;width:1px;height:1px;padding:0;border:0;margin:0;opacity:0;resize:none;pointer-events:none;font-size:16px";
      var tree = document.createElement("div");
      tree.style.cssText =
        "position:fixed;left:0;top:0;width:0;height:0;overflow:hidden;opacity:0;pointer-events:none;transform-origin:0 0;touch-action:none;user-select:none;-webkit-user-select:none;cursor:default";
      // As large as the browser has text, when the page doesn't say. (Letters that are all as wide are smaller.)
      var letters = document.createElement("div");
      letters.style.cssText = "display:none;font:medium serif";
      canvas.after(tree, box, letters);

      var handle = add(w, h, 1);
      var s = windows.get(handle);
      Object.assign(s, {
        canvas: canvas,
        context: context,
        box: box,
        // What's described: the elements by their nodes' ids, the one that has the keyboard, the text input that has, and what
        // `box` holds of that.
        tree: tree,
        letters: letters,
        treeAt: "",
        nodes: new Map(),
        focus: null,
        moving: false,
        arranging: false,
        field: null,
        held: { id: "", text: "", from: 0, to: 0, back: false },
        composes: false,
        given: !!given,
        tabs: tabs,
        style: before,
        image: null,
        smooth: false,
        typing: false,
        composing: false,
        typedAt: null,
        moved: false,
        device: null,
        pressed: 0,
        click: null,
        // When the pointer let go last.
        released: -1000,
        // When a key last asked to paste.
        pasting: -1000,
        stop: new AbortController(),
      });
      named(s, title);
      hide(s);
      s.size = s.latest = measure(s);
      s.preferred = s.latestPreferred = preferences(s);
      listen(s);
      learn();
      if (!visible) {
        see(s, false);
        s.visible = false;
        // (It has the keyboard once it's seen, as one that's seen at once does.)
        s.hadKeys = !given;
      } else if (!given) canvas.focus({ preventScroll: true });
      return handle;
    }

    function named(s, title) {
      s.canvas.setAttribute("aria-label", title);
      if (!s.field) s.box.setAttribute("aria-label", title);
      // (A canvas in a page with more in it isn't what the page is called.)
      if (!s.given) document.title = title;
    }

    function listen(s) {
      var canvas = s.canvas;
      var on = function (targets, names, heard) {
        names.split(" ").forEach(function (name) {
          [].concat(targets).forEach(function (target) {
            target.addEventListener(name, heard, { signal: s.stop.signal, passive: false });
          });
        });
      };

      s.sizes = new ResizeObserver(function (seen) {
        var d = seen[seen.length - 1].devicePixelContentBoxSize;
        s.device = d ? d[0] : null;
        s.moved = true;
      });
      try {
        s.sizes.observe(canvas, { box: "device-pixel-content-box" });
      } catch (e) {
        // (Safari has none.)
        s.sizes.observe(canvas);
      }

      var at = function (e) {
        var box = canvas.getBoundingClientRect();
        // (What the page has made it look larger by, too.)
        var across = canvas.offsetWidth ? box.width / canvas.offsetWidth : 1;
        var down = canvas.offsetHeight ? box.height / canvas.offsetHeight : 1;
        return [(e.clientX - box.left) / (across || 1) - canvas.clientLeft, (e.clientY - box.top) / (down || 1) - canvas.clientTop];
      };
      // A button is one of the browser's bits, and SDL's number.
      var BUTTONS = [[1, 1], [4, 2], [2, 3], [8, 4], [16, 5]];
      // With one held, the others come as moves.
      var buttons = function (e, held) {
        var place = at(e);
        BUTTONS.forEach(function (b) {
          var is = (held & b[0]) !== 0;
          if (is === ((s.pressed & b[0]) !== 0)) return;
          if (!is) return put(s, POINTER_UP, [place[0], place[1], b[1], heldOf(e), 0]);
          var c = s.click;
          var again = c && c.button === b[1] && e.timeStamp - c.time < 500 && Math.hypot(place[0] - c.x, place[1] - c.y) < 8;
          s.click = { button: b[1], time: e.timeStamp, x: place[0], y: place[1], count: again ? c.count + 1 : 1 };
          put(s, POINTER_DOWN, [place[0], place[1], b[1], heldOf(e), s.click.count]);
        });
        if (s.pressed && !held) s.released = e.timeStamp;
        s.pressed = held;
      };
      // Over the canvas, or an element that's over that. A screen reader's press of an element can come with a pointer
      // that's nowhere, or of no kind: its click says it.
      var above = [canvas, s.tree, s.box];
      var isPointer = function (e) {
        if (!e.isPrimary) return false;
        if (e.target === canvas) return true;
        var box = canvas.getBoundingClientRect();
        return !!e.pointerType && e.clientX >= box.left && e.clientX < box.right && e.clientY >= box.top && e.clientY < box.bottom;
      };
      on(above, "pointerdown", function (e) {
        if (!isPointer(e)) return;
        try {
          canvas.setPointerCapture(e.pointerId);
        } catch (gone) {
          // (It's been let go of already, or was a script's.)
        }
        placeBox(s, e.clientX, e.clientY);
        takeKeys(s);
        s.at = at(e);
        buttons(e, e.buttons);
      });
      on(above, "pointermove", function (e) {
        if (!isPointer(e)) return;
        var place = at(e);
        if (!s.at || s.at[0] !== place[0] || s.at[1] !== place[1]) put(s, POINTER_MOVED, place);
        s.at = place;
        if (e.buttons !== s.pressed) buttons(e, e.buttons);
      });
      on(above, "pointerup", function (e) {
        if (isPointer(e)) buttons(e, e.buttons);
      });
      on(above, "pointercancel", function (e) {
        if (isPointer(e)) buttons(e, 0);
      });
      on(above, "pointerleave", function (e) {
        // (From one of them to another it's still there.)
        if (!e.isPrimary || !s.at || isIn(s, e.relatedTarget)) return;
        s.at = null;
        put(s, POINTER_LEFT, []);
      });
      // Not the browser's own: its menu, scrolling with the middle button, going back, and taking the keyboard.
      on(above, "contextmenu mousedown mouseup auxclick", function (e) {
        e.preventDefault();
      });
      // (A finger would have the browser's own slider or text input do something too.)
      on([s.tree, s.box], "touchstart", function (e) {
        if (e.cancelable) e.preventDefault();
      });
      on(above, "wheel", function (e) {
        // A page that has more than this is scrolled past it, until it's clicked in.
        if (s.given && !isFocused(s)) return;
        // (With Ctrl it's the page's zoom.)
        if (!e.ctrlKey) e.preventDefault();
        // How far a page scrolls for a notch differs by browser and system; this is 120 for one in them all.
        var isOld = e.wheelDeltaY !== undefined;
        var notch = e.deltaMode === 0 ? 100 : e.deltaMode === 1 ? 3 : 1;
        var across = isOld ? -e.wheelDeltaX / 120 : e.deltaX / notch;
        var up = isOld ? e.wheelDeltaY / 120 : -e.deltaY / notch;
        var place = at(e);
        put(s, SCROLL, [place[0], place[1], across + 0, up + 0, heldOf(e)]);
      });

      [canvas, s.box, s.tree].forEach(function (target) {
        on(target, "keydown", function (e) {
          // One that an input method has.
          if (e.isComposing || e.keyCode === 229) return;
          var key = keyOf(e);
          var command = e.ctrlKey || e.metaKey;
          var typesText = s.typing && Array.from(e.key).length === 1;
          put(s, KEY_DOWN, [key, heldOf(e), e.repeat ? 1 : 0], { place: e.code || e.key });
          if ((command && key === 118) || (e.shiftKey && e.key === "Insert")) s.pasting = e.timeStamp;
          if (isOurs(e, key, typesText)) e.preventDefault();
        });
        on(target, "keyup", function (e) {
          if (e.isComposing || e.keyCode === 229) return;
          var place = e.code || e.key;
          put(s, KEY_UP, [keyOf(e), heldOf(e)], { place: place });
          // On a Mac, a key let go of while Cmd is held says nothing.
          if (e.key === "Meta") letGo(s, e);
        });
        on(target, "focusin", function (e) {
          if (!s.arranging && !isIn(s, e.relatedTarget)) put(s, FOCUS, [1]);
        });
        on(target, "focusout", function (e) {
          if (!s.arranging && !isIn(s, e.relatedTarget)) put(s, FOCUS, [0]);
        });
      });
      // It holds the text there was, and what's typed is what's new in it. Anything else that changed it (a phone's
      // keyboard, putting a word right) is asked for as a node's.
      var typed = function (e) {
        var held = s.held;
        var now = s.box.value;
        var before = held.text.slice(0, held.from);
        var after = held.text.slice(held.to);
        var lines = !!s.field && s.field[8] === "1";
        var plain = function (text) {
          return lines ? text : text.replace(/[\r\n]/g, "");
        };
        var isMore = now.length >= before.length + after.length && now.startsWith(before) && now.endsWith(after);
        var end = now.length - after.length;
        if (e.isComposing && isMore) {
          if (s.typing) compose(s, plain(now.slice(before.length, end)), lengthOf(now.slice(before.length, Math.max(before.length, Math.min(end, s.box.selectionStart)))));
          return;
        }
        compose(s, "", 0);
        if (isMore && plain(now.slice(before.length, end))) {
          var text = plain(now.slice(before.length, end));
          if (s.typing) put(s, TEXT, [], { text: text });
          now = before + text + after;
        } else if (s.field && now !== held.text) {
          var from = 0, most = Math.min(now.length, held.text.length), same = 0;
          while (from < most && now[from] === held.text[from]) from++;
          while (same < most - from && now[now.length - 1 - same] === held.text[held.text.length - 1 - same]) same++;
          // (Not in the middle of a character that's two.)
          if (from > 0 && /[\ud800-\udbff]/.test(held.text[from - 1])) from--;
          if (same > 0 && /[\udc00-\udfff]/.test(held.text[held.text.length - same])) same--;
          var put_in = plain(now.slice(from, now.length - same));
          ask(s, s.field[1], WRITE, lengthOf(held.text.slice(0, from)), lengthOf(held.text.slice(0, held.text.length - same)), put_in);
          now = now.slice(0, from) + put_in + now.slice(now.length - same);
        }
        if (!s.field) now = "";
        if (s.box.value !== now) s.box.value = now;
        s.held = Object.assign({ id: held.id, text: now }, selection(s));
      };
      // The program has the caret and what's selected. When they're anywhere else here, a screen reader or a phone put them
      // there: no key does, nor the mouse.
      on(document, "selectionchange", function () {
        selected(s);
      });
      // (The program does that itself.)
      on(s.box, "cut", function (e) {
        e.preventDefault();
      });
      on(s.box, "input", typed);
      on(s.box, "compositionstart", function () {
        s.composes = true;
      });
      on(s.box, "compositionend", function () {
        s.composes = false;
        typed({});
      });

      // A page is only given what's on the clipboard as it's pasted. The key for that is already in the
      // queue by then, and nothing has taken it out yet.
      on(document, "paste", function (e) {
        if (!isFocused(s)) return;
        e.preventDefault();
        s.copied = (e.clipboardData && e.clipboardData.getData("text/plain")) || "";
        // From the browser's menu.
        var line = s.copied.replace(/[\r\n]+/g, " ");
        if (s.typing && e.timeStamp - s.pasting > 1000 && line) put(s, TEXT, [], { text: line });
      });
    }

    function letGo(s, e) {
      var down = new Map(s.down);
      s.queue.forEach(function (q) {
        if (q.kind === KEY_DOWN) down.set(q.place, q.fields[0]);
        else if (q.kind === KEY_UP) down.delete(q.place);
      });
      down.forEach(function (key, place) {
        if (key < PLACED + 224 || key > PLACED + 227) put(s, KEY_UP, [key, heldOf(e)], { place: place });
      });
    }

    // Takes the canvas out of the page's sight, or has it there again. The keyboard comes back with it, if it had that.
    function see(s, on) {
      if (on) {
        s.canvas.style.display = s.display;
        s.tree.style.display = "";
        s.moved = true;
        if (s.hadKeys) takeKeys(s);
        return;
      }
      s.hadKeys = isFocused(s);
      if (s.hadKeys) document.activeElement.blur();
      if (s.at) put(s, POINTER_LEFT, []);
      s.at = null;
      s.display = s.canvas.style.display;
      s.canvas.style.display = s.tree.style.display = "none";
    }

    function close(handle) {
      var s = windows.get(handle);
      if (!s) return 0;
      windows.delete(handle);
      if (s.canvas) {
        s.stop.abort();
        s.sizes.disconnect();
        s.box.remove();
        s.tree.remove();
        s.letters.remove();
        if (!s.given) s.canvas.remove();
        else {
          // It's as the page had it, for another window.
          if (s.style === null) s.canvas.removeAttribute("style");
          else s.canvas.setAttribute("style", s.style);
          if (!s.tabs) s.canvas.removeAttribute("tabindex");
          s.context.clearRect(0, 0, s.canvas.width, s.canvas.height);
        }
      }
      return 1;
    }

    // ---- What happens in them ----

    function gather(handle) {
      var s = windows.get(handle);
      if (!s) return 0;
      if (s.canvas && s.visible && (s.moved || globalThis.devicePixelRatio !== s.latest.scale)) remeasure(s);
      if (s.canvas && s.visible) placeTree(s);
      if (s.canvas) {
        var now = preferences(s);
        if (now.join() !== s.latestPreferred.join()) put(s, PREFERENCES_CHANGED, (s.latestPreferred = now));
        tellPads(s);
      }
      return s.queue.length;
    }

    function next(handle) {
      var s = windows.get(handle);
      if (!s || !s.queue.length) return 0;
      var e = (s.now = s.queue.shift());
      if (e.kind === KEY_DOWN || e.kind === KEY_UP) {
        // A key is what it was when it was pressed, until it's let go of.
        if (s.down.has(e.place)) e.fields[0] = s.down.get(e.place);
        if (e.kind === KEY_UP) s.down.delete(e.place);
        else s.down.set(e.place, e.fields[0]);
      }
      if (e.kind === FOCUS && !e.fields[0]) s.down.clear();
      if (e.kind === PREFERENCES_CHANGED) s.preferred = e.fields;
      if (e.kind >= PAD_CONNECTED && e.kind <= PAD_MOVED) holdPad(s, e);
      if (e.size) s.size = e.size;
      else if (e.kind === RESIZED) s.size = sized(e.fields[0], e.fields[1], s.size.scale);
      else if (e.kind === RESCALED) s.size = sized(s.size.w, s.size.h, e.fields[0]);
      return e.kind;
    }

    function show(handle, w, h, rgba, smooth) {
      var s = windows.get(handle);
      if (!s) return 0;
      if (!s.canvas) {
        s.shown = { w: w, h: h, rgba: rgba };
        return 1;
      }
      if (!s.image || s.image.width !== w || s.image.height !== h) {
        var image = document.createElement("canvas");
        image.width = w;
        image.height = h;
        s.image = image;
        s.imageContext = image.getContext("2d");
        if (!s.imageContext) {
          s.image = null;
          return 0;
        }
      }
      s.imageContext.putImageData(new ImageData(new Uint8ClampedArray(rgba.buffer, rgba.byteOffset, rgba.length), w, h), 0, 0);
      s.smooth = !!smooth;
      draw(s);
      return 1;
    }

    // Copying as pages did before there was a clipboard for them: what's still there without HTTPS.
    function copyAsOnce(s, text) {
      var was = document.activeElement;
      s.moving = true;
      s.box.value = text;
      s.box.select();
      var done = false;
      try {
        done = document.execCommand("copy");
      } catch (e) {}
      s.box.value = s.held.text;
      s.box.setSelectionRange(s.held.from, s.held.to, s.held.back ? "backward" : "forward");
      if (was && was !== s.box && was.focus) was.focus({ preventScroll: true });
      s.moving = false;
      fill(s);
      return done;
    }

    // ---- Frames ----

    var PERIOD = 1000 / 60;

    function framed(s, now) {
      s.since = s.frame ? now - s.frame : PERIOD;
      s.frame = now;
    }
    // A promise of nothing, kept when it's time for the next frame. A closed window's loop, if it goes on,
    // still leaves time for the rest of the page.
    function turn(handle) {
      var s = windows.get(handle);
      // (What was typed may not be what the program made of it.)
      if (s && s.field) fill(s);
      var asked = null;
      var timer = null;
      var begin = function (done) {
        if (s && s.canvas) {
          asked = requestAnimationFrame(function (now) {
            framed(s, now);
            done();
          });
        } else timer = setTimeout(done, s ? 0 : PERIOD);
      };
      // A task, in a program that can cancel one.
      if (!Duckstruct.Lib.Tasks) return new Promise(begin);
      return Duckstruct.Lib.Tasks.leaf(begin, function () {
        if (asked !== null) cancelAnimationFrame(asked);
        clearTimeout(timer);
      });
    }
    // For `sync`: nothing else runs meanwhile, so the page shows none of it.
    function turnSync(handle) {
      var s = windows.get(handle);
      if (s && !s.canvas) return;
      var now = performance.now();
      var end = (s && s.frame ? s.frame : now) + PERIOD;
      while (now < end) now = performance.now();
      if (s) framed(s, now);
    }

    return {
      open: open,
      hidden: function (w, h, scale) {
        return add(w, h, scale);
      },
      why: function () {
        return 2;
      },
      message: function () {
        return message;
      },
      close: close,
      is_open: function (handle) {
        return windows.has(handle) ? 1 : 0;
      },
      gather: gather,
      next: next,
      field: function (handle, i) {
        var s = windows.get(handle);
        return (s && s.now && s.now.fields[i]) || 0;
      },
      text: function (handle) {
        var s = windows.get(handle);
        return s && s.now ? s.now.text : "";
      },
      send: function (handle, kind, a, b, c, d, e, text) {
        var s = windows.get(handle);
        if (!s) return 0;
        put(s, kind, [a, b, c, d, e], { place: -1 - a, text: text });
        return 1;
      },
      down: function (handle, key) {
        var s = windows.get(handle);
        return s && Array.from(s.down.values()).includes(key) ? 1 : 0;
      },
      typing: function (handle, on) {
        var s = windows.get(handle);
        if (!s) return 0;
        if (s.canvas && s.typing !== !!on) {
          var focused = isFocused(s);
          s.typing = !!on;
          s.composes = false;
          compose(s, "", 0);
          hide(s);
          fill(s);
          if (focused) takeKeys(s);
        }
        return 1;
      },
      typing_at: function (handle, x, y, h) {
        var s = windows.get(handle);
        if (!s) return 0;
        if (s.canvas) {
          s.typedAt = [x, y, h];
          placeBox(s);
        }
        return 1;
      },
      set_cursor: function (handle, shape) {
        var s = windows.get(handle);
        if (!s || !CURSORS[shape]) return 0;
        s.cursor = shape;
        if (s.canvas) s.canvas.style.cursor = s.tree.style.cursor = s.box.style.cursor = CURSORS[shape];
        return 1;
      },
      cursor: function (handle) {
        var s = windows.get(handle);
        return s ? s.cursor : 0;
      },
      set_visible: function (handle, on) {
        var s = windows.get(handle);
        if (!s) return 0;
        if (s.canvas && s.visible !== !!on) see(s, !!on);
        s.visible = !!on;
        return 1;
      },
      visible: function (handle) {
        var s = windows.get(handle);
        return s && s.visible ? 1 : 0;
      },
      clipboard: function (handle) {
        var s = windows.get(handle);
        return new TextEncoder().encode(s ? s.copied : "");
      },
      copy: function (handle, text) {
        var s = windows.get(handle);
        if (!s) return 0;
        s.copied = text;
        if (!s.canvas) return 1;
        if (!navigator.clipboard || !navigator.clipboard.writeText) return copyAsOnce(s, text) ? 1 : 0;
        // Whether it may is only known later.
        navigator.clipboard.writeText(text).catch(function () {
          copyAsOnce(s, text);
        });
        return 1;
      },
      describes: function (handle) {
        return windows.has(handle) ? 1 : 0;
      },
      describe: describe,
      described: function (handle) {
        var s = windows.get(handle);
        return s ? s.described : "";
      },
      // (A page's window always keeps it, and there's no system to know it by.)
      keep_described: function (handle) {
        return windows.has(handle) ? 1 : 0;
      },
      descriptions: function (handle) {
        var s = windows.get(handle);
        return s ? s.descriptions : 0;
      },
      system: function () {
        return 0;
      },
      pad: function (handle, which, part) {
        var s = windows.get(handle);
        var pad = s && s.pads[which - 1];
        if (!pad) return 0;
        return part === 0 ? 1 : part === 1 ? pad.held : pad.axes[part - 2] || 0;
      },
      pad_name: function (handle, which) {
        var s = windows.get(handle);
        var pad = s && s.pads[which - 1];
        return pad ? pad.name : "";
      },
      rumble: function (handle, which, strong, weak, ms) {
        var s = windows.get(handle);
        if (!s || !s.pads[which - 1]) return 0;
        if (!s.canvas) return 1;
        var pad = connected()[which - 1];
        var motors = pad && pad.vibrationActuator;
        if (!motors || !motors.playEffect) return 0;
        var part = function (n, most) {
          return n > 0 ? Math.min(n, most) : 0;
        };
        // (No browser does it for longer than 5 seconds.)
        var how = { startDelay: 0, duration: part(ms, 5000), strongMagnitude: part(strong, 1), weakMagnitude: part(weak, 1) };
        motors.playEffect("dual-rumble", how).catch(function () {});
        return 1;
      },
      size: function (handle, which) {
        var s = windows.get(handle);
        // (A closed window's scale is still one to divide by.)
        if (!s) return which === 2 ? 1 : 0;
        return [s.size.w, s.size.h, s.size.scale, s.size.pixelsW, s.size.pixelsH][which] || 0;
      },
      preference: function (handle, which) {
        var s = windows.get(handle);
        return s ? s.preferred[which] : which === 2 ? 1 : 0;
      },
      title: function (handle, title) {
        var s = windows.get(handle);
        if (!s) return 0;
        if (s.canvas) named(s, title);
        return 1;
      },
      show: show,
      shown: function (handle) {
        var s = windows.get(handle);
        return s && s.shown ? s.shown.rgba : new Uint8Array(0);
      },
      shown_size: function (handle, which) {
        var s = windows.get(handle);
        return !s || !s.shown ? 0 : which === 0 ? s.shown.w : s.shown.h;
      },
      turn: turn,
      turnSync: turnSync,
      frame: function (handle) {
        var s = windows.get(handle);
        return s && s.canvas ? s.since : PERIOD;
      },
    };
  })();
