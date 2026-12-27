// What types.mjs makes in a page to look at. Each is given `see`, for what it makes on the way, and
// gives the rest. One that a browser can't do says so, and the others go on.

export const make = () => ({
  page: async () => [window, document, navigator, screen, location, history, performance],
  async elements(see) {
    const tags = "a abbr address area article aside audio b base bdi bdo blockquote body br button canvas caption cite code col colgroup data datalist dd del details dfn dialog div dl dt em embed fieldset figcaption figure footer form h1 h2 h3 h4 h5 h6 head header hgroup hr html i iframe img input ins kbd label legend li link main map mark menu meta meter nav noscript object ol optgroup option output p param picture pre progress q s samp script search section select slot small source span strong style sub summary sup table tbody td template textarea tfoot th thead time title tr track u ul var video marquee font frameset frame dir".split(" ");
    for (const tag of tags) see(document.createElement(tag));
    const svg = "a animate animateMotion animateTransform circle clipPath defs desc ellipse feBlend feColorMatrix feComponentTransfer feComposite feConvolveMatrix feDiffuseLighting feDisplacementMap feDistantLight feDropShadow feFlood feFuncA feFuncB feFuncG feFuncR feGaussianBlur feImage feMerge feMergeNode feMorphology feOffset fePointLight feSpecularLighting feSpotLight feTile feTurbulence filter foreignObject g image line linearGradient marker mask metadata mpath path pattern polygon polyline radialGradient rect script set stop style svg switch symbol text textPath title tspan use view".split(" ");
    for (const tag of svg) see(document.createElementNS("http://www.w3.org/2000/svg", tag));
    see(document.createElementNS("http://www.w3.org/1998/Math/MathML", "math"));
  },
  async tree(see) {
    const box = document.createElement("div");
    document.body.append(box);
    box.innerHTML = `<form name=f><input name=a value=1 required><select><option selected>x</select><textarea>t</textarea><button>b</button><input type=radio name=r><input type=radio name=r checked><input type=file></form>
      <table><caption>c</caption><thead><tr><th>h</thead><tbody><tr><td>1<td>2</tbody><tfoot><tr><td>f</tfoot></table>
      <img alt=a src="data:image/gif;base64,R0lGODlhAQABAAAAACwAAAAAAQABAAA="><map><area></map><video><track></video><iframe></iframe><datalist><option></datalist><fieldset><legend>l</legend></fieldset><p slot=x>some <b>text</b> here<!--c--></p>`;
    const p = box.querySelector("p");
    const walker = document.createTreeWalker(box);
    walker.nextNode();
    const nodes = document.createNodeIterator(box);
    nodes.nextNode();
    const range = document.createRange();
    range.selectNodeContents(p);
    getSelection().addRange(range);
    see([walker, nodes, range, getSelection(), range.getBoundingClientRect(), range.getClientRects(), range.cloneContents()]);
    see([getSelection().getRangeAt(0), getSelection().toString(), getSelection().containsNode(p)]);
    see(new StaticRange({ startContainer: p, startOffset: 0, endContainer: p, endOffset: 1 }));
    see([...box.querySelectorAll("*")]);
    see([box.childNodes, box.getElementsByTagName("p"), box.getElementsByClassName("a"), box.attributes, box.closest("body")]);
    see([p.getClientRects(), p.getBoundingClientRect(), p.cloneNode(true), p.compareDocumentPosition(box), p.contains(null), p.isEqualNode(p), p.isSameNode(p), p.lookupPrefix(""), p.lookupNamespaceURI(null), p.getRootNode(), p.hasChildNodes(), p.matches("p"), p.getAttributeNames(), p.getAttributeNode("slot"), p.getAttribute("slot"), p.toggleAttribute("a"), p.hasAttribute("a"), p.insertAdjacentText("beforeend", "x"), p.insertAdjacentElement("beforeend", document.createElement("i")), p.checkVisibility(), p.getHTML?.(), p.computedStyleMap?.(), p.getAnimations(), p.setAttributeNode(document.createAttribute("k"))]);
    see([p.lastChild.splitText?.(0), document.createTextNode("abc").splitText(1), document.createTextNode("abc").substringData(0, 1), document.createComment("a"), document.createCDATASection && null, document.createProcessingInstruction("a", "b")]);
    const host = document.createElement("div");
    see(host.attachShadow({ mode: "open" }));
    host.shadowRoot.innerHTML = "<slot name=x></slot>";
    see(host.shadowRoot.querySelector("slot").assignedNodes());
    see(host.shadowRoot.querySelector("slot").assignedElements());
    see([document.adoptNode(host), document.importNode(p, true), document.elementFromPoint(1, 1), document.elementsFromPoint(1, 1), document.caretPositionFromPoint?.(5, 5), document.createEvent("Event"), document.hasFocus(), document.getElementsByName("f"), document.getElementById("x"), document.implementation.createHTMLDocument("a"), document.implementation.createDocument(null, "a"), document.implementation.createDocumentType("a", "b", "c"), document.implementation.hasFeature(), document.createAttributeNS("a", "b:c"), document.execCommand?.("copy"), document.queryCommandState?.("bold"), document.queryCommandValue?.("bold"), document.queryCommandSupported?.("bold")]);
    see(document.startViewTransition?.(() => {}));
  },
  async forms(see) {
    const form = document.forms[0];
    const input = form.querySelector("input");
    see([form.elements, form.elements.r, form.elements.namedItem("a"), input.validity, input.labels, form.checkValidity(), form.reportValidity(), input.checkValidity(), input.setCustomValidity("x"), new FormData(form), input.files, form.querySelector("[type=file]").files]);
    input.setSelectionRange(0, 1);
    input.setRangeText("z");
    const data = new FormData(form);
    data.append("f", new Blob(["a"]), "n");
    see([data.get("f"), data.getAll("f"), data.has("a"), data.entries().next().value]);
    const select = form.querySelector("select");
    see([select.options, select.selectedOptions, select.item(0), select.namedItem("x"), select.options.item(0)]);
    const number = document.createElement("input");
    number.type = "number";
    number.value = 3;
    number.stepUp();
    see(number);
    const date = document.createElement("input");
    date.type = "date";
    date.value = "2020-01-02";
    see(date);
    const table = document.querySelector("table");
    see([table.rows, table.tBodies, table.insertRow(), table.rows[0].insertCell(), table.createTBody(), table.createCaption(), table.createTHead(), table.createTFoot(), table.rows[0].cells, table.tHead.insertRow()]);
    const progress = document.createElement("progress");
    see(progress);
    const dialog = document.createElement("dialog");
    document.body.append(dialog);
    dialog.show();
    dialog.close("v");
    see(dialog);
  },
  async styles(see) {
    const sheet = document.createElement("style");
    sheet.textContent = `@import url("data:text/css,"); @namespace a "b"; @media (min-width: 1px) { p { color: red; & b { color: blue } } } @font-face { font-family: X; src: url("data:,") } @supports (display: grid) { i { top: 0 } } @keyframes k { from { left: 0 } to { left: 1px } } @page { margin: 1cm } @layer a, b; @layer c { u { top: 0 } } @container (min-width: 1px) { s { top: 0 } } @property --x { syntax: "<length>"; inherits: false; initial-value: 0px } @counter-style z { system: cyclic; symbols: "a"; suffix: " " } @scope (p) { q { top: 0 } } @starting-style { q { top: 0 } } @view-transition { navigation: auto } @font-palette-values --p { font-family: X } @font-feature-values X { @styleset { a: 1 } } @position-try --t { top: 1px } p { color: green; width: calc(1px + 2%) } #anim { animation: k 5s; transition: left 1s } `;
    await new Promise((loaded) => ((sheet.onload = loaded), document.head.append(sheet)));
    see([...sheet.sheet.cssRules]);
    for (const rule of sheet.sheet.cssRules) if (rule.cssRules) see([...rule.cssRules]);
    see([document.styleSheets, sheet.sheet, sheet.sheet.insertRule("a { top: 0 }", sheet.sheet.cssRules.length), sheet.sheet.media, sheet.sheet.cssRules]);
    const made = new CSSStyleSheet();
    see(await made.replace("p { top: 0 }"));
    made.replaceSync("p { top: 0 }");
    const p = document.querySelector("p");
    p.style.color = "red";
    see([getComputedStyle(p), p.style, p.style.getPropertyValue("color"), p.style.getPropertyPriority("color"), p.style.removeProperty("color"), p.style.item(0)]);
    see([matchMedia("(min-width: 1px)"), CSS.supports("display", "grid"), CSS.supports("(display: grid)"), CSS.escape("a b"), CSS.highlights]);
    p.style.width = "calc(1px + 2%)";
    p.style.transform = "rotate(1deg) translate(1px, 2px) scale(2) skew(1deg)";
    if (p.attributeStyleMap) {
      const map = p.computedStyleMap();
      see([map, p.attributeStyleMap, map.get("color"), map.get("width"), map.get("transform"), map.get("display"), map.getAll("width"), map.has("color"), CSS.px(1), CSS.px(1).to("cm"), CSS.px(1).add(CSS.percent(2)), CSS.px(1).mul(2), CSS.px(1).toSum("px"), CSS.px(1).type(), CSSStyleValue.parse("width", "1px"), CSSStyleValue.parseAll("width", "1px"), CSSNumericValue.parse("1px")]);
      for (const name of ["width", "transform", "color", "display"]) see(p.attributeStyleMap.get(name));
    }
    see([document.fonts, document.fonts.check("1px serif"), await document.fonts.ready, await document.fonts.load("1px serif")]);
    const face = new FontFace("Y", "local(Arial)");
    see(face);
    if (globalThis.Highlight) {
      const highlight = new Highlight(new Range());
      CSS.highlights.set("h", highlight);
      see([highlight, CSS.highlights.get("h"), highlight.size, highlight.has(new Range())]);
    }
  },
  async animations(see) {
    const box = document.createElement("div");
    box.id = "anim";
    document.body.append(box);
    box.offsetWidth;
    see(box.getAnimations());
    box.style.left = "9px";
    const animation = box.animate([{ opacity: 0 }, { opacity: 1 }], { duration: 1000, iterations: 2 });
    see([animation, animation.effect, animation.effect.getTiming(), animation.effect.getComputedTiming(), animation.effect.getKeyframes(), animation.timeline, document.getAnimations(), animation.ready]);
    await animation.ready;
    see(animation);
    animation.pause();
    animation.reverse();
    animation.finish();
    see(await animation.finished);
    if (globalThis.ScrollTimeline) see([new ScrollTimeline({ source: document.documentElement }), new ViewTimeline({ subject: box })]);
  },
  async events(see) {
    const box = document.createElement("button");
    document.body.append(box);
    const names = "click pointerdown keydown focus input wheel copy drop toggle animationstart transitionend submit".split(" ");
    for (const name of names) box.addEventListener(name, see);
    box.click();
    box.focus();
    box.blur();
    const events = { UIEvent: {}, MouseEvent: { relatedTarget: box }, PointerEvent: {}, WheelEvent: {}, KeyboardEvent: { key: "a" }, FocusEvent: {}, InputEvent: { data: "a" }, CompositionEvent: {}, CustomEvent: { detail: 1 }, DragEvent: { dataTransfer: new DataTransfer() }, ClipboardEvent: { clipboardData: new DataTransfer() }, ProgressEvent: {}, MessageEvent: { data: 1 }, StorageEvent: {}, HashChangeEvent: {}, PopStateEvent: {}, ErrorEvent: {}, SubmitEvent: { submitter: box }, FormDataEvent: { formData: new FormData() }, AnimationEvent: {}, TransitionEvent: {}, TouchEvent: {}, CloseEvent: {}, ToggleEvent: {}, BeforeUnloadEvent: {}, SecurityPolicyViolationEvent: {}, PageTransitionEvent: {}, TrackEvent: {}, DeviceMotionEvent: {}, DeviceOrientationEvent: {}, GamepadEvent: { gamepad: undefined }, MediaQueryListEvent: {}, PromiseRejectionEvent: { promise: Promise.resolve() } };
    for (const [name, options] of Object.entries(events)) {
      if (!globalThis[name]) continue;
      try {
        const event = new globalThis[name]("x", options);
        see(event);
        see([event.composedPath(), event.getModifierState?.("Alt"), event.getTargetRanges?.(), event.getCoalescedEvents?.(), event.getPredictedEvents?.()]);
      } catch {}
    }
    const data = new DataTransfer();
    data.setData("text/plain", "a");
    data.items.add("b", "text/html");
    data.items.add(new File(["a"], "f"));
    see([data, data.items, data.items[0], data.items[2], data.items[2]?.getAsFile(), data.files, data.getData("text/plain"), data.types, data.items[2]?.webkitGetAsEntry?.()]);
    const stop = new AbortController();
    see([stop.signal, AbortSignal.abort(), AbortSignal.timeout(5), AbortSignal.any([stop.signal])]);
    stop.abort();
  },
  async observers(see) {
    const box = document.createElement("div");
    document.body.append(box);
    await new Promise((done) => {
      const all = [];
      const got = (list, by) => (see([list, by]), all.push(1) === 3 && done());
      const changes = new MutationObserver(got);
      changes.observe(box, { childList: true, attributes: true, characterData: true, subtree: true });
      box.append("a");
      see(changes.takeRecords());
      box.id = "q";
      const seen = new IntersectionObserver(got);
      seen.observe(box);
      see([seen, seen.takeRecords()]);
      new ResizeObserver(got).observe(box);
    });
    const kinds = PerformanceObserver.supportedEntryTypes;
    see(new PerformanceObserver(see));
    const watch = new PerformanceObserver((list, by) => see([list, by, list.getEntries(), list.getEntriesByType("mark"), list.getEntriesByName("a")]));
    watch.observe({ entryTypes: kinds.filter((k) => /mark|measure|resource/.test(k)) });
    see([performance.mark("a"), performance.measure("m", "a"), performance.now(), performance.getEntries(), performance.getEntriesByType("navigation"), performance.getEntriesByName("a"), performance.toJSON(), performance.memory]);
    await new Promise((r) => setTimeout(r, 50));
  },
  async data(see) {
    const url = new URL("https://a:b@example.com:8/p?q=1#h");
    see([url, url.searchParams, URL.canParse("a"), URL.parse?.("https://a"), url.toJSON(), url.toString(), url.searchParams.get("q"), url.searchParams.getAll("q"), url.searchParams.has("q"), URL.createObjectURL(new Blob(["a"]))]);
    if (globalThis.URLPattern) see([new URLPattern({ pathname: "/:id" }), new URLPattern({ pathname: "/:id" }).exec("https://a/b"), new URLPattern({ pathname: "/:id" }).test("https://a/b")]);
    const blob = new File(["abc"], "n.txt", { type: "text/plain" });
    see([blob, blob.slice(0, 1), blob.stream(), await blob.text(), await blob.arrayBuffer()]);
    const reader = new FileReader();
    await new Promise((done) => {
      reader.onload = (e) => (see([e, reader]), done());
      reader.readAsDataURL(blob);
    });
    const request = new Request("/x", { method: "POST", body: "a", headers: { a: "b" } });
    see([request, request.clone(), request.headers, request.headers.get("a"), request.headers.has("a"), request.headers.getSetCookie?.()]);
    see([await request.clone().text(), await request.clone().blob(), await request.clone().arrayBuffer(), await request.bytes?.()]);
    const answer = await fetch("/data");
    see([answer, answer.clone(), answer.body, Response.error(), Response.json({ a: 1 }), Response.redirect("/a")]);
    const read = answer.body.getReader();
    see([read, await read.read(), read.closed]);
    see(await new Response("a=1", { headers: { "content-type": "application/x-www-form-urlencoded" } }).formData());
    see([new TextEncoder().encode("a"), new TextEncoder().encodeInto("a", new Uint8Array(4)), new TextDecoder().decode(new Uint8Array(1)), new TextDecoder(), new TextEncoder()]);
    const xhr = new XMLHttpRequest();
    await new Promise((done) => {
      xhr.onload = (e) => (see([e, xhr, xhr.upload, xhr.getResponseHeader("a"), xhr.getAllResponseHeaders()]), done());
      xhr.open("GET", "/");
      xhr.responseType = "document";
      xhr.send();
    });
    const channel = new MessageChannel();
    see(channel);
    await new Promise((done) => {
      channel.port1.onmessage = (e) => (see(e), done());
      channel.port2.postMessage({ a: 1 });
    });
    const cast = new BroadcastChannel("a");
    see(cast);
    see([structuredClone({ a: 1 }), btoa("a"), atob("YQ=="), crypto.randomUUID(), crypto.getRandomValues(new Uint8Array(2)), crypto.subtle, isSecureContext]);
    const socket = new WebSocket(location.href.replace("http", "ws"));
    see(socket);
    socket.onclose = see;
    socket.onerror = see;
    const source = new EventSource("/data");
    see(source);
    source.close();
    see([new DOMParser().parseFromString("<a/>", "text/xml"), new XMLSerializer().serializeToString(document.body), document.evaluate("//p", document), document.createExpression("//p"), document.createExpression("//p").evaluate(document), document.evaluate("count(//p)", document).numberValue]);
    const x = document.evaluate("//p", document, null, 7);
    see([x.snapshotItem(0), x.snapshotLength]);
    await new Promise((r) => setTimeout(r, 100));
  },
  async crypto(see) {
    const key = await crypto.subtle.generateKey({ name: "AES-GCM", length: 128 }, true, ["encrypt", "decrypt"]);
    see([key, await crypto.subtle.exportKey("jwk", key), await crypto.subtle.exportKey("raw", key), await crypto.subtle.digest("SHA-1", new Uint8Array(1))]);
    const pair = await crypto.subtle.generateKey({ name: "ECDSA", namedCurve: "P-256" }, true, ["sign", "verify"]);
    const signed = await crypto.subtle.sign({ name: "ECDSA", hash: "SHA-256" }, pair.privateKey, new Uint8Array(1));
    see([pair, signed, await crypto.subtle.verify({ name: "ECDSA", hash: "SHA-256" }, pair.publicKey, signed, new Uint8Array(1))]);
  },
  async storage(see) {
    localStorage.setItem("a", "b");
    see([localStorage, localStorage.getItem("a"), localStorage.key(0), sessionStorage]);
    if (navigator.storage) see([navigator.storage, await navigator.storage.estimate(), await navigator.storage.persisted()]);
    if (navigator.storage?.getDirectory) {
      const root = await navigator.storage.getDirectory();
      const file = await root.getFileHandle("f", { create: true });
      see([root, file, await file.getFile(), await root.getDirectoryHandle("d", { create: true }), await file.isSameEntry(file), await root.resolve(file)]);
      const out = await file.createWritable?.();
      if (out) (await out.write("abc"), await out.close(), see(out));
    }
    if (globalThis.cookieStore) {
      await cookieStore.set("k", "v");
      see([cookieStore, await cookieStore.get("k"), await cookieStore.getAll()]);
    }
    if (globalThis.caches) {
      const cache = await caches.open("c");
      await cache.put("/a", new Response("b"));
      see([caches, cache, await cache.match("/a"), await cache.matchAll(), await cache.keys(), await caches.has("c"), await caches.keys(), await caches.match("/a"), await cache.delete("/a"), await caches.delete("c")]);
    }
    if (navigator.locks) await navigator.locks.request("l", async (lock) => (see([lock, navigator.locks, await navigator.locks.query()]), 1));
  },
  async database(see) {
    const open = indexedDB.open("d", 1);
    see([indexedDB, open, indexedDB.cmp(1, 2)]);
    const db = await new Promise((done, no) => {
      open.onupgradeneeded = (e) => {
        const store = open.result.createObjectStore("s", { keyPath: "id", autoIncrement: true });
        see([e, store, store.createIndex("i", "name"), store.indexNames, open.transaction]);
      };
      open.onsuccess = () => done(open.result);
      open.onerror = no;
    });
    const of = (request) => new Promise((done, no) => ((request.onsuccess = () => (see(request), done(request.result))), (request.onerror = no)));
    const change = db.transaction("s", "readwrite");
    const store = change.objectStore("s");
    see([db, change, store, store.index("i")]);
    await of(store.add({ name: "a" }));
    await of(store.put({ name: "b" }));
    see([await of(store.get(1)), await of(store.getAll()), await of(store.count()), await of(store.getKey(1)), await of(store.getAllKeys())]);
    see([IDBKeyRange.only(1), IDBKeyRange.bound(1, 2), IDBKeyRange.lowerBound(1), IDBKeyRange.upperBound(1), IDBKeyRange.only(1).includes(1)]);
    const cursor = await of(store.openCursor());
    see([cursor, cursor.value, cursor.update({ id: 1, name: "z" })]);
    see(await of(store.index("i").openKeyCursor()));
    see([await of(store.index("i").get("b")), await of(store.index("i").getAll()), await of(store.index("i").count())]);
    await new Promise((done) => ((change.oncomplete = done), change.commit()));
    see(await indexedDB.databases?.());
    db.close();
    await of(indexedDB.deleteDatabase("d"));
  },
  async streams(see) {
    const made = new ReadableStream({ start: (c) => (see(c), c.enqueue("a"), c.close()) });
    see([made, ...made.tee()]);
    const bytes = new ReadableStream({ type: "bytes", pull: (c) => (see([c, c.byobRequest]), c.enqueue(new Uint8Array(1)), c.close()) });
    const reader = bytes.getReader({ mode: "byob" });
    see([reader, await reader.read(new Uint8Array(4))]);
    const change = new TransformStream({ transform: (v, c) => (see(c), c.enqueue(v)) });
    const writer = change.writable.getWriter();
    see([change, writer, change.readable, change.writable]);
    writer.write("a");
    see(await change.readable.getReader().read());
    const out = new WritableStream({ start: (c) => see(c), write() {} });
    see([out, out.getWriter()]);
    if (globalThis.CompressionStream) see([new CompressionStream("gzip"), new DecompressionStream("gzip")]);
    see([new TextDecoderStream(), new TextEncoderStream(), new CountQueuingStrategy({ highWaterMark: 1 }), new ByteLengthQueuingStrategy({ highWaterMark: 1 })]);
  },
  async canvas(see) {
    const canvas = document.createElement("canvas");
    const c = canvas.getContext("2d");
    c.beginPath();
    c.rect(0, 0, 5, 5);
    const path = new Path2D("M0 0");
    see([canvas, c, c.createLinearGradient(0, 0, 1, 1), c.createRadialGradient(0, 0, 1, 1, 1, 1), c.createConicGradient?.(0, 0, 0), c.createPattern(canvas, "repeat"), c.measureText("abc"), c.getImageData(0, 0, 1, 1), c.createImageData(1, 1), c.getTransform(), c.getLineDash(), c.isPointInPath(1, 1), c.isPointInStroke(1, 1), path, c.getContextAttributes?.(), canvas.toDataURL(), c.isContextLost?.()]);
    see(await new Promise((r) => canvas.toBlob(r)));
    const bitmap = await createImageBitmap(canvas);
    see(bitmap);
    const off = new OffscreenCanvas(2, 2);
    see([off, off.getContext("2d"), await off.convertToBlob(), off.transferToImageBitmap(), document.createElement("canvas").getContext("bitmaprenderer")]);
    see(canvas.captureStream?.());
    see(document.createElement("canvas").transferControlToOffscreen());
    see([new DOMMatrix(), DOMMatrix.fromMatrix(), new DOMMatrix().translate(1).inverse(), new DOMMatrix().transformPoint({ x: 1 }), new DOMPoint(1).matrixTransform({}), new DOMRect(), DOMRect.fromRect(), DOMQuad.fromRect({}), DOMQuad.fromRect({}).getBounds(), new DOMMatrix().toFloat32Array(), new DOMMatrix().toFloat64Array(), new DOMMatrixReadOnly(), new DOMPointReadOnly(), new DOMRectReadOnly(), new DOMRect().toJSON()]);
  },
  async webgl(see) {
    for (const kind of ["webgl", "webgl2"]) {
      const gl = document.createElement("canvas").getContext(kind);
      if (!gl) throw new Error(`no ${kind}`);
      const shader = (type, text) => {
        const s = gl.createShader(type);
        gl.shaderSource(s, text);
        gl.compileShader(s);
        see([s, gl.getShaderParameter(s, gl.COMPILE_STATUS), gl.getShaderInfoLog(s), gl.getShaderSource(s), gl.getShaderPrecisionFormat(type, gl.HIGH_FLOAT)]);
        return s;
      };
      const program = gl.createProgram();
      gl.attachShader(program, shader(gl.VERTEX_SHADER, "attribute vec4 p; uniform float u; void main() { gl_Position = p * u; }"));
      gl.attachShader(program, shader(gl.FRAGMENT_SHADER, "void main() { gl_FragColor = vec4(1.0); }"));
      gl.linkProgram(program);
      gl.useProgram(program);
      see([gl, program, gl.getProgramParameter(program, gl.LINK_STATUS), gl.getProgramInfoLog(program), gl.getAttachedShaders(program), gl.getActiveAttrib(program, 0), gl.getActiveUniform(program, 0), gl.getAttribLocation(program, "p"), gl.getUniformLocation(program, "u"), gl.getUniform(program, gl.getUniformLocation(program, "u")), gl.getVertexAttrib(0, gl.VERTEX_ATTRIB_ARRAY_SIZE), gl.getVertexAttribOffset(0, gl.VERTEX_ATTRIB_ARRAY_POINTER)]);
      see([gl.createBuffer(), gl.createTexture(), gl.createFramebuffer(), gl.createRenderbuffer(), gl.checkFramebufferStatus(gl.FRAMEBUFFER), gl.getContextAttributes(), gl.getError(), gl.getParameter(gl.VERSION), gl.getSupportedExtensions(), gl.isEnabled(gl.BLEND), gl.isContextLost(), gl.isProgram(program), gl.isBuffer(null), gl.isTexture(null), gl.isShader(null), gl.isFramebuffer(null), gl.isRenderbuffer(null)]);
      for (const name of gl.getSupportedExtensions()) see(gl.getExtension(name));
      if (kind === "webgl2") {
        const sync = gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0);
        const vertices = gl.createVertexArray();
        see([sync, gl.createQuery(), gl.createSampler(), gl.createTransformFeedback(), vertices, gl.clientWaitSync(sync, 0, 0), gl.getSyncParameter(sync, gl.SYNC_STATUS), gl.isVertexArray(vertices), gl.isSync(sync), gl.isQuery(null), gl.isSampler(null), gl.isTransformFeedback(null), gl.getFragDataLocation(program, "x"), gl.getUniformIndices(program, ["u"]), gl.getActiveUniforms(program, [0], gl.UNIFORM_TYPE), gl.getUniformBlockIndex(program, "b"), gl.getInternalformatParameter(gl.RENDERBUFFER, gl.RGBA8, gl.SAMPLES), gl.getQuery(gl.ANY_SAMPLES_PASSED, gl.CURRENT_QUERY)]);
      }
    }
  },
  async sound(see) {
    const audio = new OfflineAudioContext(2, 400, 44100);
    const names = "Analyser BiquadFilter BufferSource ChannelMerger ChannelSplitter ConstantSource Convolver Delay DynamicsCompressor Gain Oscillator Panner ScriptProcessor StereoPanner WaveShaper".split(" ");
    for (const name of names) see(audio[`create${name}`]());
    see([audio, audio.destination, audio.listener, audio.createIIRFilter([1], [1]), audio.createBuffer(1, 10, 44100), audio.createPeriodicWave([0, 1], [0, 0]), audio.audioWorklet]);
    const tone = audio.createOscillator();
    see(tone.connect(audio.createGain()));
    see([tone.frequency.setValueAtTime(5, 0), tone.frequency.linearRampToValueAtTime(5, 1), tone.frequency.exponentialRampToValueAtTime(5, 1), tone.frequency.setTargetAtTime(1, 1, 1), tone.frequency.cancelScheduledValues(0), tone.frequency.setValueCurveAtTime([1, 2], 2, 1)]);
    tone.connect(audio.destination);
    tone.start();
    see(await audio.startRendering());
    const live = new AudioContext();
    see([live, live.getOutputTimestamp(), live.createMediaStreamDestination(), live.createMediaStreamDestination().stream]);
    const stream = live.createMediaStreamDestination().stream;
    see([live.createMediaStreamSource(stream), stream.getTracks(), stream.getAudioTracks(), stream.getTrackById("x"), stream.clone(), stream.getTracks()[0].getSettings(), stream.getTracks()[0].getCapabilities?.(), stream.getTracks()[0].getConstraints()]);
    see(live.createMediaElementSource(document.createElement("audio")));
    if (globalThis.MediaRecorder?.isTypeSupported("audio/webm")) {
      const recorder = new MediaRecorder(stream);
      recorder.ondataavailable = see;
      recorder.start();
      see([recorder, MediaRecorder.isTypeSupported("a")]);
    }
  },
  async media(see) {
    const video = document.createElement("video");
    const track = video.addTextTrack("captions", "a", "en");
    const cue = new VTTCue(0, 1, "<b>a</b>");
    track.mode = "showing";
    track.addCue(cue);
    see([video, track, cue, cue.getCueAsHTML(), track.cues, track.cues.getCueById("a"), track.activeCues, video.textTracks, video.textTracks.getTrackById("x"), video.canPlayType("video/mp4"), video.buffered, video.played, video.seekable, video.getVideoPlaybackQuality?.(), globalThis.VTTRegion && new VTTRegion()]);
    video.src = "/none";
    await new Promise((r) => (video.onerror = r));
    see(video.error);
    if (globalThis.MediaSource) {
      const source = new MediaSource();
      video.src = URL.createObjectURL(source);
      await new Promise((r) => (source.onsourceopen = r));
      see([source, MediaSource.isTypeSupported("a"), source.sourceBuffers, source.addSourceBuffer("video/webm; codecs=vp8")]);
    }
    if (navigator.mediaDevices) see([navigator.mediaDevices, await navigator.mediaDevices.enumerateDevices(), navigator.mediaDevices.getSupportedConstraints()]);
    if (navigator.mediaSession) {
      navigator.mediaSession.metadata = new MediaMetadata({ title: "a", artwork: [{ src: "/a" }] });
      see([navigator.mediaSession, navigator.mediaSession.metadata]);
    }
    if (navigator.mediaCapabilities) see(await navigator.mediaCapabilities.decodingInfo({ type: "file", audio: { contentType: "audio/webm; codecs=opus" } }));
  },
  async codecs(see) {
    const frame = new VideoFrame(new Uint8Array(16), { format: "RGBA", codedWidth: 2, codedHeight: 2, timestamp: 0 });
    see([frame, frame.colorSpace, frame.codedRect, frame.allocationSize(), await frame.copyTo(new Uint8Array(16)), frame.clone()]);
    const encoder = new VideoEncoder({ output: (chunk, about) => see([chunk, about]), error: see });
    const config = { codec: "vp8", width: 2, height: 2 };
    see([encoder, await VideoEncoder.isConfigSupported(config), await VideoDecoder.isConfigSupported({ codec: "vp8" })]);
    encoder.configure(config);
    encoder.encode(frame);
    await encoder.flush();
    see([encoder, new VideoDecoder({ output: see, error: see }), new EncodedVideoChunk({ type: "key", timestamp: 0, data: new Uint8Array(1) })]);
    if (!globalThis.AudioData) return;
    const data = new AudioData({ format: "f32", sampleRate: 8000, numberOfFrames: 2, numberOfChannels: 1, timestamp: 0, data: new Float32Array(2) });
    see([data, data.allocationSize({ planeIndex: 0 }), new AudioDecoder({ output: see, error: see }), new AudioEncoder({ output: see, error: see }), new EncodedAudioChunk({ type: "key", timestamp: 0, data: new Uint8Array(1) })]);
    if (globalThis.ImageDecoder) {
      const image = new ImageDecoder({ type: "image/gif", data: Uint8Array.from(atob("R0lGODlhAQABAIAAAAAAAP///ywAAAAAAQABAAACAUwAOw=="), (c) => c.charCodeAt(0)) });
      await image.tracks.ready;
      see([image, image.tracks, image.tracks[0], await image.decode()]);
    }
  },
  async pictures(see) {
    const box = document.createElement("div");
    document.body.append(box);
    box.innerHTML = `<svg viewBox="0 0 9 9" width=9 height=9><g transform="rotate(5)"><path d="M0 0L5 5"/><text x="1 2">abc</text><polygon points="0,0 1,1"/><rect width=3 height=3 /></g><animate id=an attributeName=x dur=1s /></svg>`;
    const svg = box.querySelector("svg");
    const [path, text, polygon, rect] = ["path", "text", "polygon", "rect"].map((n) => svg.querySelector(n));
    see([svg, path.getTotalLength(), path.getPointAtLength(1), path.getBBox(), path.getCTM(), path.getScreenCTM(), text.getNumberOfChars(), text.getComputedTextLength(), text.getSubStringLength(0, 1), text.getStartPositionOfChar(0), text.getExtentOfChar(0), text.getRotationOfChar(0), text.getCharNumAtPosition({ x: 0, y: 0 }), text.x.baseVal, text.x.baseVal.getItem(0), polygon.points, polygon.points.getItem(0), rect.width.baseVal, svg.querySelector("g").transform.baseVal.getItem(0), svg.querySelector("g").transform.baseVal.consolidate(), rect.isPointInFill?.({ x: 1, y: 1 })]);
    see([svg.createSVGNumber(), svg.createSVGLength(), svg.createSVGAngle(), svg.createSVGPoint(), svg.createSVGMatrix(), svg.createSVGRect(), svg.createSVGTransform(), svg.createSVGTransformFromMatrix(svg.createSVGMatrix()), svg.getElementById("x"), svg.getIntersectionList?.(svg.createSVGRect(), null), svg.suspendRedraw(1), svg.animationsPaused(), svg.getCurrentTime()]);
    const animate = svg.querySelector("animate");
    see([animate, animate.getSimpleDuration()]);
  },
  async code(see) {
    const bytes = new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0, 1, 4, 1, 96, 0, 0, 3, 2, 1, 0, 7, 5, 1, 1, 102, 0, 0, 10, 4, 1, 2, 0, 11]);
    const module = await WebAssembly.compile(bytes);
    see([module, WebAssembly.Module.exports(module), WebAssembly.Module.imports(module), WebAssembly.Module.customSections(module, "a"), await WebAssembly.instantiate(module), await WebAssembly.instantiate(bytes), WebAssembly.validate(bytes), new WebAssembly.Memory({ initial: 1 }), new WebAssembly.Table({ initial: 1, element: "anyfunc" }), new WebAssembly.Global({ value: "i32", mutable: true }, 5)]);
    if (WebAssembly.Tag) {
      const tag = new WebAssembly.Tag({ parameters: ["i32"] });
      see([tag, new WebAssembly.Exception(tag, [1]), new WebAssembly.Exception(tag, [1]).getArg(tag, 0), new WebAssembly.Exception(tag, [1]).is(tag)]);
    }
  },
  async calls(see) {
    if (!globalThis.RTCPeerConnection) return;
    const [a, b] = [new RTCPeerConnection(), new RTCPeerConnection()];
    a.onicecandidate = (e) => (see(e), b.addIceCandidate(e.candidate).catch(() => {}));
    b.onicecandidate = (e) => (see(e), a.addIceCandidate(e.candidate).catch(() => {}));
    const channel = a.createDataChannel("c");
    see([a, channel, a.addTransceiver("audio"), a.getSenders(), a.getReceivers(), a.getTransceivers(), a.getConfiguration()]);
    b.ondatachannel = see;
    const offer = await a.createOffer();
    await a.setLocalDescription(offer);
    await b.setRemoteDescription(offer);
    const answer = await b.createAnswer();
    await b.setLocalDescription(answer);
    await a.setRemoteDescription(answer);
    see([offer, a.localDescription, a.sctp, a.getSenders()[0]?.dtmf, a.getSenders()[0]?.getParameters(), await a.getStats(), a.getTransceivers()[0], await RTCPeerConnection.generateCertificate({ name: "ECDSA", namedCurve: "P-256" }), RTCRtpReceiver.getCapabilities("audio"), RTCRtpSender.getCapabilities("audio")]);
    await new Promise((r) => setTimeout(r, 300));
    see([a, a.sctp?.transport, a.sctp?.transport?.iceTransport]);
    a.close();
    b.close();
  },
  async workers(see) {
    const code = URL.createObjectURL(new Blob(["onmessage = (e) => postMessage(e.data)"], { type: "text/javascript" }));
    const worker = new Worker(code);
    see(worker);
    await new Promise((done) => {
      worker.onmessage = (e) => (see(e), done());
      worker.postMessage(1);
    });
    worker.terminate();
    if (globalThis.SharedWorker) see(new SharedWorker(code));
    if (navigator.serviceWorker) see([navigator.serviceWorker, await navigator.serviceWorker.getRegistrations(), await navigator.serviceWorker.getRegistration()]);
    see(globalThis.Notification?.permission);
    see(await navigator.permissions?.query({ name: "geolocation" }));
    see([navigator.clipboard, navigator.geolocation, navigator.credentials, navigator.wakeLock, navigator.getGamepads?.(), navigator.plugins, navigator.mimeTypes, navigator.userActivation]);
    see(navigator.sendBeacon?.("/data", "a"));
    if (globalThis.trustedTypes) {
      const policy = trustedTypes.createPolicy("p", { createHTML: (s) => s, createScript: (s) => s, createScriptURL: (s) => s });
      see([trustedTypes, policy, policy.createHTML("a"), policy.createScript("a"), policy.createScriptURL("a"), trustedTypes.isHTML("a"), trustedTypes.getAttributeType("script", "src"), trustedTypes.getPropertyType("script", "src"), trustedTypes.emptyHTML, trustedTypes.emptyScript, trustedTypes.defaultPolicy]);
    }
  },
  async history(see) {
    history.pushState({ a: 1 }, "", "#a");
    see([history, history.state, location, location.ancestorOrigins]);
    if (globalThis.navigation) see([navigation, navigation.entries(), navigation.currentEntry, navigation.currentEntry.getState(), navigation.transition]);
    see([customElements, customElements.define("x-a", class extends HTMLElement {}), customElements.get("x-a"), await customElements.whenDefined("x-a"), customElements.getName?.(HTMLElement)]);
    class Y extends HTMLElement {
      static formAssociated = true;
      constructor() {
        super();
        const inside = this.attachInternals();
        see([inside, inside.states, inside.setFormValue("a")]);
      }
    }
    customElements.define("x-y", Y);
    see(new Y());
    see([requestAnimationFrame(() => {}), setTimeout(() => {}), setInterval(() => {}, 1e6), globalThis.requestIdleCallback?.((d) => see([d, d.timeRemaining()])), queueMicrotask(() => {})]);
    see(globalThis.speechSynthesis?.getVoices());
    see([globalThis.scheduler, await globalThis.scheduler?.postTask?.(() => 1)]);
    await new Promise((r) => setTimeout(r, 60));
  },
});
