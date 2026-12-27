// What the definitions don't say, or say in a way that's no use here. Everything else about
// `browser` is worked out from them (generate.mjs).

// Members whose names the rule (`snake`, in generate.mjs) would spell badly.
export const NAMES = {
  createTBody: "create_tbody",
  createTFoot: "create_tfoot",
  createTHead: "create_thead",
  deleteTFoot: "delete_tfoot",
  deleteTHead: "delete_thead",
  getBBox: "get_bbox",
  isNaN: "is_nan",
  kHz: "khz",
  sdpMLineIndex: "sdp_mline_index",
  tBodies: "tbodies",
  tFoot: "tfoot",
  tHead: "thead",
};

// Types that are more exact than the definitions', by `Type.member`: of a property, or of what
// a method gives.
export const TYPES = {
  // Only a document has no text.
  "Element.textContent": "string",
  "Document.createElement": "ElementOf<local_name>",
  // (Numbers only for a program that asks for those, and there they're the numbers' bytes.)
  "ImageData.data": "Uint8ClampedArray",
  // The promises are new, and few browsers give them.
  ...Object.fromEntries(
    ["Element", "Window"].flatMap((type) =>
      ["scroll", "scrollBy", "scrollTo", "scrollIntoView"].map((js) => [`${type}.${js}`, "nothing"]),
    ),
  ),
};

// Members of a type that the definitions give to one it inherits from, to be told apart there:
// a copy of `[type, member]`, with its type from `TYPES`.
export const AGAIN = {
  Element: [["Node", "textContent"]],
  // Events in the page itself: see `eventInPage`.
  Node: [["EventTarget", "addEventListener"], ["EventTarget", "removeEventListener"]],
  Window: [["EventTarget", "addEventListener"], ["EventTarget", "removeEventListener"]],
};

// Parameters that are functions, whose types depend on another parameter.
export const HANDLERS = {
  "EventTarget.addEventListener": { callback: "f(EventOf<type>)" },
  "EventTarget.removeEventListener": { callback: "f(EventOf<type>)" },
  "Node.addEventListener": { callback: "f(PageEventOf<type>)" },
  "Node.removeEventListener": { callback: "f(PageEventOf<type>)" },
  "Window.addEventListener": { callback: "f(PageEventOf<type>)" },
  "Window.removeEventListener": { callback: "f(PageEventOf<type>)" },
};

// The event each of these names is of in the page itself, where the definitions differ from what
// browsers send: a checkbox's `input` isn't an `InputEvent`.
export const EVENTS = { blur: "FocusEvent", focus: "FocusEvent", input: "Event" };

// What a method writes to, of what it's given: arrays can't change here, so it gives that one.
export const FILLS = {
  "AnalyserNode.getByteFrequencyData": ["array"],
  "AnalyserNode.getByteTimeDomainData": ["array"],
  "AnalyserNode.getFloatFrequencyData": ["array"],
  "AnalyserNode.getFloatTimeDomainData": ["array"],
  "AudioBuffer.copyFromChannel": ["destination"],
  "Crypto.getRandomValues": ["array"],
  "WebGLRenderingContext.readPixels": ["pixels"],
  "WebGL2RenderingContext.readPixels": ["pixels", "dstData"],
  "WebGL2RenderingContext.getBufferSubData": ["dstBuffer"],
};

// Members that aren't declared though they could be, and why. The page lists them.
export const LEFT_OUT = {
  // They write to what they're given, but to several, or once a promise has come.
  "AudioData.copyTo": "fills",
  "BiquadFilterNode.getFrequencyResponse": "fills",
  "EncodedAudioChunk.copyTo": "fills",
  "EncodedVideoChunk.copyTo": "fills",
  "IIRFilterNode.getFrequencyResponse": "fills",
  "TextEncoder.encodeInto": "fills",
  "VideoFrame.copyTo": "fills",
};
