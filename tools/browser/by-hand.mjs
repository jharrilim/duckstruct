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
  "HTMLCanvasElement.getContext": "Option<ContextOf<context_id>>",
  "OffscreenCanvas.getContext": "Option<OffscreenContextOf<context_id>>",
  "WebGLRenderingContext.getExtension": "Option<ExtensionOf<name>>",
  "WebGL2RenderingContext.getExtension": "Option<ExtensionOf<name>>",
  // (Numbers only for a program that asks for those, and there they're the numbers' bytes.)
  "ImageData.data": "Uint8ClampedArray",
  // There's none until it's opened, or begun.
  "DocumentPictureInPicture.window": "Option<Window>",
  "RTCIceTransport.role": "Option<RTCIceRole>",
  // The promises are new, and few browsers give them.
  ...Object.fromEntries(
    ["Element", "Window"].flatMap((type) =>
      ["scroll", "scrollBy", "scrollTo", "scrollIntoView"].map((js) => [`${type}.${js}`, "nothing"]),
    ),
  ),
};

// What a canvas is drawn on with, by what it's asked for.
const contexts = {
  bitmaprenderer: "ImageBitmapRenderingContext",
  webgl: "WebGLRenderingContext",
  webgl2: "WebGL2RenderingContext",
  webgpu: "GPUCanvasContext",
};
export const CONTEXTS = {
  ContextOf: { "2d": "CanvasRenderingContext2D", ...contexts },
  OffscreenContextOf: { "2d": "OffscreenCanvasRenderingContext2D", ...contexts },
};

// Methods that give one of several things, by what they're given: a line for each.
export const LINES = {
  "CustomElementRegistry.define": [
    'f define(self, name: string, element: ElementClass, options?: ElementDefinitionOptions) = "!define"',
  ],
  "AudioWorkletGlobalScope.registerProcessor": [
    'f register_processor(self, name: string, processor: AudioProcessor) = "!registerProcessor"',
  ],
  "ReadableStream.getReader": [
    'f get_reader(self): ReadableStreamDefaultReader = "getReader"',
    'f get_reader(self, options: ReadableStreamGetReaderOptions): ReadableStreamBYOBReader = "getReader"',
  ],
};

// What a program gives functions for, where the browser takes a class that has them: see
// crates/std/src/js/classes.js. `Kept` is what a `start` gives, which is what the program keeps for each
// one: it's the last thing that the rest are given.
export const CLASSES = `  type Kept = "!kept"
  type ElementClass = {
    start?: f(HTMLElement): Kept
    connected?: f(HTMLElement, Kept)
    disconnected?: f(HTMLElement, Kept)
    moved?: f(HTMLElement, Kept)
    adopted?: f(HTMLElement, Document, Document, Kept)
    attribute_changed?: f(HTMLElement, string, Option<string>, Option<string>, Kept) = "attributeChanged"
    form_associated?: f(HTMLElement, Option<HTMLFormElement>, Kept) = "formAssociated"
    form_disabled?: f(HTMLElement, boolean, Kept) = "formDisabled"
    form_reset?: f(HTMLElement, Kept) = "formReset"
    form_restored?: f(HTMLElement, JsValue, string, Kept) = "formRestored"
    observed?: [string]
    is_form_associated?: boolean = "isFormAssociated"
    disabled_features?: [string] = "disabledFeatures"
  }
  type AudioProcessor = {
    parameters?: [AudioParamDescriptor]
    start?: f(MessagePort, AudioWorkletNodeOptions): Kept
    process: f([[Float32Array]], [[Float32Array]], Map<string, Float32Array>, Kept): AudioProcessed
  }
  type AudioProcessed = {
    outputs?: [[Float32Array]]
    state?: Kept
    done?: boolean
  }`;

// The browser's own objects that are given for options, as they have the same in them: JavaScript
// takes any that does.
export const STAND_FOR = {
  DOMMatrix2DInit: ["DOMMatrixReadOnly"],
  DOMMatrixInit: ["DOMMatrixReadOnly"],
  DOMPointInit: ["DOMPointReadOnly"],
  DOMQuadInit: ["DOMQuad"],
  DOMRectInit: ["DOMRectReadOnly"],
  // (Which can be gone through, as a list of pairs can.)
  HeadersInit: ["Headers"],
  QueuingStrategy: ["CountQueuingStrategy", "ByteLengthQueuingStrategy"],
  ReadableWritablePair: [
    "TransformStream",
    "CompressionStream",
    "DecompressionStream",
    "TextDecoderStream",
    "TextEncoderStream",
  ],
  RTCIceCandidateInit: ["RTCIceCandidate"],
  RTCLocalSessionDescriptionInit: ["RTCSessionDescriptionInit", "RTCSessionDescription"],
  RTCSessionDescriptionInit: ["RTCSessionDescription"],
};

// What browsers leave out of options they give, though the definitions say it's always there.
export const MAYBE = new Set([
  "MediaCapabilitiesDecodingInfo.configuration",
  "MediaCapabilitiesDecodingInfo.keySystemAccess",
  "MediaCapabilitiesEncodingInfo.configuration",
  "RTCRtpHeaderExtensionCapability.direction",
]);

// Options that browsers only give, all of them each time, though the definitions let each be left
// out: that's only how they're written.
export const ALWAYS = new Set([
  "AudioDecoderSupport",
  "AudioEncoderSupport",
  "AudioTimestamp",
  "CryptoKeyPair",
  "IDBDatabaseInfo",
  "LanguageDetectionResult",
  "LockInfo",
  "LockManagerSnapshot",
  "NavigationPreloadState",
  "NavigationResult",
  "ReadableStreamReadResult",
  "StorageEstimate",
  "TextEncoderEncodeIntoResult",
  "URLPatternComponentResult",
  "URLPatternResult",
  "VideoDecoderSupport",
  "VideoEncoderSupport",
]);

// Members of a type that the definitions give to one it inherits from, to be told apart there:
// a copy of `[type, member]`, with its type from `TYPES`.
export const AGAIN = {
  Element: [["Node", "textContent"]],
  // Events in the page itself: see `eventInPage`.
  Node: [["EventTarget", "addEventListener"], ["EventTarget", "removeEventListener"]],
  Window: [["EventTarget", "addEventListener"], ["EventTarget", "removeEventListener"]],
  // A message to one isn't a `MessageEvent`.
  ServiceWorkerGlobalScope: [["EventTarget", "addEventListener"], ["EventTarget", "removeEventListener"]],
};

// Parameters whose types are more exact than the definitions'. A function's may depend on another
// parameter, and what a canvas takes on which context it's asked for.
const contextOptions = {
  options: "CanvasRenderingContext2DSettings | WebGLContextAttributes | ImageBitmapRenderingContextSettings",
};
export const PARAMETERS = {
  "HTMLCanvasElement.getContext": contextOptions,
  "OffscreenCanvas.getContext": contextOptions,
  "EventTarget.addEventListener": { callback: "f(EventOf<type>)" },
  "EventTarget.removeEventListener": { callback: "f(EventOf<type>)" },
  "Node.addEventListener": { callback: "f(PageEventOf<type>)" },
  "Node.removeEventListener": { callback: "f(PageEventOf<type>)" },
  "Window.addEventListener": { callback: "f(PageEventOf<type>)" },
  "Window.removeEventListener": { callback: "f(PageEventOf<type>)" },
  "ServiceWorkerGlobalScope.addEventListener": { callback: "f(ServiceWorkerEventOf<type>)" },
  "ServiceWorkerGlobalScope.removeEventListener": { callback: "f(ServiceWorkerEventOf<type>)" },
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
  // (How much of it that was isn't said: `get_size` is how much there is.)
  "FileSystemSyncAccessHandle.read": ["buffer"],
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
