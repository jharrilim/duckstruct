---
title: Browser APIs
description: How much of each browser API the browser module has, counted.
---

<!-- Written by tools/browser/page.mjs. Don't edit it: see docs/design/browser.md. -->

How much of each API the [`browser`](../browser/) module has. The browsers' own specifications define
9,027 members: properties, methods, constants and constructors, with each CSS property. Every number here is counted.

| | |
| --- | --: |
| Declared, so a program can use them | 8,745 |
| ... though without some of what they can take | 9 |
| In Chromium 159, Firefox 162 and WebKit 60.5 | 5,198 |
| ... and declared | 5,160 |
| Used by a test, in a page | 4,406 |

- **Declared**: a program can use it, and what it's given and gives is checked.
- **In browsers**: a script found it in all three.
- **Tested**: a program in the compiler's tests uses it in a page, and does what's expected.

An API is **Working** once a test uses it, and **Complete** once all of it is declared too, apart from what only a
worker has. **Declared** alone means that nobody has shown it to work yet.

What the rest waits for. One whose name is no word (`block-size`) has another that is:

| | Members | In all three browsers |
| --- | --: | --: |
| a worker | 219 | 0 |
| a name that's no word | 56 | 31 |
| trusted types, to be set | 9 | 9 |
| more than one buffer to write to | 7 | 7 |

## In a browser

219 APIs have something in at least one of the three: 50 complete, 28 working and 141
declared. (WebKit here is WebKitGTK's, the nearest to Safari that runs on Linux. It's built without some of what
Safari has.)

| API | Members | Declared | In browsers | Tested | | Waits for |
| --- | --: | --: | --: | --: | --- | --- |
| [Accelerometer](https://w3c.github.io/accelerometer/) | 6 | 6 | 0 | 0 | Declared |  |
| [Accessible Rich Internet Applications (WAI-ARIA) 1.3](https://w3c.github.io/aria/) | 53 | 53 | 51 | 44 | Working |  |
| [Animation Triggers](https://drafts.csswg.org/animation-triggers-1/) | 13 | 13 | 0 | 0 | Declared |  |
| [Audio Output Devices API](https://w3c.github.io/mediacapture-output/) | 3 | 3 | 0 | 0 | Declared |  |
| [Autoplay Policy Detection](https://w3c.github.io/autoplay/) | 1 | 1 | 0 | 0 | Declared |  |
| [Background Fetch](https://wicg.github.io/background-fetch/) | 26 | 18 | 0 | 0 | Declared | a worker (8) |
| [Badging API](https://w3c.github.io/badging/) | 2 | 2 | 0 | 0 | Declared |  |
| [Battery Status API](https://w3c.github.io/battery/) | 9 | 9 | 0 | 0 | Declared |  |
| [Beacon](https://w3c.github.io/beacon/) | 1 | 1 | 1 | 0 | Declared |  |
| [Capture Handle - Bootstrapping Collaboration when Screensharing](https://w3c.github.io/mediacapture-handle/identity/) | 3 | 3 | 0 | 0 | Declared |  |
| [Captured Surface Control](https://w3c.github.io/mediacapture-surface-control/) | 8 | 8 | 0 | 0 | Declared |  |
| [Clipboard API and events](https://w3c.github.io/clipboard-apis/) | 15 | 15 | 11 | 2 | Complete |  |
| [Compression Standard](https://compression.spec.whatwg.org/) | 2 | 2 | 2 | 2 | Complete |  |
| [Compute Pressure Level 1](https://w3c.github.io/compute-pressure/) | 10 | 10 | 0 | 0 | Declared |  |
| [Console Standard](https://console.spec.whatwg.org/) | 19 | 19 | 19 | 0 | Declared |  |
| [Content Security Policy Level 3](https://w3c.github.io/webappsec-csp/) | 13 | 13 | 13 | 0 | Declared |  |
| [Content Security Policy: Embedded Enforcement](https://w3c.github.io/webappsec-cspee/) | 1 | 1 | 0 | 0 | Declared |  |
| [Cookie Store API Standard](https://cookiestore.spec.whatwg.org/) | 18 | 13 | 9 | 2 | Working | a worker (5) |
| [CPU Performance API](https://wicg.github.io/cpu-performance/) | 1 | 1 | 0 | 0 | Declared |  |
| [Crash Reporting](https://wicg.github.io/crash-reporting/) | 4 | 4 | 0 | 0 | Declared |  |
| [Credential Management Level 1](https://w3c.github.io/webappsec-credential-management/) | 15 | 15 | 0 | 0 | Declared |  |
| [CSS Anchor Positioning Module Level 1](https://drafts.csswg.org/css-anchor-position-1/) | 72 | 41 | 72 | 6 | Complete | a name that's no word (31) |
| [CSS Animations Module Level 1](https://drafts.csswg.org/css-animations-1/) | 18 | 18 | 18 | 18 | Complete |  |
| [CSS Animations Module Level 2](https://drafts.csswg.org/css-animations-2/) | 2 | 2 | 1 | 0 | Declared |  |
| [CSS Box Sizing Module Level 4](https://drafts.csswg.org/css-sizing-4/) | 1 | 1 | 0 | 0 | Declared |  |
| [CSS Cascading and Inheritance Module Level 5](https://drafts.csswg.org/css-cascade-5/) | 2 | 2 | 2 | 1 | Complete |  |
| [CSS Cascading and Inheritance Module Level 6](https://drafts.csswg.org/css-cascade-6/) | 2 | 2 | 2 | 0 | Declared |  |
| [CSS Conditional Rules Module Level 3](https://drafts.csswg.org/css-conditional-3/) | 6 | 6 | 4 | 4 | Complete |  |
| [CSS Conditional Rules Module Level 5](https://drafts.csswg.org/css-conditional-5/) | 7 | 7 | 2 | 2 | Working |  |
| [CSS Containment Module Level 2](https://drafts.csswg.org/css-contain-2/) | 2 | 2 | 2 | 0 | Declared |  |
| [CSS Counter Styles Module Level 3](https://drafts.csswg.org/css-counter-styles-3/) | 12 | 12 | 12 | 12 | Complete |  |
| [CSS Custom Functions and Mixins Module Level 1](https://drafts.csswg.org/css-mixins-1/) | 12 | 12 | 0 | 0 | Declared |  |
| [CSS Custom Highlight API Module Level 1](https://drafts.csswg.org/css-highlight-api-1/) | 16 | 16 | 15 | 9 | Working |  |
| [CSS Font Loading Module Level 3](https://drafts.csswg.org/css-font-loading-3/) | 46 | 46 | 25 | 20 | Working |  |
| [CSS Fonts Module Level 4](https://drafts.csswg.org/css-fonts-4/) | 18 | 18 | 6 | 1 | Complete |  |
| [CSS Fonts Module Level 5](https://drafts.csswg.org/css-fonts-5/) | 42 | 22 | 1 | 1 | Complete | a name that's no word (20) |
| [CSS Masking Module Level 1](https://drafts.csswg.org/css-masking-1/) | 8 | 8 | 8 | 5 | Complete |  |
| [CSS Nesting Module Level 1](https://drafts.csswg.org/css-nesting-1/) | 1 | 1 | 1 | 0 | Declared |  |
| [CSS Object Model (CSSOM) Module Level 1](https://drafts.csswg.org/cssom-1/) | 83 | 78 | 66 | 66 | Complete | a name that's no word (5) |
| [CSS Painting API Level 1](https://drafts.css-houdini.org/css-paint-api-1/) | 5 | 1 | 0 | 0 | Declared | a worker (4) |
| [CSS Properties and Values API Level 1](https://drafts.css-houdini.org/css-properties-values-api-1/) | 5 | 5 | 5 | 4 | Complete |  |
| [CSS properties, in `element.style`](https://drafts.csswg.org/cssom/#csspropertiesandvalues) | 777 | 777 | 454 | 454 | Working |  |
| [CSS Pseudo-Elements Module Level 4](https://drafts.csswg.org/css-pseudo-4/) | 6 | 6 | 0 | 0 | Declared |  |
| [CSS Scroll Snap Module Level 2](https://drafts.csswg.org/css-scroll-snap-2/) | 5 | 5 | 0 | 0 | Declared |  |
| [CSS Shadow Module Level 1](https://drafts.csswg.org/css-shadow-1/) | 1 | 1 | 1 | 0 | Declared |  |
| [CSS Transitions Module Level 1](https://drafts.csswg.org/css-transitions-1/) | 8 | 8 | 8 | 8 | Complete |  |
| [CSS Transitions Module Level 2](https://drafts.csswg.org/css-transitions-2/) | 2 | 2 | 1 | 0 | Declared |  |
| [CSS Typed OM Level 1](https://drafts.css-houdini.org/css-typed-om-1/) | 185 | 185 | 145 | 141 | Complete |  |
| [CSS View Transitions Module Level 2](https://drafts.csswg.org/css-view-transitions-2/) | 18 | 18 | 14 | 5 | Complete |  |
| [CSS Viewport Module Level 1](https://drafts.csswg.org/css-viewport/) | 2 | 2 | 0 | 0 | Declared |  |
| [CSSOM View Module Level 1](https://drafts.csswg.org/cssom-view-1/) | 90 | 90 | 83 | 65 | Working |  |
| [DataCue API](https://wicg.github.io/datacue/) | 3 | 3 | 0 | 0 | Declared |  |
| [Device Memory API](https://wicg.github.io/device-memory/) | 1 | 1 | 0 | 0 | Declared |  |
| [Device Orientation and Motion](https://w3c.github.io/deviceorientation/) | 21 | 21 | 0 | 0 | Declared |  |
| [Device Posture API](https://w3c.github.io/device-posture/) | 3 | 3 | 0 | 0 | Declared |  |
| [Digital Credentials](https://w3c-fedid.github.io/digital-credentials/) | 4 | 4 | 0 | 0 | Declared |  |
| [Document Picture-in-Picture Specification](https://wicg.github.io/document-picture-in-picture/) | 6 | 6 | 0 | 0 | Declared |  |
| [DOM Standard](https://dom.spec.whatwg.org/) | 349 | 349 | 326 | 322 | Working |  |
| [Early detection of input events](https://wicg.github.io/is-input-pending/) | 2 | 2 | 0 | 0 | Declared |  |
| [EditContext API](https://w3c.github.io/edit-context/) | 34 | 34 | 0 | 0 | Declared |  |
| [Element Capture](https://screen-share.github.io/element-capture/) | 2 | 2 | 0 | 0 | Declared |  |
| [Element Timing API](https://w3c.github.io/element-timing/) | 10 | 10 | 0 | 0 | Declared |  |
| [Encoding Standard](https://encoding.spec.whatwg.org/) | 11 | 10 | 11 | 7 | Working | more than one buffer to write to (1) |
| [Encrypted Media Extensions](https://w3c.github.io/encrypted-media/) | 31 | 31 | 0 | 0 | Declared |  |
| [Event Timing API](https://w3c.github.io/event-timing/) | 12 | 12 | 11 | 0 | Declared |  |
| [Extending Storage Access API (SAA) to non-cookie storage](https://privacycg.github.io/saa-non-cookie-storage/) | 12 | 12 | 0 | 0 | Declared |  |
| [EyeDropper API](https://wicg.github.io/eyedropper-api/) | 2 | 2 | 0 | 0 | Declared |  |
| [Federated Credential Management API](https://w3c-fedid.github.io/FedCM/) | 10 | 10 | 0 | 0 | Declared |  |
| [Fetch Standard](https://fetch.spec.whatwg.org/) | 49 | 49 | 43 | 43 | Working |  |
| [File and Directory Entries API](https://wicg.github.io/entries-api/) | 17 | 17 | 4 | 1 | Working |  |
| [File API](https://w3c.github.io/FileAPI/) | 39 | 34 | 33 | 31 | Working | a worker (5) |
| [File System Access](https://wicg.github.io/file-system-access/) | 6 | 6 | 0 | 0 | Declared |  |
| [File System Standard](https://fs.spec.whatwg.org/) | 20 | 13 | 0 | 13 | Working | a worker (7) |
| [Filter Effects Module Level 1](https://drafts.csswg.org/filter-effects-1/) | 158 | 158 | 152 | 131 | Complete |  |
| [Fullscreen API Standard](https://fullscreen.spec.whatwg.org/) | 9 | 9 | 9 | 0 | Declared |  |
| [Gamepad](https://w3c.github.io/gamepad/) | 20 | 20 | 14 | 2 | Complete |  |
| [Generic Sensor API](https://w3c.github.io/sensors/) | 10 | 10 | 0 | 0 | Declared |  |
| [Geolocation](https://w3c.github.io/geolocation/) | 20 | 20 | 20 | 3 | Complete |  |
| [Geometry Interfaces Module Level 1](https://drafts.csswg.org/geometry-1/) | 125 | 125 | 125 | 124 | Complete |  |
| [Get Installed Related Apps API](https://wicg.github.io/get-installed-related-apps/spec/) | 1 | 1 | 0 | 0 | Declared |  |
| [Global Privacy Control (GPC)](https://w3c.github.io/gpc/) | 1 | 1 | 0 | 0 | Declared |  |
| [Gyroscope](https://w3c.github.io/gyroscope/) | 4 | 4 | 0 | 0 | Declared |  |
| [High Resolution Time](https://w3c.github.io/hr-time/) | 6 | 4 | 4 | 3 | Complete | a worker (2) |
| [HTML Standard](https://html.spec.whatwg.org/multipage/) | 1,442 | 1,417 | 1,183 | 1,030 | Working | a worker (25), trusted types, to be set (8) |
| [HTMLVideoElement.requestVideoFrameCallback()](https://wicg.github.io/video-rvfc/) | 2 | 2 | 2 | 0 | Declared |  |
| [Identity for WebRTC 1.0](https://w3c.github.io/webrtc-identity/) | 13 | 11 | 0 | 0 | Declared | a worker (2) |
| [Idle Detection API](https://wicg.github.io/idle-detection/) | 6 | 6 | 0 | 0 | Declared |  |
| [Iframe credentialless](https://wicg.github.io/anonymous-iframe/) | 2 | 2 | 0 | 0 | Declared |  |
| [Indexed Database API 3.0](https://w3c.github.io/IndexedDB/) | 95 | 95 | 90 | 90 | Working |  |
| [Ink API](https://wicg.github.io/ink-enhancement/) | 4 | 4 | 0 | 0 | Declared |  |
| [Input Device Capabilities](https://wicg.github.io/input-device-capabilities/) | 4 | 4 | 0 | 0 | Declared |  |
| [Input Events Level 2](https://w3c.github.io/input-events/) | 2 | 2 | 2 | 2 | Complete |  |
| [Intersection Observer](https://w3c.github.io/IntersectionObserver/) | 20 | 20 | 16 | 10 | Complete |  |
| [JS Self-Profiling API](https://wicg.github.io/js-self-profiling/) | 4 | 4 | 0 | 0 | Declared |  |
| [Keyboard Lock](https://wicg.github.io/keyboard-lock/) | 3 | 3 | 0 | 0 | Declared |  |
| [Keyboard Map](https://wicg.github.io/keyboard-map/) | 5 | 5 | 0 | 0 | Declared |  |
| [Largest Contentful Paint](https://w3c.github.io/largest-contentful-paint/) | 6 | 6 | 6 | 0 | Declared |  |
| [Layout Instability API](https://wicg.github.io/layout-instability/) | 8 | 8 | 0 | 0 | Declared |  |
| [Local Font Access API](https://wicg.github.io/local-font-access/) | 6 | 6 | 0 | 0 | Declared |  |
| [Local Network Access](https://wicg.github.io/local-network-access/) | 1 | 1 | 0 | 0 | Declared |  |
| [Login Status API](https://w3c-fedid.github.io/login-status/) | 2 | 2 | 0 | 0 | Declared |  |
| [Long Animation Frames API](https://w3c.github.io/long-animation-frames/) | 31 | 31 | 0 | 0 | Declared |  |
| [Long Tasks API](https://wicg.github.io/longtasks/) | 15 | 15 | 0 | 0 | Declared |  |
| [Managed Configuration API](https://wicg.github.io/WebApiDevice/managed_config/) | 3 | 3 | 0 | 0 | Declared |  |
| [Manifest Incubations](https://wicg.github.io/manifest-incubations/) | 4 | 4 | 0 | 0 | Declared |  |
| [Media Capabilities](https://w3c.github.io/media-capabilities/) | 4 | 3 | 3 | 0 | Declared | a worker (1) |
| [Media Capture and Streams](https://w3c.github.io/mediacapture-main/) | 45 | 45 | 39 | 29 | Complete |  |
| [Media Capture and Streams Extensions](https://w3c.github.io/mediacapture-extensions/) | 39 | 39 | 0 | 0 | Declared |  |
| [Media Capture from DOM Elements](https://w3c.github.io/mediacapture-fromelement/) | 4 | 4 | 1 | 2 | Complete |  |
| [Media Playback Quality](https://w3c.github.io/media-playback-quality/) | 5 | 5 | 4 | 0 | Declared |  |
| [Media Session](https://w3c.github.io/mediasession/) | 17 | 17 | 10 | 0 | Declared |  |
| [Media Source Extensions™](https://w3c.github.io/media-source/) | 48 | 47 | 31 | 23 | Working | a worker (1) |
| [MediaStream Image Capture](https://w3c.github.io/mediacapture-image/) | 6 | 6 | 0 | 0 | Declared |  |
| [MediaStream Recording](https://w3c.github.io/mediacapture-record/) | 22 | 22 | 20 | 10 | Complete |  |
| [MediaStreamTrack Content Hints](https://w3c.github.io/mst-content-hint/) | 1 | 1 | 0 | 0 | Declared |  |
| [Modern Algorithms in the Web Cryptography API](https://wicg.github.io/webcrypto-modern-algos/) | 6 | 6 | 0 | 0 | Declared |  |
| [Navigation Timing Level 2](https://w3c.github.io/navigation-timing/) | 48 | 48 | 42 | 35 | Complete |  |
| [Network Information API](https://wicg.github.io/netinfo/) | 7 | 7 | 0 | 0 | Declared |  |
| [Notifications API Standard](https://notifications.spec.whatwg.org/) | 31 | 26 | 18 | 3 | Working | a worker (5) |
| [Observable](https://wicg.github.io/observable/) | 28 | 28 | 0 | 0 | Declared |  |
| [Orientation Sensor](https://w3c.github.io/orientation-sensor/) | 4 | 4 | 0 | 0 | Declared |  |
| [Page Lifecycle](https://wicg.github.io/page-lifecycle/) | 4 | 3 | 0 | 0 | Declared | a worker (1) |
| [Paint Timing](https://w3c.github.io/paint-timing/) | 4 | 4 | 4 | 0 | Declared |  |
| [Payment Request API](https://w3c.github.io/payment-request/) | 28 | 28 | 0 | 0 | Declared |  |
| [Performance Timeline](https://w3c.github.io/performance-timeline/) | 17 | 17 | 16 | 15 | Complete |  |
| [Permissions](https://w3c.github.io/permissions/) | 6 | 5 | 5 | 0 | Declared | a worker (1) |
| [Permissions Policy](https://w3c.github.io/webappsec-permissions-policy/) | 6 | 6 | 0 | 0 | Declared |  |
| [Picture-in-Picture](https://w3c.github.io/picture-in-picture/) | 12 | 12 | 0 | 0 | Declared |  |
| [Pointer Events](https://w3c.github.io/pointerevents/) | 56 | 56 | 51 | 47 | Working |  |
| [Pointer Lock 2.0](https://w3c.github.io/pointerlock/) | 7 | 7 | 7 | 2 | Complete |  |
| [Prerendering Revamped](https://wicg.github.io/nav-speculation/prerendering.html) | 3 | 3 | 0 | 0 | Declared |  |
| [Presentation API](https://w3c.github.io/presentation-api/) | 29 | 29 | 0 | 0 | Declared |  |
| [Prioritized Task Scheduling](https://wicg.github.io/scheduling-apis/) | 10 | 10 | 0 | 0 | Declared |  |
| [Private Click Measurement](https://privacycg.github.io/private-click-measurement/) | 1 | 1 | 0 | 0 | Declared |  |
| [Private State Token API](https://wicg.github.io/trust-token-api/) | 4 | 4 | 0 | 0 | Declared |  |
| [Prompt API](https://webmachinelearning.github.io/prompt-api/) | 34 | 34 | 0 | 0 | Declared |  |
| [Push API](https://w3c.github.io/push-api/) | 26 | 13 | 0 | 4 | Working | a worker (13) |
| [Region Capture](https://w3c.github.io/mediacapture-region/) | 3 | 3 | 0 | 0 | Declared |  |
| [Remote Playback API](https://w3c.github.io/remote-playback/) | 9 | 9 | 0 | 0 | Declared |  |
| [Reporting API](https://w3c.github.io/reporting/) | 4 | 4 | 4 | 0 | Declared |  |
| [requestIdleCallback()](https://w3c.github.io/requestidlecallback/) | 4 | 4 | 0 | 4 | Complete |  |
| [Resize Observer Module Level 1](https://drafts.csswg.org/resize-observer-1/) | 11 | 11 | 10 | 8 | Complete |  |
| [Resource Timing](https://w3c.github.io/resource-timing/) | 32 | 32 | 24 | 22 | Complete |  |
| [Save Data API](https://wicg.github.io/savedata/) | 1 | 1 | 0 | 0 | Declared |  |
| [Scalable Vector Graphics (SVG) 2](https://w3c.github.io/svgwg/svg2-draft/) | 300 | 300 | 282 | 193 | Working | trusted types, to be set (1) |
| [Screen Capture](https://w3c.github.io/mediacapture-screen-share/) | 2 | 2 | 1 | 0 | Declared |  |
| [Screen Orientation](https://w3c.github.io/screen-orientation/) | 6 | 6 | 0 | 2 | Working |  |
| [Screen Wake Lock API](https://w3c.github.io/screen-wake-lock/) | 6 | 6 | 6 | 0 | Declared |  |
| [Scroll-driven Animations Module Level 1](https://drafts.csswg.org/scroll-animations-1/) | 7 | 7 | 7 | 7 | Complete |  |
| [Secure Payment Confirmation](https://w3c.github.io/secure-payment-confirmation/) | 2 | 2 | 0 | 0 | Declared |  |
| [Selection API](https://w3c.github.io/selection-api/) | 28 | 28 | 28 | 21 | Complete |  |
| [Server Timing](https://w3c.github.io/server-timing/) | 5 | 5 | 5 | 0 | Declared |  |
| [Service Workers Nightly](https://w3c.github.io/ServiceWorker/) | 82 | 40 | 40 | 32 | Working | a worker (42) |
| [Soft Navigations and Interaction Contentful Paint](https://wicg.github.io/soft-navigations/) | 7 | 7 | 0 | 0 | Declared |  |
| [Storage Buckets API](https://wicg.github.io/storage-buckets/) | 13 | 13 | 0 | 0 | Declared |  |
| [Storage Standard](https://storage.spec.whatwg.org/) | 4 | 4 | 0 | 3 | Working |  |
| [Streams Standard](https://streams.spec.whatwg.org/) | 58 | 58 | 57 | 54 | Complete |  |
| [SVG Animations](https://svgwg.org/specs/animations/) | 19 | 19 | 15 | 3 | Complete |  |
| [SVG Paths](https://svgwg.org/specs/paths/) | 8 | 8 | 3 | 3 | Complete |  |
| [The HTML Geolocation Element](https://wicg.github.io/PEPC/geolocation-element.html) | 13 | 13 | 0 | 0 | Declared |  |
| [The Storage Access API](https://privacycg.github.io/storage-access/) | 2 | 2 | 2 | 0 | Declared |  |
| [Touch Events - Level 2](https://w3c.github.io/touch-events/) | 31 | 31 | 0 | 0 | Declared |  |
| [Translator and Language Detector APIs](https://webmachinelearning.github.io/translation-api/) | 14 | 14 | 0 | 0 | Declared |  |
| [Trusted Types](https://w3c.github.io/trusted-types/dist/spec/) | 18 | 18 | 17 | 0 | Declared |  |
| [UI Events](https://w3c.github.io/uievents/) | 34 | 34 | 34 | 34 | Complete |  |
| [URL Fragment Text Directives](https://wicg.github.io/scroll-to-text-fragment/) | 1 | 1 | 1 | 0 | Declared |  |
| [URL Pattern Standard](https://urlpattern.spec.whatwg.org/) | 12 | 12 | 12 | 12 | Complete |  |
| [URL Standard](https://url.spec.whatwg.org/) | 25 | 25 | 25 | 25 | Complete |  |
| [User Timing](https://w3c.github.io/user-timing/) | 7 | 7 | 7 | 5 | Complete |  |
| [User-Agent Client Hints](https://wicg.github.io/ua-client-hints/) | 6 | 6 | 0 | 0 | Declared |  |
| [Vibration API](https://w3c.github.io/vibration/) | 1 | 1 | 0 | 0 | Declared |  |
| [VirtualKeyboard API](https://w3c.github.io/virtual-keyboard/) | 7 | 7 | 0 | 0 | Declared |  |
| [Web Animations Module Level 1](https://drafts.csswg.org/web-animations-1/) | 35 | 35 | 35 | 31 | Complete |  |
| [Web Animations Module Level 2](https://drafts.csswg.org/web-animations-2/) | 29 | 29 | 8 | 3 | Complete |  |
| [Web App Launch Handler API](https://wicg.github.io/web-app-launch/) | 4 | 4 | 0 | 0 | Declared |  |
| [Web Audio API 1.1](https://webaudio.github.io/web-audio-api/) | 207 | 197 | 166 | 152 | Working | a worker (8), more than one buffer to write to (2) |
| [Web Authentication: An API for accessing Public Key Credentials - Level 3](https://w3c.github.io/webauthn/) | 22 | 22 | 0 | 0 | Declared |  |
| [Web Background Synchronization](https://wicg.github.io/background-sync/spec/) | 7 | 3 | 0 | 0 | Declared | a worker (4) |
| [Web Cryptography API Level 2](https://w3c.github.io/webcrypto/) | 20 | 20 | 20 | 12 | Complete |  |
| [Web IDL Standard](https://webidl.spec.whatwg.org/) | 32 | 32 | 29 | 27 | Complete |  |
| [Web Install](https://wicg.github.io/install-element/) | 10 | 10 | 0 | 0 | Declared |  |
| [Web Locks API](https://w3c.github.io/web-locks/) | 5 | 5 | 5 | 5 | Complete |  |
| [Web MIDI API](https://webaudio.github.io/web-midi-api/) | 28 | 28 | 0 | 0 | Declared |  |
| [Web Periodic Background Synchronization](https://wicg.github.io/periodic-background-sync/) | 7 | 4 | 0 | 0 | Declared | a worker (3) |
| [Web Speech API](https://webaudio.github.io/web-speech-api/) | 87 | 87 | 0 | 0 | Declared |  |
| [Web-based Payment Handler API](https://w3c.github.io/web-based-payment-handler/) | 21 | 3 | 0 | 0 | Declared | a worker (18) |
| [WebAssembly JavaScript Interface](https://webassembly.github.io/spec/js-api/) | 28 | 28 | 27 | 17 | Working |  |
| [WebAssembly Web API](https://webassembly.github.io/spec/web-api/) | 2 | 2 | 2 | 1 | Complete |  |
| [WebCodecs](https://w3c.github.io/webcodecs/) | 104 | 100 | 84 | 50 | Working | more than one buffer to write to (4) |
| [WebDriver](https://w3c.github.io/webdriver/) | 1 | 1 | 1 | 0 | Declared |  |
| [WebGL 2.0 Specification](https://registry.khronos.org/webgl/specs/latest/2.0/) | 368 | 368 | 368 | 307 | Complete |  |
| [WebGL Specification](https://registry.khronos.org/webgl/specs/latest/1.0/) | 449 | 449 | 444 | 410 | Working |  |
| [WebGPU](https://gpuweb.github.io/gpuweb/) | 190 | 190 | 0 | 0 | Declared |  |
| [WebHID Standard](https://hid.spec.whatwg.org/) | 24 | 23 | 0 | 0 | Declared | a worker (1) |
| [WebOTP API](https://wicg.github.io/web-otp/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebRTC Encoded Transform](https://w3c.github.io/webrtc-encoded-transform/) | 32 | 22 | 0 | 0 | Declared | a worker (10) |
| [WebRTC Extensions](https://w3c.github.io/webrtc-extensions/) | 17 | 17 | 0 | 0 | Declared |  |
| [WebRTC: Real-Time Communication in Browsers](https://w3c.github.io/webrtc-pc/) | 164 | 164 | 0 | 48 | Working |  |
| [WebSerial Standard](https://serial.spec.whatwg.org/) | 17 | 16 | 0 | 0 | Declared | a worker (1) |
| [WebSockets Standard](https://websockets.spec.whatwg.org/) | 21 | 21 | 21 | 15 | Complete |  |
| [WebTransport](https://w3c.github.io/webtransport/) | 42 | 42 | 0 | 0 | Declared |  |
| [WebUSB API](https://usb.spec.whatwg.org/) | 79 | 78 | 0 | 0 | Declared | a worker (1) |
| [WebVTT: The Web Video Text Tracks Format](https://w3c.github.io/webvtt/) | 21 | 21 | 9 | 6 | Complete |  |
| [WebXR Anchors Module](https://immersive-web.github.io/anchors/) | 11 | 11 | 0 | 0 | Declared |  |
| [WebXR Augmented Reality Module - Level 1](https://immersive-web.github.io/webxr-ar-module/) | 3 | 3 | 0 | 0 | Declared |  |
| [WebXR Depth Sensing Module](https://immersive-web.github.io/depth-sensing/) | 20 | 20 | 0 | 0 | Declared |  |
| [WebXR Device API](https://immersive-web.github.io/webxr/) | 96 | 96 | 0 | 0 | Declared |  |
| [WebXR DOM Overlays Module](https://immersive-web.github.io/dom-overlays/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebXR Gamepads Module - Level 1](https://immersive-web.github.io/webxr-gamepads-module/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebXR Hand Input Module - Level 1](https://immersive-web.github.io/webxr-hand-input/) | 8 | 8 | 0 | 0 | Declared |  |
| [WebXR Hit Test Module](https://immersive-web.github.io/hit-test/) | 13 | 13 | 0 | 0 | Declared |  |
| [WebXR Layers API Level 1](https://immersive-web.github.io/layers/) | 68 | 68 | 0 | 0 | Declared |  |
| [WebXR Lighting Estimation API Level 1](https://immersive-web.github.io/lighting-estimation/) | 9 | 9 | 0 | 0 | Declared |  |
| [WebXR Plane Detection Module](https://immersive-web.github.io/plane-detection/) | 9 | 9 | 0 | 0 | Declared |  |
| [WebXR Raw Camera Access Module](https://immersive-web.github.io/raw-camera-access/) | 4 | 4 | 0 | 0 | Declared |  |
| [Window Controls Overlay](https://wicg.github.io/window-controls-overlay/) | 7 | 7 | 0 | 0 | Declared |  |
| [Window Management](https://w3c.github.io/window-management/) | 20 | 20 | 0 | 0 | Declared |  |
| [Writing Assistance APIs](https://webmachinelearning.github.io/writing-assistance-apis/) | 42 | 42 | 0 | 0 | Declared |  |
| [XMLHttpRequest Standard](https://xhr.spec.whatwg.org/) | 43 | 43 | 43 | 39 | Complete |  |

## In none

These are drafts, or behind a setting, or only for a browser's extensions.

| API | Members | Declared | In browsers | Tested | | Waits for |
| --- | --: | --: | --: | --: | --- | --- |
| [Accelerated Shape Detection in Images](https://wicg.github.io/shape-detection-api/) | 5 | 5 | 0 | 0 | Declared |  |
| [Accelerated Text Detection in Images](https://wicg.github.io/shape-detection-api/text.html) | 4 | 4 | 0 | 0 | Declared |  |
| [Ambient Light Sensor](https://w3c.github.io/ambient-light/) | 2 | 2 | 0 | 0 | Declared |  |
| [Attribution Level 1](https://w3c.github.io/attribution/) | 7 | 7 | 0 | 0 | Declared |  |
| [Audio Session](https://w3c.github.io/audio-session/) | 4 | 4 | 0 | 0 | Declared |  |
| [Autofill Event](https://wicg.github.io/autofill-event/) | 3 | 3 | 0 | 0 | Declared |  |
| [Captured Mouse Events](https://screen-share.github.io/captured-mouse-events/) | 4 | 4 | 0 | 0 | Declared |  |
| [Compatibility Standard](https://compat.spec.whatwg.org/) | 3 | 3 | 0 | 0 | Declared |  |
| [Connection Allowlists](https://w3c.github.io/connection-allowlists/) | 1 | 1 | 0 | 0 | Declared |  |
| [Contact Picker API](https://w3c.github.io/contact-picker/) | 14 | 14 | 0 | 0 | Declared |  |
| [Container Timing API](https://w3c.github.io/container-timing/) | 18 | 18 | 0 | 0 | Declared |  |
| [Content Index](https://wicg.github.io/content-index/spec/) | 7 | 4 | 0 | 0 | Declared | a worker (3) |
| [Cross-Origin Storage](https://wicg.github.io/cross-origin-storage/) | 2 | 2 | 0 | 0 | Declared |  |
| [CSS Animation Worklet API](https://drafts.css-houdini.org/css-animationworklet-1/) | 8 | 3 | 0 | 0 | Declared | a worker (5) |
| [CSS Color Module Level 5](https://drafts.csswg.org/css-color-5/) | 4 | 4 | 0 | 0 | Declared |  |
| [CSS Images Module Level 4](https://drafts.csswg.org/css-images-4/) | 1 | 1 | 0 | 0 | Declared |  |
| [CSS Layout API Level 1](https://drafts.css-houdini.org/css-layout-api-1/) | 35 | 1 | 0 | 0 | Declared | a worker (34) |
| [CSS Overscroll Behavior Module Level 2](https://drafts.csswg.org/css-overscroll-2/) | 9 | 9 | 0 | 0 | Declared |  |
| [CSS Parser API](https://wicg.github.io/css-parser-api/) | 24 | 24 | 0 | 0 | Declared |  |
| [CSS Regions Module Level 1](https://drafts.csswg.org/css-regions-1/) | 15 | 15 | 0 | 0 | Declared |  |
| [CSS Spatial Navigation Module Level 1](https://drafts.csswg.org/css-spatial-nav-1/) | 7 | 7 | 0 | 0 | Declared |  |
| [Device Attributes API](https://wicg.github.io/WebApiDevice/device_attributes/) | 5 | 5 | 0 | 0 | Declared |  |
| [Digital Goods API](https://wicg.github.io/digital-goods/) | 5 | 5 | 0 | 0 | Declared |  |
| [Fenced Frame](https://wicg.github.io/fenced-frame/) | 18 | 18 | 0 | 0 | Declared |  |
| [Font Metrics API Level 1](https://drafts.css-houdini.org/font-metrics-api-1/) | 20 | 20 | 0 | 0 | Declared |  |
| [Handwriting Recognition API](https://wicg.github.io/handwriting-recognition/) | 13 | 13 | 0 | 0 | Declared |  |
| [HTML Media Capture](https://w3c.github.io/html-media-capture/) | 1 | 1 | 0 | 0 | Declared |  |
| [IceTransport Extensions for WebRTC](https://w3c.github.io/webrtc-ice/) | 7 | 7 | 0 | 0 | Declared |  |
| [Magnetometer](https://w3c.github.io/magnetometer/) | 11 | 11 | 0 | 0 | Declared |  |
| [MathML Core](https://w3c.github.io/mathml-core/) | 2 | 2 | 0 | 0 | Declared |  |
| [Measure Memory API](https://wicg.github.io/performance-measure-memory/) | 1 | 1 | 0 | 0 | Declared |  |
| [Media Queries Level 5](https://drafts.csswg.org/mediaqueries-5/) | 14 | 14 | 0 | 0 | Declared |  |
| [MediaStreamTrack Insertable Media Processing using Streams](https://w3c.github.io/mediacapture-transform/) | 9 | 1 | 0 | 0 | Declared | a worker (8) |
| [Pointer-driven Animations Module Level 1](https://drafts.csswg.org/pointer-animations-1/) | 3 | 3 | 0 | 0 | Declared |  |
| [Portals](https://wicg.github.io/portals/) | 15 | 15 | 0 | 0 | Declared |  |
| [Proofreader API](https://webmachinelearning.github.io/proofreader-api/) | 7 | 7 | 0 | 0 | Declared |  |
| [Proximity Sensor](https://w3c.github.io/proximity/) | 4 | 4 | 0 | 0 | Declared |  |
| [Relinquishing Permissions](https://wicg.github.io/permissions-revoke/) | 1 | 1 | 0 | 0 | Declared |  |
| [Requesting Permissions](https://wicg.github.io/permissions-request/) | 1 | 1 | 0 | 0 | Declared |  |
| [Test Utils Standard](https://testutils.spec.whatwg.org/) | 1 | 1 | 0 | 0 | Declared |  |
| [The <model> element](https://immersive-web.github.io/model-element/) | 15 | 15 | 0 | 0 | Declared |  |
| [The Capture-Handle Actions Mechanism](https://w3c.github.io/mediacapture-handle/actions/) | 6 | 6 | 0 | 0 | Declared |  |
| [Viewport Capture](https://w3c.github.io/mediacapture-viewport/) | 1 | 1 | 0 | 0 | Declared |  |
| [Web Bluetooth](https://bluetooth.spec.whatwg.org/) | 79 | 79 | 0 | 0 | Declared |  |
| [Web Bluetooth Scanning](https://bluetooth.spec.whatwg.org/scanning.html) | 24 | 24 | 0 | 0 | Declared |  |
| [Web Extensions](https://w3c.github.io/webextensions/specification/) | 10 | 10 | 0 | 0 | Declared |  |
| [Web Neural Network API](https://webmachinelearning.github.io/webnn/) | 121 | 121 | 0 | 0 | Declared |  |
| [Web NFC](https://w3c-cg.github.io/web-nfc/) | 19 | 19 | 0 | 0 | Declared |  |
| [Web Share API](https://w3c.github.io/web-share/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebGL ANGLE_instanced_arrays Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/ANGLE_instanced_arrays/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL EXT_blend_minmax Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_blend_minmax/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebGL EXT_clip_control Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_clip_control/) | 7 | 7 | 0 | 0 | Declared |  |
| [WebGL EXT_color_buffer_half_float Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_color_buffer_half_float/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL EXT_depth_clamp Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_depth_clamp/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebGL EXT_disjoint_timer_query Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_disjoint_timer_query/) | 15 | 15 | 0 | 0 | Declared |  |
| [WebGL EXT_disjoint_timer_query_webgl2 Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_disjoint_timer_query_webgl2/) | 5 | 5 | 0 | 0 | Declared |  |
| [WebGL EXT_polygon_offset_clamp Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_polygon_offset_clamp/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebGL EXT_sRGB Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_sRGB/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL EXT_texture_compression_bptc Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_texture_compression_bptc/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL EXT_texture_compression_rgtc Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_texture_compression_rgtc/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL EXT_texture_filter_anisotropic Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_texture_filter_anisotropic/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebGL EXT_texture_mirror_clamp_to_edge Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_texture_mirror_clamp_to_edge/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebGL EXT_texture_norm16 Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_texture_norm16/) | 8 | 8 | 0 | 0 | Declared |  |
| [WebGL KHR_parallel_shader_compile Extension Specification](https://registry.khronos.org/webgl/extensions/KHR_parallel_shader_compile/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebGL OES_draw_buffers_indexed Extension Specification](https://registry.khronos.org/webgl/extensions/OES_draw_buffers_indexed/) | 7 | 7 | 0 | 0 | Declared |  |
| [WebGL OES_shader_multisample_interpolation Extension Specification](https://registry.khronos.org/webgl/extensions/OES_shader_multisample_interpolation/) | 3 | 3 | 0 | 0 | Declared |  |
| [WebGL OES_standard_derivatives Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/OES_standard_derivatives/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebGL OES_texture_half_float Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/OES_texture_half_float/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebGL OES_vertex_array_object Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/OES_vertex_array_object/) | 5 | 5 | 0 | 0 | Declared |  |
| [WebGL OVR_multiview2 Extension Specification](https://registry.khronos.org/webgl/extensions/OVR_multiview2/) | 5 | 5 | 0 | 0 | Declared |  |
| [WebGL WEBGL_blend_equation_advanced_coherent Extension Draft Specification](https://registry.khronos.org/webgl/extensions/WEBGL_blend_equation_advanced_coherent/) | 15 | 15 | 0 | 0 | Declared |  |
| [WebGL WEBGL_blend_func_extended Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_blend_func_extended/) | 5 | 5 | 0 | 0 | Declared |  |
| [WebGL WEBGL_clip_cull_distance Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_clip_cull_distance/) | 11 | 11 | 0 | 0 | Declared |  |
| [WebGL WEBGL_color_buffer_float Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_color_buffer_float/) | 3 | 3 | 0 | 0 | Declared |  |
| [WebGL WEBGL_compressed_texture_astc Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_compressed_texture_astc/) | 29 | 29 | 0 | 0 | Declared |  |
| [WebGL WEBGL_compressed_texture_etc Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_compressed_texture_etc/) | 10 | 10 | 0 | 0 | Declared |  |
| [WebGL WEBGL_compressed_texture_etc1 Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_compressed_texture_etc1/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebGL WEBGL_compressed_texture_pvrtc Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_compressed_texture_pvrtc/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL WEBGL_compressed_texture_s3tc Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_compressed_texture_s3tc/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL WEBGL_compressed_texture_s3tc_srgb Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_compressed_texture_s3tc_srgb/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL WEBGL_debug_renderer_info Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_debug_renderer_info/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebGL WEBGL_debug_shaders Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_debug_shaders/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebGL WEBGL_depth_texture Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_depth_texture/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebGL WEBGL_draw_buffers Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_draw_buffers/) | 35 | 35 | 0 | 0 | Declared |  |
| [WebGL WEBGL_draw_instanced_base_vertex_base_instance Extension Draft Specification](https://registry.khronos.org/webgl/extensions/WEBGL_draw_instanced_base_vertex_base_instance/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebGL WEBGL_lose_context Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_lose_context/) | 2 | 2 | 0 | 1 | Working |  |
| [WebGL WEBGL_multi_draw Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_multi_draw/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL WEBGL_multi_draw_instanced_base_vertex_base_instance Extension Draft Specification](https://registry.khronos.org/webgl/extensions/WEBGL_multi_draw_instanced_base_vertex_base_instance/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebGL WEBGL_polygon_mode Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_polygon_mode/) | 5 | 5 | 0 | 0 | Declared |  |
| [WebGL WEBGL_provoking_vertex Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_provoking_vertex/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL WEBGL_shader_pixel_local_storage Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_shader_pixel_local_storage/) | 25 | 25 | 0 | 0 | Declared |  |
| [WebGL WEBGL_stencil_texturing Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_stencil_texturing/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebMCP](https://webmachinelearning.github.io/webmcp/) | 21 | 21 | 0 | 0 | Declared |  |
| [WebRTC Priority Control API](https://w3c.github.io/webrtc-priority/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebXR Body Tracking Module - Level 1](https://immersive-web.github.io/body-tracking/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebXR Mesh Detection Module](https://immersive-web.github.io/real-world-meshing/) | 8 | 8 | 0 | 0 | Declared |  |
| [WebXR/WebGPU Binding Module - Level 1](https://immersive-web.github.io/webxr-webgpu-binding/) | 15 | 15 | 0 | 0 | Declared |  |
| [window.browser](https://w3c.github.io/webextensions/specification/window.browser.html) | 2 | 1 | 0 | 0 | Declared | a worker (1) |

## See also

- [`browser`](../browser/): how to use them.
