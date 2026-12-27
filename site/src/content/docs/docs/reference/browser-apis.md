---
title: Browser APIs
description: How much of each browser API the browser module has, counted.
---

<!-- Written by tools/browser/page.mjs. Don't edit it: see docs/design/browser.md. -->

How much of each API the [`browser`](../browser/) module has. The browsers' own specifications define
8,932 members: properties, methods, constants and constructors, with each CSS property. Every number here is counted.

| | |
| --- | --: |
| Declared, so a program can use them | 7,638 |
| ... though without some of what they can take | 578 |
| In Chromium 159, Firefox 162 and WebKit 60.5 | 5,153 |
| ... and declared | 4,732 |
| Used by a test, in a page | 61 |

- **Declared**: a program can use it, and what it's given and gives is checked.
- **In browsers**: a script found it in all three.
- **Tested**: a program in the compiler's tests uses it in a page, and does what's expected.

An API is **Working** once a test uses it, and **Complete** once all of it is declared too, apart from what only a
worker has. **Declared** alone means that nobody has shown it to work yet.

What the rest waits for, each to be a type that a declaration can say:

| | Members | In all three browsers |
| --- | --: | --: |
| options | 580 | 187 |
| promises | 427 | 109 |
| a worker | 219 | 0 |
| any value | 203 | 139 |
| other types | 163 | 115 |
| buffers | 108 | 48 |
| a name that's no word | 56 | 31 |
| overloads | 50 | 39 |
| callbacks | 37 | 19 |
| types in others | 24 | 23 |
| values on types | 13 | 4 |
| lists | 4 | 1 |
| 64-bit integers | 2 | 0 |

## In a browser

219 APIs have something in at least one of the three: 0 complete, 9 working and 201
declared. (WebKit here is WebKitGTK's, the nearest to Safari that runs on Linux. It's built without some of what
Safari has.)

| API | Members | Declared | In browsers | Tested | | Waits for |
| --- | --: | --: | --: | --: | --- | --- |
| [Accelerometer](https://w3c.github.io/accelerometer/) | 6 | 6 | 0 | 0 | Declared | options (3) |
| [Accessible Rich Internet Applications (WAI-ARIA) 1.3](https://w3c.github.io/aria/) | 53 | 53 | 51 | 0 | Declared | options (1) |
| [Animation Triggers](https://drafts.csswg.org/animation-triggers-1/) | 13 | 5 | 0 | 0 | Declared | any value (8), options (2) |
| [Audio Output Devices API](https://w3c.github.io/mediacapture-output/) | 3 | 1 | 0 | 0 | Declared | promises (2) |
| [Autoplay Policy Detection](https://w3c.github.io/autoplay/) | 1 | 1 | 0 | 0 | Declared | overloads (1) |
| [Background Fetch](https://wicg.github.io/background-fetch/) | 26 | 11 | 0 | 0 | Declared | a worker (8), promises (7) |
| [Badging API](https://w3c.github.io/badging/) | 2 | 0 | 0 | 0 | Not started | promises (2) |
| [Battery Status API](https://w3c.github.io/battery/) | 9 | 8 | 0 | 0 | Declared | promises (1) |
| [Beacon](https://w3c.github.io/beacon/) | 1 | 1 | 1 | 0 | Declared | other types (1) |
| [Capture Handle - Bootstrapping Collaboration when Screensharing](https://w3c.github.io/mediacapture-handle/identity/) | 3 | 2 | 0 | 0 | Declared | options (2) |
| [Captured Surface Control](https://w3c.github.io/mediacapture-surface-control/) | 8 | 4 | 0 | 0 | Declared | promises (4), overloads (1) |
| [Clipboard API and events](https://w3c.github.io/clipboard-apis/) | 15 | 8 | 11 | 0 | Declared | promises (5), options (3), 64-bit integers (1) |
| [Compression Standard](https://compression.spec.whatwg.org/) | 2 | 2 | 2 | 0 | Declared |  |
| [Compute Pressure Level 1](https://w3c.github.io/compute-pressure/) | 10 | 7 | 0 | 0 | Declared | any value (1), promises (1), values on types (1) |
| [Console Standard](https://console.spec.whatwg.org/) | 19 | 10 | 19 | 0 | Declared | any value (13) |
| [Content Security Policy Level 3](https://w3c.github.io/webappsec-csp/) | 13 | 13 | 13 | 0 | Declared | options (1) |
| [Content Security Policy: Embedded Enforcement](https://w3c.github.io/webappsec-cspee/) | 1 | 1 | 0 | 0 | Declared |  |
| [Cookie Store API Standard](https://cookiestore.spec.whatwg.org/) | 18 | 4 | 9 | 0 | Declared | options (5), promises (5), a worker (5) |
| [CPU Performance API](https://wicg.github.io/cpu-performance/) | 1 | 1 | 0 | 0 | Declared |  |
| [Crash Reporting](https://wicg.github.io/crash-reporting/) | 4 | 3 | 0 | 0 | Declared | promises (1) |
| [Credential Management Level 1](https://w3c.github.io/webappsec-credential-management/) | 15 | 9 | 0 | 0 | Declared | promises (5), options (1), overloads (1) |
| [CSS Anchor Positioning Module Level 1](https://drafts.csswg.org/css-anchor-position-1/) | 72 | 41 | 72 | 0 | Declared | a name that's no word (31) |
| [CSS Animations Module Level 1](https://drafts.csswg.org/css-animations-1/) | 18 | 18 | 18 | 0 | Declared | options (1) |
| [CSS Animations Module Level 2](https://drafts.csswg.org/css-animations-2/) | 2 | 2 | 1 | 0 | Declared |  |
| [CSS Box Sizing Module Level 4](https://drafts.csswg.org/css-sizing-4/) | 1 | 1 | 0 | 0 | Declared |  |
| [CSS Cascading and Inheritance Module Level 5](https://drafts.csswg.org/css-cascade-5/) | 2 | 2 | 2 | 0 | Declared |  |
| [CSS Cascading and Inheritance Module Level 6](https://drafts.csswg.org/css-cascade-6/) | 2 | 2 | 2 | 0 | Declared |  |
| [CSS Conditional Rules Module Level 3](https://drafts.csswg.org/css-conditional-3/) | 6 | 6 | 4 | 0 | Declared | overloads (1) |
| [CSS Conditional Rules Module Level 5](https://drafts.csswg.org/css-conditional-5/) | 7 | 6 | 2 | 0 | Declared | options (1) |
| [CSS Containment Module Level 2](https://drafts.csswg.org/css-contain-2/) | 2 | 2 | 2 | 0 | Declared | options (1) |
| [CSS Counter Styles Module Level 3](https://drafts.csswg.org/css-counter-styles-3/) | 12 | 12 | 12 | 0 | Declared |  |
| [CSS Custom Functions and Mixins Module Level 1](https://drafts.csswg.org/css-mixins-1/) | 12 | 10 | 0 | 0 | Declared | options (2) |
| [CSS Custom Highlight API Module Level 1](https://drafts.csswg.org/css-highlight-api-1/) | 5 | 3 | 4 | 0 | Declared | options (1), values on types (1) |
| [CSS Font Loading Module Level 3](https://drafts.csswg.org/css-font-loading-3/) | 42 | 38 | 23 | 0 | Declared | promises (4), options (2), other types (1) |
| [CSS Fonts Module Level 4](https://drafts.csswg.org/css-fonts-4/) | 13 | 13 | 6 | 0 | Declared |  |
| [CSS Fonts Module Level 5](https://drafts.csswg.org/css-fonts-5/) | 42 | 22 | 1 | 0 | Declared | a name that's no word (20) |
| [CSS Masking Module Level 1](https://drafts.csswg.org/css-masking-1/) | 8 | 8 | 8 | 0 | Declared |  |
| [CSS Nesting Module Level 1](https://drafts.csswg.org/css-nesting-1/) | 1 | 1 | 1 | 0 | Declared |  |
| [CSS Object Model (CSSOM) Module Level 1](https://drafts.csswg.org/cssom-1/) | 83 | 76 | 66 | 3 | Working | a name that's no word (5), options (1), lists (1), promises (1) |
| [CSS Painting API Level 1](https://drafts.css-houdini.org/css-paint-api-1/) | 5 | 0 | 0 | 0 | Not started | a worker (4), values on types (1) |
| [CSS Properties and Values API Level 1](https://drafts.css-houdini.org/css-properties-values-api-1/) | 5 | 4 | 5 | 0 | Declared | options (1) |
| [CSS properties, in `element.style`](https://drafts.csswg.org/cssom/#csspropertiesandvalues) | 777 | 777 | 454 | 2 | Working |  |
| [CSS Pseudo-Elements Module Level 4](https://drafts.csswg.org/css-pseudo-4/) | 6 | 6 | 0 | 0 | Declared |  |
| [CSS Scroll Snap Module Level 2](https://drafts.csswg.org/css-scroll-snap-2/) | 5 | 5 | 0 | 0 | Declared | options (1) |
| [CSS Shadow Module Level 1](https://drafts.csswg.org/css-shadow-1/) | 1 | 1 | 1 | 0 | Declared |  |
| [CSS Transitions Module Level 1](https://drafts.csswg.org/css-transitions-1/) | 8 | 8 | 8 | 0 | Declared | options (1) |
| [CSS Transitions Module Level 2](https://drafts.csswg.org/css-transitions-2/) | 2 | 2 | 1 | 0 | Declared |  |
| [CSS Typed OM Level 1](https://drafts.css-houdini.org/css-typed-om-1/) | 185 | 183 | 145 | 0 | Declared | options (2), lists (1), overloads (1) |
| [CSS View Transitions Module Level 2](https://drafts.csswg.org/css-view-transitions-2/) | 13 | 9 | 9 | 0 | Declared | promises (4), callbacks (2) |
| [CSS Viewport Module Level 1](https://drafts.csswg.org/css-viewport/) | 2 | 2 | 0 | 0 | Declared |  |
| [CSSOM View Module Level 1](https://drafts.csswg.org/cssom-view-1/) | 90 | 79 | 83 | 1 | Working | options (7), promises (7), callbacks (2) |
| [DataCue API](https://wicg.github.io/datacue/) | 3 | 1 | 0 | 0 | Declared | any value (2) |
| [Device Memory API](https://wicg.github.io/device-memory/) | 1 | 1 | 0 | 0 | Declared |  |
| [Device Orientation and Motion](https://w3c.github.io/deviceorientation/) | 21 | 19 | 0 | 0 | Declared | options (2), promises (2) |
| [Device Posture API](https://w3c.github.io/device-posture/) | 3 | 3 | 0 | 0 | Declared |  |
| [Digital Credentials](https://w3c-fedid.github.io/digital-credentials/) | 4 | 2 | 0 | 0 | Declared | any value (2) |
| [Document Picture-in-Picture Specification](https://wicg.github.io/document-picture-in-picture/) | 6 | 4 | 0 | 0 | Declared | options (1), promises (1) |
| [DOM Standard](https://dom.spec.whatwg.org/) | 333 | 325 | 310 | 28 | Working | any value (7), other types (7), options (6), callbacks (6) |
| [Early detection of input events](https://wicg.github.io/is-input-pending/) | 2 | 2 | 0 | 0 | Declared | options (1) |
| [EditContext API](https://w3c.github.io/edit-context/) | 34 | 34 | 0 | 0 | Declared | options (5) |
| [Element Capture](https://screen-share.github.io/element-capture/) | 2 | 0 | 0 | 0 | Not started | promises (2) |
| [Element Timing API](https://w3c.github.io/element-timing/) | 10 | 9 | 0 | 0 | Declared | any value (1) |
| [Encoding Standard](https://encoding.spec.whatwg.org/) | 11 | 9 | 11 | 0 | Declared | buffers (3), options (2) |
| [Encrypted Media Extensions](https://w3c.github.io/encrypted-media/) | 31 | 14 | 0 | 0 | Declared | buffers (7), promises (7), options (4) |
| [Event Timing API](https://w3c.github.io/event-timing/) | 9 | 8 | 8 | 0 | Declared | any value (1) |
| [Extending Storage Access API (SAA) to non-cookie storage](https://privacycg.github.io/saa-non-cookie-storage/) | 12 | 9 | 0 | 0 | Declared | promises (3), other types (1) |
| [EyeDropper API](https://wicg.github.io/eyedropper-api/) | 2 | 1 | 0 | 0 | Declared | promises (1) |
| [Federated Credential Management API](https://w3c-fedid.github.io/FedCM/) | 10 | 6 | 0 | 0 | Declared | options (3), any value (2) |
| [Fetch Standard](https://fetch.spec.whatwg.org/) | 49 | 41 | 43 | 0 | Declared | promises (7), options (3), other types (2), any value (1) |
| [File and Directory Entries API](https://wicg.github.io/entries-api/) | 17 | 17 | 4 | 0 | Declared | options (2) |
| [File API](https://w3c.github.io/FileAPI/) | 39 | 30 | 33 | 0 | Declared | a worker (5), promises (3), options (2), other types (2), buffers (1) |
| [File System Access](https://wicg.github.io/file-system-access/) | 6 | 0 | 0 | 0 | Not started | promises (6) |
| [File System Standard](https://fs.spec.whatwg.org/) | 20 | 2 | 0 | 0 | Declared | promises (11), a worker (7) |
| [Filter Effects Module Level 1](https://drafts.csswg.org/filter-effects-1/) | 158 | 158 | 152 | 0 | Declared |  |
| [Fullscreen API Standard](https://fullscreen.spec.whatwg.org/) | 9 | 7 | 9 | 0 | Declared | promises (2) |
| [Gamepad](https://w3c.github.io/gamepad/) | 20 | 16 | 14 | 0 | Declared | options (2), promises (2), callbacks (1) |
| [Generic Sensor API](https://w3c.github.io/sensors/) | 10 | 9 | 0 | 0 | Declared | options (1) |
| [Geolocation](https://w3c.github.io/geolocation/) | 20 | 18 | 20 | 0 | Declared | any value (2), options (2) |
| [Geometry Interfaces Module Level 1](https://drafts.csswg.org/geometry-1/) | 125 | 115 | 125 | 1 | Working | options (14), buffers (6), any value (4) |
| [Get Installed Related Apps API](https://wicg.github.io/get-installed-related-apps/spec/) | 1 | 0 | 0 | 0 | Not started | promises (1) |
| [Global Privacy Control (GPC)](https://w3c.github.io/gpc/) | 1 | 1 | 0 | 0 | Declared |  |
| [Gyroscope](https://w3c.github.io/gyroscope/) | 4 | 4 | 0 | 0 | Declared | options (1) |
| [High Resolution Time](https://w3c.github.io/hr-time/) | 6 | 3 | 4 | 0 | Declared | a worker (2), any value (1) |
| [HTML Standard](https://html.spec.whatwg.org/multipage/) | 1,437 | 1,352 | 1,178 | 20 | Working | options (61), other types (57), any value (29), a worker (25), overloads (14), promises (8), callbacks (5), buffers (1) |
| [HTMLVideoElement.requestVideoFrameCallback()](https://wicg.github.io/video-rvfc/) | 2 | 1 | 2 | 0 | Declared | callbacks (1) |
| [Identity for WebRTC 1.0](https://w3c.github.io/webrtc-identity/) | 13 | 9 | 0 | 0 | Declared | promises (2), a worker (2), options (1) |
| [Idle Detection API](https://wicg.github.io/idle-detection/) | 6 | 4 | 0 | 0 | Declared | promises (2) |
| [Iframe credentialless](https://wicg.github.io/anonymous-iframe/) | 2 | 2 | 0 | 0 | Declared |  |
| [Indexed Database API 3.0](https://w3c.github.io/IndexedDB/) | 95 | 68 | 90 | 0 | Declared | any value (37), options (6), promises (1) |
| [Ink API](https://wicg.github.io/ink-enhancement/) | 4 | 2 | 0 | 0 | Declared | options (1), promises (1) |
| [Input Device Capabilities](https://wicg.github.io/input-device-capabilities/) | 4 | 4 | 0 | 0 | Declared | options (1) |
| [Input Events Level 2](https://w3c.github.io/input-events/) | 2 | 2 | 2 | 0 | Declared |  |
| [Intersection Observer](https://w3c.github.io/IntersectionObserver/) | 20 | 19 | 16 | 0 | Declared | options (2) |
| [JS Self-Profiling API](https://wicg.github.io/js-self-profiling/) | 4 | 2 | 0 | 0 | Declared | options (1), promises (1) |
| [Keyboard Lock](https://wicg.github.io/keyboard-lock/) | 3 | 2 | 0 | 0 | Declared | promises (1) |
| [Keyboard Map](https://wicg.github.io/keyboard-map/) | 2 | 1 | 0 | 0 | Declared | promises (1) |
| [Largest Contentful Paint](https://w3c.github.io/largest-contentful-paint/) | 6 | 5 | 6 | 0 | Declared | any value (1) |
| [Layout Instability API](https://wicg.github.io/layout-instability/) | 8 | 7 | 0 | 0 | Declared | any value (1) |
| [Local Font Access API](https://wicg.github.io/local-font-access/) | 6 | 4 | 0 | 0 | Declared | promises (2) |
| [Local Network Access](https://wicg.github.io/local-network-access/) | 1 | 1 | 0 | 0 | Declared |  |
| [Login Status API](https://w3c-fedid.github.io/login-status/) | 2 | 1 | 0 | 0 | Declared | promises (1) |
| [Long Animation Frames API](https://w3c.github.io/long-animation-frames/) | 31 | 29 | 0 | 0 | Declared | any value (2) |
| [Long Tasks API](https://wicg.github.io/longtasks/) | 15 | 13 | 0 | 0 | Declared | any value (2) |
| [Managed Configuration API](https://wicg.github.io/WebApiDevice/managed_config/) | 3 | 2 | 0 | 0 | Declared | promises (1) |
| [Manifest Incubations](https://wicg.github.io/manifest-incubations/) | 4 | 3 | 0 | 0 | Declared | options (1), promises (1) |
| [Media Capabilities](https://w3c.github.io/media-capabilities/) | 4 | 1 | 3 | 0 | Declared | options (2), a worker (1) |
| [Media Capture and Streams](https://w3c.github.io/mediacapture-main/) | 45 | 35 | 39 | 0 | Declared | options (7), promises (3), any value (1), overloads (1) |
| [Media Capture and Streams Extensions](https://w3c.github.io/mediacapture-extensions/) | 39 | 37 | 0 | 0 | Declared | options (3), any value (2) |
| [Media Capture from DOM Elements](https://w3c.github.io/mediacapture-fromelement/) | 4 | 4 | 1 | 0 | Declared |  |
| [Media Playback Quality](https://w3c.github.io/media-playback-quality/) | 5 | 5 | 4 | 0 | Declared |  |
| [Media Session](https://w3c.github.io/mediasession/) | 17 | 11 | 10 | 0 | Declared | options (3), promises (3), any value (1), callbacks (1) |
| [Media Source Extensions™](https://w3c.github.io/media-source/) | 48 | 45 | 31 | 0 | Declared | buffers (1), options (1), values on types (1), a worker (1) |
| [MediaStream Image Capture](https://w3c.github.io/mediacapture-image/) | 6 | 2 | 0 | 0 | Declared | promises (4) |
| [MediaStream Recording](https://w3c.github.io/mediacapture-record/) | 22 | 21 | 20 | 0 | Declared | options (2) |
| [MediaStreamTrack Content Hints](https://w3c.github.io/mst-content-hint/) | 1 | 1 | 0 | 0 | Declared |  |
| [Modern Algorithms in the Web Cryptography API](https://wicg.github.io/webcrypto-modern-algos/) | 6 | 1 | 0 | 0 | Declared | promises (3), buffers (2), overloads (1), other types (1) |
| [Navigation Timing Level 2](https://w3c.github.io/navigation-timing/) | 48 | 44 | 42 | 0 | Declared | any value (4) |
| [Network Information API](https://wicg.github.io/netinfo/) | 7 | 7 | 0 | 0 | Declared |  |
| [Notifications API Standard](https://notifications.spec.whatwg.org/) | 31 | 19 | 18 | 0 | Declared | a worker (5), promises (3), options (2), values on types (2), any value (1) |
| [Observable](https://wicg.github.io/observable/) | 28 | 11 | 0 | 0 | Declared | callbacks (12), any value (4), promises (3), options (1) |
| [Orientation Sensor](https://w3c.github.io/orientation-sensor/) | 4 | 4 | 0 | 0 | Declared | options (2), other types (1) |
| [Page Lifecycle](https://wicg.github.io/page-lifecycle/) | 4 | 3 | 0 | 0 | Declared | a worker (1) |
| [Paint Timing](https://w3c.github.io/paint-timing/) | 4 | 3 | 4 | 0 | Declared | any value (1) |
| [Payment Request API](https://w3c.github.io/payment-request/) | 28 | 18 | 0 | 0 | Declared | promises (6), any value (3), options (3) |
| [Performance Timeline](https://w3c.github.io/performance-timeline/) | 17 | 14 | 16 | 0 | Declared | any value (1), options (1), callbacks (1), values on types (1) |
| [Permissions](https://w3c.github.io/permissions/) | 6 | 4 | 5 | 0 | Declared | any value (1), a worker (1) |
| [Permissions Policy](https://w3c.github.io/webappsec-permissions-policy/) | 6 | 6 | 0 | 0 | Declared |  |
| [Picture-in-Picture](https://w3c.github.io/picture-in-picture/) | 12 | 9 | 0 | 0 | Declared | promises (2), options (1) |
| [Pointer Events](https://w3c.github.io/pointerevents/) | 56 | 56 | 51 | 2 | Working | options (3) |
| [Pointer Lock 2.0](https://w3c.github.io/pointerlock/) | 7 | 6 | 7 | 0 | Declared | promises (1) |
| [Prerendering Revamped](https://wicg.github.io/nav-speculation/prerendering.html) | 3 | 3 | 0 | 0 | Declared |  |
| [Presentation API](https://w3c.github.io/presentation-api/) | 29 | 23 | 0 | 0 | Declared | promises (4), options (2), overloads (2) |
| [Prioritized Task Scheduling](https://wicg.github.io/scheduling-apis/) | 10 | 7 | 0 | 0 | Declared | options (3), promises (2) |
| [Private Click Measurement](https://privacycg.github.io/private-click-measurement/) | 1 | 1 | 0 | 0 | Declared |  |
| [Private State Token API](https://wicg.github.io/trust-token-api/) | 4 | 1 | 0 | 0 | Declared | promises (2), options (1) |
| [Prompt API](https://webmachinelearning.github.io/prompt-api/) | 34 | 21 | 0 | 0 | Declared | promises (8), options (5), any value (1), other types (1) |
| [Push API](https://w3c.github.io/push-api/) | 26 | 5 | 0 | 0 | Declared | a worker (13), promises (4), buffers (2), options (1), values on types (1) |
| [Region Capture](https://w3c.github.io/mediacapture-region/) | 3 | 1 | 0 | 0 | Declared | promises (2) |
| [Remote Playback API](https://w3c.github.io/remote-playback/) | 9 | 6 | 0 | 0 | Declared | promises (3) |
| [Reporting API](https://w3c.github.io/reporting/) | 4 | 2 | 4 | 0 | Declared | options (1), callbacks (1) |
| [requestIdleCallback()](https://w3c.github.io/requestidlecallback/) | 4 | 4 | 0 | 0 | Declared | options (1) |
| [Resize Observer Module Level 1](https://drafts.csswg.org/resize-observer-1/) | 11 | 11 | 10 | 0 | Declared | options (1) |
| [Resource Timing](https://w3c.github.io/resource-timing/) | 32 | 31 | 24 | 0 | Declared | any value (1) |
| [Save Data API](https://wicg.github.io/savedata/) | 1 | 1 | 0 | 0 | Declared |  |
| [Scalable Vector Graphics (SVG) 2](https://w3c.github.io/svgwg/svg2-draft/) | 300 | 276 | 282 | 0 | Declared | other types (25), options (6) |
| [Screen Capture](https://w3c.github.io/mediacapture-screen-share/) | 2 | 1 | 1 | 0 | Declared | promises (1) |
| [Screen Orientation](https://w3c.github.io/screen-orientation/) | 6 | 5 | 0 | 0 | Declared | promises (1) |
| [Screen Wake Lock API](https://w3c.github.io/screen-wake-lock/) | 6 | 4 | 6 | 0 | Declared | promises (2) |
| [Scroll-driven Animations Module Level 1](https://drafts.csswg.org/scroll-animations-1/) | 7 | 6 | 7 | 0 | Declared | options (2) |
| [Secure Payment Confirmation](https://w3c.github.io/secure-payment-confirmation/) | 2 | 0 | 0 | 0 | Not started | promises (2) |
| [Selection API](https://w3c.github.io/selection-api/) | 28 | 28 | 28 | 3 | Working | options (1) |
| [Server Timing](https://w3c.github.io/server-timing/) | 5 | 4 | 5 | 0 | Declared | any value (1) |
| [Service Workers Nightly](https://w3c.github.io/ServiceWorker/) | 82 | 17 | 40 | 0 | Declared | a worker (42), promises (22), any value (1) |
| [Soft Navigations and Interaction Contentful Paint](https://wicg.github.io/soft-navigations/) | 7 | 5 | 0 | 0 | Declared | any value (2) |
| [Storage Buckets API](https://wicg.github.io/storage-buckets/) | 13 | 4 | 0 | 0 | Declared | promises (9) |
| [Storage Standard](https://storage.spec.whatwg.org/) | 4 | 1 | 0 | 0 | Declared | promises (3) |
| [Streams Standard](https://streams.spec.whatwg.org/) | 58 | 38 | 57 | 0 | Declared | promises (12), any value (9), buffers (4), options (4), lists (1) |
| [SVG Animations](https://svgwg.org/specs/animations/) | 19 | 18 | 15 | 0 | Declared | other types (1) |
| [SVG Paths](https://svgwg.org/specs/paths/) | 8 | 8 | 3 | 0 | Declared | options (1) |
| [The HTML Geolocation Element](https://wicg.github.io/PEPC/geolocation-element.html) | 13 | 13 | 0 | 0 | Declared |  |
| [The Storage Access API](https://privacycg.github.io/storage-access/) | 2 | 0 | 2 | 0 | Not started | promises (2) |
| [Touch Events - Level 2](https://w3c.github.io/touch-events/) | 31 | 30 | 0 | 0 | Declared | options (2) |
| [Translator and Language Detector APIs](https://webmachinelearning.github.io/translation-api/) | 14 | 6 | 0 | 0 | Declared | promises (6), options (3) |
| [Trusted Types](https://w3c.github.io/trusted-types/dist/spec/) | 18 | 15 | 17 | 0 | Declared | any value (6), options (2) |
| [UI Events](https://w3c.github.io/uievents/) | 34 | 34 | 34 | 1 | Working | options (5), other types (1) |
| [URL Fragment Text Directives](https://wicg.github.io/scroll-to-text-fragment/) | 1 | 1 | 1 | 0 | Declared |  |
| [URL Pattern Standard](https://urlpattern.spec.whatwg.org/) | 12 | 11 | 12 | 0 | Declared | options (2), other types (2), overloads (1) |
| [URL Standard](https://url.spec.whatwg.org/) | 25 | 25 | 25 | 0 | Declared | other types (1) |
| [User Timing](https://w3c.github.io/user-timing/) | 7 | 5 | 7 | 0 | Declared | any value (2), options (2), other types (1) |
| [User-Agent Client Hints](https://wicg.github.io/ua-client-hints/) | 6 | 3 | 0 | 0 | Declared | options (2), promises (1) |
| [Vibration API](https://w3c.github.io/vibration/) | 1 | 1 | 0 | 0 | Declared |  |
| [VirtualKeyboard API](https://w3c.github.io/virtual-keyboard/) | 7 | 7 | 0 | 0 | Declared |  |
| [Web Animations Module Level 1](https://drafts.csswg.org/web-animations-1/) | 35 | 28 | 35 | 0 | Declared | options (5), any value (3), promises (2), overloads (1) |
| [Web Animations Module Level 2](https://drafts.csswg.org/web-animations-2/) | 29 | 29 | 8 | 0 | Declared | other types (2), options (1) |
| [Web App Launch Handler API](https://wicg.github.io/web-app-launch/) | 4 | 4 | 0 | 0 | Declared |  |
| [Web Audio API 1.1](https://webaudio.github.io/web-audio-api/) | 204 | 168 | 163 | 0 | Declared | options (27), buffers (11), promises (8), a worker (8), overloads (3), any value (1) |
| [Web Authentication: An API for accessing Public Key Credentials - Level 3](https://w3c.github.io/webauthn/) | 22 | 4 | 0 | 0 | Declared | buffers (8), options (6), promises (3), any value (1) |
| [Web Background Synchronization](https://wicg.github.io/background-sync/spec/) | 7 | 1 | 0 | 0 | Declared | a worker (4), promises (2) |
| [Web Cryptography API Level 2](https://w3c.github.io/webcrypto/) | 20 | 5 | 20 | 0 | Declared | buffers (8), promises (5), any value (2) |
| [Web IDL Standard](https://webidl.spec.whatwg.org/) | 32 | 32 | 29 | 0 | Declared | options (1) |
| [Web Install](https://wicg.github.io/install-element/) | 10 | 9 | 0 | 0 | Declared | options (1), promises (1) |
| [Web Locks API](https://w3c.github.io/web-locks/) | 5 | 3 | 5 | 0 | Declared | callbacks (1), promises (1) |
| [Web MIDI API](https://webaudio.github.io/web-midi-api/) | 22 | 18 | 0 | 0 | Declared | promises (3), options (2), buffers (1) |
| [Web Periodic Background Synchronization](https://wicg.github.io/periodic-background-sync/) | 7 | 1 | 0 | 0 | Declared | promises (3), a worker (3) |
| [Web Speech API](https://webaudio.github.io/web-speech-api/) | 87 | 80 | 0 | 0 | Declared | options (6), lists (1) |
| [Web-based Payment Handler API](https://w3c.github.io/web-based-payment-handler/) | 21 | 2 | 0 | 0 | Declared | a worker (18), promises (1) |
| [WebAssembly JavaScript Interface](https://webassembly.github.io/spec/js-api/) | 28 | 0 | 27 | 0 | Not started | types in others (24), buffers (3), values on types (1) |
| [WebAssembly Web API](https://webassembly.github.io/spec/web-api/) | 2 | 0 | 2 | 0 | Not started | promises (2) |
| [WebCodecs](https://w3c.github.io/webcodecs/) | 104 | 73 | 84 | 0 | Declared | options (23), promises (8), buffers (4), overloads (1) |
| [WebDriver](https://w3c.github.io/webdriver/) | 1 | 1 | 1 | 0 | Declared |  |
| [WebGL 2.0 Specification](https://registry.khronos.org/webgl/specs/latest/2.0/) | 368 | 359 | 368 | 0 | Declared | other types (26), overloads (10), any value (7), buffers (2) |
| [WebGL Specification](https://registry.khronos.org/webgl/specs/latest/1.0/) | 449 | 434 | 444 | 0 | Declared | other types (15), any value (10), buffers (4), overloads (3), options (2) |
| [WebGPU](https://gpuweb.github.io/gpuweb/) | 186 | 153 | 0 | 0 | Declared | options (29), promises (7), buffers (3), overloads (2), other types (1) |
| [WebHID Standard](https://hid.spec.whatwg.org/) | 24 | 11 | 0 | 0 | Declared | promises (5), options (4), buffers (3), a worker (1) |
| [WebOTP API](https://wicg.github.io/web-otp/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebRTC Encoded Transform](https://w3c.github.io/webrtc-encoded-transform/) | 32 | 9 | 0 | 0 | Declared | a worker (10), options (9), promises (3), buffers (2), any value (1), 64-bit integers (1), other types (1) |
| [WebRTC Extensions](https://w3c.github.io/webrtc-extensions/) | 17 | 11 | 0 | 0 | Declared | options (5), promises (2) |
| [WebRTC: Real-Time Communication in Browsers](https://w3c.github.io/webrtc-pc/) | 161 | 130 | 0 | 0 | Declared | options (28), promises (9), buffers (1), overloads (1) |
| [WebSerial Standard](https://serial.spec.whatwg.org/) | 17 | 8 | 0 | 0 | Declared | promises (6), options (2), a worker (1) |
| [WebSockets Standard](https://websockets.spec.whatwg.org/) | 21 | 21 | 21 | 0 | Declared | options (1), other types (1) |
| [WebTransport](https://w3c.github.io/webtransport/) | 42 | 30 | 0 | 0 | Declared | promises (10), options (4), buffers (1), values on types (1) |
| [WebUSB API](https://usb.spec.whatwg.org/) | 79 | 57 | 0 | 0 | Declared | promises (12), buffers (8), options (4), a worker (1) |
| [WebVTT: The Web Video Text Tracks Format](https://w3c.github.io/webvtt/) | 21 | 21 | 9 | 0 | Declared |  |
| [WebXR Anchors Module](https://immersive-web.github.io/anchors/) | 9 | 4 | 0 | 0 | Declared | promises (5) |
| [WebXR Augmented Reality Module - Level 1](https://immersive-web.github.io/webxr-ar-module/) | 3 | 3 | 0 | 0 | Declared |  |
| [WebXR Depth Sensing Module](https://immersive-web.github.io/depth-sensing/) | 20 | 18 | 0 | 0 | Declared | buffers (1), options (1) |
| [WebXR Device API](https://immersive-web.github.io/webxr/) | 96 | 80 | 0 | 0 | Declared | options (8), promises (6), buffers (5) |
| [WebXR DOM Overlays Module](https://immersive-web.github.io/dom-overlays/) | 2 | 1 | 0 | 0 | Declared | options (1) |
| [WebXR Gamepads Module - Level 1](https://immersive-web.github.io/webxr-gamepads-module/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebXR Hand Input Module - Level 1](https://immersive-web.github.io/webxr-hand-input/) | 8 | 6 | 0 | 0 | Declared | buffers (2) |
| [WebXR Hit Test Module](https://immersive-web.github.io/hit-test/) | 13 | 10 | 0 | 0 | Declared | options (2), buffers (1), overloads (1) |
| [WebXR Layers API Level 1](https://immersive-web.github.io/layers/) | 68 | 66 | 0 | 0 | Declared | options (10) |
| [WebXR Lighting Estimation API Level 1](https://immersive-web.github.io/lighting-estimation/) | 9 | 7 | 0 | 0 | Declared | buffers (1), promises (1) |
| [WebXR Plane Detection Module](https://immersive-web.github.io/plane-detection/) | 7 | 6 | 0 | 0 | Declared | promises (1) |
| [WebXR Raw Camera Access Module](https://immersive-web.github.io/raw-camera-access/) | 4 | 4 | 0 | 0 | Declared |  |
| [Window Controls Overlay](https://wicg.github.io/window-controls-overlay/) | 7 | 6 | 0 | 0 | Declared | options (1) |
| [Window Management](https://w3c.github.io/window-management/) | 20 | 15 | 0 | 0 | Declared | promises (5) |
| [Writing Assistance APIs](https://webmachinelearning.github.io/writing-assistance-apis/) | 42 | 30 | 0 | 0 | Declared | promises (12), options (3) |
| [XMLHttpRequest Standard](https://xhr.spec.whatwg.org/) | 43 | 42 | 43 | 0 | Declared | overloads (3), any value (1), options (1), other types (1) |

## In none

These are drafts, or behind a setting, or only for a browser's extensions.

| API | Members | Declared | In browsers | Tested | | Waits for |
| --- | --: | --: | --: | --: | --- | --- |
| [Accelerated Shape Detection in Images](https://wicg.github.io/shape-detection-api/) | 5 | 2 | 0 | 0 | Declared | promises (3), options (2) |
| [Accelerated Text Detection in Images](https://wicg.github.io/shape-detection-api/text.html) | 4 | 1 | 0 | 0 | Declared | promises (2), options (1) |
| [Ambient Light Sensor](https://w3c.github.io/ambient-light/) | 2 | 2 | 0 | 0 | Declared | options (1) |
| [Attribution Level 1](https://w3c.github.io/attribution/) | 4 | 2 | 0 | 0 | Declared | options (2) |
| [Audio Session](https://w3c.github.io/audio-session/) | 4 | 4 | 0 | 0 | Declared |  |
| [Autofill Event](https://wicg.github.io/autofill-event/) | 3 | 1 | 0 | 0 | Declared | options (2), callbacks (1) |
| [Captured Mouse Events](https://screen-share.github.io/captured-mouse-events/) | 4 | 4 | 0 | 0 | Declared | options (1) |
| [Compatibility Standard](https://compat.spec.whatwg.org/) | 3 | 3 | 0 | 0 | Declared |  |
| [Connection Allowlists](https://w3c.github.io/connection-allowlists/) | 1 | 1 | 0 | 0 | Declared |  |
| [Contact Picker API](https://w3c.github.io/contact-picker/) | 14 | 11 | 0 | 0 | Declared | promises (2), any value (1) |
| [Container Timing API](https://w3c.github.io/container-timing/) | 18 | 16 | 0 | 0 | Declared | any value (2) |
| [Content Index](https://wicg.github.io/content-index/spec/) | 7 | 1 | 0 | 0 | Declared | a worker (3), promises (2), options (1) |
| [Cross-Origin Storage](https://wicg.github.io/cross-origin-storage/) | 2 | 1 | 0 | 0 | Declared | options (1) |
| [CSS Animation Worklet API](https://drafts.css-houdini.org/css-animationworklet-1/) | 8 | 2 | 0 | 0 | Declared | a worker (5), any value (1), values on types (1) |
| [CSS Color Module Level 5](https://drafts.csswg.org/css-color-5/) | 4 | 4 | 0 | 0 | Declared |  |
| [CSS Images Module Level 4](https://drafts.csswg.org/css-images-4/) | 1 | 0 | 0 | 0 | Not started | values on types (1) |
| [CSS Layout API Level 1](https://drafts.css-houdini.org/css-layout-api-1/) | 35 | 0 | 0 | 0 | Not started | a worker (34), values on types (1) |
| [CSS Overscroll Behavior Module Level 2](https://drafts.csswg.org/css-overscroll-2/) | 9 | 9 | 0 | 0 | Declared | options (1) |
| [CSS Parser API](https://wicg.github.io/css-parser-api/) | 24 | 20 | 0 | 0 | Declared | promises (4), options (1) |
| [CSS Regions Module Level 1](https://drafts.csswg.org/css-regions-1/) | 9 | 9 | 0 | 0 | Declared |  |
| [CSS Spatial Navigation Module Level 1](https://drafts.csswg.org/css-spatial-nav-1/) | 7 | 7 | 0 | 0 | Declared | options (3) |
| [Device Attributes API](https://wicg.github.io/WebApiDevice/device_attributes/) | 5 | 0 | 0 | 0 | Not started | promises (5) |
| [Digital Goods API](https://wicg.github.io/digital-goods/) | 5 | 0 | 0 | 0 | Not started | promises (5) |
| [Fenced Frame](https://wicg.github.io/fenced-frame/) | 18 | 15 | 0 | 0 | Declared | options (2), promises (2), other types (1) |
| [Font Metrics API Level 1](https://drafts.css-houdini.org/font-metrics-api-1/) | 20 | 20 | 0 | 0 | Declared |  |
| [Handwriting Recognition API](https://wicg.github.io/handwriting-recognition/) | 13 | 8 | 0 | 0 | Declared | options (5), promises (1) |
| [HTML Media Capture](https://w3c.github.io/html-media-capture/) | 1 | 1 | 0 | 0 | Declared |  |
| [IceTransport Extensions for WebRTC](https://w3c.github.io/webrtc-ice/) | 7 | 7 | 0 | 0 | Declared | options (3) |
| [Magnetometer](https://w3c.github.io/magnetometer/) | 11 | 11 | 0 | 0 | Declared | options (2) |
| [MathML Core](https://w3c.github.io/mathml-core/) | 2 | 2 | 0 | 0 | Declared |  |
| [Measure Memory API](https://wicg.github.io/performance-measure-memory/) | 1 | 0 | 0 | 0 | Not started | promises (1) |
| [Media Queries Level 5](https://drafts.csswg.org/mediaqueries-5/) | 14 | 13 | 0 | 0 | Declared | promises (1) |
| [MediaStreamTrack Insertable Media Processing using Streams](https://w3c.github.io/mediacapture-transform/) | 9 | 1 | 0 | 0 | Declared | a worker (8) |
| [Pointer-driven Animations Module Level 1](https://drafts.csswg.org/pointer-animations-1/) | 3 | 3 | 0 | 0 | Declared | options (1) |
| [Portals](https://wicg.github.io/portals/) | 15 | 11 | 0 | 0 | Declared | any value (3), options (1), promises (1) |
| [Proofreader API](https://webmachinelearning.github.io/proofreader-api/) | 7 | 4 | 0 | 0 | Declared | promises (3) |
| [Proximity Sensor](https://w3c.github.io/proximity/) | 4 | 4 | 0 | 0 | Declared | options (1) |
| [Relinquishing Permissions](https://wicg.github.io/permissions-revoke/) | 1 | 0 | 0 | 0 | Not started | any value (1) |
| [Requesting Permissions](https://wicg.github.io/permissions-request/) | 1 | 0 | 0 | 0 | Not started | any value (1) |
| [Test Utils Standard](https://testutils.spec.whatwg.org/) | 1 | 0 | 0 | 0 | Not started | promises (1) |
| [The <model> element](https://immersive-web.github.io/model-element/) | 15 | 13 | 0 | 0 | Declared | promises (2) |
| [The Capture-Handle Actions Mechanism](https://w3c.github.io/mediacapture-handle/actions/) | 6 | 5 | 0 | 0 | Declared | options (1), promises (1) |
| [Viewport Capture](https://w3c.github.io/mediacapture-viewport/) | 1 | 0 | 0 | 0 | Not started | promises (1) |
| [Web Bluetooth](https://bluetooth.spec.whatwg.org/) | 73 | 47 | 0 | 0 | Declared | promises (18), buffers (6), options (2), any value (1) |
| [Web Bluetooth Scanning](https://bluetooth.spec.whatwg.org/scanning.html) | 18 | 15 | 0 | 0 | Declared | any value (2), buffers (2), options (2), promises (1) |
| [Web Extensions](https://w3c.github.io/webextensions/specification/) | 10 | 2 | 0 | 0 | Declared | promises (5), callbacks (3) |
| [Web Neural Network API](https://webmachinelearning.github.io/webnn/) | 121 | 110 | 0 | 0 | Declared | options (102), promises (3), buffers (1), overloads (1) |
| [Web NFC](https://w3c-cg.github.io/web-nfc/) | 19 | 12 | 0 | 0 | Declared | options (3), promises (3), buffers (1) |
| [Web Share API](https://w3c.github.io/web-share/) | 2 | 1 | 0 | 0 | Declared | options (1), promises (1) |
| [WebGL ANGLE_instanced_arrays Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/ANGLE_instanced_arrays/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL EXT_blend_minmax Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_blend_minmax/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebGL EXT_clip_control Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_clip_control/) | 7 | 7 | 0 | 0 | Declared |  |
| [WebGL EXT_color_buffer_half_float Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_color_buffer_half_float/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL EXT_depth_clamp Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_depth_clamp/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebGL EXT_disjoint_timer_query Extension Specification](https://registry.khronos.org/webgl/extensions/EXT_disjoint_timer_query/) | 15 | 13 | 0 | 0 | Declared | any value (2) |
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
| [WebGL WEBGL_lose_context Khronos Ratified Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_lose_context/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebGL WEBGL_multi_draw Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_multi_draw/) | 4 | 4 | 0 | 0 | Declared | other types (4) |
| [WebGL WEBGL_multi_draw_instanced_base_vertex_base_instance Extension Draft Specification](https://registry.khronos.org/webgl/extensions/WEBGL_multi_draw_instanced_base_vertex_base_instance/) | 2 | 2 | 0 | 0 | Declared | other types (2) |
| [WebGL WEBGL_polygon_mode Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_polygon_mode/) | 5 | 5 | 0 | 0 | Declared |  |
| [WebGL WEBGL_provoking_vertex Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_provoking_vertex/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebGL WEBGL_shader_pixel_local_storage Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_shader_pixel_local_storage/) | 25 | 24 | 0 | 0 | Declared | other types (3), any value (1) |
| [WebGL WEBGL_stencil_texturing Extension Specification](https://registry.khronos.org/webgl/extensions/WEBGL_stencil_texturing/) | 2 | 2 | 0 | 0 | Declared |  |
| [WebMCP](https://webmachinelearning.github.io/webmcp/) | 21 | 13 | 0 | 0 | Declared | any value (3), options (3), promises (3), other types (1) |
| [WebRTC Priority Control API](https://w3c.github.io/webrtc-priority/) | 1 | 1 | 0 | 0 | Declared |  |
| [WebXR Body Tracking Module - Level 1](https://immersive-web.github.io/body-tracking/) | 4 | 4 | 0 | 0 | Declared |  |
| [WebXR Mesh Detection Module](https://immersive-web.github.io/real-world-meshing/) | 6 | 4 | 0 | 0 | Declared | buffers (2) |
| [WebXR/WebGPU Binding Module - Level 1](https://immersive-web.github.io/webxr-webgpu-binding/) | 15 | 14 | 0 | 0 | Declared | options (6) |
| [window.browser](https://w3c.github.io/webextensions/specification/window.browser.html) | 2 | 1 | 0 | 0 | Declared | a worker (1) |

## See also

- [`browser`](../browser/): how to use them.
