// What the browser wants a class of the program's for, made of an object of its functions
// (docs/design/browser.md, step 6): an element's, and an audio processor's. Loaded, after `cross.js`,
// only when a program makes one. All assignments are idempotent so the same file may be embedded
// multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Classes =
  Duckstruct.Lib.Classes ||
  (function () {
    // The browser's name for each method of an element's class, by its own. It looks for them when
    // the class is defined, so one has only those the program gives.
    var CALLED = {
      connected: "connectedCallback",
      disconnected: "disconnectedCallback",
      moved: "connectedMoveCallback",
      adopted: "adoptedCallback",
      attributeChanged: "attributeChangedCallback",
      formAssociated: "formAssociatedCallback",
      formDisabled: "formDisabledCallback",
      formReset: "formResetCallback",
      formRestored: "formStateRestoreCallback",
    };
    // How many arguments the browser calls each with, where there are some.
    var TAKES = { adopted: 2, attributeChanged: 3, formAssociated: 1, formDisabled: 1, formRestored: 2 };

    return {
      define: function (registry, name, its, options) {
        // (One that extends a kind of element there is has that one's class.)
        var tag = options && options.extends;
        var Base = tag ? document.createElement(tag).constructor : HTMLElement;
        var kept = new WeakMap();
        class Element extends Base {
          constructor() {
            super();
            if (its.start) kept.set(this, its.start(this));
          }
        }
        Element.observedAttributes = its.observed || [];
        Element.formAssociated = !!its.isFormAssociated;
        Element.disabledFeatures = its.disabledFeatures || [];
        Object.keys(CALLED).forEach(function (key) {
          if (!its[key]) return;
          Element.prototype[CALLED[key]] = function () {
            var given = Array.prototype.slice.call(arguments, 0, TAKES[key] || 0);
            its[key].apply(undefined, [this].concat(given, [kept.get(this)]));
          };
        });
        registry.define(name, Element, options);
      },
      registerProcessor: function (scope, name, its) {
        class Processor extends AudioWorkletProcessor {
          static get parameterDescriptors() {
            return its.parameters || [];
          }
          constructor(options) {
            super();
            if (its.start) this.kept = its.start(this.port, options);
          }
          process(inputs, outputs, parameters) {
            var made = its.process(inputs, outputs, parameters, this.kept);
            if ("state" in made) this.kept = made.state;
            (made.outputs || []).forEach(function (channels, i) {
              channels.forEach(function (samples, j) {
                var to = outputs[i] && outputs[i][j];
                // (More than there's room for isn't heard.)
                if (to) to.set(samples.length > to.length ? samples.subarray(0, to.length) : samples);
              });
            });
            return !made.done;
          }
        }
        scope.registerProcessor(name, Processor);
      },
    };
  })();
