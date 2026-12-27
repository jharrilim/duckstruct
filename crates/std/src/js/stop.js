// What ends a program that can't go on: an index out of range, an integer that overflows, a
// `?` that fails at the top level. With whatever calls it (see `js_runtime_for_ids`). All
// assignments are idempotent so the same file may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
// Ends the program, with `message` on stderr and status 1, where it's a process (the
// Playground stands in for `process`). A page can't be ended: the code that's running is, by
// an error nothing catches, which the console says and `window`'s `error` event tells of.
Duckstruct.Lib.stop =
  Duckstruct.Lib.stop ||
  function (message) {
    // (Some bundlers give a page a `process`, that can't exit.)
    if (typeof process === "object" && process && typeof process.exit === "function") {
      console.error(message);
      process.exit(1);
    }
    var stopped = new Error(message);
    // (`browser`'s `attempt` lets it go on.)
    stopped.__ds_stopped = true;
    throw stopped;
  };
