// The `time` module's timer. Loaded only when a program uses it. All assignments are
// idempotent so the same file may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Time =
  Duckstruct.Lib.Time ||
  (function () {
    // The longest a timer can be set for: a longer one would go off at once.
    var longest = 2147483647;

    function after(ms, done) {
      if (ms > longest) {
        setTimeout(function () {
          after(ms - longest, done);
        }, longest);
      } else {
        // A timer can go off a little early.
        setTimeout(done, ms > 0 ? Math.ceil(ms) + 1 : 0);
      }
    }

    return {
      // A promise of nothing, kept after `ms` milliseconds.
      sleep: function (ms) {
        return new Promise(function (done) {
          after(ms, done);
        });
      },
      // For `sync`: nothing else runs meanwhile, and there's no way here to wait but to keep
      // looking at the time.
      sleepSync: function (ms) {
        var end = Date.now() + ms;
        while (Date.now() < end) {}
      },
    };
  })();
