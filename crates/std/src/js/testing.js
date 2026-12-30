// The `testing` module's runtime: whose turn it is among a file's tests. `testing.c` is the
// same for native programs, and what both print is read by `ds test`
// (crates/cli/src/commands/test.rs). Loaded only when a program uses it. All assignments are
// idempotent so the same file may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Testing =
  Duckstruct.Lib.Testing ||
  (function () {
    var env = (typeof process === "object" && process.env) || {};
    // The word its own lines start with, and which tests to run.
    var word = env.DS_TEST_WORD || "";
    var from = Number(env.DS_TEST_FROM || 0);
    var only = env.DS_TEST_ONLY || "";
    var benchmarks = !!env.DS_TEST_BENCHMARKS;

    var CASE = 0;
    var GROUP = 1;
    var AFTER = 2;
    var BENCHMARK = 3;
    // The groups around what's going on, innermost last. Each has the tests and groups added
    // to it, how many have had their turn, and what to do after them.
    var groups = [{ path: "", added: [], next: 0, after: [] }];
    var collecting = true;
    var running = false;
    // How many tests have been reached, and how many `with let`s the code is in.
    var count = 0;
    var within = 0;

    function say(line) {
      console.log(word + " " + line);
    }

    function advance() {
      for (;;) {
        var group = groups[groups.length - 1];
        if (group.next < group.added.length) {
          var it = group.added[group.next++];
          var name = group.path + it.name;
          if (it.what === GROUP) {
            groups.push({ path: name + " > ", added: [], next: 0, after: [] });
            collecting = true;
            say("group " + name);
            return it.go(true);
          }
          var wanted = count++ >= from && name.indexOf(only) >= 0;
          if (wanted) {
            running = true;
            say("start " + (count - 1) + " " + name);
            console.error(word);
            return it.go(true);
          }
          it.go(false);
        } else if (group.after.length) {
          return group.after.pop().go(true);
        } else {
          groups.pop();
          if (!groups.length) return say("done");
        }
      }
    }

    return {
      turn: function (name, what) {
        name = name.replace(/\n/g, " ");
        if (!collecting) {
          Duckstruct.Lib.stop(
            what === AFTER
              ? "`after` is called by a test that's running: call it in the test's group"
              : "`" + name + "` is added by a test that's running: add it in its group",
          );
        }
        if (within > 0 && what !== AFTER) {
          Duckstruct.Lib.stop(
            "`" +
              name +
              "` is added inside `with let`, which closes its value before the test runs: use `let`, and close it in `after`",
          );
        }
        if (what === CASE && benchmarks) {
          Duckstruct.Lib.stop(
            "`" +
              name +
              "` is a test, which `ds bench` doesn't run: add a benchmark, with `bench::case`",
          );
        }
        if (what === BENCHMARK && !benchmarks) {
          Duckstruct.Lib.stop(
            "`" +
              name +
              "` is a benchmark, which only `ds bench` runs: add a test, with `testing::case`",
          );
        }
        return new Promise(function (resolve) {
          var it = {
            name: name,
            what: what,
            go: function (ok) {
              resolve({ ok: ok, n: 0, data: new Uint8Array(0), text: "" });
            },
          };
          var group = groups[groups.length - 1];
          (what === AFTER ? group.after : group.added).push(it);
        });
      },
      ended: function () {
        if (running) say("end");
        running = false;
        collecting = false;
        advance();
        return 0;
      },
      within: function (change) {
        within += change;
        return within;
      },
      // (Only native programs are compared.)
      paired: function () {
        return 0;
      },
      await_turn: function () {
        return 0;
      },
      sample: function (rounds, ms) {
        say("sample " + rounds + " " + ms);
        return 0;
      },
    };
  })();
