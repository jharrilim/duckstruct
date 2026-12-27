// Tasks that can be cancelled (see docs/design/cancelling.md): a promise can't be stopped, so
// an async function that has been cancelled stops itself, at an `await`. Loaded only when a
// program can cancel one (it uses `time`'s `within` or `task`'s `race`), whose async
// functions then run through `run`, and their `await`s through `wait` and `on`. All
// assignments are idempotent so the same file may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Tasks =
  Duckstruct.Lib.Tasks ||
  (function () {
    // Thrown out of a task that has been cancelled, and by its promise.
    var CANCELLED = { __ds_cancelled: true };
    // The task whose code is running: { starter, started, cancelled, stop, held }. `stop`
    // ends what it's waiting for; `held` is while it's cancelled, but those it started have
    // yet to end.
    var current = null;
    // The errors that ended a task, and were told of (as a promise nobody caught).
    var told = new WeakSet();

    function start(stop) {
      var task = { starter: current, started: new Set(), cancelled: false, stop: stop };
      if (current) current.started.add(task);
      return task;
    }

    // A task that ends hands those it started that are still going to the one that started
    // it, which may have been given them.
    function end(task) {
      var starter = task.starter;
      if (starter) {
        starter.started.delete(task);
        if (starter.held && starter.started.size === 0) release(starter);
      }
      task.started.forEach(function (child) {
        child.starter = starter;
        if (starter) starter.started.add(child);
      });
      task.started.clear();
      task.starter = null;
      task.ended = true;
    }

    function cancel(task) {
      if (task.cancelled || task.ended) return;
      task.cancelled = true;
      // Those it started first, so what's open inside closes before what's outside.
      task.held = true;
      Array.from(task.started).forEach(cancel);
      if (task.held && task.started.size === 0) release(task);
    }

    function release(task) {
      task.held = false;
      if (task.stop) task.stop();
    }

    // The promise of a task the system does (a timer), which `stop` takes back.
    function leaf(begin, stop) {
      var task = start(function () {
        stop();
        end(task);
      });
      var promise = new Promise(begin);
      promise.__ds_task = task;
      promise.then(function () {
        end(task);
      });
      return promise;
    }

    return {
      leaf: leaf,
      // An async function's call: `body` run as a task of its own.
      run: function (body) {
        var task = start(null);
        var before = current;
        current = task;
        var promise;
        try {
          promise = body(task);
        } finally {
          current = before;
        }
        promise.__ds_task = task;
        promise.then(
          function () {
            end(task);
          },
          function (e) {
            end(task);
            // Nobody has to look at a task that was cancelled. An error is told once, not
            // again by each task that was waiting for the one it's from.
            if (e === CANCELLED || told.has(e)) return;
            if (e !== null && typeof e === "object") told.add(e);
            throw e;
          },
        );
        return promise;
      },
      // `await value` in `task` is `on(task, await wait(task, value))`: what `value`
      // promises, unless `task` is cancelled first. Waiting for a task that was cancelled
      // cancels this one too: there's no value to go on with.
      wait: function (task, value) {
        return new Promise(function (go, leave) {
          task.stop = function () {
            leave(CANCELLED);
          };
          Promise.resolve(value).then(go, function (e) {
            if (e === CANCELLED) cancel(task);
            leave(e);
          });
        });
      },
      // `task`'s code goes on, with `value`.
      on: function (task, value) {
        task.stop = null;
        if (task.cancelled) throw CANCELLED;
        current = task;
        return value;
      },
      // Nobody will wait for what `value` promises: it isn't cancelled with the task that
      // started it.
      letGo: function (value) {
        var task = value && value.__ds_task;
        if (task && task.starter) {
          task.starter.started.delete(task);
          task.starter = null;
        }
        return value;
      },
      // `time`'s `within`: a task that ends when the one `promise` is of does, or after `ms`
      // milliseconds with that one cancelled: once it has ended, so what it opened is closed.
      within: function (ms, promise) {
        var timer;
        var inTime = true;
        var task = promise.__ds_task;
        return leaf(
          function (done) {
            function ended() {
              clearTimeout(timer);
              done({ ok: inTime });
            }
            promise.then(ended, ended);
            // (The longest a timer can be set for: a longer one would go off at once.)
            timer = setTimeout(
              function () {
                inTime = false;
                cancel(task);
              },
              ms > 0 ? Math.min(Math.ceil(ms) + 1, 2147483647) : 0,
            );
          },
          function () {
            clearTimeout(timer);
          },
        );
      },
      // `task`'s `race`: a task that ends when the first of `promises` does, with which one
      // as `n`, once the others are cancelled and have ended. Cancelling it cancels them all.
      race: function (promises) {
        var over = false;
        function cancelAll(except, then) {
          var left = 1;
          function one() {
            if (--left === 0) then();
          }
          promises.forEach(function (p) {
            var task = p && p.__ds_task;
            if (p === except || !task || task.ended) return;
            cancel(task);
            // (One the system does has ended now; one with code of its own ends when it
            // gets to go on.)
            if (task.ended) return;
            left++;
            p.then(one, one);
          });
          one();
        }
        return leaf(
          function (done) {
            promises.forEach(function (p, i) {
              function ended() {
                if (over) return;
                over = true;
                cancelAll(p, function () {
                  done({ ok: true, n: i });
                });
              }
              Promise.resolve(p).then(ended, ended);
            });
          },
          function () {
            if (over) return;
            over = true;
            cancelAll(null, function () {});
          },
        );
      },
      // The program's top level, which nothing can cancel but waiting for a task that was.
      top: function (body) {
        this.run(body).catch(function (e) {
          if (e !== CANCELLED) return;
          Duckstruct.Lib.stop("waited for a task that was cancelled");
        });
      },
    };
  })();
