// The `websocket` module's leaves, over the browser's own `WebSocket` (see
// docs/design/websocket.md). Loaded only when a program uses the module. All assignments are
// idempotent so the same file may be embedded multiple times.
//
// A program knows a connection by a number, as it does natively. What arrives is queued here
// until it's received, and those waiting to receive are queued when there's nothing. The
// last thing queued is the connection's end, and taking it forgets the connection.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.WebSocket =
  Duckstruct.Lib.WebSocket ||
  (function () {
    // { socket, arrived, waiting, ended, max }, by number.
    var open = new Map();
    var last = 0;
    var none = new Uint8Array(0);
    var token = /^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/;

    function good(n, text, data) {
      return { ok: true, n: n, data: data || none, text: text || "" };
    }
    function bad(n, text) {
      return { ok: false, n: n, data: none, text: text };
    }
    function nothing() {}

    // A task the browser does, which `stop` takes back in a program that can cancel one.
    function task(begin, stop) {
      if (!Duckstruct.Lib.Tasks) return new Promise(begin);
      return Duckstruct.Lib.Tasks.leaf(begin, stop);
    }

    // Queues `what` for the next to receive, or gives it to who's waiting. After the
    // connection's end, nothing more is.
    function arrive(handle, what, end) {
      var c = open.get(handle);
      if (!c || c.ended) return;
      c.ended = end;
      if (c.waiting.length === 0) {
        c.arrived.push(what);
        return;
      }
      c.waiting.shift()(what);
      if (end) forget(handle);
    }

    function forget(handle) {
      var c = open.get(handle);
      open.delete(handle);
      c.waiting.forEach(function (done) {
        done(bad(0, "CLOSED"));
      });
    }

    function longer(text, max) {
      return text.length > max || (text.length * 3 > max && new TextEncoder().encode(text).length > max);
    }

    function message(handle, data) {
      var c = open.get(handle);
      if (!c || c.ended) return;
      var text = typeof data === "string";
      if (c.max > 0 && (text ? longer(data, c.max) : data.byteLength > c.max)) {
        arrive(handle, bad(0, "LARGE"), true);
        c.socket.close();
      } else {
        arrive(handle, text ? good(1, data) : good(2, "", new Uint8Array(data)), false);
      }
    }

    // `url`'s host and port, as an address.
    function address(url) {
      return url.hostname + ":" + (url.port || (url.protocol === "wss:" ? "443" : "80"));
    }

    return {
      // What's wrong has a number: 1 is the URL, 2 is that it took too long (with the address),
      // and 0 anything else.
      connect: function (written, protocols, timeout, max) {
        var url;
        try {
          if (!/^wss?:\/\//i.test(written)) throw null;
          url = new URL(written);
        } catch (e) {
          return Promise.resolve(bad(1, ""));
        }
        var wrong = protocols.find(function (p) {
          return !token.test(p);
        });
        if (wrong !== undefined) {
          return Promise.resolve(bad(0, "`" + wrong + "` can't be the name of a protocol"));
        }
        var socket;
        try {
          url.hash = "";
          socket = new WebSocket(url.href, protocols);
        } catch (e) {
          return Promise.resolve(bad(0, e.message));
        }
        socket.binaryType = "arraybuffer";
        var handle = ++last;
        var timer;
        function give_up() {
          clearTimeout(timer);
          socket.onopen = socket.onclose = null;
          socket.onerror = nothing;
          socket.close();
        }
        return task(function (done) {
          if (timeout > 0) {
            timer = setTimeout(
              function () {
                give_up();
                done(bad(2, address(url)));
              },
              Math.min(timeout, 2147483647),
            );
          }
          // (The browser tells the console why, but not the page.) A browser follows the error
          // with a close, but Node's `WebSocket` may stop at the error, still connecting, when
          // the server turns the handshake down: either one is the end of trying.
          function failed() {
            give_up();
            done(bad(0, "the browser couldn't connect"));
          }
          socket.onerror = socket.onclose = failed;
          socket.onopen = function () {
            clearTimeout(timer);
            socket.onerror = nothing;
            open.set(handle, { socket: socket, arrived: [], waiting: [], ended: false, max: max });
            socket.onmessage = function (e) {
              message(handle, e.data);
            };
            socket.onclose = function (e) {
              // 1006 is the browser's own, for a connection that ended without a close.
              arrive(handle, e.code === 1006 ? bad(0, "END") : good(e.code, e.reason), true);
            };
            done(good(handle, socket.protocol));
          };
        }, give_up);
      },

      // A message's kind, 1 for text and 2 for bytes, or the code it was closed with.
      receive: function (handle) {
        var c = open.get(handle);
        if (!c) return Promise.resolve(bad(0, "CLOSED"));
        var waits;
        return task(
          function (done) {
            if (c.arrived.length === 0) {
              waits = done;
              c.waiting.push(done);
              return;
            }
            done(c.arrived.shift());
            if (c.ended && c.arrived.length === 0) forget(handle);
          },
          function () {
            c.waiting = c.waiting.filter(function (w) {
              return w !== waits;
            });
          },
        );
      },

      // `data` is a string, for a text message, or bytes.
      send: function (handle, data) {
        var c = open.get(handle);
        if (!c) return Promise.resolve(bad(0, "CLOSED"));
        if (c.socket.readyState !== 1) return Promise.resolve(bad(0, "END"));
        c.socket.send(data);
        return Promise.resolve(good(0));
      },

      // Whether the other side closed it too, in the time there is.
      finish: function (handle, code, reason, ms) {
        var c = open.get(handle);
        if (!c) return Promise.resolve(bad(0, "CLOSED"));
        var socket = c.socket;
        var timer, ended;
        function leave() {
          clearTimeout(timer);
          socket.removeEventListener("close", ended);
        }
        return task(function (done) {
          function end(clean) {
            leave();
            if (open.has(handle)) forget(handle);
            done(clean ? good(0) : bad(0, "END"));
          }
          ended = function (e) {
            end(e.code !== 1006);
          };
          // It has closed already.
          if (socket.readyState === 3) return end(false);
          socket.addEventListener("close", ended);
          timer = setTimeout(function () {
            end(false);
          }, ms);
          socket.close(code, reason);
        }, leave);
      },

      // Closes it now: 1, or 0 if it was closed.
      close: function (handle) {
        var c = open.get(handle);
        if (!c) return 0;
        c.ended = true;
        forget(handle);
        c.socket.close(1000);
        return 1;
      },

      // In a function `sync` runs, nothing else does, so nothing can arrive.
      blocked: function () {
        throw new Error("`sync` can't wait for a WebSocket in JavaScript: use `await`");
      },
    };
  })();
