// The `net` module's leaves on Node: TCP connections and servers, and UDP sockets, each a
// handle (a number) into a table here. Each async leaf gives a promise of `{ ok, n, data,
// text }` (see crates/std/src/net.rs), and never rejects: failures are `ok: false` with
// Node's error code in `text`, or `CLOSED` for a handle that's been closed. A datagram
// received has its sender in `text`.
//
// A connection keeps the bytes that have arrived and no read has taken yet, and its
// waiting reads in order, so line and length reads mix without losing data. It reads from
// the socket only while a read waits (it's paused otherwise), so a slow reader leaves data
// with the system rather than piling it up here. An idle socket or server doesn't keep the
// program running: each is `ref`'d only while something waits on it.
//
// A UDP socket can't be paused on Node, so datagrams that arrive while no receive waits
// are kept, up to `KEPT_DATAGRAMS`; past that they're dropped, as the system drops them
// when its own buffer is full (UDP promises no delivery).
//
// Loaded only when a program uses `net`. All assignments are idempotent so the same file
// may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Net =
  Duckstruct.Lib.Net ||
  (function () {
    var net = require("net");
    var dns = require("dns");
    var dgram = require("dgram");
    var KEPT_DATAGRAMS = 1024;
    var EMPTY = new Uint8Array(0);
    // The most one `read()` gives.
    var READ_MAX = 65536;
    var handles = new Map();
    var next = 1;

    function ok(n, data, text) {
      return { ok: true, n: n, data: data || EMPTY, text: text || "" };
    }
    function fail(code) {
      return { ok: false, n: 0, data: EMPTY, text: String(code || "EIO") };
    }
    var END = { ok: true, n: 1, data: EMPTY, text: "" };

    // Bytes of our own, not a view of Node's buffer (bytes are never changed once made).
    function own(view) {
      return new Uint8Array(view);
    }

    // `[v6]:port` or `v4:port`.
    function show(address, port) {
      if (address === undefined) return "";
      return (address.indexOf(":") >= 0 ? "[" + address + "]" : address) + ":" + port;
    }

    function refresh(entry) {
      var busy = entry.reads.length > 0 || entry.writing > 0;
      if (busy) entry.socket.ref();
      else entry.socket.unref();
      if (entry.reads.length > 0 && !entry.eof) entry.socket.resume();
      else entry.socket.pause();
    }

    // What the first waiting read `r` takes from what's arrived, or null to wait for more.
    function take(entry, r) {
      var buf = entry.buf;
      if (r.mode === 0) {
        if (buf.length > 0) {
          var n = Math.min(buf.length, READ_MAX);
          entry.buf = buf.subarray(n);
          return ok(0, own(buf.subarray(0, n)));
        }
        return entry.eof ? END : null;
      }
      if (r.mode === 1) {
        if (buf.length >= r.n) {
          entry.buf = buf.subarray(r.n);
          return ok(0, own(buf.subarray(0, r.n)));
        }
        return entry.eof ? fail("CLOSED") : null;
      }
      if (r.mode === 2) {
        var at = buf.indexOf(10);
        if (at >= 0) {
          entry.buf = buf.subarray(at + 1);
          var end = at > 0 && buf[at - 1] === 13 ? at - 1 : at;
          return ok(0, own(buf.subarray(0, end)));
        }
        if (!entry.eof) return null;
        if (buf.length === 0) return END;
        entry.buf = EMPTY;
        return ok(0, own(buf));
      }
      if (!entry.eof) return null;
      entry.buf = EMPTY;
      return ok(0, own(buf));
    }

    // Gives each waiting read, in order, what it can have.
    function serve(entry) {
      while (entry.reads.length > 0) {
        var r = entry.reads[0];
        var result = entry.error ? fail(entry.error) : take(entry, r);
        if (result === null) break;
        entry.reads.shift();
        r.resolve(result);
      }
      if (!entry.closed) refresh(entry);
    }

    function add(socket) {
      var id = next++;
      var entry = {
        kind: "connection",
        socket: socket,
        buf: EMPTY,
        eof: false,
        error: null,
        closed: false,
        reads: [],
        writing: 0,
      };
      socket.on("data", function (chunk) {
        entry.buf = entry.buf.length === 0 ? chunk : Buffer.concat([entry.buf, chunk]);
        serve(entry);
      });
      socket.on("end", function () {
        entry.eof = true;
        serve(entry);
      });
      socket.on("error", function (err) {
        entry.error = err.code || "EIO";
        serve(entry);
      });
      socket.on("close", function () {
        entry.eof = true;
        if (!entry.closed) serve(entry);
      });
      handles.set(id, entry);
      refresh(entry);
      return id;
    }

    function connection(handle) {
      var entry = handles.get(handle);
      return entry && entry.kind === "connection" && !entry.closed ? entry : null;
    }

    function connect(host, port) {
      return new Promise(function (resolve) {
        var socket = net.connect({ host: host, port: Number(port), allowHalfOpen: true });
        socket.pause();
        var failed = function (err) {
          resolve(fail(err.code));
        };
        socket.once("error", failed);
        socket.once("connect", function () {
          socket.removeListener("error", failed);
          resolve(ok(add(socket)));
        });
      });
    }

    function lookup(host) {
      return dns.promises.lookup(host, { all: true }).then(
        function (found) {
          var text = found
            .map(function (a) {
              return a.address;
            })
            .join("\n");
          return ok(0, new TextEncoder().encode(text));
        },
        function (err) {
          return fail(err.code);
        }
      );
    }

    function listen(host, port) {
      return new Promise(function (resolve) {
        var server = net.createServer({ allowHalfOpen: true, pauseOnConnect: true });
        var entry = { kind: "listener", server: server, closed: false, accepts: [], waiting: [] };
        server.on("connection", function (socket) {
          if (entry.accepts.length > 0) entry.accepts.shift()(ok(add(socket)));
          else entry.waiting.push(socket);
          if (entry.accepts.length === 0) server.unref();
        });
        var failed = function (err) {
          resolve(fail(err.code));
        };
        server.once("error", failed);
        server.listen({ host: host, port: Number(port) }, function () {
          server.removeListener("error", failed);
          server.unref();
          var id = next++;
          handles.set(id, entry);
          resolve(ok(id));
        });
      });
    }

    function accept(handle) {
      var entry = handles.get(handle);
      if (!entry || entry.kind !== "listener" || entry.closed) {
        return Promise.resolve(fail("CLOSED"));
      }
      if (entry.waiting.length > 0) return Promise.resolve(ok(add(entry.waiting.shift())));
      return new Promise(function (resolve) {
        entry.accepts.push(resolve);
        entry.server.ref();
      });
    }

    function read(handle, mode, n) {
      var entry = connection(handle);
      if (!entry) return Promise.resolve(fail("CLOSED"));
      return new Promise(function (resolve) {
        entry.reads.push({ mode: mode, n: Math.max(0, Math.floor(n) || 0), resolve: resolve });
        serve(entry);
      });
    }

    function write(handle, data) {
      var entry = connection(handle);
      if (!entry) return Promise.resolve(fail("CLOSED"));
      return new Promise(function (resolve) {
        entry.writing++;
        refresh(entry);
        var chunk = Buffer.from(data.buffer, data.byteOffset, data.length);
        entry.socket.write(chunk, function (err) {
          entry.writing--;
          if (!entry.closed) refresh(entry);
          if (entry.closed) resolve(fail("CLOSED"));
          else if (err) resolve(fail(err.code));
          else resolve(ok(data.length));
        });
      });
    }

    function closeWrite(handle) {
      var entry = connection(handle);
      if (!entry) return Promise.resolve(fail("CLOSED"));
      return new Promise(function (resolve) {
        entry.writing++;
        refresh(entry);
        entry.socket.end(function () {
          entry.writing--;
          if (!entry.closed) refresh(entry);
          resolve(entry.closed ? fail("CLOSED") : ok(0));
        });
      });
    }

    function refreshDatagrams(entry) {
      if (entry.receives.length > 0 || entry.sending > 0) entry.socket.ref();
      else entry.socket.unref();
    }

    // A UDP socket on `host:port`, of the kind (IPv6 or not) of the host's address.
    function bind(host, port) {
      return dns.promises.lookup(host).then(
        function (found) {
          return new Promise(function (resolve) {
            var socket = dgram.createSocket(found.family === 6 ? "udp6" : "udp4");
            var entry = {
              kind: "datagrams",
              socket: socket,
              closed: false,
              error: null,
              arrived: [],
              receives: [],
              sending: 0,
            };
            socket.on("message", function (message, from) {
              var got = ok(0, own(message), show(from.address, from.port));
              if (entry.receives.length > 0) entry.receives.shift()(got);
              else if (entry.arrived.length < KEPT_DATAGRAMS) entry.arrived.push(got);
              refreshDatagrams(entry);
            });
            var failed = function (err) {
              resolve(fail(err.code));
            };
            socket.once("error", failed);
            socket.bind({ address: found.address, port: Number(port), exclusive: true }, function () {
              socket.removeListener("error", failed);
              socket.on("error", function (err) {
                entry.error = err.code || "EIO";
                entry.receives.splice(0).forEach(function (resolve) {
                  resolve(fail(entry.error));
                });
                refreshDatagrams(entry);
              });
              var id = next++;
              handles.set(id, entry);
              refreshDatagrams(entry);
              resolve(ok(id));
            });
          });
        },
        function (err) {
          return fail(err.code);
        }
      );
    }

    function datagrams(handle) {
      var entry = handles.get(handle);
      return entry && entry.kind === "datagrams" && !entry.closed ? entry : null;
    }

    // `data` to `host` (an address, not a name) at `port`: how many bytes, once sent.
    function sendTo(handle, data, host, port) {
      var entry = datagrams(handle);
      if (!entry) return Promise.resolve(fail("CLOSED"));
      return new Promise(function (resolve) {
        entry.sending++;
        refreshDatagrams(entry);
        var message = Buffer.from(data.buffer, data.byteOffset, data.length);
        entry.socket.send(message, Number(port), host, function (err) {
          entry.sending--;
          if (!entry.closed) refreshDatagrams(entry);
          if (entry.closed) resolve(fail("CLOSED"));
          else if (err) resolve(fail(err.code));
          else resolve(ok(data.length));
        });
      });
    }

    // The next datagram, and who sent it.
    function receive(handle) {
      var entry = datagrams(handle);
      if (!entry) return Promise.resolve(fail("CLOSED"));
      if (entry.arrived.length > 0) return Promise.resolve(entry.arrived.shift());
      if (entry.error) return Promise.resolve(fail(entry.error));
      return new Promise(function (resolve) {
        entry.receives.push(resolve);
        refreshDatagrams(entry);
      });
    }

    // A line on stderr, for modules built on `net` to report what went wrong.
    function log(text) {
      process.stderr.write(text + "\n");
      return 1;
    }

    function close(handle) {
      var entry = handles.get(handle);
      if (!entry || entry.closed) return 0;
      entry.closed = true;
      handles.delete(handle);
      if (entry.kind === "datagrams") {
        entry.socket.close();
        entry.receives.splice(0).forEach(function (resolve) {
          resolve(fail("CLOSED"));
        });
        return 1;
      }
      if (entry.kind === "listener") {
        entry.server.close();
        entry.accepts.forEach(function (resolve) {
          resolve(fail("CLOSED"));
        });
        entry.waiting.forEach(function (socket) {
          socket.destroy();
        });
        return 1;
      }
      entry.socket.destroy();
      entry.reads.forEach(function (r) {
        r.resolve(fail("CLOSED"));
      });
      entry.reads = [];
      return 1;
    }

    function address(handle, peer) {
      var entry = handles.get(handle);
      if (!entry || entry.closed) return "";
      if (entry.kind === "listener") {
        var a = entry.server.address();
        return a ? show(a.address, a.port) : "";
      }
      if (entry.kind === "datagrams") {
        if (peer) return "";
        var mine = entry.socket.address();
        return show(mine.address, mine.port);
      }
      var s = entry.socket;
      return peer ? show(s.remoteAddress, s.remotePort) : show(s.localAddress, s.localPort);
    }

    return {
      connect: connect,
      lookup: lookup,
      listen: listen,
      accept: accept,
      read: read,
      write: write,
      closeWrite: closeWrite,
      close: close,
      address: address,
      bind: bind,
      sendTo: sendTo,
      receive: receive,
      log: log,
    };
  })();
