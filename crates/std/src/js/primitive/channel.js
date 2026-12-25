// Channels (docs/design/channels.md): what tasks send each other values through, in order.
// A channel is { items, closed, waiting }: the values sent and not yet taken, whether it's
// closed, and the tasks waiting for either. All assignments are idempotent so the same file
// may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Primitive = Duckstruct.Lib.Primitive || {};
Duckstruct.Lib.Primitive.Channel =
  Duckstruct.Lib.Primitive.Channel ||
  (function () {
    // The first that waits goes on: one for each value sent, and all of them when it's
    // closed.
    function wake(channel, all) {
      while (channel.waiting.length) {
        var done = channel.waiting.shift();
        done({ ok: true });
        if (!all) return;
      }
    }

    return {
      make: function () {
        var channel = { items: [], head: 0, closed: false, waiting: [] };
        channel[Symbol.for("duckstruct.channel")] = true;
        return channel;
      },
      length: function (channel) {
        return channel.items.length - channel.head;
      },
      __send: function (channel, value) {
        if (channel.closed) return false;
        channel.items.push(value);
        wake(channel, false);
        return true;
      },
      __take: function (channel) {
        var value = channel.items[channel.head];
        channel.items[channel.head] = undefined;
        channel.head++;
        // What's been taken is let go of once it's half of what's kept.
        if (channel.head * 2 >= channel.items.length) {
          channel.items = channel.items.slice(channel.head);
          channel.head = 0;
        }
        return value;
      },
      // With one thread, a value there is the next `__take`'s.
      __claim: function (channel) {
        return channel.items.length > channel.head;
      },
      // For `Shared`, which only native programs have: with one thread there's nothing to wait for.
      __read: function () {
        return true;
      },
      __done_reading: function () {
        return true;
      },
      __change: function () {
        return true;
      },
      __done_changing: function () {
        return true;
      },
      __peek: function (channel) {
        return channel.items[channel.head];
      },
      __closed: function (channel) {
        return channel.closed;
      },
      __close: function (channel) {
        if (channel.closed) return false;
        channel.closed = true;
        wake(channel, true);
        return true;
      },
      // A promise that's kept when a value's sent or the channel's closed. A task, in a
      // program that can cancel one: cancelling it takes it off the list.
      __wait: function (channel) {
        var mine = null;
        var begin = function (done) {
          mine = done;
          channel.waiting.push(done);
        };
        if (!Duckstruct.Lib.Tasks) return new Promise(begin);
        return Duckstruct.Lib.Tasks.leaf(begin, function () {
          var at = channel.waiting.indexOf(mine);
          if (at >= 0) channel.waiting.splice(at, 1);
        });
      },
    };
  })();
