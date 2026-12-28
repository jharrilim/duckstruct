// The `audio` module's leaves for a page (`Duckstruct.Lib.Audio`), which natively are `audio.c`'s, over SDL.
// Loaded only when a program uses it. All assignments are idempotent so the same file may be embedded
// multiple times.
//
// A microphone is an `AudioContext` too, in which a processor of its own passes on what's heard, on the browser's
// thread for sound. It's changed to the rate asked for here, and kept until it's read, for a minute at most.
//
// Speakers are an `AudioContext`. What's playing is a queue of buffers, each scheduled to start as the one
// before it ends: one of them for a sound, and any number for one that's fed. To pause it or change its
// speed they're all stopped, and scheduled again from where they were. Hidden and silent speakers have no
// context, so they work in Node too: a sound on hidden ones takes the time that `pass` says has passed, and on
// silent ones the time that has.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Audio =
  Duckstruct.Lib.Audio ||
  (function () {
    var ONCE = 0, REPEATED = 1, FED = 2;
    var outs = new Map();
    var voices = new Map();
    var mics = new Map();
    // How many seconds of what's heard are kept.
    var KEPT = 60;
    var last = 0;
    var message = "";
    // The buffer made for each sound's bytes, by how it was made: the same one is played many times.
    var made = new WeakMap();

    function open(name) {
      var Context = globalThis.AudioContext || globalThis.webkitAudioContext;
      if (!Context || typeof document !== "object") {
        message = "there's no page to play sounds in";
        return 0;
      }
      if (name) {
        message = "there are no speakers of that name";
        return 0;
      }
      var context;
      try {
        context = new Context();
      } catch (e) {
        message = String((e && e.message) || e);
        return 0;
      }
      var gain = context.createGain();
      gain.connect(context.destination);
      var active = typeof navigator === "object" && navigator.userActivation;
      var s = { context: context, gain: gain, awake: !!(active && active.hasBeenActive), given: [], last: null, stop: new AbortController() };
      wake(context, s.stop.signal, function () {
        s.awake = true;
      });
      outs.set(++last, s);
      return last;
    }

    // A page is silent until something is done in it.
    function wake(context, signal, then) {
      ["pointerdown", "pointerup", "keydown", "touchend"].forEach(function (what) {
        document.addEventListener(
          what,
          function () {
            then();
            if (context.state !== "running") context.resume().catch(function () {});
          },
          { capture: true, passive: true, signal: signal }
        );
      });
    }

    // `pcm` as a buffer. One with a pan has two channels, the one it's away from quieter.
    function bufferOf(context, rate, channels, pcm, pan) {
      var key = [rate, channels, pan].join();
      var known = made.get(pcm);
      if (known && known.key === key) return known;
      var frames = Math.floor(pcm.length / (2 * channels));
      var two = pan !== 0 && channels <= 2;
      // Browsers have to take these rates, and no others.
      var as = Math.min(96000, Math.max(8000, rate));
      var buffer = context.createBuffer(two ? 2 : channels, Math.max(1, frames), as);
      var from = new DataView(pcm.buffer, pcm.byteOffset, pcm.length);
      for (var c = 0; c < buffer.numberOfChannels; c++) {
        var to = buffer.getChannelData(c);
        var by = (!two ? 1 : c === 0 ? Math.min(1, 1 - pan) : Math.min(1, 1 + pan)) / 32768;
        var at = 2 * Math.min(c, channels - 1);
        for (var i = 0; i < frames; i++, at += 2 * channels) to[i] = from.getInt16(at, true) * by;
      }
      known = { key: key, buffer: buffer, ratio: rate / as, length: frames / as };
      made.set(pcm, known);
      return known;
    }

    // Has the browser play `c` of the queue, after what's before it.
    function schedule(v, c) {
      var context = v.on.context;
      var node = (c.node = context.createBufferSource());
      var by = v.speed * c.sound.ratio;
      node.buffer = c.sound.buffer;
      node.playbackRate.value = by;
      node.loop = v.mode === REPEATED;
      node.connect(v.gain);
      c.from = Math.max(context.currentTime, v.end);
      node.start(c.from, c.at);
      c.end = v.end = node.loop ? Infinity : c.from + (c.sound.length - c.at) / by;
    }
    // Stops it all, and keeps what wasn't played.
    function halt(v) {
      var now = v.on.context.currentTime;
      v.queue = v.queue.filter(function (c) {
        if (c.node) {
          c.node.stop();
          c.node.disconnect();
          c.node = null;
          c.at += Math.max(0, now - c.from) * v.speed * c.sound.ratio;
          if (v.mode === REPEATED) c.at %= c.sound.length;
        }
        return c.at < c.sound.length;
      });
      v.end = 0;
    }
    function go(v) {
      v.queue.forEach(function (c) {
        schedule(v, c);
      });
    }

    function lengthOf(v, pcm) {
      return (Math.floor(pcm.length / (2 * v.channels)) / v.rate) * 1000;
    }
    function put(v, pcm) {
      if (!v.on.context || v.silent) {
        settle(v);
        v.rest += lengthOf(v, pcm);
        return;
      }
      if (pcm.length < 2 * v.channels) return;
      var c = { sound: bufferOf(v.on.context, v.rate, v.channels, pcm, v.pan), at: 0, node: null, from: 0, end: 0 };
      // (What has been played isn't kept.)
      var now = v.on.context.currentTime;
      if (!v.paused) v.queue = v.queue.filter(function (c) { return c.end > now; });
      v.queue.push(c);
      if (!v.paused) schedule(v, c);
    }

    function clock() {
      return typeof performance === "object" ? performance.now() : Date.now();
    }
    // Without a context: `ms` milliseconds have passed.
    function goBy(v, ms) {
      if (v.paused || v.mode === REPEATED) return;
      v.rest -= ms * v.speed;
      if (v.rest < 1e-9) v.rest = 0;
    }
    // The time that has passed for one that's silent.
    function settle(v) {
      if (!v.silent) return;
      var now = clock();
      goBy(v, now - v.since);
      v.since = now;
    }
    function left(v) {
      if (v.mode === REPEATED) return -1;
      settle(v);
      if (!v.on.context || v.silent) return v.rest / v.speed;
      if (v.paused) {
        return v.queue.reduce(function (sum, c) {
          return sum + ((c.sound.length - c.at) / (v.speed * c.sound.ratio)) * 1000;
        }, 0);
      }
      var context = v.on.context;
      var more = v.end - context.currentTime + (context.outputLatency || context.baseLatency || 0);
      return v.end > 0 && more > 0 ? more * 1000 : 0;
    }
    function goesOn(handle) {
      var v = voices.get(handle);
      if (!v) return null;
      if (v.mode !== ONCE || v.paused || left(v) > 0) return v;
      if (v.gain) v.gain.disconnect();
      voices.delete(handle);
      return null;
    }
    function end(handle, v) {
      if (v.gain) {
        halt(v);
        v.gain.disconnect();
      }
      voices.delete(handle);
    }

    // What the browser makes of a sound file: its samples as 16 bits, and then how many channels there are. Nothing
    // when there's no page, or it can't: the module then reads it itself.
    function decode(data, rate) {
      var none = new Uint8Array(0);
      var asked;
      try {
        // At the file's own rate, so it isn't changed to another.
        var context = rate >= 8000 && rate <= 96000 && globalThis.OfflineAudioContext && new OfflineAudioContext(1, 1, rate);
        // (It takes what it's given for itself.)
        asked = context && context.decodeAudioData(data.slice().buffer);
      } catch (e) {}
      if (!asked) return Promise.resolve(none);
      return asked.then(
        function (buffer) {
          var channels = buffer.numberOfChannels;
          if (buffer.sampleRate !== rate || !buffer.length || channels > 8) return none;
          var out = new Uint8Array(2 * channels * buffer.length + 1);
          var to = new DataView(out.buffer);
          for (var c = 0; c < channels; c++) {
            var from = buffer.getChannelData(c);
            for (var i = 0, at = 2 * c; i < from.length; i++, at += 2 * channels) {
              to.setInt16(at, Math.max(-32768, Math.min(32767, Math.round(from[i] * 32768))), true);
            }
          }
          out[out.length - 1] = channels;
          return out;
        },
        function () {
          return none;
        }
      );
    }

    // Sends what it hears, a block at a time, on the browser's thread for sound.
    var LISTENER =
      "registerProcessor('duckstruct-listener', class extends AudioWorkletProcessor {" +
      " constructor() { super(); this.at = 0; this.block = null; }" +
      " process(inputs) { const now = inputs[0]; if (!now.length) return true;" +
      " if (!this.block) this.block = now.map(() => new Float32Array(1024));" +
      " now.forEach((c, i) => this.block[i].set(c, this.at)); this.at += now[0].length;" +
      " if (this.at >= 1024) { this.port.postMessage(this.block, this.block.map((c) => c.buffer)); this.block = null; this.at = 0; }" +
      " return true; } });";

    // From one rate to another: a function of blocks (one for each channel) that gives what each makes. Each sample is
    // a sum of those around it, by a sinc that ends after ZEROS of its zeros, with a table of it.
    var ZEROS = 16, STEPS = 512, wave = null;
    function changer(from, to, channels) {
      if (from === to) {
        return function (block) { return block; };
      }
      if (!wave) {
        wave = new Float32Array(ZEROS * STEPS + 2);
        for (var i = 0; i < ZEROS * STEPS; i++) {
          var x = (Math.PI * i) / STEPS;
          wave[i] = (i ? Math.sin(x) / x : 1) * (0.5 + 0.5 * Math.cos(x / ZEROS));
        }
      }
      var step = from / to;
      // (To fewer, what's too high for them is left out.)
      var wide = Math.max(1, step);
      var reach = Math.ceil(ZEROS * wide);
      var kept = [];
      for (var c = 0; c < channels; c++) kept.push(new Float32Array(reach));
      var at = reach;
      return function (block) {
        var all = block.map(function (more, c) {
          var joined = new Float32Array(kept[c].length + more.length);
          joined.set(kept[c]);
          joined.set(more, kept[c].length);
          return joined;
        });
        var count = Math.max(0, Math.ceil((all[0].length - reach - at) / step));
        var out = all.map(function (samples) {
          var made = new Float32Array(count);
          for (var n = 0; n < count; n++) {
            var middle = at + n * step;
            var sum = 0;
            for (var i = Math.max(0, Math.ceil(middle - reach)), end = Math.floor(middle + reach); i <= end; i++) {
              var place = (Math.abs(i - middle) / wide) * STEPS;
              if (place >= ZEROS * STEPS) continue;
              var low = Math.floor(place);
              sum += samples[i] * (wave[low] + (wave[low + 1] - wave[low]) * (place - low));
            }
            made[n] = sum / wide;
          }
          return made;
        });
        at += count * step;
        var over = Math.max(0, Math.floor(at) - reach);
        kept = all.map(function (samples) { return samples.slice(over); });
        at -= over;
        return out;
      };
    }

    // `heard` is blocks of 16-bit samples, `skip` how many bytes of the first were read, and `length` how many there are.
    function addMic(rate, channels) {
      var m = { rate: rate, size: 2 * channels, heard: [], skip: 0, length: 0, context: null, stop: null };
      mics.set(++last, m);
      return m;
    }
    function hear(m, pcm) {
      if (!pcm.length) return;
      m.heard.push(pcm);
      m.length += pcm.length;
      var over = m.length - KEPT * m.rate * m.size;
      if (over > 0) take(m, over);
    }
    function take(m, length) {
      var out = new Uint8Array(length);
      for (var at = 0; at < length; ) {
        var from = m.heard[0].subarray(m.skip, m.skip + length - at);
        out.set(from, at);
        at += from.length;
        m.skip += from.length;
        if (m.skip === m.heard[0].length) {
          m.heard.shift();
          m.skip = 0;
        }
      }
      m.length -= length;
      return out;
    }
    function bytesOf(block) {
      var count = block[0].length, channels = block.length;
      var out = new Uint8Array(2 * channels * count);
      var to = new DataView(out.buffer);
      for (var c = 0; c < channels; c++) {
        for (var i = 0, at = 2 * c; i < count; i++, at += 2 * channels) {
          to.setInt16(at, Math.max(-32768, Math.min(32767, Math.round(block[c][i] * 32768))), true);
        }
      }
      return out;
    }
    function endMic(handle) {
      var m = mics.get(handle);
      if (!m) return 0;
      mics.delete(handle);
      if (m.stop) m.stop();
      return 1;
    }

    // Asks for the microphone: a task of its handle, or of 0.
    function ask(name, rate, channels) {
      var over = false;
      var end = null;
      var begin = function (done) {
        var not = function (why) {
          message = why;
          if (end) end();
          done(0);
        };
        if (typeof document !== "object") return not("there's no page to listen in");
        if (name) return not("there's no microphone of that name");
        var devices = navigator.mediaDevices;
        if (!devices || !globalThis.AudioWorkletNode) {
          return not(globalThis.isSecureContext ? "this browser can't listen" : "a page can only listen over HTTPS");
        }
        // As it is, as it would be natively: a browser changes it for calls.
        var plain = { echoCancellation: false, noiseSuppression: false, autoGainControl: false, channelCount: channels };
        devices
          .getUserMedia({ audio: plain })
          .then(function (stream) {
            var context = null;
            var stop = new AbortController();
            end = function () {
              stop.abort();
              stream.getTracks().forEach(function (t) { t.stop(); });
              if (context) context.close().catch(function () {});
            };
            if (over) return end();
            context = new AudioContext();
            var url = URL.createObjectURL(new Blob([LISTENER], { type: "text/javascript" }));
            return context.audioWorklet.addModule(url).then(function () {
              URL.revokeObjectURL(url);
              if (over) return;
              var node = new AudioWorkletNode(context, "duckstruct-listener", {
                channelCount: channels,
                channelCountMode: "explicit",
                outputChannelCount: [1],
              });
              var change = changer(context.sampleRate, rate, channels);
              var m = addMic(rate, channels);
              var handle = last;
              m.context = context;
              m.stop = end;
              node.port.onmessage = function (e) {
                if (mics.has(handle)) hear(m, bytesOf(change(e.data)));
              };
              context.createMediaStreamSource(stream).connect(node);
              // (It's silent, but what goes nowhere may not run.)
              node.connect(context.destination);
              stream.getAudioTracks()[0].addEventListener("ended", function () {
                endMic(handle);
              });
              wake(context, stop.signal, function () {});
              context.resume().catch(function () {});
              done(handle);
            });
          })
          .catch(function (e) {
            var why = e && e.name;
            not(
              why === "NotAllowedError" ? "the page isn't allowed to use the microphone"
                : why === "NotFoundError" ? "there's no microphone"
                : String((e && e.message) || e)
            );
          });
      };
      // A task, in a program that can cancel one.
      if (!Duckstruct.Lib.Tasks) return new Promise(begin);
      return Duckstruct.Lib.Tasks.leaf(begin, function () {
        over = true;
        if (end) end();
      });
    }

    return {
      open: open,
      mic_ask: ask,
      // For `sync`, which can't wait for an answer.
      mic_askSync: function () {
        message = "a page can't open a microphone with `sync`: the person has to be asked";
        return 0;
      },
      mic_hidden: function (rate, channels) {
        addMic(rate, channels);
        return last;
      },
      mic_hear: function (handle, pcm) {
        var m = mics.get(handle);
        if (!m || m.context) return 0;
        hear(m, pcm);
        return 1;
      },
      mic_take: function (handle, count) {
        var m = mics.get(handle);
        return m ? take(m, Math.min(m.length, count * m.size)) : new Uint8Array(0);
      },
      mic_wait: function (handle, count) {
        var m = mics.get(handle);
        return m && m.context ? Math.min(20, Math.max(1, (count / m.rate) * 1000)) : 0;
      },
      mic_is_open: function (handle) {
        return mics.has(handle) ? 1 : 0;
      },
      mic_close: endMic,
      decode: decode,
      // For `sync`, which can't wait for it.
      decodeSync: function () {
        return new Uint8Array(0);
      },
      hidden: function (silent) {
        outs.set(++last, { context: null, silent: !!silent, given: [], last: null });
        return last;
      },
      why: function () {
        return 2;
      },
      message: function () {
        return message;
      },
      devices: function () {
        return "";
      },
      close: function (handle) {
        var s = outs.get(handle);
        if (!s) return 0;
        voices.forEach(function (v, h) {
          if (v.on === s) end(h, v);
        });
        outs.delete(handle);
        if (s.context) {
          s.stop.abort();
          s.context.close().catch(function () {});
        }
        return 1;
      },
      is_open: function (handle) {
        return outs.has(handle) ? 1 : 0;
      },
      play: function (handle, rate, channels, pcm, volume, speed, pan, mode) {
        var s = outs.get(handle);
        if (!s) return 0;
        Array.from(voices.keys()).forEach(goesOn);
        var v = { on: s, mode: mode, rate: rate, channels: channels, speed: speed, pan: pan, paused: false, queue: [], end: 0, rest: 0, silent: !!s.silent, since: clock(), gain: null };
        if (s.context) {
          // While the page may not play anything, a sound goes by unheard, rather than them all being heard at
          // once when it may. What goes on for longer starts then.
          v.silent = mode === ONCE && !s.awake && s.context.state !== "running";
          v.gain = s.context.createGain();
          v.gain.gain.value = volume;
          v.gain.connect(s.gain);
        } else if (mode !== FED && !s.silent) {
          if (s.given.length === 256) s.given.shift();
          s.given.push({ rate: rate, channels: channels, pcm: pcm });
        }
        put(v, pcm);
        voices.set(++last, v);
        return last;
      },
      push: function (handle, pcm) {
        var v = voices.get(handle);
        if (!v || v.mode !== FED) return 0;
        put(v, pcm);
        return 1;
      },
      stop: function (handle) {
        var v = goesOn(handle);
        if (!v) return 0;
        end(handle, v);
        return 1;
      },
      playing: function (handle) {
        return goesOn(handle) ? 1 : 0;
      },
      left: function (handle) {
        var v = voices.get(handle);
        return v ? left(v) : 0;
      },
      // How long to sleep before asking again whether it's over. On hidden speakers that time has passed instead.
      wait: function (handle) {
        var v = voices.get(handle);
        if (!v) return 0;
        if (!v.on.context && !v.silent && v.mode === ONCE && !v.paused) {
          v.rest = 0;
          return 0;
        }
        var ms = left(v);
        return ms < 0 || ms > 20 || v.paused ? 20 : Math.max(1, ms);
      },
      volume: function (handle, volume) {
        var s = outs.get(handle);
        if (!s) return 0;
        if (s.context) s.gain.gain.value = volume;
        return 1;
      },
      voice_volume: function (handle, volume) {
        var v = goesOn(handle);
        if (!v) return 0;
        if (v.gain) v.gain.gain.value = volume;
        return 1;
      },
      speed: function (handle, speed) {
        var v = goesOn(handle);
        if (!v) return 0;
        var sounds = v.gain && !v.silent && !v.paused;
        settle(v);
        if (sounds) halt(v);
        v.speed = speed;
        if (sounds) go(v);
        return 1;
      },
      pause: function (handle, on) {
        var v = goesOn(handle);
        if (!v) return 0;
        if (v.paused === !!on) return 1;
        settle(v);
        if (v.gain && !v.silent) (on ? halt : go)(v);
        v.paused = !!on;
        return 1;
      },
      pass: function (handle, ms) {
        var s = outs.get(handle);
        if (!s || s.context || s.silent) return 0;
        voices.forEach(function (v) {
          if (v.on === s) goBy(v, ms);
        });
        return 1;
      },
      next: function (handle) {
        var s = outs.get(handle);
        if (!s || !s.given.length) return 0;
        s.last = s.given.shift();
        return 1;
      },
      given: function (handle, which) {
        var s = outs.get(handle);
        return !s || !s.last ? 0 : which === 0 ? s.last.rate : s.last.channels;
      },
      given_pcm: function (handle) {
        var s = outs.get(handle);
        return s && s.last ? s.last.pcm : new Uint8Array(0);
      },
    };
  })();
