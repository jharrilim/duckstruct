// The `crypto` module's hashes in JavaScript (`Duckstruct.Lib.Crypto`): SHA-1, SHA-256, SHA-512
// and the last two's HMACs, hashing in parts, and comparing bytes in a time that doesn't depend on what they hold. Pure
// JavaScript on `Uint8Array`s, as it must run in a browser, where Web Crypto's digests are
// asynchronous and only in secure pages (see docs/design/crypto.md). Loaded only when a
// program uses the module. All assignments are idempotent so the same file may be embedded
// multiple times.
//
// SHA-1 and SHA-256 work on 32-bit words, which `| 0` and `>>> 0` keep JavaScript's numbers to.
// SHA-512's 64-bit words are each a pair of 32-bit ones, high and low, added with the carry
// worked out by hand. All follow FIPS 180-4; HMAC follows RFC 2104.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Crypto =
  Duckstruct.Lib.Crypto ||
  (function () {
    // The first 32 bits of the fractional parts of the cube roots of the first 64 primes,
    // and of the square roots of the first 8.
    var K256 = [
      0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5,
      0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
      0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3,
      0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
      0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc,
      0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
      0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7,
      0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
      0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13,
      0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
      0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3,
      0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
      0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5,
      0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
      0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208,
      0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
    ];
    var H256 = [
      0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
      0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19,
    ];
    // The same to 64 bits, for the first 80 primes: each the high 32 bits, then the low.
    var K512 = [
      0x428a2f98, 0xd728ae22, 0x71374491, 0x23ef65cd,
      0xb5c0fbcf, 0xec4d3b2f, 0xe9b5dba5, 0x8189dbbc,
      0x3956c25b, 0xf348b538, 0x59f111f1, 0xb605d019,
      0x923f82a4, 0xaf194f9b, 0xab1c5ed5, 0xda6d8118,
      0xd807aa98, 0xa3030242, 0x12835b01, 0x45706fbe,
      0x243185be, 0x4ee4b28c, 0x550c7dc3, 0xd5ffb4e2,
      0x72be5d74, 0xf27b896f, 0x80deb1fe, 0x3b1696b1,
      0x9bdc06a7, 0x25c71235, 0xc19bf174, 0xcf692694,
      0xe49b69c1, 0x9ef14ad2, 0xefbe4786, 0x384f25e3,
      0x0fc19dc6, 0x8b8cd5b5, 0x240ca1cc, 0x77ac9c65,
      0x2de92c6f, 0x592b0275, 0x4a7484aa, 0x6ea6e483,
      0x5cb0a9dc, 0xbd41fbd4, 0x76f988da, 0x831153b5,
      0x983e5152, 0xee66dfab, 0xa831c66d, 0x2db43210,
      0xb00327c8, 0x98fb213f, 0xbf597fc7, 0xbeef0ee4,
      0xc6e00bf3, 0x3da88fc2, 0xd5a79147, 0x930aa725,
      0x06ca6351, 0xe003826f, 0x14292967, 0x0a0e6e70,
      0x27b70a85, 0x46d22ffc, 0x2e1b2138, 0x5c26c926,
      0x4d2c6dfc, 0x5ac42aed, 0x53380d13, 0x9d95b3df,
      0x650a7354, 0x8baf63de, 0x766a0abb, 0x3c77b2a8,
      0x81c2c92e, 0x47edaee6, 0x92722c85, 0x1482353b,
      0xa2bfe8a1, 0x4cf10364, 0xa81a664b, 0xbc423001,
      0xc24b8b70, 0xd0f89791, 0xc76c51a3, 0x0654be30,
      0xd192e819, 0xd6ef5218, 0xd6990624, 0x5565a910,
      0xf40e3585, 0x5771202a, 0x106aa070, 0x32bbd1b8,
      0x19a4c116, 0xb8d2d0c8, 0x1e376c08, 0x5141ab53,
      0x2748774c, 0xdf8eeb99, 0x34b0bcb5, 0xe19b48a8,
      0x391c0cb3, 0xc5c95a63, 0x4ed8aa4a, 0xe3418acb,
      0x5b9cca4f, 0x7763e373, 0x682e6ff3, 0xd6b2b8a3,
      0x748f82ee, 0x5defb2fc, 0x78a5636f, 0x43172f60,
      0x84c87814, 0xa1f0ab72, 0x8cc70208, 0x1a6439ec,
      0x90befffa, 0x23631e28, 0xa4506ceb, 0xde82bde9,
      0xbef9a3f7, 0xb2c67915, 0xc67178f2, 0xe372532b,
      0xca273ece, 0xea26619c, 0xd186b8c7, 0x21c0c207,
      0xeada7dd6, 0xcde0eb1e, 0xf57d4f7f, 0xee6ed178,
      0x06f067aa, 0x72176fba, 0x0a637dc5, 0xa2c898a6,
      0x113f9804, 0xbef90dae, 0x1b710b35, 0x131c471b,
      0x28db77f5, 0x23047d84, 0x32caab7b, 0x40c72493,
      0x3c9ebe0a, 0x15c9bebc, 0x431d67c4, 0x9c100d4c,
      0x4cc5d4be, 0xcb3e42b6, 0x597f299c, 0xfc657e2a,
      0x5fcb6fab, 0x3ad6faec, 0x6c44198c, 0x4a475817,
    ];
    var H512 = [
      0x6a09e667, 0xf3bcc908, 0xbb67ae85, 0x84caa73b,
      0x3c6ef372, 0xfe94f82b, 0xa54ff53a, 0x5f1d36f1,
      0x510e527f, 0xade682d1, 0x9b05688c, 0x2b3e6c1f,
      0x1f83d9ab, 0xfb41bd6b, 0x5be0cd19, 0x137e2179,
    ];

    // `data` followed by the 0x80 byte, zeros, and its length in bits in the last `size`
    // bytes (8 or 16), to a multiple of `block` bytes.
    function padded(data, block, size) {
      var n = data.length;
      var total = Math.ceil((n + 1 + size) / block) * block;
      var out = new Uint8Array(total);
      out.set(data);
      out[n] = 0x80;
      // The length in bits, up to 2^53: its high part is what's above 32 bits.
      var high = Math.floor(n / 0x20000000);
      var low = (n * 8) >>> 0;
      var at = total - 4;
      out[at] = low >>> 24;
      out[at + 1] = (low >>> 16) & 0xff;
      out[at + 2] = (low >>> 8) & 0xff;
      out[at + 3] = low & 0xff;
      out[at - 4] = high >>> 24;
      out[at - 3] = (high >>> 16) & 0xff;
      out[at - 2] = (high >>> 8) & 0xff;
      out[at - 1] = high & 0xff;
      return out;
    }

    function word(b, i) {
      return (b[i] << 24) | (b[i + 1] << 16) | (b[i + 2] << 8) | b[i + 3];
    }

    // The 32-bit words `ws` as bytes, highest first.
    function bytes(ws) {
      var out = new Uint8Array(ws.length * 4);
      for (var i = 0; i < ws.length; i++) {
        out[i * 4] = ws[i] >>> 24;
        out[i * 4 + 1] = (ws[i] >>> 16) & 0xff;
        out[i * 4 + 2] = (ws[i] >>> 8) & 0xff;
        out[i * 4 + 3] = ws[i] & 0xff;
      }
      return out;
    }

    var H1 = [0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476, 0xc3d2e1f0];
    var W1 = new Int32Array(80);
    // The states before the steps `sha1dc.js` hashes a block's twin from.
    var MIDDLE = { 58: new Int32Array(5), 65: new Int32Array(5) };

    // SHA-1's state after `m`, whole blocks, from `h`, 5 words. With `each`, that's called after
    // each block, with its 80 words and `h`.
    function blocks1(h, m, each) {
      var w = W1;
      for (var off = 0; off < m.length; off += 64) {
        for (var i = 0; i < 16; i++) w[i] = word(m, off + i * 4);
        for (; i < 80; i++) {
          var x = w[i - 3] ^ w[i - 8] ^ w[i - 14] ^ w[i - 16];
          w[i] = (x << 1) | (x >>> 31);
        }
        var a = h[0], b = h[1], c = h[2], d = h[3], e = h[4];
        for (i = 0; i < 80; i++) {
          if (each && (i === 58 || i === 65)) MIDDLE[i].set([a, b, c, d, e]);
          var f = i < 20
            ? (d ^ (b & (c ^ d))) + 0x5a827999
            : i < 40
              ? (b ^ c ^ d) + 0x6ed9eba1
              : i < 60
                ? ((b & c) | (d & (b | c))) + 0x8f1bbcdc
                : (b ^ c ^ d) + 0xca62c1d6;
          var t = (((a << 5) | (a >>> 27)) + f + e + w[i]) | 0;
          e = d;
          d = c;
          c = (b << 30) | (b >>> 2);
          b = a;
          a = t;
        }
        h[0] = (h[0] + a) | 0;
        h[1] = (h[1] + b) | 0;
        h[2] = (h[2] + c) | 0;
        h[3] = (h[3] + d) | 0;
        h[4] = (h[4] + e) | 0;
        if (each) each(w, h);
      }
      return h;
    }

    function sha1(data) {
      return bytes(blocks1(Int32Array.from(H1), padded(data, 64, 8)));
    }

    // SHA-256's compression of one block into `h`, 8 words: `w`, 64 words, holds the block's
    // 16 in its first, and is used for the rest.
    function compress256(h, w) {
      for (var i = 16; i < 64; i++) {
        var x = w[i - 15];
        var y = w[i - 2];
        var s0 = ((x >>> 7) | (x << 25)) ^ ((x >>> 18) | (x << 14)) ^ (x >>> 3);
        var s1 = ((y >>> 17) | (y << 15)) ^ ((y >>> 19) | (y << 13)) ^ (y >>> 10);
        w[i] = (w[i - 16] + s0 + w[i - 7] + s1) | 0;
      }
      var a = h[0], b = h[1], c = h[2], d = h[3], e = h[4], f = h[5], g = h[6], k = h[7];
      for (i = 0; i < 64; i++) {
        var S1 = ((e >>> 6) | (e << 26)) ^ ((e >>> 11) | (e << 21)) ^ ((e >>> 25) | (e << 7));
        var ch = (e & f) ^ (~e & g);
        var t1 = (k + S1 + ch + K256[i] + w[i]) | 0;
        var S0 = ((a >>> 2) | (a << 30)) ^ ((a >>> 13) | (a << 19)) ^ ((a >>> 22) | (a << 10));
        var maj = (a & b) ^ (a & c) ^ (b & c);
        var t2 = (S0 + maj) | 0;
        k = g;
        g = f;
        f = e;
        e = (d + t1) | 0;
        d = c;
        c = b;
        b = a;
        a = (t1 + t2) | 0;
      }
      h[0] = (h[0] + a) | 0;
      h[1] = (h[1] + b) | 0;
      h[2] = (h[2] + c) | 0;
      h[3] = (h[3] + d) | 0;
      h[4] = (h[4] + e) | 0;
      h[5] = (h[5] + f) | 0;
      h[6] = (h[6] + g) | 0;
      h[7] = (h[7] + k) | 0;
    }

    var W256 = new Int32Array(64);

    // The 8 words of SHA-256's state after `m`, whole blocks, from `h`.
    function blocks256(h, m) {
      for (var off = 0; off < m.length; off += 64) {
        for (var i = 0; i < 16; i++) W256[i] = word(m, off + i * 4);
        compress256(h, W256);
      }
      return h;
    }

    function sha256(data) {
      return bytes(blocks256(Int32Array.from(H256), padded(data, 64, 8)));
    }

    // SHA-512 keeps each 64-bit word as `hi[i]` and `lo[i]`. The rotations of a pair by `n`
    // below 32 take bits across from the other half; by 32 or more they swap the halves
    // first.
    function sha512(data) {
      return bytes(blocks512(Int32Array.from(H512), padded(data, 128, 16)));
    }

    // The 8 words of SHA-512's state, each its high half then its low, after `m`, whole blocks,
    // from `h`.
    function blocks512(h, m) {
      var hh = [], hl = [];
      for (var i = 0; i < 8; i++) {
        hh[i] = h[i * 2];
        hl[i] = h[i * 2 + 1];
      }
      var wh = new Int32Array(80);
      var wl = new Int32Array(80);
      for (var off = 0; off < m.length; off += 128) {
        for (i = 0; i < 16; i++) {
          wh[i] = word(m, off + i * 8);
          wl[i] = word(m, off + i * 8 + 4);
        }
        for (i = 16; i < 80; i++) {
          // σ0 = rotr 1 ^ rotr 8 ^ shr 7, σ1 = rotr 19 ^ rotr 61 ^ shr 6.
          var xh = wh[i - 15], xl = wl[i - 15];
          var s0h = ((xh >>> 1) | (xl << 31)) ^ ((xh >>> 8) | (xl << 24)) ^ (xh >>> 7);
          var s0l = ((xl >>> 1) | (xh << 31)) ^ ((xl >>> 8) | (xh << 24)) ^ ((xl >>> 7) | (xh << 25));
          var yh = wh[i - 2], yl = wl[i - 2];
          var s1h = ((yh >>> 19) | (yl << 13)) ^ ((yl >>> 29) | (yh << 3)) ^ (yh >>> 6);
          var s1l = ((yl >>> 19) | (yh << 13)) ^ ((yh >>> 29) | (yl << 3)) ^ ((yl >>> 6) | (yh << 26));
          // w[i] = w[i - 16] + σ0 + w[i - 7] + σ1, low halves first, carrying into the high.
          var l = (wl[i - 16] >>> 0) + (s0l >>> 0) + (wl[i - 7] >>> 0) + (s1l >>> 0);
          wh[i] = (wh[i - 16] + s0h + wh[i - 7] + s1h + Math.floor(l / 0x100000000)) | 0;
          wl[i] = l | 0;
        }
        var ah = hh[0], al = hl[0], bh = hh[1], bl = hl[1], ch_ = hh[2], cl = hl[2], dh = hh[3], dl = hl[3];
        var eh = hh[4], el = hl[4], fh = hh[5], fl = hl[5], gh = hh[6], gl = hl[6], kh = hh[7], kl = hl[7];
        for (i = 0; i < 80; i++) {
          // Σ1(e) = rotr 14 ^ rotr 18 ^ rotr 41.
          var S1h = ((eh >>> 14) | (el << 18)) ^ ((eh >>> 18) | (el << 14)) ^ ((el >>> 9) | (eh << 23));
          var S1l = ((el >>> 14) | (eh << 18)) ^ ((el >>> 18) | (eh << 14)) ^ ((eh >>> 9) | (el << 23));
          var chh = (eh & fh) ^ (~eh & gh);
          var chl = (el & fl) ^ (~el & gl);
          // t1 = k + Σ1 + ch + K[i] + w[i].
          var t1l = (kl >>> 0) + (S1l >>> 0) + (chl >>> 0) + K512[i * 2 + 1] + (wl[i] >>> 0);
          var t1h = (kh + S1h + chh + K512[i * 2] + wh[i] + Math.floor(t1l / 0x100000000)) | 0;
          t1l = t1l | 0;
          // Σ0(a) = rotr 28 ^ rotr 34 ^ rotr 39.
          var S0h = ((ah >>> 28) | (al << 4)) ^ ((al >>> 2) | (ah << 30)) ^ ((al >>> 7) | (ah << 25));
          var S0l = ((al >>> 28) | (ah << 4)) ^ ((ah >>> 2) | (al << 30)) ^ ((ah >>> 7) | (al << 25));
          var majh = (ah & bh) ^ (ah & ch_) ^ (bh & ch_);
          var majl = (al & bl) ^ (al & cl) ^ (bl & cl);
          var t2l = (S0l >>> 0) + (majl >>> 0);
          var t2h = (S0h + majh + Math.floor(t2l / 0x100000000)) | 0;
          t2l = t2l | 0;
          kh = gh; kl = gl;
          gh = fh; gl = fl;
          fh = eh; fl = el;
          var sl = (dl >>> 0) + (t1l >>> 0);
          eh = (dh + t1h + Math.floor(sl / 0x100000000)) | 0;
          el = sl | 0;
          dh = ch_; dl = cl;
          ch_ = bh; cl = bl;
          bh = ah; bl = al;
          sl = (t1l >>> 0) + (t2l >>> 0);
          ah = (t1h + t2h + Math.floor(sl / 0x100000000)) | 0;
          al = sl | 0;
        }
        var add = function (j, xh, xl) {
          var s = (hl[j] >>> 0) + (xl >>> 0);
          hh[j] = (hh[j] + xh + Math.floor(s / 0x100000000)) | 0;
          hl[j] = s | 0;
        };
        add(0, ah, al);
        add(1, bh, bl);
        add(2, ch_, cl);
        add(3, dh, dl);
        add(4, eh, el);
        add(5, fh, fl);
        add(6, gh, gl);
        add(7, kh, kl);
      }
      for (i = 0; i < 8; i++) {
        h[i * 2] = hh[i];
        h[i * 2 + 1] = hl[i];
      }
      return h;
    }

    // Hashing in parts: how far a hash has got, as the bytes a `Hasher` holds. They're its kind,
    // 1 if a collision attack has been found, how many bytes it has had (a double, at 8), its
    // state's words (at 16), and then those bytes that don't fill a block yet, in one of zeros.
    var KINDS = {
      1: { start: H1, block: 64, size: 8, blocks: blocks1 },
      2: { start: H256, block: 64, size: 8, blocks: blocks256 },
      3: { start: H512, block: 128, size: 16, blocks: blocks512 },
      // SHA-1, looking for attacks.
      4: { start: H1, block: 64, size: 8, blocks: blocks1 },
    };
    function Progress(kind) {
      this.kind = kind;
      this.of = KINDS[kind];
      this.found = 0;
      this.had = 0;
      this.h = Int32Array.from(this.of.start);
      this.rest = new Uint8Array(0);
    }
    Progress.prototype.store = function () {
      var at = 16 + this.h.length * 4;
      var state = new Uint8Array(at + this.of.block);
      state[0] = this.kind;
      state[1] = this.found;
      new DataView(state.buffer).setFloat64(8, this.had);
      state.set(bytes(this.h), 16);
      state.set(this.rest, at);
      return state;
    };
    function load(state) {
      var p = new Progress(state[0]);
      p.found = state[1];
      p.had = new DataView(state.buffer, state.byteOffset).getFloat64(8);
      for (var i = 0; i < p.h.length; i++) p.h[i] = word(state, 16 + i * 4);
      var at = 16 + p.h.length * 4;
      p.rest = state.subarray(at, at + (p.had % p.of.block));
      return p;
    }
    Progress.prototype.whole = function (m) {
      var p = this;
      p.of.blocks(p.h, m, p.kind === 4 && function (w, h) {
        if (!p.found && Duckstruct.Lib.Sha1dc.is_attack(w, MIDDLE, h)) p.found = 1;
      });
    };
    Progress.prototype.add = function (data) {
      var block = this.of.block;
      var from = 0;
      this.had += data.length;
      if (this.rest.length > 0) {
        from = Math.min(block - this.rest.length, data.length);
        var one = new Uint8Array(this.rest.length + from);
        one.set(this.rest);
        one.set(data.subarray(0, from), this.rest.length);
        this.rest = one;
        if (one.length < block) return this;
        this.whole(one);
      }
      var to = data.length - ((data.length - from) % block);
      this.whole(data.subarray(from, to));
      this.rest = data.subarray(to);
      return this;
    };
    // With the padding: `padded`'s, but for how long it was in all.
    Progress.prototype.end = function () {
      var m = padded(this.rest, this.of.block, this.of.size);
      var view = new DataView(m.buffer);
      view.setUint32(m.length - 4, (this.had * 8) % 0x100000000);
      view.setUint32(m.length - 8, Math.floor(this.had / 0x20000000));
      this.whole(m);
      return this;
    };

    // RFC 2104: H((key ^ opad) || H((key ^ ipad) || data)), a key longer than a block
    // hashed first.
    function hmac(hash, block, key, data) {
      if (key.length > block) key = hash(key);
      var inner = new Uint8Array(block + data.length);
      var outer = new Uint8Array(block + (block === 64 ? 32 : 64));
      for (var i = 0; i < block; i++) {
        var k = i < key.length ? key[i] : 0;
        inner[i] = k ^ 0x36;
        outer[i] = k ^ 0x5c;
      }
      inner.set(data, block);
      outer.set(hash(inner), block);
      return hash(outer);
    }

    // HMAC-SHA-256 under one key, for PBKDF2: the state after each padded key, hashed once.
    function prf(key) {
      if (key.length > 64) key = sha256(key);
      var pad = new Uint8Array(64);
      for (var i = 0; i < 64; i++) pad[i] = (i < key.length ? key[i] : 0) ^ 0x36;
      var inner = blocks256(Int32Array.from(H256), pad);
      for (i = 0; i < 64; i++) pad[i] = (i < key.length ? key[i] : 0) ^ 0x5c;
      var outer = blocks256(Int32Array.from(H256), pad);
      return { inner: inner, outer: outer };
    }

    // The HMAC of `data`, any length, as 8 words.
    function mac(f, data) {
      var m = padded(data, 64, 8);
      // The length the padding gives is `data`'s: the padded key's 64 bytes come first.
      var bits = (data.length + 64) * 8;
      var end = m.length - 4;
      m[end] = bits >>> 24;
      m[end + 1] = (bits >>> 16) & 0xff;
      m[end + 2] = (bits >>> 8) & 0xff;
      m[end + 3] = bits & 0xff;
      m[end - 4] = Math.floor(bits / 0x100000000);
      return mac32(f, blocks256(Int32Array.from(f.inner), m), new Int32Array(8));
    }

    // The outer hash of an inner one, `inner`'s 8 words, into `out`: one block, the 32
    // bytes, the 0x80, and the length, (64 + 32) * 8 bits.
    function mac32(f, inner, out) {
      out.set(f.outer);
      for (var i = 0; i < 8; i++) W256[i] = inner[i];
      W256[8] = 0x80000000 | 0;
      for (i = 9; i < 15; i++) W256[i] = 0;
      W256[15] = 768;
      compress256(out, W256);
      return out;
    }

    // The HMAC of a previous one, `u`'s 8 words, into `out`.
    function macOfMac(f, u, out, scratch) {
      scratch.set(f.inner);
      for (var i = 0; i < 8; i++) W256[i] = u[i];
      W256[8] = 0x80000000 | 0;
      for (i = 9; i < 15; i++) W256[i] = 0;
      W256[15] = 768;
      compress256(scratch, W256);
      return mac32(f, scratch, out);
    }

    // PBKDF2-HMAC-SHA256 (RFC 8018): `length` bytes.
    function pbkdf2(password, salt, iterations, length) {
      var f = prf(password);
      var out = new Uint8Array(length);
      var u = new Int32Array(8), t = new Int32Array(8), scratch = new Int32Array(8);
      var message = new Uint8Array(salt.length + 4);
      message.set(salt);
      for (var block = 1, at = 0; at < length; block++, at += 32) {
        var n = salt.length;
        message[n] = block >>> 24;
        message[n + 1] = (block >>> 16) & 0xff;
        message[n + 2] = (block >>> 8) & 0xff;
        message[n + 3] = block & 0xff;
        u.set(mac(f, message));
        t.set(u);
        for (var k = 1; k < iterations; k++) {
          macOfMac(f, u, u, scratch);
          for (var i = 0; i < 8; i++) t[i] ^= u[i];
        }
        out.set(bytes(t).subarray(0, Math.min(32, length - at)), at);
      }
      return out;
    }

    // Salsa20/8's core on the 16 words at `b[at]`, in place, with `x` to work in.
    function salsa8(b, at, x) {
      for (var i = 0; i < 16; i++) x[i] = b[at + i];
      for (i = 0; i < 8; i += 2) {
        var t;
        t = (x[0] + x[12]) | 0; x[4] ^= (t << 7) | (t >>> 25);
        t = (x[4] + x[0]) | 0; x[8] ^= (t << 9) | (t >>> 23);
        t = (x[8] + x[4]) | 0; x[12] ^= (t << 13) | (t >>> 19);
        t = (x[12] + x[8]) | 0; x[0] ^= (t << 18) | (t >>> 14);
        t = (x[5] + x[1]) | 0; x[9] ^= (t << 7) | (t >>> 25);
        t = (x[9] + x[5]) | 0; x[13] ^= (t << 9) | (t >>> 23);
        t = (x[13] + x[9]) | 0; x[1] ^= (t << 13) | (t >>> 19);
        t = (x[1] + x[13]) | 0; x[5] ^= (t << 18) | (t >>> 14);
        t = (x[10] + x[6]) | 0; x[14] ^= (t << 7) | (t >>> 25);
        t = (x[14] + x[10]) | 0; x[2] ^= (t << 9) | (t >>> 23);
        t = (x[2] + x[14]) | 0; x[6] ^= (t << 13) | (t >>> 19);
        t = (x[6] + x[2]) | 0; x[10] ^= (t << 18) | (t >>> 14);
        t = (x[15] + x[11]) | 0; x[3] ^= (t << 7) | (t >>> 25);
        t = (x[3] + x[15]) | 0; x[7] ^= (t << 9) | (t >>> 23);
        t = (x[7] + x[3]) | 0; x[11] ^= (t << 13) | (t >>> 19);
        t = (x[11] + x[7]) | 0; x[15] ^= (t << 18) | (t >>> 14);
        t = (x[0] + x[3]) | 0; x[1] ^= (t << 7) | (t >>> 25);
        t = (x[1] + x[0]) | 0; x[2] ^= (t << 9) | (t >>> 23);
        t = (x[2] + x[1]) | 0; x[3] ^= (t << 13) | (t >>> 19);
        t = (x[3] + x[2]) | 0; x[0] ^= (t << 18) | (t >>> 14);
        t = (x[5] + x[4]) | 0; x[6] ^= (t << 7) | (t >>> 25);
        t = (x[6] + x[5]) | 0; x[7] ^= (t << 9) | (t >>> 23);
        t = (x[7] + x[6]) | 0; x[4] ^= (t << 13) | (t >>> 19);
        t = (x[4] + x[7]) | 0; x[5] ^= (t << 18) | (t >>> 14);
        t = (x[10] + x[9]) | 0; x[11] ^= (t << 7) | (t >>> 25);
        t = (x[11] + x[10]) | 0; x[8] ^= (t << 9) | (t >>> 23);
        t = (x[8] + x[11]) | 0; x[9] ^= (t << 13) | (t >>> 19);
        t = (x[9] + x[8]) | 0; x[10] ^= (t << 18) | (t >>> 14);
        t = (x[15] + x[14]) | 0; x[12] ^= (t << 7) | (t >>> 25);
        t = (x[12] + x[15]) | 0; x[13] ^= (t << 9) | (t >>> 23);
        t = (x[13] + x[12]) | 0; x[14] ^= (t << 13) | (t >>> 19);
        t = (x[14] + x[13]) | 0; x[15] ^= (t << 18) | (t >>> 14);
      }
      for (i = 0; i < 16; i++) b[at + i] = (b[at + i] + x[i]) | 0;
    }

    // BlockMix: the 2r blocks of 16 words at `b[from]` mixed into `y[to]`, the even ones
    // first, then the odd.
    function blockMix(b, from, y, to, r, x, s) {
      for (var k = 0; k < 16; k++) s[k] = b[from + (2 * r - 1) * 16 + k];
      for (var i = 0; i < 2 * r; i++) {
        for (k = 0; k < 16; k++) s[k] ^= b[from + i * 16 + k];
        salsa8(s, 0, x);
        y.set(s, to + ((i % 2) * r + (i >> 1)) * 16);
      }
    }

    // scrypt (RFC 7914): `length` bytes, or null when its memory can't be had.
    function scrypt(password, salt, logN, r, p, length) {
      var n = Math.pow(2, logN);
      var words = 32 * r;
      var v, t, b;
      try {
        v = new Int32Array(n * words);
        t = new Int32Array(words);
      } catch (e) {
        return null;
      }
      var start = pbkdf2(password, salt, 1, p * words * 4);
      var view = new DataView(start.buffer);
      b = new Int32Array(p * words);
      for (var i = 0; i < b.length; i++) b[i] = view.getInt32(i * 4, true);
      var x = new Int32Array(16), s = new Int32Array(16);
      for (var part = 0; part < p; part++) {
        var at = part * words;
        for (i = 0; i < n; i++) {
          v.set(b.subarray(at, at + words), i * words);
          blockMix(v, i * words, b, at, r, x, s);
        }
        for (i = 0; i < n; i++) {
          // Integerify: the last block's first word (N is at most 2^31).
          var j = (b[at + (2 * r - 1) * 16] >>> 0) % n;
          for (var k = 0; k < words; k++) t[k] = b[at + k] ^ v[j * words + k];
          blockMix(t, 0, b, at, r, x, s);
        }
      }
      for (i = 0; i < b.length; i++) view.setInt32(i * 4, b[i], true);
      return pbkdf2(password, start, 1, length);
    }

    return {
      // `__crypto_kdf(what, password, salt, a, b, c, length)`: PBKDF2 with `a` iterations,
      // or scrypt with N = 2^`a`, r = `b` and p = `c`, as `net`'s outcome. (The module's
      // code checks the parameters before.)
      kdf: function (what, password, salt, a, b, c, length) {
        var data = what === 0 ? pbkdf2(password, salt, a, length) : scrypt(password, salt, a, b, c, length);
        return data
          ? { ok: true, n: 0, data: data, text: "" }
          : { ok: false, n: 0, data: new Uint8Array(0), text: "ENOMEM" };
      },
      sha1: sha1,
      sha256: sha256,
      sha512: sha512,
      start: function (kind) {
        return new Progress(kind).store();
      },
      start_checked: function () {
        return new Progress(4).store();
      },
      add: function (state, data) {
        return load(state).add(data).store();
      },
      end: function (state) {
        return bytes(load(state).end().h);
      },
      attacked: function (state) {
        return state[0] === 4 ? load(state).end().found : 0;
      },
      hmac_sha256: function (key, data) {
        return hmac(sha256, 64, key, data);
      },
      hmac_sha512: function (key, data) {
        return hmac(sha512, 128, key, data);
      },
      // 1 when `a` and `b` hold the same bytes, else 0: every byte is looked at, the
      // differences ORed together, whatever they hold.
      equal: function (a, b) {
        if (a.length !== b.length) return 0;
        var diff = 0;
        for (var i = 0; i < a.length; i++) diff |= a[i] ^ b[i];
        return diff === 0 ? 1 : 0;
      },
    };
  })();
