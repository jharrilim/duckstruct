// The `compress` module's leaves (`Duckstruct.Lib.Compress`), which natively are zlib's. Loaded
// only when a program uses one. All assignments are idempotent so the same file may be embedded
// multiple times.
//
// The browser's `CompressionStream` and `DecompressionStream` only give what they make later, and
// these are called for what they give. So this is DEFLATE itself:
//
// - `deflate` does what zlib's does (crates/codegen/vendor/zlib: `deflate.c` and `trees.c`, with
//   their names), step by step, so that it gives the same bytes. It's called with all of the data at
//   once, so what those have for being called again is left out. zlib is (C) 1995-2026 Jean-loup
//   Gailly and Mark Adler, under its licence, which is in `vendor/zlib/LICENSE`; this is an altered
//   version of it.
// - `inflate` is written for JavaScript. It takes what zlib's does, and says the same of what it doesn't.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Compress =
  Duckstruct.Lib.Compress ||
  (function () {
    var CRC = new Int32Array(256);
    for (var n = 0; n < 256; n++) {
      var c = n;
      for (var k = 0; k < 8; k++) c = c & 1 ? (c >>> 1) ^ 0xedb88320 : c >>> 1;
      CRC[n] = c;
    }
    function crc32(data, from, to) {
      if (from === undefined) from = 0;
      if (to === undefined) to = data.length;
      var c = -1;
      for (var i = from; i < to; i++) c = CRC[(c ^ data[i]) & 255] ^ (c >>> 8);
      return (c ^ -1) >>> 0;
    }
    function adler32(data) {
      var a = 1;
      var b = 0;
      for (var i = 0; i < data.length; ) {
        // (As many as can be added up before a sum is too big to be exact.)
        var end = Math.min(i + 5552, data.length);
        for (; i < end; i++) b += a += data[i];
        a %= 65521;
        b %= 65521;
      }
      return b * 65536 + a;
    }

    // Bytes, with more room made as they need it.
    function Out(room) {
      this.data = new Uint8Array(room);
      this.length = 0;
    }
    Out.prototype.need = function (n) {
      if (this.length + n <= this.data.length) return;
      var more = new Uint8Array(Math.max(this.data.length * 2, this.length + n));
      more.set(this.data.subarray(0, this.length));
      this.data = more;
    };
    Out.prototype.done = function () {
      // (Not a view of what may have much more room.)
      return this.data.slice(0, this.length);
    };

    var LENGTH_EXTRA = [0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0];
    var DIST_EXTRA = [0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13];
    var BL_ORDER = [16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15];

    // ---- trees.c ----

    var L_CODES = 286;
    var D_CODES = 30;
    var BL_CODES = 19;
    var HEAP_SIZE = 2 * L_CODES + 1;
    var END_BLOCK = 256;

    var LENGTH_CODE = new Uint8Array(256);
    var BASE_LENGTH = new Int32Array(29);
    var DIST_CODE = new Uint8Array(512);
    var BASE_DIST = new Int32Array(D_CODES);
    (function () {
      var length = 0;
      for (var code = 0; code < 28; code++) {
        BASE_LENGTH[code] = length;
        for (var n = 0; n < 1 << LENGTH_EXTRA[code]; n++) LENGTH_CODE[length++] = code;
      }
      // (258 has a code of its own, and its base isn't used.)
      LENGTH_CODE[255] = 28;
      var dist = 0;
      for (code = 0; code < 16; code++) {
        BASE_DIST[code] = dist;
        for (n = 0; n < 1 << DIST_EXTRA[code]; n++) DIST_CODE[dist++] = code;
      }
      dist >>= 7;
      for (; code < D_CODES; code++) {
        BASE_DIST[code] = dist << 7;
        for (n = 0; n < 1 << (DIST_EXTRA[code] - 7); n++) DIST_CODE[256 + dist++] = code;
      }
    })();
    function dCode(dist) {
      return dist < 256 ? DIST_CODE[dist] : DIST_CODE[256 + (dist >>> 7)];
    }

    // A tree: how often each symbol is used or its code, and its parent or the code's length.
    function Tree(size, stat, extra, base, elems, maxLength) {
      this.code = new Uint16Array(size);
      this.freq = this.code;
      this.len = new Uint16Array(size);
      this.dad = this.len;
      this.stat = stat;
      this.extra = extra;
      this.base = base;
      this.elems = elems;
      this.maxLength = maxLength;
      this.maxCode = 0;
    }
    function genCodes(tree, maxCode, count) {
      var next = new Uint16Array(16);
      var code = 0;
      for (var bits = 1; bits <= 15; bits++) next[bits] = code = (code + count[bits - 1]) << 1;
      for (var n = 0; n <= maxCode; n++) {
        var len = tree.len[n];
        if (len === 0) continue;
        var c = next[len]++;
        var turned = 0;
        for (var i = 0; i < len; i++) {
          turned = (turned << 1) | (c & 1);
          c >>>= 1;
        }
        tree.code[n] = turned;
      }
    }
    var STATIC_L = new Tree(L_CODES + 2);
    var STATIC_D = new Tree(D_CODES);
    (function () {
      var count = new Uint16Array(16);
      for (var n = 0; n < 288; n++) {
        STATIC_L.len[n] = n < 144 ? 8 : n < 256 ? 9 : n < 280 ? 7 : 8;
        count[STATIC_L.len[n]]++;
      }
      genCodes(STATIC_L, L_CODES + 1, count);
      count.fill(0);
      STATIC_D.len.fill(5);
      count[5] = D_CODES;
      genCodes(STATIC_D, D_CODES - 1, count);
    })();

    // ---- deflate.c ----

    var MIN_MATCH = 3;
    var MAX_MATCH = 258;
    var MIN_LOOKAHEAD = MAX_MATCH + MIN_MATCH + 1;
    var W_SIZE = 32768;
    var W_MASK = W_SIZE - 1;
    var WINDOW_SIZE = 2 * W_SIZE;
    var MAX_DIST = W_SIZE - MIN_LOOKAHEAD;
    var HASH_MASK = 32767;
    var HASH_SHIFT = 5;
    var SYM_END = 16384 - 1;
    // Good length, longest lazy match, nice length, and longest chain, by level.
    var LEVELS = [
      [0, 0, 0, 0],
      [4, 4, 8, 4],
      [4, 5, 16, 8],
      [4, 6, 32, 32],
      [4, 4, 16, 16],
      [8, 16, 32, 32],
      [8, 16, 128, 128],
      [8, 32, 128, 256],
      [32, 128, 258, 1024],
      [32, 258, 258, 4096],
    ];

    function Deflater(data, level, out) {
      this.data = data;
      this.at = 0;
      this.level = level;
      this.out = out;
      this.window = new Uint8Array(WINDOW_SIZE + MAX_MATCH);
      this.prev = new Uint16Array(W_SIZE);
      this.head = new Uint16Array(HASH_MASK + 1);
      this.insH = 0;
      this.blockStart = 0;
      this.matchLength = this.prevLength = MIN_MATCH - 1;
      this.matchStart = 0;
      this.strstart = 0;
      this.lookahead = 0;
      this.goodMatch = LEVELS[level][0];
      this.maxLazy = LEVELS[level][1];
      this.niceMatch = LEVELS[level][2];
      this.maxChain = LEVELS[level][3];
      this.dists = new Uint16Array(SYM_END + 1);
      this.lits = new Uint8Array(SYM_END + 1);
      this.ltree = new Tree(HEAP_SIZE, STATIC_L, LENGTH_EXTRA, 257, L_CODES, 15);
      this.dtree = new Tree(2 * D_CODES + 1, STATIC_D, DIST_EXTRA, 0, D_CODES, 15);
      this.bltree = new Tree(2 * BL_CODES + 1, null, [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 3, 7], 0, BL_CODES, 7);
      this.heap = new Int32Array(HEAP_SIZE);
      this.heapLen = 0;
      this.heapMax = 0;
      this.depth = new Uint8Array(HEAP_SIZE);
      this.blCount = new Uint16Array(16);
      this.bits = 0;
      this.nbits = 0;
      this.initBlock();
    }
    var D = Deflater.prototype;

    D.initBlock = function () {
      this.ltree.freq.fill(0, 0, L_CODES);
      this.dtree.freq.fill(0, 0, D_CODES);
      this.bltree.freq.fill(0, 0, BL_CODES);
      this.ltree.freq[END_BLOCK] = 1;
      this.optLen = this.staticLen = 0;
      this.symNext = 0;
    };
    D.send = function (value, length) {
      this.bits |= value << this.nbits;
      this.nbits += length;
      while (this.nbits >= 8) {
        this.out.data[this.out.length++] = this.bits;
        this.bits >>>= 8;
        this.nbits -= 8;
      }
    };
    D.windup = function () {
      if (this.nbits > 0) this.out.data[this.out.length++] = this.bits;
      this.bits = 0;
      this.nbits = 0;
    };

    D.downHeap = function (tree, k) {
      var heap = this.heap;
      var depth = this.depth;
      var freq = tree.freq;
      var v = heap[k];
      for (var j = k << 1; j <= this.heapLen; j <<= 1) {
        if (j < this.heapLen) {
          var a = heap[j + 1];
          var b = heap[j];
          if (freq[a] < freq[b] || (freq[a] === freq[b] && depth[a] <= depth[b])) j++;
        }
        var m = heap[j];
        if (freq[v] < freq[m] || (freq[v] === freq[m] && depth[v] <= depth[m])) break;
        heap[k] = m;
        k = j;
      }
      heap[k] = v;
    };
    D.genBitlen = function (tree) {
      var heap = this.heap;
      var count = this.blCount;
      var maxLength = tree.maxLength;
      var overflow = 0;
      var h, n, bits;
      // (Lengths go where the parents are, so how often each is used stays.)
      count.fill(0);
      tree.len[heap[this.heapMax]] = 0;
      for (h = this.heapMax + 1; h < HEAP_SIZE; h++) {
        n = heap[h];
        bits = tree.len[tree.dad[n]] + 1;
        if (bits > maxLength) {
          bits = maxLength;
          overflow++;
        }
        tree.len[n] = bits;
        if (n > tree.maxCode) continue;
        count[bits]++;
        var extra = n >= tree.base ? tree.extra[n - tree.base] : 0;
        this.optLen += tree.freq[n] * (bits + extra);
        if (tree.stat) this.staticLen += tree.freq[n] * (tree.stat.len[n] + extra);
      }
      if (overflow === 0) return;
      do {
        bits = maxLength - 1;
        while (count[bits] === 0) bits--;
        count[bits]--;
        count[bits + 1] += 2;
        count[maxLength]--;
        overflow -= 2;
      } while (overflow > 0);
      for (bits = maxLength; bits !== 0; bits--) {
        n = count[bits];
        while (n !== 0) {
          var m = heap[--h];
          if (m > tree.maxCode) continue;
          if (tree.len[m] !== bits) {
            this.optLen += (bits - tree.len[m]) * tree.freq[m];
            tree.len[m] = bits;
          }
          n--;
        }
      }
    };
    D.buildTree = function (tree) {
      var heap = this.heap;
      var maxCode = -1;
      var node, n;
      this.heapLen = 0;
      this.heapMax = HEAP_SIZE;
      for (n = 0; n < tree.elems; n++) {
        if (tree.freq[n] !== 0) {
          heap[++this.heapLen] = maxCode = n;
          this.depth[n] = 0;
        } else tree.len[n] = 0;
      }
      while (this.heapLen < 2) {
        node = heap[++this.heapLen] = maxCode < 2 ? ++maxCode : 0;
        tree.freq[node] = 1;
        this.depth[node] = 0;
        this.optLen--;
        if (tree.stat) this.staticLen -= tree.stat.len[node];
      }
      tree.maxCode = maxCode;
      for (n = this.heapLen >> 1; n >= 1; n--) this.downHeap(tree, n);
      node = tree.elems;
      do {
        n = heap[1];
        heap[1] = heap[this.heapLen--];
        this.downHeap(tree, 1);
        var m = heap[1];
        heap[--this.heapMax] = n;
        heap[--this.heapMax] = m;
        tree.freq[node] = tree.freq[n] + tree.freq[m];
        this.depth[node] = Math.max(this.depth[n], this.depth[m]) + 1;
        tree.dad[n] = tree.dad[m] = node;
        heap[1] = node++;
        this.downHeap(tree, 1);
      } while (this.heapLen >= 2);
      heap[--this.heapMax] = heap[1];
      this.genBitlen(tree);
      genCodes(tree, maxCode, this.blCount);
    };

    // The lengths of a tree's codes, those alike put together: calls `each(symbol, bits, extra)`.
    function runs(tree, maxCode, each) {
      var prevlen = -1;
      var nextlen = tree.len[0];
      var count = 0;
      var maxCount = nextlen === 0 ? 138 : 7;
      var minCount = nextlen === 0 ? 3 : 4;
      for (var n = 0; n <= maxCode; n++) {
        var curlen = nextlen;
        nextlen = n === maxCode ? 0xffff : tree.len[n + 1];
        if (++count < maxCount && curlen === nextlen) continue;
        if (count < minCount) {
          do each(curlen, 0, 0);
          while (--count !== 0);
        } else if (curlen !== 0) {
          if (curlen !== prevlen) {
            each(curlen, 0, 0);
            count--;
          }
          each(16, count - 3, 2);
        } else if (count <= 10) each(17, count - 3, 3);
        else each(18, count - 11, 7);
        count = 0;
        prevlen = curlen;
        maxCount = nextlen === 0 ? 138 : curlen === nextlen ? 6 : 7;
        minCount = nextlen === 0 || curlen === nextlen ? 3 : 4;
      }
    }

    D.compressBlock = function (ltree, dtree) {
      for (var i = 0; i < this.symNext; i++) {
        var dist = this.dists[i];
        var lc = this.lits[i];
        if (dist === 0) this.send(ltree.code[lc], ltree.len[lc]);
        else {
          var code = LENGTH_CODE[lc];
          this.send(ltree.code[code + 257], ltree.len[code + 257]);
          if (LENGTH_EXTRA[code] !== 0) this.send(lc - BASE_LENGTH[code], LENGTH_EXTRA[code]);
          code = dCode(--dist);
          this.send(dtree.code[code], dtree.len[code]);
          if (DIST_EXTRA[code] !== 0) this.send(dist - BASE_DIST[code], DIST_EXTRA[code]);
        }
      }
      this.send(ltree.code[END_BLOCK], ltree.len[END_BLOCK]);
    };
    D.stored = function (bytes, last) {
      var n = bytes.length;
      this.out.need(n + 8);
      this.send(last, 3);
      this.windup();
      var data = this.out.data;
      var at = this.out.length;
      data[at] = n;
      data[at + 1] = n >> 8;
      data[at + 2] = ~n;
      data[at + 3] = ~n >> 8;
      data.set(bytes, at + 4);
      this.out.length = at + 4 + n;
    };
    // `_tr_flush_block`, of what's been read since the last one.
    D.flushBlock = function (last) {
      var self = this;
      var length = this.strstart - this.blockStart;
      this.buildTree(this.ltree);
      this.buildTree(this.dtree);
      var bl = this.bltree;
      var count = function (symbol) {
        bl.freq[symbol]++;
      };
      runs(this.ltree, this.ltree.maxCode, count);
      runs(this.dtree, this.dtree.maxCode, count);
      this.buildTree(bl);
      var maxBlindex = BL_CODES - 1;
      while (maxBlindex >= 3 && bl.len[BL_ORDER[maxBlindex]] === 0) maxBlindex--;
      this.optLen += 3 * (maxBlindex + 1) + 14;
      var opt = Math.floor((this.optLen + 10) / 8);
      var stat = Math.floor((this.staticLen + 10) / 8);
      if (stat <= opt) opt = stat;
      this.out.need(opt + 600);
      if (length + 4 <= opt && this.blockStart >= 0)
        this.stored(this.window.subarray(this.blockStart, this.strstart), last);
      else if (stat === opt) {
        this.send(2 + last, 3);
        this.compressBlock(STATIC_L, STATIC_D);
      } else {
        this.send(4 + last, 3);
        this.send(this.ltree.maxCode - 256, 5);
        this.send(this.dtree.maxCode, 5);
        this.send(maxBlindex - 3, 4);
        for (var rank = 0; rank <= maxBlindex; rank++) this.send(bl.len[BL_ORDER[rank]], 3);
        var each = function (symbol, extra, bits) {
          self.send(bl.code[symbol], bl.len[symbol]);
          if (bits) self.send(extra, bits);
        };
        runs(this.ltree, this.ltree.maxCode, each);
        runs(this.dtree, this.dtree.maxCode, each);
        this.compressBlock(this.ltree, this.dtree);
      }
      this.initBlock();
      if (last) this.windup();
      this.blockStart = this.strstart;
    };

    D.tally = function (dist, lc) {
      this.dists[this.symNext] = dist;
      this.lits[this.symNext++] = lc;
      if (dist === 0) this.ltree.freq[lc]++;
      else {
        this.ltree.freq[LENGTH_CODE[lc] + 257]++;
        this.dtree.freq[dCode(dist - 1)]++;
      }
      return this.symNext === SYM_END;
    };
    // Puts the three bytes at `str` in the table of where they've been, and gives where they were.
    D.insert = function (str) {
      this.insH = ((this.insH << HASH_SHIFT) ^ this.window[str + 2]) & HASH_MASK;
      var before = (this.prev[str & W_MASK] = this.head[this.insH]);
      this.head[this.insH] = str;
      return before;
    };
    function slide(table) {
      for (var i = 0; i < table.length; i++) table[i] = table[i] >= W_SIZE ? table[i] - W_SIZE : 0;
    }
    D.fillWindow = function () {
      do {
        var more = WINDOW_SIZE - this.lookahead - this.strstart;
        if (this.strstart >= W_SIZE + MAX_DIST) {
          this.window.copyWithin(0, W_SIZE, 2 * W_SIZE - more);
          this.matchStart -= W_SIZE;
          this.strstart -= W_SIZE;
          this.blockStart -= W_SIZE;
          slide(this.head);
          slide(this.prev);
          more += W_SIZE;
        }
        var n = Math.min(more, this.data.length - this.at);
        if (n === 0) break;
        var to = this.strstart + this.lookahead;
        this.window.set(this.data.subarray(this.at, this.at + n), to);
        this.at += n;
        this.lookahead += n;
        // (What was at the end when there was too little to find it by: only at the very start.)
        if (this.lookahead >= MIN_MATCH)
          this.insH = ((this.window[this.strstart] << HASH_SHIFT) ^ this.window[this.strstart + 1]) & HASH_MASK;
      } while (this.lookahead < MIN_LOOKAHEAD && this.at < this.data.length);
      // What's compared past the end is always the same.
      this.window.fill(0, this.strstart + this.lookahead, Math.min(this.strstart + this.lookahead + MAX_MATCH, this.window.length));
    };
    D.longestMatch = function (match) {
      var window = this.window;
      var prev = this.prev;
      var chain = this.prevLength >= this.goodMatch ? this.maxChain >> 2 : this.maxChain;
      var scan = this.strstart;
      var best = this.prevLength;
      var nice = Math.min(this.niceMatch, this.lookahead);
      var limit = scan > MAX_DIST ? scan - MAX_DIST : 0;
      var end1 = window[scan + best - 1];
      var end = window[scan + best];
      do {
        if (
          window[match + best] !== end ||
          window[match + best - 1] !== end1 ||
          window[match] !== window[scan] ||
          window[match + 1] !== window[scan + 1]
        )
          continue;
        var len = 3;
        while (len < MAX_MATCH && window[match + len] === window[scan + len]) len++;
        if (len > best) {
          this.matchStart = match;
          best = len;
          if (len >= nice) break;
          end1 = window[scan + best - 1];
          end = window[scan + best];
        }
      } while ((match = prev[match & W_MASK]) > limit && --chain !== 0);
      return Math.min(best, this.lookahead);
    };
    D.fast = function () {
      for (;;) {
        if (this.lookahead < MIN_LOOKAHEAD) {
          this.fillWindow();
          if (this.lookahead === 0) break;
        }
        var head = this.lookahead >= MIN_MATCH ? this.insert(this.strstart) : 0;
        if (head !== 0 && this.strstart - head <= MAX_DIST) this.matchLength = this.longestMatch(head);
        var full;
        if (this.matchLength >= MIN_MATCH) {
          full = this.tally(this.strstart - this.matchStart, this.matchLength - MIN_MATCH);
          this.lookahead -= this.matchLength;
          if (this.matchLength <= this.maxLazy && this.lookahead >= MIN_MATCH) {
            while (--this.matchLength !== 0) this.insert(++this.strstart);
            this.strstart++;
          } else {
            this.strstart += this.matchLength;
            this.matchLength = 0;
            this.insH = ((this.window[this.strstart] << HASH_SHIFT) ^ this.window[this.strstart + 1]) & HASH_MASK;
          }
        } else {
          full = this.tally(0, this.window[this.strstart]);
          this.lookahead--;
          this.strstart++;
        }
        if (full) this.flushBlock(0);
      }
    };
    D.slow = function () {
      var available = false;
      for (;;) {
        if (this.lookahead < MIN_LOOKAHEAD) {
          this.fillWindow();
          if (this.lookahead === 0) break;
        }
        var head = this.lookahead >= MIN_MATCH ? this.insert(this.strstart) : 0;
        this.prevLength = this.matchLength;
        var prevMatch = this.matchStart;
        this.matchLength = MIN_MATCH - 1;
        if (head !== 0 && this.prevLength < this.maxLazy && this.strstart - head <= MAX_DIST) {
          this.matchLength = this.longestMatch(head);
          if (this.matchLength === MIN_MATCH && this.strstart - this.matchStart > 4096) this.matchLength = MIN_MATCH - 1;
        }
        if (this.prevLength >= MIN_MATCH && this.matchLength <= this.prevLength) {
          var maxInsert = this.strstart + this.lookahead - MIN_MATCH;
          var full = this.tally(this.strstart - 1 - prevMatch, this.prevLength - MIN_MATCH);
          this.lookahead -= this.prevLength - 1;
          this.prevLength -= 2;
          do {
            if (++this.strstart <= maxInsert) this.insert(this.strstart);
          } while (--this.prevLength !== 0);
          available = false;
          this.matchLength = MIN_MATCH - 1;
          this.strstart++;
          if (full) this.flushBlock(0);
        } else {
          if (available && this.tally(0, this.window[this.strstart - 1])) this.flushBlock(0);
          available = true;
          this.strstart++;
          this.lookahead--;
        }
      }
      if (available) this.tally(0, this.window[this.strstart - 1]);
    };

    // `data` compressed at `level` into `format` (0 raw, 1 zlib, 2 gzip).
    function deflate(data, level, format) {
      var out = new Out((data.length >> 1) + 64);
      var put = function (bytes) {
        out.need(bytes.length);
        out.data.set(bytes, out.length);
        out.length += bytes.length;
      };
      var four = function (n, littleEnd) {
        var b = [n >>> 24, (n >>> 16) & 255, (n >>> 8) & 255, n & 255];
        put(littleEnd ? b.reverse() : b);
      };
      if (format === 1) {
        var header = 0x7800 | ((level < 2 ? 0 : level < 6 ? 1 : level === 6 ? 2 : 3) << 6);
        header += 31 - (header % 31);
        put([header >> 8, header & 255]);
      } else if (format === 2) put([31, 139, 8, 0, 0, 0, 0, 0, level === 9 ? 2 : level < 2 ? 4 : 0, 3]);
      var s = new Deflater(data, level, out);
      if (level === 0) {
        var at = 0;
        do {
          var n = Math.min(65535, data.length - at);
          at += n;
          s.stored(data.subarray(at - n, at), at === data.length ? 1 : 0);
        } while (at < data.length);
      } else {
        if (level < 4) {
          s.matchLength = 0;
          s.fast();
        } else s.slow();
        s.flushBlock(1);
      }
      if (format === 1) four(adler32(data));
      else if (format === 2) {
        four(crc32(data), true);
        four(data.length, true);
      }
      return out.done();
    }

    // ---- Inflating ----

    var failed = "";
    // The bytes the last `inflate` read, -1 if it failed, and -2 if the data ended first.
    var used = 0;
    var CUT = "the data ends before the compressed stream does";
    function Failure(why) {
      this.why = why;
    }

    // What codes of these lengths mean, by the next `bits` bits: the symbol * 16 + how long its code is, or
    // 0 for none. Some may mean nothing only where there's one code, of one bit, or none. `name` is what to say otherwise.
    function table(lengths, from, to, name) {
      var count = new Uint16Array(16);
      var i, n;
      for (i = from; i < to; i++) count[lengths[i]]++;
      var bits = 15;
      while (bits > 0 && count[bits] === 0) bits--;
      if (bits === 0) return { bits: 1, codes: new Uint16Array(2) };
      var left = 1;
      for (n = 1; n <= 15; n++) {
        left = left * 2 - count[n];
        if (left < 0) throw new Failure(name);
      }
      if (left > 0 && (bits !== 1 || name === "invalid code lengths set")) throw new Failure(name);
      var next = new Uint16Array(17);
      for (n = 1; n <= 15; n++) next[n + 1] = (next[n] + count[n]) << 1;
      var codes = new Uint16Array(1 << bits);
      for (i = from; i < to; i++) {
        n = lengths[i];
        if (n === 0) continue;
        var c = next[n]++;
        var turned = 0;
        for (var k = 0; k < n; k++) {
          turned = (turned << 1) | (c & 1);
          c >>= 1;
        }
        for (; turned < codes.length; turned += 1 << n) codes[turned] = ((i - from) << 4) | n;
      }
      return { bits: bits, codes: codes };
    }
    var fixed = null;
    function fixedTables() {
      if (!fixed) {
        // (All 32 distances have a code, though the last two mean nothing.)
        var d = new Uint8Array(32).fill(5);
        fixed = [table(STATIC_L.len, 0, 288, ""), table(d, 0, 32, "")];
      }
      return fixed;
    }

    function Inflater(data, out, limit) {
      this.data = data;
      this.at = 0;
      this.out = out;
      this.limit = limit;
      this.hold = 0;
      this.nbits = 0;
    }
    var I = Inflater.prototype;
    I.bitsOf = function (n) {
      while (this.nbits < n) {
        if (this.at >= this.data.length) throw new Failure(CUT);
        this.hold |= this.data[this.at++] << this.nbits;
        this.nbits += 8;
      }
      var value = this.hold & ((1 << n) - 1);
      this.hold >>>= n;
      this.nbits -= n;
      return value;
    };
    I.symbol = function (t, name) {
      // (Near the end there may be fewer bits than the longest code has.)
      while (this.nbits < t.bits && this.at < this.data.length) {
        this.hold |= this.data[this.at++] << this.nbits;
        this.nbits += 8;
      }
      var entry = t.codes[this.hold & ((1 << t.bits) - 1)];
      var n = entry & 15;
      if (n > this.nbits || (n === 0 && this.nbits === 0)) throw new Failure(CUT);
      if (n === 0) throw new Failure(name);
      this.hold >>>= n;
      this.nbits -= n;
      return entry >> 4;
    };
    I.room = function (n) {
      // (`unpack` sees that there's enough.)
      if (this.part) {
        if (this.out.length >= this.limit) throw new Failure("");
        this.out.need(n);
        return;
      }
      if (this.limit >= 0 && this.out.length + n > this.limit) throw new Failure("it decompresses to more than " + this.limit + " bytes");
      this.out.need(n);
    };
    // The bytes that aren't read yet go back, so that `at` is where the next one is.
    I.toByte = function () {
      this.at -= this.nbits >> 3;
      this.hold = 0;
      this.nbits = 0;
    };
    // One stream. What it copies from starts at `start` in `out`.
    I.stream = function (start) {
      var last;
      do {
        last = this.bitsOf(1);
        var kind = this.bitsOf(2);
        if (kind === 3) throw new Failure("invalid block type");
        if (kind === 0) {
          this.toByte();
          if (this.at + 4 > this.data.length) throw new Failure(CUT);
          var n = this.data[this.at] | (this.data[this.at + 1] << 8);
          if ((n ^ 0xffff) !== (this.data[this.at + 2] | (this.data[this.at + 3] << 8))) throw new Failure("invalid stored block lengths");
          this.at += 4;
          var here = Math.min(n, this.data.length - this.at);
          this.room(here);
          this.out.data.set(this.data.subarray(this.at, this.at + here), this.out.length);
          this.out.length += here;
          this.at += here;
          if (here < n) throw new Failure(CUT);
        } else {
          var tables = kind === 1 ? fixedTables() : this.tables();
          this.codes(tables[0], tables[1], start);
        }
      } while (!last);
      this.toByte();
    };
    I.tables = function () {
      var nlen = this.bitsOf(5) + 257;
      var ndist = this.bitsOf(5) + 1;
      var ncode = this.bitsOf(4) + 4;
      if (nlen > 286 || ndist > 30) throw new Failure("too many length or distance symbols");
      var lengths = new Uint8Array(320);
      for (var i = 0; i < ncode; i++) lengths[BL_ORDER[i]] = this.bitsOf(3);
      var t = table(lengths, 0, 19, "invalid code lengths set");
      lengths.fill(0);
      for (i = 0; i < nlen + ndist; ) {
        // (No code is one that zlib takes for a length of 0.)
        var symbol = this.lengthSymbol(t);
        if (symbol < 16) lengths[i++] = symbol;
        else {
          if (symbol === 16 && i === 0) {
            this.bitsOf(2);
            throw new Failure("invalid bit length repeat");
          }
          var value = symbol === 16 ? lengths[i - 1] : 0;
          var run = symbol === 16 ? 3 + this.bitsOf(2) : symbol === 17 ? 3 + this.bitsOf(3) : 11 + this.bitsOf(7);
          if (i + run > nlen + ndist) throw new Failure("invalid bit length repeat");
          while (run--) lengths[i++] = value;
        }
      }
      if (lengths[256] === 0) throw new Failure("invalid code -- missing end-of-block");
      return [
        table(lengths, 0, nlen, "invalid literal/lengths set"),
        table(lengths, nlen, nlen + ndist, "invalid distances set"),
      ];
    };
    I.lengthSymbol = function (t) {
      if (t.codes[0] === 0 && t.bits === 1) {
        this.bitsOf(1);
        return 0;
      }
      return this.symbol(t, "invalid code lengths set");
    };
    var LENGTH_BASE = [3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31, 35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258];
    var DIST_BASE = [
      1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, 257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577,
    ];
    I.codes = function (lt, dt, start) {
      var data = this.data;
      var out = this.out;
      var lcodes = lt.codes;
      var lmask = (1 << lt.bits) - 1;
      for (;;) {
        // Letters are most of it, so they're read here for as long as there's room for more bits.
        var hold = this.hold;
        var nbits = this.nbits;
        var at = this.at;
        var to = out.length;
        var end = Math.min(out.data.length, this.limit >= 0 ? this.limit : Infinity);
        var target = out.data;
        while (to < end && at + 2 < data.length) {
          if (nbits < 15) {
            hold |= (data[at] | (data[at + 1] << 8)) << nbits;
            at += 2;
            nbits += 16;
          }
          var entry = lcodes[hold & lmask];
          if (entry === 0 || entry >= 4096) break;
          target[to++] = entry >> 4;
          hold >>>= entry & 15;
          nbits -= entry & 15;
        }
        this.hold = hold;
        this.nbits = nbits;
        this.at = at;
        out.length = to;

        var symbol = this.symbol(lt, "invalid literal/length code");
        if (symbol < 256) {
          this.room(1);
          out.data[out.length++] = symbol;
          continue;
        }
        if (symbol === 256) return;
        if (symbol > 285) throw new Failure("invalid literal/length code");
        var length = LENGTH_BASE[symbol - 257] + this.bitsOf(LENGTH_EXTRA[symbol - 257]);
        symbol = this.symbol(dt, "invalid distance code");
        if (symbol > 29) throw new Failure("invalid distance code");
        var dist = DIST_BASE[symbol] + this.bitsOf(DIST_EXTRA[symbol]);
        if (dist > out.length - start) throw new Failure("invalid distance too far back");
        this.room(length);
        target = out.data;
        to = out.length;
        for (var i = 0; i < length; i++, to++) target[to] = target[to - dist];
        out.length = to;
      }
    };
    I.byte = function () {
      if (this.at >= this.data.length) throw new Failure(CUT);
      return this.data[this.at++];
    };
    I.gzipHeader = function () {
      var from = this.at;
      if ((this.byte() | (this.byte() << 8)) !== 0x8b1f) throw new Failure("incorrect header check");
      var method = this.byte();
      var flags = this.byte();
      if (method !== 8) throw new Failure("unknown compression method");
      if (flags & 0xe0) throw new Failure("unknown header flags set");
      for (var i = 0; i < 6; i++) this.byte();
      if (flags & 4) {
        var n = this.byte() | (this.byte() << 8);
        if (this.at + n > this.data.length) throw new Failure(CUT);
        this.at += n;
      }
      if (flags & 8) while (this.byte() !== 0);
      if (flags & 16) while (this.byte() !== 0);
      if (flags & 2) {
        var crc = crc32(this.data, from, this.at) & 0xffff;
        if ((this.byte() | (this.byte() << 8)) !== crc) throw new Failure("header crc mismatch");
      }
    };
    // One stream in `format` (which for gzip is a member), whatever comes after it.
    I.one = function (format) {
      if (format === 0) this.stream(0);
      else if (format === 1) {
        var a = this.byte();
        var b = this.byte();
        if (((a << 8) + b) % 31 !== 0) throw new Failure("incorrect header check");
        if ((a & 15) !== 8) throw new Failure("unknown compression method");
        if (a >> 4 > 7) throw new Failure("invalid window size");
        if (b & 32) {
          for (var i = 0; i < 4; i++) this.byte();
          throw new Failure("the data needs a preset dictionary");
        }
        this.stream(0);
        var check = 0;
        for (i = 0; i < 4; i++) check = check * 256 + this.byte();
        if (check !== adler32(this.out.data.subarray(0, this.out.length))) throw new Failure("incorrect data check");
      } else {
        this.gzipHeader();
        var start = this.out.length;
        this.stream(start);
        var four = this;
        var number = function () {
          return (four.byte() | (four.byte() << 8) | (four.byte() << 16) | (four.byte() << 24)) >>> 0;
        };
        if (number() !== crc32(this.out.data, start, this.out.length)) throw new Failure("incorrect data check");
        if (number() !== this.out.length - start) throw new Failure("incorrect length check");
      }
    };
    I.all = function (format) {
      do this.one(format);
      while (format === 2 && this.at < this.data.length);
      var after = this.data.length - this.at;
      if (after > 0) throw new Failure(after + " bytes come after the end of the compressed data");
    };

    // `data` decompressed from `format`. Empty when it can't be, and then `failure` says why.
    function inflate(data, format, limit) {
      limit = Number(limit);
      return unpack(data, limit, data.length < 1024 ? 4096 : data.length * 4, function (from) {
        from.all(format);
      });
    }
    // The stream that starts at `at` in `data`, whatever comes after it.
    function inflateAt(data, at, format, limit) {
      limit = Number(limit);
      // (Then it's only the first `limit` bytes: `start_of` in the module's code.)
      var part = format >= 4;
      return unpack(
        data.subarray(Number(at)),
        limit,
        limit < 0 ? 4096 : 1048576,
        function (from) {
          from.one(part ? format - 4 : format);
        },
        part,
      );
    }
    function unpack(data, limit, room, read, part) {
      failed = "";
      if (limit >= 0 && room > limit + 1) room = limit + 1;
      var out = new Out(room);
      var from = new Inflater(data, out, limit);
      from.part = part;
      if (part && limit === 0) {
        used = 0;
        return new Uint8Array(0);
      }
      try {
        read(from);
      } catch (e) {
        if (!(e instanceof Failure)) throw e;
        if (part && out.length >= limit) {
          used = 0;
          out.length = limit;
          return out.done();
        }
        failed = e.why;
        used = e.why === CUT ? -2 : -1;
        return new Uint8Array(0);
      }
      used = from.at;
      if (part && out.length > limit) out.length = limit;
      return out.done();
    }

    return {
      deflate: deflate,
      inflate: inflate,
      inflate_at: inflateAt,
      used: function () {
        return used;
      },
      failure: function () {
        return failed;
      },
      crc32: function (data) {
        return crc32(data);
      },
      adler32: adler32,
    };
  })();
