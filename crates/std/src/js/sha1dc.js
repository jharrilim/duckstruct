// Whether a block of a SHA-1 is part of one of the known collision attacks, for the `crypto`
// module's `Hasher::sha1_checked` in JavaScript (`Duckstruct.Lib.Sha1dc`). Loaded only when a
// program makes one. All assignments are idempotent so the same file may be embedded multiple
// times.
//
// This is what `sha1collisiondetection` does (`crates/codegen/vendor/sha1dc`, which native
// programs have), and it says the same. Each known attack makes its two inputs differ by one of
// 32 patterns. So for each, the block's twin is worked out from the pattern, and hashed from the
// middle, where the two have the same state, both ways: if it ends where the block did, the two
// collide. `conditions` first passes over the patterns that can't be the block's, by bits every
// block of theirs has: nearly always all of them. It's that library's `ubc_check`, which was
// made by a program, turned into JavaScript.
//
// MIT License
//
// Copyright (c) 2017:
//     Marc Stevens
//     Cryptology Group
//     Centrum Wiskunde & Informatica
//     P.O. Box 94079, 1090 GB Amsterdam, Netherlands
//     marc@marc-stevens.nl
//
//     Dan Shumow
//     Microsoft Research
//     danshu@microsoft.com
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in all
// copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
// SOFTWARE.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Sha1dc =
  Duckstruct.Lib.Sha1dc ||
  (function () {
    // The patterns ("disturbance vectors"): whether of type I or II, its K and b, and the step
    // to hash its twin from. Each has the bit of `conditions` that's its place here.
    var PATTERNS = [
      [1, 43, 0, 58], [1, 44, 0, 58], [1, 45, 0, 58], [1, 46, 0, 58], [1, 46, 2, 58], [1, 47, 0, 58],
      [1, 47, 2, 58], [1, 48, 0, 58], [1, 48, 2, 58], [1, 49, 0, 58], [1, 49, 2, 58], [1, 50, 0, 65],
      [1, 50, 2, 65], [1, 51, 0, 65], [1, 51, 2, 65], [1, 52, 0, 65], [2, 45, 0, 58], [2, 46, 0, 58],
      [2, 46, 2, 58], [2, 47, 0, 58], [2, 48, 0, 58], [2, 49, 0, 58], [2, 49, 2, 58], [2, 50, 0, 65],
      [2, 50, 2, 65], [2, 51, 0, 65], [2, 51, 2, 65], [2, 52, 0, 65], [2, 53, 0, 65], [2, 54, 0, 65],
      [2, 55, 0, 65], [2, 56, 0, 65]
    ];
    var I43_0 = 1 << 0, I44_0 = 1 << 1, I45_0 = 1 << 2, I46_0 = 1 << 3, I46_2 = 1 << 4,
      I47_0 = 1 << 5, I47_2 = 1 << 6, I48_0 = 1 << 7, I48_2 = 1 << 8, I49_0 = 1 << 9,
      I49_2 = 1 << 10, I50_0 = 1 << 11, I50_2 = 1 << 12, I51_0 = 1 << 13, I51_2 = 1 << 14,
      I52_0 = 1 << 15, II45_0 = 1 << 16, II46_0 = 1 << 17, II46_2 = 1 << 18, II47_0 = 1 << 19,
      II48_0 = 1 << 20, II49_0 = 1 << 21, II49_2 = 1 << 22, II50_0 = 1 << 23, II50_2 = 1 << 24,
      II51_0 = 1 << 25, II51_2 = 1 << 26, II52_0 = 1 << 27, II53_0 = 1 << 28, II54_0 = 1 << 29,
      II55_0 = 1 << 30, II56_0 = 1 << 31;

    function left(x, n) {
      return (x << n) | (x >>> (32 - n));
    }

    // By how much the 80 words of a block and its twin's differ, for each pattern.
    var differences = PATTERNS.map(function (p) {
      var K = p[1], b = p[2];
      // The pattern's own words, from step -5, at 5 places on: 16 of them, and the rest by how SHA-1
      // makes a block's words from its first 16, forwards and backwards.
      var v = new Int32Array(85);
      v[K + 20] = 1 << b;
      if (p[0] === 2) v[K + 6] = v[K + 8] = 1 << ((31 + b) % 32);
      for (var t = K + 21; t < 85; t++) v[t] = left(v[t - 3] ^ v[t - 8] ^ v[t - 14] ^ v[t - 16], 1);
      for (t = K + 4; t >= 0; t--) v[t] = left(v[t + 16], 31) ^ v[t + 13] ^ v[t + 8] ^ v[t + 2];
      var d = new Int32Array(80);
      for (t = 5; t < 85; t++) {
        d[t - 5] = v[t] ^ left(v[t - 1], 5) ^ v[t - 2] ^ left(v[t - 3], 30) ^ left(v[t - 4], 30) ^ left(v[t - 5], 30);
      }
      return d;
    });

    // Which patterns the block with the words `W` may be of.
    function conditions(W) {
      var mask = -1;
      mask &= (((((W[44]^W[45])>>>29)&1)-1) | ~(I48_0|I51_0|I52_0|II45_0|II46_0|II50_0|II51_0));
      mask &= (((((W[49]^W[50])>>>29)&1)-1) | ~(I46_0|II45_0|II50_0|II51_0|II55_0|II56_0));
      mask &= (((((W[48]^W[49])>>>29)&1)-1) | ~(I45_0|I52_0|II49_0|II50_0|II54_0|II55_0));
      mask &= ((((W[47]^(W[50]>>>25))&(1<<4))-(1<<4)) | ~(I47_0|I49_0|I51_0|II45_0|II51_0|II56_0));
      mask &= (((((W[47]^W[48])>>>29)&1)-1) | ~(I44_0|I51_0|II48_0|II49_0|II53_0|II54_0));
      mask &= (((((W[46]>>>4)^(W[49]>>>29))&1)-1) | ~(I46_0|I48_0|I50_0|I52_0|II50_0|II55_0));
      mask &= (((((W[46]^W[47])>>>29)&1)-1) | ~(I43_0|I50_0|II47_0|II48_0|II52_0|II53_0));
      mask &= (((((W[45]>>>4)^(W[48]>>>29))&1)-1) | ~(I45_0|I47_0|I49_0|I51_0|II49_0|II54_0));
      mask &= (((((W[45]^W[46])>>>29)&1)-1) | ~(I49_0|I52_0|II46_0|II47_0|II51_0|II52_0));
      mask &= (((((W[44]>>>4)^(W[47]>>>29))&1)-1) | ~(I44_0|I46_0|I48_0|I50_0|II48_0|II53_0));
      mask &= (((((W[43]>>>4)^(W[46]>>>29))&1)-1) | ~(I43_0|I45_0|I47_0|I49_0|II47_0|II52_0));
      mask &= (((((W[43]^W[44])>>>29)&1)-1) | ~(I47_0|I50_0|I51_0|II45_0|II49_0|II50_0));
      mask &= (((((W[42]>>>4)^(W[45]>>>29))&1)-1) | ~(I44_0|I46_0|I48_0|I52_0|II46_0|II51_0));
      mask &= (((((W[41]>>>4)^(W[44]>>>29))&1)-1) | ~(I43_0|I45_0|I47_0|I51_0|II45_0|II50_0));
      mask &= (((((W[40]^W[41])>>>29)&1)-1) | ~(I44_0|I47_0|I48_0|II46_0|II47_0|II56_0));
      mask &= (((((W[54]^W[55])>>>29)&1)-1) | ~(I51_0|II47_0|II50_0|II55_0|II56_0));
      mask &= (((((W[53]^W[54])>>>29)&1)-1) | ~(I50_0|II46_0|II49_0|II54_0|II55_0));
      mask &= (((((W[52]^W[53])>>>29)&1)-1) | ~(I49_0|II45_0|II48_0|II53_0|II54_0));
      mask &= ((((W[50]^(W[53]>>>25))&(1<<4))-(1<<4)) | ~(I50_0|I52_0|II46_0|II48_0|II54_0));
      mask &= (((((W[50]^W[51])>>>29)&1)-1) | ~(I47_0|II46_0|II51_0|II52_0|II56_0));
      mask &= ((((W[49]^(W[52]>>>25))&(1<<4))-(1<<4)) | ~(I49_0|I51_0|II45_0|II47_0|II53_0));
      mask &= ((((W[48]^(W[51]>>>25))&(1<<4))-(1<<4)) | ~(I48_0|I50_0|I52_0|II46_0|II52_0));
      mask &= (((((W[42]^W[43])>>>29)&1)-1) | ~(I46_0|I49_0|I50_0|II48_0|II49_0));
      mask &= (((((W[41]^W[42])>>>29)&1)-1) | ~(I45_0|I48_0|I49_0|II47_0|II48_0));
      mask &= (((((W[40]>>>4)^(W[43]>>>29))&1)-1) | ~(I44_0|I46_0|I50_0|II49_0|II56_0));
      mask &= (((((W[39]>>>4)^(W[42]>>>29))&1)-1) | ~(I43_0|I45_0|I49_0|II48_0|II55_0));
      if (mask & (I44_0|I48_0|II47_0|II54_0|II56_0)) mask &= (((((W[38]>>>4)^(W[41]>>>29))&1)-1) | ~(I44_0|I48_0|II47_0|II54_0|II56_0));
      mask &= (((((W[37]>>>4)^(W[40]>>>29))&1)-1) | ~(I43_0|I47_0|II46_0|II53_0|II55_0));
      if (mask & (I52_0|II48_0|II51_0|II56_0)) mask &= (((((W[55]^W[56])>>>29)&1)-1) | ~(I52_0|II48_0|II51_0|II56_0));
      if (mask & (I52_0|II48_0|II50_0|II56_0)) mask &= ((((W[52]^(W[55]>>>25))&(1<<4))-(1<<4)) | ~(I52_0|II48_0|II50_0|II56_0));
      if (mask & (I51_0|II47_0|II49_0|II55_0)) mask &= ((((W[51]^(W[54]>>>25))&(1<<4))-(1<<4)) | ~(I51_0|II47_0|II49_0|II55_0));
      if (mask & (I48_0|II47_0|II52_0|II53_0)) mask &= (((((W[51]^W[52])>>>29)&1)-1) | ~(I48_0|II47_0|II52_0|II53_0));
      if (mask & (I46_0|I49_0|II45_0|II48_0)) mask &= (((((W[36]>>>4)^(W[40]>>>29))&1)-1) | ~(I46_0|I49_0|II45_0|II48_0));
      if (mask & (I52_0|II48_0|II49_0)) mask &= ((0-(((W[53]^W[56])>>>29)&1)) | ~(I52_0|II48_0|II49_0));
      if (mask & (I50_0|II46_0|II47_0)) mask &= ((0-(((W[51]^W[54])>>>29)&1)) | ~(I50_0|II46_0|II47_0));
      if (mask & (I49_0|I51_0|II45_0)) mask &= ((0-(((W[50]^W[52])>>>29)&1)) | ~(I49_0|I51_0|II45_0));
      if (mask & (I48_0|I50_0|I52_0)) mask &= ((0-(((W[49]^W[51])>>>29)&1)) | ~(I48_0|I50_0|I52_0));
      if (mask & (I47_0|I49_0|I51_0)) mask &= ((0-(((W[48]^W[50])>>>29)&1)) | ~(I47_0|I49_0|I51_0));
      if (mask & (I46_0|I48_0|I50_0)) mask &= ((0-(((W[47]^W[49])>>>29)&1)) | ~(I46_0|I48_0|I50_0));
      if (mask & (I45_0|I47_0|I49_0)) mask &= ((0-(((W[46]^W[48])>>>29)&1)) | ~(I45_0|I47_0|I49_0));
      mask &= ((((W[45]^W[47])&(1<<6))-(1<<6)) | ~(I47_2|I49_2|I51_2));
      if (mask & (I44_0|I46_0|I48_0)) mask &= ((0-(((W[45]^W[47])>>>29)&1)) | ~(I44_0|I46_0|I48_0));
      mask &= (((((W[44]^W[46])>>>6)&1)-1) | ~(I46_2|I48_2|I50_2));
      if (mask & (I43_0|I45_0|I47_0)) mask &= ((0-(((W[44]^W[46])>>>29)&1)) | ~(I43_0|I45_0|I47_0));
      mask &= ((0-((W[41]^(W[42]>>>5))&(1<<1))) | ~(I48_2|II46_2|II51_2));
      mask &= ((0-((W[40]^(W[41]>>>5))&(1<<1))) | ~(I47_2|I51_2|II50_2));
      if (mask & (I44_0|I46_0|II56_0)) mask &= ((0-(((W[40]^W[42])>>>4)&1)) | ~(I44_0|I46_0|II56_0));
      mask &= ((0-((W[39]^(W[40]>>>5))&(1<<1))) | ~(I46_2|I50_2|II49_2));
      if (mask & (I43_0|I45_0|II55_0)) mask &= ((0-(((W[39]^W[41])>>>4)&1)) | ~(I43_0|I45_0|II55_0));
      if (mask & (I44_0|II54_0|II56_0)) mask &= ((0-(((W[38]^W[40])>>>4)&1)) | ~(I44_0|II54_0|II56_0));
      if (mask & (I43_0|II53_0|II55_0)) mask &= ((0-(((W[37]^W[39])>>>4)&1)) | ~(I43_0|II53_0|II55_0));
      mask &= ((0-((W[36]^(W[37]>>>5))&(1<<1))) | ~(I47_2|I50_2|II46_2));
      if (mask & (I45_0|I48_0|II47_0)) mask &= (((((W[35]>>>4)^(W[39]>>>29))&1)-1) | ~(I45_0|I48_0|II47_0));
      if (mask & (I48_0|II48_0)) mask &= ((0-((W[63]^(W[64]>>>5))&(1<<0))) | ~(I48_0|II48_0));
      if (mask & (I45_0|II45_0)) mask &= ((0-((W[63]^(W[64]>>>5))&(1<<1))) | ~(I45_0|II45_0));
      if (mask & (I47_0|II47_0)) mask &= ((0-((W[62]^(W[63]>>>5))&(1<<0))) | ~(I47_0|II47_0));
      if (mask & (I46_0|II46_0)) mask &= ((0-((W[61]^(W[62]>>>5))&(1<<0))) | ~(I46_0|II46_0));
      mask &= ((0-((W[61]^(W[62]>>>5))&(1<<2))) | ~(I46_2|II46_2));
      if (mask & (I45_0|II45_0)) mask &= ((0-((W[60]^(W[61]>>>5))&(1<<0))) | ~(I45_0|II45_0));
      if (mask & (II51_0|II54_0)) mask &= (((((W[58]^W[59])>>>29)&1)-1) | ~(II51_0|II54_0));
      if (mask & (II50_0|II53_0)) mask &= (((((W[57]^W[58])>>>29)&1)-1) | ~(II50_0|II53_0));
      if (mask & (II52_0|II54_0)) mask &= ((((W[56]^(W[59]>>>25))&(1<<4))-(1<<4)) | ~(II52_0|II54_0));
      if (mask & (II51_0|II52_0)) mask &= ((0-(((W[56]^W[59])>>>29)&1)) | ~(II51_0|II52_0));
      if (mask & (II49_0|II52_0)) mask &= (((((W[56]^W[57])>>>29)&1)-1) | ~(II49_0|II52_0));
      if (mask & (II51_0|II53_0)) mask &= ((((W[55]^(W[58]>>>25))&(1<<4))-(1<<4)) | ~(II51_0|II53_0));
      if (mask & (II50_0|II52_0)) mask &= ((((W[54]^(W[57]>>>25))&(1<<4))-(1<<4)) | ~(II50_0|II52_0));
      if (mask & (II49_0|II51_0)) mask &= ((((W[53]^(W[56]>>>25))&(1<<4))-(1<<4)) | ~(II49_0|II51_0));
      mask &= ((((W[51]^(W[50]>>>5))&(1<<1))-(1<<1)) | ~(I50_2|II46_2));
      mask &= ((((W[48]^W[50])&(1<<6))-(1<<6)) | ~(I50_2|II46_2));
      if (mask & (I51_0|I52_0)) mask &= ((0-(((W[48]^W[55])>>>29)&1)) | ~(I51_0|I52_0));
      mask &= ((((W[47]^W[49])&(1<<6))-(1<<6)) | ~(I49_2|I51_2));
      mask &= ((((W[48]^(W[47]>>>5))&(1<<1))-(1<<1)) | ~(I47_2|II51_2));
      mask &= ((((W[46]^W[48])&(1<<6))-(1<<6)) | ~(I48_2|I50_2));
      mask &= ((((W[47]^(W[46]>>>5))&(1<<1))-(1<<1)) | ~(I46_2|II50_2));
      mask &= ((0-((W[44]^(W[45]>>>5))&(1<<1))) | ~(I51_2|II49_2));
      mask &= ((((W[43]^W[45])&(1<<6))-(1<<6)) | ~(I47_2|I49_2));
      mask &= (((((W[42]^W[44])>>>6)&1)-1) | ~(I46_2|I48_2));
      mask &= ((((W[43]^(W[42]>>>5))&(1<<1))-(1<<1)) | ~(II46_2|II51_2));
      mask &= ((((W[42]^(W[41]>>>5))&(1<<1))-(1<<1)) | ~(I51_2|II50_2));
      mask &= ((((W[41]^(W[40]>>>5))&(1<<1))-(1<<1)) | ~(I50_2|II49_2));
      if (mask & (I52_0|II51_0)) mask &= ((((W[39]^(W[43]>>>25))&(1<<4))-(1<<4)) | ~(I52_0|II51_0));
      if (mask & (I51_0|II50_0)) mask &= ((((W[38]^(W[42]>>>25))&(1<<4))-(1<<4)) | ~(I51_0|II50_0));
      if (mask & (I48_2|I51_2)) mask &= ((0-((W[37]^(W[38]>>>5))&(1<<1))) | ~(I48_2|I51_2));
      if (mask & (I50_0|II49_0)) mask &= ((((W[37]^(W[41]>>>25))&(1<<4))-(1<<4)) | ~(I50_0|II49_0));
      if (mask & (II52_0|II54_0)) mask &= ((0-((W[36]^W[38])&(1<<4))) | ~(II52_0|II54_0));
      mask &= ((0-((W[35]^(W[36]>>>5))&(1<<1))) | ~(I46_2|I49_2));
      if (mask & (I51_0|II47_0)) mask &= ((((W[35]^(W[39]>>>25))&(1<<3))-(1<<3)) | ~(I51_0|II47_0));
      if (mask) {
        if (mask & I43_0) if (!((W[61]^(W[62]>>>5)) & (1<<1)) || !(!((W[59]^(W[63]>>>25)) & (1<<5))) || !((W[58]^(W[63]>>>30)) & (1<<0))) mask &= ~I43_0;
        if (mask & I44_0) if (!((W[62]^(W[63]>>>5)) & (1<<1)) || !(!((W[60]^(W[64]>>>25)) & (1<<5))) || !((W[59]^(W[64]>>>30)) & (1<<0))) mask &= ~I44_0;
        if (mask & I46_2) mask &= ((~((W[40]^W[42])>>>2)) | ~I46_2);
        if (mask & I47_2) if (!((W[62]^(W[63]>>>5)) & (1<<2)) || !(!((W[41]^W[43]) & (1<<6)))) mask &= ~I47_2;
        if (mask & I48_2) if (!((W[63]^(W[64]>>>5)) & (1<<2)) || !(!((W[48]^(W[49]<<5)) & (1<<6)))) mask &= ~I48_2;
        if (mask & I49_2) if (!(!((W[49]^(W[50]<<5)) & (1<<6))) || !((W[42]^W[50]) & (1<<1)) || !(!((W[39]^(W[40]<<5)) & (1<<6))) || !((W[38]^W[40]) & (1<<1))) mask &= ~I49_2;
        if (mask & I50_0) mask &= ((((W[36]^W[37])<<7)) | ~I50_0);
        if (mask & I50_2) mask &= ((((W[43]^W[51])<<11)) | ~I50_2);
        if (mask & I51_0) mask &= ((((W[37]^W[38])<<9)) | ~I51_0);
        if (mask & I51_2) if (!(!((W[51]^(W[52]<<5)) & (1<<6))) || !(!((W[49]^W[51]) & (1<<6))) || !(!((W[37]^(W[37]>>>5)) & (1<<1))) || !(!((W[35]^(W[39]>>>25)) & (1<<5)))) mask &= ~I51_2;
        if (mask & I52_0) mask &= ((((W[38]^W[39])<<11)) | ~I52_0);
        if (mask & II46_2) mask &= ((((W[47]^W[51])<<17)) | ~II46_2);
        if (mask & II48_0) if (!(!((W[36]^(W[40]>>>25)) & (1<<3))) || !((W[35]^(W[40]<<2)) & (1<<30))) mask &= ~II48_0;
        if (mask & II49_0) if (!(!((W[37]^(W[41]>>>25)) & (1<<3))) || !((W[36]^(W[41]<<2)) & (1<<30))) mask &= ~II49_0;
        if (mask & II49_2) if (!(!((W[53]^(W[54]<<5)) & (1<<6))) || !(!((W[51]^W[53]) & (1<<6))) || !((W[50]^W[54]) & (1<<1)) || !(!((W[45]^(W[46]<<5)) & (1<<6))) || !(!((W[37]^(W[41]>>>25)) & (1<<5))) || !((W[36]^(W[41]>>>30)) & (1<<0))) mask &= ~II49_2;
        if (mask & II50_0) if (!((W[55]^W[58]) & (1<<29)) || !(!((W[38]^(W[42]>>>25)) & (1<<3))) || !((W[37]^(W[42]<<2)) & (1<<30))) mask &= ~II50_0;
        if (mask & II50_2) if (!(!((W[54]^(W[55]<<5)) & (1<<6))) || !(!((W[52]^W[54]) & (1<<6))) || !((W[51]^W[55]) & (1<<1)) || !((W[45]^W[47]) & (1<<1)) || !(!((W[38]^(W[42]>>>25)) & (1<<5))) || !((W[37]^(W[42]>>>30)) & (1<<0))) mask &= ~II50_2;
        if (mask & II51_0) if (!(!((W[39]^(W[43]>>>25)) & (1<<3))) || !((W[38]^(W[43]<<2)) & (1<<30))) mask &= ~II51_0;
        if (mask & II51_2) if (!(!((W[55]^(W[56]<<5)) & (1<<6))) || !(!((W[53]^W[55]) & (1<<6))) || !((W[52]^W[56]) & (1<<1)) || !((W[46]^W[48]) & (1<<1)) || !(!((W[39]^(W[43]>>>25)) & (1<<5))) || !((W[38]^(W[43]>>>30)) & (1<<0))) mask &= ~II51_2;
        if (mask & II52_0) if (!(!((W[59]^W[60]) & (1<<29))) || !(!((W[40]^(W[44]>>>25)) & (1<<3))) || !(!((W[40]^(W[44]>>>25)) & (1<<4))) || !((W[39]^(W[44]<<2)) & (1<<30))) mask &= ~II52_0;
        if (mask & II53_0) if (!((W[58]^W[61]) & (1<<29)) || !(!((W[57]^(W[61]>>>25)) & (1<<4))) || !(!((W[41]^(W[45]>>>25)) & (1<<3))) || !(!((W[41]^(W[45]>>>25)) & (1<<4)))) mask &= ~II53_0;
        if (mask & II54_0) if (!(!((W[58]^(W[62]>>>25)) & (1<<4))) || !(!((W[42]^(W[46]>>>25)) & (1<<3))) || !(!((W[42]^(W[46]>>>25)) & (1<<4)))) mask &= ~II54_0;
        if (mask & II55_0) if (!(!((W[59]^(W[63]>>>25)) & (1<<4))) || !(!((W[57]^(W[59]>>>25)) & (1<<4))) || !(!((W[43]^(W[47]>>>25)) & (1<<3))) || !(!((W[43]^(W[47]>>>25)) & (1<<4)))) mask &= ~II55_0;
        if (mask & II56_0) if (!(!((W[60]^(W[64]>>>25)) & (1<<4))) || !(!((W[44]^(W[48]>>>25)) & (1<<3))) || !(!((W[44]^(W[48]>>>25)) & (1<<4)))) mask &= ~II56_0;
      }
      return mask;
    }

    function round(t, b, c, d) {
      if (t < 20) return ((b & c) | (~b & d)) + 0x5a827999;
      if (t < 40) return (b ^ c ^ d) + 0x6ed9eba1;
      if (t < 60) return ((b & c) | (b & d) | (c & d)) + 0x8f1bbcdc;
      return (b ^ c ^ d) + 0xca62c1d6;
    }

    var twin = new Int32Array(80);

    // Whether the twin with the words `w` and the state `from` before step `at` ends in `h`.
    function ends(w, at, from, h) {
      var a = from[0], b = from[1], c = from[2], d = from[3], e = from[4], t, x;
      for (t = at - 1; t >= 0; t--) {
        x = a;
        a = b;
        b = left(c, 2);
        c = d;
        d = e;
        e = (x - left(a, 5) - round(t, b, c, d) - w[t]) | 0;
      }
      var start = [a, b, c, d, e];
      a = from[0], b = from[1], c = from[2], d = from[3], e = from[4];
      for (t = at; t < 80; t++) {
        x = (left(a, 5) + round(t, b, c, d) + e + w[t]) | 0;
        e = d;
        d = c;
        c = left(b, 30);
        b = a;
        a = x;
      }
      return (
        ((start[0] + a) | 0) === h[0] &&
        ((start[1] + b) | 0) === h[1] &&
        ((start[2] + c) | 0) === h[2] &&
        ((start[3] + d) | 0) === h[3] &&
        ((start[4] + e) | 0) === h[4]
      );
    }

    return {
      // Whether the block with the words `w` is an attack's: `states` has the state before the
      // steps the patterns ask for, by the step, and `h` is the hash after it.
      is_attack: function (w, states, h) {
        var mask = conditions(w);
        if (mask === 0) return false;
        return PATTERNS.some(function (p, i) {
          if (!(mask & (1 << i))) return false;
          for (var t = 0; t < 80; t++) twin[t] = w[t] ^ differences[i][t];
          return ends(twin, p[3], states[p[3]], h);
        });
      },
      conditions: conditions,
    };
  })();
