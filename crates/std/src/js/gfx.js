// The `gfx` module's pixels (`Duckstruct.Lib.Gfx`), as `gfx.native.ds` has them: the same arithmetic in the same
// order, so the same bytes. Here a row is one array of numbers, where a struct for each pixel would be an object
// for each. Loaded only when a program uses it. All assignments are idempotent so the same file may be embedded
// multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Gfx =
  Duckstruct.Lib.Gfx ||
  (function () {
    function byte(v) {
      return Math.min(Math.max(Math.round(v * 255), 0), 255);
    }

    function draws(op, y) {
      var top = op.image ? op.y : op.top;
      var tall = op.image ? op.image.height : op.rows.length;
      return y >= op.clip.y0 && y < op.clip.y1 && y >= top && y < top + tall;
    }
    // Whether row `y`, below the first, looks as the one above does.
    function asAbove(ops, y) {
      return ops.every(function (op) {
        if (!draws(op, y)) return !draws(op, y - 1);
        return !op.image && op.rows[y - op.top].same && draws(op, y - 1);
      });
    }

    // Each of a fill's runs in row `y`, over what's in `row`.
    function fill(row, op, y) {
      var at = op.rows[y - op.top];
      var c = op.color;
      for (var i = at.from; i < at.to; i++) {
        var run = op.runs[i];
        var cover = run.cover;
        var r = c.r * cover;
        var g = c.g * cover;
        var b = c.b * cover;
        var a = c.a * cover;
        var k = 1 - a;
        var end = Math.min(run.x1, op.clip.x1) * 4;
        for (var o = Math.max(run.x0, op.clip.x0) * 4; o < end; o += 4) {
          row[o] = r + row[o] * k;
          row[o + 1] = g + row[o + 1] * k;
          row[o + 2] = b + row[o + 2] * k;
          row[o + 3] = a + row[o + 3] * k;
        }
      }
    }
    function blit(row, op, y) {
      var rgba = op.image.rgba;
      var end = Math.min(op.x + op.image.width, op.clip.x1);
      var x = Math.max(op.x, op.clip.x0);
      var at = ((y - op.y) * op.image.width - op.x + x) * 4;
      for (; x < end; x++, at += 4) {
        var a = (rgba[at + 3] / 255) * op.alpha;
        var k = 1 - a;
        var o = x * 4;
        row[o] = (rgba[at] / 255) * a + row[o] * k;
        row[o + 1] = (rgba[at + 1] / 255) * a + row[o + 1] * k;
        row[o + 2] = (rgba[at + 2] / 255) * a + row[o + 2] * k;
        row[o + 3] = a + row[o + 3] * k;
      }
    }

    // A row's pixels as straight RGBA, from `at` in `out`. Those side by side are mostly alike.
    function pack(row, out, at) {
      var r = NaN;
      var g = 0;
      var b = 0;
      var a = 0;
      var red = 0;
      var green = 0;
      var blue = 0;
      var alpha = 0;
      for (var o = 0; o < row.length; o += 4, at += 4) {
        if (row[o] !== r || row[o + 1] !== g || row[o + 2] !== b || row[o + 3] !== a) {
          r = row[o];
          g = row[o + 1];
          b = row[o + 2];
          a = row[o + 3];
          if (a <= 0) red = green = blue = alpha = 0;
          else {
            red = byte(r / a);
            green = byte(g / a);
            blue = byte(b / a);
            alpha = byte(a);
          }
        }
        out[at] = red;
        out[at + 1] = green;
        out[at + 2] = blue;
        out[at + 3] = alpha;
      }
    }

    // The runs in each row of what `cells` cover, which are `[row, column, area]`: `__runs`.
    function runs(cells, evenOdd, dust) {
      // By row and then column, those of one pixel in the order they're in.
      var n = cells.length;
      var at = new Uint32Array(n);
      for (var i = 0; i < n; i++) at[i] = i;
      at.sort(function (i, j) {
        return cells[i][0] - cells[j][0] || cells[i][1] - cells[j][1] || i - j;
      });
      var rows = [];
      var all = [];
      var top = cells[at[0]][0];
      var above = { from: 0, to: 0 };
      for (var k = 0; k < n; ) {
        // A row the shape has nothing in is empty.
        var y = top + rows.length;
        var from = all.length;
        var total = 0;
        while (k < n && cells[at[k]][0] === y) {
          var x = cells[at[k]][1];
          // (Added up on their own first: the last bits are then the same.)
          var sum = 0;
          for (; k < n && cells[at[k]][0] === y && cells[at[k]][1] === x; k++) sum += cells[at[k]][2];
          total += sum;
          var next = k < n && cells[at[k]][0] === y ? cells[at[k]][1] : x + 1;
          var cover = evenOdd ? Math.abs(total - 2 * Math.round(total / 2)) : Math.min(Math.abs(total), 1);
          if (!(cover < dust)) all.push({ x0: x, x1: next, cover: cover });
        }
        var tall = all.length - from;
        var same = tall === above.to - above.from;
        for (var m = 0; same && m < tall; m++) {
          var a = all[from + m];
          var b = all[above.from + m];
          same = a.x0 === b.x0 && a.x1 === b.x1 && a.cover === b.cover;
        }
        above = { from: from, to: all.length, same: same };
        rows.push(above);
      }
      return { top: top, rows: rows, runs: all };
    }

    return {
      runs: runs,
      // A surface's pixels: what `ops` draw, over a background, premultiplied.
      render: function (width, height, r, g, b, a, ops) {
        var line = width * 4;
        var out = new Uint8Array(line * height);
        var blank = new Float64Array(line);
        for (var i = 0; i < line; i += 4) blank.set([r, g, b, a], i);
        var row = new Float64Array(line);
        for (var y = 0; y < height; y++) {
          if (y > 0 && asAbove(ops, y)) {
            out.copyWithin(y * line, (y - 1) * line, y * line);
            continue;
          }
          row.set(blank);
          for (var n = 0; n < ops.length; n++) {
            if (!draws(ops[n], y)) continue;
            if (ops[n].image) blit(row, ops[n], y);
            else fill(row, ops[n], y);
          }
          pack(row, out, y * line);
        }
        return out;
      },
    };
  })();
