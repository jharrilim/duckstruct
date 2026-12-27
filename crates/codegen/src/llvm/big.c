/* The `big` module's arithmetic for programs compiled through LLVM (see docs/design/big.md, and
 * crates/codegen/src/llvm/big.rs, the program's side). Linked into a program that uses it.
 *
 * A number is bytes from the program, a counted block (a pointer to the payload, with the length 16
 * bytes before it): its magnitude's 64-bit limbs, the lowest first, without zeros at the top, then a
 * byte of 1 if it's negative. So zero is no bytes, and two are equal when their bytes are. Numbers are
 * only read. What a leaf gives is a new block, made with `ds_big_block`, which belongs to the program.
 *
 * Nothing here takes the same time whatever the numbers are: it isn't for secrets that someone can time. */

#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* The program's side (big.rs): a new counted block holding a copy of `data`. */
extern void *ds_big_block(const char *data, int64_t length);

typedef uint64_t __attribute__((may_alias)) limb;
typedef unsigned __int128 two;

/* The most bits a number has, as in V8. */
#define MOST_BITS ((int64_t)1 << 30)
/* From how many limbs on Karatsuba's way of multiplying is quicker. */
#ifndef KARATSUBA
#define KARATSUBA 32
#endif

typedef struct {
  const limb *at;
  int64_t n;
  int negative;
} big;

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in the big runtime\n", stderr);
    abort();
  }
  return p;
}

static void too_large(void) {
  fflush(stdout);
  fputs("a BigInt can't have more than 1073741824 bits\n", stderr);
  exit(1);
}

static int64_t length_of(const char *block) { return *(const int64_t *)(block - 16); }

static big read_big(const char *block) {
  int64_t length = length_of(block);
  return (big){(const limb *)block, length / 8, (int)(length & 1)};
}

/* Room for `n` limbs: what's at `small`, if it's enough. */
#define SMALL 72
static limb *room(limb *small, int64_t n) {
  return n <= SMALL ? small : must(malloc((size_t)n * sizeof(limb)));
}
static void done(limb *small, limb *at) {
  if (at != small) free(at);
}

static int64_t trimmed(const limb *a, int64_t n) {
  while (n > 0 && a[n - 1] == 0) n--;
  return n;
}

/* The number of `n` limbs at `a`, which has room for one more. */
static void *give(limb *a, int64_t n, int negative) {
  n = trimmed(a, n);
  if (n == 0) return ds_big_block("", 0);
  if (n * 64 - __builtin_clzll(a[n - 1]) > MOST_BITS) too_large();
  if (negative) a[n] = 1;
  return ds_big_block((const char *)a, n * 8 + (negative ? 1 : 0));
}

/* --- Magnitudes ------------------------------------------------------------------------------- */

static int compare_n(const limb *a, const limb *b, int64_t n) {
  while (n-- > 0)
    if (a[n] != b[n]) return a[n] < b[n] ? -1 : 1;
  return 0;
}

static int compare(const limb *a, int64_t an, const limb *b, int64_t bn) {
  return an != bn ? (an < bn ? -1 : 1) : compare_n(a, b, an);
}

/* `r = a + b`, of `n` limbs, and what's carried out. */
static limb add_n(limb *r, const limb *a, const limb *b, int64_t n) {
  limb carry = 0;
  for (int64_t i = 0; i < n; i++) {
    two sum = (two)a[i] + b[i] + carry;
    r[i] = (limb)sum;
    carry = (limb)(sum >> 64);
  }
  return carry;
}

static limb sub_n(limb *r, const limb *a, const limb *b, int64_t n) {
  limb borrow = 0;
  for (int64_t i = 0; i < n; i++) {
    two diff = (two)a[i] - b[i] - borrow;
    r[i] = (limb)diff;
    borrow = (limb)(diff >> 64) & 1;
  }
  return borrow;
}

/* `r = a + x`, and what's carried out. */
static limb add_1(limb *r, const limb *a, int64_t n, limb x) {
  for (int64_t i = 0; i < n; i++) {
    r[i] = a[i] + x;
    x = r[i] < x;
  }
  return x;
}

static limb sub_1(limb *r, const limb *a, int64_t n, limb x) {
  for (int64_t i = 0; i < n; i++) {
    limb was = a[i];
    r[i] = was - x;
    x = was < x;
  }
  return x;
}

/* `r = a + b`, `a` having as many limbs or more, and `r` one more than it. */
static void add(limb *r, const limb *a, int64_t an, const limb *b, int64_t bn) {
  limb carry = add_n(r, a, b, bn);
  r[an] = add_1(r + bn, a + bn, an - bn, carry);
}

/* `r = a - b`, which isn't below 0. */
static void sub(limb *r, const limb *a, int64_t an, const limb *b, int64_t bn) {
  limb borrow = sub_n(r, a, b, bn);
  sub_1(r + bn, a + bn, an - bn, borrow);
}

/* `r = a * x + carry`, and what's carried out. */
static limb mul_1(limb *r, const limb *a, int64_t n, limb x, limb carry) {
  for (int64_t i = 0; i < n; i++) {
    two p = (two)a[i] * x + carry;
    r[i] = (limb)p;
    carry = (limb)(p >> 64);
  }
  return carry;
}

/* `r += a * x`, and what's carried out. */
static limb addmul_1(limb *r, const limb *a, int64_t n, limb x) {
  limb carry = 0;
  for (int64_t i = 0; i < n; i++) {
    two p = (two)a[i] * x + r[i] + carry;
    r[i] = (limb)p;
    carry = (limb)(p >> 64);
  }
  return carry;
}

/* `r -= a * x`, and what's borrowed. */
static limb submul_1(limb *r, const limb *a, int64_t n, limb x) {
  limb borrow = 0;
  for (int64_t i = 0; i < n; i++) {
    two p = (two)a[i] * x + borrow;
    limb low = (limb)p, was = r[i];
    r[i] = was - low;
    borrow = (limb)(p >> 64) + (was < low);
  }
  return borrow;
}

/* `r = a * b`, of `an + bn` limbs, limb by limb. */
static void mul_simple(limb *r, const limb *a, int64_t an, const limb *b, int64_t bn) {
  r[an] = mul_1(r, a, an, b[0], 0);
  for (int64_t j = 1; j < bn; j++) r[an + j] = addmul_1(r + j, a, an, b[j]);
}

/* `r = |a - b|`, of `n` limbs, `b` having `bn`; whether `a` is less. */
static int apart(limb *r, const limb *a, int64_t n, const limb *b, int64_t bn) {
  int less = trimmed(a + bn, n - bn) == 0 && compare_n(a, b, bn) < 0;
  if (less) {
    sub_n(r, b, a, bn);
    memset(r + bn, 0, (size_t)(n - bn) * sizeof(limb));
  } else {
    sub(r, a, n, b, bn);
  }
  return less;
}

/* `r = a * b`, each of `n` limbs, Karatsuba's way: three products of half the size. `t` has room for
 * `4 * n + 256` limbs. */
static void mul_same(limb *r, const limb *a, const limb *b, int64_t n, limb *t) {
  if (n < KARATSUBA || n < 4) {
    mul_simple(r, a, n, b, n);
    return;
  }
  int64_t m = (n + 1) / 2, h = n - m;
  int less = apart(t, a, m, a + m, h) ^ apart(t + m, b, m, b + m, h);
  limb *across = t + 2 * m;
  mul_same(across, t, t + m, m, t + 4 * m);
  mul_same(r, a, b, m, t + 4 * m);
  mul_same(r + 2 * m, a + m, b + m, h, t + 4 * m);
  /* The middle: the sum of the other two less the product of the differences. */
  memcpy(t, r, (size_t)(2 * m) * sizeof(limb));
  limb carry = add_n(t, t, r + 2 * m, 2 * h);
  carry = add_1(t + 2 * h, t + 2 * h, 2 * (m - h), carry);
  if (less) carry += add_n(t, t, across, 2 * m);
  else carry -= sub_n(t, t, across, 2 * m);
  carry += add_n(r + m, r + m, t, 2 * m);
  add_1(r + 3 * m, r + 3 * m, 2 * n - 3 * m, carry);
}

/* `r = a * b`, of `an + bn` limbs: `r` is neither. */
static void mul(limb *r, const limb *a, int64_t an, const limb *b, int64_t bn) {
  if (an < bn) {
    const limb *c = a;
    int64_t cn = an;
    a = b, an = bn, b = c, bn = cn;
  }
  if (bn == 0) {
    memset(r, 0, (size_t)an * sizeof(limb));
    return;
  }
  if (bn < KARATSUBA || bn < 4) {
    mul_simple(r, a, an, b, bn);
    return;
  }
  limb *t = must(malloc((size_t)(6 * bn + 256) * sizeof(limb)));
  mul_same(r, a, b, bn, t);
  /* The rest of `a`, as many limbs at a time as `b` has. */
  int64_t at = bn;
  limb *part = t + 4 * bn + 256;
  for (; at + bn <= an; at += bn) {
    mul_same(part, a + at, b, bn, t);
    limb carry = add_n(r + at, r + at, part, bn);
    memcpy(r + at + bn, part + bn, (size_t)bn * sizeof(limb));
    add_1(r + at + bn, r + at + bn, bn, carry);
  }
  if (at < an) {
    int64_t left = an - at;
    mul(part, b, bn, a + at, left);
    limb carry = add_n(r + at, r + at, part, bn);
    memcpy(r + at + bn, part + bn, (size_t)left * sizeof(limb));
    add_1(r + at + bn, r + at + bn, left, carry);
  }
  free(t);
}

/* `r = a << by`, `by` below 64, and what's shifted out. `r` may be `a` or above it. */
static limb shift_up(limb *r, const limb *a, int64_t n, int by) {
  if (by == 0) {
    memmove(r, a, (size_t)n * sizeof(limb));
    return 0;
  }
  limb out = n ? a[n - 1] >> (64 - by) : 0;
  for (int64_t i = n - 1; i > 0; i--) r[i] = a[i] << by | a[i - 1] >> (64 - by);
  if (n) r[0] = a[0] << by;
  return out;
}

static void shift_down(limb *r, const limb *a, int64_t n, int by) {
  if (by == 0) {
    memmove(r, a, (size_t)n * sizeof(limb));
    return;
  }
  for (int64_t i = 0; i + 1 < n; i++) r[i] = a[i] >> by | a[i + 1] << (64 - by);
  if (n) r[n - 1] = a[n - 1] >> by;
}

/* What dividing by `d`, whose top bit is set, is done with, by multiplying (Möller and Granlund,
 * "Improved division by invariant integers"). */
static limb reciprocal(limb d) { return (limb)((((two)~d << 64) | ~(limb)0) / d); }

/* `high:low / d`, `high` being below `d`, and what's left. */
static inline limb divide_2(limb high, limb low, limb d, limb v, limb *left) {
  two q = (two)v * high + (((two)high << 64) | low);
  limb q1 = (limb)(q >> 64) + 1;
  limb r = low - q1 * d;
  if (r > (limb)q) q1--, r += d;
  if (r >= d) q1++, r -= d;
  *left = r;
  return q1;
}

/* `q = a / d`, and what's left. `q` may be `a`. */
static limb divide_1(limb *q, const limb *a, int64_t n, limb d) {
  int by = __builtin_clzll(d);
  limb up = d << by, v = reciprocal(up);
  limb left = by && n ? a[n - 1] >> (64 - by) : 0;
  for (int64_t i = n - 1; i >= 0; i--) {
    limb low = a[i] << by | (by && i ? a[i - 1] >> (64 - by) : 0);
    q[i] = divide_2(left, low, up, v, &left);
  }
  return left >> by;
}

/* `q = a / b` and `r = a % b`, `a` having `an >= bn` limbs, and `b`'s top one not being 0: `q` has room
 * for `an - bn + 1` limbs, or is NULL, and `r` for `bn`. Knuth's algorithm D. */
static void divide(limb *q, limb *r, const limb *a, int64_t an, const limb *b, int64_t bn) {
  limb small[SMALL];
  if (bn == 1) {
    limb *to = q ? q : room(small, an);
    r[0] = divide_1(to, a, an, b[0]);
    if (!q) done(small, to);
    return;
  }
  limb *u = room(small, an + 1 + bn), *d = u + an + 1;
  int by = __builtin_clzll(b[bn - 1]);
  shift_up(d, b, bn, by);
  u[an] = shift_up(u, a, an, by);
  limb d1 = d[bn - 1], d0 = d[bn - 2], v = reciprocal(d1);
  for (int64_t j = an - bn; j >= 0; j--) {
    limb guess, left;
    int over = 0;
    if (u[j + bn] >= d1) {
      guess = ~(limb)0;
      left = u[j + bn - 1] + d1;
      over = left < d1;
    } else {
      guess = divide_2(u[j + bn], u[j + bn - 1], d1, v, &left);
    }
    while (!over && (two)guess * d0 > (((two)left << 64) | u[j + bn - 2])) {
      guess--;
      left += d1;
      over = left < d1;
    }
    limb borrow = submul_1(u + j, d, bn, guess);
    if (u[j + bn] < borrow) {
      guess--;
      add_n(u + j, u + j, d, bn);
    }
    if (q) q[j] = guess;
  }
  shift_down(r, u, bn, by);
  done(small, u);
}

/* --- The leaves ------------------------------------------------------------------------------- */

void *ds_big_of(int64_t n) {
  limb a[2] = {n < 0 ? -(limb)n : (limb)n};
  return give(a, 1, n < 0);
}

void *ds_big_of_u64(uint64_t n) {
  limb a[2] = {n};
  return give(a, 1, 0);
}

static void *sum(big a, big b) {
  if (compare(a.at, a.n, b.at, b.n) < 0) {
    big c = a;
    a = b, b = c;
  }
  limb small[SMALL], *r = room(small, a.n + 2);
  if (a.negative == b.negative) {
    add(r, a.at, a.n, b.at, b.n);
  } else {
    sub(r, a.at, a.n, b.at, b.n);
    r[a.n] = 0;
  }
  void *made = give(r, a.n + 1, a.negative);
  done(small, r);
  return made;
}

void *ds_big_add(const char *x, const char *y) { return sum(read_big(x), read_big(y)); }

void *ds_big_sub(const char *x, const char *y) {
  big b = read_big(y);
  b.negative = !b.negative;
  return sum(read_big(x), b);
}

void *ds_big_neg(const char *x) {
  big a = read_big(x);
  limb small[SMALL], *r = room(small, a.n + 1);
  memcpy(r, a.at, (size_t)a.n * sizeof(limb));
  void *made = give(r, a.n, !a.negative);
  done(small, r);
  return made;
}

static int64_t bits(big a) { return a.n ? a.n * 64 - __builtin_clzll(a.at[a.n - 1]) : 0; }

void *ds_big_mul(const char *x, const char *y) {
  big a = read_big(x), b = read_big(y);
  if (a.n && b.n && bits(a) + bits(b) - 1 > MOST_BITS) too_large();
  limb small[SMALL], *r = room(small, a.n + b.n + 1);
  mul(r, a.at, a.n, b.at, b.n);
  void *made = give(r, a.n + b.n, a.negative != b.negative);
  done(small, r);
  return made;
}

/* Rounded towards zero, as whole numbers are. (The program checks that `y` isn't 0.) */
void *ds_big_div(const char *x, const char *y) {
  big a = read_big(x), b = read_big(y);
  if (a.n < b.n || b.n == 0) return ds_big_block("", 0);
  limb small[SMALL], *q = room(small, a.n + 2), *r = q + a.n - b.n + 2;
  divide(q, r, a.at, a.n, b.at, b.n);
  void *made = give(q, a.n - b.n + 1, a.negative != b.negative);
  done(small, q);
  return made;
}

void *ds_big_rem(const char *x, const char *y) {
  big a = read_big(x), b = read_big(y);
  if (a.n < b.n || b.n == 0) return ds_big_block(x, length_of(x));
  limb small[SMALL], *r = room(small, b.n + 1);
  divide(NULL, r, a.at, a.n, b.at, b.n);
  void *made = give(r, b.n, a.negative);
  done(small, r);
  return made;
}

double ds_big_compare(const char *x, const char *y) {
  big a = read_big(x), b = read_big(y);
  if (a.negative != b.negative) return a.negative ? -1 : 1;
  int c = compare(a.at, a.n, b.at, b.n);
  return a.negative ? -c : c;
}

double ds_big_sign(const char *x) {
  big a = read_big(x);
  return a.n == 0 ? 0 : a.negative ? -1 : 1;
}

/* How many bits the magnitude has. */
double ds_big_bits(const char *x) { return (double)bits(read_big(x)); }

/* `x * 2^by`, rounded down when `by` is below 0. */
void *ds_big_shift(const char *x, double by) {
  big a = read_big(x);
  if (a.n == 0) return ds_big_block("", 0);
  limb small[SMALL];
  if (by >= 0) {
    if (by > (double)(MOST_BITS - bits(a))) too_large();
    int64_t up = (int64_t)by, limbs = up / 64;
    limb *r = room(small, a.n + limbs + 2);
    memset(r, 0, (size_t)limbs * sizeof(limb));
    r[a.n + limbs] = shift_up(r + limbs, a.at, a.n, (int)(up % 64));
    void *made = give(r, a.n + limbs + 1, a.negative);
    done(small, r);
    return made;
  }
  int gone = -by >= (double)bits(a);
  int64_t down = gone ? 0 : (int64_t)-by, limbs = down / 64, n = gone ? 0 : a.n - limbs;
  limb *r = room(small, n + 2);
  int below = gone;
  if (!gone) {
    shift_down(r, a.at + limbs, n, (int)(down % 64));
    below = trimmed(a.at, limbs) > 0 || (down % 64 && a.at[limbs] << (64 - down % 64));
  }
  r[n] = 0;
  if (a.negative && below) r[n] = add_1(r, r, n, 1);
  void *made = give(r, n + 1, a.negative);
  done(small, r);
  return made;
}

/* `x` divided by 2 to the power `by`, which is above 0, to the nearest: from halfway, to the even one. */
void *ds_big_near(const char *x, double by) {
  big a = read_big(x);
  if (by > (double)bits(a)) return ds_big_block("", 0);
  int64_t down = (int64_t)by, limbs = down / 64, half = down - 1, n = a.n - limbs;
  limb small[SMALL], *r = room(small, n + 2);
  if (n > 0) shift_down(r, a.at + limbs, n, (int)(down % 64));
  r[n > 0 ? n : 0] = 0;
  if (n < 0) n = 0;
  if (a.at[half / 64] >> (half % 64) & 1) {
    int more = trimmed(a.at, half / 64) > 0 || (half % 64 && a.at[half / 64] << (64 - half % 64));
    if (more || (n && r[0] & 1)) {
      if (n) r[n] = add_1(r, r, n, 1);
      else r[0] = 1;
    }
  }
  void *made = give(r, n + 1, a.negative);
  done(small, r);
  return made;
}

/* `x` to the power `exponent`, which is a whole number from 0 on. */
void *ds_big_pow(const char *x, double exponent) {
  big a = read_big(x);
  if (exponent == 0) return ds_big_of(1);
  if (a.n == 0) return ds_big_block("", 0);
  int64_t e = (int64_t)exponent, one_less = bits(a) - 1;
  int negative = a.negative && (e & 1);
  if (one_less == 0) return ds_big_of(negative ? -1 : 1);
  /* How large it is, from the number's logarithm: a digit too few is found when it's made. */
  double size = (double)one_less + log2((double)(a.at[a.n - 1] << __builtin_clzll(a.at[a.n - 1])) / 0x1p63);
  if (size * exponent > (double)MOST_BITS + 1) too_large();
  int64_t most = (bits(a) * e + 63) / 64 + 2;
  limb *r = must(malloc((size_t)(2 * most) * sizeof(limb))), *t = r + most;
  memcpy(r, a.at, (size_t)a.n * sizeof(limb));
  int64_t n = a.n;
  for (int64_t bit = ((int64_t)1 << (63 - __builtin_clzll((uint64_t)e))) >> 1; bit > 0; bit >>= 1) {
    limb *swap;
    mul(t, r, n, r, n);
    n = trimmed(t, 2 * n);
    swap = r, r = t, t = swap;
    if (e & bit) {
      mul(t, r, n, a.at, a.n);
      n = trimmed(t, n + a.n);
      swap = r, r = t, t = swap;
    }
  }
  void *made = give(r, n, negative);
  free(r < t ? r : t);
  return made;
}

/* `a mod m`, from 0 up to `m`, with `m.n` limbs. */
static void reduce(limb *r, big a, big m) {
  if (a.n < m.n) {
    memcpy(r, a.at, (size_t)a.n * sizeof(limb));
    memset(r + a.n, 0, (size_t)(m.n - a.n) * sizeof(limb));
  } else {
    divide(NULL, r, a.at, a.n, m.at, m.n);
  }
  if (a.negative && trimmed(r, m.n)) sub_n(r, m.at, r, m.n);
}

typedef struct {
  const limb *m;
  int64_t n;
  /* `-1 / m` in a limb, for an odd `m`: products are then Montgomery's. */
  limb inverse;
  limb *t;
} modulus;

/* `r = a * b mod m`, or divided by `2^(64 n)` too, Montgomery's way. */
static void mul_mod(limb *r, const limb *a, const limb *b, const modulus *m) {
  int64_t n = m->n;
  limb *t = m->t;
  if (!m->inverse) {
    mul(t, a, n, b, n);
    divide(NULL, r, t, 2 * n, m->m, n);
    return;
  }
  memset(t, 0, (size_t)n * sizeof(limb));
  limb carry = 0;
  for (int64_t i = 0; i < n; i++) {
    limb over = addmul_1(t + i, a, n, b[i]);
    two sum = (two)over + addmul_1(t + i, m->m, n, t[i] * m->inverse) + carry;
    t[i + n] = (limb)sum;
    carry = (limb)(sum >> 64);
  }
  if (carry || compare_n(t + n, m->m, n) >= 0) sub_n(r, t + n, m->m, n);
  else memcpy(r, t + n, (size_t)n * sizeof(limb));
}

/* `x` to the power `e` modulo `y`: `e` isn't below 0, and `y` is above it. */
void *ds_big_pow_mod(const char *x, const char *power, const char *y) {
  big a = read_big(x), e = read_big(power), m = read_big(y);
  int64_t n = m.n, count = bits(e);
  if (n == 1 && m.at[0] == 1) return ds_big_block("", 0);
  if (count == 0) return ds_big_of(1);
  /* The exponent's bits are taken a few at a time, with those powers of `a` made before. */
  int wide = count > 700 ? 5 : count > 80 ? 4 : count > 24 ? 3 : 1;
  int64_t powers = (int64_t)1 << wide;
  limb *all = must(malloc((size_t)((powers + 5) * n + 2) * sizeof(limb)));
  limb *table = all, *r = all + powers * n, *t = r + n + 1;
  modulus by = {m.at, n, 0, t};
  if (m.at[0] & 1) {
    limb inverse = m.at[0];
    for (int i = 0; i < 5; i++) inverse *= 2 - m.at[0] * inverse;
    by.inverse = -inverse;
    /* 1 is `2^(64 n)`, and `a` that times it. */
    memset(t, 0, (size_t)(2 * n) * sizeof(limb));
    t[n] = 1;
    divide(NULL, table, t, n + 1, m.at, n);
    reduce(r, a, m);
    memset(t, 0, (size_t)n * sizeof(limb));
    memcpy(t + n, r, (size_t)n * sizeof(limb));
    divide(NULL, table + n, t, 2 * n, m.at, n);
  } else {
    memset(table, 0, (size_t)n * sizeof(limb));
    table[0] = 1;
    reduce(table + n, a, m);
  }
  for (int64_t i = 2; i < powers; i++) mul_mod(table + i * n, table + (i - 1) * n, table + n, &by);
  memcpy(r, table, (size_t)n * sizeof(limb));
  for (int64_t i = (count + wide - 1) / wide - 1; i >= 0; i--) {
    int64_t from = i * wide;
    limb digit = e.at[from / 64] >> (from % 64);
    if (from % 64 + wide > 64 && from / 64 + 1 < e.n) digit |= e.at[from / 64 + 1] << (64 - from % 64);
    digit &= (limb)powers - 1;
    if (i != (count + wide - 1) / wide - 1)
      for (int j = 0; j < wide; j++) mul_mod(r, r, r, &by);
    if (digit) mul_mod(r, r, table + (int64_t)digit * n, &by);
  }
  if (by.inverse) {
    /* Out of Montgomery's form: times 1. */
    memset(table, 0, (size_t)n * sizeof(limb));
    table[0] = 1;
    mul_mod(r, r, table, &by);
  }
  void *made = give(r, n, 0);
  free(all);
  return made;
}

/* `r = x * a - y * b`, all of `n` limbs, which isn't below 0. */
static void combine(limb *r, limb x, const limb *a, limb y, const limb *b, int64_t n) {
  limb more = 0, less = 0;
  int borrow = 0;
  for (int64_t i = 0; i < n; i++) {
    two p = (two)x * a[i] + more, m = (two)y * b[i] + less;
    more = (limb)(p >> 64), less = (limb)(m >> 64);
    two left = (two)(limb)p - (limb)m - (limb)borrow;
    r[i] = (limb)left;
    borrow = (left >> 64) != 0;
  }
}

/* Euclid's algorithm, by Lehmer's way: many of its steps are worked out from the first 64 bits of each number, and
 * then done at once. */
void *ds_big_gcd(const char *x, const char *y) {
  big a = read_big(x), b = read_big(y);
  /* `u` stays the larger. */
  if (compare(a.at, a.n, b.at, b.n) < 0) {
    big was = a;
    a = b, b = was;
  }
  int64_t n = a.n + 1;
  limb *all = must(calloc((size_t)(4 * n), sizeof(limb)));
  limb *u = all, *v = all + n, *r = all + 2 * n, *w = all + 3 * n;
  memcpy(u, a.at, (size_t)a.n * sizeof(limb));
  memcpy(v, b.at, (size_t)b.n * sizeof(limb));
  int64_t un = a.n, vn = b.n;
  while (un > 1 && vn) {
    limb u0 = 0, u1 = 1, u2 = 0, v0 = 0, v1 = 0, v2 = 1;
    int even = 0;
    if (un - vn < 2 && vn > 1) {
      int up = __builtin_clzll(u[un - 1]);
      limb first = up ? u[un - 1] << up | u[un - 2] >> (64 - up) : u[un - 1];
      limb second = vn < un ? (up ? v[vn - 1] >> (64 - up) : 0) : up ? v[un - 1] << up | v[un - 2] >> (64 - up) : v[un - 1];
      /* For as long as the limbs left out can't change a quotient (Collins's condition). */
      while (second >= v2 && first - second >= v1 + v2) {
        limb times = first / second, left = first % second;
        first = second, second = left;
        left = u1 + times * u2, u0 = u1, u1 = u2, u2 = left;
        left = v1 + times * v2, v0 = v1, v1 = v2, v2 = left;
        even = !even;
      }
    }
    limb *was = u, *other = v;
    if (v0) {
      memset(v + vn, 0, (size_t)(un - vn) * sizeof(limb));
      if (even) combine(r, u0, u, v0, v, un), combine(w, v1, v, u1, u, un);
      else combine(r, v0, v, u0, u, un), combine(w, u1, u, v1, v, un);
      u = r, v = w, r = was, w = other;
      vn = trimmed(v, un), un = trimmed(u, un);
    } else {
      divide(NULL, r, u, un, v, vn);
      u = v, v = r, r = was;
      un = vn, vn = trimmed(v, vn);
    }
  }
  if (un == 1 && vn) {
    limb p = u[0], q = v[0];
    while (q) {
      limb left = p % q;
      p = q, q = left;
    }
    u[0] = p;
  }
  void *made = give(u, un, 0);
  free(all);
  return made;
}

/* What times `x` is 1 modulo `y`, which is above 1, or 0 when there's none. Euclid's algorithm, with how many
 * times `x` is in each remainder: those numbers' signs take turns. */
void *ds_big_inverse(const char *x, const char *y) {
  big a = read_big(x), m = read_big(y);
  int64_t n = m.n + 1;
  limb *all = must(calloc((size_t)(10 * n), sizeof(limb)));
  limb *u = all, *v = all + n, *r = all + 2 * n, *q = all + 3 * n;
  limb *s = all + 4 * n, *t = all + 6 * n, *w = all + 8 * n;
  memcpy(u, m.at, (size_t)m.n * sizeof(limb));
  reduce(v, a, m);
  int64_t un = m.n, vn = trimmed(v, m.n), sn = 0, tn = 1;
  t[0] = 1;
  int negative = 1;
  while (vn) {
    divide(q, r, u, un, v, vn);
    int64_t qn = trimmed(q, un - vn + 1);
    mul(w, t, tn, q, qn);
    int64_t wn = trimmed(w, tn + qn);
    if (wn >= sn) {
      add(w, w, wn, s, sn);
      wn++;
    } else {
      add(w, s, sn, w, wn);
      wn = sn + 1;
    }
    limb *was = u;
    u = v, v = r, r = was;
    un = vn, vn = trimmed(v, vn);
    was = s;
    s = t, t = w, w = was;
    sn = tn, tn = trimmed(t, wn);
    negative = !negative;
  }
  void *made;
  if (un != 1 || u[0] != 1) {
    made = ds_big_block("", 0);
  } else if (negative) {
    sub(w, m.at, m.n, s, sn);
    made = give(w, m.n, 0);
  } else {
    made = give(s, sn, 0);
  }
  free(all);
  return made;
}

/* The square root of `x`, which isn't below 0, rounded down: Newton's way, from above. */
void *ds_big_sqrt(const char *x) {
  big a = read_big(x);
  if (a.n == 0) return ds_big_block("", 0);
  int64_t n = a.n / 2 + 2, up = (bits(a) + 1) / 2;
  limb *all = must(calloc((size_t)(2 * n + a.n + 3), sizeof(limb)));
  limb *r = all, *next = all + n, *q = all + 2 * n;
  r[up / 64] = (limb)1 << (up % 64);
  for (;;) {
    int64_t rn = trimmed(r, n);
    limb *left = next;
    memset(q, 0, (size_t)n * sizeof(limb));
    if (a.n >= rn) divide(q, left, a.at, a.n, r, rn);
    int64_t qn = trimmed(q, a.n >= rn ? a.n - rn + 1 : 0);
    memset(q + qn, 0, (size_t)(n > qn ? n - qn : 0) * sizeof(limb));
    add_n(next, r, q, n);
    shift_down(next, next, n, 1);
    if (compare_n(next, r, n) >= 0) break;
    limb *was = r;
    r = next, next = was;
  }
  void *made = give(r, n - 1, 0);
  free(all);
  return made;
}

/* --- To and from other things ----------------------------------------------------------------- */

static int digit_of(char c) {
  if (c >= '0' && c <= '9') return c - '0';
  if (c >= 'a' && c <= 'z') return c - 'a' + 10;
  if (c >= 'A' && c <= 'Z') return c - 'A' + 10;
  return 99;
}

/* Where `text` stops being a number in `base`, or -1 if it's one: a `-`, if any, and digits. */
double ds_big_misread(const char *text, double base) {
  int64_t n = length_of(text), i = n > 0 && text[0] == '-';
  if (i == n) return (double)n;
  for (; i < n; i++)
    if (digit_of(text[i]) >= (int)base) return (double)i;
  return -1;
}

/* The most digits in `base` that a limb holds any of, and `base` to that power. */
static int digits_in_limb(limb base, limb *power) {
  int count = 1;
  *power = base;
  while (*power <= ~(limb)0 / base) *power *= base, count++;
  return count;
}

/* `text`, which is a number in `base`. */
void *ds_big_parse(const char *text, double in_base) {
  limb base = (limb)in_base, power;
  int64_t n = length_of(text), i = text[0] == '-';
  int each = digits_in_limb(base, &power);
  while (i < n && text[i] == '0') i++;
  if ((double)(n - i - 1) * log2(in_base) > (double)MOST_BITS) too_large();
  limb small[SMALL], *r = room(small, (n - i) / each + 3);
  int64_t rn = 0;
  while (i < n) {
    limb digits = 0, times = 1;
    /* The first ones are those that don't fill a limb. */
    int64_t count = (n - i) % each ? (n - i) % each : each;
    for (int64_t end = i + count; i < end; i++) digits = digits * base + (limb)digit_of(text[i]), times *= base;
    r[rn] = mul_1(r, r, rn, times, digits);
    rn = trimmed(r, rn + 1);
  }
  void *made = give(r, rn, text[0] == '-');
  done(small, r);
  return made;
}

void *ds_big_text(const char *x, double in_base) {
  big a = read_big(x);
  if (a.n == 0) return ds_big_block("0", 1);
  limb base = (limb)in_base, power;
  int each = digits_in_limb(base, &power);
  int64_t most = (int64_t)((double)bits(a) / log2(in_base)) + each + 3;
  limb small[SMALL], *r = room(small, a.n);
  char *text = must(malloc((size_t)most)), *end = text + most, *at = end;
  memcpy(r, a.at, (size_t)a.n * sizeof(limb));
  for (int64_t n = a.n; n > 0;) {
    limb left = divide_1(r, r, n, power);
    n = trimmed(r, n);
    for (int i = 0; i < each && (n > 0 || left > 0); i++) {
      *--at = "0123456789abcdefghijklmnopqrstuvwxyz"[left % base];
      left /= base;
    }
  }
  if (a.negative) *--at = '-';
  void *made = ds_big_block(at, end - at);
  free(text);
  done(small, r);
  return made;
}

/* The number that `data` is, the lowest byte first if `little`, and else last. */
void *ds_big_from_bytes(const char *data, double little) {
  int64_t length = length_of(data), n = (length + 7) / 8;
  if (n > MOST_BITS / 64 + 1) too_large();
  limb small[SMALL], *r = room(small, n + 1);
  memset(r, 0, (size_t)(n + 1) * sizeof(limb));
  for (int64_t i = 0; i < length; i++) {
    unsigned char byte = (unsigned char)data[little != 0 ? i : length - 1 - i];
    r[i / 8] |= (limb)byte << (i % 8 * 8);
  }
  void *made = give(r, n, 0);
  done(small, r);
  return made;
}

/* The magnitude of `x` in `length` bytes, which are enough. */
void *ds_big_to_bytes(const char *x, double in_length, double little) {
  big a = read_big(x);
  int64_t length = (int64_t)in_length;
  char *data = must(calloc((size_t)length + 1, 1));
  for (int64_t i = 0; i < length && i / 8 < a.n; i++)
    data[little != 0 ? i : length - 1 - i] = (char)(a.at[i / 8] >> (i % 8 * 8));
  void *made = ds_big_block(data, length);
  free(data);
  return made;
}

/* `x`, which fits. */
int64_t ds_big_to_i64(const char *x) {
  big a = read_big(x);
  limb low = a.n ? a.at[0] : 0;
  return (int64_t)(a.negative ? -low : low);
}

/* The nearest float, the even one of two as near, or an infinity. */
double ds_big_to_f64(const char *x) {
  big a = read_big(x);
  int64_t count = bits(a);
  if (count == 0) return 0;
  if (count > 1024) return a.negative ? -INFINITY : INFINITY;
  int by = __builtin_clzll(a.at[a.n - 1]);
  limb top = a.at[a.n - 1] << by, below = 0;
  if (a.n > 1) {
    if (by) top |= a.at[a.n - 2] >> (64 - by);
    below = a.at[a.n - 2] << by | (limb)(trimmed(a.at, a.n - 2) > 0);
  }
  double value = ldexp((double)(top | (below != 0)), (int)(count - 64));
  return a.negative ? -value : value;
}
