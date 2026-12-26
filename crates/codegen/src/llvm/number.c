// Numbers as text and back (docs/design/number-text.md), linked into a program that writes a float
// or reads JSON: `stdlib.rs` is the program's side. It writes them as JavaScript does.
//
// The digits are the fewest that read back as the same number, and of those the nearest to it, found
// as in "The Schubfach way to render doubles" (Raffaello Giulietti, 2020): the number and the ends of
// what reads back as it are each multiplied by one power of 10, which leaves whole numbers to
// compare, and then there are at most four numbers to choose from.

#include <stdint.h>
#include <string.h>

typedef unsigned __int128 Wide;

// Powers of 10 have 128 bits, the highest of them set, rounded up: 10^e is about
// `power(e) * 2^(log2_of_10_to(e) - 127)`. There are 617 of them, 10 kB, so what's kept is each 27th,
// from the least. Another is one of these times a power of 5, and the powers of 2 are only a shift.
// That may be one off either way, by `OFF`.
enum { LEAST_POWER = -292, POWERS_APART = 27 };

static const uint64_t KEPT[][2] = {
  {0xff77b1fcbebcdc4f, 0x25e8e89c13bb0f7b},
  {0xce5d73ff402d98e3, 0xfb0a3d212dc81290},
  {0xa6b34ad8c9dfc06f, 0xf42faa48c0ea481f},
  {0x86a8d39ef77164bc, 0xae5dff9c02033198},
  {0xd98ddaee19068c76, 0x3badd624dd9b0958},
  {0xafbd2350644eeacf, 0xe5d1929ef90898fb},
  {0x8df5efabc5979c8f, 0xca8d3ffa1ef463c2},
  {0xe55990879ddcaabd, 0xcc420a6a101d0516},
  {0xb94470938fa89bce, 0xf808e40e8d5b3e6a},
  {0x95a8637627989aad, 0xdde7001379a44aa9},
  {0xf1c90080baf72cb1, 0x5324c68b12dd6339},
  {0xc350000000000000, 0x0000000000000000},
  {0x9dc5ada82b70b59d, 0xf020000000000000},
  {0xfee50b7025c36a08, 0x02f236d04753d5b5},
  {0xcde6fd5e09abcf26, 0xed4c0226b55e6f87},
  {0xa6539930bf6bff45, 0x84db8346b786151d},
  {0x865b86925b9bc5c2, 0x0b8a2392ba45a9b3},
  {0xd910f7ff28069da4, 0x1b2ba1518094da05},
  {0xaf58416654a6babb, 0x387ac8d1970027b3},
  {0x8da471a9de737e24, 0x5ceaecfed289e5d3},
  {0xe4d5e82392a40515, 0x0fabaf3feaa5334b},
  {0xb8da1662e7b00a17, 0x3d6a751f3b936244},
  {0x95527a5202df0ccb, 0x0f37801e0c43ebc9},
};

static const uint64_t FIVES[POWERS_APART] = {
  1, 5, 25, 125, 625,
  3125, 15625, 78125, 390625, 1953125,
  9765625, 48828125, 244140625, 1220703125, 6103515625,
  30517578125, 152587890625, 762939453125, 3814697265625, 19073486328125,
  95367431640625, 476837158203125, 2384185791015625, 11920928955078125, 59604644775390625,
  298023223876953125, 1490116119384765625,
};

// Two bits for each power: 0 to take one away, 1 for none, and 2 to add one.
static const uint64_t OFF[] = {
  0xa95aaa9aa965aa59, 0xaaaa996aaa5aa6aa, 0x50415106a5a6aaa6, 0x5965995aa5154114,
  0x5a559556aa565559, 0xa6959a96a6aaa999, 0x6aa9aa9aaa695aaa, 0x5654516aa9aaaaaa,
  0x5665696a95556955, 0x5555555555555559, 0x6a55555555555555, 0x9a9a9665699aaaa9,
  0xa59996a9aaaaa6aa, 0x155555956965566a, 0xaa9a69aaa9556555, 0x5545455555865aa6,
  0x6956aa96a9a695a4, 0xaa69656a695aaa66, 0x6a6a655aaaaaaaaa, 0x000000000002aaa9,
};

// floor(log2(10^e)) and floor(log10(2^e)), and floor(log10(3/4 * 2^e)), for any `e` used here.
static int log2_of_10_to(int e) { return (e * 1741647) >> 19; }
static int log10_of_2_to(int e) { return (e * 1262611) >> 22; }
static int log10_of_3_quarters_of_2_to(int e) { return (e * 1262611 - 524031) >> 22; }

static Wide power(int e) {
  unsigned at = (unsigned)(e - LEAST_POWER);
  unsigned kept = at / POWERS_APART, fives = at % POWERS_APART;
  Wide of = (Wide)KEPT[kept][0] << 64 | KEPT[kept][1];
  if (fives) {
    int shift = log2_of_10_to(e) - log2_of_10_to(e - (int)fives) - (int)fives;
    Wide low = (Wide)KEPT[kept][1] * FIVES[fives];
    Wide high = (Wide)KEPT[kept][0] * FIVES[fives] + (uint64_t)(low >> 64);
    of = high << (64 - shift) | (uint64_t)low >> shift;
  }
  return of + (OFF[at / 32] >> (at % 32 * 2) & 3) - 1;
}

// `by * n / 2^128`, with its lowest bit set if there's anything after the point (or nearly: it's of a
// power that was rounded).
static uint64_t scaled(Wide by, uint64_t n) {
  Wide low = (Wide)(uint64_t)by * n;
  Wide all = (Wide)(uint64_t)(by >> 64) * n + (uint64_t)(low >> 64);
  return (uint64_t)(all >> 64) | ((uint64_t)all > 1);
}

// The digits of the positive number whose bits are `bits`, as a whole number: it's that times
// `10^*exponent`. It may end in zeros.
static uint64_t shortest(uint64_t bits, int *exponent) {
  uint64_t fraction = bits & (((uint64_t)1 << 52) - 1);
  int raised = (int)(bits >> 52);
  uint64_t c = raised ? fraction | (uint64_t)1 << 52 : fraction;
  int q = (raised ? raised : 1) - 1075;
  // The number is `c * 2^q`. What's halfway to its neighbours reads back as it if `c` is even. The one
  // below is only half as far where the exponent changes.
  int odd = c & 1;
  int nearer = !fraction && raised > 1;
  int k = nearer ? log10_of_3_quarters_of_2_to(q) : log10_of_2_to(q);
  int h = q + log2_of_10_to(-k) + 1;
  Wide by = power(-k);
  // All are 4 times what they stand for, in units of 10^k.
  uint64_t least = scaled(by, (4 * c - 2 + (uint64_t)nearer) << h) + (uint64_t)odd;
  uint64_t value = scaled(by, 4 * c << h);
  uint64_t most = scaled(by, (4 * c + 2) << h) - (uint64_t)odd;
  uint64_t below = value / 4;
  if (below >= 10) {
    // One digit fewer, if either of the two around it is in there. (If both were, so would be one with
    // a digit fewer still, which can't be for this `k`.)
    uint64_t tens = below / 10;
    int low = least <= 40 * tens, high = 40 * tens + 40 <= most;
    if (low != high) {
      *exponent = k + 1;
      return tens + (uint64_t)high;
    }
  }
  *exponent = k;
  int low = least <= 4 * below, high = 4 * below + 4 <= most;
  if (low != high) return below + (uint64_t)high;
  uint64_t middle = 4 * below + 2;
  return below + (value > middle || (value == middle && (below & 1)));
}

// The float nearest to `n * 10^e`, for an `n` that isn't below 0, or -1 if this can't tell.
//
// `power(e)` is at most one too much, so the product is too, in the last of the 128 bits kept: what's
// left out of those is less than one more. Half of what the float leaves out is a whole number there.
// So unless what it leaves out is just that, it's known which side of it the true product is on.
// (That's rare: numbers exactly between two floats, and one in 2^74 others.)
double ds_number_scaled(int64_t n, int32_t e) {
  if (n == 0) return 0;
  if (n < 0 || e < LEAST_POWER || e > 308) return -1;
  int zeros = __builtin_clzll((uint64_t)n);
  uint64_t digits = (uint64_t)n << zeros;
  Wide by = power(e);
  Wide low = (Wide)(uint64_t)by * digits;
  Wide all = (Wide)(uint64_t)(by >> 64) * digits + (uint64_t)(low >> 64);
  // The highest bit is one of the first two. A float has 53 from there.
  int left_out = (int)(all >> 127) + 74;
  uint64_t bits = (uint64_t)(all >> left_out);
  Wide rest = all & (((Wide)1 << left_out) - 1), half = (Wide)1 << (left_out - 1);
  int exponent = left_out - 63 - zeros + log2_of_10_to(e) + 1075;
  // (Those near 0 have fewer bits, and the largest may be too large.)
  if (rest == half || exponent < 1 || exponent > 2046) return -1;
  // Rounded up, it may be the next power of 2, which adding makes right too.
  bits = ((uint64_t)(exponent - 1) << 52) + bits + (rest > half);
  if (bits == (uint64_t)0x7ff << 52) return -1;
  double x;
  memcpy(&x, &bits, sizeof x);
  return x;
}

// Writes the digits of `n` to end just before `end`, and gives where they start.
static char *whole(uint64_t n, char *end) {
  static const char PAIRS[] = "0001020304050607080910111213141516171819"
                              "2021222324252627282930313233343536373839"
                              "4041424344454647484950515253545556575859"
                              "6061626364656667686970717273747576777879"
                              "8081828384858687888990919293949596979899";
  while (n >= 100) {
    end -= 2;
    memcpy(end, PAIRS + n % 100 * 2, 2);
    n /= 100;
  }
  if (n >= 10) {
    end -= 2;
    memcpy(end, PAIRS + n * 2, 2);
  } else {
    *--end = (char)('0' + n);
  }
  return end;
}

// Writes `x` to `out`, which has room for 32 bytes, with a NUL after it. Gives how many bytes it is
// without that, at most 25.
//
// Whole numbers below 1e21 are in full, with zeros after their digits (`39226321354207265000`), and
// `-0` is `0`. There's an exponent from 1e21, and below 1e-6 (`1e+21`, `1.5e-7`).
int64_t ds_number_text(double x, char *out) {
  char *at = out;
  uint64_t bits;
  memcpy(&bits, &x, sizeof bits);
  if (x != x) {
    memcpy(out, "NaN", 4);
    return 3;
  }
  if (x < 0) *at++ = '-';
  bits &= ~((uint64_t)1 << 63);
  memcpy(&x, &bits, sizeof x);
  if (bits == (uint64_t)0x7ff << 52) {
    memcpy(at, "Infinity", 9);
    return at + 8 - out;
  }

  char text[24], *end = text + sizeof text;
  // (Every one from 2^53 is whole, and has more digits than it takes to tell it.)
  if (x < 9007199254740992.0 && (double)(uint64_t)x == x) {
    char *digits = whole((uint64_t)x, end);
    size_t n = (size_t)(end - digits);
    memcpy(at, digits, n);
    at[n] = 0;
    return at + n - out;
  }

  int exponent;
  uint64_t all = shortest(bits, &exponent);
  if (all % 100000000 == 0) all /= 100000000, exponent += 8;
  while (all % 10 == 0) all /= 10, exponent++;
  char *digits = whole(all, end);
  int n = (int)(end - digits);
  // How many of its digits are before the point, or below 0, how many zeros are after it.
  int before = n + exponent;
  if (before > 21 || before < -5) {
    *at++ = digits[0];
    if (n > 1) {
      *at++ = '.';
      memcpy(at, digits + 1, (size_t)n - 1);
      at += n - 1;
    }
    *at++ = 'e';
    int e = before - 1;
    *at++ = e < 0 ? '-' : '+';
    char *power_of = whole((uint64_t)(e < 0 ? -e : e), end);
    memcpy(at, power_of, (size_t)(end - power_of));
    at += end - power_of;
  } else if (before <= 0) {
    memcpy(at, "0.00000", 7);
    at += 2 - before;
    memcpy(at, digits, (size_t)n);
    at += n;
  } else if (before < n) {
    memcpy(at, digits, (size_t)before);
    at[before] = '.';
    memcpy(at + before + 1, digits + before, (size_t)(n - before));
    at += n + 1;
  } else {
    memcpy(at, digits, (size_t)n);
    memset(at + n, '0', (size_t)(before - n));
    at += before;
  }
  *at = 0;
  return at - out;
}
