// `number.c` against the C library, and what JavaScript writes: see `llvm_numbers_are_as_short_as_can_be`.
#include "number.c"

#include <fenv.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#define CHECK(ok, ...)                                                                         \
  if (!(ok)) {                                                                                 \
    fprintf(stderr, "line %d: ", __LINE__);                                                    \
    fprintf(stderr, __VA_ARGS__);                                                              \
    fputs("\n", stderr);                                                                       \
    exit(1);                                                                                   \
  }

static double of_bits(uint64_t bits) {
  double x;
  memcpy(&x, &bits, sizeof x);
  return x;
}

// `x` with the fewest digits that read back as it, by trying: `d.ddde-NN`. The nearest of so many
// digits, or if that isn't it, the one on the other side of `x`.
static void tried(double x, char *out) {
  for (int digits = 0; digits < 17; digits++) {
    snprintf(out, 40, "%.*e", digits, x);
    double back = strtod(out, NULL);
    if (back == x) return;
    fesetround(back < x ? FE_UPWARD : FE_DOWNWARD);
    snprintf(out, 40, "%.*e", digits, x);
    fesetround(FE_TONEAREST);
    if (strtod(out, NULL) == x) return;
  }
}

// The digits of `text`, without the zeros at either end, to `out`.
static void digits_of(const char *text, char *out) {
  char *end = out;
  for (; *text && *text != 'e'; text++) {
    if (*text >= '0' && *text <= '9' && (end > out || *text != '0')) *end++ = *text;
  }
  while (end > out && end[-1] == '0') end--;
  *end = 0;
}

static void check(double x) {
  if (!isfinite(x) || x == 0) return;
  char text[33], by_trying[40], ours[40], theirs[40];
  memset(text, 7, sizeof text);
  int64_t n = ds_number_text(x, text);
  CHECK(n > 0 && n <= 25 && text[n] == 0 && (int64_t)strlen(text) == n, "%a: %lld", x, (long long)n);
  CHECK(text[32] == 7, "%a wrote past its room", x);
  CHECK(strtod(text, NULL) == x, "%a is written %s", x, text);
  tried(x, by_trying);
  digits_of(text, ours);
  digits_of(by_trying, theirs);
  CHECK(strcmp(ours, theirs) == 0, "%a is written %s, not %s", x, text, by_trying);
  double size = fabs(x);
  CHECK((strchr(text, 'e') != NULL) == (size < 1e-6 || size >= 1e21), "%a is written %s", x, text);
}

static void is(double x, const char *text) {
  char out[32];
  ds_number_text(x, out);
  CHECK(strcmp(out, text) == 0, "%a is written %s, not %s", x, out, text);
}

int main(void) {
  is(0, "0"), is(-0.0, "0"), is(NAN, "NaN"), is(INFINITY, "Infinity"), is(-INFINITY, "-Infinity");
  is(1, "1"), is(-120, "-120"), is(0.1, "0.1"), is(-0.5, "-0.5"), is(0.1 + 0.2, "0.30000000000000004");
  is(9007199254740991, "9007199254740991"), is(9007199254740992, "9007199254740992");
  is(39226321354207265000.0, "39226321354207265000"), is(1e20, "100000000000000000000");
  is(1e21, "1e+21"), is(1.5e300, "1.5e+300"), is(0.000001, "0.000001"), is(1.25e-5, "0.0000125");
  is(-1.2345678901234567e-6, "-0.0000012345678901234567"), is(1e-7, "1e-7"), is(-1.5e-7, "-1.5e-7");
  is(5e-324, "5e-324"), is(1.7976931348623157e308, "1.7976931348623157e+308");
  is(2.2250738585072014e-308, "2.2250738585072014e-308"), is(0.1f, "0.10000000149011612");
  // Two are as near: the even one. And one that `printf` alone doesn't find.
  is(ldexp(1, -25), "2.9802322387695312e-8"), is(ldexp(1, -24), "5.960464477539063e-8");

  // Each power of 2, whose neighbour below is nearer, and what's next to it.
  for (uint64_t e = 0; e < 2047; e++) {
    check(of_bits(e << 52));
    check(-of_bits((e << 52) + 1));
    check(of_bits((e << 52) + (((uint64_t)1 << 52) - 1)));
  }
  // Those of few digits.
  char text[40];
  for (int e = -324; e <= 308; e += 3) {
    for (int n = 1; n < 1000; n += 37) {
      snprintf(text, sizeof text, "%de%d", n, e);
      check(strtod(text, NULL));
    }
  }
  uint64_t seed = 1;
  for (int i = 0; i < 20000; i++) {
    seed += 0x9e3779b97f4a7c15;
    uint64_t z = seed;
    z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9;
    z = (z ^ (z >> 27)) * 0x94d049bb133111eb;
    z ^= z >> 31;
    float single;
    uint32_t half = (uint32_t)z;
    memcpy(&single, &half, sizeof single);
    check(of_bits(z));
    check(single);
    check((double)z);
    check((double)(z >> 11) / 9007199254740992.0);
    check((double)(z >> 40) / 1000);
    check(of_bits(z >> 12));
  }
  return 0;
}
