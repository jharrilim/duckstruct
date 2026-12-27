/* `big.c` against what has to hold of numbers, by random ones: `llvm_big_integers_add_up`. Many of
 * their limbs are all zeros or all ones, which is where dividing and carrying go wrong. */
#include "big.c"

#define CHECK(ok, what)                                                                          \
  if (!(ok)) {                                                                                   \
    fprintf(stderr, "line %d, round %d: %s\n", __LINE__, round_at, what);                        \
    exit(1);                                                                                     \
  }

static int round_at;

/* Blocks made in a round, which are freed after it. */
static char *made[256];
static int count;

void *ds_big_block(const char *data, int64_t length) {
  char *p = malloc((size_t)length + 17);
  *(int64_t *)p = length;
  memcpy(p + 16, data, (size_t)length);
  p[16 + length] = 0;
  made[count++] = p;
  return p + 16;
}

static limb any(void) {
  static limb x = 88172645463325252u;
  x ^= x << 13, x ^= x >> 7, x ^= x << 17;
  return x;
}

static const char *number(int64_t most) {
  limb a[401];
  int64_t n = (int64_t)(any() % (limb)(any() % 4 ? (most < 6 ? most : 6) : most)) + 1;
  for (int64_t i = 0; i < n; i++) a[i] = any() % 3 ? any() : any() % 2 ? 0 : ~(limb)0;
  if (any() % 3 == 0) a[n - 1] >>= any() % 64;
  return give(a, n, any() % 2);
}

static int same(const char *a, const char *b) {
  return length_of(a) == length_of(b) && memcmp(a, b, (size_t)length_of(a)) == 0;
}
static const char *size_of(const char *a) { return ds_big_sign(a) < 0 ? ds_big_neg(a) : a; }

int main(void) {
  const char *zero, *one;
  for (round_at = 0; round_at < 20000; round_at++) {
    zero = ds_big_of(0), one = ds_big_of(1);
    int64_t most = round_at % 50 ? 40 : 200;
    const char *a = number(most), *b = number(most), *c = number(most);
    CHECK(same(ds_big_sub(ds_big_add(a, b), b), a), "a + b - b");
    CHECK(same(ds_big_mul(a, ds_big_add(b, c)), ds_big_add(ds_big_mul(a, b), ds_big_mul(a, c))), "a (b + c)");
    CHECK(ds_big_compare(a, b) == ds_big_sign(ds_big_sub(a, b)), "a < b");
    if (ds_big_sign(b) != 0) {
      const char *q = ds_big_div(a, b), *r = ds_big_rem(a, b);
      CHECK(same(ds_big_add(ds_big_mul(q, b), r), a), "a / b * b + a % b");
      CHECK(ds_big_compare(size_of(r), size_of(b)) < 0, "a % b is less than b");
      CHECK(ds_big_sign(r) == 0 || ds_big_sign(r) == ds_big_sign(a), "a % b has a's sign");
      /* One less than a product, and the product. */
      const char *p = ds_big_mul(size_of(a), size_of(b));
      CHECK(same(ds_big_div(p, size_of(b)), size_of(a)), "a * b / b");
      const char *g = ds_big_gcd(a, b);
      CHECK(ds_big_sign(ds_big_rem(a, g)) == 0 && ds_big_sign(ds_big_rem(b, g)) == 0, "gcd");
      const char *by = size_of(ds_big_add(q, one));
      if (ds_big_sign(by)) CHECK(same(ds_big_gcd(ds_big_mul(b, by), ds_big_mul(a, by)), ds_big_mul(g, by)), "gcd of multiples");
    }
    const char *root = ds_big_sqrt(size_of(a)), *next = ds_big_add(root, one);
    CHECK(ds_big_compare(ds_big_mul(root, root), size_of(a)) <= 0, "sqrt");
    CHECK(ds_big_compare(ds_big_mul(next, next), size_of(a)) > 0, "sqrt is the most");
    int by = (int)(any() % 300), base = (int)(any() % 35) + 2;
    CHECK(same(ds_big_shift(a, by), ds_big_mul(a, ds_big_pow(ds_big_of(2), by))), "shifted up");
    CHECK(same(ds_big_shift(ds_big_shift(a, by), -by), a), "shifted up and down");
    /* As close as half a unit, and even at that. */
    const char *near = ds_big_near(a, by + 1), *off = size_of(ds_big_sub(ds_big_shift(near, by + 1), a));
    double much = ds_big_compare(off, ds_big_shift(one, by));
    CHECK(much < 0 || (much == 0 && ds_big_sign(ds_big_rem(near, ds_big_of(2))) == 0), "the nearest");
    const char *down = ds_big_shift(a, -by), *rest = ds_big_sub(a, ds_big_shift(down, by));
    CHECK(ds_big_sign(rest) >= 0 && ds_big_bits(rest) <= by, "shifted down");
    const char *text = ds_big_text(a, base);
    CHECK(ds_big_misread(text, base) == -1 && same(ds_big_parse(text, base), a), "text");
    for (int little = 0; little < 2; little++) {
      const char *data = ds_big_to_bytes(a, ds_big_bits(a) / 8 + 3, little);
      CHECK(same(ds_big_from_bytes(data, little), size_of(a)), "bytes");
    }
    if (ds_big_bits(a) <= 53) CHECK(ds_big_to_f64(a) == (double)ds_big_to_i64(a), "a float");
    count = count > 200 ? (fprintf(stderr, "too many\n"), exit(1), 0) : count;

    /* Powers modulo a number, odd and even, against multiplying each time; and inverses. */
    if (round_at % 10 == 0) {
      const char *m = size_of(number(most < 12 ? most : 12)), *power = one;
      if (ds_big_compare(m, one) <= 0) m = ds_big_of(97);
      int e = (int)(any() % 12);
      for (int i = 0; i < e; i++) power = ds_big_rem(ds_big_mul(power, a), m);
      if (ds_big_sign(power) < 0) power = ds_big_add(power, m);
      CHECK(same(ds_big_pow_mod(a, ds_big_of(e), m), power), "a small power");
      const char *x = size_of(number(4)), *y = size_of(number(4));
      const char *both = ds_big_rem(ds_big_mul(ds_big_pow_mod(a, x, m), ds_big_pow_mod(a, y, m)), m);
      CHECK(same(ds_big_pow_mod(a, ds_big_add(x, y), m), both), "a^(x + y)");
      const char *inverse = ds_big_inverse(a, m);
      if (ds_big_sign(inverse) == 0) {
        CHECK(!same(ds_big_gcd(a, m), one), "no inverse");
      } else {
        const char *back = ds_big_rem(ds_big_mul(inverse, a), m);
        CHECK(same(ds_big_sign(back) < 0 ? ds_big_add(back, m) : back, one), "inverse");
        CHECK(ds_big_sign(inverse) > 0 && ds_big_compare(inverse, m) < 0, "inverse is below m");
      }
    }
    CHECK(length_of(zero) == 0, "zero");
    while (count) free(made[--count]);
  }
  return 0;
}
