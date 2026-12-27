// A test of `map.c`, run by `llvm_maps_match_lists_of_pairs` in `tests.rs`: random changes to
// several versions of a map, each compared with a list of pairs that's changed the same way.
// Of `i64`s, of strings to `i64`s, and of `i64`s to strings, as what's counted differs.

#include "map.c"

#include <stdlib.h>

#define CHECK(is)                                                                       \
  do {                                                                                  \
    if (!(is)) {                                                                        \
      fprintf(stderr, "map_test.c:%d: not so: %s (kind %d, step %d)\n", __LINE__, #is,  \
              (int)(t - kinds), step);                                                  \
      exit(1);                                                                          \
    }                                                                                   \
  } while (0)

// How many blocks haven't been freed.
static int64_t held;

static char *allocated(int64_t bytes, int64_t length, int64_t capacity) {
  int64_t *block = malloc((size_t)bytes + HEADER);
  block[0] = 1;
  block[1] = length;
  block[2] = capacity;
  held++;
  return (char *)(block + 3);
}

static void freed(void *block) {
  held--;
  free(block);
}

// A key or a value is 8 bytes: an integer, or a string.
static int64_t word_at(const void *at) { return *(const int64_t *)at; }
static char *text_at(const void *at) { return *(char *const *)at; }
static uint64_t hash_int(const void *at) { return ds_map_hash_int((uint64_t)word_at(at)); }
static uint64_t hash_text(const void *at) { return ds_map_hash_text(text_at(at)); }
static int64_t same_int(const void *a, const void *b) { return word_at(a) == word_at(b); }
static int64_t same_text(const void *a, const void *b) {
  return strcmp(text_at(a), text_at(b)) == 0;
}
static void dup_text(const void *at) { header(text_at(at))[0]++; }
static void drop_text(const void *at) {
  if (--header(text_at(at))[0] == 0) freed(header(text_at(at)));
}

enum { INTS, TEXT_KEYS, TEXT_VALUES, KINDS };
static const Types kinds[KINDS] = {
    [INTS] = {16, 8, 8, 8, hash_int, same_int, 0, 0, 0, 0, allocated, allocated, freed},
    [TEXT_KEYS] = {16, 8, 8, 8, hash_text, same_text, dup_text, drop_text, 0, 0, allocated, allocated, freed},
    [TEXT_VALUES] = {16, 8, 8, 8, hash_int, same_int, 0, 0, dup_text, drop_text, allocated, allocated, freed},
};

// `n` as a key or a value, and back.
static int64_t made(int64_t n, int as_text) {
  if (!as_text) return n;
  char text[32];
  int length = snprintf(text, sizeof text, "%lld", (long long)n);
  char *to = allocated(length + 1, length, length);
  memcpy(to, text, (size_t)length + 1);
  return (int64_t)(intptr_t)to;
}
static int64_t number(const void *at, int is_text) {
  return is_text ? atoll(text_at(at)) : word_at(at);
}

enum { VERSIONS = 6, MOST_KEYS = 300, STEPS = 40000 };
typedef struct {
  int64_t n, keys[MOST_KEYS], values[MOST_KEYS];
} List;

static int64_t place_in(const List *l, int64_t key) {
  for (int64_t i = 0; i < l->n; i++) {
    if (l->keys[i] == key) return i;
  }
  return -1;
}

static uint64_t seed = 42;
static int64_t below(int64_t n) {
  seed = seed * 6364136223846793005u + 1442695040888963407u;
  return (int64_t)((seed >> 33) % (uint64_t)n);
}

static void let_go(char *m, const Types *t) {
  if (m == NULL || --header(m)[0] != 0) return;
  ds_map_clear(m, t);
  freed(header(m));
}

static void run(const Types *t) {
  static List lists[VERSIONS];
  char *maps[VERSIONS] = {0};
  int text_keys = t == &kinds[TEXT_KEYS], text_values = t == &kinds[TEXT_VALUES];
  memset(lists, 0, sizeof lists);
  int64_t before = held, different = 1;
  for (int step = 0; step < STEPS; step++) {
    // A few keys, which fill a small map with removed ones, or enough to grow.
    if (step % 2000 == 0) different = 1 + below(below(3) == 0 ? MOST_KEYS : 12);
    int64_t v = below(VERSIONS), k = below(different), x = below(1000);
    List *l = &lists[v];
    char *m = maps[v];
    int64_t i = place_in(l, k), key = made(k, text_keys);
    uint64_t hash = t->hash(&key);
    int64_t b = ds_map_find_hashed(m, t, &key, hash);
    CHECK((b >= 0) == (i >= 0));
    CHECK(b == ds_map_find(m, t, &key));
    if (i >= 0) CHECK(number(ds_map_value(m, t, b), text_values) == l->values[i]);
    int64_t what = below(100);
    if (what < 55) {
      int64_t value = made(x, text_values);
      if (what < 10) m = ds_map_emptied(m, t, &key);
      if (what >= 10 && what < 30) m = ds_map_emptied_at(m, t, b);
      m = what < 20 ? ds_map_set(m, t, &key, &value) : ds_map_set_at(m, t, &key, &value, hash, b);
      if (i < 0) l->keys[i = l->n++] = k;
      l->values[i] = x;
    } else if (what < 92) {
      m = ds_map_remove(m, t, &key);
      if (i >= 0) {
        size_t after = (size_t)(--l->n - i) * 8;
        memmove(&l->keys[i], &l->keys[i + 1], after);
        memmove(&l->values[i], &l->values[i + 1], after);
      }
      if (text_keys) drop_text(&key);
    } else {
      // Another version is this one from here on.
      int64_t to = below(VERSIONS);
      if (text_keys) drop_text(&key);
      if (to != v) {
        let_go(maps[to], t);
        if (m != NULL) header(m)[0]++;
        maps[to] = m;
        lists[to] = *l;
      }
    }
    maps[v] = m;
    CHECK(ds_map_length(m) == l->n);
    if (below(8) == 0) {
      // (Its pairs or its values; and with the map kept, or given up for them.)
      int all = below(2), kept = below(4) != 0;
      if (kept && m != NULL) header(m)[0]++;
      int64_t *made = (int64_t *)ds_map_list(m, t, all ? 0 : 2);
      for (int64_t n = 0; n < l->n; n++) {
        int64_t *value = all ? &made[2 * n + 1] : &made[n];
        if (all) {
          CHECK(number(&made[2 * n], text_keys) == l->keys[n]);
          if (text_keys) drop_text(&made[2 * n]);
        }
        CHECK(number(value, text_values) == l->values[n]);
        if (text_values) drop_text(value);
      }
      if (made != NULL) freed(header((char *)made));
      if (!kept) {
        maps[v] = m = NULL;
        l->n = 0;
      }
    }
    if (below(20) == 0) {
      const List *other = &lists[below(VERSIONS)];
      int same = other->n == l->n;
      for (int64_t n = 0; same && n < l->n; n++) {
        int64_t at = place_in(other, l->keys[n]);
        same = at >= 0 && other->values[at] == l->values[n];
      }
      CHECK(ds_map_equal(maps[other - lists], m, t, text_values ? same_text : same_int) == same);
    }
  }
  for (int v = 0; v < VERSIONS; v++) let_go(maps[v], t);
  int step = STEPS;
  CHECK(held == before);
}

// The last bytes of a text, of each length, from blocks that end where they do.
static void check_last_bytes(void) {
  for (uint64_t n = 0; n < 8; n++) {
    unsigned char *exact = malloc(n == 0 ? 1 : n);
    uint64_t expected = 0;
    for (uint64_t i = 0; i < n; i++) {
      exact[i] = (unsigned char)(0x81 + 31 * i);
      expected |= (uint64_t)exact[i] << (8 * i);
    }
    if (last_bytes(exact, n) != expected) {
      fprintf(stderr, "map_test.c: the last %d bytes are read wrongly\n", (int)n);
      exit(1);
    }
    free(exact);
  }
}

int main(void) {
  check_last_bytes();
  for (int i = 0; i < KINDS; i++) run(&kinds[i]);
}
