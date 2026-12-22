// Duckstruct's maps (docs/design/map.md), linked into a program that uses them. `maps.rs`
// is the program's side: it calls these with a `Types` for each kind of map. An optimized
// program does the commonest itself (`map_paths.rs`), knowing how a map is laid out as here.
//
// A map is a counted block, as an array's buffer is: a pointer to the payload, after the
// header `{ count, length, capacity }`. `[:]` is null. The payload is
//
//   Table            how many entries there are, and how many slots
//   entries          `capacity` of them, the first `length` used, in the order added
//   uint32_t slots[] where each key's entry is, plus 1; hashed, probing the next one along
//
// An entry is a word of its hash, then the pair. The word's low bits say what's there: a
// removed entry leaves a gap, and gaps go when the entries next run out of room. There are
// four times as many slots as room for entries, so a probe always comes to an empty one, and
// mostly finds its key at the first: a guess the processor gets wrong costs more than a slot.

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/types.h>
#include <time.h>
#include <unistd.h>
#if defined(__APPLE__) || defined(__linux__)
#include <sys/random.h>
#endif

typedef struct {
  int64_t pair_size, key_size, value_size, value_at;
  uint64_t (*hash)(const void *key);
  int64_t (*same_key)(const void *a, const void *b);
  // Null where there's nothing to count.
  void (*dup_key)(const void *key);
  void (*drop_key)(const void *key);
  void (*dup_value)(const void *value);
  void (*drop_value)(const void *value);
  // `(payload bytes, length, capacity)`, the count at 1.
  char *(*alloc)(int64_t, int64_t, int64_t);
  void (*free)(void *block);
} Types;

typedef struct {
  int64_t live, slots;
} Table;

enum { HEADER = 24, FIRST_CAPACITY = 8 };
enum { GAP = 0, LIVE = 1, EMPTIED = 3, STATE = 3 };
enum { EMPTY = 0, REMOVED = UINT32_MAX };

static int64_t *header(char *m) { return (int64_t *)(m - HEADER); }
static int64_t entry_size(const Types *t) { return 8 + t->pair_size; }
static char *entry(char *m, const Types *t, int64_t i) {
  return m + sizeof(Table) + i * entry_size(t);
}
static uint64_t *word(char *e) { return (uint64_t *)e; }
static char *key_of(char *e) { return e + 8; }
static char *value_of(char *e, const Types *t) { return e + 8 + t->value_at; }
static uint32_t *slots_of(char *m, const Types *t) {
  return (uint32_t *)entry(m, t, header(m)[2]);
}

// SipHash-1-3, with a key made when it's first used: what a program is sent can't be chosen
// for its hashes to collide. The order of entries doesn't show it.

// (`map_paths.rs` reads these two.)
uint64_t ds_map_seed[2];

// Made once, by whichever thread hashes first (the `thread` module's can); any other waits
// for it.
atomic_int ds_map_seed_state; // 0 not made, 1 being made, 2 made

void ds_map_make_seed(void) {
  if (atomic_load_explicit(&ds_map_seed_state, memory_order_acquire) == 2) return;
  int expected = 0;
  if (!atomic_compare_exchange_strong(&ds_map_seed_state, &expected, 1)) {
    while (atomic_load_explicit(&ds_map_seed_state, memory_order_acquire) != 2) {
    }
    return;
  }
#if defined(__APPLE__) || defined(__linux__)
  if (getentropy(ds_map_seed, sizeof ds_map_seed) != 0)
#endif
  {
    ds_map_seed[0] = (uint64_t)time(NULL) * 0x9e3779b97f4a7c15u ^ (uint64_t)getpid();
    ds_map_seed[1] = (uint64_t)(uintptr_t)&ds_map_seed_state * 0xc2b2ae3d27d4eb4fu;
  }
  atomic_store_explicit(&ds_map_seed_state, 2, memory_order_release);
}

#define ROTL(x, b) (((x) << (b)) | ((x) >> (64 - (b))))
#define ROUND                                                                           \
  do {                                                                                  \
    v0 += v1; v1 = ROTL(v1, 13); v1 ^= v0; v0 = ROTL(v0, 32);                           \
    v2 += v3; v3 = ROTL(v3, 16); v3 ^= v2;                                              \
    v0 += v3; v3 = ROTL(v3, 21); v3 ^= v0;                                              \
    v2 += v1; v1 = ROTL(v1, 17); v1 ^= v2; v2 = ROTL(v2, 32);                           \
  } while (0)

static uint64_t siphash(const unsigned char *p, uint64_t n) {
  ds_map_make_seed();
  uint64_t v0 = ds_map_seed[0] ^ 0x736f6d6570736575u, v1 = ds_map_seed[1] ^ 0x646f72616e646f6du;
  uint64_t v2 = ds_map_seed[0] ^ 0x6c7967656e657261u, v3 = ds_map_seed[1] ^ 0x7465646279746573u;
  uint64_t left = n;
  for (; left >= 8; left -= 8, p += 8) {
    uint64_t w;
    memcpy(&w, p, 8);
    v3 ^= w;
    ROUND;
    v0 ^= w;
  }
  uint64_t w = n << 56;
  for (uint64_t i = 0; i < left; i++) w |= (uint64_t)p[i] << (8 * i);
  v3 ^= w;
  ROUND;
  v0 ^= w;
  v2 ^= 0xff;
  ROUND;
  ROUND;
  ROUND;
  return v0 ^ v1 ^ v2 ^ v3;
}

// A string's or bytes': its length is in its header.
uint64_t ds_map_hash_text(const char *text) {
  return siphash((const unsigned char *)text, (uint64_t)((const int64_t *)(text - HEADER))[1]);
}

// An integer, as wide as any: hashed as it is, as an f64 can't tell large neighbours apart.
uint64_t ds_map_hash_int(uint64_t n) { return siphash((const unsigned char *)&n, 8); }

uint64_t ds_map_hash_number(double n) {
  if (n == 0) n = 0;  // `-0` is the key `0`.
  uint64_t w;
  memcpy(&w, &n, 8);
  if (n != n) w = 0x7ff8000000000000u;  // Every NaN is one key.
  return siphash((const unsigned char *)&w, 8);
}

// The hash of two things that have these, in this order: a struct's fields, and which of a
// union's members a key is, with its own.
uint64_t ds_map_hash_both(uint64_t a, uint64_t b) {
  uint64_t both[2] = {a, b};
  return siphash((const unsigned char *)both, sizeof both);
}

int64_t ds_map_same_number(double a, double b) { return a == b || (a != a && b != b); }

static int64_t live(char *m) { return m == NULL ? 0 : ((Table *)m)->live; }

// Where `key`'s entry is, or -1. `slot`, if given, is set to its slot.
static int64_t find(char *m, const Types *t, uint64_t hash, const void *key, uint32_t **slot) {
  if (m == NULL) return -1;
  uint32_t *slots = slots_of(m, t);
  uint64_t mask = (uint64_t)((Table *)m)->slots - 1;
  for (uint64_t s = (hash >> 2) & mask;; s = (s + 1) & mask) {
    if (slots[s] == EMPTY) return -1;
    if (slots[s] == REMOVED) continue;
    char *e = entry(m, t, slots[s] - 1);
    if ((*word(e) | STATE) == (hash | STATE) && t->same_key(key_of(e), key)) {
      if (slot != NULL) *slot = &slots[s];
      return slots[s] - 1;
    }
  }
}

static void place(char *m, const Types *t, uint64_t hash, int64_t i) {
  uint32_t *slots = slots_of(m, t);
  uint64_t mask = (uint64_t)((Table *)m)->slots - 1;
  uint64_t s = (hash >> 2) & mask;
  // (Not into a removed one's slot: those are as many as the gaps, and go with them.)
  while (slots[s] != EMPTY) s = (s + 1) & mask;
  slots[s] = (uint32_t)(i + 1);
}

// `m`'s entries without its gaps in a new block, with room for `room` in all. `m`'s
// reference is given up: the entries move if it was the only one, and are shared if not.
static char *rebuilt(char *m, const Types *t, int64_t room) {
  int64_t capacity = FIRST_CAPACITY;
  while (capacity < room) capacity *= 2;
  if (capacity >= (int64_t)1 << 31) {
    fputs("a map can't hold this many keys\n", stderr);
    _exit(1);
  }
  int64_t slots = capacity * 4;
  int64_t bytes = (int64_t)sizeof(Table) + capacity * entry_size(t) + slots * 4;
  char *to = t->alloc(bytes, 0, capacity);
  ((Table *)to)->live = live(m);
  ((Table *)to)->slots = slots;
  memset(slots_of(to, t), 0, (size_t)slots * 4);
  if (m == NULL) return to;
  int only = header(m)[0] == 1;
  int64_t n = 0;
  for (int64_t i = 0; i < header(m)[1]; i++) {
    char *from = entry(m, t, i);
    if (*word(from) == GAP) continue;
    char *e = entry(to, t, n);
    memcpy(e, from, (size_t)entry_size(t));
    if (!only) {
      if (t->dup_key != NULL) t->dup_key(key_of(e));
      if (t->dup_value != NULL) t->dup_value(value_of(e, t));
    }
    place(to, t, *word(e), n++);
  }
  header(to)[1] = n;
  if (only) {
    t->free(header(m));
  } else {
    header(m)[0]--;
  }
  return to;
}

static int shared(char *m) { return m != NULL && header(m)[0] != 1; }

int64_t ds_map_length(char *m) { return live(m); }

int64_t ds_map_find(char *m, const Types *t, const void *key) {
  return live(m) == 0 ? -1 : find(m, t, t->hash(key), key, NULL);
}

// The same, with the key's hash given.
int64_t ds_map_find_hashed(char *m, const Types *t, const void *key, uint64_t hash) {
  return live(m) == 0 ? -1 : find(m, t, hash, key, NULL);
}

// The value of the entry at `i`.
void *ds_map_value(char *m, const Types *t, int64_t i) { return value_of(entry(m, t, i), t); }

// `m`, which nothing else holds, with `value` at `key`, whose entry is at `i` (-1 if it has
// none). Takes all three.
static char *put(char *m, const Types *t, const void *key, const void *value, uint64_t hash,
                 int64_t i) {
  if (i >= 0) {
    char *e = entry(m, t, i);
    if (t->drop_key != NULL) t->drop_key(key);
    if (t->drop_value != NULL && (*word(e) & STATE) != EMPTIED) t->drop_value(value_of(e, t));
    memcpy(value_of(e, t), value, (size_t)t->value_size);
    *word(e) = (hash & ~(uint64_t)STATE) | LIVE;
    return m;
  }
  if (m == NULL || header(m)[1] == header(m)[2]) {
    // Full: twice the room, unless taking out the gaps makes enough.
    int64_t n = live(m);
    int64_t capacity = m == NULL ? 0 : header(m)[2];
    m = rebuilt(m, t, n + n / 2 < capacity ? capacity : capacity + 1);
  }
  i = header(m)[1]++;
  ((Table *)m)->live++;
  char *e = entry(m, t, i);
  *word(e) = (hash & ~(uint64_t)STATE) | LIVE;
  memcpy(key_of(e), key, (size_t)t->key_size);
  memcpy(value_of(e, t), value, (size_t)t->value_size);
  place(m, t, hash, i);
  return m;
}

// `m` with `value` at `key`. Takes all three.
char *ds_map_set(char *m, const Types *t, const void *key, const void *value) {
  uint64_t hash = t->hash(key);
  if (shared(m)) m = rebuilt(m, t, live(m) + 1);
  return put(m, t, key, value, hash, find(m, t, hash, key, NULL));
}

// The same, with the key's hash, and where it was found in `m`, or -1.
char *ds_map_set_at(char *m, const Types *t, const void *key, const void *value, uint64_t hash,
                    int64_t i) {
  if (shared(m)) {
    m = rebuilt(m, t, live(m) + 1);
    // The copy has no gaps, so its entries may be in other places.
    if (i >= 0) i = find(m, t, hash, key, NULL);
  }
  return put(m, t, key, value, hash, i);
}

// `m` without `key`, which is only read. Takes `m`.
char *ds_map_remove(char *m, const Types *t, const void *key) {
  if (live(m) == 0) return m;
  uint64_t hash = t->hash(key);
  if (find(m, t, hash, key, NULL) < 0) return m;
  if (shared(m)) m = rebuilt(m, t, live(m));
  uint32_t *slot;
  char *e = entry(m, t, find(m, t, hash, key, &slot));
  *slot = REMOVED;
  *word(e) = GAP;
  ((Table *)m)->live--;
  // (`key` may be the entry's own, held by what gave it.)
  if (t->drop_value != NULL) t->drop_value(value_of(e, t));
  if (t->drop_key != NULL) t->drop_key(key_of(e));
  return m;
}

// `m` without its hold on the value of the entry at `i` (none if it's -1), which is set before
// anything looks at it. Every entry stays where it is. Takes `m`. Where others hold `m`, the
// value is theirs too, so nothing changes.
char *ds_map_emptied_at(char *m, const Types *t, int64_t i) {
  if (i < 0 || shared(m) || t->drop_value == NULL) return m;
  char *e = entry(m, t, i);
  if ((*word(e) & STATE) == EMPTIED) return m;
  *word(e) |= EMPTIED;
  t->drop_value(value_of(e, t));
  return m;
}

// The same, of the entry of `key`.
char *ds_map_emptied(char *m, const Types *t, const void *key) {
  if (live(m) == 0 || shared(m) || t->drop_value == NULL) return m;
  return ds_map_emptied_at(m, t, find(m, t, t->hash(key), key, NULL));
}

// A new array's buffer of `m`'s pairs (`what` 0), keys (1) or values (2), in order: null
// when there are none.
char *ds_map_list(char *m, const Types *t, int64_t what) {
  int64_t n = live(m);
  if (n == 0) return NULL;
  int64_t size = what == 0 ? t->pair_size : what == 1 ? t->key_size : t->value_size;
  char *out = t->alloc(n * size, n, n);
  char *at = out;
  for (int64_t i = 0; i < header(m)[1]; i++) {
    char *e = entry(m, t, i);
    if (*word(e) == GAP) continue;
    memcpy(at, what == 2 ? value_of(e, t) : key_of(e), (size_t)size);
    if (what != 2 && t->dup_key != NULL) t->dup_key(key_of(e));
    if (what != 1 && t->dup_value != NULL) t->dup_value(value_of(e, t));
    at += size;
  }
  return out;
}

// A copy of `m` that shares nothing counted with it, for a thread (`threads.rs`): its block
// copied, then each pair's key and value replaced in place by `copy_key` and `copy_value`
// (null where nothing is counted). `m` isn't given up.
char *ds_map_copy(char *m, const Types *t, void (*copy_key)(void *), void (*copy_value)(void *)) {
  if (m == NULL) return NULL;
  int64_t capacity = header(m)[2];
  int64_t bytes = (int64_t)sizeof(Table) + capacity * entry_size(t) + ((Table *)m)->slots * 4;
  char *to = t->alloc(bytes, header(m)[1], capacity);
  memcpy(to, m, (size_t)bytes);
  for (int64_t i = 0; i < header(to)[1]; i++) {
    char *e = entry(to, t, i);
    if (*word(e) == GAP) continue;
    if (copy_key != NULL) copy_key(key_of(e));
    if (copy_value != NULL) copy_value(value_of(e, t));
  }
  return to;
}

// Whether `a` and `b` have the same keys, with values that are `equal`.
int64_t ds_map_equal(char *a, char *b, const Types *t,
                     int64_t (*equal)(const void *, const void *)) {
  if (a == b) return 1;
  if (live(a) != live(b)) return 0;
  if (live(a) == 0) return 1;
  for (int64_t i = 0; i < header(a)[1]; i++) {
    char *e = entry(a, t, i);
    if (*word(e) == GAP) continue;
    int64_t j = find(b, t, *word(e), key_of(e), NULL);
    if (j < 0 || !equal(value_of(e, t), value_of(entry(b, t, j), t))) return 0;
  }
  return 1;
}

// Lets go of everything in `m`, whose last reference has gone.
void ds_map_clear(char *m, const Types *t) {
  if (t->drop_key == NULL && t->drop_value == NULL) return;
  for (int64_t i = 0; i < header(m)[1]; i++) {
    char *e = entry(m, t, i);
    if (*word(e) == GAP) continue;
    if (t->drop_value != NULL && (*word(e) & STATE) != EMPTIED) t->drop_value(value_of(e, t));
    if (t->drop_key != NULL) t->drop_key(key_of(e));
  }
}
