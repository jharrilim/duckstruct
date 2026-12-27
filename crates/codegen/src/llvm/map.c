// Duckstruct's maps (docs/design/map.md), linked into a program that uses them. `maps.rs`
// is the program's side: it calls these with a `Types` for each kind of map. An optimized
// program does the commonest itself (`map_paths.rs`), knowing how a map is laid out as here.
//
// A map is a counted block, as an array's buffer is: a pointer to the payload, after the
// header `{ count, added, capacity }`. `[:]` is null. The payload is
//
//   Table            how many keys there are, how many buckets, and which value is let go of
//   pairs            one for each bucket, some unused: a key and its value
//   uint8_t tags[]   one for each bucket, then the first `GROUP` again (over and over, if there
//                    are fewer), so that `GROUP` can be read from any
//   Added order[]    `capacity` of them, the first `added` used: the bucket of each key, in the
//                    order they were added
//
// A bucket's tag has 7 bits of its key's hash. A key is looked for among `GROUP` tags at a time,
// from the bucket that the hash's low bits say, so what's read is mostly some tags and then the
// pair (docs/design/map-layout.md). The order is only read to go through a map or rebuild it.
//
// A removed key's bucket isn't used again until the map is rebuilt, when it next runs out of
// room. So no bucket is in the order twice, and those of removed keys are known by their tags.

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
#if defined(__SSE2__) && !defined(DS_MAP_WORDS)
#include <emmintrin.h>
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
  // The same for an array.
  char *(*alloc_array)(int64_t, int64_t, int64_t);
  void (*free)(void *block);
} Types;

typedef struct {
  int64_t live, buckets;
  // The bucket whose value `ds_map_emptied` let go of and that hasn't been set since, or -1.
  // There's never a second: only what's given the map next can, and that's what sets it.
  int64_t emptied;
} Table;

// The bucket of a key, and the low bits of its hash: with its tag, all that's needed to put it
// in another table. So that needs neither the key nor hashing it.
typedef struct {
  uint32_t bucket, hash;
} Added;

// A map starts with few buckets, as many never have more than a key or two and are then two cache
// lines. Its next table has 16 or more: 8 would be soon outgrown, and moving is most of what
// building a small map takes (docs/design/map-layout.md).
enum { HEADER = 24, GROUP = 16, FEW_BUCKETS = 4, BUCKETS = 16 };
// The tags of a bucket that has no key: never used since the map was built, or its key removed.
// A key's are less than either.
enum { EMPTY = 0xff, REMOVED = 0x80 };
// How far ahead pairs are asked for when going through them in order, which is any order in memory.
enum { AHEAD = 12 };

static int64_t *header(char *m) { return (int64_t *)(m - HEADER); }
static Table *table(char *m) { return (Table *)m; }
static char *key_at(char *m, const Types *t, int64_t b) {
  return m + sizeof(Table) + b * t->pair_size;
}
static char *value_at(char *m, const Types *t, int64_t b) { return key_at(m, t, b) + t->value_at; }
static uint8_t *tags_of(char *m, const Types *t) {
  return (uint8_t *)key_at(m, t, table(m)->buckets);
}
static Added *order_of(char *m, const Types *t) {
  return (Added *)(tags_of(m, t) + table(m)->buckets + GROUP);
}
// How many of `buckets` can have a key: 7 of 8, or all but one of the fewest.
static int64_t usable(int64_t buckets) {
  return buckets == FEW_BUCKETS ? buckets - 1 : buckets / 8 * 7;
}
static int64_t bytes_for(const Types *t, int64_t buckets, int64_t capacity) {
  return (int64_t)sizeof(Table) + buckets * (t->pair_size + 1) + GROUP +
         capacity * (int64_t)sizeof(Added);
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

static uint64_t four_bytes(const unsigned char *p) {
  return p[0] | (uint64_t)p[1] << 8 | (uint64_t)p[2] << 16 | (uint64_t)p[3] << 24;
}

// The `n` bytes at `p`, fewer than 8, the first lowest. Read as two that may overlap, not in a loop: how
// many there are changes from key to key, so how often one goes round can't be guessed.
static uint64_t last_bytes(const unsigned char *p, uint64_t n) {
  if (n >= 4) return four_bytes(p) | four_bytes(p + n - 4) << (8 * (n - 4));
  if (n == 0) return 0;
  uint64_t half = n / 2;
  return p[0] | (uint64_t)p[half] << (8 * half) | (uint64_t)p[n - 1] << (8 * (n - 1));
}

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
  w |= last_bytes(p, left);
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

static int64_t live(char *m) { return m == NULL ? 0 : table(m)->live; }

// Which of the `GROUP` tags from `tags` on are `tag`, a bit for each.
#if defined(__SSE2__) && !defined(DS_MAP_WORDS)
static uint32_t alike(const uint8_t *tags, uint8_t tag) {
  __m128i group = _mm_loadu_si128((const __m128i *)tags);
  return (uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(group, _mm_set1_epi8((char)tag)));
}
#else
// (Eight at a time: a byte that's the same is 0 in `x`, and only that has no bit set in
// `(x & low) + low | x`. Each one's high bit then goes to a byte of its own.)
static uint32_t alike_8(const uint8_t *tags, uint8_t tag) {
  const uint64_t low = 0x7f7f7f7f7f7f7f7fu;
  uint64_t x;
  memcpy(&x, tags, 8);
#if __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
  x = __builtin_bswap64(x);
#endif
  x ^= 0x0101010101010101u * tag;
  x = ~(((x & low) + low) | x | low);
  return (uint32_t)(((x >> 7) * 0x0102040810204080u) >> 56);
}
static uint32_t alike(const uint8_t *tags, uint8_t tag) {
  return alike_8(tags, tag) | alike_8(tags + 8, tag) << 8;
}
#endif

static uint8_t tag_of(uint64_t hash) { return (uint8_t)(hash >> 57); }

static void set_tag(char *m, const Types *t, int64_t b, uint8_t tag) {
  uint8_t *tags = tags_of(m, t);
  int64_t buckets = table(m)->buckets;
  if (buckets == FEW_BUCKETS) {
    for (int i = 0; i <= GROUP / FEW_BUCKETS; i++) tags[b + i * FEW_BUCKETS] = tag;
    return;
  }
  // The first `GROUP` are after the last too. For any other, this is the same tag again: whether it's
  // one of the first can't be guessed, so there's no branch.
  tags[b] = tag;
  tags[((b - GROUP) & (buckets - 1)) + GROUP] = tag;
}

// Which bucket has `key`, or -1. (There's always an empty one, as not all can be used.)
static int64_t find(char *m, const Types *t, uint64_t hash, const void *key) {
  if (m == NULL) return -1;
  uint8_t *tags = tags_of(m, t);
  uint64_t mask = (uint64_t)table(m)->buckets - 1;
  for (uint64_t from = hash & mask;; from = (from + GROUP) & mask) {
    for (uint32_t same = alike(tags + from, tag_of(hash)); same != 0; same &= same - 1) {
      int64_t b = (int64_t)((from + (uint64_t)__builtin_ctz(same)) & mask);
      if (t->same_key(key_at(m, t, b), key)) return b;
    }
    if (alike(tags + from, EMPTY) != 0) return -1;
  }
}

// The bucket for a key that isn't in `m`, which has room, now with its tag.
static int64_t place(char *m, const Types *t, uint64_t hash) {
  uint8_t *tags = tags_of(m, t);
  uint64_t mask = (uint64_t)table(m)->buckets - 1;
  uint64_t from = hash & mask;
  uint32_t empty;
  while ((empty = alike(tags + from, EMPTY)) == 0) from = (from + GROUP) & mask;
  int64_t b = (int64_t)((from + (uint64_t)__builtin_ctz(empty)) & mask);
  set_tag(m, t, b, tag_of(hash));
  return b;
}

// Counts everything in `m` once more.
static void dup_all(char *m, const Types *t) {
  if (t->dup_key == NULL && t->dup_value == NULL) return;
  uint8_t *tags = tags_of(m, t);
  for (int64_t b = 0; b < table(m)->buckets; b++) {
    if (tags[b] >= REMOVED) continue;
    if (t->dup_key != NULL) t->dup_key(key_at(m, t, b));
    if (t->dup_value != NULL) t->dup_value(value_at(m, t, b));
  }
}

// `m`'s block copied, with all that's in it at the same places, and nothing counted.
static char *copied(char *m, const Types *t) {
  int64_t bytes = bytes_for(t, table(m)->buckets, header(m)[2]);
  char *to = t->alloc(bytes, header(m)[1], header(m)[2]);
  memcpy(to, m, (size_t)bytes);
  return to;
}

// Lets go of everything in `m`, whose last reference has gone.
void ds_map_clear(char *m, const Types *t) {
  if (t->drop_key == NULL && t->drop_value == NULL) return;
  uint8_t *tags = tags_of(m, t);
  for (int64_t b = 0; b < table(m)->buckets; b++) {
    if (tags[b] >= REMOVED) continue;
    if (t->drop_value != NULL && table(m)->emptied != b) t->drop_value(value_at(m, t, b));
    if (t->drop_key != NULL) t->drop_key(key_at(m, t, b));
  }
}

// Whether nothing else holds `m`; and letting go of one that others hold, which gives whether that
// was the last hold after all. Threads share maps (docs/design/sharing.md), so in a program that
// has them another may have let go of it meanwhile. (`rc.rs` says why these are enough.)
#ifdef DS_THREADS
static int unique(char *m) { return __atomic_load_n(header(m), __ATOMIC_ACQUIRE) == 1; }
static int given_up(char *m) { return __atomic_sub_fetch(header(m), 1, __ATOMIC_ACQ_REL) == 0; }
#else
static int unique(char *m) { return header(m)[0] == 1; }
static int given_up(char *m) { return --header(m)[0] == 0; }
#endif

// `m` as something only the caller holds: a copy, if others hold it too. Takes `m`.
static char *own(char *m, const Types *t) {
  if (m == NULL || unique(m)) return m;
  char *to = copied(m, t);
  dup_all(to, t);
  if (given_up(m)) {
    ds_map_clear(m, t);
    t->free(header(m));
  }
  return to;
}

// `m`, which nothing else holds, in a new block with room for `room` keys in all, those
// removed being left out. Takes `m`.
static char *rebuilt(char *m, const Types *t, int64_t room) {
  int64_t buckets = room <= usable(FEW_BUCKETS) ? FEW_BUCKETS : BUCKETS;
  while (usable(buckets) < room) buckets *= 2;
  if (buckets > (int64_t)1 << 31) {
    fputs("a map can't hold this many keys\n", stderr);
    _exit(1);
  }
  int64_t capacity = usable(buckets);
  char *to = t->alloc(bytes_for(t, buckets, capacity), 0, capacity);
  *table(to) = (Table){.live = live(m), .buckets = buckets, .emptied = -1};
  memset(tags_of(to, t), EMPTY, (size_t)buckets + GROUP);
  if (m == NULL) return to;
  uint8_t *tags = tags_of(m, t);
  Added *from = order_of(m, t), *order = order_of(to, t);
  int64_t n = 0, added = header(m)[1];
  for (int64_t i = 0; i < added; i++) {
    if (i + AHEAD < added) {
      __builtin_prefetch(key_at(m, t, from[i + AHEAD].bucket));
      __builtin_prefetch(key_at(to, t, from[i + AHEAD].hash & (buckets - 1)), 1);
    }
    uint32_t b = from[i].bucket, hash = from[i].hash;
    if (tags[b] == REMOVED) continue;
    int64_t at = place(to, t, (uint64_t)tags[b] << 57 | hash);
    memcpy(key_at(to, t, at), key_at(m, t, b), (size_t)t->pair_size);
    order[n++] = (Added){(uint32_t)at, hash};
  }
  header(to)[1] = n;
  t->free(header(m));
  return to;
}

int64_t ds_map_length(char *m) { return live(m); }

int64_t ds_map_find(char *m, const Types *t, const void *key) {
  return live(m) == 0 ? -1 : find(m, t, t->hash(key), key);
}

// The same, with the key's hash given.
int64_t ds_map_find_hashed(char *m, const Types *t, const void *key, uint64_t hash) {
  return live(m) == 0 ? -1 : find(m, t, hash, key);
}

// The value in bucket `b`.
void *ds_map_value(char *m, const Types *t, int64_t b) { return value_at(m, t, b); }

// `m`, which nothing else holds, with `value` at `key`, which is in bucket `b` (-1 if it isn't
// there). Takes all three.
static char *put(char *m, const Types *t, const void *key, const void *value, uint64_t hash,
                 int64_t b) {
  if (b >= 0) {
    if (t->drop_key != NULL) t->drop_key(key);
    if (t->drop_value != NULL && table(m)->emptied != b) t->drop_value(value_at(m, t, b));
    table(m)->emptied = -1;
    memcpy(value_at(m, t, b), value, (size_t)t->value_size);
    return m;
  }
  if (m == NULL || header(m)[1] == header(m)[2]) {
    // Full: twice the room, unless leaving out the removed ones makes enough.
    int64_t n = live(m);
    int64_t capacity = m == NULL ? 0 : header(m)[2];
    m = rebuilt(m, t, n + n / 2 < capacity ? capacity : capacity + 1);
  }
  b = place(m, t, hash);
  order_of(m, t)[header(m)[1]++] = (Added){(uint32_t)b, (uint32_t)hash};
  table(m)->live++;
  memcpy(key_at(m, t, b), key, (size_t)t->key_size);
  memcpy(value_at(m, t, b), value, (size_t)t->value_size);
  return m;
}

// `m` with `value` at `key`. Takes all three.
char *ds_map_set(char *m, const Types *t, const void *key, const void *value) {
  uint64_t hash = t->hash(key);
  m = own(m, t);
  return put(m, t, key, value, hash, find(m, t, hash, key));
}

// The same, with the key's hash, and where it was found in `m`, or -1. (It's there in a copy
// of `m` too.)
char *ds_map_set_at(char *m, const Types *t, const void *key, const void *value, uint64_t hash,
                    int64_t b) {
  return put(own(m, t), t, key, value, hash, b);
}

// `m` without `key`, which is only read. Takes `m`.
char *ds_map_remove(char *m, const Types *t, const void *key) {
  int64_t b = ds_map_find(m, t, key);
  if (b < 0) return m;
  m = own(m, t);
  set_tag(m, t, b, REMOVED);
  table(m)->live--;
  // (`key` may be the map's own, held by what gave it.)
  if (t->drop_value != NULL) t->drop_value(value_at(m, t, b));
  if (t->drop_key != NULL) t->drop_key(key_at(m, t, b));
  return m;
}

// `m` without its hold on the value in bucket `b` (none if it's -1), which is set before
// anything looks at it. Takes `m`. Where others hold `m`, the value is theirs too, so nothing
// changes.
char *ds_map_emptied_at(char *m, const Types *t, int64_t b) {
  if (b < 0 || !unique(m) || t->drop_value == NULL || table(m)->emptied == b) return m;
  table(m)->emptied = b;
  t->drop_value(value_at(m, t, b));
  return m;
}

// The same, of the value of `key`.
char *ds_map_emptied(char *m, const Types *t, const void *key) {
  return ds_map_emptied_at(m, t, ds_map_find(m, t, key));
}

// A new array's buffer of `m`'s pairs (`what` 0), keys (1) or values (2), in order: null
// when there are none. Takes `m`, but not for its keys: if nothing else holds it, what it has moves to
// the array, and is held no more than it was.
char *ds_map_list(char *m, const Types *t, int64_t what) {
  if (m == NULL) return NULL;
  int64_t n = live(m);
  int moves = what != 1 && n > 0 && unique(m);
  int64_t size = what == 0 ? t->pair_size : what == 1 ? t->key_size : t->value_size;
  char *out = n == 0 ? NULL : t->alloc_array(n * size, n, n);
  char *at = out;
  uint8_t *tags = tags_of(m, t);
  Added *order = order_of(m, t);
  int64_t added = header(m)[1];
  for (int64_t i = 0; i < added; i++) {
    if (i + AHEAD < added) __builtin_prefetch(key_at(m, t, order[i + AHEAD].bucket));
    int64_t b = order[i].bucket;
    if (tags[b] == REMOVED) continue;
    memcpy(at, what == 2 ? value_at(m, t, b) : key_at(m, t, b), (size_t)size);
    at += size;
    if (moves) {
      if (what == 2 && t->drop_key != NULL) t->drop_key(key_at(m, t, b));
      continue;
    }
    if (what != 2 && t->dup_key != NULL) t->dup_key(key_at(m, t, b));
    if (what != 1 && t->dup_value != NULL) t->dup_value(value_at(m, t, b));
  }
  if (moves) {
    t->free(header(m));
  } else if (what != 1 && given_up(m)) {
    ds_map_clear(m, t);
    t->free(header(m));
  }
  return out;
}

// Whether `a` and `b` have the same keys, with values that are `equal`.
int64_t ds_map_equal(char *a, char *b, const Types *t,
                     int64_t (*equal)(const void *, const void *)) {
  if (a == b) return 1;
  if (live(a) != live(b)) return 0;
  if (live(a) == 0) return 1;
  uint8_t *tags = tags_of(a, t);
  Added *order = order_of(a, t);
  for (int64_t n = 0; n < header(a)[1]; n++) {
    int64_t i = order[n].bucket;
    if (tags[i] == REMOVED) continue;
    int64_t j = find(b, t, (uint64_t)tags[i] << 57 | order[n].hash, key_at(a, t, i));
    if (j < 0 || !equal(value_at(a, t, i), value_at(b, t, j))) return 0;
  }
  return 1;
}
