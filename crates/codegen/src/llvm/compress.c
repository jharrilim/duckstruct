/* The `compress` module's leaves for programs compiled through LLVM (see
 * docs/design/compress.md, and crates/codegen/src/llvm/compress.rs, the program's side).
 * Linked into a program that uses `compress`, with zlib.
 *
 * - Bytes from the program are counted blocks: a pointer to the payload, with the length 16
 *   bytes before it. They're only read, during the call.
 * - What a leaf gives is made a new block with `ds_compress_block`, which belongs to the
 *   program.
 * - A format is 0 for raw DEFLATE (RFC 1951), 1 for zlib (RFC 1950), 2 for gzip (RFC 1952).
 * - `inflate` can fail on what it's given. Then it gives empty bytes, and `failure` says why
 *   until the next `inflate`; after one that worked, it's "". `used` says how many bytes the
 *   stream took, or whether the data only ended too soon.
 * - What zlib works with while it decompresses is kept for the next `inflate` on the same thread:
 *   making it takes as long as decompressing some 200 bytes. */

#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef DS_THREADS
#include <pthread.h>
#endif

#include "zlib.h"

/* The program's side (compress.rs): a new counted block holding a copy of `data`. */
extern void *ds_compress_block(const char *data, int64_t length);

static _Thread_local char failed[160];
/* The bytes the last `inflate` read, or below 0 if it failed. */
enum { CORRUPT = -1, CUT_SHORT = -2 };
static _Thread_local int64_t used;

static int64_t length_of(const char *block) { return *(const int64_t *)(block - 16); }

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in the compress runtime\n", stderr);
    abort();
  }
  return p;
}

static int window_bits(double format) {
  switch ((int)format) {
  case 0: return -15;
  case 1: return 15;
  default: return 16 + 15;
  }
}

/* This thread's, from the first `inflate` on; and whether there has been one. */
static _Thread_local z_stream kept;
static _Thread_local int is_kept;

#ifdef DS_THREADS
/* A thread's is freed when it ends. (The main one's is the program's until that does.) */
static pthread_key_t at_end;
static pthread_once_t at_end_made = PTHREAD_ONCE_INIT;
static void end_inflating(void *s) { inflateEnd(s); }
static void make_at_end(void) {
  if (pthread_key_create(&at_end, end_inflating) != 0) must(NULL);
}
#endif

/* `kept`, ready for a stream in `format`. */
static z_stream *inflating(double format) {
  z_stream *s = &kept;
  /* (`feed` takes these for a stream's own.) */
  s->next_in = NULL;
  s->avail_in = 0;
  if (is_kept) {
    if (inflateReset2(s, window_bits(format)) != Z_OK) must(NULL);
    return s;
  }
  if (inflateInit2(s, window_bits(format)) != Z_OK) must(NULL);
  is_kept = 1;
#ifdef DS_THREADS
  pthread_once(&at_end_made, make_at_end);
  if (pthread_setspecific(at_end, s) != 0) must(NULL);
#endif
  return s;
}

/* A growing buffer of output. */
typedef struct {
  unsigned char *data;
  int64_t length, capacity;
} buffer;

/* Points `s` at the free part of `out`, after what it has written, with more room when
 * it's full. */
static void room(buffer *out, z_stream *s) {
  out->length = (int64_t)(s->next_out - out->data);
  if (out->length == out->capacity) {
    int64_t capacity = out->capacity < 4096 ? 4096 : out->capacity * 2;
    out->data = must(realloc(out->data, (size_t)capacity));
    out->capacity = capacity;
  }
  int64_t left = out->capacity - out->length;
  s->next_out = out->data + out->length;
  s->avail_out = left > UINT_MAX ? UINT_MAX : (uInt)left;
}

/* A buffer of `capacity` bytes, which `s` writes to. */
static buffer start(z_stream *s, int64_t capacity) {
  buffer out = {must(malloc((size_t)capacity)), 0, capacity};
  s->next_out = out.data;
  room(&out, s);
  return out;
}

static void *give(buffer *out, z_stream *s) {
  void *block = ds_compress_block((const char *)out->data, (int64_t)(s->next_out - out->data));
  free(out->data);
  return block;
}

/* Hands `s` the next part of the input, which starts at `*at`: zlib counts in 32 bits. */
static void feed(z_stream *s, const unsigned char *data, int64_t length, int64_t *at) {
  if (s->avail_in == 0 && *at < length) {
    int64_t left = length - *at;
    s->next_in = (unsigned char *)data + *at;
    s->avail_in = left > UINT_MAX ? UINT_MAX : (uInt)left;
    *at += s->avail_in;
  }
}

/* `data` compressed at `level`, 0 (stored) to 9 (smallest), in `format`. */
void *ds_compress_deflate(const char *data, double level, double format) {
  const unsigned char *in = (const unsigned char *)data;
  int64_t length = length_of(data), at = 0;
  z_stream s;
  memset(&s, 0, sizeof s);
  if (deflateInit2(&s, (int)level, Z_DEFLATED, window_bits(format), 8, Z_DEFAULT_STRATEGY) != Z_OK)
    must(NULL);
  buffer out = start(&s, length < (int64_t)UINT_MAX ? (int64_t)deflateBound(&s, (uLong)length) : 4096);
  for (;;) {
    feed(&s, in, length, &at);
    int rc = deflate(&s, at == length ? Z_FINISH : Z_NO_FLUSH);
    if (rc == Z_STREAM_END) break;
    if (rc != Z_OK && rc != Z_BUF_ERROR) must(NULL);
    room(&out, &s);
  }
  void *block = give(&out, &s);
  deflateEnd(&s);
  return block;
}

/* `format` and this: only the first `limit` bytes (`start_of` in the module's code). */
enum { ONLY_START = 4 };

static void *failing(buffer *out, const char *why) {
  snprintf(failed, sizeof failed, "%s", why);
  used = CORRUPT;
  free(out->data);
  return ds_compress_block("", 0);
}

/* The `length` bytes at `in` decompressed from `format`, failing past `limit` bytes when it's 0
 * or more, with room for `first` made at the start. Only the stream they start with if `one`.
 * Otherwise nothing may come after it, but a gzip file may hold more than one member, one
 * after another: they're decompressed one after another too, as `gzip -d` does. */
static void *unpack(const unsigned char *in, int64_t length, double format, double limit,
                    int64_t first, int one) {
  int64_t at = 0;
  int gzip = (int)format == 2;
  z_stream *s = inflating(format);
  failed[0] = 0;
  if (limit >= 0 && first > (int64_t)limit + 1) first = (int64_t)limit + 1;
  buffer out = start(s, first);
  for (;;) {
    feed(s, in, length, &at);
    /* (`Z_FINISH`: a stream that's done in one call needs no window kept for the next.) */
    int rc = inflate(s, Z_FINISH);
    if (rc == Z_STREAM_END) {
      int64_t after = (length - at) + s->avail_in;
      used = length - after;
      if (after == 0 || one) break;
      if (!gzip) {
        char why[80];
        snprintf(why, sizeof why, "%lld bytes come after the end of the compressed data",
                 (long long)after);
        return failing(&out, why);
      }
      inflateReset(s);
    } else if (rc == Z_NEED_DICT) {
      return failing(&out, "the data needs a preset dictionary");
    } else if (rc == Z_DATA_ERROR) {
      return failing(&out, s->msg ? s->msg : "the data is corrupt");
    } else if (rc == Z_MEM_ERROR) {
      must(NULL);
    } else if (rc == Z_BUF_ERROR && s->avail_in == 0 && at == length && s->avail_out > 0) {
      void *none = failing(&out, "the data ends before the compressed stream does");
      used = CUT_SHORT;
      return none;
    }
    if (limit >= 0 && (double)(s->next_out - out.data) > limit) {
      char why[80];
      snprintf(why, sizeof why, "it decompresses to more than %.0f bytes", limit);
      return failing(&out, why);
    }
    room(&out, s);
  }
  if (limit >= 0 && (double)(s->next_out - out.data) > limit) {
    char why[80];
    snprintf(why, sizeof why, "it decompresses to more than %.0f bytes", limit);
    return failing(&out, why);
  }
  void *block = give(&out, s);
  return block;
}

/* `data`, all of it, decompressed from `format`, to at most `limit` bytes. */
void *ds_compress_inflate(const char *data, double format, double limit) {
  int64_t length = length_of(data);
  return unpack((const unsigned char *)data, length, format, limit,
                length < 1024 ? 4096 : length * 4, 0);
}

/* The first `count` bytes of the one stream at `in`, or all of it if it has fewer. Once there are that many, nothing after
 * them is looked at: not whether it's damaged, nor the check at its end. */
static void *unpack_start(const unsigned char *in, int64_t length, double format, int64_t count) {
  int64_t at = 0;
  z_stream *s = inflating(format);
  failed[0] = 0;
  used = 0;
  if (count <= 0) return ds_compress_block("", 0);
  buffer out = start(s, count < 1048576 ? count : 1048576);
  for (;;) {
    feed(s, in, length, &at);
    int rc = inflate(s, Z_NO_FLUSH);
    int64_t written = (int64_t)(s->next_out - out.data);
    if (written >= count) {
      s->next_out = out.data + count;
      break;
    }
    if (rc == Z_STREAM_END) break;
    if (rc == Z_NEED_DICT) return failing(&out, "the data needs a preset dictionary");
    if (rc == Z_DATA_ERROR) return failing(&out, s->msg ? s->msg : "the data is corrupt");
    if (rc == Z_MEM_ERROR) must(NULL);
    if (s->avail_in == 0 && at == length && s->avail_out > 0) {
      void *none = failing(&out, "the data ends before the compressed stream does");
      used = CUT_SHORT;
      return none;
    }
    room(&out, s);
  }
  return give(&out, s);
}

/* The stream that starts at `from` in `data`, whatever comes after it. How much does says
 * nothing of how large the stream is, so the room made for it goes by `limit`, which may say
 * exactly, but no more than a MiB of it at first: it may be read from a damaged file. */
void *ds_compress_inflate_at(const char *data, double from, double format, double limit) {
  int64_t length = length_of(data);
  int64_t at = from < (double)length ? (int64_t)from : length;
  if (format >= ONLY_START)
    return unpack_start((const unsigned char *)data + at, length - at, format - ONLY_START, (int64_t)limit);
  int64_t first = limit < 0 ? 4096 : limit < 1048576 ? (int64_t)limit + 1 : 1048576;
  return unpack((const unsigned char *)data + at, length - at, format, limit, first, 1);
}

/* How many bytes the stream the last `inflate` read took, or if it failed, -1, or -2 when
 * that's because the data ended first. */
double ds_compress_used(void) { return (double)used; }

/* Why the last `inflate` failed, or "" when it didn't. */
void *ds_compress_failure(void) { return ds_compress_block(failed, (int64_t)strlen(failed)); }

/* The CRC-32 of `data`, as gzip and zip check it. */
double ds_compress_crc32(const char *data) {
  const unsigned char *in = (const unsigned char *)data;
  int64_t length = length_of(data), at = 0;
  uLong crc = crc32(0L, Z_NULL, 0);
  while (at < length) {
    int64_t n = length - at > UINT_MAX ? UINT_MAX : length - at;
    crc = crc32(crc, in + at, (uInt)n);
    at += n;
  }
  return (double)crc;
}

/* The Adler-32 of `data`, as zlib checks it. */
double ds_compress_adler32(const char *data) {
  const unsigned char *in = (const unsigned char *)data;
  int64_t length = length_of(data), at = 0;
  uLong adler = adler32(0L, Z_NULL, 0);
  while (at < length) {
    int64_t n = length - at > UINT_MAX ? UINT_MAX : length - at;
    adler = adler32(adler, in + at, (uInt)n);
    at += n;
  }
  return (double)adler;
}
