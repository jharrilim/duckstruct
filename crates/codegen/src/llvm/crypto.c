/* The `crypto` module's leaves for programs compiled through LLVM (see
 * docs/design/crypto.md, and crates/codegen/src/llvm/crypto.rs, the program's side). Linked
 * into a program that uses `crypto`, with Mbed TLS.
 *
 * - Bytes from the program are counted blocks: a pointer to the payload, with the length 16
 *   bytes before it. They're only read, during the call.
 * - A digest or HMAC is made a new block with `ds_crypto_block`, which belongs to the
 *   program. Mbed TLS can't fail on these inputs; if it did, the bytes would be empty. */

#include <stdatomic.h>
#include <stdint.h>
#include <string.h>

#include "mbedtls/constant_time.h"
#include "mbedtls/md.h"
#include "mbedtls/platform_util.h"
#include "psa/crypto.h"

/* The program's side (crypto.rs): a new counted block holding a copy of `data`. */
extern void *ds_crypto_block(const char *data, int64_t length);

static int64_t length_of(const char *block) { return *(const int64_t *)(block - 16); }

/* Mbed TLS's hashes may go through PSA, which must be started once: by whichever thread
 * hashes first (the `thread` module's can), any other waiting for it. */
static atomic_int psa_state; /* 0 not started, 1 starting, 2 started */

static void ready(void) {
  if (atomic_load_explicit(&psa_state, memory_order_acquire) == 2) return;
  int expected = 0;
  if (!atomic_compare_exchange_strong(&psa_state, &expected, 1)) {
    while (atomic_load_explicit(&psa_state, memory_order_acquire) != 2) {
    }
    return;
  }
  psa_crypto_init();
  atomic_store_explicit(&psa_state, 2, memory_order_release);
}

static void *digest(mbedtls_md_type_t type, const char *data) {
  unsigned char out[MBEDTLS_MD_MAX_SIZE];
  const mbedtls_md_info_t *info = mbedtls_md_info_from_type(type);
  ready();
  if (!info || mbedtls_md(info, (const unsigned char *)data, (size_t)length_of(data), out) != 0)
    return ds_crypto_block("", 0);
  return ds_crypto_block((const char *)out, mbedtls_md_get_size(info));
}

/* `data` hashed in two parts, `a` then `b`, into `out`: 0, or Mbed TLS's failure. */
static int hash2(const mbedtls_md_info_t *info, const unsigned char *a, size_t a_len,
                 const unsigned char *b, size_t b_len, unsigned char *out) {
  mbedtls_md_context_t ctx;
  mbedtls_md_init(&ctx);
  int rc = mbedtls_md_setup(&ctx, info, 0);
  if (rc == 0) rc = mbedtls_md_starts(&ctx);
  if (rc == 0) rc = mbedtls_md_update(&ctx, a, a_len);
  if (rc == 0) rc = mbedtls_md_update(&ctx, b, b_len);
  if (rc == 0) rc = mbedtls_md_finish(&ctx, out);
  mbedtls_md_free(&ctx);
  return rc;
}

/* RFC 2104: H((K ^ opad) || H((K ^ ipad) || data)), K the key padded with zeros to the
 * hash's block, or hashed first when it's longer. (Mbed TLS's own HMAC isn't in its public
 * interface any more.) */
static void *hmac(mbedtls_md_type_t type, const char *key, const char *data) {
  const mbedtls_md_info_t *info = mbedtls_md_info_from_type(type);
  size_t size = info ? mbedtls_md_get_size(info) : 0;
  size_t block = size > 32 ? 128 : 64;
  unsigned char k[128] = {0}, pad[128], inner[MBEDTLS_MD_MAX_SIZE], out[MBEDTLS_MD_MAX_SIZE];
  size_t key_len = (size_t)length_of(key);
  ready();
  if (!info) return ds_crypto_block("", 0);
  if (key_len > block) {
    if (mbedtls_md(info, (const unsigned char *)key, key_len, k) != 0)
      return ds_crypto_block("", 0);
  } else {
    memcpy(k, key, key_len);
  }
  for (size_t i = 0; i < block; i++) pad[i] = k[i] ^ 0x36;
  if (hash2(info, pad, block, (const unsigned char *)data, (size_t)length_of(data), inner) != 0)
    return ds_crypto_block("", 0);
  for (size_t i = 0; i < block; i++) pad[i] = k[i] ^ 0x5c;
  if (hash2(info, pad, block, inner, size, out) != 0) return ds_crypto_block("", 0);
  return ds_crypto_block((const char *)out, size);
}

void *ds_crypto_sha256(const char *data) { return digest(MBEDTLS_MD_SHA256, data); }
void *ds_crypto_sha512(const char *data) { return digest(MBEDTLS_MD_SHA512, data); }

void *ds_crypto_hmac_sha256(const char *key, const char *data) {
  return hmac(MBEDTLS_MD_SHA256, key, data);
}

void *ds_crypto_hmac_sha512(const char *key, const char *data) {
  return hmac(MBEDTLS_MD_SHA512, key, data);
}

/* 1 when `a` and `b` hold the same bytes, else 0. Every byte is looked at whatever they
 * hold, so how long it takes says only how long they are. */
double ds_crypto_equal(const char *a, const char *b) {
  int64_t n = length_of(a);
  if (n != length_of(b)) return 0;
  return mbedtls_ct_memcmp(a, b, (size_t)n) == 0 ? 1 : 0;
}

#ifdef DS_CRYPTO
/* Password hashing (`__crypto_kdf`), which is slow on purpose: PBKDF2-HMAC-SHA256 (RFC 8018)
 * and scrypt (RFC 7914). In a program compiled with `DS_CRYPTO`, which `net.c` is too.
 *
 * - Each call is a job for a helper thread of our own, so the program's main thread keeps
 *   answering while a password is hashed, and file jobs (`files.c`) don't wait behind one.
 *   A job is given its task, which `net.c` was told of (`ds_net_hold`); the thread does the
 *   work, puts the job on the done list, and writes a byte to a pipe that `ds_net_wait`
 *   watches. Then `ds_crypto_done` hands each result to `net.c` (`ds_net_end_with_data`), on
 *   the main thread.
 * - A job's task can be given up on (`ds_crypto_drop`, for `within`): it fails then, and the
 *   job, which can't be stopped, is forgotten when it's done.
 * - What a job gives is `net.c`'s: whether it worked and the bytes, or, if it didn't, why
 *   (`ENOMEM`: scrypt's memory couldn't be had). The module's code checks the parameters
 *   before. */

#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>

void ds_net_hold(void);
void ds_net_end_with_data(void *task, int ok, double n, const char *data, int64_t len,
                          const char *text);

enum { PBKDF2_SHA256 = 0, SCRYPT = 1 };

/* HMAC-SHA-256 under one key, its two padded keys hashed once: each use clones those. */
typedef struct {
  const mbedtls_md_info_t *info;
  mbedtls_md_context_t inner, outer, work;
} prf;

static int prf_setup(prf *f, const unsigned char *key, size_t key_len) {
  unsigned char k[64] = {0}, pad[64];
  f->info = mbedtls_md_info_from_type(MBEDTLS_MD_SHA256);
  mbedtls_md_init(&f->inner);
  mbedtls_md_init(&f->outer);
  mbedtls_md_init(&f->work);
  if (!f->info) return -1;
  if (key_len > 64) {
    if (mbedtls_md(f->info, key, key_len, k) != 0) return -1;
  } else if (key_len) {
    memcpy(k, key, key_len);
  }
  int rc = mbedtls_md_setup(&f->inner, f->info, 0);
  if (rc == 0) rc = mbedtls_md_setup(&f->outer, f->info, 0);
  if (rc == 0) rc = mbedtls_md_setup(&f->work, f->info, 0);
  for (int i = 0; i < 64; i++) pad[i] = k[i] ^ 0x36;
  if (rc == 0) rc = mbedtls_md_starts(&f->inner);
  if (rc == 0) rc = mbedtls_md_update(&f->inner, pad, 64);
  for (int i = 0; i < 64; i++) pad[i] = k[i] ^ 0x5c;
  if (rc == 0) rc = mbedtls_md_starts(&f->outer);
  if (rc == 0) rc = mbedtls_md_update(&f->outer, pad, 64);
  return rc;
}

static void prf_free(prf *f) {
  mbedtls_md_free(&f->inner);
  mbedtls_md_free(&f->outer);
  mbedtls_md_free(&f->work);
}

/* HMAC of `a` then `b` (which may be empty) into `out`, 32 bytes. */
static int prf_mac(prf *f, const unsigned char *a, size_t a_len, const unsigned char *b,
                   size_t b_len, unsigned char *out) {
  unsigned char inner[32];
  int rc = mbedtls_md_clone(&f->work, &f->inner);
  if (rc == 0) rc = mbedtls_md_update(&f->work, a, a_len);
  if (rc == 0 && b_len) rc = mbedtls_md_update(&f->work, b, b_len);
  if (rc == 0) rc = mbedtls_md_finish(&f->work, inner);
  if (rc == 0) rc = mbedtls_md_clone(&f->work, &f->outer);
  if (rc == 0) rc = mbedtls_md_update(&f->work, inner, 32);
  if (rc == 0) rc = mbedtls_md_finish(&f->work, out);
  return rc;
}

/* PBKDF2-HMAC-SHA256: `len` bytes into `out`. Each 32 bytes are block `i` (from 1): U1 =
 * HMAC(P, S || i), each next U the HMAC of the one before, all XORed together. */
static int pbkdf2(const unsigned char *password, size_t password_len, const unsigned char *salt,
                  size_t salt_len, uint64_t iterations, unsigned char *out, size_t len) {
  prf f;
  int rc = prf_setup(&f, password, password_len);
  for (uint32_t block = 1; rc == 0 && len > 0; block++) {
    unsigned char count[4] = {(unsigned char)(block >> 24), (unsigned char)(block >> 16),
                              (unsigned char)(block >> 8), (unsigned char)block};
    unsigned char u[32], t[32];
    rc = prf_mac(&f, salt, salt_len, count, 4, u);
    memcpy(t, u, 32);
    for (uint64_t k = 1; rc == 0 && k < iterations; k++) {
      rc = prf_mac(&f, u, 32, NULL, 0, u);
      for (int i = 0; i < 32; i++) t[i] ^= u[i];
    }
    size_t take = len < 32 ? len : 32;
    memcpy(out, t, take);
    out += take;
    len -= take;
  }
  prf_free(&f);
  return rc;
}

/* scrypt's parts, on 32-bit words read little-endian. */
#define ROTL(x, n) (((x) << (n)) | ((x) >> (32 - (n))))

/* Salsa20/8's core on `b`, 16 words, in place. */
static void salsa8(uint32_t b[16]) {
  uint32_t x[16];
  memcpy(x, b, sizeof x);
  for (int i = 0; i < 8; i += 2) {
    x[4] ^= ROTL(x[0] + x[12], 7);   x[8] ^= ROTL(x[4] + x[0], 9);
    x[12] ^= ROTL(x[8] + x[4], 13);  x[0] ^= ROTL(x[12] + x[8], 18);
    x[9] ^= ROTL(x[5] + x[1], 7);    x[13] ^= ROTL(x[9] + x[5], 9);
    x[1] ^= ROTL(x[13] + x[9], 13);  x[5] ^= ROTL(x[1] + x[13], 18);
    x[14] ^= ROTL(x[10] + x[6], 7);  x[2] ^= ROTL(x[14] + x[10], 9);
    x[6] ^= ROTL(x[2] + x[14], 13);  x[10] ^= ROTL(x[6] + x[2], 18);
    x[3] ^= ROTL(x[15] + x[11], 7);  x[7] ^= ROTL(x[3] + x[15], 9);
    x[11] ^= ROTL(x[7] + x[3], 13);  x[15] ^= ROTL(x[11] + x[7], 18);
    x[1] ^= ROTL(x[0] + x[3], 7);    x[2] ^= ROTL(x[1] + x[0], 9);
    x[3] ^= ROTL(x[2] + x[1], 13);   x[0] ^= ROTL(x[3] + x[2], 18);
    x[6] ^= ROTL(x[5] + x[4], 7);    x[7] ^= ROTL(x[6] + x[5], 9);
    x[4] ^= ROTL(x[7] + x[6], 13);   x[5] ^= ROTL(x[4] + x[7], 18);
    x[11] ^= ROTL(x[10] + x[9], 7);  x[8] ^= ROTL(x[11] + x[10], 9);
    x[9] ^= ROTL(x[8] + x[11], 13);  x[10] ^= ROTL(x[9] + x[8], 18);
    x[12] ^= ROTL(x[15] + x[14], 7); x[13] ^= ROTL(x[12] + x[15], 9);
    x[14] ^= ROTL(x[13] + x[12], 13); x[15] ^= ROTL(x[14] + x[13], 18);
  }
  for (int i = 0; i < 16; i++) b[i] += x[i];
}

/* BlockMix: `b`'s 2r 64-byte blocks mixed into `y`, the even ones first, then the odd. */
static void block_mix(const uint32_t *b, uint32_t *y, size_t r) {
  uint32_t x[16];
  memcpy(x, b + (2 * r - 1) * 16, sizeof x);
  for (size_t i = 0; i < 2 * r; i++) {
    for (int k = 0; k < 16; k++) x[k] ^= b[i * 16 + k];
    salsa8(x);
    memcpy(y + ((i % 2) * r + i / 2) * 16, x, sizeof x);
  }
}

/* ROMix on `b`, 32r words, with `v`, N times that, and `t`, 32r more: in place. */
static void ro_mix(uint32_t *b, size_t r, uint64_t n, uint32_t *v, uint32_t *t) {
  size_t words = 32 * r;
  for (uint64_t i = 0; i < n; i++) {
    memcpy(v + i * words, b, words * 4);
    block_mix(v + i * words, b, r);
  }
  for (uint64_t i = 0; i < n; i++) {
    /* Integerify: the last block's first word (N is at most 2^31). */
    uint64_t j = b[(2 * r - 1) * 16] & (n - 1);
    for (size_t k = 0; k < words; k++) t[k] = b[k] ^ v[j * words + k];
    block_mix(t, b, r);
  }
}

/* scrypt: `len` bytes into `out`, or -1 when its memory can't be had. */
static int scrypt(const unsigned char *password, size_t password_len, const unsigned char *salt,
                  size_t salt_len, int log_n, size_t r, size_t p, unsigned char *out,
                  size_t len) {
  uint64_t n = (uint64_t)1 << log_n;
  size_t words = 32 * r;
  unsigned char *bytes = malloc(p * words * 4);
  uint32_t *b = malloc(p * words * 4);
  uint32_t *t = malloc(words * 4);
  uint32_t *v = n <= SIZE_MAX / (words * 4) ? malloc((size_t)n * words * 4) : NULL;
  int rc = -1;
  if (bytes && b && t && v &&
      pbkdf2(password, password_len, salt, salt_len, 1, bytes, p * words * 4) == 0) {
    for (size_t i = 0; i < p * words; i++)
      b[i] = (uint32_t)bytes[i * 4] | (uint32_t)bytes[i * 4 + 1] << 8 |
             (uint32_t)bytes[i * 4 + 2] << 16 | (uint32_t)bytes[i * 4 + 3] << 24;
    for (size_t i = 0; i < p; i++) ro_mix(b + i * words, r, n, v, t);
    for (size_t i = 0; i < p * words; i++) {
      bytes[i * 4] = (unsigned char)b[i];
      bytes[i * 4 + 1] = (unsigned char)(b[i] >> 8);
      bytes[i * 4 + 2] = (unsigned char)(b[i] >> 16);
      bytes[i * 4 + 3] = (unsigned char)(b[i] >> 24);
    }
    rc = pbkdf2(password, password_len, bytes, p * words * 4, 1, out, len);
  }
  free(bytes);
  free(b);
  free(t);
  free(v);
  return rc;
}

typedef struct job {
  struct job *next;
  void *task; /* NULL once given up on */
  int what;
  unsigned char *password, *salt, *out;
  size_t password_len, salt_len, len;
  double a, b, c;
  int ok;
} job;

static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t work = PTHREAD_COND_INITIALIZER;
static job *work_head, *work_tail, *done_head, *running;
static int64_t outstanding;
static int started;
static int done_pipe[2] = {-1, -1};

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory\n", stderr);
    abort();
  }
  return p;
}

static unsigned char *copy_block(const char *block, size_t *len) {
  size_t n = (size_t)length_of(block);
  unsigned char *c = must(malloc(n ? n : 1));
  memcpy(c, block, n);
  *len = n;
  return c;
}

static void run(job *j) {
  j->out = must(malloc(j->len ? j->len : 1));
  int rc = j->what == PBKDF2_SHA256
               ? pbkdf2(j->password, j->password_len, j->salt, j->salt_len, (uint64_t)j->a,
                        j->out, j->len)
               : scrypt(j->password, j->password_len, j->salt, j->salt_len, (int)j->a,
                        (size_t)j->b, (size_t)j->c, j->out, j->len);
  j->ok = rc == 0;
}

static void *worker(void *unused) {
  (void)unused;
  for (;;) {
    pthread_mutex_lock(&mutex);
    while (!work_head) pthread_cond_wait(&work, &mutex);
    job *j = work_head;
    work_head = j->next;
    if (!work_head) work_tail = NULL;
    running = j;
    pthread_mutex_unlock(&mutex);
    run(j);
    pthread_mutex_lock(&mutex);
    running = NULL;
    j->next = done_head;
    done_head = j;
    pthread_mutex_unlock(&mutex);
    char byte = 0;
    while (write(done_pipe[1], &byte, 1) < 0 && errno == EINTR) {
    }
  }
  return NULL;
}

static void start(void) {
  if (started) return;
  if (pipe(done_pipe) < 0) {
    perror("duckstruct: the crypto runtime couldn't make a pipe");
    abort();
  }
  for (int i = 0; i < 2; i++) fcntl(done_pipe[i], F_SETFD, FD_CLOEXEC);
  fcntl(done_pipe[0], F_SETFL, fcntl(done_pipe[0], F_GETFL, 0) | O_NONBLOCK);
  pthread_t thread;
  if (pthread_create(&thread, NULL, worker, NULL) != 0) {
    perror("duckstruct: the crypto runtime couldn't start its thread");
    abort();
  }
  pthread_detach(thread);
  started = 1;
}

/* `__crypto_kdf(what, password, salt, a, b, c, length)`: PBKDF2 with `a` iterations, or
 * scrypt with N = 2^`a`, r = `b` and p = `c`, giving `length` bytes. */
void ds_net_kdf(void *task, double what, const char *password, const char *salt, double a,
                double b, double c, double length) {
  ds_net_hold();
  /* Started here, on the main thread, so the helper never starts it at the same time. */
  ready();
  job *j = must(calloc(1, sizeof *j));
  j->task = task;
  j->what = (int)what;
  j->password = copy_block(password, &j->password_len);
  j->salt = copy_block(salt, &j->salt_len);
  j->a = a;
  j->b = b;
  j->c = c;
  j->len = (size_t)length;
  start();
  outstanding++;
  pthread_mutex_lock(&mutex);
  if (work_tail) work_tail->next = j;
  else work_head = j;
  work_tail = j;
  pthread_cond_signal(&work);
  pthread_mutex_unlock(&mutex);
}

int ds_crypto_fd(void) { return outstanding > 0 ? done_pipe[0] : -1; }

static void free_job(job *j) {
  /* The password, and what was made from it, aren't left in freed memory. */
  mbedtls_platform_zeroize(j->password, j->password_len);
  if (j->out) mbedtls_platform_zeroize(j->out, j->len);
  free(j->password);
  free(j->salt);
  free(j->out);
  free(j);
}

void ds_crypto_done(void) {
  char drained[64];
  while (read(done_pipe[0], drained, sizeof drained) > 0) {
  }
  pthread_mutex_lock(&mutex);
  job *j = done_head;
  done_head = NULL;
  pthread_mutex_unlock(&mutex);
  while (j) {
    job *next = j->next;
    outstanding--;
    if (j->task) {
      if (j->ok) ds_net_end_with_data(j->task, 1, 0, (const char *)j->out, (int64_t)j->len, "");
      else ds_net_end_with_data(j->task, 0, 0, NULL, 0, "ENOMEM");
    }
    free_job(j);
    j = next;
  }
}

#ifdef DS_CANCEL
/* Gives up on `task`, if a job has it. It fails, which nobody sees. */
void ds_crypto_drop(void *task) {
  pthread_mutex_lock(&mutex);
  job *found = NULL;
  for (job *j = work_head; j && !found; j = j->next)
    if (j->task == task) found = j;
  if (!found && running && running->task == task) found = running;
  for (job *j = done_head; j && !found; j = j->next)
    if (j->task == task) found = j;
  if (found) found->task = NULL;
  pthread_mutex_unlock(&mutex);
  if (found) ds_net_end_with_data(task, 0, 0, NULL, 0, "");
}
#endif
#endif
