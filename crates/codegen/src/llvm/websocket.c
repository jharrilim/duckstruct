/* WebSocket frames (RFC 6455) for the `websocket` module (see docs/design/websocket.md):
 * reading and writing them in memory, and the key that shows the other side speaks it. The
 * sockets are `net.c`'s, which is compiled with `DS_WEBSOCKET` beside this. */

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <sys/random.h>

/* The program's side (net.rs). */
extern void *ds_net_block(const char *text, int64_t length);

typedef unsigned char byte;

/* Numbers nobody can guess, from the system: 256 at a time, as asking costs more than the
 * few that are wanted. */
static void random_bytes(byte *to, size_t n) {
  static _Thread_local byte pool[256];
  static _Thread_local size_t left;
  for (size_t i = 0; i < n; i++) {
    if (!left) {
      if (getentropy(pool, sizeof pool) != 0) {
        fputs("duckstruct: the system gave no random numbers\n", stderr);
        abort();
      }
      left = sizeof pool;
    }
    to[i] = pool[--left];
    pool[left] = 0;
  }
}

/* XORs `data` with `mask`, which starts at its first byte. */
void ds_ws_mask(char *data, int64_t len, const char mask[4]) {
  int64_t i = 0;
  uint32_t word;
  memcpy(&word, mask, 4);
  uint64_t twice = ((uint64_t)word << 32) | word;
  for (; i + 8 <= len; i += 8) {
    uint64_t at;
    memcpy(&at, data + i, 8);
    at ^= twice;
    memcpy(data + i, &at, 8);
  }
  for (; i < len; i++) data[i] ^= mask[i % 4];
}

/* A whole frame of `kind` holding `data`, masked if `mask`: malloc'd (NULL if there's no
 * room), with its length in `size`. */
char *ds_ws_frame(int kind, const char *data, int64_t len, int mask, int64_t *size) {
  int64_t head = len < 126 ? 2 : len < 65536 ? 4 : 10;
  *size = head + (mask ? 4 : 0) + len;
  byte *frame = malloc((size_t)*size);
  if (!frame) return NULL;
  frame[0] = (byte)(0x80 | kind);
  frame[1] = (byte)((mask ? 0x80 : 0) | (len < 126 ? len : len < 65536 ? 126 : 127));
  for (int64_t i = 2; i < head; i++) frame[i] = (byte)((uint64_t)len >> (8 * (head - 1 - i)));
  if (mask) {
    random_bytes(frame + head, 4);
    head += 4;
  }
  memcpy(frame + head, data, (size_t)len);
  if (mask) ds_ws_mask((char *)frame + head, len, (char *)frame + head - 4);
  return (char *)frame;
}

/* The header of the frame at `at`, of which `have` bytes have arrived: how long it is, with
 * the length of what follows it in `len`, or 0 if it hasn't all arrived. If it breaks a rule
 * it's -1, with the rule in `problem`. `masked` is whether it must be. */
int ds_ws_header(const char *at, int64_t have, int masked, int64_t *len, const char **problem) {
  const byte *head = (const byte *)at;
  if (have < 2) return 0;
  int kind = head[0] & 15, whole = head[0] & 0x80, size = head[1] & 127;
  *problem = head[0] & 0x70                          ? "WS 1002 a frame uses an extension nobody asked for"
             : (kind > 2 && kind < 8) || kind > 10   ? "WS 1002 a frame is of an unknown kind"
             : kind >= 8 && (!whole || size > 125)   ? "WS 1002 a control frame is in pieces, or too long"
             : masked && !(head[1] & 0x80)           ? "WS 1002 a frame isn't masked"
             : !masked && (head[1] & 0x80)           ? "WS 1002 a frame is masked"
                                                     : NULL;
  if (*problem) return -1;
  int n = size < 126 ? 2 : size == 126 ? 4 : 10;
  if (have < n + (masked ? 4 : 0)) return 0;
  uint64_t length = size < 126 ? (uint64_t)size : 0;
  for (int i = 2; i < n; i++) length = length << 8 | head[i];
  if (length >> 63) {
    *problem = "WS 1002 a frame's length isn't one";
    return -1;
  }
  *len = (int64_t)length;
  return n + (masked ? 4 : 0);
}

/* SHA-1, which the key's answer is made with. It proves nothing to anyone who means harm: it
 * only tells a WebSocket server from one that isn't. (Mbed TLS has it too, but that's only in
 * programs that use TLS.) */
static uint32_t rotate(uint32_t x, int by) { return x << by | x >> (32 - by); }

static void sha1(const byte *data, size_t len, byte out[20]) {
  uint32_t h[5] = {0x67452301, 0xEFCDAB89, 0x98BADCFE, 0x10325476, 0xC3D2E1F0};
  size_t total = ((len + 8) / 64 + 1) * 64;
  for (size_t at = 0; at < total; at += 64) {
    uint32_t w[80];
    for (size_t i = 0; i < 16; i++) {
      w[i] = 0;
      for (size_t k = 0; k < 4; k++) {
        size_t p = at + i * 4 + k;
        byte b = p < len ? data[p] : p == len ? 0x80 : p >= total - 8 ? (byte)((uint64_t)len * 8 >> (8 * (total - 1 - p))) : 0;
        w[i] = w[i] << 8 | b;
      }
    }
    for (int i = 16; i < 80; i++) w[i] = rotate(w[i - 3] ^ w[i - 8] ^ w[i - 14] ^ w[i - 16], 1);
    uint32_t a = h[0], b = h[1], c = h[2], d = h[3], e = h[4];
    for (int i = 0; i < 80; i++) {
      uint32_t f = i < 20   ? ((b & c) | (~b & d)) + 0x5A827999
                   : i < 40 ? (b ^ c ^ d) + 0x6ED9EBA1
                   : i < 60 ? ((b & c) | (b & d) | (c & d)) + 0x8F1BBCDC
                            : (b ^ c ^ d) + 0xCA62C1D6;
      uint32_t next = rotate(a, 5) + f + e + w[i];
      e = d;
      d = c;
      c = rotate(b, 30);
      b = a;
      a = next;
    }
    h[0] += a;
    h[1] += b;
    h[2] += c;
    h[3] += d;
    h[4] += e;
  }
  for (int i = 0; i < 20; i++) out[i] = (byte)(h[i / 4] >> (24 - 8 * (i % 4)));
}

/* `data` in base64, as a program's string. */
static void *base64(const byte *data, int len) {
  static const char *digits = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
  char text[32];
  int n = 0;
  for (int i = 0; i < len; i += 3) {
    uint32_t three = (uint32_t)data[i] << 16 | (i + 1 < len ? (uint32_t)data[i + 1] << 8 : 0) |
                     (i + 2 < len ? data[i + 2] : 0);
    text[n++] = digits[three >> 18];
    text[n++] = digits[three >> 12 & 63];
    text[n++] = i + 1 < len ? digits[three >> 6 & 63] : '=';
    text[n++] = i + 2 < len ? digits[three & 63] : '=';
  }
  return ds_net_block(text, n);
}

/* A new key, for a request. */
void *ds_net_ws_key(void) {
  byte key[16];
  random_bytes(key, sizeof key);
  return base64(key, sizeof key);
}

/* What a server must answer the key of 24 characters with. */
void *ds_net_ws_answer(const void *key) {
  byte text[24 + 36], hash[20];
  memset(text, 0, sizeof text);
  int64_t len = *(const int64_t *)((const char *)key - 16);
  memcpy(text, key, len < 24 ? (size_t)len : 24);
  memcpy(text + 24, "258EAFA5-E914-47DA-95CA-C5AB0DC85B11", 36);
  sha1(text, sizeof text, hash);
  return base64(hash, sizeof hash);
}
