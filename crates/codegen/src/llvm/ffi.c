/* Text a C function gave, copied into a Duckstruct string (docs/design/ffi.md). The
   program checks for NULL before calling this. */
#include <stddef.h>
#include <stdint.h>
#include <string.h>

/* A counted block holding a copy of `text`, then a NUL: defined by the program. */
extern void *ds_ffi_block(const char *text, int64_t length);

/* Whether the `n` bytes at `s` are UTF-8: no overlong forms, no surrogates, nothing past
   U+10FFFF. */
static int is_utf8(const unsigned char *s, size_t n) {
  size_t i = 0;
  while (i < n) {
    unsigned char c = s[i];
    if (c < 0x80) {
      i++;
      continue;
    }
    size_t len;
    uint32_t code, least;
    if ((c & 0xE0) == 0xC0) {
      len = 2, code = c & 0x1F, least = 0x80;
    } else if ((c & 0xF0) == 0xE0) {
      len = 3, code = c & 0x0F, least = 0x800;
    } else if ((c & 0xF8) == 0xF0) {
      len = 4, code = c & 0x07, least = 0x10000;
    } else {
      return 0;
    }
    if (n - i < len) {
      return 0;
    }
    for (size_t k = 1; k < len; k++) {
      unsigned char d = s[i + k];
      if ((d & 0xC0) != 0x80) {
        return 0;
      }
      code = (code << 6) | (d & 0x3F);
    }
    if (code < least || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)) {
      return 0;
    }
    i += len;
  }
  return 1;
}

/* The NUL-terminated `text` as a new string, or NULL if it isn't UTF-8. */
void *ds_ffi_text(const char *text) {
  size_t n = strlen(text);
  if (!is_utf8((const unsigned char *)text, n)) {
    return NULL;
  }
  return ds_ffi_block(text, (int64_t)n);
}
