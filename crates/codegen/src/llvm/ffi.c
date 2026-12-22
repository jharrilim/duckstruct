/* The runtime's side of calling C (docs/design/ffi.md): text C gave, copied into a
   Duckstruct string (the program checks for NULL first), reads through a `Ptr`, and the
   table of handles. */
#include <stddef.h>
#include <stdint.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Callbacks (docs/design/ffi.md, phase 3). A callback is C's to call while the call it was
   given to runs, on that call's thread: `lent` counts those calls on this thread. One C
   keeps is called on a thread that handed C one to keep. */
static _Thread_local int64_t lent;
static _Thread_local int kept_here;

void ds_ffi_lend(int64_t by) { lent += by; }

void ds_ffi_kept_here(void) { kept_here = 1; }

/* Whether C may call a callback here, now: a kept one, or one lent for a call. */
bool ds_ffi_called_back(bool kept) { return kept ? kept_here : lent > 0; }

/* Kept callbacks' captures, with what releases each: released when the program ends, when
   the memory report is on, so it counts what the program itself didn't let go. */
static struct kept_box {
  void *box;
  void (*drop)(void *);
} *kept;
static size_t kept_count, kept_room;

void ds_ffi_keep(void *box, void (*drop)(void *)) {
  if (kept_count == kept_room) {
    kept_room = kept_room ? kept_room * 2 : 8;
    kept = realloc(kept, kept_room * sizeof *kept);
    if (!kept) {
      fputs("out of memory\n", stderr);
      exit(1);
    }
  }
  kept[kept_count++] = (struct kept_box){box, drop};
}

void ds_ffi_release_kept(void) {
  for (size_t i = 0; i < kept_count; i++) kept[i].drop(kept[i].box);
  free(kept);
  kept = NULL;
  kept_count = kept_room = 0;
}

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

/* ---- Reading through a `Ptr` (the prelude's `text` and `bytes`). ---- */

/* An address as C's pointer. */
const char *ds_ffi_pass(uint64_t address) { return (const char *)(uintptr_t)address; }

/* The `length` bytes at `text` as a new string, or NULL if they aren't UTF-8. A length
   below 0 reads up to the first NUL. */
void *ds_ffi_text_n(const char *text, int64_t length) {
  if (length < 0) {
    return ds_ffi_text(text);
  }
  if (!is_utf8((const unsigned char *)text, (size_t)length)) {
    return NULL;
  }
  return ds_ffi_block(text, length);
}

/* `length` new bytes, each 0: a `Buffer`'s memory. */
void *ds_ffi_zeroed(int64_t length) {
  size_t n = length < 0 ? 0 : (size_t)length;
  char *zeros = calloc(n ? n : 1, 1);
  if (!zeros) {
    fputs("out of memory for a Buffer\n", stderr);
    abort();
  }
  void *block = ds_ffi_block(zeros, (int64_t)n);
  free(zeros);
  return block;
}

/* The address of what C is given (a `Buffer`'s bytes), as a number. */
uint64_t ds_ffi_address(const void *data) { return (uint64_t)(uintptr_t)data; }

/* Bytes an exported function is given (docs/design/ffi.md, phase 4d): the `length` at
   `address` copied, or none for NULL (the program checks the length is 0 first). */
void *ds_ffi_export_bytes(uint64_t address, uint64_t length) {
  const char *data = (const char *)(uintptr_t)address;
  return ds_ffi_block(data ? data : "", data ? (int64_t)length : 0);
}

/* A copy of the `length` bytes at `data` for C, which frees it: never NULL, even when
   there are none. Its address, as a number. */
uint64_t ds_ffi_export_copy(const uint8_t *data, uint64_t length) {
  uint8_t *copy = malloc(length ? length : 1);
  if (!copy) {
    fputs("out of memory for bytes given to C\n", stderr);
    abort();
  }
  if (length) {
    memcpy(copy, data, length);
  }
  return (uint64_t)(uintptr_t)copy;
}

/* A string this library gave C, given back to an export that takes it: freed (it was
   `malloc`ed). NULL does nothing. */
void ds_ffi_free(uint64_t address) { free((void *)(uintptr_t)address); }

/* The `length` bytes at `data` as new bytes: none for a length below 0. */
void *ds_ffi_bytes_n(const char *data, int64_t length) {
  return ds_ffi_block(data, length < 0 ? 0 : length);
}

/* ---- Handles (docs/design/ffi.md, decision 5). ----

   A handle is a slot's index (from 1) in its low 32 bits and the slot's generation in its
   high ones. A slot holds a pointer C gave, the type it was given as, and, once a `take`
   took it, the function that did. A taken slot is used again only after every free slot,
   oldest first, and with its generation one more, so a copy of the old handle never
   matches. The same live pointer is always the same handle, found through a hash of
   pointers to slots. Everything is under one lock, as threads may use handles. */

#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
  void *pointer;
  const char *type;
  /* The function that took it, or NULL while it's live. */
  const char *taker;
  uint32_t generation;
  /* The next taken slot to use again, from 1; 0 for none. */
  uint32_t next_free;
} Slot;

static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static Slot *slots;
static uint32_t slot_count, slot_capacity;
/* Taken slots, oldest first. */
static uint32_t free_first, free_last;
/* Live pointers to their slots (from 1): 0 is empty, UINT32_MAX a removed one. */
static uint32_t *by_pointer;
static size_t by_pointer_capacity, by_pointer_used;

static void out_of_memory(void) {
  fputs("out of memory for C's handles\n", stderr);
  exit(1);
}

static size_t hash(void *pointer, size_t capacity) {
  uint64_t h = (uint64_t)(uintptr_t)pointer;
  h ^= h >> 33;
  h *= 0xff51afd7ed558ccdULL;
  h ^= h >> 33;
  return (size_t)h & (capacity - 1);
}

/* Where `pointer` is in the hash, or the empty place it would go. */
static size_t find(void *pointer) {
  size_t i = hash(pointer, by_pointer_capacity);
  size_t removed = SIZE_MAX;
  for (;;) {
    uint32_t at = by_pointer[i];
    if (at == 0) {
      return removed != SIZE_MAX ? removed : i;
    }
    if (at == UINT32_MAX) {
      if (removed == SIZE_MAX) {
        removed = i;
      }
    } else if (slots[at - 1].pointer == pointer) {
      return i;
    }
    i = (i + 1) & (by_pointer_capacity - 1);
  }
}

/* Room in the hash for one more, rebuilt without its removed places when it's full. */
static void make_room(void) {
  if ((by_pointer_used + 1) * 2 <= by_pointer_capacity) {
    return;
  }
  size_t capacity = by_pointer_capacity ? by_pointer_capacity * 2 : 64;
  uint32_t *old = by_pointer;
  size_t old_capacity = by_pointer_capacity;
  by_pointer = calloc(capacity, sizeof *by_pointer);
  if (!by_pointer) {
    out_of_memory();
  }
  by_pointer_capacity = capacity;
  by_pointer_used = 0;
  for (size_t i = 0; i < old_capacity; i++) {
    if (old[i] != 0 && old[i] != UINT32_MAX) {
      by_pointer[find(slots[old[i] - 1].pointer)] = old[i];
      by_pointer_used++;
    }
  }
  free(old);
}

static uint64_t handle_of(uint32_t index) {
  return ((uint64_t)slots[index - 1].generation << 32) | index;
}

/* The live slot `handle` names as a `type`, from 1, or 0. */
static uint32_t live(uint64_t handle, const char *type) {
  uint32_t index = (uint32_t)handle;
  if (index == 0 || index > slot_count) {
    return 0;
  }
  Slot *s = &slots[index - 1];
  if (s->generation != (uint32_t)(handle >> 32) || s->taker || strcmp(s->type, type) != 0) {
    return 0;
  }
  return index;
}

/* The handle of the pointer C gave as a `type`: the one it has if it's in the table. */
uint64_t ds_ffi_handle_put(void *pointer, const char *type) {
  pthread_mutex_lock(&lock);
  make_room();
  size_t at = find(pointer);
  uint32_t index = by_pointer[at];
  if (index != 0 && index != UINT32_MAX && strcmp(slots[index - 1].type, type) == 0) {
    uint64_t handle = handle_of(index);
    pthread_mutex_unlock(&lock);
    return handle;
  }
  if (index != 0 && index != UINT32_MAX) {
    /* The same pointer as another type: a new handle for it, found from now on. */
    by_pointer[at] = UINT32_MAX;
    at = find(pointer);
  }
  if (free_first) {
    index = free_first;
    free_first = slots[index - 1].next_free;
    if (!free_first) {
      free_last = 0;
    }
    slots[index - 1].generation++;
  } else {
    if (slot_count == UINT32_MAX - 1) {
      out_of_memory();
    }
    if (slot_count == slot_capacity) {
      uint32_t capacity = slot_capacity ? slot_capacity * 2 : 64;
      Slot *grown = realloc(slots, capacity * sizeof *slots);
      if (!grown) {
        out_of_memory();
      }
      slots = grown;
      slot_capacity = capacity;
    }
    index = ++slot_count;
    slots[index - 1].generation = 1;
  }
  Slot *s = &slots[index - 1];
  s->pointer = pointer;
  s->type = type;
  s->taker = NULL;
  s->next_free = 0;
  if (by_pointer[at] == 0) {
    by_pointer_used++;
  }
  by_pointer[at] = index;
  uint64_t handle = handle_of(index);
  pthread_mutex_unlock(&lock);
  return handle;
}

/* The pointer `handle` stands for, or NULL if it's been taken (or isn't a `type`'s). */
void *ds_ffi_handle_get(uint64_t handle, const char *type) {
  pthread_mutex_lock(&lock);
  uint32_t index = live(handle, type);
  void *pointer = index ? slots[index - 1].pointer : NULL;
  pthread_mutex_unlock(&lock);
  return pointer;
}

/* The pointer `handle` stands for, taken out of the table for `taker`: NULL if it's been
   taken already. */
void *ds_ffi_handle_take(uint64_t handle, const char *type, const char *taker) {
  pthread_mutex_lock(&lock);
  uint32_t index = live(handle, type);
  void *pointer = NULL;
  if (index) {
    Slot *s = &slots[index - 1];
    pointer = s->pointer;
    s->taker = taker;
    by_pointer[find(pointer)] = UINT32_MAX;
    if (free_last) {
      slots[free_last - 1].next_free = index;
    } else {
      free_first = index;
    }
    free_last = index;
  }
  pthread_mutex_unlock(&lock);
  return pointer;
}

/* Whether `handle` has been taken (`h.taken()`). */
bool ds_ffi_taken(uint64_t handle) {
  pthread_mutex_lock(&lock);
  uint32_t index = (uint32_t)handle;
  bool taken = true;
  if (index != 0 && index <= slot_count) {
    Slot *s = &slots[index - 1];
    taken = s->generation != (uint32_t)(handle >> 32) || s->taker != NULL;
  }
  pthread_mutex_unlock(&lock);
  return taken;
}

/* Why `handle`, as a `type`, can't be given to `function`: a new string. */
void *ds_ffi_handle_message(uint64_t handle, const char *type, const char *function) {
  /* The type's name as its module writes it. */
  const char *shown = type;
  for (const char *c = type; *c; c++) {
    if (*c == '/' || *c == ':') {
      shown = c + 1;
    }
  }
  char message[512];
  pthread_mutex_lock(&lock);
  uint32_t index = (uint32_t)handle;
  const Slot *s = index != 0 && index <= slot_count ? &slots[index - 1] : NULL;
  if (s && s->generation == (uint32_t)(handle >> 32) && s->taker) {
    snprintf(message, sizeof message, "a `%s` given to `%s` after `%s` took it", shown, function,
             s->taker);
  } else if (s && s->generation > (uint32_t)(handle >> 32)) {
    snprintf(message, sizeof message, "a `%s` given to `%s` after it was taken", shown,
             function);
  } else {
    snprintf(message, sizeof message, "a `%s` given to `%s` isn't one C gave", shown,
             function);
  }
  pthread_mutex_unlock(&lock);
  return ds_ffi_block(message, (int64_t)strlen(message));
}

/* ---- A library's lock (docs/design/ffi.md, exports from threads). ----

   C may call a library's exports from any thread. Its values' counts aren't atomic, and the
   scheduler and its globals are the process's, so one thread at a time runs its code: each
   export, and each `_free`, holds this lock for the whole call. It's recursive, since an
   export may call C, which calls back into another export on the same thread. Taking and
   giving it up also makes what one thread changed seen by the next. */

static pthread_mutex_t library_lock;
static pthread_once_t library_lock_made = PTHREAD_ONCE_INIT;

static void make_library_lock(void) {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&library_lock, &attr);
  pthread_mutexattr_destroy(&attr);
}

void ds_library_enter(void) {
  pthread_once(&library_lock_made, make_library_lock);
  pthread_mutex_lock(&library_lock);
}

void ds_library_leave(void) { pthread_mutex_unlock(&library_lock); }

