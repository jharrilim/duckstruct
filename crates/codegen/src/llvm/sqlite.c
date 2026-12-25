/* The `sqlite` module's leaves for programs compiled through LLVM (see
 * docs/design/sqlite.md, and crates/codegen/src/llvm/sqlite.rs, the program's side). Linked
 * into a program that uses `sqlite`, with SQLite itself.
 *
 * - Open databases are a table of slots. A handle is a slot's index plus 1, plus 65536
 *   times the slot's generation, which goes up each time the slot is freed: so 0 is never
 *   one, and a closed handle never names the database that takes its slot next.
 * - A database has at most one statement: the one `prepare` made last, until `finish`. The
 *   module runs a statement to its end within one call, and no other code runs meanwhile.
 * - Every number is a double. Strings and bytes from the program are counted blocks: a
 *   pointer to the payload, with the length 16 bytes before it. They're copied, or used
 *   only during the call.
 * - A failure is kept on its database (one to open, on handle 0), as `code` and `message`
 *   give it: SQLite's own later calls would replace what SQLite keeps. */

#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "sqlite3.h"

/* The program's side (sqlite.rs): a new counted block holding a copy of `text`. */
extern void *ds_sqlite_block(const char *text, int64_t length);

#define MAX_SLOTS 65536
/* How long to wait for another process that has the database locked, in milliseconds. */
#define BUSY_MS 5000
/* The largest whole number such that it and every smaller one is a double: 2^53. */
#define MAX_WHOLE 9007199254740992LL

/* What a column holds, as the module's `__read_value` names it. */
enum kind { IS_NULL, IS_NUMBER, IS_TEXT, IS_BYTES };

typedef struct {
  sqlite3 *db; /* NULL when the slot is free */
  int64_t gen;
  sqlite3_stmt *stmt;
  sqlite3_int64 total; /* sqlite3_total_changes64 before the last statements ran */
  int code;
  char *message; /* malloc'd, or NULL */
} slot;

/* A database is its thread's alone, in a program that starts threads. */
#ifdef DS_THREADS
#define PER_LOOP _Thread_local
#else
#define PER_LOOP
#endif
static PER_LOOP slot *slots;
static PER_LOOP int64_t slot_count;
static PER_LOOP int open_code;
static PER_LOOP char *open_message;
static PER_LOOP int exit_set;

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in the sqlite runtime\n", stderr);
    abort();
  }
  return p;
}

static int64_t length_of(const char *block) { return *(const int64_t *)(block - 16); }

static slot *find(double handle) {
  int64_t h = (int64_t)handle;
  int64_t i = h % MAX_SLOTS - 1;
  if (h <= 0 || i < 0 || i >= slot_count) return NULL;
  slot *s = &slots[i];
  return s->db && s->gen == h / MAX_SLOTS ? s : NULL;
}

static void keep(int *code, char **message, int c, const char *m) {
  char *copy = must(malloc(strlen(m) + 1));
  strcpy(copy, m);
  free(*message);
  *message = copy;
  *code = c;
}

static void fail(slot *s, int code, const char *message) {
  keep(&s->code, &s->message, code, message);
}

/* SQLite's own last error. */
static void failed(slot *s) { fail(s, sqlite3_errcode(s->db), sqlite3_errmsg(s->db)); }

static void release(slot *s) {
  sqlite3_finalize(s->stmt);
  sqlite3_close_v2(s->db);
  free(s->message);
  s->stmt = NULL;
  s->db = NULL;
  s->message = NULL;
  s->code = 0;
  s->gen++;
}

static void close_all(void) {
  for (int64_t i = 0; i < slot_count; i++)
    if (slots[i].db) release(&slots[i]);
  free(slots);
  slots = NULL;
  slot_count = 0;
  free(open_message);
  open_message = NULL;
}

#ifdef DS_THREADS
/* `thread.c`'s: a thread's function has returned, and what it opened and didn't close is. */
void ds_sqlite_over(void) { close_all(); }
#endif

double ds_sqlite_open(const char *path) {
  if (memchr(path, 0, (size_t)length_of(path))) {
    keep(&open_code, &open_message, SQLITE_CANTOPEN, "the path has a NUL character");
    return 0;
  }
  int64_t i = 0;
  while (i < slot_count && slots[i].db) i++;
  /* The last index would make a handle's remainder 0. */
  if (i >= MAX_SLOTS - 1) {
    keep(&open_code, &open_message, SQLITE_CANTOPEN, "too many open databases");
    return 0;
  }
  sqlite3 *db = NULL;
  int rc = sqlite3_open_v2(path, &db, SQLITE_OPEN_READWRITE | SQLITE_OPEN_CREATE, NULL);
  if (rc != SQLITE_OK) {
    keep(&open_code, &open_message, rc, db ? sqlite3_errmsg(db) : sqlite3_errstr(rc));
    sqlite3_close_v2(db);
    return 0;
  }
  sqlite3_busy_timeout(db, BUSY_MS);
  if (i == slot_count) {
    slots = must(realloc(slots, (size_t)(slot_count + 1) * sizeof(slot)));
    memset(&slots[slot_count++], 0, sizeof(slot));
  }
  if (!exit_set) {
    exit_set = 1;
    atexit(close_all);
  }
  slots[i].db = db;
  return (double)(slots[i].gen * MAX_SLOTS + i + 1);
}

/* 1 if it was open. */
double ds_sqlite_close(double handle) {
  slot *s = find(handle);
  if (!s) return 0;
  release(s);
  return 1;
}

/* The last failure's code: -1 when the database is closed. */
double ds_sqlite_code(double handle) {
  if (handle == 0) return open_code;
  slot *s = find(handle);
  return s ? s->code : -1;
}

void *ds_sqlite_message(double handle) {
  slot *s = handle == 0 ? NULL : find(handle);
  const char *m = handle == 0 ? open_message : s ? s->message : NULL;
  if (!m) m = "";
  return ds_sqlite_block(m, (int64_t)strlen(m));
}

/* Whether `sql` can be given to SQLite, which stops at a NUL and counts in ints. */
static int usable(slot *s, const char *sql) {
  int64_t len = length_of(sql);
  if (len >= INT_MAX) {
    fail(s, SQLITE_TOOBIG, "the SQL is too long");
    return 0;
  }
  if (memchr(sql, 0, (size_t)len)) {
    fail(s, SQLITE_ERROR, "the SQL has a NUL character");
    return 0;
  }
  return 1;
}

/* Rows the last insert, update or delete run since `total` was taken changed: SQLite's own
 * count stays at an earlier statement's after one that changes none (`create table`). */
static double changed(slot *s) {
  if (sqlite3_total_changes64(s->db) == s->total) return 0;
  return (double)sqlite3_changes64(s->db);
}

/* Runs each statement of `sql` to its end: the rows changed, or -1. */
double ds_sqlite_exec(double handle, const char *sql) {
  slot *s = find(handle);
  if (!s || !usable(s, sql)) return -1;
  s->total = sqlite3_total_changes64(s->db);
  const char *at = sql, *end = sql + length_of(sql);
  while (at < end) {
    sqlite3_stmt *stmt = NULL;
    if (sqlite3_prepare_v2(s->db, at, (int)(end - at), &stmt, &at) != SQLITE_OK) {
      failed(s);
      return -1;
    }
    /* Only spaces and comments. */
    if (!stmt) continue;
    if (sqlite3_bind_parameter_count(stmt) > 0) {
      sqlite3_finalize(stmt);
      fail(s, SQLITE_RANGE, "`exec` takes no parameters: use `run` or `query`");
      return -1;
    }
    int rc;
    while ((rc = sqlite3_step(stmt)) == SQLITE_ROW) {
    }
    if (rc != SQLITE_DONE) {
      failed(s);
      sqlite3_finalize(stmt);
      return -1;
    }
    sqlite3_finalize(stmt);
  }
  return changed(s);
}

/* Makes `sql`, which must be one statement, the database's: how many parameters it takes,
 * or -1. */
double ds_sqlite_prepare(double handle, const char *sql) {
  slot *s = find(handle);
  if (!s || !usable(s, sql)) return -1;
  sqlite3_finalize(s->stmt);
  s->stmt = NULL;
  s->total = sqlite3_total_changes64(s->db);
  const char *at = sql, *end = sql + length_of(sql);
  while (at < end && !s->stmt)
    if (sqlite3_prepare_v2(s->db, at, (int)(end - at), &s->stmt, &at) != SQLITE_OK) {
      failed(s);
      return -1;
    }
  if (!s->stmt) {
    fail(s, SQLITE_MISUSE, "there's no statement in the SQL");
    return -1;
  }
  /* SQLite would leave the rest out without a word. */
  while (at < end) {
    sqlite3_stmt *more = NULL;
    int rc = sqlite3_prepare_v2(s->db, at, (int)(end - at), &more, &at);
    if (rc != SQLITE_OK || more) {
      sqlite3_finalize(more);
      sqlite3_finalize(s->stmt);
      s->stmt = NULL;
      fail(s, SQLITE_MISUSE, "more than one statement: use `exec`, or a call for each");
      return -1;
    }
  }
  return sqlite3_bind_parameter_count(s->stmt);
}

static slot *running(double handle) {
  slot *s = find(handle);
  return s && s->stmt ? s : NULL;
}

static double bound(slot *s, int rc) {
  if (rc == SQLITE_OK) return 1;
  failed(s);
  return 0;
}

/* Each sets parameter `i`, from 1: 1, or 0 for a failure. */
double ds_sqlite_bind_null(double handle, double i) {
  slot *s = running(handle);
  return s ? bound(s, sqlite3_bind_null(s->stmt, (int)i)) : 0;
}

/* A whole number goes in as an integer, so it reads `3` in SQL rather than `3.0`. */
double ds_sqlite_bind_number(double handle, double i, double n) {
  slot *s = running(handle);
  if (!s) return 0;
  if (n >= -(double)MAX_WHOLE && n <= (double)MAX_WHOLE && n == (double)(int64_t)n)
    return bound(s, sqlite3_bind_int64(s->stmt, (int)i, (int64_t)n));
  return bound(s, sqlite3_bind_double(s->stmt, (int)i, n));
}

double ds_sqlite_bind_text(double handle, double i, const char *text) {
  slot *s = running(handle);
  if (!s) return 0;
  return bound(s, sqlite3_bind_text64(s->stmt, (int)i, text, (sqlite3_uint64)length_of(text),
                                      SQLITE_TRANSIENT, SQLITE_UTF8));
}

double ds_sqlite_bind_bytes(double handle, double i, const char *data) {
  slot *s = running(handle);
  if (!s) return 0;
  return bound(s, sqlite3_bind_blob64(s->stmt, (int)i, data, (sqlite3_uint64)length_of(data),
                                      SQLITE_TRANSIENT));
}

/* 1 for a row, 0 when done, -1 for a failure. */
double ds_sqlite_step(double handle) {
  slot *s = running(handle);
  if (!s) return -1;
  int rc = sqlite3_step(s->stmt);
  if (rc == SQLITE_ROW) return 1;
  if (rc == SQLITE_DONE) return 0;
  failed(s);
  return -1;
}

double ds_sqlite_columns(double handle) {
  slot *s = running(handle);
  return s ? sqlite3_column_count(s->stmt) : 0;
}

void *ds_sqlite_name(double handle, double i) {
  slot *s = running(handle);
  const char *name = s ? sqlite3_column_name(s->stmt, (int)i) : NULL;
  if (!name) name = "";
  return ds_sqlite_block(name, (int64_t)strlen(name));
}

/* The first column of the row whose integer a number can't hold exactly, or -1. */
double ds_sqlite_too_large(double handle) {
  slot *s = running(handle);
  int n = s ? sqlite3_column_count(s->stmt) : 0;
  for (int i = 0; i < n; i++) {
    if (sqlite3_column_type(s->stmt, i) != SQLITE_INTEGER) continue;
    sqlite3_int64 v = sqlite3_column_int64(s->stmt, i);
    if (v > MAX_WHOLE || v < -MAX_WHOLE) return i;
  }
  return -1;
}

static int is_utf8(const unsigned char *p, int64_t n) {
  for (int64_t i = 0; i < n;) {
    unsigned char c = p[i];
    int more = c < 0x80 ? 0 : c >= 0xC2 && c < 0xE0 ? 1 : (c & 0xF0) == 0xE0 ? 2 : c >= 0xF0 && c < 0xF5 ? 3 : -1;
    if (more < 0 || i + more >= n) return 0;
    for (int k = 1; k <= more; k++)
      if ((p[i + k] & 0xC0) != 0x80) return 0;
    /* Overlong forms, surrogates, and past U+10FFFF. */
    if ((c == 0xE0 && p[i + 1] < 0xA0) || (c == 0xED && p[i + 1] > 0x9F) ||
        (c == 0xF0 && p[i + 1] < 0x90) || (c == 0xF4 && p[i + 1] > 0x8F))
      return 0;
    i += more + 1;
  }
  return 1;
}

/* What column `i` of the row holds. SQLite doesn't check that text is UTF-8, and a string
 * must be: text that isn't is bytes. */
double ds_sqlite_kind(double handle, double i) {
  slot *s = running(handle);
  if (!s) return IS_NULL;
  switch (sqlite3_column_type(s->stmt, (int)i)) {
  case SQLITE_INTEGER:
  case SQLITE_FLOAT:
    return IS_NUMBER;
  case SQLITE_TEXT: {
    const unsigned char *text = sqlite3_column_text(s->stmt, (int)i);
    return is_utf8(text, sqlite3_column_bytes(s->stmt, (int)i)) ? IS_TEXT : IS_BYTES;
  }
  case SQLITE_BLOB:
    return IS_BYTES;
  default:
    return IS_NULL;
  }
}

double ds_sqlite_number(double handle, double i) {
  slot *s = running(handle);
  return s ? sqlite3_column_double(s->stmt, (int)i) : 0;
}

/* Text's UTF-8, or a blob's bytes: both are the same block. */
static void *payload(double handle, double i) {
  slot *s = running(handle);
  const char *data = s ? sqlite3_column_blob(s->stmt, (int)i) : NULL;
  /* An empty blob is NULL. */
  return ds_sqlite_block(data ? data : "", data ? sqlite3_column_bytes(s->stmt, (int)i) : 0);
}

void *ds_sqlite_text(double handle, double i) { return payload(handle, i); }
void *ds_sqlite_bytes(double handle, double i) { return payload(handle, i); }

double ds_sqlite_changes(double handle) {
  slot *s = find(handle);
  return s ? changed(s) : 0;
}

double ds_sqlite_last_id(double handle) {
  slot *s = find(handle);
  return s ? (double)sqlite3_last_insert_rowid(s->db) : 0;
}

/* Frees the statement: 1 if there was one. */
double ds_sqlite_finish(double handle) {
  slot *s = running(handle);
  if (!s) return 0;
  sqlite3_finalize(s->stmt);
  s->stmt = NULL;
  return 1;
}
