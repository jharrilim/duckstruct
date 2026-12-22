#include "moofile.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifndef MOO_MAX_KEY
#error "MOO_MAX_KEY is defined by the library's table"
#endif

struct entry {
  char *key;
  char *value;
  struct entry *next;
};

struct moo_collection {
  char *name;
  struct entry *entries;
  int64_t count;
};

static char *copy(const char *text) {
  size_t n = strlen(text) + 1;
  char *out = malloc(n);
  memcpy(out, text, n);
  return out;
}

static void fail(char **err, const char *what, const char *about) {
  if (!err) return;
  size_t n = strlen(what) + strlen(about) + 8;
  *err = malloc(n);
  snprintf(*err, n, "%s `%s`", what, about);
}

moo_collection *moo_open(const char *name, char **err) {
  if (!*name) {
    fail(err, "a collection needs a name, not", name);
    return NULL;
  }
  moo_collection *c = calloc(1, sizeof *c);
  c->name = copy(name);
  return c;
}

int moo_insert(moo_collection *c, const char *key, const char *value, char **err) {
  if (strlen(key) > MOO_MAX_KEY) {
    fail(err, "too long a key:", key);
    return -1;
  }
  for (struct entry *e = c->entries; e; e = e->next) {
    if (strcmp(e->key, key) == 0) {
      fail(err, "there's already a document at", key);
      return -1;
    }
  }
  struct entry *e = malloc(sizeof *e);
  e->key = copy(key);
  e->value = copy(value);
  e->next = c->entries;
  c->entries = e;
  c->count++;
  return 0;
}

char *moo_find(moo_collection *c, const char *key) {
  for (struct entry *e = c->entries; e; e = e->next) {
    if (strcmp(e->key, key) == 0) return copy(e->value);
  }
  return NULL;
}

int64_t moo_count(moo_collection *c) { return c->count; }

void moo_free(void *p) { free(p); }

void moo_close(moo_collection *c) {
  struct entry *e = c->entries;
  while (e) {
    struct entry *next = e->next;
    free(e->key);
    free(e->value);
    free(e);
    e = next;
  }
  free(c->name);
  free(c);
}
