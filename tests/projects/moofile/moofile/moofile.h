/* A small document store, shaped as a C library's API usually is: an opaque handle
 * opened and closed, errors through a `char **` the caller frees, and found values the
 * caller frees. */
#ifndef MOOFILE_H
#define MOOFILE_H

#include <stdint.h>

typedef struct moo_collection moo_collection;

/* NULL, with *err set, when `name` is empty. */
moo_collection *moo_open(const char *name, char **err);
/* 0, or -1 with *err set when `key` is there already or is too long. */
int moo_insert(moo_collection *c, const char *key, const char *value, char **err);
/* A copy of the value at `key`, or NULL. */
char *moo_find(moo_collection *c, const char *key);
int64_t moo_count(moo_collection *c);
/* Frees what moo_open, moo_insert and moo_find gave. */
void moo_free(void *p);
void moo_close(moo_collection *c);

#endif
