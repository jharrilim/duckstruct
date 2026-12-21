/* Channels, `Channel<T>` (see docs/design/channels.md), for programs compiled through LLVM
 * (`channels.rs` is the program's side). Linked into a program that makes one. All on the
 * program's main thread.
 *
 * - A channel is a counted block (the program's `ds_alloc_rc`) holding a `chan`: what's
 *   been sent and not yet taken, in a ring, and the tasks waiting for a value. It doesn't
 *   know what it carries: each `send` gives the `Types` of what it puts in, its size and
 *   how to drop one, and the channel keeps the last for those left when it goes.
 * - A value sent is moved in (its bytes copied, the program giving up its reference), and
 *   one taken is moved out. One sent to a closed channel is dropped at once.
 * - A task waiting (`ds_chan_wait`, for the prelude's `recv`) is a `net` leaf, ended when a
 *   value is sent (the first that waited, one for each value) or the channel is closed (all
 *   of them). It doesn't keep the program running: one that waits for a channel nothing will
 *   send to is waiting for something that won't come, as JavaScript's would be. Cancelling it
 *   (`ds_net_drop`, from `cancel.c`) takes it off the list. */

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

typedef struct {
  int64_t size;
  /* Null where there's nothing to count. */
  void (*drop)(const void *value);
} Types;

typedef struct waiter {
  void *task;
  struct chan *on;
  struct waiter *next, *previous;     /* on its channel */
  struct waiter *next_all, *previous_all; /* of every channel, to find one by its task */
} waiter;

typedef struct chan {
  const Types *types;
  char *items;
  int64_t head, count, room;
  int64_t closed;
  waiter *first, *last;
} chan;

/* The `net` runtime's, which a program that waits for a channel is linked with. Weak, as one
 * that never waits isn't, and then nothing here calls them. */
void ds_net_hold(void) __attribute__((weak));
void ds_net_done(void *task, int ok) __attribute__((weak));

static waiter *all;

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory in a channel\n", stderr);
    abort();
  }
  return p;
}

static void unlink_waiter(waiter *w) {
  chan *c = w->on;
  if (w->previous) w->previous->next = w->next;
  else c->first = w->next;
  if (w->next) w->next->previous = w->previous;
  else c->last = w->previous;
  if (w->previous_all) w->previous_all->next_all = w->next_all;
  else all = w->next_all;
  if (w->next_all) w->next_all->previous_all = w->previous_all;
}

/* The first waiting goes on, or all of them. */
static void wake(chan *c, int every, int ok) {
  while (c->first) {
    waiter *w = c->first;
    void *task = w->task;
    unlink_waiter(w);
    free(w);
    ds_net_hold();
    ds_net_done(task, ok);
    if (!every) return;
  }
}

/* A new channel, from `alloc` (the program's `ds_alloc_rc`). */
void *ds_chan_new(char *(*alloc)(int64_t, int64_t, int64_t)) {
  chan *c = (chan *)alloc((int64_t)sizeof(chan), 0, 0);
  memset(c, 0, sizeof *c);
  return c;
}

int64_t ds_chan_length(chan *c) { return c->count; }

int64_t ds_chan_closed(chan *c) { return c->closed; }

/* Moves the value at `value` in, at the back: 1, or 0 if the channel is closed, when it's
 * dropped. */
int64_t ds_chan_send(chan *c, const Types *types, const void *value) {
  if (c->closed) {
    if (types->drop) types->drop(value);
    return 0;
  }
  c->types = types;
  if (c->count == c->room) {
    int64_t room = c->room ? c->room * 2 : 8;
    char *items = must(malloc((size_t)(room * types->size)));
    /* In order from the front, which is then at the start. */
    for (int64_t i = 0; i < c->count; i++)
      memcpy(items + i * types->size, c->items + ((c->head + i) % c->room) * types->size,
             (size_t)types->size);
    free(c->items);
    c->items = items;
    c->room = room;
    c->head = 0;
  }
  memcpy(c->items + ((c->head + c->count) % c->room) * types->size, value, (size_t)types->size);
  c->count++;
  wake(c, 0, 1);
  return 1;
}

/* Moves the value at the front out, to `out`. There must be one. */
void ds_chan_take(chan *c, void *out) {
  if (c->count == 0) {
    fflush(NULL);
    fputs("took a value from an empty channel\n", stderr);
    _exit(1);
  }
  memcpy(out, c->items + c->head * c->types->size, (size_t)c->types->size);
  c->head = (c->head + 1) % c->room;
  c->count--;
}

/* Closes it: 1, or 0 if it was already. Those waiting go on, to find it closed. */
int64_t ds_chan_close(chan *c) {
  if (c->closed) return 0;
  c->closed = 1;
  wake(c, 1, 1);
  return 1;
}

/* `task` ends when a value is sent or the channel is closed: at once if either is so. */
void ds_chan_wait(chan *c, void *task) {
  if (c->count > 0 || c->closed) {
    ds_net_hold();
    ds_net_done(task, 1);
    return;
  }
  waiter *w = must(calloc(1, sizeof *w));
  w->task = task;
  w->on = c;
  w->previous = c->last;
  if (c->last) c->last->next = w;
  else c->first = w;
  c->last = w;
  w->next_all = all;
  if (all) all->previous_all = w;
  all = w;
}

/* For `net.c`'s `ds_net_drop`: if `task` is waiting for a channel, it no longer is, and 1. */
int ds_chan_drop(void *task) {
  for (waiter *w = all; w; w = w->next_all) {
    if (w->task != task) continue;
    unlink_waiter(w);
    free(w);
    return 1;
  }
  return 0;
}

/* The channel's last reference is going: what's in it goes too. (Nothing can be waiting,
 * as a task waiting holds it; any that is ends without a value.) */
void ds_chan_clear(chan *c) {
  for (int64_t i = 0; i < c->count && c->types->drop; i++)
    c->types->drop(c->items + ((c->head + i) % c->room) * c->types->size);
  free(c->items);
  c->items = NULL;
  c->count = 0;
  wake(c, 1, 0);
}
