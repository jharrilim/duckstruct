/* Channels, `Channel<T>` (see docs/design/channels.md), for programs compiled through LLVM
 * (`channels.rs` is the program's side). Linked into a program that makes one.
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
 *   (`ds_net_drop`, from `cancel.c`) takes it off the list.
 *
 * With threads (`thread.c`, in a program compiled with `DS_THREADS`, see
 * docs/design/threads.md), they share channels, and what's sent on them:
 *
 * - Every channel is changed under one lock, from when the first thread starts
 *   (`ds_chan_threads`). Until then, and in a program with none, it's never taken.
 * - A thread waits for a value by blocking (`ds_chan_block`) until one is sent, the channel
 *   is closed, or its task is cancelled. A task waits as before; a thread that sends to it
 *   can't end its leaf, which is the main thread's, so it hands the leaf over, through the
 *   thread runtime's pipe (`ds_chan_deliver`).
 *
 * `thread`'s `Shared` keeps its value in a channel of its own, as the one value in it. That's read where
 * it is (`ds_chan_peek`), by any number of threads at once, and changed by one alone, between
 * `ds_chan_enter` and `ds_chan_leave`. */

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#ifdef DS_THREADS
#include <pthread.h>
#endif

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
  /* Of `count`, those claimed for a `take` (`ds_chan_claim`). */
  int64_t claimed;
  int64_t closed;
  waiter *first, *last;
  /* A `Shared`'s: how many threads are reading it, how many wait to, how many of those go ahead of the
   * next change, how many wait to change it, and whether one is. */
  int64_t reading, to_read, ahead, to_change, changing;
} chan;

/* The `net` runtime's, which a program that waits for a channel is linked with. Weak, as one
 * that never waits isn't, and then nothing here calls them. */
void ds_net_hold(void) __attribute__((weak));
void ds_net_done(void *task, int ok) __attribute__((weak));

static waiter *all;

#ifdef DS_THREADS
/* `thread.c`'s: whether this is one of its threads, waking the main thread, and whether the
 * running thread's task has been cancelled. */
int ds_thread_on_worker(void);
void ds_thread_poke(void);
int64_t ds_thread_stopping(double id);
/* Gives the blocks this thread has freed to the others. */
void ds_pool_give(void);

/* Set, on the main thread, before the first thread starts: every channel is locked from then. */
static int threaded;
static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
/* Broadcast when a value is sent, a channel closed, or a thread's task cancelled. */
static pthread_cond_t changed = PTHREAD_COND_INITIALIZER;

/* Tasks a thread has woken, for the main thread to end. */
typedef struct woken {
  void *task;
  int ok;
  struct woken *next;
} woken;
static woken *woken_head, *woken_tail;

static int lock_all(void) {
  if (!threaded) return 0;
  pthread_mutex_lock(&lock);
  return 1;
}
static void unlock_all(int locked) {
  if (locked) pthread_mutex_unlock(&lock);
}
#else
static int lock_all(void) { return 0; }
static void unlock_all(int locked) { (void)locked; }
#endif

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

/* The first task waiting goes on, or all of them; and the threads waiting look again. With
 * the lock, if there is one. */
static void wake(chan *c, int every, int ok) {
#ifdef DS_THREADS
  if (threaded) pthread_cond_broadcast(&changed);
  int handed = 0;
#endif
  while (c->first) {
    waiter *w = c->first;
    void *task = w->task;
    unlink_waiter(w);
    free(w);
#ifdef DS_THREADS
    if (threaded && ds_thread_on_worker()) {
      woken *k = must(calloc(1, sizeof *k));
      k->task = task;
      k->ok = ok;
      if (woken_tail) woken_tail->next = k;
      else woken_head = k;
      woken_tail = k;
      handed = 1;
      if (!every) break;
      continue;
    }
#endif
    ds_net_hold();
    ds_net_done(task, ok);
    if (!every) return;
  }
#ifdef DS_THREADS
  if (handed) ds_thread_poke();
#endif
}

/* A new channel, from `alloc` (the program's `ds_alloc_rc`). */
void *ds_chan_new(char *(*alloc)(int64_t, int64_t, int64_t)) {
  chan *c = (chan *)alloc((int64_t)sizeof(chan), 0, 0);
  memset(c, 0, sizeof *c);
  return c;
}

int64_t ds_chan_length(chan *c) {
  int locked = lock_all();
  int64_t n = c->count;
  unlock_all(locked);
  return n;
}

int64_t ds_chan_closed(chan *c) {
  int locked = lock_all();
  int64_t closed = c->closed;
  unlock_all(locked);
  return closed;
}

/* Moves the value at `value` in, at the back: 1, or 0 if the channel is closed, when it's
 * dropped. */
int64_t ds_chan_send(chan *c, const Types *types, void *value) {
  int locked = lock_all();
  if (c->closed) {
    unlock_all(locked);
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
  unlock_all(locked);
  return 1;
}

/* Claims the value at the front for the `ds_chan_take` after it: 1, or 0 if there's none
 * that isn't claimed already. Between threads, another could take a value between a
 * `ds_chan_length` and a `ds_chan_take`; not one claimed. */
int64_t ds_chan_claim(chan *c) {
  int locked = lock_all();
  int64_t got = c->count > c->claimed;
  if (got) c->claimed++;
  unlock_all(locked);
  return got;
}

/* Moves the value at the front out, to `out`. There must be one, claimed. */
void ds_chan_take(chan *c, void *out) {
  int locked = lock_all();
  if (c->count == 0 || c->claimed == 0) {
    fflush(NULL);
    fputs("took a value from an empty channel\n", stderr);
    _exit(1);
  }
  memcpy(out, c->items + c->head * c->types->size, (size_t)c->types->size);
  c->head = (c->head + 1) % c->room;
  c->count--;
  c->claimed--;
  unlock_all(locked);
#ifdef DS_THREADS
  /* What's taken was made by another thread, perhaps, and is let go of here. One that never has to
   * wait for more gives that back now and then. */
  static _Thread_local unsigned taken;
  if (locked && ++taken % 256 == 0) ds_pool_give();
#endif
}

/* Closes it: 1, or 0 if it was already. Those waiting go on, to find it closed. */
int64_t ds_chan_close(chan *c) {
  int locked = lock_all();
  int64_t was = c->closed;
  if (!was) {
    c->closed = 1;
    wake(c, 1, 1);
  }
  unlock_all(locked);
  return !was;
}

/* `task` ends when a value is sent or the channel is closed: at once if either is so. On the
 * main thread. */
void ds_chan_wait(chan *c, void *task) {
  int locked = lock_all();
  if (c->count > c->claimed || c->closed) {
    unlock_all(locked);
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
  unlock_all(locked);
}

/* For `net.c`'s `ds_net_drop`: if `task` is waiting for a channel, it no longer is, and 1. */
int ds_chan_drop(void *task) {
  int locked = lock_all();
  for (waiter *w = all; w; w = w->next_all) {
    if (w->task != task) continue;
    unlink_waiter(w);
    free(w);
    unlock_all(locked);
    return 1;
  }
#ifdef DS_THREADS
  /* Or woken by a thread, and not yet ended. */
  for (woken *before = NULL, *k = woken_head; k; before = k, k = k->next) {
    if (k->task != task) continue;
    if (before) before->next = k->next;
    else woken_head = k->next;
    if (woken_tail == k) woken_tail = before;
    free(k);
    unlock_all(locked);
    return 1;
  }
#endif
  unlock_all(locked);
  return 0;
}

/* The channel's last reference is going: what's in it goes too. (Nothing can be waiting,
 * as a task waiting holds it; any that is ends without a value.) */
void ds_chan_clear(chan *c) {
  /* (Not with the lock, as nothing else has it, and letting go of a channel in it takes that.) */
  for (int64_t i = 0; i < c->count && c->types->drop; i++)
    c->types->drop(c->items + ((c->head + i) % c->room) * c->types->size);
  free(c->items);
  c->items = NULL;
  c->count = 0;
  int locked = lock_all();
  wake(c, 1, 0);
  unlock_all(locked);
}

/* The value at the front, to `out`, which has to count it. There must be one, that nothing's taking. */
void ds_chan_peek(chan *c, void *out) {
  memcpy(out, c->items + c->head * c->types->size, (size_t)c->types->size);
}

/* Whether this thread is using a `Shared`. */
static _Thread_local int using;

#ifdef DS_THREADS
static pthread_mutex_t sharing = PTHREAD_MUTEX_INITIALIZER;
/* Broadcast when a thread is done with a `Shared` that others wait for. */
static pthread_cond_t shared = PTHREAD_COND_INITIALIZER;
#define SHARING(what) if (threaded) pthread_mutex_##what(&sharing)
#define WAIT_WHILE(what) while (what) pthread_cond_wait(&shared, &sharing)
#else
#define SHARING(what)
#define WAIT_WHILE(what)
#endif

/* Before this thread reads the `Shared` in `c`, or changes it (`alone`): waits until nothing is changing it,
 * or using it at all. Gives 0, at once, if this thread is using one already: it could wait for itself, or for
 * another thread that waits for it.
 *
 * They take turns: a change goes ahead of those who come to read after it, and once it's done, those who
 * waited to read go ahead of the next. */
int64_t ds_chan_enter(chan *c, int64_t alone) {
  if (using) return 0;
  using = 1;
  SHARING(lock);
  if (alone) {
    c->to_change++;
    WAIT_WHILE(c->changing || c->reading || c->ahead);
    c->to_change--;
    c->changing = 1;
  } else {
    c->to_read++;
    WAIT_WHILE(c->changing || (c->to_change && !c->ahead));
    c->to_read--;
    if (c->ahead) c->ahead--;
    c->reading++;
  }
  SHARING(unlock);
  return 1;
}

int64_t ds_chan_leave(chan *c, int64_t alone) {
  SHARING(lock);
  if (alone) {
    c->changing = 0;
    c->ahead = c->to_read;
  } else {
    c->reading--;
  }
#ifdef DS_THREADS
  if (threaded && (c->to_change || c->to_read)) pthread_cond_broadcast(&shared);
#endif
  SHARING(unlock);
  using = 0;
  return 1;
}

#ifdef DS_THREADS

/* On a thread: waits until there's a value in `c` or it's closed (`1`), or the thread's task
 * has been cancelled (`0`). */
int64_t ds_chan_block(chan *c) {
  pthread_mutex_lock(&lock);
  if (c->count <= c->claimed && !c->closed) {
    pthread_mutex_unlock(&lock);
    ds_pool_give();
    pthread_mutex_lock(&lock);
  }
  while (c->count <= c->claimed && !c->closed && !ds_thread_stopping(0))
    pthread_cond_wait(&changed, &lock);
  int64_t ok = c->count > c->claimed || c->closed;
  pthread_mutex_unlock(&lock);
  return ok;
}

/* `thread.c`'s, before the first thread starts. */
void ds_chan_threads(void) { threaded = 1; }

/* `thread.c`'s, once a thread's task has been asked to stop: the threads waiting look again. */
void ds_chan_stir(void) {
  if (!threaded) return;
  pthread_mutex_lock(&lock);
  pthread_cond_broadcast(&changed);
  pthread_mutex_unlock(&lock);
}

/* `thread.c`'s, on the main thread once it's been poked: ends the tasks threads have woken.
 * Gives whether there were any. */
int ds_chan_deliver(void) {
  if (!threaded) return 0;
  pthread_mutex_lock(&lock);
  woken *k = woken_head;
  woken_head = woken_tail = NULL;
  pthread_mutex_unlock(&lock);
  int any = 0;
  while (k) {
    woken *next = k->next;
    ds_net_hold();
    ds_net_done(k->task, k->ok);
    free(k);
    k = next;
    any = 1;
  }
  return any;
}
#endif
