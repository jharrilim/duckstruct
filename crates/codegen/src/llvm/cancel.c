/* Cancelling tasks (see docs/design/cancelling.md). Linked, with the `net` runtime compiled
 * with `DS_CANCEL`, into a program that can cancel one: that can reach `time`'s `within`.
 * All of it is about one loop's tasks (`net.c`), on that loop's thread.
 *
 * - Each running task has a record: the task that was running when it started, and those it
 *   has started, in order. A task's block is counted, and the last word of its header, which
 *   is an array's capacity, holds its record. A task that has ended has none.
 * - Cancelling one marks it, and those it started, and ends what each is waiting for. The
 *   code after each `await` asks (`ds_task_stopped`), and leaves if its task is marked: what
 *   it opened is closed, and it ends without a value. Nothing is freed from here.
 * - A task that ends hands those it started that are still going to the one that started it,
 *   which may have been given them.
 * - The tasks a runtime makes for what the system does (a read, a timer) have records like
 *   any other, but no code of their own: cancelling one takes it out of whatever it's in.
 * - A `race` (`task`'s) is one of those: it ends when the first of its tasks does, and
 *   cancels the rest. Cancelling it cancels them all.
 * - A thread's task (`thread.c`, in a program compiled with `DS_THREADS`) can't be stopped
 *   from here: it's asked to, and ends once its function has returned. A `within` whose time
 *   is up, or a race that's decided, waits for the threads its cancelling asked (`later`), so
 *   what's cancelled has stopped by the time it ends, as for the rest. */

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>

/* A task's block, from where its pointer points. The result comes after. */
enum { RUNNING = 0, DONE = 1, CANCELLED = 2 };
typedef struct node {
  void *handle;
  struct node *next;
} node;
typedef struct {
  int64_t state;
  node *waiters; /* the code to go on with once it ends */
} task;

struct watch;
struct racer;
typedef struct record {
  task *task;
  struct record *starter, *first, *last, *next, *previous;
  /* While its code waits: for which task, and what to go on with. */
  task *waits_for;
  void *handle;
  int cancelled;
  struct watch *watches; /* who gives up on it, and when */
  struct watch *gives_up; /* for a `within`'s own task: what it's waiting for */
  struct racer *racers;   /* the races it's in */
  struct racer *race;     /* for a race's own task: those in it, until it's decided */
  int decided;
} record;

/* One task in a race: the `index`th of those in `race`. */
typedef struct racer {
  struct racer *next_on; /* the next in a race on the same task */
  struct racer *next;    /* the next in the same race */
  record *on, *race;
  double index;
} racer;

/* A `within`: `leaf` ends when `on` does, or when its time is up. An `until_signal` is one
 * with no time (`signals.c`), whose `n` is the signal that came, for its `leaf`. */
typedef struct watch {
  int64_t place; /* `net`'s: where its timer is */
  struct watch *next;
  record *on, *leaf;
  double n;
} watch;

/* The program's side. */
extern void ds_ready_push_node(void *node);

/* The `net` runtime's. */
void ds_net_hold(void);
void ds_net_done(void *task, int ok);
void ds_net_time(void *watch, double ms);
void ds_net_untime(void *watch);
void ds_net_drop(void *task);
void ds_net_end_with(void *task, int ok, double n, const char *text);
#ifdef DS_SIGNALS
/* `signals.c`'s: an `until_signal` waits for the signals in `mask`, or is over. */
void ds_signals_until(void *watch, double mask);
void ds_signals_unwatch(void *watch);
#endif

#ifdef DS_THREADS
#define PER_LOOP _Thread_local
#else
#define PER_LOOP
#endif

static PER_LOOP record *current;
/* On a thread of `thread.c`'s, what starts all that its function does (`ds_task_root`). */
static PER_LOOP record *root;

#ifdef DS_THREADS
static void cancel(record *r);
static void unlink_from_starter(record *r);

/* `thread.c`'s, before a thread runs a function: what it starts is started by a record with no task, so
 * that all of it can be cancelled (`ds_task_root_cancel`), until it has ended. */
void ds_task_root(void) {
  root = calloc(1, sizeof *root);
  if (!root) abort();
  current = root;
}

void ds_task_root_cancel(void) {
  for (record *child = root->first; child; child = child->next) cancel(child);
}

void ds_task_root_over(void) {
  while (root->first) unlink_from_starter(root->first);
  free(root);
  root = current = NULL;
}

/* `thread.c`'s: asks `task`'s thread to stop, if it's a thread's: `1` then. */
int ds_threads_drop(void *task);

/* A `within`'s or a race's end, put off until the threads' tasks a cancelling asked to stop
 * have ended. */
typedef struct later {
  struct later *next;
  void **tasks;
  int64_t count, left;
  void *leaf;
  int ok, with_n;
  double n;
} later;
static PER_LOOP later *laters;
/* While cancelling: where the threads' tasks it asks to stop go. */
static PER_LOOP later *sweep;

static void ask_later(void *t) {
  later *l = sweep;
  if (!l) return;
  void **grown = realloc(l->tasks, (size_t)(l->count + 1) * sizeof *grown);
  if (!grown) abort();
  l->tasks = grown;
  l->tasks[l->count++] = t;
  l->left++;
}
#endif

/* Ends `leaf`: `ok`, and with `n` if `with_n`. */
static void end_leaf(void *leaf, int ok, double n, int with_n) {
  if (with_n) ds_net_end_with(leaf, ok, n, "");
  else ds_net_done(leaf, ok);
}

#ifdef DS_THREADS
/* Starts collecting what a cancelling asks threads to: gives where it was collected before. */
static later *collect(void) {
  later *outer = sweep;
  sweep = calloc(1, sizeof *sweep);
  if (!sweep) abort();
  return outer;
}

/* Ends `leaf` now, or once the threads collected since `collect` have stopped. */
static void end_after(later *outer, void *leaf, int ok, double n, int with_n) {
  later *l = sweep;
  sweep = outer;
  if (l->left == 0) {
    free(l->tasks);
    free(l);
    end_leaf(leaf, ok, n, with_n);
    return;
  }
  l->leaf = leaf;
  l->ok = ok;
  l->n = n;
  l->with_n = with_n;
  l->next = laters;
  laters = l;
}

/* `t` has ended: what waited for it and others may end too. */
static void ended_for_laters(void *t) {
  for (later **at = &laters; *at;) {
    later *l = *at;
    for (int64_t i = 0; i < l->count; i++) {
      if (l->tasks[i] != t) continue;
      l->tasks[i] = NULL;
      l->left--;
    }
    if (l->left > 0) {
      at = &l->next;
      continue;
    }
    *at = l->next;
    end_leaf(l->leaf, l->ok, l->n, l->with_n);
    free(l->tasks);
    free(l);
  }
}
#else
typedef int later;
static later *collect(void) { return NULL; }
static void end_after(later *outer, void *leaf, int ok, double n, int with_n) {
  (void)outer;
  end_leaf(leaf, ok, n, with_n);
}
#endif

static record **record_of(void *t) { return (record **)t - 1; }

static void unlink_from_starter(record *r) {
  record *s = r->starter;
  if (!s) return;
  if (r->previous) r->previous->next = r->next;
  else s->first = r->next;
  if (r->next) r->next->previous = r->previous;
  else s->last = r->previous;
  r->starter = r->next = r->previous = NULL;
}

static void link_to(record *r, record *starter) {
  r->starter = starter;
  if (!starter) return;
  r->previous = starter->last;
  if (starter->last) starter->last->next = r;
  else starter->first = r;
  starter->last = r;
}

/* Records of tasks that have ended, for the next ones: most tasks end right away, and there can be dozens for each
 * thing a program does. No more are kept than this, as there may have been a great many at once. With a sanitizer it's none,
 * so that it sees one that's used too late. */
#if defined(__SANITIZE_ADDRESS__) || defined(__SANITIZE_THREAD__)
enum { MOST_SPARE = 0 };
#elif defined(__has_feature)
#if __has_feature(address_sanitizer) || __has_feature(thread_sanitizer)
enum { MOST_SPARE = 0 };
#else
enum { MOST_SPARE = 1024 };
#endif
#else
enum { MOST_SPARE = 1024 };
#endif
static PER_LOOP record *spare;
static PER_LOOP int spares;

/* A task has been made, by the one that's running. */
void ds_task_started(void *t) {
  record *r = spare;
  if (r) {
    spare = r->next;
    spares--;
    *r = (record){0};
  } else {
    r = calloc(1, sizeof *r);
    if (!r) abort();
  }
  r->task = t;
  link_to(r, current);
  *record_of(t) = r;
}

/* `t`'s code is running, until `ds_task_leave` with what this gives: who was before. */
void *ds_task_enter(void *t) {
  record *before = current;
  current = *record_of(t);
  return before;
}

void ds_task_leave(void *before) { current = before; }

void *ds_task_current(void) { return current; }

/* The running task takes `t` as one it started, so cancelling it cancels `t`: for one that
 * only converts `t`'s value. */
void ds_task_adopt(void *t) {
  record *r = *record_of(t);
  if (!r || !current || r == current) return;
  unlink_from_starter(r);
  link_to(r, current);
}

/* Nobody will wait for `t`: it goes on whatever happens to who started it. (But for a thread of
 * `thread.c`'s: that stops with all it's running.) */
void ds_task_let_go(void *t) {
  record *r = *record_of(t);
  if (!r) return;
  unlink_from_starter(r);
  link_to(r, root);
}

static void forget(watch *w) {
  watch **at = &w->on->watches;
  while (*at != w) at = &(*at)->next;
  *at = w->next;
  w->leaf->gives_up = NULL;
  ds_net_untime(w);
#ifdef DS_SIGNALS
  ds_signals_unwatch(w);
#endif
}

static void cancel(record *r);

/* Race `race` is over: those in it are no longer, and are cancelled, but for `winner`. */
static void end_race(record *race, record *winner) {
  race->decided = 1;
  racer *x = race->race;
  race->race = NULL;
  /* All out first: cancelling one doesn't end it, but leaves nothing to undo. */
  for (racer *y = x; y; y = y->next) {
    racer **at = &y->on->racers;
    while (*at != y) at = &(*at)->next_on;
    *at = y->next_on;
  }
  while (x) {
    racer *next = x->next;
    if (x->on != winner) cancel(x->on);
    free(x);
    x = next;
  }
}

/* `t` is ending, with a value or not. */
void ds_task_ended(void *t) {
#ifdef DS_THREADS
  ended_for_laters(t);
#endif
  record *r = *record_of(t);
  if (!r) return;
  /* It wins the races it's in. Those cancelled go on before whoever waits for the race, as
   * its end is only queued. */
  while (r->racers) {
    racer *x = r->racers;
    record *race = x->race;
    double index = x->index;
    later *outer = collect();
    end_race(race, r);
    end_after(outer, race->task, 1, index, 1);
  }
  while (r->first) {
    record *child = r->first;
    unlink_from_starter(child);
    link_to(child, r->starter);
  }
  while (r->watches) {
    watch *w = r->watches;
    void *leaf = w->leaf->task;
    forget(w);
    free(w);
    ds_net_done(leaf, 1);
  }
  unlink_from_starter(r);
  if (current == r) current = NULL;
  *record_of(t) = NULL;
  if (spares >= MOST_SPARE) {
    free(r);
    return;
  }
  r->next = spare;
  spare = r;
  spares++;
}

/* The running code, with `handle`, is about to wait for `t`, which hasn't ended. */
void ds_task_waits(void *t, void *handle) {
  if (!current) return;
  current->waits_for = t;
  current->handle = handle;
}

static void cancel(record *r) {
  if (r->cancelled) return;
  r->cancelled = 1;
  /* Those it started go on first, so what's open inside closes before what's outside. Nothing
   * here ends a task, so the list stays as it is. */
  for (record *child = r->first; child; child = child->next) cancel(child);
  if (r->gives_up) {
    watch *w = r->gives_up;
    forget(w);
    free(w);
    ds_net_done(r->task, 0);
  } else if (r->race) {
    /* A race no task has won: they're all cancelled. */
    end_race(r, NULL);
    ds_net_done(r->task, 0);
  } else if (r->decided) {
    /* A race that's over, though its end hasn't come yet: it comes as it is. */
  } else if (r->waits_for) {
    /* Its code goes on now, rather than when what it's waiting for ends. (If that has ended,
     * it's going on already.) */
    for (node **at = &r->waits_for->waiters; *at; at = &(*at)->next) {
      if ((*at)->handle != r->handle) continue;
      node *n = *at;
      *at = n->next;
      n->next = NULL;
      ds_ready_push_node(n);
      break;
    }
    r->waits_for = NULL;
  } else {
#ifdef DS_THREADS
    /* A thread's: asked to stop, it ends once it has. */
    if (ds_threads_drop(r->task)) {
      ask_later(r->task);
      return;
    }
#endif
    /* Something the system does, if it's that. */
    ds_net_drop(r->task);
  }
}

/* The running code has waited for `t`, which has ended: whether to leave, as its task has
 * been cancelled, or `t` was, so there's no value to go on with. */
int ds_task_stopped(void *t) {
  if (!current) return 0;
  current->waits_for = NULL;
  if (((task *)t)->state == CANCELLED) cancel(current);
  return current->cancelled;
}

/* Where `t` was waited for with nobody to tell: the program ends if it was cancelled. */
void ds_task_lost(void *t) {
  if (((task *)t)->state != CANCELLED) return;
  fflush(NULL);
  fputs("waited for a task that was cancelled\n", stderr);
  _exit(1);
}

/* Ends `leaf` when `t` does, or after `ms` milliseconds, with `t` cancelled. With `ms` below 0,
 * when one of the signals in the mask `-ms` comes instead (`until_signal`). */
void ds_task_within(void *leaf, double ms, void *t) {
  ds_net_hold();
  record *on = *record_of(t);
  if (!on) {
    ds_net_done(leaf, 1);
    return;
  }
  watch *w = calloc(1, sizeof *w);
  if (!w) abort();
  w->on = on;
  w->leaf = *record_of(leaf);
  w->leaf->gives_up = w;
  w->next = on->watches;
  on->watches = w;
#ifdef DS_SIGNALS
  if (ms < 0) {
    ds_signals_until(w, -ms);
    return;
  }
#endif
  ds_net_time(w, ms);
}

#ifdef DS_SIGNALS
/* `signals.c` says signal `n` has come for an `until_signal`: its time is up now, so it gives
 * up as a `within` does, only between two waits. */
void ds_task_give_up(void *of, double n) {
  watch *w = of;
  w->n = n;
  ds_signals_unwatch(w);
  ds_net_untime(w);
  ds_net_time(w, 0);
}
#endif

/* `net` says the time is up (its timer is gone already). Those cancelled go on before
 * whoever waits for `leaf`, so what they opened is closed by then. */
void ds_out_of_time(void *of) {
  watch *w = of;
  record *on = w->on;
  void *leaf = w->leaf->task;
  double n = w->n;
  forget(w);
  free(w);
  later *outer = collect();
  cancel(on);
#ifdef DS_SIGNALS
  if (n != 0) {
    end_after(outer, leaf, 0, n, 1);
    return;
  }
#endif
  end_after(outer, leaf, 0, 0, 0);
}

/* `leaf` is a race (`task`'s `race`), which `ds_task_race_add` puts tasks in. */
void ds_task_race(void *leaf) {
  ds_net_hold();
  (void)leaf;
}

/* Puts `t` in race `leaf`, as its `index`th: one that's ended already wins it, and one put
 * in a race that's over is cancelled at once. */
void ds_task_race_add(void *leaf, void *t, double index) {
  record *race = *record_of(leaf);
  record *on = *record_of(t);
  if (!race || race->decided) {
    if (on) cancel(on);
    return;
  }
  if (!on) {
    end_race(race, NULL);
    ds_net_end_with(leaf, 1, index, "");
    return;
  }
  racer *x = calloc(1, sizeof *x);
  if (!x) abort();
  x->on = on;
  x->race = race;
  x->index = index;
  x->next_on = on->racers;
  on->racers = x;
  /* At the end, so they're cancelled in order. */
  racer **at = &race->race;
  while (*at) at = &(*at)->next;
  *at = x;
}
