/* Threads, for the `thread` module (see docs/design/threads.md). Linked, with `net.c` and
 * `cancel.c` compiled with `DS_THREADS`, into a program that starts one.
 *
 * - A pool of threads, started as they're needed: one for each CPU and at least 4, not counting those
 *   whose function is waiting for something. Jobs wait in a list for one to be free, in the order they
 *   were started.
 * - A job that never ends, as a server's thread, isn't the pool's, where it would take a place for good. It's
 *   started `apart`, on a thread of its own, which is kept for another such job when it's done.
 * - A job is a function of the program's (`entry`), given what the thread's function
 *   captured, and the task to put what it returns in. The
 *   entry does that itself, on its thread, unless the job has been asked to stop by then:
 *   it says which (`ds_thread_store`).
 * - The function's own tasks are its thread's: the entry runs that thread's loop (`net.c`) until
 *   there are none left.
 * - A job that's done goes to the inbox of the loop that started it (`ds_loop_post`). There the
 *   program's `finish` for the job's task ends it: with its value, or cancelled.
 * - Cancelling a job's task (`ds_threads_drop`, from `cancel.c`) asks it to stop: a letter to its
 *   thread's loop cancels the function's tasks there, as soon as they wait, and
 *   `Stop.requested()` says so to one that doesn't. Nothing can stop it from outside, so the task
 *   ends only once the function has returned. A job that hasn't started skips its function. */

#include <pthread.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/resource.h>
#include <unistd.h>

/* `processors.c`'s. */
int64_t ds_thread_processors(void);
void ds_net_hold(void);
void ds_net_release(void);
void ds_loop_post(void *sent);
/* `channel.c`'s, in a program that makes a channel. */
void ds_chan_threads(void) __attribute__((weak));

/* `net.c`'s: what goes to a loop's inbox, and is given to a helper thread. */
typedef struct letter {
  struct letter *next;
  void (*run)(struct letter *), (*open)(struct letter *);
  void *to;
  int64_t awaited;
} letter;
void ds_loop_expect(void *sent, void (*open)(letter *));
void *ds_loop_here(void);
void ds_loop_over(void);
/* `sqlite.c`'s, `window.c`'s and `cancel.c`'s, in a program that has them. */
void ds_sqlite_over(void) __attribute__((weak));
void ds_window_over(void) __attribute__((weak));
void ds_audio_over(void) __attribute__((weak));
void ds_task_root(void) __attribute__((weak));
void ds_task_root_cancel(void) __attribute__((weak));
void ds_task_root_over(void) __attribute__((weak));

typedef double (*entry_fn)(int64_t work, double id, int64_t task);
typedef void (*finish_fn)(void *task, int64_t stored);

typedef struct job {
  letter letter;
  struct job *next;                      /* in the list of those waiting for a thread */
  struct job *next_here, *previous_here; /* in `jobs` */
  struct job *next_live, *previous_live; /* in `live` */
  void *task;
  entry_fn entry;
  finish_fn finish;
  void *work;
  double id;
  atomic_int stop;
  int stored;
  int apart;
  void *at; /* the loop of the thread that runs it, while one does */
} job;

/* Tells a loop that job `id`, which it was running, is to stop. */
typedef struct {
  letter letter;
  double id;
} halt;

static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t work = PTHREAD_COND_INITIALIZER;
static job *work_head, *work_tail;
/* Those this thread has started that aren't over. */
static _Thread_local job *jobs;
/* All that aren't over, whoever started them. */
static job *live;
/* Threads started, those with no job, the most that may run one at once, and jobs waiting for a thread.
 * A thread that's been started or woken counts as having none until it has taken its job, so it's the
 * jobs waiting that say whether another thread is needed. */
static int64_t threads, idle, most;
static _Atomic int64_t queued;
/* Threads whose function is waiting for something, which don't count as running one, and how many there
 * may be besides `most`: each has a pipe, and a program can only have so many files open. */
static _Atomic int64_t asleep;
static int64_t waiting = 256;
static double next_id;
/* Jobs started apart that no thread has taken yet, and threads for those with none. */
static pthread_cond_t apart_work = PTHREAD_COND_INITIALIZER;
static job *apart_head;
static int64_t apart_queued, apart_idle;

/* The job this thread is running. */
static _Thread_local job *current;

static void *must(void *p) {
  if (!p) {
    fputs("duckstruct: out of memory\n", stderr);
    abort();
  }
  return p;
}

/* Free blocks, from one thread to another. The program's pool (`runtime.rs`) keeps what a thread
 * frees for that thread. Where one thread makes what another lets go of, as with all that's
 * captured or returned, one would have more and more while the other goes on making new ones. So a
 * thread gives all it has here now and then (`ds_pool_give`), and one that has none looks here
 * before it makes any (`more_blocks`).
 *
 * For each class (a size) that's a stack of lists. A free block's first word is the next in its
 * list, and the first of each list has the next list in its second: the smallest have two. The
 * lists are short, as a thread takes a whole one: with long ones, those that come next would find
 * none, and make more than are needed, again and again. */
enum { CLASSES = 1024 / 16 + 1, BATCH = 32 };
extern void **ds_pool_lists(void);
extern void ds_pool_ask(void *(*more)(int64_t));
static void *_Atomic given[CLASSES];
static pthread_mutex_t giving = PTHREAD_MUTEX_INITIALIZER;

void ds_pool_give(void) {
  void **lists = ds_pool_lists();
  if (!lists) return;
  /* (Cut up before it has the lock, as that reads each of them.) */
  void **cut[CLASSES], **last[CLASSES];
  for (int class = 0; class < CLASSES; class ++) {
    void **first = cut[class] = lists[class];
    lists[class] = NULL;
    while (first) {
      void **end = first;
      for (int i = 1; i < BATCH && end[0]; i++) end = end[0];
      void **rest = end[0];
      end[0] = NULL;
      first[1] = rest;
      last[class] = first;
      first = rest;
    }
  }
  pthread_mutex_lock(&giving);
  for (int class = 0; class < CLASSES; class ++) {
    if (!cut[class]) continue;
    last[class][1] = given[class];
    given[class] = cut[class];
  }
  pthread_mutex_unlock(&giving);
}

/* A block of `class`, the rest of its list becoming this thread's: NULL if none was given. */
static void *more_blocks(int64_t class) {
  if (!atomic_load_explicit(&given[class], memory_order_relaxed)) return NULL;
  pthread_mutex_lock(&giving);
  void **first = given[class];
  if (first) given[class] = first[1];
  pthread_mutex_unlock(&giving);
  if (first) ds_pool_lists()[class] = first[0];
  return first;
}

/* The function's thread is to stop: what it's waiting for is given up on. */
static void halted(letter *l) {
  halt *h = (halt *)l;
  if (current && current->id == h->id && ds_task_root_cancel) ds_task_root_cancel();
  free(h);
}

/* Whether there's a place for another thread to run a job. With the lock. */
static int place(void) { return threads - idle - asleep < most; }

static void wake_or_grow(void);

/* In the pool's list. With the lock. */
static void enqueue(job *j) {
  j->next = NULL;
  if (work_tail) work_tail->next = j;
  else work_head = j;
  work_tail = j;
  queued++;
  wake_or_grow();
}

/* Runs `j`, whose thread's loop is `here`. With the lock, but not while it runs. */
static void run(job *j, void *here) {
  j->at = here;
  pthread_mutex_unlock(&mutex);
  current = j;
  if (ds_task_root) ds_task_root();
  j->entry((int64_t)(intptr_t)j->work, j->id, (int64_t)(intptr_t)j);
  if (ds_task_root_over) ds_task_root_over();
  ds_loop_over();
  if (ds_sqlite_over) ds_sqlite_over();
  if (ds_window_over) ds_window_over();
  if (ds_audio_over) ds_audio_over();
  current = NULL;
  ds_pool_give();
  pthread_mutex_lock(&mutex);
  j->at = NULL;
  if (j->previous_live) j->previous_live->next_live = j->next_live;
  else live = j->next_live;
  if (j->next_live) j->next_live->previous_live = j->previous_live;
}

/* A thread for jobs started apart. */
static void *worker_apart(void *unused) {
  (void)unused;
  void *here = ds_loop_here();
  pthread_mutex_lock(&mutex);
  for (;;) {
    while (!apart_head) pthread_cond_wait(&apart_work, &mutex);
    job *j = apart_head;
    apart_head = j->next;
    apart_queued--;
    apart_idle--;
    if (!here) {
      /* No more files can be open: the pool will have to do it. */
      j->apart = 0;
      enqueue(j);
      break;
    }
    run(j, here);
    apart_idle++;
    pthread_mutex_unlock(&mutex);
    ds_loop_post(j);
    pthread_mutex_lock(&mutex);
  }
  pthread_mutex_unlock(&mutex);
  return NULL;
}

/* A thread apart for `j`: 0 if there can't be one. With the lock. */
static int start_apart(job *j) {
  if (apart_queued >= apart_idle) {
    pthread_t thread;
    if (pthread_create(&thread, NULL, worker_apart, NULL) != 0) return 0;
    pthread_detach(thread);
    apart_idle++;
  }
  j->next = apart_head;
  apart_head = j;
  apart_queued++;
  pthread_cond_signal(&apart_work);
  return 1;
}

static void *worker(void *unused) {
  (void)unused;
  void *here = ds_loop_here();
  pthread_mutex_lock(&mutex);
  if (!here) {
    /* No more files can be open. The others do without this one, if there are any. */
    if (--threads == 0) {
      perror("duckstruct: a thread couldn't make a pipe");
      abort();
    }
    idle--;
    pthread_mutex_unlock(&mutex);
    return NULL;
  }
  for (;;) {
    while (!work_head || !place()) pthread_cond_wait(&work, &mutex);
    idle--;
    job *j = work_head;
    work_head = j->next;
    if (!work_head) work_tail = NULL;
    queued--;
    run(j, here);
    idle++;
    pthread_mutex_unlock(&mutex);
    ds_loop_post(j);
    pthread_mutex_lock(&mutex);
  }
  return NULL;
}

/* Set, on the main thread, before the first thread starts: counts are changed atomically from then. */
int ds_counts_shared;

static void setup(void) {
  ds_counts_shared = 1;
  int64_t cpus = ds_thread_processors();
  most = cpus > 4 ? cpus : 4;
  struct rlimit files;
  if (getrlimit(RLIMIT_NOFILE, &files) == 0 && files.rlim_cur / 4 < (rlim_t)waiting)
    waiting = (int64_t)(files.rlim_cur / 4);
  ds_pool_ask(more_blocks);
  if (ds_chan_threads) ds_chan_threads();
}

/* A job has come, or a place: a thread for it, if there's both. With the lock. */
static void wake_or_grow(void) {
  if (!queued || !place()) return;
  pthread_cond_signal(&work);
  /* (Those with no job will take one.) */
  while (queued > idle && threads - asleep < most && threads < most + waiting) {
    pthread_t thread;
    if (pthread_create(&thread, NULL, worker, NULL) != 0) {
      if (threads > 0) return;
      perror("duckstruct: the thread runtime couldn't start a thread");
      abort();
    }
    pthread_detach(thread);
    threads++;
    idle++;
  }
}

/* `net.c`'s, on a job's thread: its function waits from here on (`waits`), so another thread may have
 * its place, or goes on. (Either this sees a job that's just been put in the list, or whoever put it there
 * sees this.) */
void ds_thread_waits(int waits) {
  if (current->apart) return;
  if (!waits) {
    asleep--;
    return;
  }
  asleep++;
  if (!queued) return;
  pthread_mutex_lock(&mutex);
  wake_or_grow();
  pthread_mutex_unlock(&mutex);
}

/* The job is over, back on the loop that started it: its task ends. */
static void over(letter *l) {
  job *j = (job *)l;
  if (j->previous_here) j->previous_here->next_here = j->next_here;
  else jobs = j->next_here;
  if (j->next_here) j->next_here->previous_here = j->previous_here;
  ds_net_release();
  j->finish(j->task, j->stored);
  free(j);
}

/* `thread::thread`: runs `entry(work, id, job)` on a thread, then `finish(task, stored)` here.
 * `task` is the runtime's reference, which `finish` gives up. `apart` has it on a thread that isn't
 * the pool's. */
void ds_thread_start(void *task, entry_fn entry, finish_fn finish, void *work_given, int64_t apart) {
  ds_net_hold();
  static pthread_once_t once = PTHREAD_ONCE_INIT;
  pthread_once(&once, setup);
  job *j = must(calloc(1, sizeof *j));
  j->task = task;
  j->entry = entry;
  j->finish = finish;
  j->work = work_given;
  j->apart = apart != 0;
  j->next_here = jobs;
  if (jobs) jobs->previous_here = j;
  jobs = j;
  ds_loop_expect(j, over);
  pthread_mutex_lock(&mutex);
  j->id = ++next_id;
  j->next_live = live;
  if (live) live->previous_live = j;
  live = j;
  if (!j->apart || !start_apart(j)) {
    j->apart = 0;
    enqueue(j);
  }
  pthread_mutex_unlock(&mutex);
}

/* Whether the task of job `id` has been cancelled (`Stop.requested()`). One that's over hasn't: nobody
 * is left to be told. */
int64_t ds_thread_stopping(double id) {
  if (current && current->id == id) return atomic_load(&current->stop);
  pthread_mutex_lock(&mutex);
  job *j = live;
  while (j && j->id != id) j = j->next_live;
  int64_t stop = j && atomic_load(&j->stop);
  pthread_mutex_unlock(&mutex);
  return stop;
}

/* Whether this is one of the pool's threads, running a job. */
int ds_thread_on_worker(void) { return current != NULL; }

/* On a job's thread, from its entry: its task has been given its value, unless it's been
 * cancelled, when it gives `0` and the entry drops the value instead. Decided once: what's
 * stored is the task's, however late the cancelling comes. */
int64_t ds_thread_store(int64_t of) {
  job *j = (job *)(intptr_t)of;
  pthread_mutex_lock(&mutex);
  j->stored = !atomic_load(&j->stop);
  pthread_mutex_unlock(&mutex);
  return j->stored;
}

/* On a job's thread, from its entry: where the task's value goes. */
void *ds_thread_task(int64_t of) { return ((job *)(intptr_t)of)->task; }

/* `cancel.c` gives up on `task`: if it's a job's, the job is asked to stop, and `1` says the
 * task will end once it has. */
int ds_threads_drop(void *task) {
  job *j = jobs;
  while (j && j->task != task) j = j->next_here;
  if (!j) return 0;
  pthread_mutex_lock(&mutex);
  int asked = atomic_exchange(&j->stop, 1);
  void *at = j->at;
  pthread_mutex_unlock(&mutex);
  if (at && !asked) {
    halt *h = must(calloc(1, sizeof *h));
    h->letter.to = at;
    h->letter.open = halted;
    h->id = j->id;
    ds_loop_post(h);
  }
  return 1;
}
