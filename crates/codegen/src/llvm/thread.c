/* Threads, for the `thread` module (see docs/design/threads.md). Linked, with `net.c` and
 * `cancel.c` compiled with `DS_THREADS`, into a program that starts one.
 *
 * - A pool of threads, one for each CPU and at least 4, started as they're needed. (At least
 *   4, as a thread waiting for a channel holds its thread while it waits.) Jobs wait in a list for
 *   one to be free, in the order they were started.
 * - A job is a function of the program's (`entry`), given what the thread's function
 *   captured, and the task to put what it returns in. The
 *   entry does that itself, on its thread, unless the job has been asked to stop by then:
 *   it says which (`ds_thread_stored`).
 * - A job that's done goes to the inbox of the loop that started it (`ds_loop_post`). There the
 *   program's `finish` for the job's task ends it: with its value, or cancelled.
 * - Cancelling a job's task (`ds_threads_drop`, from `cancel.c`) asks it to stop: the thread's
 *   function sees that with `Stop.requested()`. Nothing can stop it from outside, so the task
 *   ends only once the function has returned. A job that hasn't started skips its function.
 * - `time::sleep` on a job's thread waits on a condition variable that's broadcast when a job
 *   is asked to stop (`ds_thread_sleep`), so cancelling wakes it.
 * - A thread that sends to a channel a task is waiting for has that task's own loop end it
 *   (`channel.c`). */

#include <errno.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#include <unistd.h>

void ds_net_hold(void);
void ds_net_release(void);
void ds_loop_post(void *sent);
/* `channel.c`'s, in a program that makes a channel. */
void ds_chan_stir(void) __attribute__((weak));
void ds_chan_threads(void) __attribute__((weak));

/* `net.c`'s: what goes to a loop's inbox, and is given to a helper thread. */
typedef struct letter {
  struct letter *next;
  void (*run)(struct letter *), (*open)(struct letter *);
  void *to;
  int64_t awaited;
} letter;
void ds_loop_expect(void *sent, void (*open)(letter *));

typedef double (*entry_fn)(int64_t work, double id, int64_t task);
typedef void (*finish_fn)(void *task, int64_t stored);

typedef struct job {
  letter letter;
  struct job *next;                      /* in the list of those waiting for a thread */
  struct job *next_here, *previous_here; /* in `jobs` */
  void *task;
  entry_fn entry;
  finish_fn finish;
  void *work;
  double id;
  atomic_int stop;
  int stored;
} job;

static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t work = PTHREAD_COND_INITIALIZER;
/* Broadcast when a job is asked to stop, for those sleeping (`ds_thread_sleep`). Timed on the
 * monotonic clock, set up with the pool. */
static pthread_cond_t stopped;
static job *work_head, *work_tail;
/* Those this thread has started that aren't over. */
static _Thread_local job *jobs;
/* Threads started, those waiting for a job, the most there may be, and jobs waiting for one. A
 * thread that's been woken still counts as waiting until it has taken its job, so it's the
 * jobs waiting that say whether another thread is needed. */
static int64_t threads, idle, most, queued;
static double next_id;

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

static void *worker(void *unused) {
  (void)unused;
  for (;;) {
    pthread_mutex_lock(&mutex);
    idle++;
    while (!work_head) pthread_cond_wait(&work, &mutex);
    idle--;
    job *j = work_head;
    work_head = j->next;
    if (!work_head) work_tail = NULL;
    queued--;
    pthread_mutex_unlock(&mutex);
    current = j;
    j->entry((int64_t)(intptr_t)j->work, j->id, (int64_t)(intptr_t)j);
    current = NULL;
    ds_pool_give();
    ds_loop_post(j);
  }
  return NULL;
}

static void setup(void) {
  long cpus = sysconf(_SC_NPROCESSORS_ONLN);
  most = cpus > 4 ? cpus : 4;
  ds_pool_ask(more_blocks);
  if (ds_chan_threads) ds_chan_threads();
  pthread_condattr_t attr;
  pthread_condattr_init(&attr);
  pthread_condattr_setclock(&attr, CLOCK_MONOTONIC);
  pthread_cond_init(&stopped, &attr);
  pthread_condattr_destroy(&attr);
}

/* Another thread, if there are more jobs waiting than threads to take them and there's room
 * for one. With the lock. */
static void grow(void) {
  if (queued <= idle || threads == most) return;
  pthread_t thread;
  if (pthread_create(&thread, NULL, worker, NULL) != 0) {
    if (threads > 0) return;
    perror("duckstruct: the thread runtime couldn't start a thread");
    abort();
  }
  pthread_detach(thread);
  threads++;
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
 * `task` is the runtime's reference, which `finish` gives up. */
void ds_thread_start(void *task, entry_fn entry, finish_fn finish, void *work_given) {
  ds_net_hold();
  static pthread_once_t once = PTHREAD_ONCE_INIT;
  pthread_once(&once, setup);
  job *j = must(calloc(1, sizeof *j));
  j->task = task;
  j->entry = entry;
  j->finish = finish;
  j->work = work_given;
  j->next_here = jobs;
  if (jobs) jobs->previous_here = j;
  jobs = j;
  ds_loop_expect(j, over);
  pthread_mutex_lock(&mutex);
  j->id = ++next_id;
  if (work_tail) work_tail->next = j;
  else work_head = j;
  work_tail = j;
  queued++;
  grow();
  pthread_cond_signal(&work);
  pthread_mutex_unlock(&mutex);
}

/* On a job's thread: whether its task has been cancelled (`Stop.requested()`). */
int64_t ds_thread_stopping(double id) {
  (void)id;
  return current != NULL && atomic_load(&current->stop);
}

/* On a job's thread, `time::sleep`: waits `ms` milliseconds, unless its task is cancelled
 * first, when it gives 0 at once. */
int64_t ds_thread_sleep(double ms) {
  if (current == NULL) return 1;
  struct timespec until;
  clock_gettime(CLOCK_MONOTONIC, &until);
  if (ms > 0) {
    double whole = ms / 1000.0;
    until.tv_sec += (time_t)whole;
    until.tv_nsec += (long)((whole - (double)(time_t)whole) * 1e9);
    if (until.tv_nsec >= 1000000000L) until.tv_sec++, until.tv_nsec -= 1000000000L;
  }
  pthread_mutex_lock(&mutex);
  int timed_out = 0;
  while (!atomic_load(&current->stop) && !timed_out)
    timed_out = pthread_cond_timedwait(&stopped, &mutex, &until) == ETIMEDOUT;
  int64_t slept = !atomic_load(&current->stop);
  pthread_mutex_unlock(&mutex);
  return slept;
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
  atomic_store(&j->stop, 1);
  pthread_cond_broadcast(&stopped);
  pthread_mutex_unlock(&mutex);
  /* One blocked waiting for a channel looks again, to see it's been stopped. */
  if (ds_chan_stir) ds_chan_stir();
  return 1;
}
