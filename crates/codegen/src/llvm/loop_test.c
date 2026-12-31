// A test of `net.c`, `files.c` and `channel.c` compiled with `DS_THREADS`, run by
// `llvm_loops_keep_to_themselves` in `tests.rs`: several threads, each with a loop of its own, use all
// that comes to a loop's inbox and all that a loop keeps, at once. What's done is ended on the thread
// that asked for it, and is what it asked for.

#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

enum { LOOPS = 6, ROUNDS = 60, OPEN = 9, H_READ_AT = 104, H_WRITE_AT = 105 };

#define CHECK(is)                                                                   \
  do {                                                                              \
    if (!(is)) {                                                                    \
      fprintf(stderr, "loop_test.c:%d: not so: %s (loop %d)\n", __LINE__, #is, me); \
      _exit(1);                                                                     \
    }                                                                               \
  } while (0)

typedef struct {
  int64_t size;
  void (*drop)(const void *value);
} Types;

int ds_net_wait(void);
int64_t ds_net_pending(void);
void ds_net_sleep(void *task, double ms);
void ds_net_listen(void *task, const void *host, const void *port);
void ds_net_connect(void *task, const void *host, const void *port, double ms);
void ds_net_accept(void *task, double handle);
void ds_net_read(void *task, double handle, double mode, double n);
void ds_net_write(void *task, double handle, const void *data);
double ds_net_close(double handle);
void *ds_net_address(double handle, double peer);
void ds_net_lookup(void *task, const void *host);
void ds_net_fs(void *task, double what, const void *path, const void *arg, const void *data);
void ds_net_fh(void *task, double what, double id, double a, double b, const void *data);
double ds_net_fh_close(double id);
void *ds_chan_new(char *(*alloc)(int64_t, int64_t, int64_t));
int64_t ds_chan_send(void *c, const Types *types, void *value);
int64_t ds_chan_claim(void *c);
void ds_chan_take(void *c, void *out);
void ds_chan_wait(void *c, void *task);
int ds_chan_drop(void *task);
void ds_chan_threads(void);

static _Thread_local int me;

// The program's side.
typedef struct {
  int owner, done;
  int64_t ok;
  double n;
  char data[32];
} task;

static char *block(const char *text, int64_t length) {
  int64_t *b = calloc(1, (size_t)length + 25);
  b[0] = 1;
  b[1] = b[2] = length;
  memcpy(b + 3, text, (size_t)length);
  return (char *)(b + 3);
}
static void drop(void *b) { free((int64_t *)b - 3); }
void *ds_net_block(const char *text, int64_t length) { return block(text, length); }
void ds_net_mapped(void *mapped) { (void)mapped; }

void ds_net_finish(void *of, int64_t ok, double n, void *data, void *text) {
  task *t = of;
  CHECK(t->owner == me && !t->done);
  t->ok = ok;
  t->n = n;
  snprintf(t->data, sizeof t->data, "%s", (char *)data);
  t->done = 1;
  drop(data);
  drop(text);
}

void ds_net_release(void);

// `thread.c`'s: every loop here is one of its threads'.
int ds_thread_on_worker(void) { return 1; }
void ds_pool_give(void) {}
void ds_thread_waits(int waits) { (void)waits; }

static task *asked(task *t) {
  *t = (task){.owner = me};
  return t;
}
static void until(task *t) {
  while (!t->done) ds_net_wait();
}
static char *zeroed(int64_t bytes, int64_t length, int64_t capacity) {
  (void)length, (void)capacity;
  return calloc(1, (size_t)bytes);
}

static void *channels[LOOPS];
static const Types numbers = {.size = 8};
static char *localhost, *any_port, *nothing;

static void *loop(void *of) {
  me = (int)(intptr_t)of;
  char name[64], said[32];
  snprintf(name, sizeof name, "loop%d.txt", me);
  char *path = block(name, (int64_t)strlen(name)), *flags = block("u+", 2);
  for (int64_t round = 0; round < ROUNDS; round++) {
    // A timer that goes on through everything else.
    task slow, t, u;
    ds_net_sleep(asked(&slow), 2);

    // A connection to itself, by a name another thread looks up.
    ds_net_listen(asked(&t), localhost, any_port);
    until(&t);
    CHECK(t.ok);
    double listener = t.n;
    char *address = ds_net_address(listener, 0), *port = strrchr(address, ':') + 1;
    char *port_block = block(port, (int64_t)strlen(port));
    task connected, accepted;
    ds_net_connect(asked(&connected), localhost, port_block, 0);
    ds_net_accept(asked(&accepted), listener);
    until(&connected);
    until(&accepted);
    CHECK(connected.ok && accepted.ok);
    snprintf(said, sizeof said, "%d:%d", me, (int)round);
    char *data = block(said, (int64_t)strlen(said));
    ds_net_read(asked(&t), accepted.n, 0, 100);
    ds_net_write(asked(&u), connected.n, data);
    until(&t);
    until(&u);
    CHECK(t.ok && u.ok && !strcmp(t.data, said));
    ds_net_close(connected.n);
    ds_net_close(accepted.n);
    ds_net_close(listener);
    drop(address);
    drop(port_block);

    // Files, which one helper does for all.
    ds_net_fs(asked(&t), OPEN, path, flags, nothing);
    until(&t);
    CHECK(t.ok);
    double file = t.n;
    ds_net_fh(asked(&u), H_WRITE_AT, file, 0, 0, data);
    ds_net_fh(asked(&t), H_READ_AT, file, 0, 31, nothing);
    CHECK(ds_net_fh_close(file) == 1 && ds_net_fh_close(file) == 0);
    until(&t);
    CHECK(u.done && u.ok && t.ok && !strcmp(t.data, said));
    drop(data);

    // Around the loops, each waking the next.
    int64_t number = me * 1000 + round, came;
    ds_chan_wait(channels[me], asked(&t));
    task given_up;
    ds_chan_wait(channels[me], asked(&given_up));
    ds_chan_send(channels[(me + 1) % LOOPS], &numbers, &number);
    until(&t);
    CHECK(ds_chan_claim(channels[me]));
    ds_chan_take(channels[me], &came);
    CHECK(came == (me + LOOPS - 1) % LOOPS * 1000 + round);
    // One that has been given up on doesn't end, even if it's been woken since.
    if (!given_up.done && ds_chan_drop(&given_up)) ds_net_release();
    else until(&given_up);

    ds_net_lookup(asked(&t), localhost);
    until(&t);
    CHECK(t.ok);
    until(&slow);
    CHECK(ds_net_pending() == 0);
  }
  unlink(name);
  drop(path);
  drop(flags);
  return NULL;
}

int main(void) {
  localhost = block("localhost", 9);
  any_port = block("0", 1);
  nothing = block("", 0);
  ds_chan_threads();
  pthread_t threads[LOOPS];
  for (int i = 0; i < LOOPS; i++) channels[i] = ds_chan_new(zeroed);
  for (int i = 0; i < LOOPS; i++) pthread_create(&threads[i], NULL, loop, (void *)(intptr_t)i);
  for (int i = 0; i < LOOPS; i++) pthread_join(threads[i], NULL);
  puts("ok");
  return 0;
}
