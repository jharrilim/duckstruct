// The `testing` module's runtime: whose turn it is among a file's tests. `testing.js` is the
// same for JavaScript, and what both print is read by `ds test`
// (crates/cli/src/commands/test.rs). Its tasks are finished by the `net` runtime, `net.c`.

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// `net.c`'s: a task is waiting, and it's done.
void ds_net_hold(void);
void ds_net_done(void *task, int ok);

enum { CASE = 0, GROUP = 1, AFTER = 2, BENCHMARK = 3 };

typedef struct {
  char *name;
  int what;
  void *task;
} Added;

typedef struct {
  Added *all;
  int64_t count, room;
} List;

// A group around what's going on: the tests and groups added to it, how many have had their
// turn, and what to do after them.
typedef struct {
  char *path;
  List added, after;
  int64_t next;
} Group;

static Group *groups;
static int64_t depth, group_room;
static bool collecting = true, running;
// How many tests have been reached, and how many `with let`s the code is in.
static int64_t count;
// (Each thread's: a test's threads can use `with let` too, though only the main one adds tests.)
static _Thread_local int64_t within;

static void *must(void *p) {
  if (!p) {
    fputs("out of memory\n", stderr);
    exit(1);
  }
  return p;
}

static const char *setting(const char *name) {
  const char *value = getenv(name);
  return value ? value : "";
}

static char *joined(const char *a, const char *b) {
  size_t size = strlen(a) + strlen(b) + 1;
  char *out = must(malloc(size));
  snprintf(out, size, "%s%s", a, b);
  return out;
}

static void open_group(char *path) {
  if (depth == group_room) {
    group_room = group_room ? group_room * 2 : 8;
    groups = must(realloc(groups, (size_t)group_room * sizeof(Group)));
  }
  groups[depth++] = (Group){.path = path};
}

static void add(List *list, Added it) {
  if (list->count == list->room) {
    list->room = list->room ? list->room * 2 : 8;
    list->all = must(realloc(list->all, (size_t)list->room * sizeof(Added)));
  }
  list->all[list->count++] = it;
}

static void stop(const char *before, const char *name, const char *after) {
  fflush(stdout);
  fprintf(stderr, "%s%s%s\n", before, name, after);
  exit(1);
}

// `ds bench` runs benchmarks, and `ds test` tests.
static void check_kind(const char *name, double what) {
  bool benchmarks = *setting("DS_TEST_BENCHMARKS") != 0;
  if (what == CASE && benchmarks) {
    stop("`", name, "` is a test, which `ds bench` doesn't run: add a benchmark, with `bench::case`");
  }
  if (what == BENCHMARK && !benchmarks) {
    stop("`", name, "` is a benchmark, which only `ds bench` runs: add a test, with `testing::case`");
  }
}

// Its own lines start with the word `ds test` gave it. They're sent at once, as a test may
// end the program before anything else is.
static void say(const char *line, const char *name) {
  printf("%s %s%s\n", setting("DS_TEST_WORD"), line, name);
  fflush(stdout);
}

static void advance(void) {
  for (;;) {
    Group *group = &groups[depth - 1];
    if (group->next < group->added.count) {
      Added it = group->added.all[group->next++];
      char *name = joined(group->path, it.name);
      free(it.name);
      // The number of the only one to run, if there is one.
      const char *one = setting("DS_TEST_ONE");
      if (it.what == GROUP && *one && count > atoll(one)) {
        // It's been: what's left would be set up for nothing.
        free(name);
        ds_net_done(it.task, 0);
        continue;
      }
      if (it.what == GROUP) {
        open_group(joined(name, " > "));
        collecting = true;
        say("group ", name);
        free(name);
        ds_net_done(it.task, 1);
        return;
      }
      bool wanted =
          count++ >= atoll(setting("DS_TEST_FROM")) && strstr(name, setting("DS_TEST_ONLY"));
      if (*one) wanted = count - 1 == atoll(one);
      if (wanted && *setting("DS_TEST_LIST")) {
        char line[40];
        snprintf(line, sizeof line, "name %lld ", (long long)count - 1);
        say(line, name);
        wanted = false;
      }
      if (wanted) {
        running = true;
        char line[40];
        snprintf(line, sizeof line, "start %lld ", (long long)count - 1);
        say(line, name);
        fprintf(stderr, "%s\n", setting("DS_TEST_WORD"));
      }
      free(name);
      ds_net_done(it.task, wanted);
      if (wanted) return;
    } else if (group->after.count) {
      ds_net_done(group->after.all[--group->after.count].task, 1);
      return;
    } else {
      free(group->path);
      free(group->added.all);
      free(group->after.all);
      if (!--depth) {
        free(groups);
        groups = NULL;
        group_room = 0;
        say("done", "");
        return;
      }
    }
  }
}

void ds_net_turn(void *task, const char *name, double what) {
  if (!depth) open_group(joined("", ""));
  if (!collecting) {
    if (what == AFTER) stop("`after` is called by a test that's running: call it in the test's group", "", "");
    stop("`", name, "` is added by a test that's running: add it in its group");
  }
  if (within > 0 && what != AFTER) {
    stop("`", name,
         "` is added inside `with let`, which closes its value before the test runs: use `let`, "
         "and close it in `after`");
  }
  check_kind(name, what);
  Added it = {joined(name, ""), (int)what, task};
  for (char *c = it.name; *c; c++) {
    if (*c == '\n') *c = ' ';
  }
  Group *group = &groups[depth - 1];
  if (what == AFTER) {
    free(it.name);
    it.name = NULL;
    add(&group->after, it);
  } else {
    add(&group->added, it);
  }
  ds_net_hold();
}

double ds_net_turned(void) {
  if (!depth) open_group(joined("", ""));
  if (running) say("end", "");
  running = collecting = false;
  advance();
  return 0;
}

double ds_net_within(double change) {
  within += (int64_t)change;
  return (double)within;
}

double ds_net_sample(double rounds, double ms) {
  printf("%s sample %.0f %.17g\n", setting("DS_TEST_WORD"), rounds, ms);
  fflush(stdout);
  return 0;
}

double ds_net_paired(void) { return *setting("DS_TEST_ONE") != 0; }

// `ds bench --against` lets one of two programs run at a time: this one stops here until it's
// written `1` to go on, or `0` (or nothing more) to be done.
double ds_net_await_turn(void) {
  say("wait", "");
  int said = getchar();
  return said == '1';
}
