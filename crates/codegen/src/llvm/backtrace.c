// Backtraces: what a program that fails prints after its message (see `backtrace.rs`, the
// program's side). It walks the chain of frame pointers from here up to `main`, naming each
// frame's function from the table the program carries, `ds_frames`.
//
// Only the program's own functions are named. A function that LLVM inlined has no frame
// of its own, so it shows as the function it was inlined into.

#include <stdint.h>
#include <stdio.h>
#include <string.h>

// A function the program defines: where its code starts, and its name in the source, or
// null for one the program has no name for (the runtime's, the last, which marks the end
// of the program's code).
typedef struct {
  const char *start;
  const char *name;
} Function;

extern const Function ds_frames[];
extern const int64_t ds_frames_len;
int main(void);

// The most lines printed: a recursion takes one, however deep.
#define MOST_LINES 64

// The function whose code `at` is in, or -1 for none of the program's.
static int64_t function_at(const char *at) {
  int64_t found = -1;
  for (int64_t i = 0; i < ds_frames_len; i++) {
    const char *start = ds_frames[i].start;
    if (start <= at && (found < 0 || start > ds_frames[found].start)) found = i;
  }
  return found;
}

void ds_backtrace(void) {
  struct {
    const char *name;
    int64_t calls;
  } lines[MOST_LINES];
  int lines_len = 0;
  int64_t left_out = 0;
  int at_top = 0;
  void **frame = __builtin_frame_address(0);
  for (int64_t depth = 0; frame && depth < 1000000; depth++) {
    // What follows the call: the call itself is just before it.
    const char *returns_to = frame[1];
    int64_t f = function_at(returns_to - 1);
    const char *name = f >= 0 ? ds_frames[f].name : NULL;
    if (name) {
      if (lines_len > 0 && strcmp(lines[lines_len - 1].name, name) == 0) {
        lines[lines_len - 1].calls++;
      } else if (lines_len < MOST_LINES) {
        lines[lines_len].name = name;
        lines[lines_len].calls = 1;
        lines_len++;
      } else {
        left_out++;
      }
    }
    if (f >= 0 && ds_frames[f].start == (const char *)main) {
      at_top = 1;
      break;
    }
    // Frames go up the stack, each a little above the last: anything else isn't one.
    void **next = frame[0];
    if (next <= frame || (char *)next - (char *)frame > (1 << 24)) break;
    frame = next;
  }
  // A program that fails at its top level has nothing to add to its message.
  if (lines_len == 0 || (lines_len == 1 && at_top)) return;
  dprintf(2, "backtrace:\n");
  for (int i = 0; i < lines_len; i++) {
    if (lines[i].calls > 1) {
      dprintf(2, "  in %s (%lld calls)\n", lines[i].name, (long long)lines[i].calls);
    } else {
      dprintf(2, "  in %s\n", lines[i].name);
    }
  }
  if (left_out > 0) dprintf(2, "  and %lld more frames\n", (long long)left_out);
}
