# Sharing values between threads

Status: designed and prototyped, not built. What the prototype found wrong on the way is fixed (see "Found on the way").

## Goal

A thread is given a copy of everything its function uses ([threads.md](threads.md), decision 1). That's fine for a password
to hash. For the [vector database](vector-db.md)'s index it's 14.5 ms for each thread, where the search takes 0.13. So
only one thread can search, and a server on a machine with 4 processors uses one of them.

Nothing in the language changes a value once it's made, so there's no harm in two threads reading the same one. Only the
count of who holds it changes, and that isn't safe to change from two threads.

**The goal: a thread is given the value itself, for next to nothing. Programs without threads pay nothing for it, and
nothing changes in the language.** `thread(f(stop) = index::search(index, wanted))` stays as it is.

## What was measured

20,000 vectors of 128 numbers, on 4 processors, with a prototype of each way of counting:

- **Copied**: as now.
- **Atomic**: every count in a program that uses `thread` is changed with an atomic instruction.
- **Marked**: as Lean does it. A value is marked when it's first given to a thread, along with everything in it, and only
  marked ones are counted with atomic instructions.

| | Copied | Atomic | Marked |
|---|--:|--:|--:|
| Giving the index to 1 thread | 14.5 ms | 0.1 to 0.3 ms | the same, but 2.7 to 3.7 ms the first time |
| Searches a second, on 1 thread | 6,800 | 7,500 | 5,800 |
| 2 threads | 10,900 | 9,600 to 10,000 | 11,500 to 14,600 |
| 4 threads | 11,300 | **19,300 to 22,100** | **22,000 to 24,300** |
| 200 changes, with a search on a thread before each | | **135 to 179 ms** | 311 to 330 ms |

(The rows of searches are with the filter written so that it doesn't count, which is step 2 here.)

The same in the example's server, where each search is sent to a thread. Searches a second:

| Connections | Now | Atomic | Rust, 4 threads |
|--:|--:|--:|--:|
| 1 | **3,495** | 2,997 | |
| 8 | 5,130 | **12,762** | 22,792 |
| 32 | 5,550 | **16,878** | 22,414 |

What atomic counts cost a program that has threads but doesn't need this, on the benchmarks of `bench/`, as time with them
over time without:

| sort | map_counts | map_text | map_update | words | pipeline | binary_trees | expressions | levenshtein | knapsack | nbody | rules |
|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|
| 1.10 | 0.97 | 1.07 | 0.99 | 1.01 | 1.00 | 0.96 | 0.94 | 1.01 | 1.10 | 0.99 | 1.07 |

That's about 2% on average, and each is within 5 to 10% of noise. It's so little because most counting is left out already
([memory-management.md](memory-management.md)).

## Decisions

### 1. Atomic counts, only in programs that use `thread`

Whether a program starts a thread is known when it's compiled. If it does, all its counts are atomic. If not, it's compiled
exactly as now.

Marking costs those programs less, but it has to go through everything in a value to mark it, and again after each change:
about 0.8 ms more for each change to the index. A server that changes and searches would pay that all day. Atomic counts are also
simpler: there's one kind of count in a program, not two.

How each part is done:

| | Now | With threads |
|---|---|---|
| Counting up | add 1 | atomic add, relaxed |
| Counting down | subtract 1, free at 0 | if it's 1, free it: nobody else can have it. Otherwise atomic subtract, and free if that was the last |
| "Am I the only one?", before changing in place | count is 1 | the same, with an acquire load |
| A literal (never counted) | count is below 0 | the same |

The third is safe because only someone who holds a value can hand it on: if the count is 1, and it's mine, nobody can raise it
meanwhile. The checks are in `rc.rs`, `updates.rs` (4 places), `map_paths.rs` and `map.c`, which is compiled with `DS_THREADS`
for this, as `net.c` is.

### 2. Everything given to a thread is shared, and what's sent on a channel too

What a function captures is counted up rather than copied, and so is what's sent on a channel. There's nothing to choose and
nothing new to learn. The generated copies (`ds_thread_copy_<kind>`, `ds_map_copy`) go.

**The channels' lock is turned on when the first thread starts.** Now it's turned on by copying a captured channel. The
first prototype skipped the copy, and so missed channels inside of structs and closures, and crashed. Looking for them would take
going through the value, which is what this is to avoid. An uncontended lock costs about as much as an atomic count.

### 3. A change while a thread holds the value makes a copy of what changes

That's already so between two holders on one thread: `put` finds the count above 1, and copies the outer arrays, but not the
vectors in them. For the index it's 2.0 to 2.3 ms, against 0.26 in place. A server with a constant mix of both pays it for each
change that comes while a search is running. It's much less than 14.5 for each search. Doing better means a tree of small
arrays rather than long ones, which would make every read slower.

### 4. Closures shouldn't count what they only read

This is what the prototype taught. With the example as it's written, sharing the index gained **nothing**: 8,800 searches a second on
2 threads, 7,900 on 4. The filter has a closure in it:

```duckstruct nocheck
f fits(index: Index, place: i32, wanted: Map<string, string>) = names.all(f(name) = index.tags[place].get(name) == ...)
```

It uses `index.tags`, but captures all of `index`, so making it counts each of the index's 8 parts up, and dropping it counts
them down, for each of the 1,000 vectors a search meets. With atomic counts, all threads then fight over the same 8 counts.
On one thread it's waste as well: without it, a search on one thread goes from 5,750 a second to between 8,000 and 8,400.

Two changes to the compiler, each useful alone:

- **Capture the parts that are used**: `index.tags` in place of `index`, when only fields of it are read. It goes by the
  field path, as `fields.rs` already does for parameters.
- **Lend to a closure that doesn't outlive the call**: when a closure is only given to a function that borrows it, as `all`'s is,
  what it captures is held by the caller for all that time, so it needn't be counted. `ownership.rs` does this for
  arguments, but not for what's put in a closure or a struct.

The second alone is enough for the example. The first also helps closures that are kept: they hold on to less memory.

### 5. Not in this design

- **Reading the program's top level from a thread.** It'd be safe for values set once before the first thread starts, but the
  compiler would have to show that. Passing them in is one line.
- **HTTP on several threads.** Above, one thread still does all the reading, JSON and writing. That's what's left between 16,878
  and Rust's 22,414. It's a bigger step: tasks, and the runtime that waits for the system, are the main thread's.
- **A lone request.** Sending a search to a thread and back costs it 0.1 to 0.2 ms, so with one connection the server is slower: 2,997
  against 3,495. The example could search on its own thread when nothing else is waiting.

## Found on the way

All fixed already, as they were wrong in released programs, whether values are shared or not:

| | Was | Now |
|---|---|---|
| A thread's copy of an array, and the copy an update makes, were functions with the same name. A program with both used one for the two | Freed memory was used: wrong results, or a crash | Each its own |
| Memory freed on a thread stayed with that thread. Where one thread makes what another drops, as with every capture, one made more and more | 5.1 GB after 130,000 searches on threads | 3.9 MB |
| An async function that ends by waiting for itself, as a task that answers a channel does, kept every round's task | About 580 bytes for each request, for as long as the server ran. 123 MB after 210,000 | 3.2 MB. It goes back to its start |
| `read` believed the size a file gives itself | `/proc`'s files say 0, so they were empty | It reads until there's no more |

For the second, a thread hands over its free blocks after each job, in lists of 32, and one that runs out takes a list before it makes
new ones. Whole lists were tried first: one thread then took all there was, and the next had to make its own, so memory still grew,
by some 60 bytes a search.

## Tests

- The programs in `tests/programs/thread_*.ds`, which compare what's printed, and that nothing's left at the end.
- New ones: a value held by several threads while it's changed; channels within structs and closures; a value whose last holder is a
  thread; literals; every kind that's counted (text, bytes, arrays, maps, boxes, closures).
- ThreadSanitizer on all of those, as an option beside the AddressSanitizer build. It's what would show a count that was missed.
- Random programs: the same output with and without threads.
- That a program without `thread` compiles to the same code as before.
- `bench/`, and the example's searches on 1, 2 and 4 threads.

## Steps

1. **Sharing**: atomic counts in programs with threads, captures and channel values shared, the lock from the first thread on,
   ThreadSanitizer. `threads.md` and the reference page for `thread` say so.
2. **Closures that don't count what they read.** Every program gains, with threads or not.
3. **The example uses it**: its keeper hands searches to threads, and is measured against the Rust server on 4.
4. **HTTP on several threads**: a design of its own, if step 3 shows that it's what's left.
