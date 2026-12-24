# Faster maps, natively

Status: built. What it says of how a map is laid out (slots, and entries in a row) was replaced by
[map-layout.md](map-layout.md). The rest holds.

[map.md](map.md) is what maps are. This is about how long they take in a native program;
nothing a program can see changes, and JavaScript isn't touched.

"Now" and "Where the time goes" below are from before any of it was built.

## Goal

Counting, grouping and remembering what's been seen should take about as long as the same steps
do with Rust's `HashMap`, without the program being written any differently.

`runt bench` had `map_counts` at several times Rust's time, one of the largest gaps there was.

## Where the time goes

1. **The same key is looked up again and again.** `acc.set(k, acc.get_or(k, 0) + 1)` hashes `k`
   and searches for it twice. `m.update(k, start, change)` does so three times, for `has`,
   `self[key]` and `set`, and a fourth, for `__emptied`, when the values are counted.
2. **`map.c` doesn't know the kinds.** It hashes and compares keys through function pointers, and
   copies them by sizes it reads from a `Types`. None of it can be inlined.
3. **Integers are hashed as the `f64` they're nearest.** From 2^53 on, neighbours share a hash,
   and past 2^62 as many as 1,024 `i64`s do (2,048 `u64`s past 2^63), each compared with the ones
   before it. Such keys are ordinary: IDs made from the time are large and close together. Adding
   300,000 keys in a row took 0.03 to 0.05 s from 0, and 0.6 to 1.0 s from 2^62. It also lets
   whoever chooses the keys choose collisions, which the random key is there to prevent.

## What each fix is worth

Prototypes, made by changing `map.c` and linking it with the programs' own compiled code. Each
counts `n` random keys with `set` and `get_or`: 100,000 different `i64`s, 1,000 of them, and 5,000
strings.

Instructions, in millions, for `n` = 200,000:

| | 100,000 `i64`s | 1,000 `i64`s | 5,000 strings |
|---|--:|--:|--:|
| Now | 116 | 105 | 144 |
| `map.c` inlined, for its kinds | 83 | 74 | 118 |
| One lookup for both | 82 | 68 | 94 |
| **Both** | **59** | **49** | **77** |
| Both, with part of the hash in each slot | 62 | 51 | 78 |
| Both, that, and a weaker hash of numbers | 47 | 36 | 78 |
| Rust, `get` then `insert` | 102 | 78 | 119 |
| Rust, `entry` | 63 | 39 | 69 |

Milliseconds, the best of 11 runs, for `n` = 2,000,000:

| | 100,000 `i64`s | 1,000 `i64`s | 5,000 strings |
|---|--:|--:|--:|
| Now | 136 | 64 | 93 |
| `map.c` inlined, for its kinds | 105 | 56 | 78 |
| One lookup for both | 101 | 47 | 68 |
| **Both** | **98** | **42** | **57** |
| Both, with part of the hash in each slot | 84 | 41 | 58 |
| Both, that, and a weaker hash of numbers | 65 | 31 | 58 |
| Rust, `get` then `insert` | 67 | 44 | 74 |
| Rust, `entry` | 41 | 24 | 47 |

The times are from a shared machine, where the same program's can differ by a quarter (more for
the largest map, whose middle run was often twice its best), so go by the instructions for small
differences. The prototype remembers the last lookup in a global and doesn't handle a shared map,
so the real thing may do slightly worse. `update` wasn't prototyped.

So doing both should bring small maps and maps with string keys level with Rust's `get` and `insert`
or better, and about 1.2 to 1.8 times `entry`. A large map stays behind: its time is mostly
waiting for memory, which this doesn't change.

### What steps 2 and 3 gave

The benchmarks, built by `ds` before and after, taking turns. Instructions are for a smaller size
(200,000 keys, and 60,000 for `words`), and times the best of 9 runs:

| | Instructions, before | after | Time, before | after |
|---|--:|--:|--:|--:|
| `map_counts` | 115 M | 84 M | 336 ms | 382 ms |
| `map_text` | 142 M | 98 M | 234 ms | 174 ms |
| `map_update` | 149 M | 71 M | 455 ms | 234 ms |
| `words` | 99 M | 87 M | 220 ms | 202 ms |
| 300,000 keys in a row from 0 | 118 M | 125 M | 39 ms | 35 ms |
| The same from 2^62 | | | 703 ms | 41 ms |

`map_counts`, with the largest map, mostly waits for memory: its middle runs were 602 ms and 464 ms,
and its best ones here say nothing either way. The instructions are about what the prototype had.

### What step 4 gave

The best of 15 runs (and the middle one), in milliseconds, the programs taking turns:

| | After step 3 | Generated paths | And four slots to an entry | Rust, `get` then `insert` |
|---|--:|--:|--:|--:|
| `map_counts` | 202 (292) | 158 (175) | 149 (177) | 87 (93) |
| `map_text` | 175 (181) | 140 (145) | 132 (135) | 162 (173) |
| `map_update` | 216 (232) | 144 (159) | 113 (123) | 114 (125) |
| `words` | 191 (211) | 185 (193) | 179 (189) | 161 (172) |

`map_counts` still waits for memory more than Rust's does: a lookup reads a slot, then an entry
somewhere else, which is what keeping the order costs.

## Design

### 1. Integers are hashed as integers

`hash_at` widens an integer key to 64 bits, by its sign, and hashes those: `ds_map_hash_int`
beside `ds_map_hash_number`. Equal keys only need equal hashes within one kind of map, and a map's
keys are converted to its kind before they're hashed, so no `i32` is ever looked for by the hash
of an `f64`. Floats and `number` stay as they are.

This stands alone and comes first.

### 2. One lookup

A MIR pass (`mir/lookups.rs`), run before `insert_rc_program`, finds operations that look up a key
already looked up in the same map, and gives them the answer. Three operations are added:

| Operation | |
|---|---|
| `map.hash key` | The key's hash |
| `map.find_hashed m key h` | As `find`, with the hash given |
| `map.set_at m key value h at` | As `set`, with the hash, and where `find` said the key is, or -1 |

`emptied` gets the same form, `emptied_at`. So

```
v3 = map.find v1 v2
...                          // get_or's branches, and + 1
v9 = map.set v1 v2 v8
```

becomes

```
v10 = map.hash v2
v3 = map.find_hashed v1 v2 v10
...
v9 = map.set_at v1 v2 v8 v10 v3
```

A `set` or `find` with nothing before it stays as it is.

**When it applies.** The earlier `find` dominates the later operation, and both have the same map
and the same key. (`Function::dominators`, which the verifier uses too.)

**What "the same" means.** The same variable, or the same reading of the same thing: `c.counts`
written twice is two `Field`s of one variable. So variables are numbered by what they hold, for
`Field`, `UnionMember`, `Unbox`, `Convert`, constants, and what a key is often made with there and
then: arithmetic, joined strings, structs and enums. A `LoadGlobal` isn't, as a global is
stored to. The numbers only decide what matches. No variable is replaced by another, so ownership
is worked out as before.

**`emptied` keeps places.** It takes the map and gives another, with every key where it was. So a
place found in its operand holds in its result, which is what brings `update` down to one lookup.

**Why a place stays right.** Nothing in the language changes a map; only the runtime does, in
place, when the operation taking a map holds the only reference. If the later operation still has
the map to use, then whatever ran in between, a call to `change` included, wasn't given the only
reference, and so copied. No analysis of what's in between is needed. That's what immutable values
give this compiler: a Rust program has to ask for it, with `entry`.

**The one trap: a shared map.** `set_at` on a map with other references copies it first, and the
copy (`rebuilt`) closes the gaps removed keys left, which moves entries. There `set_at` looks
again in the copy, with the hash it has. A key that wasn't there (-1) still isn't.

**And `[:]`,** which has a kind of its own until something is set in it. The `set` hashes the key as
the new map's kind does, so nothing found in the `[:]` is used for it.

### 3. The common path, generated for the kind

`map_paths.rs` generates, for each kind of map a program uses:

- the hash of a number, SipHash of 8 bytes, in place of a call to C,
- the search for a key, with the comparison of its kind in the loop,
- the value at a place, and how many keys there are,
- `set_at` for a key that's there in a map that isn't shared: drop, store, done, and
- `emptied_at`, which is nothing at all where values aren't counted.

A `set` or `find` with nothing before it to share a lookup with is made of the same parts.
Everything else stays in `map.c`, called through `Types` as before: adding a key, growing, copying,
removing, listing, clearing and comparing maps.

- **Generated IR, not `map.c` compiled into the module.** What the prototype did, linking
  `map.c` in as LLVM bitcode, needs a clang no newer than the LLVM in `ds`, either on every user's
  machine, where `cc` may be GCC, or to build `ds`. Generated helpers are how strings and arrays
  work already (see Decisions in [mid-level-ir.md](mid-level-ir.md)).
- **Release builds only.** At the dev profile's `optimize = "none"` generated code isn't optimized,
  while `map.c` always is, so there it would be slower. Dev builds call C functions for the new
  operations.
- **The layout is then known in two places,** `map.c` and the constants in `map_paths.rs`. Every map
  test in a release build uses both on the same maps.
- **The random key** is still made by whichever thread hashes first. The generated hash reads
  `ds_map_seed_state` and calls C if it isn't made.
- **Four slots to an entry's room, not two.** Once the rest was quick, what was left was mostly
  the processor guessing wrong whether the first slot has the key. Emptier slots make that rare,
  for 8 bytes more an entry.

**The last bytes of a text** were read one at a time, in a loop of 0 to 7 rounds. How many there are changes
from key to key, so the processor often guessed wrongly when it would end. They're read as two numbers
of 4 bytes that may overlap now (`last_bytes`), which gives the same hash. `map_text`, whose keys are
10 to 13 bytes, took 0.91x with that alone.

## Considered, and not done

- **Part of the hash in each slot,** to pass over other keys without reading their entries. It made
  no difference to instructions, and too little to times to tell from noise, for twice the slots'
  memory. With slots mostly empty, few other keys are met.
- **A weaker, faster hash for numbers.** It's worth another quarter for numbers. But SipHash
  is there because servers put what strangers send in maps (see [map.md](map.md#llvm)), and it's
  the default in Rust too. The compiler can't tell which keys come from outside, so it isn't one
  to choose for a program quietly.

  Looked at again once the rest was as quick as Rust's, when the hash was more than half of what counting
  numbers takes. Multiplying by a random 128 bits, adding another 128 and mixing what comes of it
  was 0.50x for `map_update` and 0.58x for `map_counts`. Any two numbers chosen without knowing
  the key are as unlikely to collide as two at random, and it spread rows of numbers, multiples and floats
  as evenly as SipHash. But a few hashes give the key away, so someone who could time
  lookups closely enough might come to choose keys that all collide. It was decided to stay with what Rust
  does. (Without the mixing, some keys had lookups read 6 times as many tags.)
- **Another hash for text.** One like that was no quicker from 24 bytes on, and 1.4x at 4,096.
- **Another kind of table,** such as the one Rust's `HashMap` has. Not measured then: see
  [map-layout.md](map-layout.md), which keeps the order beside such a table.
- **An `entry` method.** `update` is that already, and step 2 makes `get_or` and `set` as quick.

## Steps

1. **Benchmarks:** string keys and `update`, beside `map_counts` in `bench/`.
2. **Integers hashed as integers.**
3. **One lookup:** the operations and their C functions, the numbering and the pass, and MIR
   snapshots of `get_or` then `set`, of the same through a struct's field, and of `update`.
4. **The common path generated,** if measuring again says it's worth it.

Each is measured with `runt bench`. All are done.

## Tests

`tests/programs/map_versions.ds` changes versions of a map at random and compares each with a list
of pairs. Besides it, on both backends, `map_lookups.ds` and `map_integer_keys.ds` have:

- `get_or` then `set` on a map something else holds, after removing keys, so that the copy closes
  gaps and moves the entry. This is the trap above.
- `update` whose `change` uses the map itself, with values that are counted (strings, arrays).
- A lookup of one key and a `set` of another, and lookups in only one branch before a `set`: neither
  may be matched.
- Keys near each other past 2^53, signed and unsigned, and at the types' limits; `-0` and NaN; and
  keys of a union and a struct.

And natively:

- The memory report at `live=0` throughout, and the backend's own tests under AddressSanitizer.
- Both profiles, as step 4 has them run different code.
- MIR tests of which lookups are shared, and which aren't.
