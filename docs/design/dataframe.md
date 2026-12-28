# The `dataframe` module: tables with columns chosen by name

Status: built, in [six steps](#steps). The measurements before that are of prototypes written in Duckstruct. Asked for in
[#69](https://github.com/jharrilim/duckstruct/issues/69).

A program that knows its columns already has a table: `[Reading]`, an array of a struct, with `where`, `sort_by`, `group_by` and `join_by`,
all checked before it runs. What's missing is a table whose columns are only known once it runs: a CSV someone picked, a query's result, a
summary with a column for each of whatever was asked for. That's what this is for, with ways between the two.

```duckstruct nocheck
use dataframe::{ DataFrame, Column, rows, sum, mean }

let sales = DataFrame::from_csv(read("sales.csv").await?)?

let shop = sales.strings("shop")?
let price = sales.f64s("price")?
let count = sales.i64s("count")?

let by_shop = sales
  .with("total", Column::f64s(for i in 0..sales.length() { price[i] * (count[i] as f64) }))?
  .filter(f(i) = price[i] > 0.0 && shop[i] != "test")
  .group_by(["shop"], [rows("sales"), sum("total"), mean("price")])?
  .sort_by("total", descending=true)?

print(by_shop.head(10))

struct Shop { shop: string, sales: i64, total: f64 }
for s in Shop::from_table(by_shop)? { print("${s.shop} took ${s.total}") }
```

## What was measured

A million rows of a string (50 different), an `i64` and an `f64`, in ms, best of 7. pandas is 3.0.5, on the same machine:

| | Array of structs | Columns | Columns, in JavaScript | pandas |
|---|--:|--:|--:|--:|
| Adding up one column | 1.4 | 0.6 | 0.9 | 0.7 |
| Keeping rows with `age > 30`, all three columns | 12.4 | 9.1 | 100 | 11.1 |
| The same, with a closure that's given a row and asks it for `"age"` | | 23.5 | 167 | |
| Adding up by group | 104 | 13 | 89 | 46 |
| Sorting by a column, all three columns | 56 | 44 | 307 | 53 |
| Making columns from an array of structs | | 10 | | |

- **Columns are quicker for all of it,** and most for groups: numbering each row's group and adding into an array by that number takes 13 ms, where
  making an array of each group's rows takes 104.
- **What's missing costs nothing to leave out.** Adding up a column took 0.5 ms with an array of booleans saying which are there, and
  as long with an `[Option<f64>]`. In JavaScript both took 9.

### What a filter is written as

`age > 30`, and `score * 2 + age > 500 && age > 30`: finding which of the million rows are kept, in ms. In JavaScript with 300,000:

| | The first | The second | The second, in JavaScript |
|---|--:|--:|--:|
| A closure given a row, `f(row) = row.i64("age") > 30` | 13.5 | 42 | 69 |
| The same, with the name found by a plain loop | 7.6 | 18 | 28 |
| An expression, `col("age").gt(30)`, a column at a time | 3.1 | 7.6 | |
| **A closure given a place,** `f(i) = age[i] > 30`, with `age` taken from the table first | **0.7** | **1.0** | **9** |
| A loop, without a closure | 0.6 | | |
| pandas | | 2.9 | |

- **A closure costs nothing.** It's compiled for the loop that calls it, and put there.
- **Asking a row for a column by its name is what costs,** and it's asked a million times, always with the same answer. For each row, some 300 instructions: comparing `"age"` with
  the names before it and its own, wrapping the column that's found in an `Option`, looking at which kind it is, counting a reference to it and letting it go, and checking the place. The
  number itself is one.
- **So the names are looked up once, ahead.** What's taken out is an ordinary `[i64]`.
- **An expression is slower than that,** as each step of it makes an array of a million, and so does each number written in it. Working in blocks of
  1,000 or so would help, and wasn't tried: at its best it would do what the closure's loop does.

A compiler could find that `row.i64("age")` always finds the same column and do it ahead by itself. It would have to show that for a search through names, and then make a loop for each kind
of column. That's a lot of work for what taking `age` out first already gives.

## Decisions

1. **One type, `DataFrame`, whose columns are known as it runs.** The issue also asks for a `Table<T>` with fields that are checked. That's an array of
   structs, and a second one would have every method twice. `T::to_table(rows)` and `T::from_table(table)` go between them.
2. **Those two are written by the compiler,** as `Duck::from_row(row)` is for `sqlite` (`crates/hir/src/rows.rs`): Duckstruct source, made from the
   struct's fields, a loop for each column. No other part of the compiler changes. Going through `Json` would lose any `i64` past 2^53.
3. **Five kinds of column:** `f64`, `i64`, `boolean`, `string`, and times (ms since 1970, as in `time` and `stats`). A field of another number type goes in the
   one of the first two that holds all its values, and `u64` in neither. An `Option<T>` field is a column with some missing.
4. **A column is its values and which of them are there,** the second left empty when all are. It's 9 bytes for a number that may be missing where an `Option` is 16,
   and Arrow and Parquet ([#72](https://github.com/jharrilim/duckstruct/issues/72)) keep them apart too.
5. **Missing isn't `nan`.** `nan` is a number that a calculation gave, and stays one: a mean with it is `nan`, as in `stats`. pandas makes them the same.
   What's missing follows SQL:
   - aggregates leave it out, and a sum of nothing is 0 where a mean of nothing is missing;
   - rows missing their key make a group of their own, but match nothing in a join. (pandas drops them from groups, and matches them in joins.)
   - it sorts last, either way round.
6. **Columns are taken out as arrays, and `filter` takes a closure given a row's place.** `sales.f64s("price")?` is an `[f64]`: from there on it's the language as it always is, checked
   as it always is, with `Math`, a program's own functions, `&&` and `match`. There's no second language of expressions to learn, or to build. `with` takes a `Column`, as `new` does, so a new
   one is made with a loop. It's an error if it's not as long as the table.
   - **What's missing is said when a column is taken out:** `f64s("price")` is an `Err` if any are, and `optional_f64s("price")` is an `[Option<f64>]`. `fill_missing` puts something there first.
   - **A column taken out before a `filter` doesn't go with what's after it.** A place past the shorter table's end stops the program, but one within it reads the wrong row. The page has to warn of it.
   - **A file reader can't look into a closure** to leave out what won't be kept, which [#73](https://github.com/jharrilim/duckstruct/issues/73) asks for. Its own `scan` can take conditions in a form for that.
7. **A name that isn't there is an `Err`,** not a stop: names come from files. So is a type that doesn't fit (`sum` of strings), and the message says which
   columns there are. The steps that take names have a `?`, and `filter` doesn't.
8. **`i64` adds up to an `i64`,** and stops at an overflow as `+` does. `f64`s are added as `stats::sum` does, so the two agree.
9. **Written in Duckstruct, for both backends,** as `stats` is, with no code in either.
10. **Groups come in the order they're first seen,** as `group_by`'s do, and sorting is stable.

### Reading CSV

`csv` never guesses what a field is ([data-formats.md](data-formats.md#4-records-keeps-strings)), because `007` read as `7` loses something. A table of only strings is no use, though. So `from_csv` makes a column of numbers
only if every field of it is one written plainly, that an `f64` or `i64` holds: `007`, `1e5` and `+1` leave it strings, and `4.00` doesn't. An empty field is missing. `types=` says what a column is
instead of finding out, and then a field that doesn't fit is an error with its line.

## What it has

| | |
|---|---|
| Making one | `DataFrame::new([(name, Column)])`, `Column::f64s([...])` and so on, `T::to_table`, `from_csv`, `from_json_lines`, `from_rows` (`sqlite`'s) |
| Looking | `length`, `shape`, `schema`, `names`, `head`, `tail`, `show`, `describe`, and `print` shows a table, lined up |
| Getting values out | `f64s`, `i64s`, `booleans`, `strings`, `times`, and `optional_` each; `T::from_table`, `to_csv`, `to_json_lines` |
| Columns | `select`, `drop`, `rename`, `with` |
| Rows | `filter`, `slice`, `sort_by`, `distinct`, `fill_missing`, `drop_missing` |
| Several | `group_by(keys, aggregates)`, `join(other, on, how)`: inner, left, outer; `DataFrame::concat(tables)` |
| Aggregates | `rows` (how many), `count` (how many aren't missing), `sum`, `mean`, `median`, `min`, `max`, `stddev`, `first`, `last`, `distinct_count` |

`stddev` is the sample's, as pandas' and SQL's are, and the page has to say so.

## Steps

Each is a pull request that leaves something to use, with its tests and reference page.

1. **Built. The table, and between it and structs.** `Column`, `DataFrame`, making and looking, taking columns out, `select`, `drop`, `rename`, `slice`, printing, `to_table` and `from_table`.
2. **Built. `filter` and `with`,** and what's missing: `fill_missing`, `drop_missing`.
3. **Built. Sorting and groups,** with the aggregates, `distinct` and `describe`.
4. **Built. Joins and `concat`.**
5. **Built. CSV and JSON lines, and `sqlite`'s rows** on the native backend.
6. **Built. An example,** and a table in `bench/` against pandas and Polars.

After those the issue can be closed. Threads come later, if a measurement asks for them.

## Step 1, as built

`crates/std/ds/dataframe.ds`, and `crates/hir/src/tables.rs` for `to_table` and `from_table`. Decided on the way:

- **`f64s` reads a column of whole numbers too.** Whether all of a file's prices happen to be whole isn't something a program should fail for. The other way round is an error.
- **A struct's small numbers are checked on the way back,** as the column is of `i64`s: 300 for a `u8` is an error that says so.
- **An `Option` field without a column is `Option::None`,** as `from_row` has it.
- **Where a value is missing the column has 0, `false` or `""`,** and none are missing if all are there. So `==` says whether two tables hold the same.
- **`names()`, not `columns()`** as the issue has it, which would sound like it gives `Column`s.
- **`to_table` and `from_table` are taken:** a program's type can't have a function of its own called one of those, as with `from_row`.

A million rows of a string, an `i32` and an `f64`, natively, in ms: `to_table` 10.0 (the same three loops by hand take 7.1), `from_table` 6.9, half the rows with `slice` 2.6. Taking out a column as it is, `select`
and `show` don't depend on how many rows there are. A program that takes one column out of a table compiles in 0.30 s, and one that prints it in 0.67, where `print("hi")` is 0.07.

It needed one thing fixed first: a method didn't know what another in the same `impl` is declared to give.

## Step 2, as built

- **`with` takes a `Column`, not an array.** The plan had it work out the kind from an array. An empty one doesn't say, and times are `f64`s as numbers are. So the program says: `Column::times(...)`.
- **No `each`.** It would have been `for i in 0..sales.length() { ... }` with another name.
- **`drop_missing` is told which columns.** With none named it leaves out nothing, so a list that happens to be empty doesn't mean all.
- **`fill_missing` refuses a value that isn't the column's kind,** whether or not anything's missing: otherwise it would depend on the data whether a program is right.

A million rows, natively, in ms, best of 9 (pandas 3.0.5):

| | Here | pandas |
|---|--:|--:|
| `filter`, `age > 30`, with a column of strings and two of numbers | 6.0 | 10.7 |
| The same, only the two of numbers | 2.0 | 4.1 |
| `score * 2 + age > 500 && age > 30`, all three | 5.2 | 10.1 |
| `with` a product of two columns | 0.8 | 1.1 |
| `fill_missing` | 0.6 | 1.5 |
| `drop_missing`, of four columns | 12.2 | 15.3 |

Finding which rows to keep is 0.8 of the first. The rest is copying them, most of it the strings.

## Step 3, as built

- **An aggregate names its column as the one it's of,** and `called=` says otherwise. Two of one column clash, which is an error rather than names made up for them.
- **Rows are numbered by group first, and each aggregate goes over them by number.** Several keys are numbered one by one and then together. Whole numbers that aren't far apart are numbered with
  an array and not a map.
- **Strings are sorted by numbers too:** the different ones are sorted, and rows go by their places. With 50 different ones that's 50 ms, and it was 420.
- **`group_by([], ...)` is all rows as one,** as SQL has it without a `group by`. It gives a row for a table with none.
- **`stddev` of one number is missing,** not `nan`.
- **`distinct` is told which columns,** as `drop_missing` is.
- **`describe` has a row for each column,** where pandas has a column for each, so that it can be sorted and filtered.

A million rows, natively, in ms, best of 7:

| | Here | pandas |
|---|--:|--:|
| `sum`, by a column of 50 different strings | 15 | 39 |
| `sum`, by whole numbers up to 80 | 2.7 | 6.2 |
| `sum`, by 100,003 ids far apart | 22 | 13 |
| `sum`, `mean`, `min` and `max`, by both of the first | 27 | 60 |
| `median`, by string | 24 | 49 |
| `distinct_count` of the ids, by string | 48 | 73 |
| `sort_by` a number, three columns | 36 | 53 |
| `sort_by` a string, three columns | 51 | 468 |
| `describe`, three columns of numbers | 97 | 41 |

Behind in two: a map with 100,000 keys, and `describe`, which sorts each column where pandas only finds the quartiles.

**What it costs to compile** came later. A program that groups a small table took 1.36 s, where one that prints it took 0.63: `group_by` went by a name for each aggregate, so every program that groups
had all eleven. Now an `Aggregate` has the function that does its work, and a program only those it names. Two more things were quicker for all of them:

| | Prints | Sorts | Groups |
|---|--:|--:|--:|
| Before | 0.63 s | 0.86 s | 1.36 s |
| Each `Aggregate` with its function | 0.63 s | 0.86 s | 1.04 s |
| `DateTime.to_iso` written without `format`, which a table's times took all of | 0.53 s | 0.76 s | 0.94 s |
| Small programs' objects [made in parts](optimized-builds.md#smaller-parts) | 0.48 s | 0.63 s | 0.74 s |

Groups are worked out as quickly as before. The rest is LLVM going over the code there is, with no pass or function that stands out. Keeping its helpers from being inlined gained 8% at most.

3,000 random tables gave what pandas does, for the aggregates, `sort_by`, `distinct` and `drop_missing`: with nothing missing, some and all, one key and three, and no rows for sorting.
(pandas was given a key of its own for what's missing, as it leaves those rows out of groups.)

## Step 4, as built

- **A join numbers the keys of both tables as `group_by` does,** the columns of one put after the other's, so that equal ones have the same number. The other table's rows are then laid out by number, and
  each row finds its matches in one place.
- **The keys are there once,** and any other name that both have is an error rather than one made up for it (`price_x`).
- **Rows keep their order,** in an outer join too. pandas sorts those by key.
- **`on` nothing is each row with each,** as `group_by([], ...)` is all rows as one.
- **`concat` takes a list,** so that many are put together in one go. A table with other columns is an error: filling them in would hide a misspelled one.
- **A key of whole numbers doesn't match one of other numbers.** Past 2^53 what's equal would depend on which was made the other.

A million rows, natively, in ms, best of 5 (pandas best of 4):

| | Here | pandas |
|---|--:|--:|
| Inner, by 50 different strings, with 40 rows | 37 | 73 |
| Left, the same | 45 | 57 |
| Inner, by 100,003 ids, with as many rows | 32 | 72 |
| Inner, by ids far apart | 54 | 78 |
| Outer, by ids | 36 | 105 |
| `concat` of 100 tables of 10,000 rows | 6.8 | 6.6 |

A program that joins two small tables compiles in 0.9 s, where one that only prints one takes 0.5.

6,000 random joins gave what a loop within a loop does, row for row: by no key, one, two and three, with some missing or all, and with no rows. They found what the examples written by hand hadn't: a value
that was missing already came back as 0 beside rows with no match.

## Step 5, as built

- **`4.00` is a number.** The plan had a column be numbers only if they'd be written back the same, which most files of prices wouldn't be. So the rule is about what might be lost: digits before the number
  (`007`), a sign that says nothing (`+1`), more digits than fit, and a power without a sign (`1e5`, which could be a name).
- **`types` is a `Map<string, Kind>`,** so `types=table.schema()` reads back what was written. A name in it that's no column is an error: it's most likely misspelled.
- **A missing string and an empty one are the same in CSV.** Writing one of them as `""` would tell them apart here and nowhere else.
- **A column of JSON with both numbers and strings is an error,** rather than all strings: it says at which line, and `types` can ask for strings.
- **Whole numbers in JSON are read from the text,** as `json`'s are `f64`s: ids past 2^53 would come back changed.
- **`from_rows` is in a file of its own,** `dataframe.native.ds`, that JavaScript isn't given, as it has no `sqlite`.

It needed two things of the compiler:

- **SQLite is linked by whether it's called,** as the other C runtimes were already, not by whether the module is there. Else every program with a table would have had to have it.
- **An `impl` of a type's own methods is left out if the program names none of them** ([reachable-modules.md](reachable-modules.md#before-lowering)). Each method of `DataFrame` was checked for every program with a
  table. A program that prints one took 0.51 s to compile before this step and 0.57 with it; now it's 0.49, and with the dev profile 0.11, from 0.14.

100,000 rows, natively, in ms, best of 5 (pandas 3.0.5): a string, a whole number, a number and a boolean, and then a time too:

| | Here | pandas |
|---|--:|--:|
| `from_csv` | 53, now [10](#step-6-as-built) | 15 |
| `to_csv` | 26, now 12 | 73 |
| `from_json_lines` | 80, now 65 | 93 |
| `to_json_lines` | 29, now 20 | 48 |
| `from_csv`, with a column of times | 69, now 15 | 98 |
| `to_csv`, with a column of times | 66, now 57 | 382 |

## Step 6, as built

- **[`examples/summary`](../../examples/summary/README.md)** sums up any CSV or JSON lines file as its command line says. That's what a table whose columns are known late is for: the program
  can't be written with a struct.
- **[`bench/dataframe`](../../bench/dataframe/README.md)** times 13 operations and a whole program, on a million rows. Next to Polars with one thread it's quicker at sorting by a string, grouping by ids and joining, and slower at files.
  `run.py` checks that all of them get the same.

Measuring found that a million rows took far more than ten times what 100,000 did, and that it got worse the longer a program ran:

| A million rows, ms | Before | After |
|---|--:|--:|
| `from_csv` | 808 | 173 |
| `to_csv` | 979 | 182 |
| `sum`, by a column of strings | 37 | 16 |
| `join`, by a column of strings | 92 | 43 |
| The whole program | 1,029 | 351 |
| The memory it held | 428 MB | 202 MB |

`from_csv` made a string of each field, row by row, and then kept those of the columns of text. The rest were freed, and each string made later was put where one of them had been: far from the ones
made just before and after it. So whatever went through a column waited for memory. Now `csv::__spans` says where the fields are, numbers are read from the bytes, and only a column of
text gets strings, one after the other. `to_csv` and `to_json_lines` make a string for a row rather than one for each cell.

What makes a large table slow is likely to be this again: many small strings, made in one order and kept or read in another.

Two more came out of it: a number of up to 15 digits is a whole number divided by a power of ten, which rounds once, as `to_number` does and with much less work; and checking that a
short text is UTF-8 takes a third of the instructions if it's ASCII.

## Tests

- Every operation on both backends, on tables of no rows, of one, with nothing missing, some, and all.
- Random tables against pandas, in a script that isn't part of the suite, with where the two differ on purpose (missing keys, `nan`) written down in it.
- `T::from_table(T::to_table(rows)) == rows` for a struct of every field type.

## What could go wrong

- **Compile time.** Each operation is a `match` on five kinds. A program that only selects shouldn't pay for joins: unused functions are left out already, but it has to be measured in each step.
- **JavaScript is 2 to 10 times slower than native** for filters and sorts. That's fine for a page's tables, not for a million rows.
- **Strings take most of the time in filters and sorts,** as each is counted. Keeping a column's different strings once, with a number for each row, would help. It's
  left out until step 3's times are in, and doesn't change what a program writes.

## Left out

- **Pivot and melt.** The issue says "if cheap". They're quick to add over groups once someone wants them.
- **Parquet, Arrow and Iceberg:** [#72](https://github.com/jharrilim/duckstruct/issues/72) and [#73](https://github.com/jharrilim/duckstruct/issues/73).
- **An index,** as pandas' rows have. A key is a column.
- **Expressions** (`col("price") * 2`), [slower here](#what-a-filter-is-written-as), and with them planning a whole chain before running it, as Polars does.
- **`collect`,** an aggregate that gives each group's values: it needs a column of arrays.

## Next to `Rows`

[`Rows`](rows.md) sounds like this and isn't. It's many vectors of one length and one type of float, for comparing one with many. A row's numbers are together there, in blocks, so adding a row
copies one block at most. Here a column's are, in one array, so that `stats` takes it as it is. A table that grows while something else reads it is copied, column by column.
