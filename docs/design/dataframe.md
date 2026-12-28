# The `dataframe` module: tables with columns chosen by name

Status: a plan. Nothing is built. The measurements are of prototypes written in Duckstruct. Asked for in
[#69](https://github.com/jharrilim/duckstruct/issues/69). [What's to be decided](#to-be-decided) is at the end.

A program that knows its columns already has a table: `[Reading]`, an array of a struct, with `where`, `sort_by`, `group_by` and `join_by`,
all checked before it runs. What's missing is a table whose columns are only known once it runs: a CSV someone picked, a query's result, a
summary with a column for each of whatever was asked for. That's what this is for, with ways between the two.

```duckstruct nocheck
use dataframe::{ DataFrame, col, count, sum, mean }

let sales = DataFrame::from_csv(read_text("sales.csv")?)?

let by_shop = sales
  .filter(col("price").gt(0).and(col("shop").ne("test")))?
  .with("total", col("price") * col("count"))?
  .group_by(["shop"], [count("sales"), sum("total"), mean("price")])?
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
- **Working out an expression a whole column at a time isn't quick enough.** `score * 2 + age > 500 && age > 30` took 7.6 ms, pandas 2.9, and a loop over
  structs 1.0. Each step made an array of a million, and so did each number written in it. [Step 2](#steps) does something about that.
- **What's missing costs nothing to leave out.** Adding up a column took 0.5 ms with an array of booleans saying which are there, and
  as long with an `[Option<f64>]`. In JavaScript both took 9.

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
   - arithmetic and comparisons with it are missing, and `filter` keeps only rows that are `true`;
   - aggregates leave it out, and a sum of nothing is 0 where a mean of nothing is missing;
   - rows missing their key make a group of their own, but match nothing in a join. (pandas drops them from groups, and matches them in joins.)
   - it sorts last, either way round.
6. **`filter` and `with` take an expression,** `col("price") * 2`, made with the operators ([operators.md](operators.md)). It's quicker than a closure given a row, and can say
   which column doesn't exist before any row is looked at. A file reader can use it to leave out what won't be kept, which
   [#73](https://github.com/jharrilim/duckstruct/issues/73) asks for. Comparisons are methods, `gt` and so on, as `simd`'s are, because `<` always gives a `boolean`, and `&&` can't be defined.
   What an expression can't say, `map` can: a closure over one column's values.
7. **A name that isn't there is an `Err`,** not a stop: names come from files. So is a type that doesn't fit (`sum` of strings), and the message says which
   columns there are. A chain has a `?` at each step.
8. **`i64` adds up to an `i64`,** and stops at an overflow as `+` does. `f64`s are added as `stats::sum` does, so the two agree.
9. **Written in Duckstruct, for both backends,** as `stats` is, with no code in either.
10. **Groups come in the order they're first seen,** as `group_by`'s do, and sorting is stable.

### Reading CSV

`csv` never guesses what a field is ([data-formats.md](data-formats.md#4-records-keeps-strings)), because `007` read as `7` loses something. A table of only strings is no use, though. So `from_csv` makes a column of numbers
only if every field of it would be written back the same: `007`, `1e5` and `+1` leave it strings. An empty field is missing. `types=` says what a column is
instead of finding out, and then a field that doesn't fit is an error with its line.

## What it has

| | |
|---|---|
| Making one | `DataFrame::new([(name, Column)])`, `Column::f64([...])` and so on, `T::to_table`, `from_csv`, `from_json_lines`, `from_rows` (`sqlite`'s) |
| Looking | `shape`, `schema`, `columns`, `head`, `tail`, `describe`, and `print` shows a table, lined up |
| Getting values out | `column(name)?.floats()?`, `T::from_table`, `to_csv`, `to_json_lines` |
| Columns | `select`, `drop`, `rename`, `with`, `map` |
| Rows | `filter`, `slice`, `sort_by`, `distinct`, `concat`, `fill_missing`, `drop_missing` |
| Several | `group_by(keys, aggregates)`, `join(other, on, how)`: inner, left, outer |
| Aggregates | `count`, `sum`, `mean`, `median`, `min`, `max`, `stddev`, `first`, `last`, `distinct_count` |

`stddev` is the sample's, as pandas' and SQL's are, and the page has to say so.

## Steps

Each is a pull request that leaves something to use, with its tests and reference page.

1. **The table, and between it and structs.** `Column`, `DataFrame`, making and looking, `select`, `drop`, `rename`, `slice`, printing, `to_table` and `from_table`.
2. **Expressions:** `col`, `filter`, `with`, `map`, and what's missing. Worked out 1,024 rows at a time, so each step's array stays in the
   cache, and with a number kept as one. The aim is pandas' time or better on the expression above.
3. **Sorting and groups,** with the aggregates, `distinct` and `describe`.
4. **Joins and `concat`.**
5. **CSV and JSON lines, and `sqlite`'s rows** on the native backend.
6. **An example,** and a table in `bench/` against pandas and Polars, if Polars can be had there.

After those the issue can be closed. Threads come later, if a measurement asks for them.

## Tests

- Every operation on both backends, on tables of no rows, of one, with nothing missing, some, and all.
- Random tables against pandas, in a script that isn't part of the suite, with where the two differ on purpose (missing keys, `nan`) written down in it.
- `T::from_table(T::to_table(rows)) == rows` for a struct of every field type.

## What could go wrong

- **Compile time.** Each operation is a `match` on five kinds, and on ten pairs of them for arithmetic. A program that only selects shouldn't pay for joins: unused functions are left out already, but it has to be measured in each step.
- **JavaScript is 2 to 10 times slower than native** for filters and sorts. That's fine for a page's tables, not for a million rows.
- **Strings take most of the time in filters and sorts,** as each is counted. Keeping a column's different strings once, with a number for each row, would help. It's
  left out until step 3's times are in, and doesn't change what a program writes.

## Left out

- **Pivot and melt.** The issue says "if cheap". They're quick to add over groups once someone wants them.
- **Parquet, Arrow and Iceberg:** [#72](https://github.com/jharrilim/duckstruct/issues/72) and [#73](https://github.com/jharrilim/duckstruct/issues/73).
- **An index,** as pandas' rows have. A key is a column.
- **Planning a whole chain before running it,** as Polars can. Expressions leave room for it.
- **`collect`,** an aggregate that gives each group's values: it needs a column of arrays.

## To be decided

1. **Expressions or closures for `filter`?** Expressions, above. `filter(f(row) = row.f64("age") > 30)`, close to what the issue has, reads more like the rest of the
   language, but took 2.5 times as long, and a wrong name would have to stop the program.
2. **Is a wrong column name an `Err` or a stop?** An `Err`, above, at the cost of a `?` at each step. `tensor` stops on a shape that doesn't fit.
3. **`dataframe::DataFrame`, or the issue's `df`?** The other modules have whole words for names.
