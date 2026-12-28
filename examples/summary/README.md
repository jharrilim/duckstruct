# Summing up a file

Reads any CSV or JSON lines file, and filters, joins, groups and sorts its rows by the columns it's told to. The program doesn't
know what columns there are until it runs, which is what [`dataframe`](../../site/src/content/docs/docs/reference/dataframe.md) is for.

## Run it

It needs a `ds` built with `cargo build --release --features llvm`. From this directory:

```bash
ds compile
```

`sales.csv` has what some made-up shops sold, a row for each day and shop with a sale:

```bash
./output/llvm/summary sales.csv --rows 3
```

```text
day         shop    item         price  count
2024-01-01  Oslo    Bread, dry    12.5      9
2024-01-01  Bergen  Rubber duck     49      2
2024-01-01  Moss    Rubber duck     49      2
207 rows, 204 not shown
```

What did each region earn? The regions are in another file, and what a row earned is in neither:

```bash
./output/llvm/summary sales.csv --join shops.csv --on shop --with 'total=price*count' --by region --sum total --median count --sort 'sum of total' --descending
```

```text
region  rows  sum of total  median of count
East     113       39960.7                6
West      57       18167.4                5
North     37        7446.6                5
3 rows
```

And which sales did someone forget to count?

```bash
./output/llvm/summary sales.csv --where count= --where 'day>=2024-02' --column day --column shop
```

```text
day         shop
2024-02-01  Oslo
2024-02-13  Oslo
2024-02-27  Tromsø
2024-03-02  Bergen
2024-03-12  Moss
5 rows
```

`--to report.csv` writes the result instead of showing it, as JSON lines if the name ends in `.jsonl`. `--describe` says how each column of
numbers is spread, and `--help` lists the rest.

## How it works

1. **The file becomes a table** (`main.ds`). `DataFrame::from_csv` finds out what each column holds from what's in it.
2. **What's asked is done in one order** (`report.ds`), whatever order the flags are in: join, make columns, keep some rows, group, sort, choose columns.
   Each step takes a table and gives another, so the file has little more than a line for each.
3. **A condition is told what its column holds** (`conditions.ds`). `count>=3` compares numbers and `shop=Oslo` strings, so there's a case for each
   `Kind`. It takes the column out as an array, works out whether each row holds, and keeps those that do.
4. **A new column is an array** (`made.ds`), made in a loop from two others and added to the table.
5. **Mistakes are values.** A column that isn't there or a number that isn't one is a `Result::Err` all the way to `main.ds`, which prints what it says.

`ds test` runs the tests beside them.

A program that knows its columns when it's written needs none of this: an array of a struct has `group_by`, `join_by` and `sort_by` too, and its
fields are checked before it runs.
