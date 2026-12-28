# Tables, against pandas and Polars

The [`dataframe`](../../site/src/content/docs/docs/reference/dataframe.md) module, and the two libraries Python programs use for the same.

```bash
runt bench-dataframe                      # a million rows, about two minutes once built
runt bench-dataframe -- --rows 100000     # a quicker look
```

It needs LLVM 22 to build `ds` with, and pandas, `pyarrow` and Polars for Python: `pip install pandas pyarrow polars`. Whichever of pandas and Polars isn't there is left
out. With a `ds` built already, `python3 bench/dataframe/run.py --ds path/to/ds` does the rest.

## What's compared

`run.py` writes three files: a million sales (a shop, one of 50; a kind, one of 7; an item's number; a price; and a count, of which one in twenty is missing),
40 of the shops, and all 100,003 items. [`operations.ds`](operations.ds) and [`peers.py`](peers.py) do the same with them:

- **Each operation by itself,** timed inside the program, the best of 7.
- **A whole program,** from start to exit: read the sales, keep those of three or more, work out a total, join the shops for their regions, sum by region, sort, and write it.

## What keeps it fair

- **They must get the same.** For each operation, `run.py` stops if the number of rows or what all their numbers add up to differs, and for the whole program if any row does.
- **Each is written as its own documentation would.** For Polars the whole program is one lazy plan, which reads only the columns it needs; operations by themselves are eager, as they are in the others.
- **pandas doesn't have to sort groups,** as it does unless told not to, and has `pyarrow` for its strings. Without it, what goes by a string takes 2 to 3.4 times as long, but for the join, which takes 0.7.
- **Rows can come out in any order from the others.** Here a sort leaves equal rows as they were, and groups and joins keep the order rows were in.
- **Polars uses each processor there is,** and the others one. So it's here twice.

## Results

Measured on 2026-12-28, best of 7 rounds, with pandas 3.0.5, `pyarrow` 27.0.0 and Polars 2.2.0, on a cloud machine with 4 processors (Intel Xeon, 2.30 GHz, with AVX-512) shared
with others. Its times move by 10% or so between runs.

| 1,000,000 rows, ms | Duckstruct | pandas | Polars, one thread | Polars, 4 threads |
|---|--:|--:|--:|--:|
| Read the file | 172.5 | 264.7 | 68.0 | 22.2 |
| Write it | 181.6 | 1140.1 | 76.8 | 26.2 |
| `filter`, by a number | 16.4 | 12.1 | 6.7 | 2.1 |
| `with` a product of two columns | 0.8 | 1.2 | 1.2 | 0.5 |
| `fill_missing` | 0.8 | 1.7 | 0.8 | 0.5 |
| `sum`, by a string | 16.4 | 12.9 | 10.5 | 3.5 |
| `sum`, by 100,003 ids | 4.8 | 24.5 | 34.0 | 12.5 |
| `sum`, `mean`, `min` and `max`, by two strings | 36.5 | 50.5 | 47.8 | 16.8 |
| `median`, by a string | 33.3 | 26.6 | 23.8 | 10.9 |
| `sort_by` a number | 86.3 | 87.6 | 61.0 | 42.5 |
| `sort_by` a string | 71.8 | 202.8 | 274.7 | 74.7 |
| `join`, by a string, with 40 rows | 42.6 | 105.5 | 54.8 | 19.9 |
| `join`, by ids, with 100,003 rows | 30.0 | 64.7 | 61.5 | 24.2 |

| A whole program | Duckstruct | pandas | Polars, one thread | Polars, 4 threads |
|---|--:|--:|--:|--:|
| From start to exit, ms | 351 | 707 | 233 | 190 |
| The most memory held, MB | 202 | 340 | 129 | 151 |

What's behind the larger gaps:

- **Reading and writing files** is what Polars does best: it goes through a file many bytes at a time. Here it's a byte at a time.
- **By a string,** Polars and `pyarrow` keep a column's text end to end in one block. Here each row has a string of its own, which is what makes `strings("shop")` an ordinary
  array that costs nothing to take out. Copying them is most of `filter`.
- **By ids,** whole numbers that aren't far apart are numbered with an array here, where the others hash them.
- **`sort_by` a string** sorts the 50 different ones, and then rows by their places.
- **A whole program** is mostly reading. Python and its libraries take about 0.1 s to start with Polars, and 0.2 with pandas.
