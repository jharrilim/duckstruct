"""The same operations as `operations.ds`, with pandas or Polars:

    python3 peers.py pandas|polars FOLDER ROUNDS|report

Each does them as its own documentation would, and prints what `operations.ds` does.
"""

import math
import sys
import time

library, folder, rounds = sys.argv[1:4]
AGGREGATES = ["sum", "mean", "min", "max"]


def timed(name, work, total):
    best = math.inf
    for _ in range(int(rounds)):
        start = time.perf_counter()
        table = work()
        best = min(best, time.perf_counter() - start)
    print(f"{name}\t{best * 1000}\t{len(table)}\t{total(table)}")


def with_pandas():
    import pandas as pd

    def read(name):
        return pd.read_csv(f"{folder}/{name}.csv")

    sales, shops = read("sales"), read("shops")
    if rounds == "report":
        some = sales[sales["count"] >= 3]
        some = some.assign(total=some["price"] * some["count"]).merge(shops, on="shop")
        groups = some.groupby("region", sort=False).agg(total=("total", "sum"), price=("price", "mean"))
        groups.reset_index().sort_values("total", ascending=False).to_csv(f"{folder}/report.csv", index=False)
        return
    items = read("items")
    total = lambda t: float(t.select_dtypes("number").sum().sum())
    by = lambda keys: sales.groupby(keys, sort=False, as_index=False)["price"]
    whole = sales.dropna(subset=["count"]).astype({"count": "int64"})

    def write():
        sales.to_csv(f"{folder}/out.csv", index=False)
        return shops

    timed("read_csv", lambda: read("sales"), total)
    timed("write_csv", write, total)
    timed("filter", lambda: sales[sales["price"] > 50], total)
    timed("with", lambda: whole.assign(total=whole["price"] * whole["count"]), total)
    timed("fill_missing", lambda: sales.fillna({"count": 0}), total)
    timed("group_text", lambda: by("shop").sum(), total)
    timed("group_ids", lambda: by("item").sum(), total)
    timed("group_two", lambda: by(["shop", "kind"]).agg(AGGREGATES), total)
    timed("group_median", lambda: by("shop").median(), total)
    timed("sort_number", lambda: sales.sort_values("price"), total)
    timed("sort_text", lambda: sales.sort_values("shop"), total)
    timed("join_text", lambda: sales.merge(shops, on="shop"), total)
    timed("join_ids", lambda: sales.merge(items, on="item"), total)


def with_polars():
    import polars as pl
    import polars.selectors as cs

    def read(name):
        return pl.read_csv(f"{folder}/{name}.csv")

    if rounds == "report":
        # As one plan, worked out before anything's read: what Polars is made for.
        (
            pl.scan_csv(f"{folder}/sales.csv")
            .filter(pl.col("count") >= 3)
            .with_columns(total=pl.col("price") * pl.col("count"))
            .join(pl.scan_csv(f"{folder}/shops.csv"), on="shop")
            .group_by("region")
            .agg(pl.col("total").sum(), pl.col("price").mean())
            .sort("total", descending=True)
            .collect()
            .write_csv(f"{folder}/report.csv")
        )
        return
    sales, shops, items = read("sales"), read("shops"), read("items")
    total = lambda t: float(sum(column.sum() for column in t.select(cs.numeric())))
    price = pl.col("price")
    whole = sales.drop_nulls("count")

    def write():
        sales.write_csv(f"{folder}/out.csv")
        return shops

    four = [price.sum(), price.mean().alias("mean"), price.min().alias("min"), price.max().alias("max")]
    timed("read_csv", lambda: read("sales"), total)
    timed("write_csv", write, total)
    timed("filter", lambda: sales.filter(price > 50), total)
    timed("with", lambda: whole.with_columns(total=price * pl.col("count")), total)
    timed("fill_missing", lambda: sales.with_columns(pl.col("count").fill_null(0)), total)
    timed("group_text", lambda: sales.group_by("shop").agg(price.sum()), total)
    timed("group_ids", lambda: sales.group_by("item").agg(price.sum()), total)
    timed("group_two", lambda: sales.group_by("shop", "kind").agg(four), total)
    timed("group_median", lambda: sales.group_by("shop").agg(price.median()), total)
    timed("sort_number", lambda: sales.sort("price"), total)
    timed("sort_text", lambda: sales.sort("shop"), total)
    timed("join_text", lambda: sales.join(shops, on="shop"), total)
    timed("join_ids", lambda: sales.join(items, on="item"), total)


{"pandas": with_pandas, "polars": with_polars}[library]()
