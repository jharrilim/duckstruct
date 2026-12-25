# A vector database

Keeps vectors, each with an id and some tags, and finds the ones most like another. That's
how search by meaning works: a model makes a vector of each text, and texts that mean
similar things get vectors that point in similar directions.

It doesn't make the vectors. Any model's will do, as long as they all have the same length.

## Run it

It needs a `ds` built with `cargo build --release --features llvm`. From the repo root:

```bash
DIMENSIONS=3 ds run --release examples/vector-db
```

It listens on `http://127.0.0.1:8080` until it's stopped. From another terminal, add a few
vectors:

```bash
curl -X PUT -d '{"vector": [0.9, 0.1, 0.0], "tags": {"kind": "bird"}}' http://127.0.0.1:8080/vectors/duck
```

```bash
curl -X PUT -d '{"vector": [0.8, 0.3, 0.1], "tags": {"kind": "bird"}}' http://127.0.0.1:8080/vectors/goose
```

```bash
curl -X PUT -d '{"vector": [0.1, 0.2, 0.9]}' http://127.0.0.1:8080/vectors/pond
```

And find the two most like another:

```bash
curl -d '{"vector": [1, 0, 0], "k": 2}' http://127.0.0.1:8080/search
```

```json
{"results":[{"id":"duck","score":0.9938837289810181,"tags":{"kind":"bird"}},{"id":"goose","score":0.9299811124801636,"tags":{"kind":"bird"}}]}
```

## Requests

| Request | Does |
|---|---|
| `PUT /vectors/:id` | Adds a vector, or replaces the one with that id: `{"vector": [...], "tags": {...}}`. `tags` are text, and can be left out |
| `GET /vectors/:id` | Gives it back, scaled to a length of 1 |
| `DELETE /vectors/:id` | Removes it |
| `POST /search` | The vectors most like `vector`, the best first: `{"vector": [...]}`, and any of the settings below |
| `GET /stats` | How many vectors there are, how long each is, and how many searches there have been |

A search can be told more:

| Setting | Is |
|---|---|
| `k` | How many to find: 10 if it's left out, and 1000 at most |
| `tags` | Only vectors that have all of these are found |
| `candidates` | How many of the nearest to look for, of which the `k` best are given: 50 if it's left out, and 1000 at most. With more, fewer are missed, and it takes longer |
| `exact` | With `true`, it compares with every vector, so none is missed |

A score is the cosine of the angle between two vectors: 1 when they point the same way, 0 at
a right angle, and -1 when they point opposite ways.

A request that doesn't make sense gets a `400` that says why, and an id that isn't there a
`404`.

| Setting | Is |
|---|---|
| `DIMENSIONS` | How many numbers each vector has (384 if it isn't set) |
| `PORT` | The port to listen on, for connections from anywhere rather than only this machine |

## How it searches

Comparing with every vector takes longer the more there are. So each vector is linked to some of
those near it, and a search goes from link to link towards the one it's given. That's a graph called
HNSW. It can miss some, though few: of 20,000 vectors in 1,000 clusters, it found all of the 10
nearest for each of 200 searches, in a fifth of the time.

It compares with every vector instead when that's quicker: when there are few vectors, or few have
the tags asked for.

A vector that's removed or replaced stays in the graph for others to be found through, and isn't
found itself. Once over a quarter of them are like that, the graph is built again without them. That
holds up other requests: some 2.5 seconds for 15,000 vectors of 128 numbers.

**What it holds is only in memory, for now:** stopping it loses it.

## How it's made

| Module | Has |
|---|---|
| `main.ds` | The settings, and starting the server |
| `api.ds` | What each request does |
| `keeper.ds` | The task that holds the index |
| `index.ds` | The index: ids, tags and vectors, and adding, removing and searching |
| `graph.ds` | Searching along the graph, and adding to it |
| `exact.ds` | Searching by comparing with every vector |
| `best.ds` | The best few of what an exact search meets |
| `heap.ds` | A heap, for the graph's searches |
| `vectors.ds` | Arithmetic on vectors |
| `seeded.ds` | Numbers that look random, but are the same each time |
| `sample.ds` | Made-up vectors in clusters, for the tests |

A value never changes in Duckstruct, so a request can't change an index the others see.
Instead one task holds it. A request sends that task a question on a channel, along with a
channel for the answer, and the task goes on with the index the question leaves. As nothing
else holds the index, its arrays are changed in place, however large they are.

Run its tests with:

```bash
ds test examples/vector-db
```
