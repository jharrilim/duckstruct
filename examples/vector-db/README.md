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
| `POST /search` | The vectors most like `vector`, the best first. `k` is how many (10 if it's left out, and 1000 at most). With `tags`, only those that have all of them |
| `GET /stats` | How many vectors there are, how long each is, and how many searches there have been |

A score is the cosine of the angle between two vectors: 1 when they point the same way, 0 at
a right angle, and -1 when they point opposite ways.

A request that doesn't make sense gets a `400` that says why, and an id that isn't there a
`404`.

| Setting | Is |
|---|---|
| `DIMENSIONS` | How many numbers each vector has (384 if it isn't set) |
| `PORT` | The port to listen on, for connections from anywhere rather than only this machine |

**What it holds is only in memory, for now:** stopping it loses it.

## How it's made

| Module | Has |
|---|---|
| `main.ds` | The settings, and starting the server |
| `api.ds` | What each request does |
| `keeper.ds` | The task that holds the index |
| `index.ds` | The index: ids, tags and vectors, and adding, removing and searching |
| `exact.ds` | Searching by comparing with every vector |
| `best.ds` | The best few of what a search meets |
| `vectors.ds` | Arithmetic on vectors |

A value never changes in Duckstruct, so a request can't change an index the others see.
Instead one task holds it. A request sends that task a question on a channel, along with a
channel for the answer, and the task goes on with the index the question leaves. As nothing
else holds the index, its arrays are changed in place, however large they are.

Run its tests with:

```bash
ds test examples/vector-db
```
