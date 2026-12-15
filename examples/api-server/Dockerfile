# syntax=docker/dockerfile:1
# The API server as a small image. It builds the `ds` compiler too, so build it from the
# repo's root:
#
#   docker build -f examples/api-server/Dockerfile -t ducks .
#   docker run --rm -p 8080:8080 ducks
FROM rust:bookworm AS build

# LLVM 21, which `ds` makes native programs with, from LLVM's own packages.
RUN apt-get update \
  && apt-get install -y --no-install-recommends ca-certificates curl \
  && curl -fsSL https://apt.llvm.org/llvm-snapshot.gpg.key -o /etc/apt/trusted.gpg.d/llvm.asc \
  && echo "deb https://apt.llvm.org/bookworm/ llvm-toolchain-bookworm-21 main" \
    > /etc/apt/sources.list.d/llvm.list \
  && apt-get update \
  && apt-get install -y --no-install-recommends clang-21 llvm-21-dev libpolly-21-dev \
  && rm -rf /var/lib/apt/lists/*

# Where LLVM is, for the crate that links it into `ds`.
ENV LLVM_SYS_211_PREFIX=/usr/lib/llvm-21

WORKDIR /duckstruct
COPY Cargo.toml Cargo.lock ./
COPY src src
COPY crates crates
RUN cargo build --release --locked --features llvm --bin ds

COPY examples/api-server examples/api-server
RUN target/release/ds compile examples/api-server

# Only the program: SQLite is inside it.
FROM debian:bookworm-slim
# `tini` passes on the signal that stops a container, which a program running as its first
# process would otherwise never see. (`exec`, below, puts it in place of the shell that
# runs the command, which would keep the signal to itself.)
RUN apt-get update \
  && apt-get install -y --no-install-recommends tini \
  && rm -rf /var/lib/apt/lists/*
COPY --from=build /duckstruct/examples/api-server/output/llvm/api-server /usr/local/bin/
# Hosts run containers as a user who can't write just anywhere. This doesn't outlive the
# container: mount a volume and set DATABASE to a file in it to keep the ducks.
ENV DATABASE=/tmp/ducks.db PORT=8080
USER nobody
CMD exec tini -s -- api-server
