# syntax=docker/dockerfile:1
# Memory limits are not set here—they apply when the container RUNs (Compose `mem_limit` or `docker run --memory`).
FROM rust:bookworm
WORKDIR /usr/src/duckstruct

RUN apt-get update \
  && apt-get install -y --no-install-recommends ca-certificates curl \
  && rm -rf /var/lib/apt/lists/*

# Clippy, to lint the LLVM backend, which the host can't build without LLVM installed:
# `runt docker test --llvm -- cargo clippy -p codegen --features llvm --tests`.
RUN rustup component add clippy

# Optional LLVM 22 for `cargo test -p codegen --features llvm`. Build with: --build-arg WITH_LLVM=1
# (With an emulator, for running programs on a processor older than this one.)
ARG WITH_LLVM=0
ENV LLVM_CONFIG_PATH=/usr/bin/llvm-config-22 \
  LIBCLANG_PATH=/usr/lib/llvm-22/lib
RUN set -eu; \
  if [ "${WITH_LLVM}" = "1" ]; then \
    apt-get update \
      && apt-get install -y --no-install-recommends \
        lsb-release gnupg wget software-properties-common \
      && rm -rf /var/lib/apt/lists/*; \
    export DEBIAN_FRONTEND=noninteractive; \
    curl -LsSf https://apt.llvm.org/llvm.sh -o /tmp/llvm.sh \
      && chmod +x /tmp/llvm.sh \
      && /tmp/llvm.sh 22 \
      && apt-get install -y --no-install-recommends \
        llvm-22-dev clang-22 libpolly-22-dev qemu-user \
      && rm -rf /var/lib/apt/lists/* /tmp/llvm.sh; \
  fi

# The image holds only the toolchain. The source is bind-mounted at run time and `target/`
# and the cargo registry live in named volumes (see docker-compose.yml), so builds reuse
# one shared target and the image only changes when this file does. The Runtfile compiles
# in a roomier container first, so tests then run under the tight memory limit.

# Override with e.g. `cargo test -p codegen --features llvm` when WITH_LLVM=1
CMD ["cargo", "test", "--workspace"]
