# syntax=docker/dockerfile:1
# Memory limits are not set here—they apply when the container RUNs (Compose `mem_limit` or `docker run --memory`).
FROM rust:bookworm
WORKDIR /usr/src/duckstruct

RUN apt-get update \
  && apt-get install -y --no-install-recommends ca-certificates curl \
  && rm -rf /var/lib/apt/lists/*

# Optional LLVM 21 for `cargo test -p codegen --features llvm`. Build with: --build-arg WITH_LLVM=1
ARG WITH_LLVM=0
ENV LLVM_CONFIG_PATH=/usr/bin/llvm-config-21 \
  LIBCLANG_PATH=/usr/lib/llvm-21/lib
RUN set -eu; \
  if [ "${WITH_LLVM}" = "1" ]; then \
    apt-get update \
      && apt-get install -y --no-install-recommends \
        lsb-release gnupg wget software-properties-common \
      && rm -rf /var/lib/apt/lists/*; \
    export DEBIAN_FRONTEND=noninteractive; \
    curl -LsSf https://apt.llvm.org/llvm.sh -o /tmp/llvm.sh \
      && chmod +x /tmp/llvm.sh \
      && /tmp/llvm.sh 21 \
      && apt-get install -y --no-install-recommends \
        llvm-21-dev clang-21 libpolly-21-dev \
      && rm -rf /var/lib/apt/lists/* /tmp/llvm.sh; \
  fi

COPY . .
RUN cargo fetch
# To cap RAM during image build: docker buildx build ... --memory=512m ...
RUN cargo build --workspace --tests
# Pre-compile LLVM backend so `compose run` (tight mem_limit) need not rerun rustc codegen.
RUN set -eu; \
  if [ "${WITH_LLVM}" = "1" ]; then \
    cargo build -p codegen --features llvm --tests; \
  fi

# Override with e.g. `cargo test -p codegen --features llvm` when WITH_LLVM=1
CMD ["cargo", "test", "--workspace"]
