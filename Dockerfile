# syntax=docker/dockerfile:1
# Dockerfile - Build the single-container development environment for local compiler work.

ARG QEMU_VERSION=11.2.0
ARG QEMU_COMMIT=88504569ca0b866453260fbc01f7990bbbf40b47
ARG HERDR_VERSION=0.9.5
ARG MERGETRAIN_VERSION=3.8.0
ARG OCAML_VERSION=5.5.2
ARG OPAM_VERSION=2.6.1
ARG NODE_VERSION=26.15.1
ARG RUST_VERSION=1.100.1
FROM node:${NODE_VERSION}-trixie-slim AS node
FROM rust:${RUST_VERSION}-slim-trixie AS rust
RUN --mount=type=cache,target=/usr/local/rustup/downloads \
    rustup target add aarch64-unknown-linux-gnu x86_64-unknown-linux-gnu && \
    rm -rf /usr/local/rustup/tmp/*

FROM ubuntu:resolute AS ocaml-builder
ARG OCAML_VERSION
ARG PROXY_CA_CERT_B64
RUN --mount=type=cache,target=/var/cache/apt,sharing=locked \
    --mount=type=cache,target=/var/lib/apt/lists,sharing=locked \
    apt-get update && apt-get install -y --no-install-recommends \
      build-essential ca-certificates curl
RUN if [ -n "$PROXY_CA_CERT_B64" ]; then \
      printf '%s' "$PROXY_CA_CERT_B64" | base64 --decode > /usr/local/share/ca-certificates/proxy-ca.crt; \
      update-ca-certificates; \
    fi
WORKDIR /ocaml-build
# Parallel bootstrap can produce invalid compiled interfaces in the image build.
RUN curl --fail --location --retry 2 \
      "https://github.com/ocaml/ocaml/archive/refs/tags/${OCAML_VERSION}.tar.gz" \
      --output ocaml.tar.gz && \
    echo 'bb3ffef5e4fce4f04915b9f254f570663311e1f227fd669aa87a5ef7de9a1523  ocaml.tar.gz' | sha256sum --check && \
    tar --extract --gzip --file ocaml.tar.gz --strip-components=1 && \
    ./configure --prefix=/opt/ocaml && \
    make -j1 world.opt && make install

FROM ubuntu:resolute AS qemu-builder
ARG QEMU_VERSION
ARG QEMU_COMMIT
ARG PROXY_CA_CERT_B64

RUN --mount=type=cache,target=/var/cache/apt,sharing=locked \
    --mount=type=cache,target=/var/lib/apt/lists,sharing=locked \
    apt-get update && \
    apt-get install -y --no-install-recommends \
      build-essential \
      ca-certificates \
      git \
      libglib2.0-dev \
      ninja-build \
      pkg-config \
      python3 \
      python3-venv

RUN if [ -n "$PROXY_CA_CERT_B64" ]; then \
      printf '%s' "$PROXY_CA_CERT_B64" | base64 --decode > /usr/local/share/ca-certificates/proxy-ca.crt; \
      update-ca-certificates; \
    fi

RUN git clone --depth 1 --branch "v${QEMU_VERSION}" \
      https://gitlab.com/qemu-project/qemu.git /qemu
RUN test "$(git -C /qemu rev-parse HEAD)" = "$QEMU_COMMIT"

WORKDIR /qemu/build
RUN ../configure \
      --target-list=aarch64-linux-user,x86_64-linux-user \
      --enable-plugins \
      --disable-system \
      --disable-docs \
      --disable-tools
RUN ninja qemu-aarch64 qemu-x86_64 tests/tcg/plugins/libinsn.so
RUN ./qemu-aarch64 --version | grep -F "qemu-aarch64 version ${QEMU_VERSION}" && \
    ./qemu-x86_64 --version | grep -F "qemu-x86_64 version ${QEMU_VERSION}"
RUN strip --strip-unneeded qemu-aarch64 qemu-x86_64 tests/tcg/plugins/libinsn.so && \
    mkdir -p /opt/dcb/qemu && \
    cp qemu-aarch64 qemu-x86_64 tests/tcg/plugins/libinsn.so /opt/dcb/qemu/

# Keep the runtime and builders on the same Ubuntu release (26.04).
FROM docker.io/docker/sandbox-templates:codex@sha256:2ef10a29ac5e608db28e88d75e40dadde55d1e311d83a68d36c5335d82af701a
ARG TARGETARCH
ARG PROXY_CA_CERT_B64
ARG HERDR_VERSION
ARG MERGETRAIN_VERSION
ARG OCAML_VERSION
ARG OPAM_VERSION
ARG NODE_VERSION
ARG RUST_VERSION

USER root

# Install the native compiler and reference benchmark toolchains.
COPY --from=ocaml-builder /opt/ocaml /opt/ocaml
COPY --from=node /usr/local /usr/local
COPY --from=rust /usr/local/cargo /usr/local/cargo
COPY --from=rust /usr/local/rustup /usr/local/rustup
COPY --from=qemu-builder /opt/dcb/qemu /opt/dcb/qemu

RUN --mount=type=cache,target=/var/cache/apt,sharing=locked \
    --mount=type=cache,target=/var/lib/apt/lists,sharing=locked \
    case "$TARGETARCH" in \
      amd64) cross_packages="gcc-aarch64-linux-gnu libc6-dev-arm64-cross" ;; \
      arm64) cross_packages="gcc-x86-64-linux-gnu libc6-dev-amd64-cross" ;; \
      *) echo "Unsupported image architecture: $TARGETARCH" >&2; exit 1 ;; \
    esac && \
    apt-get update && apt-get upgrade -y && \
    apt-get install -y --no-install-recommends \
      bash-completion \
      build-essential \
      ca-certificates \
      curl \
      file \
      git \
      gzip \
      htop \
      hyperfine \
      jq \
      less \
      libatomic1 \
      libglib2.0-0t64 \
      libgmp-dev \
      libsqlite3-dev \
      libssl3t64 \
      libstdc++6 \
      pkg-config \
      python3 \
      python3-venv \
      python3-yaml \
      rsync \
      shellcheck \
      sudo \
      tzdata \
      unzip \
      valgrind \
      vim \
      zlib1g \
      $cross_packages

RUN if [ -n "$PROXY_CA_CERT_B64" ]; then \
      printf '%s' "$PROXY_CA_CERT_B64" | base64 --decode > /usr/local/share/ca-certificates/proxy-ca.crt; \
      update-ca-certificates; \
    fi

RUN case "$TARGETARCH" in \
      amd64) opam_arch=x86_64; opam_sha=b533d393a6967150d6ef41cb3d71e147e93ecbabeb59e921aa412c0ae79ebe3d ;; \
      arm64) opam_arch=arm64; opam_sha=8b24ef2f3f44a31763f54878454fb52afa1f2db7e00abed58b8d4e7ee7e290a6 ;; \
      *) echo "Unsupported image architecture: $TARGETARCH" >&2; exit 1 ;; \
    esac && \
    curl --fail --location --retry 2 \
      "https://github.com/ocaml/opam/releases/download/${OPAM_VERSION}/opam-${OPAM_VERSION}-${opam_arch}-linux" \
      --output /usr/local/bin/opam && \
    echo "$opam_sha  /usr/local/bin/opam" | sha256sum --check && \
    chmod 0755 /usr/local/bin/opam && \
    opam --version | grep -Fx "$OPAM_VERSION"

RUN python3 -m venv /opt/mergetrain && \
    /opt/mergetrain/bin/pip install --no-cache-dir "mergetrain==${MERGETRAIN_VERSION}" && \
    ln -s /opt/mergetrain/bin/mergetrain /usr/local/bin/mergetrain && \
    mergetrain --version

# only chown what agent doesn't own: chown -R copies every file into a new layer
RUN mkdir -p /workspace && \
    find /home/agent /workspace \( ! -user agent -o ! -group agent \) -exec chown agent:agent {} +

USER agent
ENV HOME=/home/agent
ENV CARGO_HOME=/usr/local/cargo
ENV RUSTUP_HOME=/usr/local/rustup
ENV PATH=/home/agent/.opam/dark/bin:/opt/ocaml/bin:/home/agent/.local/bin:/usr/local/cargo/bin:$PATH
ENV OPAM_SWITCH_PREFIX=/home/agent/.opam/dark
ENV OCAMLPATH=/home/agent/.opam/dark/lib
ENV CAML_LD_LIBRARY_PATH=/home/agent/.opam/dark/lib/stublibs:/opt/ocaml/lib/ocaml/stublibs

# Native compiler dependencies use a pinned switch.
RUN opam init --bare --disable-sandboxing --yes && \
    opam switch create dark "ocaml-system.${OCAML_VERSION}" --yes
# Topkg defaults to four internal jobs regardless of Opam's --jobs setting.
# Serial ocamlbuild avoids concurrent writes to Uucp interface files.
RUN --mount=type=bind,source=dependencies.lock,target=/tmp/native-dependencies.lock \
    --mount=type=cache,target=/home/agent/.opam/download-cache,uid=1000,gid=1000,sharing=locked \
    printf '#!/bin/sh\nexec ocamlbuild "$@" -j 1\n' > /tmp/serial-ocamlbuild && \
    chmod 0755 /tmp/serial-ocamlbuild && \
    sed '/^[[:space:]]*#/d; /^[[:space:]]*$/d' /tmp/native-dependencies.lock | \
    xargs env HOST_OS_OCAMLBUILD=/tmp/serial-ocamlbuild opam install --switch=dark --yes --jobs=1 --no-depexts && \
    rm /tmp/serial-ocamlbuild

# Verify the installed compiler and reference toolchains in the runtime image.
RUN ocamlc -version | grep -Fx "$OCAML_VERSION" && \
    ocamlopt -version | grep -Fx "$OCAML_VERSION" && \
    node --version | grep -Fx "v${NODE_VERSION}" && \
    rustc --version | cut -d ' ' -f 2 | grep -Fx "$RUST_VERSION" && \
    npm --version && cargo --version && dune --version && ocamlformat --version

RUN --mount=type=bind,source=scripts/install-herdr.sh,target=/tmp/install-herdr.sh \
    bash /tmp/install-herdr.sh "$TARGETARCH" "$HERDR_VERSION"

COPY --chown=agent:agent config/herdr/config.toml /home/agent/.config/herdr/config.toml
COPY --chown=agent:agent config/herdr/plugins/auto-codex /home/agent/.local/share/herdr-plugins/auto-codex
RUN herdr plugin install szrenwei/herdr-agent-metrics \
      --ref 61fbcc0bddf399728191822458f07e719c506873 --yes && \
    herdr plugin install ryanlewis/herdr-workspace-renamer \
      --ref 06e255cc82300fad9ac045a5e146f65c8a0b59ec --yes && \
    herdr plugin install persiyanov/herdr-reviewr \
      --ref bb71050caa5d3a0b1a414527783eb7a772447f9f --yes && \
    herdr plugin install speardragon/herdr-plugin-manager \
      --ref 8ed222ab7efe735b3ef5e037e7ee81d6d7650e4e --yes && \
    herdr plugin link /home/agent/.local/share/herdr-plugins/auto-codex --enabled && \
    herdr integration install codex

RUN git config --global alias.ci commit && \
    git config --global alias.co checkout && \
    git config --global alias.st status

RUN echo 'parse_git_branch() { git branch 2>/dev/null | grep "^*" | sed "s/* //"; }' >> ~/.bashrc && \
    echo 'short_path() { pwd | sed "s|$HOME|~|"; }' >> ~/.bashrc && \
    echo 'PS1="\[\033[1;32m\]\u@dark\[\033[0m\]:\[\033[1;34m\]\$(short_path)\[\033[0m\]\[\033[1;33m\]\$(parse_git_branch | sed \"s/.*/ (&)/\")\[\033[0m\]\$ "' >> ~/.bashrc && \
    echo 'if [ -f /etc/bash_completion ]; then . /etc/bash_completion; fi' >> ~/.bashrc

USER root
COPY config/codex/config.toml /etc/codex/config.toml
COPY --chmod=0755 scripts/start-herdr-server.sh /usr/local/bin/start-herdr-server

RUN mkdir -p \
      /home/agent/.config/herdr \
      /home/agent/.local/state/herdr \
      /home/agent/.codex && \
    find \
      /home/agent/.config/herdr \
      /home/agent/.local/state/herdr \
      /home/agent/.codex \
      \( ! -user agent -o ! -group agent \) -exec chown agent:agent {} +

USER agent

WORKDIR /workspace

CMD ["sleep", "infinity"]
