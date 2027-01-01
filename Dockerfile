# The Konbini image (ADR 0015, "Image rules"). Four stages:
#
#   toolchain-base  the pinned Debian, its packages, SBCL, SQLite and
#                   libargon2. It changes only when one of those pins does.
#   toolchain       the base plus ocicl and the libraries of ocicl.csv. It
#                   changes when a library does, and then SBCL is not rebuilt.
#                   CI saves both as images (scripts/docker-image.sh keys them).
#   build           compiles one profile into a standalone executable, with
#                   no network (docker build --network=none).
#   final           the executable, the launcher, the health probe, the
#                   SQLite library and, for the profile `full`, libargon2, on
#                   the same pinned Debian, run as user 10001. Nothing of the toolchain, the sources or the vendor
#                   tree is copied into it; scripts/tests/docker-smoke.sh
#                   compares its whole filesystem with the base image's.
#
# Build it through scripts/docker-image.sh, which passes the pins from the
# Makefile, the toolchain images' tags, REVISION, VERSION and CREATED. A plain
# `docker build --build-arg SBCL_VERSION=... --build-arg SQLITE_VERSION=...
# --build-arg SQLITE_YEAR=... --build-arg ARGON2_VERSION=... .` also works end
# to end: the stage names are the defaults of TOOLCHAIN_BASE and TOOLCHAIN.
ARG TOOLCHAIN_BASE=toolchain-base
ARG TOOLCHAIN=toolchain

FROM debian:trixie-slim@sha256:faa19aad47c2bab02ff384beff2e98af8a452d6a089015a639b502e123d48979 AS toolchain-base

ARG SBCL_VERSION
ARG SQLITE_VERSION
ARG SQLITE_YEAR
ARG ARGON2_VERSION

RUN set -eu; \
    for name in SBCL_VERSION SQLITE_VERSION SQLITE_YEAR ARGON2_VERSION; do \
      eval "value=\${$name}"; \
      [ -n "$value" ] || { echo "toolchain: build argument $name is empty (use scripts/docker-image.sh)" >&2; exit 1; }; \
    done

ENV SBCL_VERSION=${SBCL_VERSION} \
    SQLITE_VERSION=${SQLITE_VERSION} \
    SQLITE_YEAR=${SQLITE_YEAR} \
    ARGON2_VERSION=${ARGON2_VERSION}

# What `make ocicl` and `make deps` need besides the install scripts' own
# packages: git for the ocicl clone.
RUN apt-get update -qq \
 && apt-get install -y -qq --no-install-recommends git make ca-certificates \
 && rm -rf /var/lib/apt/lists/*

COPY ci/install-sbcl.sh ci/checksums.sha256 /tmp/sbcl-ci/ci/
RUN sh /tmp/sbcl-ci/ci/install-sbcl.sh /opt/sbcl && rm -rf /tmp/sbcl-ci

COPY ci/install-sqlite.sh ci/checksums.sha256 /tmp/sqlite-ci/ci/
RUN sh /tmp/sqlite-ci/ci/install-sqlite.sh /opt/sqlite && rm -rf /tmp/sqlite-ci

COPY ci/install-argon2.sh ci/checksums.sha256 /tmp/argon2-ci/ci/
RUN sh /tmp/argon2-ci/ci/install-argon2.sh /opt/argon2 && rm -rf /tmp/argon2-ci

FROM ${TOOLCHAIN_BASE} AS toolchain

# libyaml, for the OpenAPI source reader (ADR 0008). The build stage below is
# FROM this one and has it; the runtime image does not. It is installed here,
# not in the build stage, which runs with no network, and not in
# toolchain-base, so that the image holding SBCL keeps its key.
RUN apt-get update -qq \
 && apt-get install -y -qq --no-install-recommends libyaml-0-2 \
 && rm -rf /var/lib/apt/lists/*

ENV OCICL_PREFIX=/src/.guix-env/ \
    XDG_DATA_HOME=/src/.guix-env/share \
    XDG_CONFIG_HOME=/src/.guix-env/config \
    XDG_CACHE_HOME=/src/.guix-env/cache \
    PATH=/opt/sbcl/bin:/src/.guix-env/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin \
    LD_LIBRARY_PATH=/opt/sqlite/lib:/opt/argon2/lib \
    LANG=C.UTF-8

WORKDIR /src
COPY Makefile ocicl.csv /src/
COPY scripts/sbcl-sealed.sh /src/scripts/sbcl-sealed.sh
RUN make ocicl </dev/null
RUN make deps </dev/null

FROM ${TOOLCHAIN} AS build

ARG PROFILE=spine
ARG REVISION=unknown

COPY Makefile ocicl.csv konbini.product.asd /src/
COPY scripts/ /src/scripts/
# `make doctor` holds the loaded libargon2 to this file's line.
COPY ci/checksums.sha256 /src/ci/checksums.sha256
COPY apps/ /src/apps/
COPY libraries/ /src/libraries/
COPY services/ /src/services/
RUN make doctor
RUN PROFILE="${PROFILE}" REVISION="${REVISION}" make build </dev/null

# The SQLite library is a symlink in its prefix; the final image needs the file.
# libargon2 is for Koseki (ADR 0015, "Password hashing and message
# authentication"), which the profile `full` alone holds. Both are found as
# LD_LIBRARY_PATH below says.
RUN set -eu; \
    mkdir -p /out/app/bin /out/app/lib /out/app/libexec /out/app/data; \
    cp "/src/build/konbini-${PROFILE}" /out/app/libexec/konbini; \
    cp -L /opt/sqlite/lib/libsqlite3.so.0 /out/app/lib/libsqlite3.so.0; \
    case "${PROFILE}" in \
      full) cp -L /opt/argon2/lib/libargon2.so.1 /out/app/lib/libargon2.so.1 ;; \
    esac

COPY docker/konbini docker/healthcheck /out/app/bin/
RUN chmod 0755 /out/app/bin/konbini /out/app/bin/healthcheck /out/app/libexec/konbini

FROM debian:trixie-slim@sha256:faa19aad47c2bab02ff384beff2e98af8a452d6a089015a639b502e123d48979

ARG REVISION=unknown
ARG VERSION=unknown
ARG CREATED=unknown

LABEL org.opencontainers.image.revision="${REVISION}" \
      org.opencontainers.image.version="${VERSION}" \
      org.opencontainers.image.created="${CREATED}"

RUN groupadd --system --gid 10001 konbini \
 && useradd --system --uid 10001 --gid 10001 --no-create-home --home-dir /app --shell /usr/sbin/nologin konbini

COPY --from=build /out/app/ /app/
RUN chown 10001:10001 /app/data

ENV LANG=C.UTF-8 \
    LD_LIBRARY_PATH=/app/lib

WORKDIR /app
USER 10001:10001
VOLUME /app/data
EXPOSE 5000
HEALTHCHECK --interval=10s --timeout=5s --start-period=60s --retries=3 CMD ["/app/bin/healthcheck"]
ENTRYPOINT ["/app/bin/konbini"]
CMD ["serve"]
