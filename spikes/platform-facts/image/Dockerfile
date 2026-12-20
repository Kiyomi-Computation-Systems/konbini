# The platform-facts spike's image: a standalone SBCL binary that reaches
# SQLite and libargon2 through CFFI, in a final stage with no compiler,
# source or vendor tree, run as a non-root user (ADR 0015, "Image rules").
#
# Spike only. The tags are not pinned by digest, which the product's image
# must be. Build from the repository root, after `make deps`:
#
#   sh spikes/platform-facts/image/run.sh

FROM debian:trixie AS build
RUN apt-get update -qq \
 && apt-get install -y -qq --no-install-recommends libargon2-1 libsqlite3-0 make ca-certificates
WORKDIR /src
COPY Makefile ./
COPY ci ci
RUN sh ci/install-sbcl.sh /opt/sbcl
COPY . .
ENV PATH=/opt/sbcl/bin:$PATH PROBE_BINARY=/src/probe
RUN scripts/sbcl-sealed.sh --non-interactive --load spikes/platform-facts/image/build.lisp \
      >/tmp/build.log 2>&1 || { tail -n 40 /tmp/build.log; exit 1; }

FROM debian:trixie-slim
RUN apt-get update -qq \
 && apt-get install -y -qq --no-install-recommends libargon2-1 libsqlite3-0 \
 && rm -rf /var/lib/apt/lists/* \
 && useradd --uid 10001 --user-group --no-create-home --shell /usr/sbin/nologin probe \
 && mkdir -p /app/bin /app/data && chown 10001:10001 /app/data
COPY --from=build /src/probe /app/bin/probe
ENV LANG=C.UTF-8
USER 10001:10001
VOLUME /app/data
ENTRYPOINT ["/app/bin/probe"]
