# AGENTS.md

## What this project is

Konbini is a JSON web API for RSS feeds, bookmarks, weather and user
accounts. It is a modular monolith: a set of ASDF systems in one
repository, built into a single standalone SBCL binary that runs in a
Docker container.

- Services: Koseki (accounts), Akaibu (bookmarks), Shimbun (RSS), Tenki
  (weather). Shared code lives in small libraries. Services never reach
  into each other's source.
- Overview: `.plans/konbini-monolith.org` and
  `.plans/konbini-rearchitecture-approach.org`. These are early
  documents; where an accepted decision record disagrees with them, the
  decision record wins.
- The accepted decision records in `.plans/decisions` are binding. Read
  the relevant ones before planning or changing a system. If this file
  and an accepted decision record disagree, stop and ask. A record whose
  status is "Proposed" is not binding yet: do not implement it until it
  is accepted.

**Status: between Phase 3 and Phase 4.** Phase 3, the Koseki vertical
slice, closed on 2027-01-01 (`.plans/phase-03-koseki.org`, "Review
record"): the first real service, under `services/koseki/`, with the real
stage 1 of the request path, the idempotency, leases and deletion
libraries, and account deletion. Phase 4 is the Akaibu service cutover
(`.plans/konbini-rearchitecture-approach.org`, "Phase 4"). Its plan,
`.plans/phase-04-akaibu.org`, was approved on 2027-01-01. Its first package,
WP42 (CI runs `make check` in two halves), is built; no other has started.
The planners' reports are in `.plans/phase-04-inputs/`.

- Build in the order of the plan's work packages. Each package starts with
  a failing test and names the deliberate defect that must make it fail.
- A decision the plan lists as open is put to the owner when the package
  that names it starts. Do not build past an open decision.
- The six spikes of `.plans/spike-plan.org` are finished. Their results
  are evidence; the rules for spike code below still hold.

The repository also holds the build toolchain and the spikes:

- The toolchain (`Makefile`, `scripts/`, `ocicl.csv`, the Guix files and
  the test-support system) is product work. It follows every rule in this
  file.
- A spike lives in `spikes/<name>/`, answers one written question, and
  ends in `spikes/<name>/RESULT.org`. Spike code is exempt from the
  test-first rule and from nothing else. Never copy spike code into the
  product, and never make anything outside `spikes/` depend on it.
- No service, library or application code is written until its phase
  begins. Phase 4 is built in the order of its plan's packages; nothing beyond
  them, but for work the owner names.
  `CHANGELOG.md` is created with the first release.
- The state models, the verification plan and the accepted decision
  records are frozen against review-and-fix rounds. Record a defect in
  `.plans/characterization/failure-ledger.org`; change the text only when
  a spike result or a decision requires it.

## Project guidelines

### Architecture

- Use the functional core / imperative shell pattern. The core is pure
  domain logic; the shell owns the environment, files, sockets, the
  clock, threads and the database.
- Follow the 12 Factor Apps philosophy. The same image runs in every
  environment, so:
  - **Config:** only the application shell reads the environment.
    Variables are named `KONBINI_*`. Everything else receives validated,
    immutable configuration values (ADR 0009).
  - **Secrets:** configuration holds an `env:NAME` or
    `file:/absolute/path` reference, never a literal secret. Never log a
    secret (ADR 0009).
  - **Build vs. run:** a build profile decides which services are
    compiled into the binary; the environment decides which are enabled
    (ADR 0002). Never read the environment at compile or load time: the
    value would be baked into the binary. Test code is exempt.
  - **Lifecycle:** the application serves `/health` and `/health/ready`
    and shuts down within a bounded time on SIGTERM (ADR 0007).
  - **Logs:** structured JSON, one event per line, to standard output
    or standard error. Never write log files.
  - **State:** the process keeps no local state except each service's
    SQLite database at its configured path and temporary backup
    destinations (ADR 0005).

### Layout & process

- Plans live in `/.plans`, decision records in `/.plans/decisions`
- Add entries to `CHANGELOG.md` for each release
- Run `make check` before every commit

### Makefile

- `make help` lists every target
- Targets required by ADR 0002: `help`, `doctor`, `deps`, `test`,
  `test-verbose`, `test-system SYSTEM=…`, `repl PROFILE=…`,
  `build PROFILE=…`, `verify-sealed`, `check`
- Also required: `lint` (see "Compiler policy"), and `ocicl` and
  `check-guix` (see "Guix development container")
- `make check` has two halves, `make check-tests` and `make
  check-processes`, which share no gate but `doctor`; CI runs each as a job
  of its own. Name a new gate in `check` and in one half: `make
  check-scripts` fails otherwise. All three print the seconds of each gate.
- Every target that starts SBCL goes through `scripts/sbcl-sealed.sh`.
  Never call `sbcl` directly.
- `make openapi-sources` reads the OpenAPI sources named in the Makefile's
  `OPENAPI_SOURCES` and writes their JSON under `build/openapi/`; the
  systems compile that JSON in (ADR 0008). Every target that compiles
  runs it first. Name a new source there. Loading a system without `make`
  after editing a source stops with a line that says so.
- `make check-openapi` composes every legal enablement of every profile
  and holds the result to the publication rules; `make openapi
  PROFILE=…` writes the composed document and its digest under
  `build/openapi/`. The HTTP contract suite (`apps/konbini/tests/
  contract-tests.lisp`) holds every answer to the document and keeps a
  ledger that fails both ways: a new operation needs a test for each
  status and media type it documents.
- There are two profiles, `spine` and `full`. `scripts/profiles.lisp`
  holds the table and `scripts/checked-name.sh` the same names; `make
  check-profile-names` holds the two equal. `make check-full` builds the
  `full` executable and runs the process tests against it
  (`scripts/tests/full-test.sh` and `deletion-test.sh`). Both profiles
  have an image: `make docker-smoke [PROFILE=spine|full]` builds and tests
  it; that of `full` is never released, and CI smokes it on x86-64 only.
- The process tests (`check-executable`, `check-serve`, `check-runtime`,
  `check-operator`, `check-full`, `check-standalone`) run executables that
  `scripts/process-build.sh` builds in a copy of the tree and then deletes
  the copy, so none of them has the source in reach. `make build
  PROFILE=…` alone still builds in the tree. `make check-repl` runs `make
  repl` for each profile without a terminal.

### Testing & mutation discipline

- Use TDD / test-driven development
- A test that passes whether the code is right or wrong is worse than no
  test.
- A test is not finished when it passes. It is finished when you have
  watched it fail.
- Prefer a check to a comment.
- Use Parachute.
- Property tests use the project-local harness in
  `konbini.lib.test-support` (seeded random source, generators,
  shrinker, `check-property`). Assert on it from a Parachute test:
  `(true (check-property name generator predicate))`. Do not add a
  property-testing library.
- Property seeds are fixed by default; `KONBINI_PROPERTY_SEED` overrides
  them. It is read only by test code and is not an application
  configuration key. A failure must print its seed, case number and
  shrunk input.

### Guix development container

The container supplies SBCL and native libraries only. ocicl is built
into the repository by `make ocicl`, and Lisp libraries come only from
`ocicl.csv` (ADR 0002).

- **On a Guix host, run every build and test through
  `scripts/guix-env`**, e.g. `scripts/guix-env make test`. Batch
  commands with `scripts/guix-env sh -c 'make a && make b'`: each call
  takes seconds to start.
- Konbini builds and runs on Linux only, x86-64 and arm64. On a Linux
  host without Guix, run `make` directly with the pinned SBCL, ocicl and
  native libraries (`make doctor` says what is missing).
- On macOS, or any host without the pinned toolchain, use
  `scripts/docker-env` the same way: `scripts/docker-env make check`. It
  runs the command in the Dockerfile's `toolchain` stage with the checkout
  mounted, and needs Docker Engine 27 or newer. There is no native macOS
  build: do not add `.dylib` names or Homebrew paths.
- Edit, commit and push on the host. The container has no git identity,
  agents or tokens.
- First time: `scripts/guix-env make ocicl` builds the pinned ocicl,
  then `scripts/guix-env make deps` restores the libraries.
- `make check-guix` runs on the host and verifies the container; it
  enters the container itself.
- Never pass `ocicl` a terminal it can block on in scripts: redirect
  stdin from `/dev/null`.

### Dependencies

- ocicl only; never Quicklisp
- `ocicl.csv` is the committed lockfile (every dep pinned to a
  `ghcr.io/ocicl/...@sha256:` digest); the `ocicl/` vendor tree is
  gitignored. Restore it with `make deps`
- Agreed libraries:
  - Alexandria: general utilities
  - Serapeum: `nlet`, `~>` / `~>>` arrows, `filter`, `partition`,
    `dict`, `ecase-of` / `etypecase-of`
  - Trivia: pattern matching
  - cl-transducers: single-pass collection pipelines
  - Jzon: JSON encoding and decoding
  - Clack and Ningle: HTTP server interface and routing. Only the
    application and `konbini.lib.http` depend on them: a service system
    may not depend on Hunchentoot, Clack, Lack, Ningle or Myway, since a
    provider returns a manifest and owns no route (`make
    check-boundaries`)
  - Hunchentoot: the HTTP server behind Clack, built with
    `:hunchentoot-no-ssl` (the reverse proxy terminates TLS)
  - Chunga: the stream under Hunchentoot. Use only
    `chunked-stream-input-chunking-p` and `chunked-stream-stream`. Do not
    read a request body through it: its chunked reader allocates the size a
    chunk announces (FL-APP-11)
  - Ironclad: SHA-256 digests, HMAC-SHA-256 and `constant-time-equal`
    only. Do not use its random generator or its Argon2. Test code may
    use any of it (the canary search needs SHA-1 and MD5)
  - CFFI: bindings to pinned native libraries (SQLite, `libargon2`)
  - cl-libyaml: the YAML events under `konbini.lib.openapi/source`, which
    reads the OpenAPI sources (ADR 0008). Use its event stream only, not
    `cl-yaml`. No build profile may depend on it: libyaml is a library of
    the build and the tests, never of the image
  - cl-ppcre: the matcher under `compile-pattern` in `konbini.lib.openapi`,
    for the patterns of the project's own OpenAPI documents. Do not hand
    it a pattern's text: it answers wrongly on nested counts and exhausts
    the stack on some repeated groups (FL-OAS-02). Never run a schema
    pattern over request text: the matcher backtracks. The router is not
    meant: Myway, under Ningle, matches request paths with it (FL-HTP-01)
  - Parachute: tests only
- A library named in an accepted decision record is also approved (for
  example `cl-sqlite` in ADR 0005).
- Ask before adding any other dependency. FSet is the agreed choice if
  the core later needs persistent maps or sets.

## Common Lisp Code Style

SBCL is the only target implementation.

The baseline is the two Google guides:

- Style: <https://google.github.io/styleguide/lispguide.html>
- Effective programming:
  <https://google.github.io/styleguide/lispprogrammingguide.html>

Where a rule below disagrees with the guides, the rule below wins.
Everything not mentioned here follows the guides.

### Overrides of the Google guides

- **Recursion is allowed** under the rules in "Recursion and iteration".
  The guides favour iteration because portable Common Lisp does not
  guarantee tail calls; SBCL provides them.
- **Keyword `loop` is banned** (`loop for …`, `loop while …`, and every
  other clause form). The bare `(loop …)` form is allowed only for a
  run-forever worker loop in the imperative shell.
- **Package names are dotted** and mirror the owning ASDF system, for
  example `konbini.service.akaibu.store` (ADR 0002). Still no package
  nicknames, and prefer `:import-from` over `:use`.
- **Predicates end in `?`**, not `p` / `-p`. This applies to names we
  define; standard and library functions keep their names (`null`,
  `endp`, `zerop`).
- **Functions whose main purpose is a side effect end in `!`.** This
  includes the ADR 0007 lifecycle operations, for example
  `start-service!`, `drain-service!` and `stop-service!`.
- **Boolean keyword arguments and slots end in `?`** as well, for
  example `:required?`.
- **A `%` prefix** marks a low-level function with preconditions the
  caller must uphold.

### Functional style

- The functional core is pure: no I/O, no clock, no environment, no
  global state. Effects live in the imperative shell.
- Treat every value you did not allocate as immutable. Never mutate an
  argument.
- Mutation is allowed only on a structure the function allocated itself
  and has not yet returned or shared (for example `nreverse` on an
  accumulator).
- `defstruct` slots are `:read-only t`; classes expose `:reader`, not
  `:accessor`, unless mutability is the point of the type.
- Rebind instead of `setf` on local variables.
- Use `~>` / `~>>` for linear pipelines of three or more steps.
- Use `trivia:ematch` to destructure data instead of chains of `car` /
  `cdr` / `getf`. Use `ematch`, not `match`, so an unhandled shape is an
  error.
- Closed sets of cases use `ecase` / `etypecase` (or Serapeum's
  `ecase-of` / `etypecase-of` for exhaustiveness checks). Use generic
  functions when other systems must be able to add cases.
- Return multiple results with `values`, not a list.

### Recursion and iteration

Pick the first row that fits:

| Situation | Use |
|---|---|
| Transform, filter or fold a collection | `mapcar`, `reduce`, `remove-if-not`, or a transducer pipeline |
| A loop with evolving state (parse, retry, paginate) | `serapeum:nlet` with the self-call in tail position |
| Walk tree-shaped data (JSON, nested config) | Plain recursion |
| Tail calls between separate functions (state machines) | Allowed; relies on the compiler policy below |
| Side effect per element, in the shell only | `dolist`, `dotimes`, `maphash` |

- **Never recurse to a depth proportional to a collection's length
  unless the call is in tail position.**
- **An `nlet` self-call is a jump, not a call.** `nlet` binds its name as
  a local macro, so a self-call outside tail position does not recurse: it
  abandons what was still to be done and returns a wrong value, with no
  error and no warning. `(nlet rec ((n 3)) (if (zerop n) 0 (1+ (rec (1- n)))))`
  returns 0. Use plain recursion when work remains after the call.
- Inside an `nlet`, use the loop's name only as the operator of a
  self-call. Do not pass it to `~>`, quote it, take `#'` of it, or give a
  variable the same name. Do not bind a special variable as a loop
  variable.
- A call is *not* in tail position inside `unwind-protect`,
  `handler-case`, `handler-bind`, `catch`, `multiple-value-prog1`, a
  `let` that binds a special variable, or any `with-…` macro that
  expands into one of these (for example `with-open-file`).
- A declared return type can cost a tail call too. A function whose
  return type is declared checks its own result, so its last call is not
  a tail call unless the callee's declared return type already satisfies
  the check. This holds under every compiler policy. So, in a group of
  functions that tail-call each other: declare a return type on all of
  them or on none, and never wrap a tail call in `the`. Serapeum's `->`
  declares a return type. `nlet` is not affected.
- Prefer a transducer pipeline over chained `mapcar` / `remove-if`
  passes when there are two or more steps over a large collection.
- On a measured hot path, replace a transducer pipeline with `nlet`.

### Compiler policy

- Development and tests: `(optimize (safety 3) (debug 2) (speed 0))`.
  **Never use `(debug 3)` as a default**: SBCL stops merging tail calls
  above `debug 2`.
- Production: `(optimize (speed 3) (safety 1) (debug 0))`. Never
  `(safety 0)`.
- Set the policy once in the build entry point. Do not put
  `(declaim (optimize …))` in source files.
- `make test-production` runs the JSON tests under the production policy:
  SBCL 2.6.4 at speed 3 misread decimal numbers there, and the tests show
  it if a later compiler does.
- The test suite must include a deep-recursion test (one million
  iterations) for both `nlet` and a cross-function tail call, so a
  policy change that breaks tail calls fails the build. It must also pin
  the declared-return-type cases of "Recursion and iteration", so an SBCL
  upgrade that changes them fails the build.
- `make lint` must fail on any keyword `loop`, and on any `nlet` whose
  name stands anywhere but as the operator of a self-call in tail
  position. It knows the tail positions of a fixed list of forms (see
  `libraries/test-support/src/nlet-lint.lisp`) and refuses a self-call
  inside any other; it does not expand macros.

### Collection performance

- Build a list with `cons` and finish with `nreverse`. Never
  `(append acc (list x))` inside a recursion or fold.
- Never call `length`, `nth`, `last` or `elt` on a list inside a
  traversal. Test for the end with `endp`.
- Never call `member`, `find`, `assoc`, `position` or
  `remove-duplicates` inside a traversal of a large collection. Build a
  hash table first.
- Use `alexandria:mappend`, not `(reduce #'append …)` or
  `(apply #'append …)`.
- Never `apply` a function to a list of unbounded length; use `reduce`.
- Build strings with `with-output-to-string`, not repeated
  `concatenate`.
- Use a vector when you need random access.
- `sort` and `stable-sort` are destructive: sort a copy unless the
  function allocated the sequence itself.
- Hash tables keyed by strings need `:test 'equal`.

### Conditions

- Signal failures with a typed condition: `(error 'some-error …)`. Never
  `(error "string")` in non-test code.
- Do not use `signal`, `cerror`, `ccase` or `ctypecase`: a server has no
  one to answer the debugger.
- Use `check-type` on the arguments of exported functions.
- Never handle `t` or `serious-condition`, and never use
  `ignore-errors`.

### Pitfalls

- **Double-float printing:** `(princ-to-string 40.7d0)` returns
  `"40.7d0"`, including the `d0` suffix. When building URLs or external
  API strings, use `(format nil "~F" val)`.

- **A string made from a constant keyword:** SBCL gives
  `(string-downcase keyword)` a result type from the keyword's name as it
  is when the file is compiled, and checks it. In a built executable the
  name can be a string of another type, and the check then fails at run
  time, in the executable only (FL-OAS-04). Write the strings out in a
  table.

## Closing ritual

We run this when we’re done and ready to merge the PR.

Ask before running this: it merges the PR and deletes branches, and
neither can be undone from here.

1.  Squash merge the PR.
2.  Catch up local `main`.
3.  Clean up branches. Delete the merged branch locally and on the
    remote.
4.  Reflect: review the work just completed and save to memory whatever
    would change how future work on this project is done.
