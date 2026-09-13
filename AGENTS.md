# AGENTS.md

## Project guidelines

### Architecture & portability

* Use the functional core / imperative shell pattern
* Follow the 12 Factor Apps philosophy

### Layout, process & libraries

* Plans live in `/.plans`, decision records in `/.plans/decisions`
* The subagent-driven development ledger lives in `/.superpowers/sdd/`
* Add entries to `CHANGELOG.md` for each release
* `Makefile` should have a `help` command which lists all of its commands

### Testing & mutation discipline

* Use TDD / test-driven development
* A test that passes whether the code is right or wrong is worse than no test.
* A test is not finished when it passes. It is finished when you have watched it fail.
* Prefer a check to a comment.

### Tools

- Use `rg` instead of `grep` (`rg -h` for help).

## Closing ritual

We run this when we're done and ready to merge the PR.

**Important**: ALWAYS ask before running this.

1. Squash merge the PR.
2. Catch up local `main`.
3. Clean up branches. Delete the merged branch locally and on the remote.
4. Reflect.

## Dependency Management

- ocicl everywhere; Quicklisp is fully removed from the repo's tooling
- `ocicl.csv` is the committed lockfile (every dep pinned to a `ghcr.io/ocicl/...@sha256:` digest); the `ocicl/` vendor tree is gitignored — restore it with `make deps`

## Common Lisp Code Style

### Testing (FiveAM)

Run a single sub-suite (see "Sealed invocation" above):
```shell
make test-verbose SUITE=akaibu/tests::SUITE-NAME
```

Full suite, concise:
```shell
make test        # → TOTAL: N passed, 0 failed
```

Full suite, verbose:
```shell
make test-verbose
```

FiveAM's `for-all` emits `FOR-ALL-TEST-PASSED` results (not `TEST-PASSED`). The `tests/report-runner.lisp` handles both — do not collapse them to just `TEST-PASSED` if the runner is rewritten.

#### `5am:is` requires a **list** argument

`is` asserts `(listp test)` at macroexpansion time, then pattern-matches the form against
`(pred expected actual)` / `(satisfies value)` (each also in a `not` wrapper). Anything else
falls through to a catch-all that evaluates the form **verbatim**. Two consequences:

- `(is *some-special*)` — a bare symbol — is a **compile-time error**
  (`Argument to IS must be a list`).
- `(is (*some-special*))` compiles, then **funcalls** the special variable at run time.
  The parens read as "wrap it in a list to satisfy `is`"; they are a function call.

Always assert through a predicate, which also yields a useful failure message:

```lisp
(is (not (null *last-tick*)))     ; not (is *last-tick*) or (is (*last-tick*))
(is (= 245 (stall-threshold-for config)))
```

**Assert from both sides when a bound could admit the wrong value too.** A one-sided
`(is (string<= actual (now+seconds-iso 90)))` passes whether the code produced 30s or fell
through to a 60s default — pin a window that excludes the value you are ruling out.

### Optimization Declarations

Development (default):

```lisp
(declaim (optimize (safety 3) (debug 3) (speed 0)))
```

Production / executables:

```lisp
(declaim (optimize (speed 3) (safety 1) (debug 0)))
```

### Naming

- Lowercase with hyphens: `user-count` not `userCount`
- Special variables: `*variable*`
- Constants: `+constant+`
- Predicates: `abstractp` (single word), `largest-planet-p` (multi-word)
- Functions: use `&optional` and `&key` (never both together); avoid `&aux`. Use `&allow-other-keys` only in wrappers that forward a `&rest` plist.

### Formatting

- Two-space indentation
- Max 100 columns
- Comments: `;;;;` file, `;;;` section, `;;` within code, `;` inline

### Flow Control

- `if` for two branches, `when`/`unless` for one, `cond` for many.
- Never use `progn` in an `if` clause — use `cond`, `when`, or `unless`.
- Factor complex conditions into predicate functions.
- `case`/`ecase` for numbers, characters, and symbols only; prefer `ecase`/`etypecase` over `case`/`typecase`.
- Never use `ccase` or `ctypecase` in server processes.

### Identity, Equality and Comparisons

**Prefer `eql` over `eq`** — never use `eq` on numbers or characters; `eq` is for performance-critical pointer identity only.

| Type              | Case-sensitive | Case-insensitive |
|-------------------|----------------|------------------|
| Numbers           | `=`            | —                |
| Characters        | `char=`        | `char-equal`     |
| Strings           | `string=`      | `string-equal`   |
| Symbols / objects | `eql`          | —                |

- Use `zerop` / `plusp` / `minusp` rather than `(= x 0)`.
- Floats: never exact comparison — use a threshold. Use `eql` only when `0` / `0.0` / `-0.0` identity matters.
- `search` on strings: `:test` receives **characters**, so use `char=` / `char-equal`, not `string=` / `string-equal` (functionally correct but slower in many implementations).

### CLOS Slot Order

`:accessor` → `:initarg` → `:initform` → `:type` → `:documentation`

### Packages

- Use `:import-from` over `:use`
- Hierarchical names: `project.module.submodule`

## Common Pitfalls

### SBCL double-float stringification

`(princ-to-string 40.7d0)` → `"40.7d0"` — includes the `d0` suffix. When building URLs or external API strings, coerce to single-float first: `(float val 0.0)`.
