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

### Guix development container

* **On a Guix host, run every build and test through `scripts/guix-env`**,
  e.g. `scripts/guix-env make info`. Batch commands with
  `scripts/guix-env sh -c 'make a && make b'`: each call takes seconds to
  start.
* Edit, commit and push on the host. The container has no git identity,
  agents or tokens.
* First time: `scripts/guix-env make ocicl`. Verify with `make check-guix`.
* Never pass `ocicl` a terminal it can block on in scripts: redirect stdin
  from `/dev/null`.

### Dependency Management

- ocicl everywhere; Quicklisp is fully removed from the repo's tooling
- `ocicl.csv` is the committed lockfile (every dep pinned to a `ghcr.io/ocicl/...@sha256:` digest); the `ocicl/` vendor tree is gitignored — restore it with `make deps`

### Dependencies

- Alexandria

## Closing ritual

We run this when we're done and ready to merge the PR.

**Important**: ALWAYS ask before running this.

1. Squash merge the PR.
2. Catch up local `main`.
3. Clean up branches. Delete the merged branch locally and on the remote.
4. Reflect.

## Common Lisp Code Style

* **Documentation:** Prefer comprehensive documentation strings over inline comments across all functions, classes, and constructs. Overuse, rather than underuse, docstrings to provide complete standalone context.

### Testing: Parachute

Use Parachute for testing.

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

Adhere strictly to these semantic naming signals:
* **Low-Level / Unsafe (`%` Prefix):** When writing low-level code that punctures abstractions or carries unexpected preconditions, prefix the symbol with `%` (following and strictly enforcing the Common Lisp standard library convention).
* **Side-Effects (`!` Suffix):** When writing functions that operate primarily through mutation or side effects, suffix the function name with `!` (Scheme convention).
* **Predicates (`?` Suffix):** When writing boolean predicates, suffix the function name with `?` (Scheme convention).  Prefer the `?` suffix over the `p` suffix (Common Lisp convention) for clarity and consistency.
* **Symmetrical Arguments:** In binary functions with symmetrical arguments, name the parameters `left` and `right` unless domain-specific names are distinctly superior.
* **Argument Ordering (Noun-First & Variance Hierarchy):** When defining function parameter lists, order arguments deliberately from primary subject to variable context:
  * **The "Noun" First:** The primary entity, target data structure, or receiver of the operation (the "noun") must occupy the leftmost argument position. Subsequent arguments must follow in descending order of importance, configuration, or specificity.
  * **Dynamic Variance in Iteration:** When designing functions intended for collection transformations or iterative loops, order arguments such that the **rightmost argument changes fastest** (highest variance), while leftmost arguments remain invariant (lowest variance). This guarantees natural compatibility with left-to-right partial application (`curry`, `partial-apply-left`) when passing functions into higher-order combinators.

* **String Literals for Package & Symbol Designators:** When generating package forms (e.g., `defpackage`, `in-package`), consistently use literal strings rather than symbols (`"MY-PACKAGE"` and `"MY-SYMBOL"`, uppercase per CL convention). For general non-symbol string designators, use literal lowercase strings (e.g., `"my-string"`).

#### Variables

- Lowercase with hyphens: `user-count` not `userCount`
- Special variables: `*variable*`
- Constants: `+constant+`

#### Functions

- Functions: use `&optional` and `&key` (never both together); avoid `&aux`. Use `&allow-other-keys` only in wrappers that forward a `&rest` plist.

### Formatting

- Two-space indentation
- Max 100 columns
- Comments: `;;;;` file, `;;;` section, `;;` within code, `;` inline

### Data Structures & CLOS

Emphasize immutability and declarative object dispatch:
* **Immutability First:** Always prefer immutable data structures and pure functions.
* **`defstruct` Standards:**
  * Mark all slots as `:read-only t` unless explicitly intended to be mutable.
  * Always use the `:conc-name` argument formatted as the type name followed by a slash (`type/`). For example, slot `bar` in struct `foo` generates the accessor `foo/bar`.
* **`defclass` Standards:**
  * Always prefer `:reader` methods over `:accessor` methods unless mutability is required.
  * Reader methods must be prefixed with `get-` rather than the class name. For example, slot `bar` in class `foo` uses reader `get-bar`.
* **Generic Dispatch over Branching:**
  * Transform `etypecase` bodies into CLOS generic functions with methods specialized on the classes being dispatched.
  * Transform `ecase` bodies into generic functions with methods specialized on `eql` values.

#### CLOS Slot Order
`:accessor` → `:initarg` → `:initform` → `:type` → `:documentation`

### Collections

* **List Termination & Complexity:** Never check for an empty list using `(zerop (length ...))` or `(= (length ...) 0)`. Always use `endp` or `null?` for constant-time $O(1)$ boundary checks in recursive traversals.

### Control Flow, Recursion & Scoping
Prioritize explicit, descriptive, and well-scoped functional constructs over unstructured jumps:
* **No Imperative Loops:** Strictly avoid imperative loop constructs. Do not use the `loop` macro.
* **Proper Tail Recursion (TCO) & Constant Stack Space:** Assume the underlying Common Lisp implementation (such as SBCL) guarantees proper tail-call optimization (TCO). Tail-recursive calls—particularly within named `let` expressions—execute in constant $O(1)$ stack space without accumulating stack frames or risking stack overflow. Write tail-recursive algorithms with full confidence; when required to enforce or guarantee elimination across compiler policies, supply appropriate optimization declarations, such as `(declare (optimize (speed 3) (safety 1) (debug 1)))`.
* **No Unstructured Control Flow:** Avoid generic `labels` or unstructured control-flow mechanisms (`tagbody`/`go`). Keep bindings clear, defined, and tightly scoped.
* **Continuation-Passing Style (CPS):** Employ CPS when it is the most natural paradigm for the problem. When using CPS, always pass the continuation function as the final argument, invoking it with the computed result upon completion.
* **Local Boilerplate (`macrolet`):** When generating repetitive boilerplate that does not escape the file, encapsulate it cleanly within a `macrolet`.
* **Macro Hygiene & Single Evaluation:** When writing macros that take expressions as arguments, always use `alexandria:with-gensyms` to prevent variable capture and `alexandria:once-only` to guarantee arguments are evaluated exactly once and in left-to-right order.
* **Expressive Destructuring:** Avoid deep accessor chains like `car`, `cadr`, or `cddr`. Favor `destructuring-bind` or `multiple-value-bind` to unpack compound structures into clearly named bindings at the entry of the computation.
* **Structured Conditions:** When defining domain failure modes or invariant violations, prefer signaling typed conditions via `define-condition` and `cerror` / `signal` over generic raw-string `(error "...")` calls. This preserves restartability and structured inspection.
* **Native Multiple Values over Consing:** When a function computes multiple related results, always use Common Lisp’s native `values` mechanism rather than consing intermediate lists or ad-hoc tuples. Callers should capture them cleanly via `multiple-value-bind` or `nth-value`.
* **Defensive Type Checking:** Favor `check-type` at public function boundaries for defensive parameter verification, keeping invariant checks concise and declarative.
* **Conditional branching:**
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

### Collection Transformations & Higher-Order Functions
Transform collections purely using higher-order combinators and pre-defined functional libraries:
* **Pre-Loaded Libraries:** `Alexandria` is ready for use. Do not emit their implementations.
* **Selection via `remove` (Inverted Logic):** Instead of a standard `filter` function, use `remove` paired with the negation of the selection predicate (e.g., using the `:test-not` keyword argument) to retain matching elements.
* **Partial Application:** Utilize Alexandria’s `curry` and `rcurry` for clean, point-free partial function application.
* **Higher-Order Callback Signatures (The Echo Principle):** When designing higher-order functions that accept a callable (combiner, transformer, predicate, or reducer) alongside domain arguments (collections, accumulators, seeds, or context), the parameters accepted by the callback must be an **exact positional echo** of the corresponding arguments in the enclosing higher-order signature:
  * **Relative Positional Invariant:** The relative left-to-right order of domain arguments in the outer call dictates the parameter order passed into the inner callable.
  * **Self-Documenting Invariant:** The outer call signature serves as an immediate, visual specification for the callback signature, completely eliminating ambiguity regarding whether an accumulator or an element comes first.

### Functional Delegation: Thunks & Receivers
Utilize nullary and callback closures to decouple computation, delay evaluation, and manage scope cleanly:

* **Thunks (Zero-Argument Closures):**
  * Use thunks (`(lambda () ...)`) to represent suspended, lazy, or deferred computations.
  * When writing higher-order control functions (e.g., custom transaction wrappers, retry logic, timeout runners, or timing harnesses), accept a `thunk` rather than relying on complex macro body expansion.
  * Accompany such functions with an ergonomic caller macro (e.g., `call-with-...` pattern paired with `with-...` macro) that wraps the user body in `(lambda () ...)` and delegates execution to the functional core.
* **Receivers (Consumer Callbacks):**
  * When a procedure produces complex, streaming, or multiple values that shouldn't escape as bare untyped lists, accept a `receiver` function (`(lambda (value ...) ...)`).
  * Use receivers to cleanly decouple producers from consumers, process iterative elements without intermediate list allocations, and pass results forward in continuation-passing style.
* **Naming Conventions:**
  * Functions accepting a thunk or receiver should follow the canonical Lisp standard library convention: prefix with `call-with-` (e.g., `call-with-retry`, `call-with-transaction`).
  * The thunk or receiver should be the last (rightmost) required argument or a keyword argument.
  * Argument names in higher-order signatures should explicitly be named `thunk` or `receiver` to make the operational contract immediately clear.

### Packages

- Use `:import-from` over `:use`
- Hierarchical names: `project.module.submodule`


## Common Pitfalls

### SBCL double-float stringification

`(princ-to-string 40.7d0)` → `"40.7d0"` — includes the `d0` suffix. When building URLs or external API strings, coerce to single-float first: `(float val 0.0)`.
