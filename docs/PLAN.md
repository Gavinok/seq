# seq: design

Lazy, Rust-style iterators for Common Lisp that are also CL sequences. This is the
design contract for contributors; user documentation is in `README.md`, and the exact
iterator protocol is in the header of `src/iterator.lisp` (read it before writing a
source or adapter).

## Model: re-iterable recipes plus cursors

- `seq:iterator` is a `defclass` subclassing `cl:sequence`. It is an **immutable,
  re-iterable recipe**: it holds a `next` *opener* and an optional `fold` *opener*, each
  called once per traversal to build fresh state, plus an optional stateless `size-hint`.
  This is what lets CL code read a sequence twice and get the same answer.
- `(make-iterator :next opener :fold opener :size-hint fn :single-pass bool :sources list)`.
  Openers take no arguments. Parameters are captured outside the opener, per-traversal
  state is created inside it.
- `(open-next it)` / `(open-fold it)` start a traversal. Adapters open each source once,
  on one side only, inside their own opener, and list them in `:sources`.
- `seq:cursor` is one traversal with identity: `next`, `peek`, `size-hint` (remaining).
  `(iter cursor)` is a single-pass iterator that continues from the cursor. `next`/`peek`
  on an iterator is a `type-error` telling you to use `cursor`.
- **Single-pass** sources read external state (`from-fn`, `lines`,
  `chars`, channels). They can be opened once; the second open signals
  `single-pass-error`. An adapter is single-pass when any of its `:sources` is, so
  `length`, `emptyp` and `cycle` check the mark before opening anything.
- Size hints describe a full traversal and are stateless. Provide one (marked exact when
  it is) wherever it is cheap, and provide `fold` wherever a push loop is cheap.
- No memoized lazy seqs: under SBCL they retain the head and exhaust the heap on long
  sequences. `cycle` replays a re-iterable source and buffers only a single-pass one.

## Execution tiers (identical results)

1. **Fused** (`src/fusion.lisp`). Compiler macros on consumers and `do-iter` rewrite a
   literal chain into one `tagbody` loop with no iterator allocation. Target: within
   about 1.5x of a hand loop. Sources are registered with `define-fusion-source` (the
   extension point `seq/conc` uses for channels). Anything not recognized becomes an
   opaque runtime iterator, so fusion never changes results. Rules: argument forms are
   evaluated exactly once and in the original order; literal `lambda` / `#'name`
   arguments (including `:test`/`:key`) are inlined; compiler macros fuse only literal
   keyword arguments and otherwise decline to the function; `:start`/`:end` fuse as
   skip/take, keeping original indices for `position`. Prefer `tagbody`/`go` over
   `loop`/`return` in expansions (conc's CPS transformer handles it far better).
2. **Dynamic** (`src/adapters.lisp`, `consumers.lisp`). Closure chains for chains the
   compiler cannot see. Consumers use `fold`; lock-step adapters (`zip`, `take`,
   multi-argument `fmap`) use `next`. Target: about 10x a hand loop.
3. **`cl:` interop** (`src/sequence.lisp`, SBCL only). `sb-sequence` methods so `cl:reduce`, `find-if`, `remove-if`, `map` etc. work
   on iterators, using `fold` and laziness where possible. Target: within 1.2x of tier 2.
   `README.md` has the support matrix. Iterators are read-only: `(setf elt)`, `fill`,
   `replace` and `adjust-sequence` signal `protocol-unimplemented`.

`./bench.ros lib` measures all three against hand loops.

## Conventions

- Adapters take the iterable **last**. Every adapter and consumer calls `iter` on it,
  so lists, vectors, strings, hash tables and other sequences work directly. Functions
  are not iterables; wrap a NEXT thunk with `from-fn`.
- Optional results are `(values x t)` / `(values nil nil)`.
- Package `seq` is used through a local nickname (`(:local-nicknames (#:it #:seq))`).
  Inside `src/`, write `cl:map`, `cl:reduce` etc. when you mean CL's.
- Hot code uses `(optimize (speed 3) (safety 1))`; public entry points must not crash on
  bad input. Declare closure arguments `function`; use `dynamic-extent` for the `k`
  closure passed to `fold`.
- Docstrings on every exported symbol; comments only where code needs explaining.
- **SBCL 2.6.11 dispatch bug:** a fresh generic function with methods on both a user
  subclass of `sequence` (such as `seq:iterator`) and on `sequence` itself returns the
  `sequence` method from the second call onward (SBCL's own `sb-sequence:` generics are
  unaffected). In our own generics never specialize on `sequence`; use a `t` method with
  `typep`, and test dispatch with repeated, interleaved calls.

## CL-compatible names

Every `cl:` name that `seq` shadows (`map reduce count count-if count-if-not find find-if
find-if-not position position-if position-if-not some every notany notevery nth`) is a **superset of the CL
function**: on lists, vectors and strings a call valid for `cl:` gives the same primary
value and the same errors. `seq` adds any iterable as the sequence argument, extra return
values (`find` returns `(values x found-p)`) and fusion.

- `(map result-type f seq &rest seqs)`: `seq:iterator` returns a lazy iterator, `nil` is
  for effect, other types are collected eagerly (fused into one loop for a constant
  `'list`/`'vector`/`'simple-vector`/`'string`). Stops at the shortest input.
- `reduce` takes `:key :from-end :start :end :initial-value`; `:from-end` on an iterator
  buffers into a vector.
- `find`, `position` and `count` families take the CL lambda lists. `position` indices
  are relative to the sequence start, not `:start`, as in CL. `:from-end` on an iterator
  scans everything and keeps the last match.

Names with no compatible CL meaning were renamed and are no longer shadowed:

| Old | New |
|---|---|
| lazy `map` | `fmap` (`(map 'seq:iterator ...)` expands to it) |
| `(count it)` | `size` |
| `min` / `max` | `minimum` / `maximum` (with `:key`) |
| `last` | `last-elt` |
| `inspect` | `tap` |
| predicate `find` / `position` | `find-if` / `position-if` |

## conc integration (`src/conc.lisp`, system `seq/conc`)

`iter` on a conc channel (single-pass, with a `fold`); `from-chan` is also a fusion
source that inlines `recv`; `send-all` sends every element. Inside fibers the CPS
transformer does not run compiler macros, so `conc:define-cps-macro`s cover every fused
consumer (including the renamed ones), `do-iter` and `send-all`.

## Verification

- `./test.ros` runs every suite and fails on test failures **and** on full compiler
  `WARNING`s. `./test.ros --conc` adds `../conc`; `--suite NAME` runs one suite.
- The core is portable (no `sb-` symbols outside `#+sbcl`); `ros -L <impl> test.ros` or
  `tests/run-portable.lisp` runs the portable suites elsewhere. Only `sequence.lisp` and its
  tests are SBCL-only. `.github/workflows/ci.yml` runs SBCL, CCL, ECL, ABCL (Roswell) and
  Clasp (its container image). Fusion templates use `setf`, not multi-pair `setq` (ABCL).
- Tests cover: infinite sources (laziness, via `counting`), early exit then continued
  `next`, exhaustion staying exhausted, size hints, and single-pass errors (directly,
  through adapters and through `cl:` functions). Use `check-iterable` (finite) /
  `check-prefix` (infinite) from `tests/helpers.lisp` for every source and adapter.
- Regression tests: find-then-count, `length` twice, `coerce` twice, `cl:` functions
  twice on one iterator.
- Fusion tests compare a fused call with the same call under `(declare (notinline ...))`
  and check that fusion happened (`compiler-macroexpand`, or no iterator allocated).
- Each shadowed function is compared with its `cl:` counterpart on lists, vectors and
  strings over a grid of keyword combinations, including errors.
- Ad-hoc REPL: `ros -e '(asdf:load-asd (truename "seq.asd"))' -e '(asdf:load-system :seq)' -e '...' -q`.
- Check `./bench.ros lib` for regressions in the fused tier after changing fusion code.
