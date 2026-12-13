# seq: implementation plan

Lazy, Rust-style iterators for Common Lisp that are also CL sequences.
This file is the contract for everyone implementing the library: API names,
semantics, file ownership, conventions and how to verify work.

## Design (decided by the POC benchmarks in `bench/`)

- **One iterator type**, `seq:iterator`, a `defclass` that subclasses `cl:sequence`.
  It is an immutable, **re-iterable** recipe (model B′, see "Phase B" below): it holds
  a `next` *opener* and an optional `fold` *opener*, called once per traversal to build
  fresh state, plus an optional stateless `size-hint`. A separate `seq:cursor` is one
  open traversal, stepped with `next`/`peek`. See the header of `src/iterator.lisp` for the
  exact protocol and its invariants. Read it before writing any source or adapter.
- **Three execution tiers**, all with identical results:
  1. **Fused.** Compiler macros on consumers rewrite a literal chain such as
     `(sum (map f (filter p (range n))))` into one `tagbody` loop. Target: within 1.5×
     of a hand-written loop. The POC reached 1.0–2.0×.
  2. **Dynamic.** Closure chains used when the chain isn't visible at compile time.
     Consumers use `fold`; lock-step adapters (zip, take) use `next`.
     Target: no slower than the POC's approach C (about 10× hand).
  3. **`cl:` interop.** `sb-sequence` methods (through trivial-extensible-sequences)
     so `cl:reduce`, `cl:find-if`, `cl:remove-if`, `cl:map` etc. work on iterators,
     lazily where possible. Target: within 1.2× of the dynamic tier.
- **No memoized lazy seqs** in the core: in SBCL they retain the head and blow the
  heap (see the POC results).
- **Optional `seq/conc` system** for `../conc` channels and fibers.

## Conventions

- The iterable argument always comes **last** (`(map f it)`, `(take n it)`), so
  `->>` threads naturally. Every adapter and consumer calls `iter` on that argument,
  so lists, vectors, strings, hash tables and other sequences work directly.
- Package `seq` shadows `map reduce count find position last nth min max inspect`.
  Intended use is a local nickname: `(:local-nicknames (#:it #:seq))`, then `(it:map ...)`.
  Inside `src/`, write `cl:map`, `cl:reduce` etc. explicitly when you mean CL's.
- "Optional" results return `(values x t)` when present and `(values nil nil)` when absent.
- Hot code uses `(declare (optimize (speed 3) (safety 1)))` or similar. Public entry
  points must not crash on bad input: keep `safety` at 1 or higher at the boundaries.
  Declare closure arguments `function`. Use `dynamic-extent` for the `k` closures
  passed to `fold`. Prefer `tagbody`/`go` over `loop`/`return` in fused expansions
  (conc's CPS transformer handles it far better).
- Every source and adapter that can provide a cheap `fold` should provide one.
  Every one that can compute a `size-hint` should provide one, and mark it exact
  when it is.
- **SBCL 2.6.11 dispatch bug:** a fresh generic function with methods on both a
  user subclass of `sequence` (such as `seq:iterator`) and on `sequence` itself
  returns the `sequence` method from the second call onward. SBCL's own `sb-sequence:`
  generics are not affected. In our own generics, never specialize on `sequence`;
  use a `t` method with `typep`. Tests of generic dispatch must call each method
  repeatedly and interleave argument types.
- Docstrings on every exported symbol. Comments only where code needs explaining.

## Public API

Signatures below are the contract. Keep the names; argument details marked
"(decide)" are up to the implementer, but they must be documented in the docstring.

### Core (`src/iterator.lisp`, done)
`iterator`, `iteratorp`, `(make-iterator &key next fold size-hint single-pass sources)`,
`(open-next it)`, `(open-fold it)`, `(size-hint it-or-cursor)`, generic `(iter object)`,
`(cursor iterable)`, `cursorp`, `(next cursor)`, `(peek cursor)`,
conditions `empty-iterator-error`, `single-pass-error`.
Internal helpers: `%do-fold`, `%stepper` (sources), `%with-fold` / `%with-next` (adapters, in `src/adapters.lisp`).

### Sources (`src/sources.lisp`)
- `(range)` 0, 1, 2, … forever; `(range end)` 0…end-1; `(range start end &optional (step 1))`.
  `end` = nil means infinite. Negative steps count down. Fast path for fixnums. Exact size hint.
- `(repeat x &optional n)` x forever, or n times.
- `(iterate f seed)` seed, (f seed), (f (f seed)), … forever.
- `(unfold f seed)` f returns `(values element next-seed ok)`; stops when ok is nil.
- `(from-fn thunk)` thunk is a `next` function: returns `(values x ok)`.
- `(once x)`, `(empty)`.
- `(lines stream)` lines via `read-line`; `(chars stream)` characters.
- `iter` methods: `list`, `vector` (fast paths for `simple-vector` and strings),
  `hash-table` (yields `(key . value)` conses), `function` (same as `from-fn`),
  and `sequence` (any other extensible sequence, through `sequence:make-sequence-iterator`).

### Adapters (`src/adapters.lisp`), all lazy
- `(map f it &rest its)` with several iterables, calls f on lock-step elements; stops at the shortest.
- `(filter pred it)`, `(filter-map f it)` (keeps non-nil results of f),
  `(map-while f it)` (stops at the first nil result).
- `(take n it)`, `(take-while pred it)`, `(skip n it)`, `(skip-while pred it)`,
  `(step-by n it)` (first element, then every nth).
- `(chain &rest its)`, `(zip it &rest its)` yields lists, `(enumerate it)` yields `(index element)` lists.
- `(flat-map f it)` (f returns an iterable), `(flatten it)`.
- `(inspect f it)` calls f on each element as it passes.
- `(scan f init it)` yields each successive accumulator, like Clojure's `reductions` without the initial value.
- `(peek it)` returns `(values x ok)` without consuming. It works on **any** iterator: it
  pulls one element and temporarily swaps the iterator's closures so the element is
  delivered first, then restores the originals. (The class needs slot writers for this.)
- `(chunks n it)` lists of up to n elements; `(windows n it)` overlapping lists of exactly n.
- `(cycle it)` buffers the first pass, then repeats it; an empty input gives an empty iterator.
- `(dedup it &key (test #'eql) key)` drops consecutive duplicates.

### Consumers (`src/consumers.lisp`)
- `(fold f init it)` with f called as (acc x). `(reduce f it &key (initial-value nil iv-p))` with
  `cl:reduce` semantics: an empty input without an initial value returns `(funcall f)`.
- `(for-each f it)`, `(collect it &optional (type 'list))` where type is `list`, `vector`,
  `simple-vector`, `string`, `hash-table` (elements must be conses), or any sequence type
  specifier. Preallocate when the size hint is exact.
- `(sum it)`, `(product it)`, `(count it)`.
- `(find pred it)` returns `(values x found-p)`. Note: it takes a predicate, unlike `cl:find`.
- `(position pred it)` returns index or nil. `(any pred it)`, `(all pred it)`.
- `(min it &key key)`, `(max it &key key)` (numeric `<`/`>` on key), `(min-by f it)`,
  `(max-by f it)` (f is a key function; returns the element). All return `(values x ok)`.
- `(last it)` and `(nth n it)` return `(values x ok)`.
- `(partition pred it)` returns `(values matching-list other-list)`.

### Macros and fusion (`src/fusion.lisp`)
- `(do-iter (var iterable &optional result) &body body)` like `dolist`, with an implicit
  nil block. Fused when `iterable` is a literal chain.
- `(->> x &rest forms)` threads x as the last argument.
- Compiler macros on `fold reduce for-each collect sum product count find position any all min max last nth`.
- Fusable sources: `range`, `repeat`, `iterate`, `once`, `empty`, `unfold`, `from-fn`.
  For `iter` and any unknown form, emit a runtime `typecase` fast path for `list` and
  `simple-vector`, falling back to `(iter form)` + `next`.
- Fusable adapters: `map` (one or more iterables), `filter`, `filter-map`, `map-while`,
  `take`, `take-while`, `skip`, `skip-while`, `step-by`, `enumerate`, `inspect`, `zip`, `chain`.
  Anything else becomes an opaque runtime iterator, so fusion never changes results.
- The expansion must evaluate argument forms exactly once and in the same order as the
  unfused call. Literal `(lambda …)` and `#'name` arguments are inlined.
- `(define-fusion-source name lambda-list &body expander)` is the extension point other
  libraries use (`seq/conc` registers channels). The design is up to the implementer;
  base it on `*fz-sources*` in `bench/dual.lisp`.

### `cl:` integration (`src/sequence.lisp`)
Methods specialized on `seq:iterator`, using the `sequence:` local nickname
(trivial-extensible-sequences, whose symbols *are* `sb-sequence`'s on SBCL):
- `sequence:length`: exact size hint; otherwise counts a traversal; a single-pass iterator
  without an exact hint signals `unknown-length-error` (a `sequence:protocol-unimplemented`).
  `sequence:elt` and `(setf sequence:elt)` signal it too. `sequence:emptyp` uses the hint, else opens a traversal.
- `sequence:make-sequence-iterator` / `make-simple-sequence-iterator`: state is `(cursor . start)`.
- Fast `fold`-based methods: `reduce`, `find`, `find-if`, `find-if-not`, `position*`, `count*`.
- Lazy results (an iterator): `remove`, `remove-if`, `remove-if-not`, `delete*`,
  `substitute*`, `subseq`, `map` with result type `seq:iterator`, `concatenate` to `seq:iterator`.
  Fall back to collecting into a vector when keywords such as `:from-end` or `:count` make laziness impossible.
- `sort`, `stable-sort`, `reverse`, `nreverse`: collect, operate, return an iterator over the result.
- Find out by testing (`(apropos "" :sb-sequence)`, plus probing the `cl:` entry points) which
  keywords SBCL checks against `length` before dispatch (`:end`, `:from-end`). Document
  what works and what doesn't on iterators without an exact size hint.

### conc integration (`src/conc.lisp`, system `seq/conc`)
- `iter` method on conc channels (`recv` already returns `(values v ok)`), with a `fold`.
- Register channels as a fusion source, and add `conc:define-cps-macro` definitions for the
  fused consumers and `do-iter`, so fused chains inside fibers park instead of blocking a thread.
  The POC is in `bench/conc-bench.lisp`.
- `(send-all iterable channel &key close)` sends every element.

## Phase B: re-iterable iterators (model B′)

**Why.** The old `seq:iterator` was a single-pass cursor that claimed to be a `cl:sequence`,
so CL code reading a sequence twice got wrong answers: `(find 4 s)` then `(count-if … s)`
saw only the rest, `(length s)` twice gave n then 0, `(coerce s 'list)` twice gave
`((…) NIL)`, and `peek` swapped closures so adapters built earlier lost elements.
Measured cost of the fix: none at runtime (same per-element speed and allocation); see
the session analysis. Semantic costs: re-traversal recomputes; `length` without an exact
hint is O(n); partial consumption needs an explicit `cursor`.

**Protocol (implemented in `src/iterator.lisp`; read its header).**
- `(make-iterator :next opener :fold opener :size-hint fn :single-pass bool :sources list)`. Openers take no
  arguments and are called once per traversal; parameters are captured outside them,
  per-traversal state is created inside them.
- `(open-next it)` / `(open-fold it)` start a traversal. A single-pass iterator may be opened
  once; the second open signals `single-pass-error`. Adapters open each source once, one side only,
  inside their own opener, and pass them as `:sources`, so an adapter over a single-pass source
  is itself marked single-pass (`length`, `emptyp` and `cycle` check the mark before opening).
- `(cursor x)` is one traversal with identity: `next`, `peek`, `size-hint` (remaining).
  `(iter cursor)` is a new single-pass iterator that continues from the cursor, so
  `(let ((c (cursor s))) (next c) (sum c))` works. `next`/`peek` on an iterator is a
  `type-error` that tells you to use `cursor`. The old `peek` adapter is gone.
- Size hints describe a full traversal and are stateless.
- Single-pass sources: `from-fn`, `iter` on a function, `lines`, `chars`, `iter`/`from-chan`
  on a channel (each `iter` call makes a new one). Everything else is re-iterable.

**Done when:**
1. `./test.ros` and `./test.ros --conc` pass with no compiler `WARNING`s (style warnings are
   tolerated only if pre-existing).
2. Every source and adapter is covered by `check-iterable` (finite) or `check-prefix`
   (infinite), including the `:single-pass t` variants for single-pass inputs.
3. Regression tests pass for: find-then-count, `length` twice, `coerce` twice, `cl:` functions
   twice on the same iterator, and peek not aliasing other traversals.
4. Single-pass error tests pass for every single-pass source, directly and through an adapter,
   and through the `cl:` functions.
5. Laziness is still proven: infinite sources through every adapter, and `counting` shows
   no element is computed beyond what the consumer needs.
6. `./bench.ros lib`: the fused tier is unchanged; the dynamic and `cl:` tiers are within noise
   of the baseline before Phase B (fused W1 ≈ 1.2× hand, dynamic ≈ 8.6×, `cl:` ≈ 10×).
7. `docs/PLAN.md` and `README.md` describe iterators as re-iterable values, cursors, and single-pass sources.

**Test layout.**
- `tests/helpers.lisp` (core-owned, shared): `hint`, `fold-list`, `next-list`, `take-list`
  (via a cursor), `exhausted-p` (cursor), `hint-consistent-p`, `check-iterable`, `check-prefix`,
  `counting`. Don't define helpers with these names elsewhere; put suite-local helpers in the suite file.
- One suite per file, named after it; `./test.ros --suite NAME [--suite NAME…]` runs only those.
- Every test that stepped an iterator with `it:next` now steps a cursor:
  `(let ((c (it:cursor x))) (it:next c) …)`. Tests that relied on a consumer leaving an
  iterator part-consumed now use a cursor, or assert the new re-iterable behaviour instead.
- Per suite: contract (`check-iterable`/`check-prefix`), edge cases (empty, one element, n = 0),
  laziness (infinite sources, `counting`), size hints, single-pass behaviour, and fused vs `notinline`
  equivalence where fusion applies.

**Workstreams and ownership (Phase B).** The core is done and committed: `src/iterator.lisp`,
`src/sources.lisp`, `src/consumers.lisp`, `src/package.lisp`, `src/fusion.lisp` fallbacks,
the `cl:` protocol state in `src/sequence.lisp`, the reference adapters (`map`, `filter`,
`filter-map`, `take`, `take-while`, `skip`, `enumerate`), `tests/helpers.lisp`,
`tests/iterator-tests.lisp`, `tests/sources-tests.lisp`. Treat these as read-only; if one needs a change,
make the smallest fix and explain it in your report.

| Stream | Work | Owns |
|---|---|---|
| B1 adapters | port the adapters in the `#+(or)` block of `src/adapters.lisp`; delete the old `peek`; `cycle` replays a re-iterable source instead of buffering (buffer only when single-pass) | `src/adapters.lisp`, `tests/adapters-tests.lisp` |
| B2 `cl:` | regressions and single-pass behaviour through `cl:`; `:from-end` and search may traverse twice instead of copying when the iterator is re-iterable | `src/sequence.lisp`, `tests/sequence-tests.lisp` |
| B3 fusion + consumers | port the tests; confirm fused output is unchanged | `tests/fusion-tests.lisp`, `tests/consumers-tests.lisp`, fixes in `src/fusion.lisp` / `src/consumers.lisp` |
| B4 conc | port the tests; `conc:pexec` → `conc:spawn*`; single-pass channel tests | `src/conc.lisp`, `tests/conc-tests.lisp` |
| B5 (coordinator) | merge, bench, README, review | everything |

Until B1 is merged, tests in other streams that use an unported adapter fail with an undefined
function; that is expected. Don't port adapters outside B1.

## Phase 5: CL-compatible names (done; supersedes the shadowed signatures above)

Implemented, including `cl:elt` on re-iterable iterators (an O(n) walk from the start; an
index past the end signals `sb-kernel:index-too-large-error`, a single-pass iterator
`sequence:protocol-unimplemented`) and `sb-sequence:iterator-copy` (reopens a traversal and
skips; not for single-pass). Only `(setf elt)`, `fill`, `replace` and `adjust-sequence` remain
unsupported (read-only).

Every `cl:` name that `seq` shadows must be a **superset of the CL function**: on
lists, vectors and strings, a call that is valid for `cl:` must give the same result
(primary value) and the same errors. `seq` adds: any iterable (iterators, hash tables,
channels) as the sequence argument, extra return values, and fusion. Names with no
compatible CL meaning are renamed and no longer shadowed.

Shadowed names, all CL-compatible:

| Name | Signature | Notes |
|---|---|---|
| `map` | `(map result-type f seq &rest seqs)` | `result-type` `seq:iterator` returns a **lazy** iterator (fusable as a source). `nil` calls f for effect and returns nil. Any other type returns that sequence type eagerly (via `collect`); fused into one loop when the type is a constant `'list`/`'vector`/`'simple-vector`/`'string`. Stops at the shortest input, like CL. |
| `reduce` | `(reduce f seq &key key from-end start end initial-value)` | `:key` applies to elements; `:start`/`:end` via skip/take on iterators; `:from-end` on an iterator collects into a vector first (documented O(n) memory). |
| `find`, `find-if`, `find-if-not` | CL lambda lists (`:test :test-not :key :start :end :from-end`) | Return `(values element found-p)`; the primary value matches CL. `:from-end` on an iterator scans everything and keeps the last match (no buffer). |
| `position`, `position-if`, `position-if-not` | CL lambda lists | Index is relative to the start of the sequence, not to `:start`, as in CL. |
| `count`, `count-if`, `count-if-not` | CL lambda lists | `:from-end` accepted and ignored for the result, as in CL. |
| `nth` | `(nth n seq)` | Already compatible. Returns `(values x ok)`. |

Renamed (no longer shadowed; CL's own `last`, `min`, `max`, `inspect` are untouched):

| Old | New | Notes |
|---|---|---|
| lazy `(map f it &rest its)` | `(mapping f it &rest its)` | The one-word lazy map; same semantics and fusion as before. `(map 'seq:iterator f it)` expands to it. |
| `(count it)` (counts all) | `(size it)` | Consumes the iterator. |
| `(min it &key key)` / `(max it &key key)` | `minimum` / `maximum` | `min-by` / `max-by` are unchanged. |
| `(last it)` | `(last-elt it)` | Name follows alexandria's `last-elt`. Returns `(values x ok)`. |
| `(inspect f it)` | `(tap f it)` | |
| `(find pred it)` / `(position pred it)` | `find-if` / `position-if` | |

Fusion requirements:
- Compiler macros fuse calls whose keyword arguments are literal keywords. Any other
  shape (keywords computed at run time, `:from-end` on reduce, odd argument lists)
  declines to the function, so results never depend on fusion.
- `:test`/`:key` function arguments are inlined the same way as other function
  arguments (`fusion-fn-call`).
- `:start`/`:end` fuse as skip/take, keeping the original indices for `position`.
- `mapping` and `(map 'seq:iterator …)` are fusion sources. `(map 'list f xs)` etc.
  fuse as `collect` over `mapping`.
- `seq/conc`'s CPS macros cover the new consumer names (`find-if`, `size`, `minimum`, …).

Threading: `->>` appends the iterable last, so `(->> xs (find 3))` works, but a call
with keywords such as `(find 3 :key #'car)` cannot be threaded. Document this.

Verification for phase 5:
- A property-style test compares each shadowed function with its `cl:` counterpart on
  lists, vectors and strings, over a grid of keyword combinations, including errors
  (`(handler-case … (error (e) (type-of e)))`) and `:start`/`:end` edge cases.
- The same calls on `(seq:iter list)` must give the same primary value.
- Every renamed function keeps its old tests under the new name.
- `./test.ros --conc` passes with no full warnings, and `./bench.ros lib` shows no
  regression in the fused tier.

## Phases and file ownership (phases 0–4, before Phase B)

Each phase lists the files its implementer owns. Don't edit files owned by another
in-flight phase. Additive one-line edits to `src/package.lisp` exports are allowed;
mention them in your report. **Don't commit**; the coordinator commits between phases.

| Phase | Work | Owns |
|---|---|---|
| 0 (done) | scaffold, core protocol, roswell scripts | `seq.asd`, `src/package.lisp`, `src/iterator.lisp`, `*.ros` |
| 1 | sources, adapters, consumers, `iter` methods (dynamic tier) | `src/{sources,adapters,consumers}.lisp`, matching tests; may extend `src/iterator.lisp` |
| 2a | fusion, `do-iter`, `->>`, `define-fusion-source` | `src/fusion.lisp`, `tests/fusion-tests.lisp` |
| 2b (parallel with 2a) | `cl:` integration | `src/sequence.lisp`, `tests/sequence-tests.lisp` |
| 3a | conc integration | `src/conc.lisp`, `tests/conc-tests.lisp` |
| 3b (parallel with 3a) | library benchmarks and README | `bench/lib-bench.lisp`, `bench/load-lib.lisp`, `README.md` |
| 4 | review, fix-ups, final full run | coordinator |

## Verification (roswell)

- `./test.ros` runs every suite. It fails on test failures **and** on full compiler `WARNING`s.
- `./test.ros --conc` also loads `../conc` and runs `tests/conc-tests.lisp`.
- `./bench.ros lib [N]` runs the library benchmark (phase 3b); `./bench.ros poc|poc-small|conc` runs the POC suites.
- Ad-hoc REPL checks: `ros -e '(asdf:load-asd (truename "seq.asd"))' -e '(asdf:load-system :seq)' -e '…' -q`.
- Tests must cover infinite sources (laziness), early exit followed by continued `next`,
  interleaving `next` and fold-based consumers, exhaustion staying exhausted, and size hints.
- Fusion tests must check that a fused call and the same call with
  `(declare (notinline …))` give equal results, and that fusion really happened
  (compare with `macroexpand`/`compiler-macroexpand`, or check that no
  `seq:iterator` is allocated).
