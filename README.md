# seq

Lazy, Rust-style iterators for Common Lisp that are also real CL sequences.

- One iterator type, `seq:iterator`, a subclass of `cl:sequence`. An iterator is an immutable,
  re-iterable lazy value (like C#'s `IEnumerable` or Kotlin's `Sequence`): every traversal starts
  from the beginning. A `seq:cursor` steps through one traversal with `next` and `peek`.
- Sources, adapters and consumers in the style of Rust's `Iterator` / Clojure's seq library.
- A literal chain such as `(sum (mapping f (filter p (range n))))` is compiled into one loop.
- `cl:reduce`, `cl:find-if`, `cl:remove-if`, `cl:map`, `loop … being the elements of` etc. work on iterators.
- Infinite sources are fine: everything is lazy and pulls only what is needed.

Requires SBCL (the `cl:` integration uses `sb-sequence` through
`trivial-extensible-sequences`). Tested on SBCL 2.6.11.

## Install and load

With ASDF (needs `trivial-extensible-sequences`, e.g. from Quicklisp):

```lisp
(asdf:load-asd "/path/to/seq/seq.asd")
(asdf:load-system :seq)
```

or put the directory in `~/common-lisp/` / `ql:*local-project-directories*` and `(ql:quickload :seq)`.

Roswell scripts in the repository root: `./test.ros` (tests), `./bench.ros` (benchmarks).

The package `seq` shadows `map reduce count count-if count-if-not find find-if find-if-not position
position-if position-if-not nth` (see [CL compatibility](#cl-compatibility)), so use it
through a package-local nickname rather than `:use`:

```lisp
(defpackage #:my-app
  (:use #:cl)
  (:local-nicknames (#:it #:seq)))
(in-package #:my-app)
```

All examples below assume that nickname. The iterable is always the **last** argument,
so everything threads with `->>`. Every function accepts anything `it:iter` understands:
lists, vectors, strings, hash tables, streams' `lines`, other sequences, iterators.

## Quick tour

### Sources

```lisp
(it:collect (it:take 5 (it:range)))             ; => (0 1 2 3 4)    infinite
(it:collect (it:range 10 0 -3))                 ; => (10 7 4 1)
(it:collect (it:take 4 (it:iterate (lambda (x) (* 2 x)) 1)))   ; => (1 2 4 8)
(it:collect (it:repeat :x 3))                   ; => (:X :X :X)
(it:collect (it:unfold (lambda (s) (values s (1+ s) (< s 3))) 0)) ; => (0 1 2)
(it:collect (it:chars (make-string-input-stream "hey")) 'string) ; => "hey"
```

Also `from-fn` (a thunk returning `(values x ok)`), `once`, `empty`, `lines` (a stream's lines),
and `iter` on lists, vectors, strings, hash tables (yields `(key . value)`) and any sequence.

### Adapters (lazy)

```lisp
(it:collect (it:mapping #'+ '(1 2 3) #(10 20 30)))        ; => (11 22 33)   several iterables
(it:collect (it:filter #'evenp (it:range 10)))        ; => (0 2 4 6 8)
(it:collect (it:zip '(1 2 3) "abc"))                  ; => ((1 #\a) (2 #\b) (3 #\c))
(it:collect (it:enumerate "ab"))                      ; => ((0 #\a) (1 #\b))
(it:collect (it:chunks 2 (it:range 5)))               ; => ((0 1) (2 3) (4))
(it:collect (it:windows 2 (it:range 4)))              ; => ((0 1) (1 2) (2 3))
(it:collect (it:flat-map (lambda (x) (list x x)) '(1 2)))  ; => (1 1 2 2)
(it:collect (it:scan #'+ 0 (it:range 1 5)))           ; => (1 3 6 10)
(it:collect (it:dedup '(1 1 2 2 1)))                  ; => (1 2 1)
(it:collect (it:skip 2 (it:take 5 (it:range))))       ; => (2 3 4)
(it:collect (it:step-by 3 (it:range 10)))             ; => (0 3 6 9)
(it:collect (it:take 5 (it:cycle '(a b))))            ; => (A B A B A)
```

Also `filter-map`, `map-while`, `take-while`, `skip-while`, `chain`, `flatten`, `tap` (run a function on each element for effect).

### Consumers

```lisp
(it:sum (it:range 101))                               ; => 5050   (also product, size)
(it:fold (lambda (acc x) (cons x acc)) nil '(1 2 3))  ; => (3 2 1)
(it:find-if (lambda (x) (> x 10)) (it:range))         ; => 11, T
(it:position-if #'evenp '(1 3 4))                     ; => 2
(it:minimum '(3 1 2))                                 ; => 1, T
(it:minimum '())                                      ; => NIL, NIL
(it:max-by #'length '("a" "abc" "ab"))                ; => "abc", T
(it:partition #'evenp (it:range 6))                   ; => (0 2 4), (1 3 5)
(it:any #'oddp '(2 4 5))                              ; => T   (also all)
```

Also `reduce` (with `cl:reduce` semantics), `for-each`, `min-by`, `maximum`, `last-elt`, `nth`.
Optional results are `(values x t)` or `(values nil nil)`.

### Collecting into types

```lisp
(it:collect (it:range 3))                  ; => (0 1 2)      list is the default
(it:collect (it:range 3) 'vector)          ; => #(0 1 2)
(it:collect (it:mapping #'char-upcase "abc") 'string)   ; => "ABC"
(it:collect (it:mapping (lambda (x) (cons x (* x x))) (it:range 3)) 'hash-table)
```

`simple-vector` and any sequence type specifier also work; an exact size hint preallocates.

### `->>`, `do-iter`, cursors

```lisp
(it:->> (it:range)
        (it:filter #'oddp)
        (it:mapping (lambda (x) (* x x)))
        (it:take 4)
        it:collect)                                   ; => (1 9 25 49)

(it:do-iter (x (it:range) :never)                     ; like dolist, with a nil block
  (when (> x 3) (return x)))                          ; => 4

(let ((c (it:cursor (it:range 2))))
  (list (multiple-value-list (it:peek c))             ; (0 T)  doesn't take it
        (multiple-value-list (it:next c))             ; (0 T)
        (multiple-value-list (it:next c))             ; (1 T)
        (multiple-value-list (it:next c))))           ; (NIL NIL)

;; read a header, then process the rest: a cursor is itself iterable and continues
(let ((c (it:cursor '(:sum 1 2 3))))
  (list (it:next c) (it:sum c)))                      ; => (:SUM 6)
```

An iterator holds no position, so using it twice gives the same elements twice:

```lisp
(let ((squares (it:mapping (lambda (x) (* x x)) (it:range 5))))
  (list (it:sum squares) (it:collect squares)))       ; => (30 (0 1 4 9 16))
```

Each traversal recomputes the elements (nothing is cached; `collect` if that is expensive).
`it:cursor` gives you one traversal with a position: `it:next` returns `(values x ok)`,
`it:peek` looks at the next element without taking it. `next` and `peek` only accept cursors.

**Single-pass sources** read external state, so they can be traversed once: `from-fn`,
`iter` on a function, `lines`, `chars`, and channels (`seq/conc`). A second traversal signals
`seq:single-pass-error` instead of silently yielding nothing; `collect` the source first
if you need it twice. Adapters over a single-pass source are single-pass too.

### Using `cl:` functions on iterators

```lisp
(reduce #'+ (it:mapping #'1+ (it:range 5)))                              ; => 15
(it:find-if (lambda (x) (> x 100)) (it:mapping (lambda (x) (* x x)) (it:range)))  ; => 121
(it:position 12 (it:mapping (lambda (x) (* 3 x)) (it:range)))               ; => 4
(some (lambda (x) (and (> x 5) x)) (it:range))                       ; => 6
(it:collect (it:take 3 (remove-if #'evenp (it:range))))              ; => (1 3 5)  lazy
(length (it:range 7))                                                ; => 7  (exact size hint)
(let ((s (it:filter #'evenp (it:range 10))))
  (list (length s) (count-if #'plusp s)))                            ; => (5 4)  each call traverses
(map 'list #'1+ (it:range 3))                                        ; => (1 2 3)
(it:collect (map 'it:iterator #'1+ (it:take 3 (it:range))))          ; => (1 2 3)
(loop for x being the elements of (it:range 3) collect x)            ; => (0 1 2)
```

See the [support matrix](#cl-interop-support-matrix) for the full list.

### CL compatibility

Every shadowed name (`map reduce count count-if count-if-not find find-if find-if-not position
position-if position-if-not nth`) is a superset of the `cl:` function: a call that is valid
for `cl:` takes the same arguments and keywords and gives the same primary value and errors.
`seq` adds support for any iterable (iterators, hash tables, cursors), fusion at compile
time, and possibly extra values (`find` returns `(values x found-p)`). Names with no CL
meaning were renamed rather than shadowed:

| seq | notes |
|---|---|
| `mapping` | lazy map; `(it:map 'it:iterator f …)` is the same, `(it:map 'list f …)` works like `cl:map` |
| `size` | count of all elements (1-argument `count`) |
| `minimum`, `maximum` | were `min`, `max` |
| `last-elt` | was `last` |
| `tap` | was `inspect` |
| `find-if`, `position-if` | predicate forms; `find`/`position` take an item like CL |

`reduce` matches `cl:reduce` (`:key :from-end :start :end :initial-value`). `->>` cannot thread
calls that need keyword arguments, since the iterable must be last.

### Extending

Add a source by writing an `iter` method that returns an iterator. `make-iterator` takes
**openers**: `:next` is a function of no arguments, called once per traversal, that sets up
that traversal's state and returns a `next` thunk returning `(values x ok)`. Optionally,
`:fold` is an opener for a faster push path, `:size-hint` returns `(values lower upper)` for a
full traversal, `:single-pass t` marks a source that reads external state, and an adapter
passes the iterators it reads as `:sources` so it is single-pass whenever one of them is (see
the headers of `src/iterator.lisp` and `src/adapters.lisp`). Parameters live outside the opener, per-traversal state inside it:

```lisp
(defstruct countdown (from 3))
(defmethod it:iter ((c countdown))
  (it:make-iterator
   :next (lambda ()
           (let ((n (countdown-from c)))           ; fresh state for every traversal
             (lambda () (if (plusp n) (values (prog1 n (decf n)) t) (values nil nil)))))
   :size-hint (lambda () (let ((n (countdown-from c))) (values n n)))))

(it:collect (it:mapping #'1+ (make-countdown)))     ; => (4 3 2)
```

To let literal chains over your source fuse into a loop, register it with
`define-fusion-source`. The body returns `(values bindings declarations next-form)`:
bindings are `let*` pairs evaluating the argument forms once, in order; `next-form`
yields the next element or does `(go done)` when exhausted:

```lisp
(defun countdown (n)
  (it:from-fn (let ((i n))
                (lambda () (if (plusp i) (values (decf i) t) (values nil nil))))))

(it:define-fusion-source countdown (done n)
  (let ((i (gensym "I")))
    (values `((,i ,n)) nil
            `(if (plusp ,i) (decf ,i) (go ,done)))))

(it:sum (it:mapping #'1+ (countdown 4)))                    ; => 10
```

The docstring of `define-fusion-source` and the `fusion-*` helpers cover sub-form expansion
(for adapters) in more detail. The fused and unfused results must always be identical.

### Optional: `seq/conc`

`(asdf:load-system :seq/conc)` integrates with [`../conc`](../conc) (Go-style channels and
fibers). It needs `conc.asd` to be findable by ASDF.

- `(iter ch)` iterates over a channel: a fresh single-pass iterator per call, pulling with
  `recv`. Early exit leaves the remaining values receivable.
- `(from-chan ch)` is the same, but it is also a **fusion source**: in a fused chain `recv` is inlined
  into the loop.
- `(send-all iterable ch &key close)` sends every element, optionally closing the channel afterwards.
- Inside fibers (`conc:spawn-fiber`, `fiber-lambda`, `defgo`) the CPS transformer doesn't run
  compiler macros, so `seq/conc` registers `conc:define-cps-macro`s for every fused consumer,
  `do-iter` and `send-all`. A fused chain over `from-chan` therefore **parks the fiber** on
  `recv`/`send` instead of blocking its OS thread.

```lisp
(let ((nums (conc:make-channel 64))
      (result (conc:make-channel 1)))
  (conc:spawn-fiber (it:send-all (it:range 1 101) nums :close t))
  (conc:spawn-fiber
    (conc:send result (it:sum (it:mapping (lambda (x) (* x x))
                                      (it:filter #'evenp (it:from-chan nums))))))
  (conc:recv result))                                   ; => 171700
```

Pass `(from-chan ch)` rather than a bare channel inside fibers. A bare channel goes through
`(iter ch)`, which gives correct results but blocks the thread while waiting. Literal lambdas
in a fiber must not contain yield points (a conc restriction). The channel itself costs
roughly 300–400 ns per message, so the iterator layer adds little on top. Run the tests with `./test.ros --conc`.

## How it works: three tiers

1. **Fused.** Compiler macros on the consumers (`fold reduce for-each collect sum product
   size find find-if position position-if any all minimum maximum last-elt nth`) and on `do-iter` see a literal chain and
   rewrite it into a single `tagbody` loop with no iterator allocation. Sources `range repeat
   iterate once empty unfold from-fn` and adapters `mapping filter filter-map map-while take
   take-while skip skip-while step-by enumerate tap zip chain` fuse; anything else is
   an opaque runtime iterator inside the loop (so fusion never changes results). Argument
   forms are evaluated exactly once, in order. Unknown sources get a runtime `typecase`
   fast path for lists and simple-vectors.
2. **Dynamic.** When the chain isn't visible at compile time (built in a loop, passed
   around, or `notinline`), you get closure chains. Each iterator has a `next` (pull) closure
   and optionally a `fold` (push) closure. Consumers use `fold`, which is much cheaper
   per element; lock-step adapters (`zip`, `take`, multi-argument `map`) use `next`.
3. **`cl:` interop.** `sb-sequence` methods on `seq:iterator` let the standard
   sequence functions run on iterators, using the `fold` closures where possible.

## Performance

`./bench.ros lib` at N = 10,000,000 (SBCL 2.6.11, median of 5 runs, ratio vs hand-written
fixnum loop; MB = bytes consed when over 1 MB):

| approach | W1 pipeline | W2 vector | W3 find ∞ | W4 zip ∞ | W5 take ∞ |
|---|---|---|---|---|---|
| hand loop | 8.6ms 1.0x | 10.0ms 1.0x | 4.9ms 1.0x | 7.3ms 1.0x | 8.9ms 1.0x |
| seq fused | 10.0ms 1.2x | 11.7ms 1.2x | 6.9ms 1.4x | 27.2ms 3.7x | 12.2ms 1.4x |
| seq dynamic | 76.7ms 8.9x | 87.6ms 8.8x | 82.1ms 16.7x | 257.0ms 35.0x | 98.3ms 11.0x |
| cl: on iterators | 84.1ms 9.7x | 97.6ms 9.8x | 89.4ms 18.2x | 287.0ms 39.1x | 107.6ms 12.0x |

Workloads: W1 `range | filter even | map 3x | sum`; W2 `vector | map 1+ | filter (mod 3)=0 | sum`;
W3 `range ∞ | filter | map | find-if`; W4 `map + (range N) (range ∞ | filter | map)` (a zip with an
infinite source); W5 `range ∞ | filter | map | take N/2 | sum`. Numbers vary by machine and
change as the fusion code is tuned; rerun the benchmark for current ones.

When the whole chain fuses, the fused tier runs at 1.2–1.4× a hand loop and allocates nothing.
W4 is the weakest case: its hand loop skips the filter algebraically, while the fused loop
still runs two ranges, the filter and overflow-checked addition. The dynamic tier is about
9–17× a hand loop (35× for lock-step zip) and works without the compiler seeing the chain.
The `cl:` tier costs about 1.1× the dynamic tier.

With `seq/conc`, channel cost dominates (about 300–400 ns per message), so a fused chain over
`from-chan` runs at the same speed as a hand-written `do-channel` loop, and allocates about
5 MB per million messages inside a fiber.

## `cl:` interop support matrix

Iterators are re-iterable CL sequences: every function below runs its own traversal and leaves
the iterator unchanged, so you can call several on the same iterator. A single-pass iterator
supports one call; the next signals `seq:single-pass-error`. Results are lazy only where noted.
"Exact" means the size hint has lower = upper (e.g. `range n`, `take n` of an exact source,
vector/list sources).

| cl: function | Behaviour on an iterator |
|---|---|
| `reduce` (`:key :start :end :initial-value`) | one fold traversal, no length needed. `:from-end` buffers. Empty → `(funcall f)`. |
| `find`, `find-if`, `find-if-not`, `position`, `position-if`, `position-if-not` | Stops at the match: works on infinite sources. `:key :test :test-not :start :end` work; `:from-end` buffers (finite only). |
| `some`, `every`, `notany`, `notevery` | Lazy early exit, including several sequences; works on infinite sources. |
| `count`, `count-if`, `count-if-not` | one traversal |
| `remove`, `delete`, `substitute`, `nsubstitute` and `-if`/`-if-not` (`:count :start :end :key :test`) | **Lazy**: returns an iterator; `(take n (remove-if … (range)))` works. Only `:from-end` + `:count` buffers. |
| `subseq` | **Lazy** iterator; a source shorter than `end` gives a shorter result rather than an error. |
| `map 'seq:iterator`, `concatenate 'seq:iterator`, `merge 'seq:iterator` | **Lazy** iterator; sources may be infinite. |
| `map 'list`, `concatenate 'list`, `merge 'list`, `coerce … 'list` | one traversal; no length needed |
| `map 'vector` / `concatenate 'vector` / `merge 'vector` / `coerce … 'vector` (also `'simple-vector`, `'string`) | one traversal; **needs an exact size hint**, otherwise `protocol-unimplemented` (use `seq:collect`). |
| `loop … being the elements of`, `sb-sequence:dosequence` | Lazy, one element at a time; infinite sources fine. |
| `mismatch` (`:from-end :start1 :end1 :start2 :end2 :test :test-not :key`) | Lock-step and lazy; the other argument may be any sequence or iterator. `:from-end` buffers. |
| `search` | buffers iterator arguments |
| `sort`, `stable-sort`, `reverse`, `nreverse`, `remove-duplicates`, `delete-duplicates` | collect into a vector, operate, return an iterator over the result |
| `copy-seq` | a snapshot: computes the elements once into a vector and returns an iterator over it |
| `length` | exact size hint when there is one; otherwise counts a traversal (never returns on an infinite source). A single-pass iterator without an exact hint signals `sequence:protocol-unimplemented` instead of consuming itself |
| `emptyp` | from the size hint, else by starting a traversal |
| `elt` | O(n) walk from the start of a re-iterable iterator; an index past the end signals `sb-kernel:index-too-large-error` (a `type-error`); single-pass iterators signal `protocol-unimplemented` |
| `sb-sequence:iterator-copy` | works on re-iterable iterators (reopens a traversal and skips); not for single-pass |
| `(setf elt)`, `fill`, `replace`, `adjust-sequence` with an iterator target | signal `protocol-unimplemented` (read-only) |

SBCL checks `:start`/`:end` against `length` before generic dispatch for some functions, so
these keywords fail on iterators **without an exact size hint**:

- `count`, `remove`, `delete`, `substitute`, `remove-duplicates` with `:start`/`:end`
- `mismatch` with `:start1`/`:end1`/`:start2`/`:end2`
- `search` with `:start`/`:end`

`find`, `position` and `reduce` (and their `-if` forms) never need the length, so `:start`, `:end` and `:from-end`
always work there. Elsewhere use `seq:skip` / `seq:take` instead of `:start`/`:end`. With an
exact hint everything works. `equal`/`equalp` compare iterators by identity.

## Limitations

- **Re-traversal recomputes.** Using an iterator twice runs the whole pipeline twice,
  including side effects in `mapping`/`tap` functions. `collect` it to compute once.
- **Holding an iterator holds its source.** An iterator over a big list keeps the list alive
  for as long as the iterator is reachable, since another traversal might need it. Elements
  computed by adapters are never retained.
- **Single-pass sources** (`from-fn`, functions, `lines`, `chars`, channels) can be traversed
  once; a second traversal signals `seq:single-pass-error`.
- **No memoized seqs, on purpose.** A Clojure-style `lazy-seq` that caches realised cells
  keeps the head alive; under SBCL's conservative stack scanning the head stays reachable
  from the stack and the whole realised sequence is retained. In the POC the unchunked
  lazy-seq exhausted the heap at 10M elements, so the core has none. (`cycle` replays a
  re-iterable source and buffers only the first pass of a single-pass one.)
- **SBCL only** for the `cl:` integration (it uses `sb-sequence`). The `seq:` API itself
  doesn't depend on that, but the system as written loads `sequence.lisp` unconditionally.
- **SBCL 2.6.11 generic-dispatch bug.** A fresh generic function with methods on both a user
  subclass of `sequence` (such as `seq:iterator`) and on `sequence` itself returns the
  `sequence` method from the second call onward. SBCL's own `sb-sequence:` generics are
  unaffected. If you define generics on iterators, don't specialize on `sequence`; use a `t`
  method with `typep`, and test dispatch with repeated, interleaved calls.
- `->>` appends the iterable last, so it cannot thread calls that need keyword arguments
  (e.g. `(it:find 3 xs :key #'car)`); call those directly.
- Fusion needs the chain to be literal at the consumer call site. Binding a chain to a
  variable first gives the (still correct, slower) dynamic tier.
- A fused infinite `range` uses a fixnum counter when its start is at least 2^50 steps from
  the fixnum limit. Starts closer to the limit use the generic path, so results match
  the unfused version. A fixnum-path loop would need about 10^15 iterations to overflow; if
  it ever does, it signals a type error at default safety.

## Tests and benchmarks

```sh
./test.ros               # all suites; fails on test failure or compiler WARNING
./test.ros --conc        # also the ../conc integration
./test.ros --suite adapters-tests   # only the named suite(s)

./bench.ros lib          # library vs hand loops (N = 10M); ./bench.ros lib 1000000 for a quick run
./bench.ros poc          # the original proof-of-concept approaches
./bench.ros poc-small    # POC at N = 1M
./bench.ros conc         # POC channel/fiber integration (needs ../conc)
```

The design contract and phase notes are in [`docs/PLAN.md`](docs/PLAN.md).
