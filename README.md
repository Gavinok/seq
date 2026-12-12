# seq

Lazy, Rust-style iterators for Common Lisp that are also real CL sequences.

- One iterator type, `seq:iterator`, a subclass of `cl:sequence`.
- Sources, adapters and consumers in the style of Rust's `Iterator` / Clojure's seq library.
- A literal chain such as `(sum (map f (filter p (range n))))` is compiled into one loop.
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

The package `seq` shadows `map reduce count find position last nth min max inspect`, so use it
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
(it:collect (it:map #'+ '(1 2 3) #(10 20 30)))        ; => (11 22 33)   several iterables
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

Also `filter-map`, `map-while`, `take-while`, `skip-while`, `chain`, `flatten`, `inspect`.

### Consumers

```lisp
(it:sum (it:range 101))                               ; => 5050   (also product, count)
(it:fold (lambda (acc x) (cons x acc)) nil '(1 2 3))  ; => (3 2 1)
(it:find (lambda (x) (> x 10)) (it:range))            ; => 11, T   (takes a predicate)
(it:position #'evenp '(1 3 4))                        ; => 2
(it:min '(3 1 2))                                     ; => 1, T
(it:min '())                                          ; => NIL, NIL
(it:max-by #'length '("a" "abc" "ab"))                ; => "abc", T
(it:partition #'evenp (it:range 6))                   ; => (0 2 4), (1 3 5)
(it:any #'oddp '(2 4 5))                              ; => T   (also all)
```

Also `reduce` (with `cl:reduce` semantics), `for-each`, `min-by`, `max`, `last`, `nth`.
Optional results are `(values x t)` or `(values nil nil)`.

### Collecting into types

```lisp
(it:collect (it:range 3))                  ; => (0 1 2)      list is the default
(it:collect (it:range 3) 'vector)          ; => #(0 1 2)
(it:collect (it:map #'char-upcase "abc") 'string)   ; => "ABC"
(it:collect (it:map (lambda (x) (cons x (* x x))) (it:range 3)) 'hash-table)
```

`simple-vector` and any sequence type specifier also work; an exact size hint preallocates.

### `->>`, `do-iter`, `peek`

```lisp
(it:->> (it:range)
        (it:filter #'oddp)
        (it:map (lambda (x) (* x x)))
        (it:take 4)
        it:collect)                                   ; => (1 9 25 49)

(it:do-iter (x (it:range) :never)                     ; like dolist, with a nil block
  (when (> x 3) (return x)))                          ; => 4

(let ((i (it:range 2)))
  (list (multiple-value-list (it:peek i))             ; (0 T)  doesn't consume
        (multiple-value-list (it:next i))             ; (0 T)
        (multiple-value-list (it:next i))             ; (1 T)
        (multiple-value-list (it:next i))))           ; (NIL NIL)
```

`it:next` returns `(values x ok)`. `peek` works on any iterator.

### Using `cl:` functions on iterators

```lisp
(reduce #'+ (it:map #'1+ (it:range 5)))                              ; => 15
(find-if (lambda (x) (> x 100)) (it:map (lambda (x) (* x x)) (it:range)))  ; => 121
(position 12 (it:map (lambda (x) (* 3 x)) (it:range)))               ; => 4
(some (lambda (x) (and (> x 5) x)) (it:range))                       ; => 6
(it:collect (it:take 3 (remove-if #'evenp (it:range))))              ; => (1 3 5)  lazy
(length (it:range 7))                                                ; => 7  (exact size hint)
(map 'list #'1+ (it:range 3))                                        ; => (1 2 3)
(it:collect (map 'it:iterator #'1+ (it:take 3 (it:range))))          ; => (1 2 3)
(loop for x being the elements of (it:range 3) collect x)            ; => (0 1 2)
```

See the [support matrix](#cl-interop-support-matrix) for the full list.

### Extending

Add a source by writing an `iter` method that returns an iterator. `make-iterator` takes a
`next` function returning `(values x ok)`, and optionally `:fold` and `:size-hint` (see the
header of `src/iterator.lisp`):

```lisp
(defstruct counter (n 0))
(defmethod it:iter ((c counter))
  (it:make-iterator (lambda () (values (incf (counter-n c)) t))))

(it:collect (it:take 3 (it:map #'1+ (make-counter))))   ; => (2 3 4)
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

(it:sum (it:map #'1+ (countdown 4)))                    ; => 10
```

The docstring of `define-fusion-source` and the `fusion-*` helpers cover sub-form expansion
(for adapters) in more detail. The fused and unfused results must always be identical.

### Optional: `seq/conc`

<!-- COORDINATOR: finish this subsection once src/conc.lisp lands (usage example, test command). -->

`(asdf:load-system :seq/conc)` integrates with [`../conc`](../conc) (Go-style channels and
fibers): channels become iterable (`iter` with a fast `fold`), are registered as a fusion
source, and `send-all` sends every element of an iterable to a channel. Fused chains inside
fibers park instead of blocking a thread. Run its tests with `./test.ros --conc`.

## How it works: three tiers

1. **Fused.** Compiler macros on the consumers (`fold reduce for-each collect sum product
   count find position any all min max last nth`) and on `do-iter` see a literal chain and
   rewrite it into a single `tagbody` loop with no iterator allocation. Sources `range repeat
   iterate once empty unfold from-fn` and adapters `map filter filter-map map-while take
   take-while skip skip-while step-by enumerate inspect zip chain` fuse; anything else is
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
| hand loop | 9.6ms 1.0x | 14.1ms 1.0x | 4.7ms 1.0x | 8.4ms 1.0x | 10.8ms 1.0x |
| seq fused | 37.9ms 3.9x | 11.0ms 0.8x | 7.2ms 1.5x | 92.7ms 11.0x | 33.9ms 3.1x |
| seq dynamic | 89.6ms 9.3x | 104.0ms 7.4x | 93.2ms 19.7x | 441.8ms 52.7x 305MB | 119.3ms 11.0x |
| cl: on iterators | 110.3ms 11.5x | 133.7ms 9.5x | 121.3ms 25.6x | 516.0ms 61.5x 305MB | 149.2ms 13.8x |

Workloads: W1 `range | filter even | map 3x | sum`; W2 `vector | map 1+ | filter (mod 3)=0 | sum`;
W3 `range ∞ | filter | map | find`; W4 `map + (range N) (range ∞ | filter | map)` (a zip with an
infinite source); W5 `range ∞ | filter | map | take N/2 | sum`. Numbers vary by machine and
change as the fusion code is tuned; rerun the benchmark for current ones.

The fused tier is within a small factor of hand loops where the whole chain fuses
(W2 is even faster than the hand loop thanks to its loop shape). Multi-source lock-step
(W4) is the weakest case. The dynamic tier is roughly 7–20× a hand loop but never needs
the compiler to see the chain.

## `cl:` interop support matrix

Iterators are single-pass CL sequences: every function below **consumes** the iterator it is
given; results are lazy only where noted. "Exact" means the size hint has lower = upper
(e.g. `range n`, `take n` of an exact source, vector/list sources).

| cl: function | Behaviour on an iterator |
|---|---|
| `reduce` (`:key :start :end :initial-value`) | **consumes** via fold, no length needed. `:from-end` buffers. Empty → `(funcall f)`. |
| `find`, `find-if`, `find-if-not`, `position`, `position-if`, `position-if-not` | Stops at the match: works on infinite sources and leaves the iterator just after it. `:key :test :test-not :start :end` work; `:from-end` buffers (finite only). |
| `some`, `every`, `notany`, `notevery` | Lazy early exit, including several sequences; works on infinite sources. |
| `count`, `count-if`, `count-if-not` | consumes |
| `remove`, `delete`, `substitute`, `nsubstitute` and `-if`/`-if-not` (`:count :start :end :key :test`) | **Lazy**: returns an iterator; `(take n (remove-if … (range)))` works. Only `:from-end` + `:count` buffers. |
| `subseq` | **Lazy** iterator; a source shorter than `end` gives a shorter result rather than an error. |
| `map 'seq:iterator`, `concatenate 'seq:iterator`, `merge 'seq:iterator` | **Lazy** iterator; sources may be infinite. |
| `map 'list`, `concatenate 'list`, `merge 'list`, `coerce … 'list` | consumes; no length needed |
| `map 'vector` / `concatenate 'vector` / `merge 'vector` / `coerce … 'vector` (also `'simple-vector`, `'string`) | consumes; **needs an exact size hint**, otherwise `protocol-unimplemented` (use `seq:collect`). |
| `loop … being the elements of`, `sb-sequence:dosequence` | Lazy, one element at a time; infinite sources fine; `return` leaves the iterator positioned. |
| `mismatch` (`:from-end :start1 :end1 :start2 :end2 :test :test-not :key`) | Lock-step and lazy; the other argument may be any sequence or iterator. `:from-end` buffers. |
| `search` | buffers iterator arguments |
| `sort`, `stable-sort`, `reverse`, `nreverse`, `remove-duplicates`, `delete-duplicates` | consume into a vector, operate, return an iterator over the result |
| `copy-seq` | buffers the remaining elements; the original stays usable and the copy is independent |
| `length` | exact size hint only, doesn't consume; otherwise signals `sequence:protocol-unimplemented` |
| `emptyp` | via `seq:peek`, doesn't consume |
| `elt`, `(setf elt)`, `fill`, `replace` with an iterator target | signal `protocol-unimplemented` (no random access, read-only) |

SBCL checks `:start`/`:end` against `length` before generic dispatch for some functions, so
these keywords fail on iterators **without an exact size hint**:

- `count`, `remove`, `delete`, `substitute`, `remove-duplicates` with `:start`/`:end`
- `mismatch` with `:start1`/`:end1`/`:start2`/`:end2`
- `search` with `:start`/`:end`

`find`, `position` and `reduce` never need the length, so `:start`, `:end` and `:from-end`
always work there. Elsewhere use `seq:skip` / `seq:take` instead of `:start`/`:end`. With an
exact hint everything works. `seq:peek` and `:from-end`-style buffering leave the source
iterator drained (don't reuse it afterwards); `equal`/`equalp` compare iterators by identity.

## Limitations

- **Single-pass.** An iterator is consumed as you use it. To traverse twice, `collect` it
  or call `iter` on the original data again. There are no memoized/cached lazy sequences.
- **No memoized seqs, on purpose.** A Clojure-style `lazy-seq` that caches realised cells
  keeps the head alive; under SBCL's conservative stack scanning the head stays reachable
  from the stack and the whole realised sequence is retained. In the POC the unchunked
  lazy-seq exhausted the heap at 10M elements, so the core has none. (`cycle` buffers only
  its first pass.)
- **SBCL only** for the `cl:` integration (it uses `sb-sequence`). The `seq:` API itself
  doesn't depend on that, but the system as written loads `sequence.lisp` unconditionally.
- **SBCL 2.6.11 generic-dispatch bug.** A fresh generic function with methods on both a user
  subclass of `sequence` (such as `seq:iterator`) and on `sequence` itself returns the
  `sequence` method from the second call onward. SBCL's own `sb-sequence:` generics are
  unaffected. If you define generics on iterators, don't specialize on `sequence`; use a `t`
  method with `typep`, and test dispatch with repeated, interleaved calls.
- `find`/`position` in `seq` take a predicate (unlike `cl:find`); use the `cl:` versions for
  item + `:test`.
- Fusion needs the chain to be literal at the consumer call site. Binding a chain to a
  variable first gives the (still correct, slower) dynamic tier.

## Tests and benchmarks

```sh
./test.ros               # all suites; fails on test failure or compiler WARNING
./test.ros --conc        # also the ../conc integration

./bench.ros lib          # library vs hand loops (N = 10M); ./bench.ros lib 1000000 for a quick run
./bench.ros poc          # the original proof-of-concept approaches
./bench.ros poc-small    # POC at N = 1M
./bench.ros conc         # POC channel/fiber integration (needs ../conc)
```

The design contract and phase notes are in [`docs/PLAN.md`](docs/PLAN.md).
