# seq

Lazy sequences (seqs) for Common Lisp, in the spirit of Rust iterators and Clojure seqs, that compile into single loops and work as real `cl:sequence`s.

- **Zero-allocation fusion:** literal chains like `(it:sum (it:fmap f (it:filter p (it:range n))))` compile into one `tagbody` loop (~1.2–1.4x a hand-written fixnum loop).
- **Lazy & re-iterable:** infinite sources are safe; every traversal starts fresh from the beginning.
- **Native CL interop (SBCL):** `seq:seq` subclasses `cl:sequence`, so `cl:reduce`, `cl:remove-if`, `cl:map`, and `loop … being the elements of` work directly on seqs.
- **Portable, zero dependencies:** tested on SBCL, CCL, ECL, ABCL, and Clasp. (Non-SBCL Lisps use the `seq:` functions, which work on any iterable.)

```lisp
;; Infinite source → filter -> transform -> take -> sum (compiled into one loop, 0 consing)
(it:sum (it:take 100 (it:fmap (lambda (x) (* x x))
                              (it:filter #'evenp (it:range)))))
; => 1313400

;; Works directly with standard CL sequence functions on SBCL
(loop for x being the elements of (it:take 4 (it:range 10 nil 5)) collect x)
; => (10 15 20 25)
```

## Install & Setup

Load with ASDF or place in `~/common-lisp/` / `ql:*local-project-directories*` and `(ql:quickload :seq)`:

```lisp
(asdf:load-asd "/path/to/seq/seq.asd")
(asdf:load-system :seq)
```

`seq` shadows several `cl:` sequence functions (`map`, `reduce`, `find`, `position`, `count`, `some`, `every`, `nth`, etc.) as iterable-aware, fused supersets. Use a package-local nickname rather than `:use`:

```lisp
(defpackage #:my-app
  (:use #:cl)
  (:local-nicknames (#:it #:seq)))
```

Examples below assume `it:` as the nickname. Adapters take the iterable last. An *iterable* (a seq designator, in CLHS terms) is anything `it:seq` accepts: lists, vectors, strings, hash tables, streams (`lines`/`words`/`chars`), sequences, and seqs.

## Quick Tour

### Sources

```lisp
(it:collect (it:take 5 (it:range)))                             ; => (0 1 2 3 4)  (infinite)
(it:collect (it:range 10 0 -3))                                 ; => (10 7 4 1)
(it:collect (it:take 4 (it:iterate (lambda (x) (* 2 x)) 1)))    ; => (1 2 4 8)
(it:collect (it:repeat :x 3))                                   ; => (:X :X :X)
(it:collect (it:unfold (lambda (s) (values s (1+ s) (< s 3))) 0)) ; => (0 1 2)
```

Also: `seq` (lists, vectors, strings, hash tables as `(key . val)`), `once`, `empty`, `lines` and `words` (over a string or a stream), `chars`, and `from-fn` (single-pass thunk returning `(values x ok)`).

### Adapters (lazy)

```lisp
(it:collect (it:fmap #'+ '(1 2 3) #(10 20 30)))                 ; => (11 22 33)
(it:collect (it:filter #'evenp (it:range 10)))                  ; => (0 2 4 6 8)
(it:collect (it:zip '(1 2 3) "abc"))                            ; => ((1 #\a) (2 #\b) (3 #\c))
(it:collect (it:enumerate "ab"))                                ; => ((0 . #\a) (1 . #\b))
(it:collect (it:chunks 2 (it:range 5)))                         ; => ((0 1) (2 3) (4))
(it:collect (it:windows 2 (it:range 4)))                        ; => ((0 1) (1 2) (2 3))
(it:collect (it:split #\, "a,,b" :type 'string))                ; => ("a" "" "b")
(it:collect (it:flat-map (lambda (x) (list x x)) '(1 2)))       ; => (1 1 2 2)
(it:collect (it:scan #'+ 0 (it:range 1 5)))                     ; => (1 3 6 10)
(it:collect (it:take 5 (it:cycle '(a b))))                      ; => (A B A B A)
```

Also: `filter-map`, `map-while`, `take`, `take-while`, `skip`, `skip-while`, `step-by`, `dedup`, `chain`, `flatten` (deep, like `alexandria:flatten`), `tap` (side-effect hook).

Grouping adapters (`chunks`, `windows`, `split`, `split-if`) yield, for a vector (a string included), subsequences of it of the same type and element type, and lists for anything else; `:type` overrides that with any type `collect` accepts (`'vector`, `'string`, ...) or `'seq:seq`. `split`/`split-if` follow `split-sequence` (`:test`, `:test-not`, `:key`, `:remove-empty`, empty groups kept); for its `:start`/`:end`/`:count`, compose with `skip`/`take`.

### Consumers & Collecting

```lisp
(it:sum (it:range 101))                                         ; => 5050  (also product, size)
(it:fold (lambda (acc x) (cons x acc)) nil '(1 2 3))            ; => (3 2 1)
(it:find-if (lambda (x) (> x 10)) (it:range))                   ; => 11, T
(it:maximum '("a" "abc" "ab") :key #'length)                    ; => "abc", T
(it:partition #'evenp (it:range 6))                             ; => (0 2 4), (1 3 5)
(it:every #'< '(1 2 3) (it:range 2 nil))                        ; => T

;; Collect into lists (default), vectors, strings, hash-tables, or any sequence type
(it:collect (it:range 3) 'vector)                               ; => #(0 1 2)
(it:collect (it:fmap #'char-upcase "abc") 'string)              ; => "ABC"
(it:collect (it:fmap (lambda (x) (cons x (* x x))) (it:range 3)) 'hash-table)
```

Also: `reduce`, `for-each`, `position`, `position-if`, `minimum`, `some`, `notany`, `notevery`, `last-elt`, `nth`, and `do-seq`:

```lisp
(it:do-seq (x (it:range) :never)                                ; like dolist, with nil block
  (when (> x 3) (return x)))                                    ; => 4
```

Optional-result consumers return `(values value found-p)` or `(values nil nil)`.

### Endless Seqs

Seqs that never end (`range` with no end, `repeat` without a count, `iterate`, `cycle` of a non-empty seq, and adapters over them) are marked endless, and `seq:endless-p` tells you so. Consumers that must reach the end (`fold`, `reduce`, `collect`, `sum`, `product`, `size`, `minimum`, `maximum`, `last-elt`, `partition`, and `count` without `:end`) signal `seq:endless-seq-error` instead of running forever; in a fused chain a literal endless input also gets a compile-time style warning:

```lisp
(it:sum (it:filter #'evenp (it:range)))                         ; error: SUM needs the whole of its input, which never ends
(it:sum (it:take 5 (it:filter #'evenp (it:range))))             ; => 20
(it:reduce #'+ (it:range) :end 5)                               ; => 10
(it:find-if (lambda (x) (> x 10)) (it:range))                   ; => 11, T  (early-exit consumers are never checked)
```

`for-each`, `do-seq`, `find`/`position`, `some`/`every` and `nth` stop early and are never checked. A `fold` that leaves early on purpose (`return-from`, `throw`) can use the `continue` restart or bind `seq:*check-endless*` to NIL; `do-seq` is usually the better fit. The check can't see sources that merely might not end (`unfold`, `from-fn`, channels), or a `filter`/`take-while` that never matches or never stops.

### Re-iterability, Single-Pass Sources & Cursors

Seqs are immutable recipes. Reusing one traverses from the start and recomputes elements without caching; `collect` if that is expensive:

```lisp
(let ((sq (it:fmap (lambda (x) (* x x)) (it:range 5))))
  (list (it:sum sq) (it:collect sq)))                           ; => (30 (0 1 4 9 16))
```

Use `it:cursor` when you need stateful stepping (`it:next` and `it:peek` only accept cursors). A cursor is itself iterable and resumes where it left off:

```lisp
(let ((c (it:cursor '(:sum 1 2 3))))
  (list (it:peek c) (it:next c) (it:sum c)))                    ; => (:SUM :SUM 6)
```

**Single-pass sources** (`from-fn`, `lines`/`words` over a stream, `chars`, channels) and adapters over them can only be traversed once; a second traversal signals `seq:single-pass-error`.

*REPL printing:* On SBCL, re-iterable seqs preview their first `seq:*print-preview*` (default 5) elements (time-boxed to 0.2s). Single-pass seqs are never read by printing.

## `cl:` Sequence Interop (SBCL)

On SBCL (`sb-sequence`), standard sequence functions work directly on seqs:

```lisp
(reduce #'+ (it:fmap #'1+ (it:range 5)))                        ; => 15
(it:collect (it:take 3 (remove-if #'evenp (it:range))))         ; => (1 3 5)  (lazy!)
(map 'list #'1+ (it:range 3))                                   ; => (1 2 3)
(length (it:range 7))                                           ; => 7  (via exact size hint)
```

- **Lazy / infinite-safe:** `find`/`position` (and `-if`/`-if-not`), `some`/`every`/`notany`/`notevery`, `remove`/`delete`/`substitute` (return lazy seqs), `subseq`, `map`/`concatenate`/`merge` into `'seq:seq`, `loop … being the elements of`.
- **Single-pass traversal:** `reduce`, `count`, `map`/`concatenate`/`merge`/`coerce` into `'list`, `mismatch`.
- **Buffers (finite only):** `sort`, `stable-sort`, `reverse`, `remove-duplicates`, `copy-seq`, `search`, and `:from-end` calls.
- **Exact size hint required:** coercing/mapping into `'vector`/`'string`, and `:start`/`:end` on `count`, `remove`, `delete`, `substitute`, `remove-duplicates`, `mismatch`, and `search`. Without an exact hint, these signal `seq:unknown-length-error` (a `sequence:protocol-unimplemented` subclass). Use `it:collect`, `it:skip`, or `it:take` instead.
- **Read-only:** mutating ops (`(setf elt)`, `fill`, `replace`) signal `protocol-unimplemented`.

## How It Works & Performance

`seq` runs in three tiers with identical semantics:

1. **Fused** — Compiler macros on consumers and `do-seq` compile literal chains into a single `tagbody` loop with zero seq allocation.
2. **Dynamic** — Chains built at runtime or passed through variables fall back to closure chains (`fold` push path for consumers, `next` pull path for lock-step adapters).
3. **`cl:` interop** — `sb-sequence` methods delegating to the dynamic tier (~1.1x dynamic).

`./bench.ros lib` at N = 10,000,000 (SBCL 2.6.11, median of 5 runs vs hand-written fixnum loop):

| Approach | W1 pipeline | W2 vector | W3 find ∞ | W4 zip ∞ | W5 take ∞ |
|---|---|---|---|---|---|
| hand loop | 8.6ms (1.0x) | 10.0ms (1.0x) | 4.9ms (1.0x) | 7.3ms (1.0x) | 8.9ms (1.0x) |
| seq fused | 10.0ms (1.2x) | 11.7ms (1.2x) | 6.9ms (1.4x) | 27.2ms (3.7x) | 12.2ms (1.4x) |
| seq dynamic | 76.7ms (8.9x) | 87.6ms (8.8x) | 82.1ms (16.7x) | 257.0ms (35.0x) | 98.3ms (11.0x) |
| `cl:` on seqs | 84.1ms (9.7x) | 97.6ms (9.8x) | 89.4ms (18.2x) | 287.0ms (39.1x) | 107.6ms (12.0x) |

*Workloads: W1 `range->filter->map->sum`; W2 `vector->map->filter->sum`; W3 `range ∞->filter->map->find-if`; W4 `map + (range N) (range ∞->filter->map)`; W5 `range ∞->filter->map->take N/2->sum`.*

## Extending

Implement `it:seq` returning `it:make-seq` with a `:next` opener (called once per traversal to allocate fresh state and return a `(values x ok)` thunk), plus optional `:fold`, `:size-hint`, `:single-pass`, and `:sources`:

```lisp
(defstruct countdown (from 3))

(defmethod it:seq ((c countdown))
  (it:make-seq
   :next (lambda ()
           (let ((n (countdown-from c)))
             (lambda () (if (plusp n) (values (prog1 n (decf n)) t) (values nil nil)))))
   :size-hint (lambda () (let ((n (countdown-from c))) (values n n)))))

(it:collect (it:fmap #'1+ (make-countdown)))                    ; => (4 3 2)
```

To opt a custom source or adapter into compile-time loop fusion, register it with `it:define-fusion-source` (see its docstring and the `fusion-*` helpers).

## Optional: `seq/conc`

`(asdf:load-system :seq/conc)` integrates with [`../conc`](../conc) channels and fibers:

- `it:from-chan` — fusion-enabled single-pass seq over a channel (`(it:seq ch)` also works, but blocks the OS thread inside fibers).
- `it:send-all` — pushes an iterable into a channel (`:close t` to close when done).
- Registers CPS macros so fused chains over `from-chan` **park the fiber** instead of blocking its OS thread.

```lisp
(let ((nums (conc:make-channel 64))
      (out  (conc:make-channel 1)))
  (conc:spawn-fiber (it:send-all (it:range 1 101) nums :close t))
  (conc:spawn-fiber
    (conc:send out (it:sum (it:fmap (lambda (x) (* x x))
                                    (it:filter #'evenp (it:from-chan nums))))))
  (conc:recv out))                                              ; => 171700
```

## Good to Know

- **No memoized lazy-seqs:** intentionally omitted to avoid head-retention under SBCL's conservative stack scanning; re-traversal recomputes, so `collect` when needed.
- **Fusion requires literal chains:** binding a chain to a variable before consuming it falls back to the dynamic tier.
- **Source retention:** holding a seq keeps its underlying source (e.g., a large list) alive for potential re-traversal.
- **Non-SBCL Lisps:** `cl:` sequence interop is SBCL-only (`sb-sequence`), and `seq:*print-preview*` defaults to `nil`.

## Tests & Benchmarks

```sh
./test.ros                              # all suites (fails on compiler warnings)
./test.ros --conc                       # include ../conc integration tests
./test.ros --suite adapters-tests       # run a specific suite
./bench.ros lib                         # benchmarks (N = 10M; pass 1000000 for quick run)
```

See [`docs/PLAN.md`](docs/PLAN.md) for full design notes and implementation details.
