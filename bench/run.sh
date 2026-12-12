#!/bin/sh
# Usage: bench/run.sh [main|main-small|conc]
#   main       N=10M, all approaches except the unchunked lazy seq (it exhausts the heap)
#   main-small N=1M, every approach
#   conc       channel/fiber integration with ../conc (N=1M messages)
cd "$(dirname "$0")" || exit 1
export LC_ALL=C.UTF-8
case "${1:-main}" in
  main)       sbcl --dynamic-space-size 4096 --noinform --non-interactive --load load.lisp \
                --eval '(seq-bench:run-all :n 10000000 :exclude (list "F clojure lazy-seq"))' ;;
  main-small) sbcl --dynamic-space-size 4096 --noinform --non-interactive --load load.lisp \
                --eval '(seq-bench:run-all :n 1000000 :reps 7)' ;;
  conc)       sbcl --noinform --non-interactive --load load-conc.lisp --eval '(seq-bench::run-conc)' ;;
  *) echo "usage: $0 [main|main-small|conc]" >&2; exit 2 ;;
esac 2>&1 | grep -av '^;'
