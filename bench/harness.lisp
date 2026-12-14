(in-package #:seq-bench)

(defparameter *reps* 5)
(defvar *results* (make-hash-table :test 'equal))
(defvar *approaches* '())
(defvar *workloads* '())

(defun note-order (item place)
  (unless (member item (symbol-value place) :test #'equal)
    (setf (symbol-value place) (append (symbol-value place) (list item)))))

(defun now-ms ()
  (multiple-value-bind (sec nsec) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* sec 1000d0) (/ nsec 1d6))))

(defvar *only* nil
  "NIL: run every benchmark.  (WORKLOAD APPROACH): run just that cell, silently skip the
others (used by the isolated runner's child processes).  :LIST: run nothing, only collect
the cell names into *CELLS*.")
(defvar *part* nil "Which part of the comparison the benchmarks being registered belong to.")
(defvar *cells* nil "(part workload approach) for each cell seen in :LIST mode, newest first.")

(defun run-bench (workload approach fn expected)
  "Warm up, run FN *REPS* times, record median ms and mean bytes consed."
  (cond ((eq *only* :list)
         (pushnew (list *part* workload approach) *cells* :test #'equal)
         (return-from run-bench nil))
        ((and *only* (not (equal *only* (list workload approach))))
         (return-from run-bench nil)))
  (note-order workload '*workloads*)
  (note-order approach '*approaches*)
  (setf (gethash (list workload approach) *results*)
        (handler-case
            (let (times bytes result)
              (funcall fn)
              (dotimes (i *reps*)
                (let ((b0 (sb-ext:get-bytes-consed))
                      (t0 (now-ms)))
                  (setf result (funcall fn))
                  (push (- (now-ms) t0) times)
                  (push (- (sb-ext:get-bytes-consed) b0) bytes)))
              (list :ms (nth (floor *reps* 2) (sort times #'<))
                    :bytes (floor (reduce #'+ bytes) *reps*)
                    :ok (eql result expected)
                    :result result))
          (error (e) (list :error (princ-to-string e)))))
  (format t "~&  ~12a ~28a ~a~%" workload approach
          (let ((r (gethash (list workload approach) *results*)))
            (if (getf r :error) (getf r :error)
                (format nil "~8,1f ms ~:[WRONG ~a~;~*~]" (getf r :ms) (getf r :ok) (getf r :result))))))

(defun skip (workload approach why)
  (when *only* (return-from skip nil))
  (note-order workload '*workloads*)
  (note-order approach '*approaches*)
  (setf (gethash (list workload approach) *results*) (list :na why)))

(defun print-matrix (&key (baseline "hand loop"))
  (when *only* (return-from print-matrix nil))
  (flet ((cell (w a)
           (let ((r (gethash (list w a) *results*))
                 (b (getf (gethash (list w baseline) *results*) :ms)))
             (cond ((null r) "")
                   ((getf r :na) "n/a")
                   ((getf r :error) "ERROR")
                   ((not (getf r :ok)) "WRONG")
                   (t (format nil "~,1fms ~,1fx~:[~; ~aMB~]"
                              (getf r :ms) (/ (getf r :ms) (max b 0.05))
                              (> (getf r :bytes) (* 1024 1024))
                              (round (getf r :bytes) (* 1024 1024))))))))
    (format t "~&~%| approach |~{ ~a |~}~%|---|~{~*---|~}~%" *workloads* *workloads*)
    (dolist (a *approaches*)
      (format t "| ~a |~{ ~a |~}~%" a (mapcar (lambda (w) (cell w a)) *workloads*)))
    (let ((notes (loop for a in *approaches*
                       append (loop for w in *workloads*
                                    for r = (gethash (list w a) *results*)
                                    when (getf r :na) collect (format nil "~a/~a: ~a" a w (getf r :na))))))
      (when notes (format t "~%n/a:~%~{  - ~a~%~}" notes)))))
