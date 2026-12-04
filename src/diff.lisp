;;;; diff.lisp — unified diffs between blobs, the index, and the working tree.
;;;;
;;;; A line-oriented diff: split both sides into lines, find a shortest edit
;;;; script between them (Myers, as git does by default), and read it off.
;;;; Group the edits into hunks with a few lines of surrounding
;;;; context and print them in git's unified format.  `diff` drives it over the
;;;; repo — worktree-vs-index by default, index-vs-HEAD with :cached.

(in-package #:cairn)

(defun lines-of (bytes)
  "Split BYTES into a vector of lines (newline stripped).  Empty input → no lines."
  (when (zerop (length bytes)) (return-from lines-of (make-array 0)))
  (let ((s (ascii bytes)) (out (make-array 16 :adjustable t :fill-pointer 0)) (start 0))
    (loop for pos = (position #\Newline s :start start)
          do (vector-push-extend (subseq s start pos) out)
             (if pos (setf start (1+ pos)) (return)))
    ;; a trailing newline yields a final empty line we drop, matching git's view
    (when (and (plusp (length out))
               (plusp (length s)) (char= (char s (1- (length s))) #\Newline)
               (string= (aref out (1- (fill-pointer out))) ""))
      (decf (fill-pointer out)))
    out))

(defun line-ids (a b)
  "A and B's lines as two fixnum vectors, equal lines equal numbers."
  (let ((ids (make-hash-table :test #'equal)))
    (flet ((ids (v) (map '(simple-array fixnum (*))
                         (lambda (l) (or (gethash l ids) (setf (gethash l ids) (hash-table-count ids))))
                         v)))
      (values (ids a) (ids b)))))

(defun myers-script (a b)
  "A shortest edit script from fixnum vector A to B, newest first: (OP . INDEX), INDEX into A for
   :eq and :del, into B for :add.  Myers' linear-space diff: find the middle snake of the region,
   recurse on each side of it; O((N+M)D) time and O(N+M) space."
  (declare (type (simple-array fixnum (*)) a b))
  (let ((out '()))
    (labels
        ((emit (op i) (push (cons op i) out))
         (region (a0 a1 b0 b1)
           ;; the lines both ends share cost nothing to set aside
           (loop while (and (< a0 a1) (< b0 b1) (= (aref a a0) (aref b b0)))
                 do (emit :eq a0) (incf a0) (incf b0))
           (let ((tail 0))
             (loop while (and (< a0 a1) (< b0 b1) (= (aref a (1- a1)) (aref b (1- b1))))
                   do (decf a1) (decf b1) (incf tail))
             (cond ((= a0 a1) (loop for j from b0 below b1 do (emit :add j)))
                   ((= b0 b1) (loop for i from a0 below a1 do (emit :del i)))
                   (t (multiple-value-bind (x y) (middle a0 a1 b0 b1)
                        (region a0 x b0 y)
                        (region x a1 y b1))))
             (loop for k from 0 below tail do (emit :eq (+ a1 k)))))
         (middle (a0 a1 b0 b1)
           ;; where a shortest path from (a0,b0) to (a1,b1) crosses the middle: searched from both
           ;; ends at once, d differences at a time (as diff-match-patch's bisect)
           (let* ((n (- a1 a0)) (m (- b1 b0)) (dmax (ceiling (+ n m) 2))
                  (off dmax) (len (* 2 dmax))
                  (v1 (make-array (+ len 2) :element-type 'fixnum :initial-element -1))
                  (v2 (make-array (+ len 2) :element-type 'fixnum :initial-element -1))
                  (delta (- n m)) (front (oddp delta))
                  (k1s 0) (k1e 0) (k2s 0) (k2e 0))
             (setf (aref v1 (1+ off)) 0 (aref v2 (1+ off)) 0)
             (dotimes (d dmax)
               (loop for k1 from (+ (- d) k1s) to (- d k1e) by 2
                     do (let* ((i (+ off k1))
                               (x (if (or (= k1 (- d)) (and (/= k1 d) (< (aref v1 (1- i)) (aref v1 (1+ i)))))
                                      (aref v1 (1+ i))
                                      (1+ (aref v1 (1- i)))))
                               (y (- x k1)))
                          (loop while (and (< x n) (< y m) (= (aref a (+ a0 x)) (aref b (+ b0 y))))
                                do (incf x) (incf y))
                          (setf (aref v1 i) x)
                          (cond ((> x n) (incf k1e 2))
                                ((> y m) (incf k1s 2))
                                (front
                                 (let ((i2 (- (+ off delta) k1)))
                                   (when (and (<= 0 i2) (< i2 len) (/= (aref v2 i2) -1)
                                              (>= x (- n (aref v2 i2))))
                                     (return-from middle (values (+ a0 x) (+ b0 y)))))))))
               (loop for k2 from (+ (- d) k2s) to (- d k2e) by 2
                     do (let* ((i (+ off k2))
                               (x (if (or (= k2 (- d)) (and (/= k2 d) (< (aref v2 (1- i)) (aref v2 (1+ i)))))
                                      (aref v2 (1+ i))
                                      (1+ (aref v2 (1- i)))))
                               (y (- x k2)))
                          (loop while (and (< x n) (< y m)
                                           (= (aref a (+ a0 (- n x 1))) (aref b (+ b0 (- m y 1)))))
                                do (incf x) (incf y))
                          (setf (aref v2 i) x)
                          (cond ((> x n) (incf k2e 2))
                                ((> y m) (incf k2s 2))
                                ((not front)
                                 (let ((i1 (- (+ off delta) k2)))
                                   (when (and (<= 0 i1) (< i1 len) (/= (aref v1 i1) -1))
                                     (let* ((x1 (aref v1 i1)) (y1 (- (+ off x1) i1)))
                                       (when (>= x1 (- n x))
                                         (return-from middle (values (+ a0 x1) (+ b0 y1))))))))))))
             ;; no snake: n+m is all difference -- any split point is as good as another
             (values a1 b0))))
      (region 0 (length a) 0 (length b))
      out)))

(defun lcs-script (a b)
  "Edit script turning vector A into vector B: a list of (OP . LINE) with OP in :eq / :del /
   :add, in order, as few :del and :add as there can be.  In a run of changes the deletions come
   first, as git prints them."
  (multiple-value-bind (ia ib) (line-ids a b)
    (let ((out '()) (dels '()) (adds '()))
      (flet ((flush () (setf out (nconc dels adds out) dels '() adds '())))
        ;; the script is newest first, so each run is collected backwards and flushed forwards
        (dolist (e (myers-script ia ib))
          (ecase (car e)
            (:eq (flush) (push (cons :eq (aref a (cdr e))) out))
            (:del (push (cons :del (aref a (cdr e))) dels))
            (:add (push (cons :add (aref b (cdr e))) adds))))
        (flush))
      ;; OUT was built from the newest edit back, so it is in order
      out)))
(defstruct (dline (:conc-name dl-)) op text a b)

(defun number-script (script)
  "Annotate each edit with the A/B line numbers it sits at (1-based)."
  (let ((out '()) (ai 1) (bi 1))
    (dolist (cell script (coerce (nreverse out) 'vector))
      (ecase (car cell)
        (:eq  (push (make-dline :op :eq :text (cdr cell) :a ai :b bi) out) (incf ai) (incf bi))
        (:del (push (make-dline :op :del :text (cdr cell) :a ai :b bi) out) (incf ai))
        (:add (push (make-dline :op :add :text (cdr cell) :a ai :b bi) out) (incf bi))))))

(defun unified-hunks (script &optional (context 3))
  "Group SCRIPT into unified-diff hunks: (A-START A-LEN B-START B-LEN LINES)."
  (let* ((v (number-script script)) (n (length v)) (hunks '()) (k 0))
    (flet ((el-changed (d) (not (eq (dl-op d) :eq))))
      (loop while (< k n) do
        (if (not (el-changed (aref v k)))
            (incf k)
            ;; a change starts at k: bracket with CONTEXT lines, merging further
            ;; changes separated by <= 2*CONTEXT equal lines into one hunk
            (let ((start (max 0 (- k context))) (last k) (j (1+ k)))
              (loop
                (let ((nxt (position-if #'el-changed v :start (min j n))))
                  (if (and nxt (<= (- nxt last) (* 2 context)))
                      (setf last nxt j (1+ nxt))
                      (return))))
              (let* ((end (min n (+ last 1 context)))
                     (lines (coerce (subseq v start end) 'list))
                     (a-len (count-if (lambda (d) (member (dl-op d) '(:eq :del))) lines))
                     (b-len (count-if (lambda (d) (member (dl-op d) '(:eq :add))) lines))
                     ;; a zero-length side numbers from the line *before* the range
                     (a-start (if (zerop a-len) (1- (dl-a (first lines))) (dl-a (first lines))))
                     (b-start (if (zerop b-len) (1- (dl-b (first lines))) (dl-b (first lines)))))
                (push (list a-start a-len b-start b-len lines) hunks)
                (setf k end)))))
      (nreverse hunks))))

(defun format-unified (a-bytes b-bytes path &key (context 3) (stream *standard-output*)
                                                 (a-prefix "a/") (b-prefix "b/"))
  "Print a git-style unified diff of A-BYTES → B-BYTES for PATH.  Returns T if
   there were any differences."
  (let ((hunks (unified-hunks (lcs-script (lines-of a-bytes) (lines-of b-bytes)) context)))
    (when hunks
      (format stream "diff --git ~a~a ~a~a~%" a-prefix path b-prefix path)
      (format stream "--- ~a~%" (if (zerop (length a-bytes)) "/dev/null" (format nil "~a~a" a-prefix path)))
      (format stream "+++ ~a~%" (if (zerop (length b-bytes)) "/dev/null" (format nil "~a~a" b-prefix path)))
      (flet ((range (start len) (if (= len 1) (format nil "~d" start) (format nil "~d,~d" start len))))
        (dolist (h hunks)
          (destructuring-bind (as al bs bl lines) h
            (format stream "@@ -~a +~a @@~%" (range as al) (range bs bl))
            (dolist (d lines)
              (format stream "~a~a~%" (ecase (dl-op d) (:eq " ") (:del "-") (:add "+")) (dl-text d)))))))
    (and hunks t)))

(defun blob-or-empty (repo sha)
  (if sha (object-data repo sha) (make-array 0 :element-type '(unsigned-byte 8))))

(defun worktree-bytes (repo path)
  (let ((abs (worktree-path repo path)))
    (if (probe-file abs) (slurp-bytes abs) (make-array 0 :element-type '(unsigned-byte 8)))))

(defun diff (repo &key cached (stream *standard-output*))
  "Print unified diffs.  Default: working tree vs index (unstaged changes).
   :cached t: index vs HEAD (staged changes)."
  (with-oid (repo)
  (let ((index-map (make-hash-table :test 'equal)))
    (loop for e across (read-index repo)
          do (setf (gethash (ie-path e) index-map) (ie-sha e)))
    (if cached
        (let ((head (head-tree-map repo)) (seen (make-hash-table :test 'equal)))
          (maphash (lambda (path sha)
                     (setf (gethash path seen) t)
                     (format-unified (blob-or-empty repo (gethash path head))
                                     (blob-or-empty repo sha) path :stream stream))
                   index-map)
          (maphash (lambda (path sha)
                     (unless (gethash path seen)
                       (format-unified (blob-or-empty repo sha)
                                       (make-array 0 :element-type '(unsigned-byte 8))
                                       path :stream stream)))
                   head))
        (maphash (lambda (path sha)
                   (format-unified (blob-or-empty repo sha) (worktree-bytes repo path)
                                   path :stream stream))
                 index-map)))))
