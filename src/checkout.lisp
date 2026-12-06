;;;; checkout.lisp — materialise a commit's tree into the working directory.
;;;;
;;;; Reading objects gets us the *content* of a commit; checkout puts it on
;;;; disk.  Walk the commit's tree writing every blob as a file (with its mode —
;;;; regular, executable, or symlink) and recursing into subtrees; then write
;;;; the .git/index (index.lisp) so `git status` on the result reports a clean
;;;; tree, no re-hashing needed.

(in-package #:cairn)

(defun write-worktree (repo tree-sha prefix entries &optional have)
  "Recursively write the tree named TREE-SHA into REPO's working directory.
   PREFIX is the repo-relative path so far; ENTRIES is an adjustable vector
   collecting the INDEX-ENTRY rows for each file written.  HAVE, if given, maps a
   path to the old index's entry: a file whose entry already names this blob and
   mode is left as it is and its entry kept, as git's checkout does -- so moving
   a working tree from one commit to the next writes only what changed."
  (multiple-value-bind (type content) (read-object repo tree-sha)
    (declare (ignore type))
    (dolist (e (parse-tree content))
      (let* ((mode (tree-entry-mode e))
             (name (tree-entry-name e))
             (relpath (if (string= prefix "") name (concatenate 'string prefix "/" name)))
             (old (and have (gethash relpath have))))
        (cond
          ((string= mode "40000")                        ; subtree
           (write-worktree repo (tree-entry-sha e) relpath entries have))
          ((string= mode "160000"))                      ; submodule: no gitlink checkout
          ((and old (string= (ie-sha old) (tree-entry-sha e))
                (eql (ie-mode old) (tree-mode->index-mode mode)))
           (vector-push-extend old entries))             ; unchanged since the old index
          ((string= mode "120000")                       ; symlink
           (multiple-value-bind (bt target) (read-object repo (tree-entry-sha e))
             (declare (ignore bt))
             (wt-make-symlink repo relpath (ascii target))
             (vector-push-extend (stat-index-entry repo relpath (tree-entry-sha e) mode) entries)))
          (t                                             ; regular / executable file
           (if (wtb-open-output (repo-wtb repo))
               (checkout-blob repo (tree-entry-sha e) relpath (string= mode "100755"))
               (multiple-value-bind (bt blob) (read-object repo (tree-entry-sha e))
                 (declare (ignore bt))
                 (wt-write-file repo relpath blob (string= mode "100755"))))
           (vector-push-extend (stat-index-entry repo relpath (tree-entry-sha e) mode) entries)))))))

(defun checkout-blob (repo sha relpath exec)
  "Write the blob SHA to RELPATH by streaming it from the pack into the file, so a blob of any
   size costs a few buffers (object-stream.lisp)."
  (let ((h (wt-open-output repo relpath exec)) (ok nil))
    (unwind-protect
         (progn (stream-object repo sha (lambda (type size)
                                          (declare (ignore type size))
                                          (lambda (buf start end) (wt-write-output h buf start end))))
                (setf ok t))
      (wt-close-output h :abort (not ok)))))

(defun checkout (repo &optional (commit (head-commit repo)))
  "Materialise COMMIT (default HEAD) into REPO's working directory and write the
   matching .git/index.  Files tracked by the old index but absent from COMMIT
   are removed, so a fast-forward leaves a clean tree; a file the old index
   already records with COMMIT's blob is not rewritten.  Returns the file count."
  (with-oid (repo)
  (let* ((tree (commit-tree (parse-commit (object-data repo commit))))
         (old (read-index repo))
         (have (let ((h (make-hash-table :test 'equal)))
                 (loop for e across old when (eql (ie-stage e) 0) do (setf (gethash (ie-path e) h) e))
                 h))
         (entries (make-array 64 :adjustable t :fill-pointer 0))
         (*real-dirs* (make-hash-table :test 'equal)))
    ;; Delete first, as git does: a file that becomes a directory, or a link a later path
    ;; would go through, has to be gone before anything is written where it was.
    (let ((new (tree-path-map repo tree)))
      (loop for e across old
            unless (gethash (ie-path e) new)
              do (wt-delete-file repo (ie-path e))))
    (write-worktree repo tree "" entries have)
    (write-index repo entries)
    (delete-scratch-files repo)
    (length entries))))
