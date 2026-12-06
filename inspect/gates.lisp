;;;; inspect/gates.lisp — cairn's hermetic gates, in one image: what bin/test runs.
;;;;
;;;; WHY A LIST AND NOT inspect/*.lisp.  This directory holds gates and DEMOS side by
;;;; side, and the difference between them is intent rather than anything a tool can see.
;;;; verify-objects.lisp wants an existing repository at /tmp/gitdelta; clone.lisp,
;;;; commit.lisp, fetch.lisp, serve.lisp and ssh.lisp reach the network or a running
;;;; server.  Those are programs somebody runs by hand against something they already
;;;; have, and wiring CI to them produces a red badge that means nothing.
;;;;
;;;; The gates below create their own scratch repositories under /tmp, check what cairn
;;;; did against real git, and signal an error on a failure.  Adding one here is the act
;;;; that says "this is a gate".  Each is still a script: by hand,
;;;;   $LISP --non-interactive --load inspect/sha256.lisp
;;;; and here each is LOADed into a package of its own, so their top-level DEFVARs start
;;;; fresh and their helpers (CHECK, SH, GIT) do not collide.

(defpackage #:cairn.test (:use #:cl) (:export #:run #:*gates*))
(in-package #:cairn.test)

(defparameter *gates* '("sha256" "status-diff" "worktree-paths" "cabinet-backend" "pagetree-backend" "fetch-http"))

(defun run-gate (name)
  "Load inspect/NAME.lisp in a fresh package.  T, or NIL after printing why it failed."
  (let ((pkg-name (format nil "CAIRN.GATE.~:@(~a~)" name)))
    (when (find-package pkg-name) (delete-package pkg-name))
    (format t "~&### ~a ###~%" name)
    (handler-case
        (let ((*package* (make-package pkg-name :use '(#:cl))))
          (handler-bind ((warning #'muffle-warning))
            (load (asdf:system-relative-pathname "cairn" (format nil "inspect/~a.lisp" name))))
          t)
      (error (e) (format t "~&  -> ~a FAILED: ~a~%" name e) nil))))

(defun run ()
  "Every gate, even after one fails; signals an error if any did."
  (let ((failed (remove-if #'run-gate *gates*)))
    (format t "~&===============================~%")
    (if failed
        (error "cairn: ~d gate(s) failed: ~{~a~^, ~}" (length failed) failed)
        (format t "cairn: all hermetic gates green~%"))
    t))
