;;;; bin/boot.lisp -- load cairn's command line (bin/cairn.lisp) and run it.
;;;;
;;;;   bin/cairn help                          on a Unix, with SBCL
;;;;   modus --script bin/boot.lisp help       with modus (whose reader has no #! line)
;;;;   bin\cairn.cmd help                      on Windows: modus, from a saved core
;;;;
;;;; Run from a core that already holds cairn (cairn.cmd's), this loads nothing.

(require :asdf)

(unless (find-package "CAIRN-CLI")
  ;; nothing has put these systems on ASDF's path: look beside this checkout
  (let* ((here (truename *load-truename*))
         (root (make-pathname :name nil :type nil :version nil :defaults here
                              :directory (butlast (pathname-directory here)))))
    (push root asdf:*central-registry*)
    (dolist (sib '("seal" "natrium" "cram" "conch"))
      (push (make-pathname :defaults root :directory (append (butlast (pathname-directory root)) (list sib)))
            asdf:*central-registry*))
    (handler-bind ((warning #'muffle-warning))
      (handler-case
          (let ((*standard-output* (make-broadcast-stream)))
            (asdf:load-system "cairn")
            (load (make-pathname :name "cairn" :type "lisp" :defaults here)))
        (error (e)
          (format *error-output* "~&cairn: cannot load: ~a~%cairn needs seal, natrium, cram and conch checked out beside it.~%" e)
          (sb-ext:exit :code 128 :abort t))))))

;; CAIRN_BUILD: only load (cairn.cmd saves a core next)
(unless (let ((b (uiop:getenv "CAIRN_BUILD"))) (and b (plusp (length b))))
  (uiop:quit (funcall (find-symbol "MAIN" "CAIRN-CLI"))))
