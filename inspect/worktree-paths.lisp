;;;; worktree-paths.lisp — checkout writes only inside the working tree, as git's does.
;;;;
;;;;   $LISP --non-interactive --load inspect/worktree-paths.lisp
;;;;
;;;; A tree comes from somebody else's repository.  Each case below builds one with real git
;;;; (hand-made objects where git would refuse to make them), checks it out with cairn, and
;;;; checks that nothing was written outside the working tree or in .git -- and, where git
;;;; refuses the same tree, that git refuses it too.

(require :asdf)
(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system :cairn)))

(defvar *root* "/tmp/cairn-worktree-paths/")
(defvar *failures* 0)
(defvar *checks* 0)

(uiop:delete-directory-tree (uiop:ensure-directory-pathname *root*) :validate t :if-does-not-exist :ignore)
(ensure-directories-exist *root*)

(defun check (ok what)
  (incf *checks*)
  (format t "  ~:[FAIL~;ok  ~] ~a~%" ok what)
  (unless ok (incf *failures*)))

(defun dir (name) (format nil "~a~a/" *root* name))

(defun git (repo &rest args)
  "Run git in REPO; its output and whether it exited 0."
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" repo "-c" "user.name=t" "-c" "user.email=t@t" args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore err))
    (values (string-right-trim '(#\Newline) out) (zerop code))))

(defun git-input (repo input &rest args)
  "Run git in REPO with INPUT (octets) on stdin; its output."
  (let ((in (merge-pathnames "stdin.bin" *root*)))
    (with-open-file (s in :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence input s))
    (string-right-trim '(#\Newline)
                       (uiop:run-program (list* "git" "-C" repo args) :input in :output :string))))

(defun new-repo (name)
  (let ((r (dir name)))
    (ensure-directories-exist r)
    (git r "init" "-q")
    r))

(defun put (path text)
  (ensure-directories-exist path)
  (with-open-file (s path :direction :output :if-exists :supersede) (write-string text s)))

(defun octets (s) (map '(vector (unsigned-byte 8)) #'char-code s))

(defun hex-octets (hex)
  (let ((v (make-array (/ (length hex) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length v) v) (setf (aref v i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun raw-tree (repo entries)
  "Write a tree object git would refuse to build, from ENTRIES ((mode name sha) ...), as is."
  (let ((bytes (apply #'concatenate '(vector (unsigned-byte 8))
                      (loop for (mode name sha) in entries
                            collect (octets (format nil "~a ~a" mode name))
                            collect #(0)
                            collect (hex-octets sha)))))
    (git-input repo bytes "hash-object" "-t" "tree" "--literally" "-w" "--stdin")))

(defun crafted-commit (repo tree)
  (nth-value 0 (git repo "commit-tree" tree "-m" "crafted")))

(defun blob (repo text)
  (git-input repo (octets text) "hash-object" "-w" "--stdin"))

(defun refused-p (thunk)
  "True when THUNK signals UNSAFE-WORKTREE-PATH."
  (handler-case (progn (funcall thunk) nil)
    (cairn:unsafe-worktree-path () t)))

(defun exists-p (path) (or (probe-file path) (uiop:directory-exists-p path)))

(defun symlink-p (path)
  (let ((target (ignore-errors (uiop:run-program (list "readlink" (string-right-trim "/" path))
                                                 :output :string))))
    (and target (plusp (length target)))))

;;; 1. A symlink, then a directory of the same name: the link must not be written through.
(format t "~&[symlink then directory] d -> ../victim, then d/owned~%")
(let ((r (new-repo "sym/repo")) (victim (dir "sym/victim")))
  (ensure-directories-exist victim)
  (uiop:run-program (list "ln" "-s" "../victim" (format nil "~ad" r)))
  (git r "add" "d") (git r "commit" "-qm" "A") (git r "tag" "A")
  (git r "rm" "-q" "d") (put (format nil "~ad/owned" r) "x") (git r "add" "d")
  (git r "commit" "-qm" "B") (git r "tag" "B")
  (git r "checkout" "-q" "A")
  (let ((repo (cairn:open-repository r)))
    (cairn:checkout repo (git r "rev-parse" "B")))
  (check (not (exists-p (format nil "~aowned" victim))) "nothing written through the old link")
  (check (and (exists-p (format nil "~ad/owned" r)) (not (symlink-p (format nil "~ad" r))))
         "d is a real directory holding owned, as git checks it out")
  ;; and back: the directory goes, the link comes back
  (let ((repo (cairn:open-repository r)))
    (cairn:checkout repo (git r "rev-parse" "A")))
  (check (symlink-p (format nil "~ad" r)) "back at A, d is the link again"))

;;; 2. A symlink the tree doesn't know about, in the way of a path it writes.
(format t "~&[untracked symlink in the way] e -> ../victim2, tree has e/f~%")
(let ((r (new-repo "untracked/repo")) (victim (dir "untracked/victim2")))
  (ensure-directories-exist victim)
  (put (format nil "~akeep" r) "k") (git r "add" "keep") (git r "commit" "-qm" "A") (git r "tag" "A")
  (put (format nil "~ae/f" r) "x") (git r "add" "e") (git r "commit" "-qm" "B") (git r "tag" "B")
  (git r "checkout" "-q" "A")
  (uiop:delete-directory-tree (uiop:ensure-directory-pathname (format nil "~ae" r)) :validate t
                                                                                    :if-does-not-exist :ignore)
  (uiop:run-program (list "ln" "-s" "../victim2" (format nil "~ae" r)))
  (let ((repo (cairn:open-repository r)))
    (check (refused-p (lambda () (cairn:checkout repo (git r "rev-parse" "B"))))
           "cairn refuses to write e/f through the link"))
  (check (not (exists-p (format nil "~af" victim))) "nothing written outside")
  (check (not (nth-value 1 (git r "checkout" "-q" "B"))) "git refuses the same checkout"))

;;; 3. Names no tree may hold: each in a crafted commit, checked out fresh.
(dolist (case '((".." "a '..' component, which would write beside the repository")
                (".git" "a .git directory, which would write in the store")
                (".GIT" ".git in other letters")
                ("git~1" ".git's short name")
                (".git." ".git with a trailing dot")))
  (destructuring-bind (name what) case
    (format t "~&[crafted name ~s] ~a~%" name what)
    (let* ((r (new-repo (format nil "name-~a/repo" (substitute #\_ #\~ (substitute #\_ #\. name)))))
           (b (blob r "pwned"))
           (inner (raw-tree r (list (list "100644" "config" b))))
           (outer (raw-tree r (list (list "40000" name inner))))
           (c (crafted-commit r outer))
           (before (uiop:read-file-string (format nil "~a.git/config" r))))
      (let ((repo (cairn:open-repository r)))
        (check (refused-p (lambda () (cairn:checkout repo c))) "cairn refuses it"))
      (check (not (exists-p (format nil "~aconfig" (dir (format nil "name-~a" (substitute #\_ #\~ (substitute #\_ #\. name)))))))
             "nothing written beside the repository")
      (check (string= before (uiop:read-file-string (format nil "~a.git/config" r))) ".git/config untouched")
      (check (not (nth-value 1 (git r "checkout" "-q" c))) "git refuses it too"))))

;;; 4. A file where a directory was, and back.
(format t "~&[file <-> directory] x, then x/y~%")
(let ((r (new-repo "filedir/repo")))
  (put (format nil "~ax" r) "file") (git r "add" "x") (git r "commit" "-qm" "A") (git r "tag" "A")
  (git r "rm" "-q" "x") (put (format nil "~ax/y" r) "in dir") (git r "add" "x")
  (git r "commit" "-qm" "B") (git r "tag" "B")
  (git r "checkout" "-q" "A")
  (let ((repo (cairn:open-repository r)))
    (cairn:checkout repo (git r "rev-parse" "B"))
    (check (string= "in dir" (uiop:read-file-string (format nil "~ax/y" r))) "x became a directory")
    (cairn:checkout repo (git r "rev-parse" "A"))
    (check (string= "file" (uiop:read-file-string (format nil "~ax" r))) "and a file again")
    (check (string= "" (git r "status" "--porcelain")) "git status is clean after both")))

;;; 5. A link where a file is to be written is replaced, not written through.
(format t "~&[link at the leaf] f -> ../outside.txt, then a write of f~%")
(let* ((r (new-repo "leaf/repo")) (outside (format nil "~aoutside.txt" (dir "leaf"))))
  (put outside "precious")
  (uiop:run-program (list "ln" "-s" "../outside.txt" (format nil "~af" r)))
  (let ((repo (cairn:open-repository r)))
    (cairn::wt-write-file repo "f" (octets "new") nil))
  (check (string= "precious" (uiop:read-file-string outside)) "the file the link named is untouched")
  (check (and (not (symlink-p (format nil "~af" r)))
              (string= "new" (uiop:read-file-string (format nil "~af" r))))
         "f is a file holding the new content"))

;;; 6. Windows's rules, where the working tree has them.
(format t "~&[names Windows reads as something else]~%")
(dolist (case '(("CON" t) ("con.txt" t) ("aux.c" t) ("COM1" t) ("lpt9.log" t) ("COM0" nil)
                ("CONSOLE" nil) ("a:b" t) ("a\\b" t) ("trailing." t) ("trailing " t) ("ok.txt" nil)))
  (destructuring-bind (name bad) case
    (check (eq bad (and (cairn:unsafe-path-reason name :protect-ntfs t) t))
           (format nil "~s ~:[allowed~;refused~] on Windows" name bad))
    (check (null (cairn:unsafe-path-reason name))
           (format nil "~s allowed on a POSIX worktree, as git allows it" name))))

;;; 7. The portable backend (what Windows gets) applies those rules to a real write.
(format t "~&[portable backend] the working tree Windows gets~%")
(let* ((r (new-repo "portable/repo")) (repo (cairn:open-repository r)))
  (setf (cairn::repo-worktree repo) (cairn::make-portable-worktree-backend (pathname r)))
  (check (refused-p (lambda () (cairn::wt-write-file repo "sub/CON.txt" (octets "x") nil)))
         "a device name is refused")
  (check (refused-p (lambda () (cairn::wt-write-file repo "../beside" (octets "x") nil)))
         "'..' is refused")
  (cairn::wt-write-file repo "sub/ok.txt" (octets "fine") nil)
  (check (string= "fine" (uiop:read-file-string (format nil "~asub/ok.txt" r))) "an ordinary name is written")
  (cairn::wt-delete-file repo "sub/ok.txt")
  (check (not (uiop:directory-exists-p (format nil "~asub/" r))) "deleting the last file removes its directory"))

(format t "~&----------------------------------~%checks: ~d   failures: ~d   => ~:[FAIL~;PASS~]~%"
        *checks* *failures* (zerop *failures*))
(unless (zerop *failures*) (error "worktree-paths: ~d check(s) failed" *failures*))
