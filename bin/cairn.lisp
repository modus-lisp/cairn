;;;; bin/cairn.lisp -- cairn's command line: the everyday git commands, with git's names, flags
;;;; and exit codes (0 ok, 1 a refusal or a conflict, 128 fatal, 129 usage).  bin/cairn runs it.
;;;;
;;;; The library does the git; this file adds what a command line owes its user: finding the
;;;; repository, path arguments, .gitignore, revisions (HEAD~2, a1b2c3d, origin/main, v1:file), an
;;;; identity, and REFUSALS.  cairn:checkout, merge and push-http do what they are told; a command
;;;; must not.  So switch, merge and pull refuse to overwrite uncommitted work, push refuses
;;;; anything but a fast-forward, and a commit that concludes a merge records both parents.
;;;;
;;;; Not here: anything that rewrites or discards history (reset --hard, rebase, push --force),
;;;; submodules, hooks, autocrlf, an editor for messages, and names that are not ASCII.

(defpackage #:cairn-cli
  (:use #:cl)
  (:export #:main))

(in-package #:cairn-cli)

(defparameter *usage* "usage: cairn [-C <dir>] <command> [<args>]

start      init [<dir>]                      clone <url> [<dir>] [-i <key>]
work       add [-A|-u] [-f] [--chmod=(+|-)x] <path>...
           rm[--cached] [-r] [-f] <path>...
           restore [--staged] <path>...      reset [<path>...]   (unstage only)
look       status [-s]                       log [-n <n>] [--oneline] [<rev>]
           diff [--cached] [--name-only|--name-status] [<rev> [<rev>]] [-- <path>...]
           format-patch [-o <dir>] [--stdout] [--ignore-if-in-upstream] [<since> | <a>..<b> | --unpushed [<branch>]]
           show [<rev>|<rev>:<path>]         ls-files    ls-tree [-r] <rev>
           cat-file (-t|-s|-p) <object>      rev-parse <rev> | --show-toplevel
grow       commit [-a] -m <msg> [--amend [--no-edit]] [--allow-empty]
           branch [-a] [-d|-D] [<name> [<start>]]    tag [-d] [<name> [<rev>]]
           switch [-c] <branch>              checkout [-b] <branch> | <rev> | -- <path>...
           merge <rev> | merge --abort
share      remote [-v] | add <name> <url>    fetch    pull    push    [-i <key>]
setup      config <key> [<value>]            version    help

push over https uses CAIRN_USERNAME and CAIRN_TOKEN, or GH_TOKEN for github.com.")

(defvar *repo* nil)
(defvar *root* nil "The working tree's directory, with forward slashes and no trailing one.")
(defvar *cwd* nil "Where the command runs, in the same form.")

;;; ---- endings -----------------------------------------------------------------

(defun leave (code) (throw 'leave code))
(defun complain (prefix fmt args) (format *error-output* "~a~?~%" prefix fmt args))
(defun die (fmt &rest args) (complain "fatal: " fmt args) (leave 128))
(defun refuse (fmt &rest args) (complain "error: " fmt args) (leave 1))
(defun bad-usage (fmt &rest args) (complain "usage: " fmt args) (leave 129))

;;; ---- text --------------------------------------------------------------------
;;; cairn reads git's bytes as one character a byte.  UTF8 makes such a string readable.

(defun ascii-p (s) (every (lambda (c) (< (char-code c) 128)) s))

(defun utf8 (s)
  (if (or (ascii-p s) (some (lambda (c) (> (char-code c) 255)) s))
      s
      (handler-case (sb-ext:octets-to-string
                     (map '(simple-array (unsigned-byte 8) (*)) #'char-code s) :external-format :utf-8)
        (error () s))))

(defvar *raw* nil "True while writing a patch: git's bytes go out as they are, one character a byte.")

(defun out (fmt &rest args)
  (let ((s (apply #'format nil fmt args))) (write-string (if *raw* s (utf8 s)))))

(defun prefix-p (prefix s)
  (and (>= (length s) (length prefix)) (string= prefix s :end2 (length prefix))))
(defun suffix-p (suffix s)
  (and (>= (length s) (length suffix)) (string= suffix s :start2 (- (length s) (length suffix)))))
(defun after (prefix s) (subseq s (length prefix)))
(defun trim (s) (string-trim '(#\Space #\Tab #\Newline #\Return) s))
(defun lines (s) (mapcar (lambda (l) (string-right-trim '(#\Return) l)) (cairn::split-lines s)))
(defun split (s ch) (uiop:split-string s :separator (string ch)))
(defun join (parts sep) (format nil (concatenate 'string "~{~a~^" sep "~}") parts))
(defun short (sha) (subseq sha 0 (min 7 (length sha))))
(defun one-line (s) (subseq s 0 (or (position #\Newline s) (length s))))

;;; ---- arguments ---------------------------------------------------------------

(defun windows-p () (let ((h (uiop:getenv "SystemRoot"))) (and h (find #\\ h) t)))

(defun arguments ()
  ;; sbcl keeps "--script FILE" in its argv; modus, and kiln run, leave the program and its arguments
  (let* ((argv sb-ext:*posix-argv*) (script (and (equal (second argv) "--script") (cddr argv))))
    (if script (rest script) (rest argv))))

(defun parse-flags (args switches &optional valued)
  "(values POSITIONAL FLAGS): FLAGS an alist of (\"-x\" . T or its value).  SWITCHES stand alone,
   VALUED take an argument; -am is -a -m; -- ends the flags."
  (let ((positional '()) (flags '()) (dashes nil))
    (loop while args
          do (let* ((a (pop args)) (eq (and (prefix-p "--" a) (position #\= a))))
               (cond ((or dashes (string= a "-") (not (prefix-p "-" a))) (push a positional))
                     ((string= a "--") (setf dashes t) (push (cons "--" (length positional)) flags))
                     ((member a switches :test #'string=) (push (cons a t) flags))
                     ((member a valued :test #'string=)
                      (unless args (bad-usage "option ~a needs a value" a))
                      (push (cons a (pop args)) flags))
                     ((and eq (member (subseq a 0 eq) valued :test #'string=))
                      (push (cons (subseq a 0 eq) (subseq a (1+ eq))) flags))
                     ((and (not (prefix-p "--" a)) (> (length a) 2)
                           (member (subseq a 0 2) switches :test #'string=))
                      (push (concatenate 'string "-" (subseq a 2)) args)
                      (push (cons (subseq a 0 2) t) flags))
                     ((and (not (prefix-p "--" a)) (> (length a) 2)
                           (member (subseq a 0 2) valued :test #'string=))
                      (push (cons (subseq a 0 2) (subseq a 2)) flags))
                     (t (bad-usage "unknown option ~a" a)))))
    (values (nreverse positional) (nreverse flags))))

(defun flag (flags &rest names)
  (cdr (find-if (lambda (f) (member (car f) names :test #'string=)) flags)))

;;; ---- paths -------------------------------------------------------------------

(defun slashes (s) (if (windows-p) (substitute #\/ #\\ s) s))
(defun same-path-p (a b) (if (windows-p) (string-equal a b) (string= a b)))

(defun absolute-p (p)
  (or (prefix-p "/" p) (and (windows-p) (> (length p) 1) (char= (char p 1) #\:))))

(defun normal-path (p)
  "P made absolute (from *CWD*), without . and .. parts."
  (let* ((p (slashes p)) (full (if (absolute-p p) p (concatenate 'string *cwd* "/" p))) (parts '()))
    (dolist (x (split full #\/))
      (cond ((or (string= x "") (string= x ".")))
            ((string= x "..") (pop parts))
            (t (push x parts))))
    (concatenate 'string (if (prefix-p "/" full) "/" "") (join (reverse parts) "/"))))

(defun native-cwd () (string-right-trim "/" (slashes (namestring (uiop:getcwd)))))

(defun repo-path (arg)
  "The repository path ARG names: \"\" for the whole tree."
  (let* ((full (normal-path arg)) (n (length *root*)))
    (cond ((same-path-p full *root*) "")
          ((and (> (length full) n) (same-path-p (subseq full 0 n) *root*) (char= (char full n) #\/))
           (subseq full (1+ n)))
          (t (die "'~a' is outside the repository at '~a'" arg *root*)))))

(defun under-p (path spec)
  (or (string= spec "") (string= path spec) (prefix-p (concatenate 'string spec "/") path)))
(defun under-any-p (path specs) (or (null specs) (some (lambda (s) (under-p path s)) specs)))

(defun dir (p) (concatenate 'string p "/"))

(defun find-root (from)
  "The nearest directory at or above FROM with a .git; its second value is :FILE when that .git
   is a file (a submodule, or a worktree made by git worktree add), not a directory."
  (loop for p = from then (subseq p 0 slash)
        for slash = (position #\/ p :from-end t)
        do (let ((git (concatenate 'string p "/.git")))
             (cond ((probe-file (concatenate 'string git "/HEAD")) (return p))
                   ((and (probe-file git) (not (uiop:directory-exists-p (dir git))))
                    (return (values p :file)))))
        while slash))

(defun open-here ()
  (multiple-value-bind (root kind) (find-root *cwd*)
    ;; walking on past it would work on the enclosing repository: commit -a in a submodule
    ;; would commit to the superproject
    (when (eq kind :file)
      (die "'~a' is a submodule or a git worktree (its .git is a file); cairn cannot work in one yet"
           root)))
  (setf *root* (or (find-root *cwd*) (die "not a git repository (or any of the parent directories): .git"))
        *repo* (cairn:open-repository (dir *root*))
        cairn::*oid* (cairn::repo-format *repo*)))

;;; ---- configuration -----------------------------------------------------------

(defun config-lines (text)
  "(SECTION KEY VALUE) rows; SECTION is like remote \"origin\"."
  (let ((section "") (rows '()))
    (dolist (l (lines text) (nreverse rows))
      (let* ((l (trim l)) (eq (position #\= l)))
        (cond ((or (string= l "") (find (char l 0) "#;")))
              ((char= (char l 0) #\[) (setf section (trim (subseq l 1 (or (position #\] l) (length l))))))
              (eq (push (list section (string-downcase (trim (subseq l 0 eq)))
                              (string-trim "\"" (trim (subseq l (1+ eq))))) rows)))))))

(defun repo-config () (or (cairn::fs-read-string *repo* "config") ""))

(defun global-config ()
  (let* ((home (or (uiop:getenv "HOME") (uiop:getenv "USERPROFILE")))
         (p (and home (concatenate 'string (slashes home) "/.gitconfig"))))
    (or (and p (probe-file p) (cairn::slurp-string p)) "")))

(defun split-key (key)
  (let ((a (position #\. key)) (b (position #\. key :from-end t)))
    (unless (and a (plusp a) (< (1+ b) (length key))) (die "key does not contain a section: ~a" key))
    (values (if (= a b)
                (subseq key 0 a)
                (format nil "~a \"~a\"" (subseq key 0 a) (subseq key (1+ a) b)))
            (string-downcase (subseq key (1+ b))))))

(defun lookup (text section key)
  (third (find-if (lambda (r) (and (string-equal (first r) section) (string= (second r) key)))
                  (config-lines text) :from-end t)))

(defun config-get (key)
  (multiple-value-bind (section k) (split-key key)
    (or (and *repo* (lookup (repo-config) section k)) (lookup (global-config) section k))))

(defun config-set (key value)
  (when (find #\Newline value) (die "a value is one line"))
  (multiple-value-bind (section k) (split-key key)
    (let ((in nil) (done nil) (new (format nil "~c~a = ~a" #\Tab k value)) (result '())
          (old (lines (string-right-trim '(#\Newline #\Return) (repo-config)))))
      (dolist (l old)
        (let* ((tl (trim l)) (header (prefix-p "[" tl)) (eq (position #\= tl)))
          (when (and header in (not done)) (push new result) (setf done t))
          (when header
            (setf in (string-equal section (trim (subseq tl 1 (or (position #\] tl) (length tl)))))))
          (if (and in eq (not header) (string-equal k (trim (subseq tl 0 eq))))
              (unless done (push new result) (setf done t))
              (push l result))))
      (unless done
        (unless in (push (format nil "[~a]" section) result))
        (push new result))
      (cairn::fs-write-string *repo* "config" (format nil "~{~a~%~}" (reverse result))))))

(defun identity-line (role)
  "\"Name <email>\" for ROLE, \"AUTHOR\" or \"COMMITTER\".  Never made up."
  (let ((name (or (uiop:getenv (format nil "GIT_~a_NAME" role)) (config-get "user.name")))
        (email (or (uiop:getenv (format nil "GIT_~a_EMAIL" role)) (config-get "user.email"))))
    (unless (and name email (plusp (length name)) (plusp (length email)))
      (complain "" "Please tell me who you are:~%~%  cairn config user.name \"Your Name\"~%  cairn config user.email you@example.com~%" '())
      (die "no identity to commit with"))
    (remove #\Newline (format nil "~a <~a>" name email))))

(defun zone-seconds ()
  "Seconds east of UTC, here and now."
  (let ((f (and (find-package "MODUS-INT") (find-symbol "W32-UTC-OFFSET" "MODUS-INT"))))
    (or (and (windows-p) f (fboundp f) (ignore-errors (funcall f)))
        (multiple-value-bind (s m h d mo y dow dst zone) (get-decoded-time)
          (declare (ignore s m h d mo y dow))
          (round (* -3600 (- zone (if dst 1 0))))))))

(defun zone-text ()
  (let* ((z (zone-seconds)) (m (floor (abs z) 60)))
    (format nil "~a~2,'0d~2,'0d" (if (minusp z) "-" "+") (floor m 60) (mod m 60))))

;;; ---- revisions ---------------------------------------------------------------

(defun hex-p (s) (and (plusp (length s)) (every (lambda (c) (digit-char-p c 16)) s)))
(defun oid-p (s) (and s (= (length s) (cairn::oid-nhex)) (hex-p s)))

(defun ref-name-ok-p (name)
  (and (plusp (length name)) (ascii-p name)
       (notany (lambda (c) (or (< (char-code c) 33) (find c "~^:?*[\\") (= (char-code c) 127))) name)
       (not (search ".." name)) (not (search "@{" name)) (not (search "//" name))
       (not (prefix-p "-" name)) (not (prefix-p "/" name)) (not (suffix-p "/" name))
       (not (suffix-p "." name)) (string/= name "@")
       (every (lambda (x) (and (not (prefix-p "." x)) (not (suffix-p ".lock" x)))) (split name #\/))))

(defun ref-sha (ref) (let ((s (and (ref-name-ok-p ref) (cairn:resolve-ref *repo* ref)))) (and (oid-p s) s)))
(defun head () (ref-sha "HEAD"))

(defun abbreviated (prefix)
  "Every object id starting with PREFIX."
  (let ((found '()) (p (string-downcase prefix)) (w (cairn::oid-nbytes)))
    (dolist (f (cairn::fs-list-files *repo* (format nil "objects/~a/" (subseq p 0 2))))
      (let ((sha (concatenate 'string (subseq p 0 2) f)))
        (when (and (prefix-p p sha) (oid-p sha)) (pushnew sha found :test #'string=))))
    (dolist (pack (cairn::repo-loaded-packs *repo*) found)
      (let* ((idx (cairn::pack-idx pack)) (b (parse-integer p :end 2 :radix 16)))
        (loop for i from (if (zerop b) 0 (cairn::be32 idx (+ 8 (* 4 (1- b)))))
                below (cairn::be32 idx (+ 8 (* 4 b)))
              do (let ((sha (cairn::bytes->hex (subseq idx (+ 1032 (* i w)) (+ 1032 (* (1+ i) w))))))
                   (when (prefix-p p sha) (pushnew sha found :test #'string=))))))))

(defun base-rev (name)
  (cond ((string= name "@") (head))
        ((some #'ref-sha (list name (concatenate 'string "refs/" name)
                               (concatenate 'string "refs/tags/" name)
                               (concatenate 'string "refs/heads/" name)
                               (concatenate 'string "refs/remotes/" name))))
        ((oid-p name) (string-downcase name))
        ((and (hex-p name) (>= (length name) 4))
         (let ((found (abbreviated name)))
           (when (rest found) (die "short object id ~a is ambiguous" name))
           (first found)))))

(defun object-text (sha) (cairn::ascii (cairn:object-data *repo* sha)))

(defun peel (sha want)
  "SHA followed to a commit or a tree (WANT), or NIL."
  (loop
    (let ((type (cairn:object-type *repo* sha)))
      (cond ((eq type want) (return sha))
            ((eq type :tag) (setf sha (subseq (one-line (object-text sha)) 7)))
            ((and (eq type :commit) (eq want :tree)) (return (cairn:commit-tree (commit-at sha))))
            (t (return nil))))))

(defun commit-at (sha) (cairn:parse-commit (cairn:object-data *repo* sha)))

(defun rev (name &key (error t))
  "The object id NAME means, or a fatal error (NIL without :ERROR)."
  (flet ((unknown ()
           (if error
               (die "ambiguous argument '~a': unknown revision" name)
               (return-from rev nil))))
    (let* ((cut (or (position-if (lambda (c) (find c "~^")) name) (length name)))
           (sha (or (base-rev (subseq name 0 cut)) (unknown))) (i cut) (n (length name)))
      (loop while (< i n)
            do (let ((op (char name i)))
                 (incf i)
                 (if (and (char= op #\^) (< i n) (char= (char name i) #\{))
                     (let ((e (or (position #\} name :start i) (unknown))))
                       (setf sha (or (peel sha (if (string= (subseq name (1+ i) e) "tree") :tree :commit))
                                     (unknown))
                             i (1+ e)))
                     (let* ((e (or (position-if-not #'digit-char-p name :start i) n))
                            (k (if (= e i) 1 (parse-integer name :start i :end e))))
                       (setf i e)
                       (flet ((parent (nth)
                                (or (nth nth (cairn:commit-parents (commit-at (or (peel sha :commit) (unknown)))))
                                    (unknown))))
                         (if (char= op #\~)
                             (dotimes (x k) (setf sha (parent 0)))
                             (setf sha (if (zerop k) (or (peel sha :commit) (unknown)) (parent (1- k))))))))))
      sha)))

(defun commit-rev (name) (or (peel (rev name) :commit) (die "'~a' is not a commit" name)))

(defun tree-map (tree-sha)
  "path -> (mode . sha) of everything under TREE-SHA (NIL: empty)."
  (let ((h (make-hash-table :test 'equal)))
    (when tree-sha
      (dolist (e (cairn::flatten-tree *repo* tree-sha) h) (setf (gethash (car e) h) (cdr e))))
    h))

(defun commit-map (sha) (tree-map (and sha (cairn:commit-tree (commit-at sha)))))

(defun keys (h) (sort (loop for k being the hash-keys of h collect k) #'string<))

(defun current-branch ()
  "The checked-out branch's name, or NIL when HEAD is detached."
  (multiple-value-bind (kind ref) (cairn:head-ref *repo*)
    (and (eq kind :symbolic) (prefix-p "refs/heads/" ref) (after "refs/heads/" ref))))

;;; ---- .gitignore --------------------------------------------------------------

(defun glob-p (pat s &optional (i 0) (j 0))
  "Does the glob PAT match all of S?  * and ? stop at /, ** does not."
  (let ((n (length pat)) (m (length s)))
    (loop
      (when (>= i n) (return (= j m)))
      (let ((c (char pat i)))
        (cond
          ((and (char= c #\*) (< (1+ i) n) (char= (char pat (1+ i)) #\*))
           (let* ((e (or (position #\* pat :start i :test #'char/=) n))
                  (slash (and (< e n) (char= (char pat e) #\/))))
             ;; **/ also matches no directory at all
             (return (or (and slash (glob-p pat s (1+ e) j))
                         (loop for k from j to m thereis (glob-p pat s e k))))))
          ((char= c #\*)
           (return (loop for k from j to m
                         thereis (glob-p pat s (1+ i) k)
                         until (and (< k m) (char= (char s k) #\/)))))
          ((>= j m) (return nil))
          ((char= c #\?) (when (char= (char s j) #\/) (return nil)) (incf i) (incf j))
          ((and (char= c #\[) (position #\] pat :start (min n (+ i 2))))
           (let* ((e (position #\] pat :start (+ i 2))) (neg (find (char pat (1+ i)) "!^"))
                  (k (if neg (+ i 2) (1+ i))) (hit nil))
             (loop while (< k e)
                   do (if (and (< (+ k 2) e) (char= (char pat (1+ k)) #\-))
                          (progn (when (char<= (char pat k) (char s j) (char pat (+ k 2))) (setf hit t)) (incf k 3))
                          (progn (when (char= (char pat k) (char s j)) (setf hit t)) (incf k))))
             (when (or (char= (char s j) #\/) (if neg hit (not hit))) (return nil))
             (setf i (1+ e)) (incf j)))
          (t (when (and (char= c #\\) (< (1+ i) n)) (incf i) (setf c (char pat i)))
             (unless (char= c (char s j)) (return nil))
             (incf i) (incf j)))))))

(defun ignore-rule (line base)
  "(NEGATED DIRECTORY-ONLY ANCHORED PATTERN BASE), or NIL for a blank or a comment."
  (let* ((l (string-right-trim '(#\Space #\Tab #\Return) line)) (neg nil) (dir nil))
    (when (or (string= l "") (char= (char l 0) #\#)) (return-from ignore-rule nil))
    (when (char= (char l 0) #\!) (setf neg t l (subseq l 1)))
    (when (suffix-p "/" l) (setf dir t l (string-right-trim "/" l)))
    (unless (string= l "")
      (list neg dir (and (find #\/ l) t) (string-left-trim "/" l) base))))

(defun ignore-rules (files)
  "Every rule, the weakest first: .git/info/exclude, then each .gitignore from the root down."
  (flet ((rules (text base) (remove nil (mapcar (lambda (l) (ignore-rule l base)) (lines text)))))
    (append (rules (or (cairn::fs-read-string *repo* "info/exclude") "") "")
            (loop for f in (sort (remove-if-not (lambda (f) (or (string= f ".gitignore") (suffix-p "/.gitignore" f)))
                                                files)
                                 #'< :key (lambda (f) (count #\/ f)))
                  append (rules (cairn::ascii (cairn::wt-read-file *repo* f))
                                (subseq f 0 (- (length f) (length ".gitignore"))))))))

(defun rule-hits-p (rule path dir)
  (destructuring-bind (neg dir-only anchored pattern base) rule
    (declare (ignore neg))
    (and (or dir (not dir-only)) (prefix-p base path)
         (let ((rel (after base path)))
           (glob-p pattern (if anchored rel (subseq rel (1+ (or (position #\/ rel :from-end t) -1)))))))))

(defun ignored-p (path rules)
  "A file inside an ignored directory is ignored whatever else says so."
  (flet ((verdict (p dir)
           (let ((last (find-if (lambda (r) (rule-hits-p r p dir)) rules :from-end t)))
             (and last (not (first last))))))
    (or (loop for s = (position #\/ path) then (position #\/ path :start (1+ s))
              while s thereis (verdict (subseq path 0 s) t))
        (verdict path nil))))

;;; ---- status ------------------------------------------------------------------

(defstruct st staged unstaged untracked unmerged index files rules gitlinks)

(defun gitlink-p (mode) (equal mode "160000"))

(defun file-bytes (path)
  (if (eq (cairn::wts-type (cairn::wt-lstat *repo* path)) :symlink)
      (cairn::string->bytes (cairn::wt-read-symlink *repo* path))
      (cairn::wt-read-file *repo* path)))

(defun modified-p (path entry)
  "Does the file differ from its index ENTRY?  Same size and time is taken as the same, except an
   entry of size 0: SETTLE marks the ones too new for their time to prove anything that way."
  (let ((s (cairn::wt-lstat *repo* path)))
    (not (or (and (plusp (cairn::ie-size entry))
                  (= (logand (cairn::wts-size s) #xffffffff) (cairn::ie-size entry))
                  (= (logand (cairn::wts-mtime s) #xffffffff) (cairn::ie-mtime entry)))
             (string= (cairn:hash-object :blob (file-bytes path)) (cairn:ie-sha entry))))))

(defun there-p (path)
  (let ((s (cairn::wt-lstat *repo* path))) (and s (not (eq (cairn::wts-type s) :dir)))))

(defun read-status ()
  "HEAD, the index and the working tree, compared."
  (let* ((s (make-st)) (index (make-hash-table :test 'equal)) (head (commit-map (head)))
         (files (mapcar #'slashes (cairn::walk-worktree *repo*))) (rules (ignore-rules files)))
    (loop for e across (cairn:read-index *repo*)
          do (if (plusp (cairn::ie-stage e))
                 (pushnew (cairn:ie-path e) (st-unmerged s) :test #'string=)
                 (setf (gethash (cairn:ie-path e) index) e)))
    (flet ((unmerged (p) (member p (st-unmerged s) :test #'string=)))
      (dolist (p (keys index))
        (let* ((e (gethash p index)) (h (gethash p head)) (disk (utf8 p))
               (mode (cairn::index-mode->tree-mode (cairn:ie-mode e))))
          (cond ((null h) (push (cons p :added) (st-staged s)))
                ((or (string/= (cdr h) (cairn:ie-sha e)) (string/= (car h) mode))
                 (push (cons p :modified) (st-staged s))))
          (cond ((gitlink-p mode))
                ((not (there-p disk)) (push (cons p :deleted) (st-unstaged s)))
                ((modified-p disk e) (push (cons p :modified) (st-unstaged s))))))
      (dolist (p (keys head))
        (unless (or (gethash p index) (unmerged p))
          ;; cairn's checkout leaves submodules out of the index: not a deletion anyone asked for
          (if (gitlink-p (car (gethash p head)))
              (push p (st-gitlinks s))
              (push (cons p :deleted) (st-staged s)))))
      (let ((known (make-hash-table :test 'equal)))
        (maphash (lambda (p e) (declare (ignore e)) (setf (gethash (utf8 p) known) t)) index)
        (dolist (f files)
          (unless (or (gethash f known) (unmerged f) (ignored-p f rules)) (push f (st-untracked s))))))
    (setf (st-staged s) (sort (st-staged s) #'string< :key #'car)
          (st-unstaged s) (nreverse (st-unstaged s))
          (st-untracked s) (sort (st-untracked s) #'string<)
          (st-unmerged s) (sort (st-unmerged s) #'string<)
          (st-index s) index (st-files s) files (st-rules s) rules)
    s))

(defun letter (change) (ecase change (:added "A") (:modified "M") (:deleted "D")))

(defun cmd-status (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-s" "--short" "--porcelain" "--long"))
    (let ((s (read-status)) (specs (mapcar #'repo-path pos)))
      (flet ((mine (rows) (remove-if-not (lambda (r) (under-any-p (if (consp r) (car r) r) specs)) rows)))
        (let ((staged (mine (st-staged s))) (unstaged (mine (st-unstaged s)))
              (untracked (mine (st-untracked s))) (unmerged (mine (st-unmerged s))))
          (if (flag flags "-s" "--short" "--porcelain")
              (progn
                (dolist (p (sort (remove-duplicates (append (mapcar #'car staged) (mapcar #'car unstaged) unmerged)
                                                    :test #'string=)
                                 #'string<))
                  (let ((a (cdr (assoc p staged :test #'string=))) (b (cdr (assoc p unstaged :test #'string=))))
                    (if (member p unmerged :test #'string=)
                        (out "UU ~a~%" p)
                        (out "~a~a ~a~%" (if a (letter a) " ") (if b (letter b) " ") p))))
                (dolist (p untracked) (out "?? ~a~%" p)))
              (flet ((section (title rows)
                       (when rows
                         (out "~%~a:~%" title)
                         (dolist (r rows)
                           (if (consp r)
                               (out "  ~12a~a~%" (ecase (cdr r) (:added "new file:") (:modified "modified:")
                                                   (:deleted "deleted:"))
                                    (car r))
                               (out "  ~a~%" r))))))
                (out "~:[HEAD detached at ~a~;On branch ~:*~a~*~]~%" (current-branch) (and (head) (short (head))))
                (unless (head) (out "~%No commits yet~%"))
                (when (cairn::fs-exists-p *repo* "MERGE_HEAD")
                  (out "~%You are in the middle of a merge~:[; commit to conclude it~;; fix the conflicts, add, and commit~]
  (or \"cairn merge --abort\")~%" unmerged))
                (section "Changes to be committed" staged)
                (section "Unmerged paths" (mapcar (lambda (p) (format nil "both modified:  ~a" p)) unmerged))
                (section "Changes not staged for commit" unstaged)
                (section "Untracked files" untracked)
                (unless (or staged unmerged)
                  (out "~%~a~%" (cond (unstaged "no changes added to commit")
                                      (untracked "nothing added to commit but untracked files present")
                                      (t "nothing to commit, working tree clean")))))))))))

;;; ---- staging -----------------------------------------------------------------

(defun settle ()
  "Rewrite the index so that a file written within the last moments is compared by content next
   time (git's `racily clean'): a second edit in the same second changes neither size nor time."
  (let ((entries (cairn:read-index *repo*)) (now (cairn::unix-now)) (any nil))
    (loop for e across entries
          do (when (and (zerop (cairn::ie-stage e)) (plusp (cairn::ie-size e))
                        (>= (cairn::ie-mtime e) (- now 2)))
               (setf (cairn::ie-size e) 0 any t)))
    (when any (cairn:write-index *repo* entries))))

(defun need-ascii (path)
  (unless (ascii-p path) (die "'~a': file names that are not ASCII are not supported" path)))

(defun staged-entry (path old)
  "PATH's content written as a blob, and its index entry.  Without POSIX the disk knows no exec bit
   or symlink, so the OLD entry's mode stands."
  (let* ((s (cairn::wt-lstat *repo* path)) (sha (cairn:write-object *repo* :blob (file-bytes path))))
    (cairn::stat-index-entry
     *repo* path sha
     (cond ((eq (cairn::wts-type s) :symlink) "120000")
           ((and old (not (cairn::posix-worktree-p))) (cairn::index-mode->tree-mode (cairn:ie-mode old)))
           ((and (cairn::posix-worktree-p) (logtest (cairn::wts-mode s) #o111)) "100755")
           (t "100644")))))

(defun update-index (changes)
  "CHANGES: (path . entry), or (path) to take the path out.  A path's conflict stages go too."
  (let ((h (make-hash-table :test 'equal)))
    (dolist (c changes) (setf (gethash (car c) h) t))
    (cairn:write-index *repo*
                       (append (remove-if (lambda (e) (gethash (cairn:ie-path e) h))
                                          (coerce (cairn:read-index *repo*) 'list))
                               (remove nil (mapcar #'cdr changes))))
    (settle)))

(defun stage (s paths)
  "Make the index agree with the working tree at PATHS."
  (mapc #'need-ascii paths)
  (update-index (mapcar (lambda (p) (cons p (and (there-p p) (staged-entry p (gethash p (st-index s)))))) paths)))

(defun tracked (s) (append (keys (st-index s)) (st-unmerged s)))
(defun changed (s)
  (remove-duplicates (append (mapcar #'car (st-unstaged s)) (st-unmerged s)) :test #'string=))

(defun cmd-add (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-A" "--all" "-u" "--update" "-f" "--force" "-v") '("--chmod"))
    (unless (member (flag flags "--chmod") '(nil "+x" "-x") :test #'equal) (bad-usage "--chmod=(+x|-x)"))
    (let* ((all (flag flags "-A" "--all")) (update (flag flags "-u" "--update")) (force (flag flags "-f" "--force"))
           (s (read-status)) (specs (if pos (mapcar #'repo-path pos) (if (or all update) '("")))) (paths '()))
      (unless specs (complain "" "Nothing specified, nothing added." '()) (leave 0))
      (loop for spec in specs for arg in (or pos '("."))
            do (let* ((in (lambda (p) (under-p p spec)))
                      (known (remove-if-not in (tracked s)))
                      (new (unless update
                             (remove-if-not in (if force
                                                   (set-difference (st-files s) (tracked s) :test #'string=)
                                                   (st-untracked s))))))
                 (unless (or known new (string= spec ""))
                   (if (some in (st-files s))
                       (refuse "'~a' is ignored by a .gitignore file; use -f to add it anyway" arg)
                       (die "pathspec '~a' did not match any files" arg)))
                 (setf paths (append (remove-if-not in (changed s)) new paths))))
      (setf paths (sort (remove-duplicates paths :test #'string=) #'string<))
      (when paths (stage s paths))
      (when (flag flags "--chmod")      ; the exec bit, for a disk that has none
        (let ((index (cairn:read-index *repo*)))
          (loop for e across index
                do (when (and (member (cairn:ie-mode e) '(#o100644 #o100755)) (under-any-p (cairn:ie-path e) specs))
                     (setf (cairn:ie-mode e) (if (string= "+x" (flag flags "--chmod")) #o100755 #o100644))))
          (cairn:write-index *repo* index)))
      (when (flag flags "-v") (dolist (p paths) (out "add '~a'~%" p))))))

(defun cmd-rm (args)
  (multiple-value-bind (pos flags) (parse-flags args '("--cached" "-r" "-f" "--force" "-q"))
    (unless pos (bad-usage "cairn rm [--cached] [-r] [-f] <path>..."))
    (let* ((s (read-status)) (gone '()))
      (dolist (arg pos)
        (let* ((spec (repo-path arg)) (hits (remove-if-not (lambda (p) (under-p p spec)) (tracked s))))
          (unless hits (die "pathspec '~a' did not match any files" arg))
          (unless (or (flag flags "-r") (equal hits (list spec)))
            (die "not removing '~a' recursively without -r" arg))
          (setf gone (append hits gone))))
      (setf gone (sort (remove-duplicates gone :test #'string=) #'string<))
      (unless (flag flags "-f" "--force")
        (dolist (p gone)
          (when (or (eq :modified (cdr (assoc p (st-unstaged s) :test #'string=)))
                    (and (not (flag flags "--cached")) (assoc p (st-staged s) :test #'string=)))
            (refuse "'~a' has changes that would be lost; use -f to remove it, or --cached to keep the file" p))))
      (unless (flag flags "--cached")
        (dolist (p gone) (when (there-p p) (cairn::wt-delete-file *repo* p))))
      (update-index (mapcar #'list gone))
      (unless (flag flags "-q") (dolist (p gone) (out "rm '~a'~%" p))))))

(defun unstage (specs)
  "Index entries under SPECS back to HEAD's."
  (let* ((head (commit-map (head))) (s (read-status))
         (paths (remove-if-not (lambda (p) (under-any-p p specs))
                               (append (mapcar #'car (st-staged s)) (st-unmerged s)))))
    (update-index
     (mapcar (lambda (p)
               (let ((h (gethash p head)))
                 (cons p (and h (let ((e (cairn::stat-index-entry *repo* p (cdr h) (car h))))
                                  (setf (cairn::ie-size e) 0) ; compared by content: the file may differ
                                  e)))))
             paths))
    paths))

(defun specs-or-die (args what)
  (let ((known (append (keys (commit-map (head)))
                       (map 'list #'cairn:ie-path (cairn:read-index *repo*)))))
    (mapcar (lambda (a)
              (let ((spec (repo-path a)))
                (unless (some (lambda (p) (under-p p spec)) known)
                  (die "~a: pathspec '~a' did not match any tracked file" what a))
                spec))
            args)))

(defun restore-files (args)
  "Working-tree files back to what the index holds."
  (let ((specs (specs-or-die args "restore")) (s (read-status)) (n 0) (changes '()))
    (dolist (p (st-unmerged s))
      (when (under-any-p p specs) (refuse "path '~a' is unmerged" p)))
    (dolist (u (st-unstaged s))
      (when (under-any-p (car u) specs)
        (let* ((p (car u)) (e (gethash p (st-index s))) (mode (cairn::index-mode->tree-mode (cairn:ie-mode e))))
          (check-path p)
          (cairn::write-worktree-file *repo* p mode (cairn:ie-sha e))
          (push (cons p (cairn::stat-index-entry *repo* p (cairn:ie-sha e) mode)) changes)
          (incf n))))
    (when changes (update-index changes))
    n))

(defun cmd-restore (args)
  (multiple-value-bind (pos flags) (parse-flags args '("--staged" "-S" "--worktree" "-W"))
    (unless pos (bad-usage "cairn restore [--staged] <path>..."))
    (let ((staged (flag flags "--staged" "-S")))
      (when staged (unstage (specs-or-die pos "restore")))
      (when (or (not staged) (flag flags "--worktree" "-W")) (restore-files pos)))))

(defun cmd-reset (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-q" "--hard" "--soft" "--mixed"))
    (when (flag flags "--hard" "--soft")
      (die "reset only unstages here; it does not move branches or discard files"))
    (when (and pos (string= (first pos) "HEAD")) (pop pos))
    (let ((paths (unstage (and pos (specs-or-die pos "reset")))))
      (unless (or (flag flags "-q") (null paths))
        (out "Unstaged:~%~{  ~a~%~}" paths)))))

;;; ---- commit ------------------------------------------------------------------

(defun clean-message (m)
  (let ((ls (mapcar (lambda (l) (string-right-trim '(#\Space #\Tab) l)) (lines m))))
    (loop while (and ls (string= (first ls) "")) do (pop ls))
    (setf ls (reverse ls))
    (loop while (and ls (string= (first ls) "")) do (pop ls))
    (join (reverse ls) "
")))

(defun merge-message ()
  (let ((m (cairn::fs-read-string *repo* "MERGE_MSG")))
    (and m (join (remove-if (lambda (l) (prefix-p "#" l)) (lines m)) "
"))))

(defun write-commit (tree parents author committer message)
  (cairn:write-object
   *repo* :commit
   (sb-ext:string-to-octets
    (format nil "tree ~a~%~{parent ~a~%~}author ~a~%committer ~a~%~%~a~%" tree parents author committer message)
    :external-format :utf-8)))

(defun move-head (sha)
  (multiple-value-bind (kind ref) (cairn:head-ref *repo*)
    (if (eq kind :symbolic)
        (cairn:update-ref *repo* ref sha)
        (cairn::fs-write-string *repo* "HEAD" (format nil "~a~%" sha)))))

(defun cmd-commit (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-a" "--all" "--amend" "--no-edit" "--allow-empty" "-q" "--quiet")
                                                '("-m" "--message" "-F" "--file"))
    (when pos (bad-usage "cairn commit takes no paths; add them first"))
    (let* ((amend (flag flags "--amend")) (s (read-status)) (head (head))
           (merging (let ((m (cairn::fs-read-string *repo* "MERGE_HEAD"))) (and m (trim m))))
           (given (loop for (k . v) in flags
                        when (member k '("-m" "--message") :test #'string=) collect v
                        when (member k '("-F" "--file") :test #'string=)
                          collect (let ((f (normal-path v)))
                                    (if (probe-file f) (cairn::slurp-string f) (die "could not read '~a'" v)))))
           (old (and amend (commit-at (or head (die "you have nothing to amend"))))))
      (when (st-unmerged s)
        (unless (flag flags "-a" "--all") (refuse "committing is not possible: there are unmerged files"))
        (dolist (p (st-unmerged s))
          (when (and (there-p p) (search "<<<<<<< " (cairn::ascii (file-bytes p))))
            (refuse "'~a' still has conflict markers" p))))
      (when (st-gitlinks s)
        (die "this repository has submodules (~a), which cairn's index does not keep; committing would drop them"
             (first (st-gitlinks s))))
      (when (and amend merging) (die "you are in the middle of a merge: cannot amend"))
      (let* ((message (clean-message
                       (cond (given (join given "

"))
                             (amend (utf8 (cairn:commit-message old)))
                             (merging (or (merge-message) ""))
                             (t (bad-usage "cairn commit -m <message> (there is no editor)")))))
             (who (identity-line "COMMITTER"))
             (stamp (format nil "~d ~a" (cairn::unix-now) (zone-text)))
             (author (if amend
                         (utf8 (cairn:commit-author old))
                         (format nil "~a ~a" (identity-line "AUTHOR") stamp))))
        (when (string= message "") (refuse "aborting commit due to empty commit message"))
        (when (flag flags "-a" "--all") (stage s (changed s)))
        (let* ((parents (cond (amend (cairn:commit-parents old)) (merging (list head merging)) (head (list head))))
               (tree (cairn:write-tree *repo*)))
          (unless (or amend merging (flag flags "--allow-empty")
                      (string/= tree (if head
                                         (cairn:commit-tree (commit-at head))
                                         (cairn:hash-object :tree (cairn::string->bytes "")))))
            (out "~a~%" (cond ((st-unstaged s) "no changes added to commit (use \"cairn add\" or \"cairn commit -a\")")
                              ((st-untracked s) "nothing added to commit but untracked files present")
                              (t "nothing to commit, working tree clean")))
            (leave 1))
          (let ((sha (write-commit tree parents author (format nil "~a ~a" who stamp) message)))
            (move-head sha)
            (dolist (f '("MERGE_HEAD" "MERGE_MSG")) (cairn::fs-delete-file *repo* f))
            (unless (flag flags "-q" "--quiet")
              (out "[~a~:[~; (root-commit)~] ~a] ~a~%" (or (current-branch) "detached HEAD") (null parents)
                   (short sha) (one-line message)))))))))

;;; ---- diff --------------------------------------------------------------------

(defun binary-p (bytes) (and (position 0 bytes :end (min 8000 (length bytes))) t))

(defun diff-lines (bytes)
  "BYTES' lines.  A last line with no newline carries git's note of it, so it differs from one with."
  (let ((v (cairn::lines-of bytes)) (n (length bytes)))
    (when (and (plusp n) (/= 10 (aref bytes (1- n))))
      (setf (aref v (1- (length v)))
            (format nil "~a~%\\ No newline at end of file" (aref v (1- (length v))))))
    v))

(defun line-script (a b) "The edit script from A to B." (cairn::lcs-script a b))

(defun print-file-diff (path a b)
  "A and B: (mode sha bytes), or NIL for no file."
  (let ((a-bytes (if a (third a) #())) (b-bytes (if b (third b) #())))
    (out "diff --git a/~a b/~a~%" path path)
    (cond ((null a) (out "new file mode ~a~%" (first b)))
          ((null b) (out "deleted file mode ~a~%" (first a)))
          ((string/= (first a) (first b)) (out "old mode ~a~%new mode ~a~%" (first a) (first b))))
    (unless (and a b (string= (second a) (second b)))
      (let ((binary (or (binary-p a-bytes) (binary-p b-bytes))) (none (make-string (cairn::oid-nhex) :initial-element #\0)))
        ;; git applies a binary patch only with the whole object ids
        (flet ((id (side) (cond ((null side) (if (and binary *raw*) none "0000000"))
                                ((and binary *raw*) (second side))
                                (t (short (second side))))))
          (out "index ~a..~a~@[ ~a~]~%" (id a) (id b) (and a b (string= (first a) (first b)) (first a)))))
      (cond
        ((and *raw* (or (binary-p a-bytes) (binary-p b-bytes)))
         (out "GIT binary patch~%~a~%~a~%" (binary-literal b-bytes) (binary-literal a-bytes)))
        ((or (binary-p a-bytes) (binary-p b-bytes))
          (flet ((name (there prefix) (if there (concatenate 'string prefix path) "/dev/null")))
            (out "Binary files ~a and ~a differ~%" (name a "a/") (name b "b/"))))
        (t
          (let ((hunks (cairn::unified-hunks (line-script (diff-lines a-bytes) (diff-lines b-bytes)))))
            (when hunks
              (out "--- ~:[/dev/null~;a/~a~]~%" a path)
              (out "+++ ~:[/dev/null~;b/~a~]~%" b path))
            (flet ((range (start len) (if (= len 1) (format nil "~d" start) (format nil "~d,~d" start len))))
              (loop for (as al bs bl ls) in hunks
                    do (out "@@ -~a +~a @@~%" (range as al) (range bs bl))
                       (dolist (d ls)
                         (out "~a~a~%" (ecase (cairn::dl-op d) (:eq " ") (:del "-") (:add "+"))
                              (cairn::dl-text d)))))))))))

(defparameter +base85+ "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz!#$%&()*+-;<=>?@^_`{|}~")

(defun binary-literal (bytes)
  "BYTES as a `literal' hunk of a git binary patch: zlib, then 52 bytes a line in git's base 85,
   each line led by its length (A-Z for 1-26, a-z for 27-52)."
  (let ((z (cairn:zlib-compress bytes)))
    (with-output-to-string (s)
      (format s "literal ~d~%" (length bytes))
      (loop for start from 0 below (length z) by 52
            do (let ((n (min 52 (- (length z) start))))
                 (write-char (if (<= n 26) (code-char (+ 64 n)) (code-char (+ 96 (- n 26)))) s)
                 (loop for i from start below (+ start n) by 4
                       do (let ((v 0) (digits (make-string 5)))
                            (dotimes (k 4) (setf v (+ (* v 256) (if (< (+ i k) (+ start n)) (aref z (+ i k)) 0))))
                            (loop for k from 4 downto 0
                                  do (setf (char digits k) (char +base85+ (mod v 85)) v (floor v 85)))
                            (write-string digits s)))
                 (terpri s))))))

(defun blob-side (entry)
  (and entry (list (car entry) (cdr entry)
                   (if (gitlink-p (car entry))
                       (cairn::string->bytes (format nil "Subproject commit ~a~%" (cdr entry)))
                       (cairn:object-data *repo* (cdr entry))))))

(defun index-map (index)
  (let ((h (make-hash-table :test 'equal)))
    (maphash (lambda (p e) (setf (gethash p h) (cons (cairn::index-mode->tree-mode (cairn:ie-mode e)) (cairn:ie-sha e))))
             index)
    h))

(defun worktree-map (s)
  "What the tracked files hold on disk: unchanged ones as the index has them, the rest hashed."
  (let ((h (index-map (st-index s))))
    (loop for (p . change) in (st-unstaged s)
          do (if (eq change :deleted)
                 (remhash p h)
                 (setf (gethash p h) (cons (car (gethash p h))
                                           (cairn:hash-object :blob (file-bytes (utf8 p)))))))
    h))

(defun print-diff (a b specs style &optional disk)
  "The differences from map A to map B; B's content comes from the files when DISK."
  (dolist (p (sort (remove-duplicates (append (keys a) (keys b)) :test #'string=) #'string<))
    (let ((x (gethash p a)) (y (gethash p b)))
      (when (and (not (equal x y)) (under-any-p p specs))
        (case style
          (:name-only (out "~a~%" p))
          (:name-status (out "~a~c~a~%" (cond ((null x) "A") ((null y) "D") (t "M")) #\Tab p))
          (t (print-file-diff p (blob-side x)
                              (if (and y disk) (list (car y) (cdr y) (file-bytes (utf8 p))) (blob-side y)))))))))

(defun cmd-diff (args)
  (multiple-value-bind (pos flags) (parse-flags args '("--cached" "--staged" "--name-only" "--name-status"))
    (let* ((cut (flag flags "--")) (revs '()) (paths '())
           (style (cond ((flag flags "--name-only") :name-only) ((flag flags "--name-status") :name-status)))
           (cached (flag flags "--cached" "--staged")))
      (if cut
          (setf revs (subseq pos 0 cut) paths (subseq pos cut))
          (loop while (and pos (rev (let* ((p (first pos)) (d (search ".." p))) (if d (subseq p 0 d) p)) :error nil))
                do (push (pop pos) revs)
                finally (setf revs (nreverse revs) paths pos)))
      (let ((d (and revs (search ".." (first revs)))))
        (when (and d (null (rest revs)))
          (when (search "..." (first revs)) (die "a...b is not supported; use a..b"))
          (setf revs (list (subseq (first revs) 0 d)
                           (let ((e (subseq (first revs) (+ d 2)))) (if (string= e "") "HEAD" e))))))
      (when (> (length revs) 2) (bad-usage "cairn diff takes at most two revisions"))
      (let ((specs (mapcar #'repo-path paths)))
        (unless cut
          (dolist (p paths)
            (unless (or (probe-file (normal-path p)) (uiop:directory-exists-p (dir (normal-path p))))
              (die "ambiguous argument '~a': neither a revision nor a path (use -- before paths)" p))))
        (if (= 2 (length revs))
            (print-diff (commit-map (commit-rev (first revs))) (commit-map (commit-rev (second revs))) specs style)
            (let ((s (read-status)))
              (dolist (p (st-unmerged s)) (when (under-any-p p specs) (out "* Unmerged path ~a~%" p)))
              (cond (cached (print-diff (commit-map (if revs (commit-rev (first revs)) (head)))
                                        (index-map (st-index s)) specs style))
                    (revs (print-diff (commit-map (commit-rev (first revs))) (worktree-map s) specs style t))
                    (t (print-diff (index-map (st-index s)) (worktree-map s) specs style t)))))))))

;;; ---- log, show ---------------------------------------------------------------

(defun signature (line)
  "(values WHO SECONDS ZONE) of an author or committer line."
  (let* ((b (position #\Space line :from-end t)) (a (and b (position #\Space line :from-end t :end b))))
    (values (subseq line 0 (or a 0)) (or (ignore-errors (parse-integer line :start (1+ a) :end b)) 0)
            (if b (subseq line (1+ b)) "+0000"))))

(defun date-text (seconds zone)
  (let* ((z (or (ignore-errors (parse-integer zone)) 0))
         (off (* (signum z) (+ (* 3600 (floor (abs z) 100)) (* 60 (mod (abs z) 100))))))
    (multiple-value-bind (s m h d mo y dow) (decode-universal-time (+ seconds off 2208988800) 0)
      (format nil "~a ~a ~d ~2,'0d:~2,'0d:~2,'0d ~d ~a"
              (nth dow '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
              (nth (1- mo) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
              d h m s y zone))))

(defun print-commit (sha c)
  (multiple-value-bind (who when zone) (signature (cairn:commit-author c))
    (out "commit ~a~%~@[Merge: ~{~a~^ ~}~%~]Author: ~a~%Date:   ~a~%~%" sha
         (and (rest (cairn:commit-parents c)) (mapcar #'short (cairn:commit-parents c)))
         who (date-text when zone))
    (dolist (l (lines (string-right-trim '(#\Newline) (cairn:commit-message c)))) (out "~:[    ~a~;~*~]~%" (string= l "") l))))

(defun walk-history (start fn)
  "FN on (sha commit) for START and its ancestors, the newest committed first, until it returns NIL."
  (let ((seen (make-hash-table :test 'equal)) (queue '()))
    (flet ((enqueue (sha)
             (unless (gethash sha seen)
               (setf (gethash sha seen) t)
               (let ((c (commit-at sha)))
                 (setf queue (merge 'list queue
                                    (list (list (nth-value 1 (signature (cairn:commit-committer c))) sha c))
                                    #'> :key #'first))))))
      (enqueue start)
      (loop while queue
            do (destructuring-bind (when sha c) (pop queue)
                 (declare (ignore when))
                 (unless (funcall fn sha c) (return))
                 (mapc #'enqueue (cairn:commit-parents c)))))))

(defun cmd-log (args)
  ;; -5 is -n 5
  (setf args (mapcan (lambda (a) (if (and (> (length a) 1) (char= (char a 0) #\-) (every #'digit-char-p (subseq a 1)))
                                     (list "-n" (subseq a 1))
                                     (list a)))
                     args))
  (multiple-value-bind (pos flags) (parse-flags args '("--oneline") '("-n" "--max-count"))
    (when (or (rest pos) (flag flags "--")) (die "log takes one revision; limiting it to paths is not supported"))
    (let* ((n (flag flags "-n" "--max-count"))
           (left (if n (or (parse-integer n :junk-allowed t) (bad-usage "-n needs a number")) -1)) (first t)
           (start (if pos (commit-rev (first pos))
                      (or (head) (die "your current branch does not have any commits yet")))))
      (unless (eql left 0)
        (walk-history start
                      (lambda (sha c)
                        (if (flag flags "--oneline")
                            (out "~a ~a~%" (short sha) (cairn:commit-summary c))
                            (progn (unless first (out "~%")) (print-commit sha c)))
                        (setf first nil)
                        (/= 0 (decf left))))))))

(defun print-blob (bytes)
  (let ((text (cairn::ascii bytes)))
    (when (or (binary-p bytes) (and (not (ascii-p text)) (string= text (utf8 text))))
      (die "that is binary, and cairn prints text only"))
    (out "~a" text)))

(defun print-object-at (sha)
  (let ((data (cairn:object-data *repo* sha)))
    (ecase (cairn:object-type *repo* sha)
      (:blob (print-blob data))
      ((:commit :tag) (out "~a" (cairn::ascii data)))
      (:tree (dolist (e (cairn:parse-tree data)) (print-entry e (cairn:tree-entry-name e)))))))

(defun print-entry (e path)
  (let ((mode (cairn:tree-entry-mode e)))
    (out "~6,,,'0@a ~a ~a~c~a~%" mode
         (cond ((string= mode "40000") "tree") ((gitlink-p mode) "commit") (t "blob"))
         (cairn:tree-entry-sha e) #\Tab path)))

(defun object-at (name)
  "NAME as an object id: a revision, or <rev>:<path>."
  (let ((colon (position #\: name)))
    (if (null colon)
        (rev name)
        (let ((sha (or (peel (rev (subseq name 0 colon)) :tree) (die "'~a' has no tree" name))))
          (dolist (part (remove "" (split (subseq name (1+ colon)) #\/) :test #'string=) sha)
            (let ((e (and (eq :tree (cairn:object-type *repo* sha))
                          (find part (cairn:parse-tree (cairn:object-data *repo* sha))
                                :key #'cairn:tree-entry-name :test #'string=))))
              (setf sha (if e (cairn:tree-entry-sha e)
                            (die "path '~a' does not exist in '~a'" (subseq name (1+ colon))
                                 (subseq name 0 colon))))))))))

(defun cmd-show (args)
  (multiple-value-bind (pos flags) (parse-flags args '("--name-only" "--name-status"))
    (dolist (name (or pos '("HEAD")))
      (let* ((sha (if (and (string= name "HEAD") (null (head)))
                      (die "your current branch does not have any commits yet")
                      (object-at name)))
             (commit (and (member (cairn:object-type *repo* sha) '(:commit :tag)) (peel sha :commit))))
        (if (null commit)
            (print-object-at sha)
            (let ((c (commit-at commit)))
              (print-commit commit c)
              (if (rest (cairn:commit-parents c))
                  nil                   ; a merge: the header only
                  (progn (out "~%")
                         (print-diff (commit-map (first (cairn:commit-parents c))) (commit-map commit) nil
                                     (cond ((flag flags "--name-only") :name-only)
                                           ((flag flags "--name-status") :name-status)))))))))))

(defun cmd-ls-files (args)
  (let ((specs (mapcar #'repo-path (parse-flags args '("-c" "--cached")))))
    (dolist (p (remove-duplicates (map 'list #'cairn:ie-path (cairn:read-index *repo*)) :test #'string=))
      (when (under-any-p p specs) (out "~a~%" p)))))

(defun cmd-ls-tree (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-r" "--name-only"))
    (unless (= 1 (length pos)) (bad-usage "cairn ls-tree [-r] [--name-only] <rev>"))
    (labels ((walk (sha prefix)
               (dolist (e (cairn:parse-tree (cairn:object-data *repo* sha)))
                 (let ((path (concatenate 'string prefix (cairn:tree-entry-name e))))
                   (cond ((and (flag flags "-r") (string= "40000" (cairn:tree-entry-mode e)))
                          (walk (cairn:tree-entry-sha e) (dir path)))
                         ((flag flags "--name-only") (out "~a~%" path))
                         (t (print-entry e path)))))))
      (walk (or (peel (object-at (first pos)) :tree) (die "not a tree: ~a" (first pos))) ""))))

(defun cmd-cat-file (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-t" "-s" "-p"))
    (unless (and (= 1 (length pos)) flags) (bad-usage "cairn cat-file (-t|-s|-p) <object>"))
    (let ((sha (object-at (first pos))))
      (cond ((flag flags "-t") (out "~(~a~)~%" (cairn:object-type *repo* sha)))
            ((flag flags "-s") (out "~d~%" (length (cairn:object-data *repo* sha))))
            (t (print-object-at sha))))))

(defun cmd-rev-parse (args)
  (multiple-value-bind (pos flags) (parse-flags args '("--show-toplevel" "--abbrev-ref" "--short" "--verify"))
    (when (flag flags "--show-toplevel") (out "~a~%" *root*))
    (dolist (p pos)
      (cond ((and (flag flags "--abbrev-ref") (string= p "HEAD")) (out "~a~%" (or (current-branch) "HEAD")))
            (t (out "~a~%" (let ((sha (object-at p))) (if (flag flags "--short") (short sha) sha))))))))

;;; ---- branches and tags -------------------------------------------------------

(defun refs-under (prefix)
  (sort (loop for (name . sha) in (cairn:list-refs *repo*)
              when (and (prefix-p prefix (slashes name)) (oid-p sha)) collect (cons (after prefix (slashes name)) sha))
        #'string< :key #'car))

(defun delete-ref (ref)
  "REF gone, loose and packed."
  (cairn::fs-delete-file *repo* ref)
  (let ((text (cairn::fs-read-string *repo* "packed-refs")))
    (when text
      (let ((kept '()) (drop nil))
        (dolist (l (lines text))
          (cond ((suffix-p (concatenate 'string " " ref) l) (setf drop t))
                ((and drop (prefix-p "^" l)))
                (t (setf drop nil) (push l kept))))
        (cairn::fs-write-string *repo* "packed-refs" (join (reverse kept) "
"))))))

(defun new-ref-name (prefix name what)
  (unless (ref-name-ok-p name) (die "'~a' is not a valid ~a name" name what))
  (let ((ref (concatenate 'string prefix name)))
    (when (ref-sha ref) (die "a ~a named '~a' already exists" what name))
    (dolist (r (refs-under prefix))
      (when (or (prefix-p (dir (car r)) name) (prefix-p (dir name) (car r)))
        (die "'~a' exists; cannot create '~a'" (car r) name)))
    ref))

(defun cmd-branch (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-a" "--all" "-r" "-d" "--delete" "-D" "-v" "--show-current" "--list"))
    (cond
      ((flag flags "--show-current") (when (current-branch) (out "~a~%" (current-branch))))
      ((flag flags "-d" "--delete" "-D")
       (unless pos (bad-usage "cairn branch -d <name>..."))
       (dolist (name pos)
         (let* ((ref (concatenate 'string "refs/heads/" name)) (sha (or (ref-sha ref) (refuse "branch '~a' not found" name))))
           (when (equal name (current-branch)) (refuse "cannot delete the branch '~a' you are on" name))
           (unless (or (flag flags "-D") (and (head) (cairn::ancestor-p *repo* sha (head) 1000000)))
             (refuse "branch '~a' is not fully merged; -D deletes it anyway" name))
           (delete-ref ref)
           (out "Deleted branch ~a (was ~a).~%" name (short sha)))))
      (pos
       (when (> (length pos) 2) (bad-usage "cairn branch <name> [<start>]"))
       (let ((sha (if (second pos) (commit-rev (second pos)) (or (head) (die "there is no commit to branch from yet")))))
         (cairn:update-ref *repo* (new-ref-name "refs/heads/" (first pos) "branch") sha)))
      (t
       (flet ((show (name sha current)
                (out "~:[  ~;* ~]~a~@[ ~a~]~%" current name
                     (and (flag flags "-v") (format nil "~a ~a" (short sha) (cairn:commit-summary (commit-at sha)))))))
         (unless (flag flags "-r")
           (unless (current-branch) (when (head) (show (format nil "(HEAD detached at ~a)" (short (head))) (head) t)))
           (dolist (b (refs-under "refs/heads/")) (show (car b) (cdr b) (equal (car b) (current-branch)))))
         (when (flag flags "-a" "--all" "-r")
           (dolist (b (refs-under "refs/remotes/"))
             (show (if (flag flags "-r") (car b) (concatenate 'string "remotes/" (car b))) (cdr b) nil))))))))

(defun cmd-tag (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-d" "--delete" "-l" "--list"))
    (cond ((flag flags "-d" "--delete")
           (dolist (name pos)
             (let ((ref (concatenate 'string "refs/tags/" name)))
               (unless (ref-sha ref) (refuse "tag '~a' not found" name))
               (out "Deleted tag '~a' (was ~a)~%" name (short (ref-sha ref)))
               (delete-ref ref))))
          (pos (cairn:update-ref *repo* (new-ref-name "refs/tags/" (first pos) "tag")
                                 (if (second pos) (rev (second pos)) (or (head) (die "there is no commit to tag yet")))))
          (t (dolist (r (refs-under "refs/tags/")) (out "~a~%" (car r)))))))

;;; ---- moving the working tree -------------------------------------------------

(defun check-path (path)
  "Refuse a path from a tree that would land outside the working tree, in .git, or under another
   name.  Trees come from other people's repositories."
  (unless (ascii-p path) (die "'~a': file names that are not ASCII are not supported" (utf8 path)))
  ;; the library refuses these at the write too (cairn:unsafe-worktree-path); asking first
  ;; refuses the whole move before any of it happens
  (let ((why (cairn:unsafe-path-reason path :protect-ntfs (windows-p))))
    (when why (die "refusing to check out '~a': ~a" path why))))

(defun check-tree (sha) (mapc #'check-path (keys (commit-map sha))))

(defun require-clean (what sha)
  "Refuse WHAT unless moving to the commit SHA would lose nothing."
  (let ((s (read-status)) (target (commit-map sha)))
    (when (or (st-unmerged s) (cairn::fs-exists-p *repo* "MERGE_HEAD"))
      (refuse "you have an unfinished merge; commit it, or cairn merge --abort"))
    (let ((dirty (sort (remove-duplicates (mapcar #'car (append (st-staged s) (st-unstaged s))) :test #'string=)
                       #'string<)))
      (when dirty
        (refuse "you have uncommitted changes, which ~a could overwrite:~%~{  ~a~%~}Commit them first." what dirty)))
    (let ((blocked (remove-if-not (lambda (f) (and (gethash f target) (not (gethash f (st-index s))))) (st-files s))))
      (when blocked
        (refuse "~a would overwrite untracked files:~%~{  ~a~%~}Move or remove them first." what blocked)))
    (check-tree sha)
    s))

(defun move-to (sha)
  (unless (equal sha (head)) (cairn:checkout *repo* sha) (settle)))

(defun switch-branch (name)
  (let ((sha (ref-sha (concatenate 'string "refs/heads/" name))))
    (when (equal name (current-branch)) (complain "" "Already on '~a'" (list name)) (leave 0))
    (unless (equal sha (head)) (require-clean "switching" sha))
    (move-to sha)
    (cairn::fs-write-string *repo* "HEAD" (format nil "ref: refs/heads/~a~%" name))
    (complain "" "Switched to branch '~a'" (list name))))

(defun create-and-switch (name start)
  (let* ((ref (new-ref-name "refs/heads/" name "branch")) (sha (if start (commit-rev start) (head))))
    (when sha
      (unless (equal sha (head)) (require-clean "switching" sha))
      (move-to sha)
      (cairn:update-ref *repo* ref sha))
    (cairn::fs-write-string *repo* "HEAD" (format nil "ref: ~a~%" ref))
    (complain "" "Switched to a new branch '~a'" (list name))))

(defun detach (name)
  (let ((sha (commit-rev name)))
    (unless (equal sha (head)) (require-clean "switching" sha))
    (move-to sha)
    (cairn::fs-write-string *repo* "HEAD" (format nil "~a~%" sha))
    (complain "" "HEAD is now at ~a ~a" (list (short sha) (cairn:commit-summary (commit-at sha))))))

(defun switch-to (name detach-ok)
  (cond ((ref-sha (concatenate 'string "refs/heads/" name)) (switch-branch name))
        ((ref-sha (concatenate 'string "refs/remotes/origin/" name))
         (create-and-switch name (concatenate 'string "refs/remotes/origin/" name)))
        ((and detach-ok (rev name :error nil)) (detach name))
        (t (die "invalid reference: ~a" name))))

(defun cmd-switch (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-c" "--create" "-d" "--detach"))
    (unless (<= 1 (length pos) 2) (bad-usage "cairn switch [-c] <branch> [<start>]"))
    (cond ((flag flags "-c" "--create") (create-and-switch (first pos) (second pos)))
          ((second pos) (bad-usage "cairn switch <branch>"))
          ((flag flags "-d" "--detach") (detach (first pos)))
          (t (switch-to (first pos) nil)))))

(defun cmd-checkout (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-b" "--detach"))
    (let ((cut (flag flags "--")))
      (cond ((and cut (plusp cut)) (die "checkout <rev> -- <path> is not supported; use cairn show <rev>:<path>"))
            (cut (unless pos (bad-usage "cairn checkout -- <path>...")) (restore-files pos))
            ((null pos) (bad-usage "cairn checkout [-b] <branch> | <rev> | -- <path>..."))
            ((flag flags "-b") (create-and-switch (first pos) (second pos)))
            ((rest pos) (bad-usage "cairn checkout <branch>; use -- before paths"))
            ((flag flags "--detach") (detach (first pos)))
            (t (switch-to (first pos) t))))))

;;; ---- merge -------------------------------------------------------------------

(defun merge-commit (sha label message)
  "Merge the commit SHA into the current branch."
  (let ((head (head)) (branch (or (current-branch) (die "HEAD is detached; switch to a branch to merge into"))))
    (when (null head)                   ; an unborn branch takes it as it is
      (require-clean "this" sha)
      (cairn:checkout *repo* sha) (settle)
      (cairn:update-ref *repo* (concatenate 'string "refs/heads/" branch) sha)
      (out "Fast-forward to ~a~%" (short sha))
      (return-from merge-commit nil))
    (when (or (string= sha head) (cairn::ancestor-p *repo* sha head 1000000))
      (out "Already up to date.~%")
      (return-from merge-commit nil))
    (let* ((s (require-clean "merging" sha)) (ff (cairn::ancestor-p *repo* head sha 1000000)))
      (when ff
        (cairn:checkout *repo* sha) (settle)
        (cairn:update-ref *repo* (concatenate 'string "refs/heads/" branch) sha)
        (out "Updating ~a..~a~%Fast-forward~%" (short head) (short sha))
        (return-from merge-commit nil))
      (dolist (m (list (commit-map head) (commit-map sha)))
        (maphash (lambda (p e) (when (gitlink-p (car e)) (die "cannot merge: '~a' is a submodule" p))) m))
      (unless (cairn:merge-base *repo* head sha) (die "refusing to merge unrelated histories"))
      (let ((result (let ((*standard-output* (make-broadcast-stream)))
                      (cairn:merge *repo* sha :message message :theirs-label label
                                              :author (identity-line "AUTHOR") :committer (identity-line "COMMITTER")))))
        (settle)
        (cond ((eq result :conflicts)
               ;; the library leaves behind files that the other side deleted
               (let ((kept (make-hash-table :test 'equal)) (bad '()))
                 (loop for e across (cairn:read-index *repo*)
                       do (setf (gethash (cairn:ie-path e) kept) t)
                          (when (plusp (cairn::ie-stage e)) (pushnew (cairn:ie-path e) bad :test #'string=)))
                 (dolist (p (keys (st-index s)))
                   (unless (gethash p kept) (when (there-p p) (cairn::wt-delete-file *repo* p))))
                 (cairn::fs-write-string *repo* "MERGE_MSG" (format nil "~a~%" message))
                 (dolist (p (sort bad #'string<)) (out "CONFLICT: merge conflict in ~a~%" p)))
               (out "Automatic merge failed; fix conflicts, add them, and commit the result.~%")
               (leave 1))
              (t (out "Merge made: ~a~%" (short (head)))))))))

(defun cmd-merge (args)
  (multiple-value-bind (pos flags) (parse-flags args '("--abort") '("-m"))
    (cond ((flag flags "--abort")
           (unless (cairn::fs-exists-p *repo* "MERGE_HEAD") (die "there is no merge to abort"))
           (check-tree (head))
           (cairn:checkout *repo* (head))
           (dolist (f '("MERGE_HEAD" "MERGE_MSG")) (cairn::fs-delete-file *repo* f))
           (settle))
          ((/= 1 (length pos)) (bad-usage "cairn merge <rev> | merge --abort"))
          (t (merge-commit (commit-rev (first pos)) (first pos)
                           (or (flag flags "-m")
                               (format nil "Merge ~:[commit~;branch~] '~a'"
                                       (ref-sha (concatenate 'string "refs/heads/" (first pos))) (first pos))))))))

;;; ---- remotes -----------------------------------------------------------------

(defun remotes ()
  (remove-duplicates
   (loop for (section key value) in (config-lines (repo-config))
         when (and (prefix-p "remote \"" section) (string= key "url"))
           collect (cons (string-trim "\"" (after "remote " section)) value))
   :key #'car :test #'string= :from-end t))

(defun cmd-remote (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-v"))
    (cond ((null pos)
           (dolist (r (remotes))
             (if (flag flags "-v")
                 (out "~a~c~a (fetch)~%~:*~:*~:*~a~c~a (push)~%" (car r) #\Tab (cdr r))
                 (out "~a~%" (car r)))))
          ((and (string= (first pos) "add") (= 3 (length pos)))
           (destructuring-bind (name url) (rest pos)
             (unless (and (ref-name-ok-p name) (not (find #\. name)) (not (find #\" name)))
               (die "'~a' is not a valid remote name" name))
             (when (assoc name (remotes) :test #'string=) (refuse "remote ~a already exists" name))
             (config-set (format nil "remote.~a.url" name) url)
             (config-set (format nil "remote.~a.fetch" name) (format nil "+refs/heads/*:refs/remotes/~a/*" name))))
          ((and (string= (first pos) "get-url") (= 2 (length pos)))
           (out "~a~%" (or (cdr (assoc (second pos) (remotes) :test #'string=)) (refuse "no such remote '~a'" (second pos)))))
          (t (bad-usage "cairn remote [-v] | add <name> <url> | get-url <name>")))))

(defun origin-url (pos)
  (when (and (first pos) (string/= (first pos) "origin"))
    (die "only the remote 'origin' is supported here, not '~a'" (first pos)))
  (or (cdr (assoc "origin" (remotes) :test #'string=)) (die "no remote named 'origin'; cairn remote add origin <url>")))

(defun ssh-key (flags)
  (or (flag flags "-i" "--identity")
      (let ((home (or (uiop:getenv "HOME") (uiop:getenv "USERPROFILE"))))
        (and home (concatenate 'string (slashes home) "/.ssh/id_ed25519")))))

(defun check-url (url)
  (unless (or (prefix-p "https://" url) (prefix-p "http://" url) (cairn::ssh-url-p url))
    (die "'~a' is not an https or ssh address (local paths are not supported)" url)))

(defun fetch-origin (pos flags)
  (let ((url (origin-url pos)))
    (check-url url)
    (cairn:fetch *repo* :url url :identity (and (cairn::ssh-url-p url) (ssh-key flags)))))

(defun cmd-fetch (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-q") '("-i" "--identity"))
    (when (rest pos) (bad-usage "cairn fetch [origin]"))
    (fetch-origin pos flags)))

(defun cmd-pull (args)
  (multiple-value-bind (pos flags) (parse-flags args '("--ff-only" "-q") '("-i" "--identity"))
    (when (cddr pos) (bad-usage "cairn pull [origin [<branch>]]"))
    (let ((branch (or (second pos) (current-branch) (die "HEAD is detached; switch to a branch to pull"))))
      (fetch-origin pos flags)
      (let ((sha (or (ref-sha (concatenate 'string "refs/remotes/origin/" branch))
                     (die "origin has no branch '~a'" branch))))
        (when (and (flag flags "--ff-only") (head)
                   (not (cairn::ancestor-p *repo* (head) sha 1000000))
                   (not (cairn::ancestor-p *repo* sha (head) 1000000)))
          (die "not possible to fast-forward"))
        (merge-commit sha (concatenate 'string "origin/" branch)
                      (format nil "Merge branch '~a' of ~a" branch (origin-url nil)))))))

(defun https-host (url)
  (let* ((s (after "https://" url)) (e (or (position-if (lambda (c) (find c "/?#")) s) (length s)))
         (at (position #\@ s :end e :from-end t)))
    (string-downcase (subseq s (if at (1+ at) 0) e))))

(defun credentials (url)
  "(values USERNAME TOKEN).  A token goes over https only, and GitHub's to github.com only."
  (let ((user (uiop:getenv "CAIRN_USERNAME")) (token (uiop:getenv "CAIRN_TOKEN"))
        (gh (or (uiop:getenv "GH_TOKEN") (uiop:getenv "GITHUB_TOKEN"))))
    (cond ((not (prefix-p "https://" url)) (die "push needs https or ssh"))
          (token (values (or user "git") token))
          ((and gh (string= (https-host url) "github.com")) (values (or user "x-access-token") gh))
          (t (die "no credentials: set CAIRN_USERNAME and CAIRN_TOKEN (or GH_TOKEN for github.com)")))))

(defun remote-tip (url ref key user token)
  "Where REF is on the remote now, or NIL."
  (cdr (assoc ref
              (if key
                  (multiple-value-bind (conn chan) (cairn::ssh-git-channel (cairn:parse-ssh-url url) "git-upload-pack" key)
                    (unwind-protect (values (cairn::read-ref-advert chan))
                      (ignore-errors (funcall (find-symbol "CHAN-CLOSE" "CONCH") chan))
                      (ignore-errors (funcall (find-symbol "DISCONNECT" "CONCH") conn))))
                  (values (cairn:discover-refs (cairn::smart-http-base url) :service "git-receive-pack"
                                                                            :auth (cairn::auth-header user token))))
              :test #'string=)))

(defun cmd-push (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-u" "--set-upstream" "-q" "-f" "--force") '("-i" "--identity"))
    (when (flag flags "-f" "--force") (die "cairn does not force a push"))
    (let* ((url (origin-url pos)) (branch (or (current-branch) (die "HEAD is detached; switch to a branch to push")))
           (ref (concatenate 'string "refs/heads/" branch)) (new (or (head) (die "there is nothing to push yet")))
           (key (and (cairn::ssh-url-p url) (ssh-key flags))))
      (when (or (cddr pos) (and (second pos) (string/= (second pos) branch)))
        (die "only the current branch, '~a', can be pushed" branch))
      (check-url url)
      (multiple-value-bind (user token) (if key nil (credentials url))
        (let ((old (remote-tip url ref key user token)))
          (cond ((equal old new) (out "Everything up-to-date~%"))
                ((and old (not (and (cairn::have-object-p *repo* old) (cairn::ancestor-p *repo* old new 1000000))))
                 (refuse "rejected: origin's '~a' has commits you do not have (non-fast-forward); pull first" branch))
                (t (handler-case
                       ;; the library checks again, against the value it sends: the remote
                       ;; may have moved since REMOTE-TIP read it
                       (if key
                           (cairn:push-ssh *repo* url :identity key)
                           (cairn:push-http *repo* url :username user :token token))
                     (cairn:push-rejected (e) (refuse "~a" e)))
                   (cairn:update-ref *repo* (concatenate 'string "refs/remotes/origin/" branch) new))))))))

;;; ---- starting ----------------------------------------------------------------

(defun make-directory (path) (ensure-directories-exist (dir path)) path)

(defun cmd-init (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-q") '("-b" "--initial-branch"))
    (let* ((root (normal-path (or (first pos) "."))) (git (concatenate 'string root "/.git"))
           (branch (or (flag flags "-b" "--initial-branch") "master")))
      (unless (ref-name-ok-p branch) (die "'~a' is not a valid branch name" branch))
      (when (probe-file (concatenate 'string git "/HEAD"))
        (out "~a is already a git repository~%" root) (leave 0))
      (dolist (d '("" "/objects" "/refs" "/refs/heads" "/refs/tags")) (make-directory (concatenate 'string git d)))
      (let ((repo (cairn:make-repository-on-backend (cairn:make-host-backend (uiop:ensure-directory-pathname (dir git))))))
        (cairn:init-repository repo :bare nil :head (concatenate 'string "refs/heads/" branch))
        (unless (cairn::posix-worktree-p)
          (let ((*repo* repo)) (config-set "core.filemode" "false") (config-set "core.symlinks" "false"))))
      (unless (flag flags "-q") (out "Initialized empty Git repository in ~a/~%" git)))))

(defun url-directory (url)
  (let* ((u (string-right-trim "/" url)) (cut (position-if (lambda (c) (find c "/:")) u :from-end t))
         (name (subseq u (if cut (1+ cut) 0))))
    (if (suffix-p ".git" name) (subseq name 0 (- (length name) 4)) name)))

(defun adopt-clone (url)
  "cairn's clone makes every remote branch a local one; keep the checked-out branch, and make the
   rest what git makes them: remote-tracking refs."
  (let ((branch (current-branch)))
    (dolist (r (refs-under "refs/heads/"))
      (cairn:update-ref *repo* (concatenate 'string "refs/remotes/origin/" (car r)) (cdr r))
      (unless (equal (car r) branch) (delete-ref (concatenate 'string "refs/heads/" (car r)))))
    (config-set "remote.origin.url" url)
    (config-set "remote.origin.fetch" "+refs/heads/*:refs/remotes/origin/*")
    (when (and branch (not (find #\" branch)))
      (config-set (format nil "branch.~a.remote" branch) "origin")
      (config-set (format nil "branch.~a.merge" branch) (concatenate 'string "refs/heads/" branch)))))

(defun cmd-clone (args)
  (multiple-value-bind (pos flags) (parse-flags args '("-q" "-n" "--no-checkout") '("-i" "--identity"))
    (unless (<= 1 (length pos) 2) (bad-usage "cairn clone <url> [<dir>] [-i <key>]"))
    (let* ((url (first pos)) (name (or (second pos) (url-directory url))) (root (normal-path name)))
      (check-url url)
      (when (member name '("" "." "..") :test #'string=) (bad-usage "cairn clone <url> <dir>"))
      (when (or (probe-file root)
                (and (uiop:directory-exists-p (dir root))
                     (or (uiop:directory-files (dir root)) (uiop:subdirectories (dir root)))))
        (die "destination path '~a' already exists and is not an empty directory" name))
      (out "Cloning into '~a'...~%" name)
      (setf *repo* (if (cairn::ssh-url-p url)
                       (cairn:clone-ssh url (dir root) :identity (ssh-key flags) :checkout nil)
                       (cairn:clone url (dir root) :checkout nil))
            *root* root)
      (adopt-clone url)
      (cond ((null (head)) (complain "warning: " "you appear to have cloned an empty repository" '()))
            ((flag flags "-n" "--no-checkout"))
            (t (check-tree (head))
               (out "checked out ~d files~%" (cairn:checkout *repo* (head)))
               (settle))))))

(defun cmd-config (args)
  (multiple-value-bind (pos flags) (parse-flags args '("--get" "--list" "-l" "--local"))
    (cond ((flag flags "--list" "-l")
           (dolist (r (append (config-lines (global-config)) (config-lines (repo-config))))
             (out "~a.~a=~a~%" (remove #\" (substitute #\. #\Space (first r))) (second r) (third r))))
          ((and (= 1 (length pos))) (out "~a~%" (or (config-get (first pos)) (leave 1))))
          ((= 2 (length pos)) (config-set (first pos) (second pos)))
          (t (bad-usage "cairn config <key> [<value>] | --list")))))

;;; ---- format-patch ------------------------------------------------------------
;;; A commit as git format-patch writes it: an mbox message that `git am' applies, with the author,
;;; the date and the message kept, and binary files as git binary patches.

(defun commit-date (sha) (nth-value 1 (signature (cairn:commit-committer (commit-at sha)))))
(defun author-date (sha) (nth-value 1 (signature (cairn:commit-author (commit-at sha)))))

(defun only-in (include exclude &optional since)
  "The commits reachable from INCLUDE (shas) and from none of EXCLUDE, newest first.  Both sides are
   walked together by commit date, so the shared history is not walked to its root.  With SINCE
   (unix seconds), none committed before it: the walk stops there."
  (let ((mark (make-hash-table :test 'equal)) (queue '()) (found '()))
    (labels ((enqueue (sha side)
               (let ((was (gethash sha mark)))
                 (unless (or (eq was :out) (eq was side))
                   (setf (gethash sha mark) side)
                   (setf queue (merge 'list queue (list (list (commit-date sha) sha side)) #'> :key #'first)))))
             (live-p () (some (lambda (q) (eq (third q) :in)) queue)))
      (dolist (s exclude) (enqueue s :out))
      (dolist (s include) (enqueue s :in))
      (loop while (and (live-p) (not (and since (< (first (first queue)) since))))
            do (destructuring-bind (when sha side) (pop queue)
                 (declare (ignore when))
                 (when (eq side (gethash sha mark))       ; not since marked :out
                   (when (eq side :in) (push sha found))
                   (dolist (p (cairn:commit-parents (commit-at sha))) (enqueue p side)))))
      ;; a clock that ran backwards can mark one :out after it was taken
      (nreverse (remove-if (lambda (sha) (eq (gethash sha mark) :out)) found)))))

(defun rfc-date (seconds zone)
  (let* ((z (or (ignore-errors (parse-integer zone)) 0))
         (off (* (signum z) (+ (* 3600 (floor (abs z) 100)) (* 60 (mod (abs z) 100))))))
    (multiple-value-bind (s m h d mo y dow) (decode-universal-time (+ seconds off 2208988800) 0)
      (format nil "~a, ~d ~a ~d ~2,'0d:~2,'0d:~2,'0d ~a"
              (nth dow '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")) d
              (nth (1- mo) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
              y h m s zone))))

(defun header-text (s)
  "S for a mail header: as it is when it is ASCII, else an RFC 2047 word of its UTF-8 bytes."
  (if (ascii-p s)
      s
      (with-output-to-string (o)
        (write-string "=?UTF-8?q?" o)
        (loop for c across s
              do (let ((b (char-code c)))
                   (cond ((and (< b 128) (or (alphanumericp c) (find c "!*+-/"))) (write-char c o))
                         ((= b 32) (write-char #\_ o))
                         (t (format o "=~2,'0X" b)))))
        (write-string "?=" o))))

(defun message-parts (message)
  "(values SUBJECT BODY): the first paragraph on one line, as git takes it, and the rest."
  (let* ((ls (lines (string-right-trim '(#\Newline) message)))
         (end (or (position "" ls :test #'string=) (length ls))))
    (values (join (mapcar #'trim (subseq ls 0 end)) " ")
            (join (subseq ls (min (length ls) (1+ end))) (string #\Newline)))))

(defun patch-name (n subject)
  (let* ((slug (with-output-to-string (o)
                 (let ((dash nil))
                   (loop for c across subject
                         do (if (or (and (< (char-code c) 128) (alphanumericp c)) (find c "._"))
                                (progn (when dash (write-char #\- o)) (write-char c o) (setf dash nil))
                                (setf dash t))))))
         (slug (string-trim "-." (subseq slug 0 (min 52 (length slug))))))
    (format nil "~4,'0d-~a.patch" n (if (string= slug "") "patch" slug))))

(defun write-patch (sha n total)
  "The patch for commit SHA, the Nth of TOTAL, as a string of bytes (one character a byte)."
  (let* ((c (commit-at sha)) (*raw* t))
    (multiple-value-bind (who when zone) (signature (cairn:commit-author c))
      (multiple-value-bind (subject body) (message-parts (cairn:commit-message c))
        (let* ((diff (with-output-to-string (*standard-output*)
                       (print-diff (commit-map (first (cairn:commit-parents c))) (commit-map sha) nil nil)))
               (lt (position #\< who))
               (name (trim (subseq who 0 (or lt (length who)))))
               (eight (not (every (lambda (ch) (< (char-code ch) 128)) (concatenate 'string who subject body diff)))))
          (with-output-to-string (*standard-output*)
            (out "From ~a Mon Sep 17 00:00:00 2001~%" sha)
            (out "From: ~a~@[ ~a~]~%" (header-text name) (and lt (subseq who lt)))
            (out "Date: ~a~%" (rfc-date when zone))
            (out "Subject: [PATCH~:[~*~; ~a~]] ~a~%" (> total 1) (format nil "~d/~d" n total) (header-text subject))
            (when eight
              (out "MIME-Version: 1.0~%Content-Type: text/plain; charset=UTF-8~%Content-Transfer-Encoding: 8bit~%"))
            (out "~%~:[~a~%~%~;~*~]---~%~%~a-- ~%cairn ~a~%~%" (string= body "") body diff
                 (or (ignore-errors (asdf:component-version (asdf:find-system "cairn"))) "0.0.1"))))))))

(defun write-stdout-bytes (text)
  "TEXT, a character a byte, to stdout as those bytes.  *STANDARD-OUTPUT* encodes characters
   as UTF-8, so a patch byte that is not UTF-8 (a Latin-1 file, a GIT binary patch is ASCII)
   would come out as two."
  (finish-output *standard-output*)
  (let ((s (sb-sys:make-fd-stream 1 :output t :element-type '(unsigned-byte 8) :buffering :full)))
    (write-sequence (cairn::string->bytes text) s)
    (finish-output s)))

(defun write-bytes-to (path text)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence (cairn::string->bytes text) s)))

(defun remote-tips () (mapcar #'cdr (refs-under "refs/remotes/")))

(defun patch-id (sha)
  "What a commit changes, as git's patch-id sees it: its diff without index lines, hunk positions
   or whitespace -- the same after a rebase moved it.  NIL for a merge."
  (let ((c (commit-at sha)))
    (unless (rest (cairn:commit-parents c))
      (let ((text (with-output-to-string (*standard-output*)
                    (let ((*raw* t))
                      (print-diff (commit-map (first (cairn:commit-parents c))) (commit-map sha) nil nil)))))
        (with-output-to-string (o)
          (dolist (l (lines text))
            (unless (or (prefix-p "index " l) (prefix-p "@@ " l))
              (loop for ch across l unless (member ch '(#\Space #\Tab #\Return)) do (write-char ch o))
              (write-char #\Newline o))))))))

(defun drop-upstream (commits upstream)
  "COMMITS less those one of UPSTREAM (shas) is a copy of; how many went; and the commits kept
   that only look like one.  A copy has the same patch-id, git's test: a rebase, a cherry-pick or
   git am changes the hashes and leaves what the commit changes.  They also keep the author line,
   to the second, so only upstream commits with a kept one's author are diffed.  The same author
   and subject with a different change is kept: that is what commit --amend after a push makes,
   and leaving it out would drop the fix without a word."
  (if (or (null commits) (null upstream))
      (values commits 0 '())
      (let ((by-author (make-hash-table :test 'equal)) (look-alikes '()))
        (flet ((author (sha) (cairn:commit-author (commit-at sha)))
               (subject (sha) (values (message-parts (cairn:commit-message (commit-at sha))))))
          (dolist (c commits) (setf (gethash (author c) by-author) '()))
          (dolist (u upstream)
            (multiple-value-bind (copies there) (gethash (author u) by-author)
              (when there (setf (gethash (author u) by-author) (cons u copies)))))
          (let ((kept (remove-if (lambda (sha)
                                   (let ((copies (gethash (author sha) by-author)))
                                     (or (and copies
                                              (let ((id (patch-id sha)))
                                                (member id copies :key #'patch-id :test #'equal)))
                                         (progn
                                           (when (member (subject sha) copies :key #'subject :test #'string=)
                                             (push sha look-alikes))
                                           nil))))
                                 commits)))
            (values kept (- (length commits) (length kept)) (nreverse look-alikes)))))))

(defun cmd-format-patch (args)
  (multiple-value-bind (pos flags)
      (parse-flags args '("--stdout" "--unpushed" "--ignore-if-in-upstream" "-q" "--quiet") '("-o" "--output-directory"))
    (when (rest pos)
      (bad-usage "format-patch [-o <dir>] [--stdout] [--ignore-if-in-upstream] [<since> | <a>..<b> | --unpushed [<branch>]]"))
    (let* ((spec (first pos)) (dots (and spec (search ".." spec)))
           (unpushed (or (flag flags "--unpushed") (null spec)))
           ;; TIP: the commits to send are on it; BASE: what the other side already has
           (tip (cond (unpushed (if spec (commit-rev spec) (or (head) (die "no commits yet"))))
                      (dots (commit-rev (let ((e (subseq spec (+ dots 2)))) (if (string= e "") "HEAD" e))))
                      (t (or (head) (die "no commits yet")))))
           (base (cond (unpushed
                        ;; with nothing to compare with, every commit would look unpushed
                        (or (remote-tips) (die "no remote-tracking branches to compare with; cairn fetch first")))
                       (dots (list (commit-rev (subseq spec 0 dots))))
                       (t (list (commit-rev spec)))))
           ;; as git: a merge has no patch of its own
           (commits (reverse (remove-if (lambda (sha) (rest (cairn:commit-parents (commit-at sha))))
                                        (only-in (list tip) base))))
           (commits
             ;; a commit the other side has under another id -- a branch rebased upstream -- is not
             ;; unpushed work; --unpushed always looks
             (if (and commits (or unpushed (flag flags "--ignore-if-in-upstream")))
                 (multiple-value-bind (kept gone look-alikes)
                     ;; a copy upstream was committed after the original was written: no older
                     (drop-upstream commits (only-in base (list tip)
                                                     (reduce #'min (mapcar #'author-date commits))))
                   (unless (flag flags "-q" "--quiet")
                     (when (plusp gone)
                       (format *error-output* "~d commit~:p already upstream, left out~%" gone))
                     (dolist (sha look-alikes)
                       (format *error-output* "~a ~a: upstream has a commit by the same author with ~
                                               this subject and a different change (amended?); kept~%"
                               (short sha) (utf8 (values (message-parts (cairn:commit-message (commit-at sha))))))))
                   kept)
                 commits))
           (outdir (flag flags "-o" "--output-directory"))
           (total (length commits)))
      (when (and outdir (flag flags "--stdout")) (bad-usage "--stdout and -o do not go together"))
      (loop for sha in commits for n from 1
            do (let ((text (write-patch sha n total)))
                 (if (flag flags "--stdout")
                     (write-stdout-bytes text)
                     (multiple-value-bind (subject) (message-parts (cairn:commit-message (commit-at sha)))
                       (let* ((name (patch-name n subject))
                              (shown (if outdir (concatenate 'string (string-right-trim "/\\" outdir) "/" name) name))
                              (path (normal-path shown)))
                         (ensure-directories-exist path)
                         (write-bytes-to path text)
                         (unless (flag flags "-q" "--quiet") (out "~a~%" shown))))))))))

;;; ---- main --------------------------------------------------------------------
(defparameter *commands*
  '(("add" cmd-add) ("branch" cmd-branch) ("cat-file" cmd-cat-file) ("checkout" cmd-checkout)
    ("commit" cmd-commit) ("config" cmd-config) ("diff" cmd-diff) ("fetch" cmd-fetch) ("format-patch" cmd-format-patch) ("log" cmd-log)
    ("ls-files" cmd-ls-files) ("ls-tree" cmd-ls-tree) ("merge" cmd-merge) ("pull" cmd-pull)
    ("push" cmd-push) ("remote" cmd-remote) ("reset" cmd-reset) ("restore" cmd-restore)
    ("rev-parse" cmd-rev-parse) ("rm" cmd-rm) ("show" cmd-show) ("status" cmd-status)
    ("switch" cmd-switch) ("tag" cmd-tag) ("clone" cmd-clone t) ("init" cmd-init t)))

(defun dispatch (args)
  (loop while (and args (string= (first args) "-C"))
        do (pop args)
           (setf *cwd* (normal-path (or (pop args) (bad-usage "-C needs a directory"))))
           (unless (uiop:directory-exists-p (dir *cwd*)) (die "cannot change to '~a'" *cwd*)))
  (let* ((name (pop args)) (command (assoc name *commands* :test #'equal)))
    (cond ((or (null name) (member name '("help" "--help" "-h") :test #'string=))
           (out "~a~%" *usage*) (leave (if name 0 1)))
          ((member name '("version" "--version") :test #'string=)
           (out "cairn version ~a~%" (or (ignore-errors (asdf:component-version (asdf:find-system "cairn"))) "0.0.1")))
          ((null command) (complain "cairn: " "'~a' is not a cairn command. See 'cairn help'." (list name)) (leave 1))
          ((intersection '("--help" "-h") args :test #'string=) (out "~a~%" *usage*))
          (t (unless (third command) (open-here))
             (funcall (second command) args)))))

(defun main (&optional (args (arguments)))
  "Run ARGS; the exit code."
  (setf *repo* nil *root* nil *cwd* (native-cwd) cairn::*oid* :sha1)
  (let ((code (catch 'leave
                (handler-case (progn (dispatch args) 0)
                  (error (e) (complain "fatal: " "~a" (list (utf8 (princ-to-string e)))) 128)))))
    (finish-output *standard-output*)
    (finish-output *error-output*)
    code))
