;;;; cairn.asd — a git implementation in pure Common Lisp.

(asdf:defsystem :cairn
  :description "A clean-room git in pure Common Lisp: the object model, loose and
packed object stores, refs, the index, add/commit, checkout, and clone over
smart HTTP.  SHA-1 comes from the sibling `seal` (the classical-crypto home),
DEFLATE from `cram` (pure-CL zlib codec), TLS from `seal` — no
libgit2, no libcurl, no shelling out to git, no FFI."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("seal" "seal/http" "conch" "cram" "sb-posix")
  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "packages")
     (:file "util")
     (:file "objects")
     (:file "fs-backend")
     (:file "refs")
     (:file "pack")
     (:file "repository")
     (:file "object-stream")
     (:file "plumbing")
     (:file "write")
     (:file "index")
     (:file "index-pack")
     (:file "pack-write")
     (:file "checkout")
     (:file "commit")
     (:file "status")
     (:file "diff")
     (:file "pktline")
     (:file "http")
     (:file "clone")
     (:file "ssh")
     (:file "fetch")
     (:file "merge")
     (:file "serve"))))
  :in-order-to ((asdf:test-op (asdf:test-op "cairn/test"))))

;;; The command line, bin/cairn.
(asdf:defsystem :cairn/cli
  :description "cairn's command line: git's everyday commands, names and exit codes."
  :depends-on ("cairn")
  :components ((:module "bin" :components ((:file "cairn")))))

;;; Opt-in bridge: keep a cairn repository inside a cabinet filesystem (which
;;; lives in a single pagetree file).  Separate system so cairn's core carries no
;;; dependency on cabinet/pagetree unless you ask for it.
(asdf:defsystem :cairn/cabinet
  :description "A cairn storage backend that keeps the git store in a cabinet
filesystem (backed by a pagetree file) instead of the host filesystem."
  :depends-on ("cairn" "cabinet")
  :serial t
  :components ((:module "src" :serial t :components ((:file "backend-cabinet")))))

;; Opt-in: keep the git object/ref store DIRECTLY in pagetree KV (no filesystem
;; layer), which unlocks operation-level atomic commit/push (one store txn).
(asdf:defsystem :cairn/pagetree
  :description "A cairn storage backend that keeps the git object/ref store
directly in a pagetree key-value store, with atomic commit/push."
  :depends-on ("cairn" "pagetree")
  :serial t
  :components ((:module "src" :serial t :components ((:file "backend-pagetree")))))

;;; The hermetic gates (bin/test).  Each needs `git' on PATH, the oracle it is checked
;;; against; fetch-http also needs python3, which runs `git http-backend' on loopback.
(asdf:defsystem :cairn/test
  :description "cairn's hermetic gates: SHA-256 repositories, status/diff, the cabinet and
pagetree backends, checkout's path safety, and fetch/pull over smart HTTP, each against
real git."
  :depends-on ("cairn" "cairn/cabinet" "cairn/pagetree")
  :components ((:module "inspect" :components ((:file "gates"))))
  ;; RUN signals an error when a gate fails: test-op ignores what PERFORM returns.
  :perform (asdf:test-op (o c) (uiop:symbol-call '#:cairn.test '#:run)))
