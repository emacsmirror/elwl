(define-module (maak)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (maak maak)
  #:use-module (srfi srfi-13)
  #:export (default all compile test
             test-protocol test-connection test-w3
             test-xdg test-input test-policy test-workspace test-foreign-toplevel
             demo-xdg demo-layer-shell demo-layer-bar demo-input demo-frame
             checkdoc melpazoid package-lint check
             clean))

(define emacs (or (getenv "EMACS") "emacs"))
(define fd-fairy-dir
  (or (getenv "ELWL_FD_FAIRY_DIR")
      (getenv "ELWL_UDP_DIR")
      "../process-send-message"))
(define fd-fairy-module
  (or (getenv "FD_FAIRY_MODULE")
      (getenv "UDP_MODULE")
      (string-append fd-fairy-dir "/target/debug/libfd_fairy.so")))
(define source-files
  '("elwl.el"
    "elwl-protocol.el"
    "elwl-object.el"
    "elwl-wire.el"
    "elwl-connection.el"
    "elwl-registry.el"
    "elwl-surface.el"
    "elwl-frame.el"
    "elwl-shm.el"
    "elwl-layer-shell.el"
    "elwl-xdg.el"
    "elwl-input.el"
    "elwl-xkb.el"
    "elwl-output.el"
    "elwl-keyboard.el"
    "elwl-pointer.el"
    "elwl-seat.el"
    "elwl-workspace.el"
    "elwl-foreign-toplevel.el"
    "elwl-input-policy.el"))
(define source-args (string-join source-files " "))
(define protocol-test "test/elwl-protocol-test.el")
(define connection-test "test/elwl-connection-test.el")
(define w3-test "test/elwl-w3-test.el")
(define xdg-test "test/elwl-xdg-test.el")
(define input-test "test/elwl-input-test.el")
(define policy-test "test/elwl-input-policy-test.el")
(define workspace-test "test/elwl-workspace-test.el")
(define foreign-toplevel-test "test/elwl-foreign-toplevel-test.el")

(define (compile)
  "Byte-compile the elwl sources.
The connection layer requires the fd-fairy module; ELWL_FD_FAIRY_DIR
(or the legacy ELWL_UDP_DIR) or FD_FAIRY_MODULE must point at a built module."
  (for-each
   (lambda (file)
     ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -f batch-byte-compile ~a"
                      fd-fairy-module emacs fd-fairy-dir file))))
   source-files))

(define (compile-protocol)
  "Byte-compile only the protocol/wire sources (no native module needed)."
  (for-each
   (lambda (file)
     ($ (list (format #f "~a -Q --batch -L . -f batch-byte-compile ~a"
                      emacs file))))
   '("elwl-protocol.el" "elwl-object.el" "elwl-wire.el")))

(define (test-protocol)
  "Run the protocol/wire ERT suite without the native module."
  (compile-protocol)
  ($ (list (format #f "~a -Q --batch -L . -l ~a -f ert-run-tests-batch-and-exit"
                   emacs protocol-test))))

(define (test-connection)
  "Run the connection/registry ERT suite against the fixture server."
  (compile)
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l ~a -f ert-run-tests-batch-and-exit"
                   fd-fairy-module emacs fd-fairy-dir connection-test))))

(define (test-w3)
  "Run the lifecycle/shm/layer-shell ERT suite."
  (compile)
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l ~a -f ert-run-tests-batch-and-exit"
                   fd-fairy-module emacs fd-fairy-dir w3-test))))

(define (test-xdg)
  "Run the xdg-shell toplevel ERT suite."
  (compile)
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l ~a -f ert-run-tests-batch-and-exit"
                   fd-fairy-module emacs fd-fairy-dir xdg-test))))

(define (test-input)
  "Run the W4 seat/input/output ERT suite."
  (compile)
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l ~a -f ert-run-tests-batch-and-exit"
                   fd-fairy-module emacs fd-fairy-dir input-test))))

(define (test-workspace)
  "Run the ext-workspace ERT suite."
  (compile)
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l ~a -f ert-run-tests-batch-and-exit"
                   fd-fairy-module emacs fd-fairy-dir workspace-test))))

(define (test-foreign-toplevel)
  "Run the wlr foreign-toplevel ERT suite."
  (compile)
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l ~a -f ert-run-tests-batch-and-exit"
                   fd-fairy-module emacs fd-fairy-dir foreign-toplevel-test))))

(define (test-policy)
  "Run the input translation and focus/grab policy ERT suite."
  (compile)
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l ~a -f ert-run-tests-batch-and-exit"
                   fd-fairy-module emacs fd-fairy-dir policy-test))))

(define (test)
  "Run all ERT suites."
  (compile)
  (test-protocol)
  (test-connection)
  (test-w3)
  (test-xdg)
  (test-input)
  (test-policy)
  (test-workspace)
  (test-foreign-toplevel))

(define (demo-xdg)
  "Run the live xdg-toplevel smoke test against WAYLAND_DISPLAY."
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l demo/elwl-xdg-demo.el"
                   fd-fairy-module emacs fd-fairy-dir))))

(define (demo-frame)
  "Run the live frame-scheduler animation demo."
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l demo/elwl-frame-demo.el"
                   fd-fairy-module emacs fd-fairy-dir))))

(define (demo-layer-bar)
  "Run the live full-width layer-shell bar demo against WAYLAND_DISPLAY."
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l demo/elwl-layer-bar-demo.el"
                   fd-fairy-module emacs fd-fairy-dir))))

(define (demo-input)
  "Run the live wl_seat/keyboard/pointer smoke test."
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l demo/elwl-input-demo.el"
                   fd-fairy-module emacs fd-fairy-dir))))

(define (demo-layer-shell)
  "Run the live layer-shell smoke test against WAYLAND_DISPLAY."
  ($ (list (format #f "FD_FAIRY_MODULE=~a ~a -Q --batch -L . -L ~a -l demo/elwl-layer-shell-demo.el"
                   fd-fairy-module emacs fd-fairy-dir))))

(define (checkdoc)
  "Run checkdoc over the package sources."
  ($ (list (format #f "~a -Q --batch -L . -l scripts/checkdoc.el ~a"
                   emacs source-args))))

(define (gnu-patch-already-applied? dir patch-file)
  "Return #t if PATCH-FILE has already been applied via GNU patch."
  (zero? (status:exit-val
          (system* "patch" "-p1" "-d" dir "--reverse"
                   "--dry-run" "--silent" "-i" patch-file))))

(define (apply-patch dir patch-file)
  "Apply PATCH-FILE idempotently in DIR using GNU patch."
  (if (gnu-patch-already-applied? dir patch-file)
      (log-info "Patch already applied; skipping.")
      (run (list "patch" "-p1" "-d" dir "-i" patch-file))))

(define melpazoid-recipe
  "(elwl :fetcher git :url \"https://git.gay/agnes-li/elwl.git\")")

(define (melpazoid)
  "Run melpazoid against the elwl MELPA recipe from this checkout.
Requires a melpazoid checkout at ../melpazoid (override with MELPAZOID_DIR)
and a working Docker daemon.  The container build can fail transiently.
Set MELPAZOID_RECIPE to override the recipe, and WARN_IS_ERROR=true to make
warnings fail the run."
  (let* ((dir (or (getenv "MELPAZOID_DIR") "../melpazoid"))
         (recipe (or (getenv "MELPAZOID_RECIPE") melpazoid-recipe))
         (local-repo (or (getenv "LOCAL_REPO") (getcwd)))
         (exist-ok (or (getenv "EXIST_OK") "true"))
         (warn-is-error (or (getenv "WARN_IS_ERROR") "false"))
         (melpazoid-patch "./patches/melpazoid-local-deps.patch")
         (local-deps-dir (string-append dir "/local-deps")))
    (unless (file-exists? (string-append dir "/melpazoid/melpazoid.py"))
      (error "melpazoid checkout not found at ~a; set MELPAZOID_DIR" dir))
    (when (file-exists? melpazoid-patch)
      (apply-patch "../melpazoid" (string-append "../elwl/" melpazoid-patch)))
    (mkdir-p local-deps-dir)
    (copy-file (string-append fd-fairy-dir "/fd-fairy.el")
               (string-append local-deps-dir "/fd-fairy.el"))
    (with-env-vars `(("RECIPE" . ,recipe)
                     ("LOCAL_REPO" . ,local-repo)
                     ("EXIST_OK" . ,exist-ok)
                     ("MELPAZOID_LOCAL_DEPS" . "/workspace/local-deps/fd-fairy.el")
                     ("WARN_IS_ERROR" . ,warn-is-error))
      (lambda ()
        ($ (list (format #f "make -C ~a" (shell-quote dir))))))))

(define (package-lint)
  "Run package-lint over the package sources."
  ($ (list (format #f "~a -Q --batch -L . -l scripts/package-lint.el ~a"
                   emacs source-args))))

(define (check)
  "Run checkdoc and package-lint."
  (checkdoc)
  (package-lint))

(define (clean)
  "Remove byte-compiled files."
  ($ (list "rm -f *.elc test/*.elc scripts/*.elc")))

(define (all)
  "Default target."
  (compile))

(define (default)
  "Task run when no task is named."
  (compile))
