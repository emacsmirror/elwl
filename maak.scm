(define-module (maak)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (maak maak)
  #:export (default all compile test test-protocol test-connection test-w3 checkdoc package-lint check clean))

(define emacs (or (getenv "EMACS") "emacs"))
(define udp-dir
  (or (getenv "ELWL_UDP_DIR") "../process-send-message"))
(define udp-module
  (or (getenv "UDP_MODULE")
      (string-append udp-dir "/target/debug/libprocess_send_message.so")))
(define source-files
  '("elwl.el"
    "elwl-protocol.el"
    "elwl-object.el"
    "elwl-wire.el"
    "elwl-connection.el"
    "elwl-registry.el"
    "elwl-surface.el"
    "elwl-shm.el"
    "elwl-layer-shell.el"))
(define source-args
  "elwl.el elwl-protocol.el elwl-object.el elwl-wire.el elwl-connection.el elwl-registry.el elwl-surface.el elwl-shm.el elwl-layer-shell.el")
(define protocol-test "test/elwl-protocol-test.el")
(define connection-test "test/elwl-connection-test.el")
(define w3-test "test/elwl-w3-test.el")

(define (compile)
  "Byte-compile the elwl sources.
The connection layer requires the unix-domain-process module; ELWL_UDP_DIR
or UDP_MODULE must point at a built module."
  (for-each
   (lambda (file)
     ($ (list (format #f "UDP_MODULE=~a ~a -Q --batch -L . -L ~a -f batch-byte-compile ~a"
                      udp-module emacs udp-dir file))))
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
  ($ (list (format #f "UDP_MODULE=~a ~a -Q --batch -L . -L ~a -l ~a -f ert-run-tests-batch-and-exit"
                   udp-module emacs udp-dir connection-test))))

(define (test-w3)
  "Run the lifecycle/shm/layer-shell ERT suite."
  (compile)
  ($ (list (format #f "UDP_MODULE=~a ~a -Q --batch -L . -L ~a -l ~a -f ert-run-tests-batch-and-exit"
                   udp-module emacs udp-dir w3-test))))

(define (test)
  "Run all ERT suites."
  (compile)
  (test-protocol)
  (test-connection)
  (test-w3))

(define (checkdoc)
  "Run checkdoc over the package sources."
  ($ (list (format #f "~a -Q --batch -L . -l scripts/checkdoc.el ~a"
                   emacs source-args))))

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
