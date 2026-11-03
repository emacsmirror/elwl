(define-module (maak)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (maak maak)
  #:export (default all compile test clean))

(define emacs (or (getenv "EMACS") "emacs"))
(define source-files '("elwl-protocol.el" "elwl-object.el" "elwl-wire.el"))
(define test-file "test/elwl-protocol-test.el")

(define (compile)
  "Byte-compile the elwl sources."
  (for-each
   (lambda (file)
     ($ (list (format #f "~a -Q --batch -L . -f batch-byte-compile ~a"
                      emacs file))))
   source-files))

(define (test)
  "Byte-compile and run the ERT suite."
  (compile)
  ($ (list (format #f "~a -Q --batch -L . -l ~a -f ert-run-tests-batch-and-exit"
                   emacs test-file))))

(define (clean)
  "Remove byte-compiled files."
  ($ (list "rm -f *.elc test/*.elc")))

(define (all)
  "Default target."
  (compile))

(define (default)
  "Task run when no task is named."
  (compile))
