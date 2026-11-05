;;; elwl-foreign-toplevel-test.el --- foreign toplevel tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Code:

(require 'ert)
(require 'json)
(require 'seq)
(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-seat)
(require 'elwl-foreign-toplevel)

(defconst elwl-foreign-toplevel-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst elwl-foreign-toplevel-test--fixture
  (expand-file-name "fixtures/fixture_wayland_server.py"
                    elwl-foreign-toplevel-test--directory))

(defvar elwl-foreign-toplevel-test--protocols
  (list (elwl-protocol-load-file
         (expand-file-name "fixtures/wayland-core.xml"
                           elwl-foreign-toplevel-test--directory))
        (elwl-protocol-load-wlr-foreign-toplevel)))

(defun elwl-foreign-toplevel-test--start-server (socket-path result-path)
  "Start the fixture server on SOCKET-PATH and RESULT-PATH."
  (make-process
   :name "elwl-foreign-toplevel-fixture"
   :command (list "python3" elwl-foreign-toplevel-test--fixture
                  socket-path result-path)
   :connection-type 'pipe
   :noquery t
   :buffer (generate-new-buffer " *elwl-foreign-toplevel-fixture*")))

(defun elwl-foreign-toplevel-test--wait-for (predicate seconds)
  "Wait up to SECONDS for PREDICATE."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun elwl-foreign-toplevel-test--pump (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (elwl-dispatch connection 0.1))
    (funcall predicate)))

(defun elwl-foreign-toplevel-test--records (result-path)
  "Return JSON records from RESULT-PATH."
  (when (file-exists-p result-path)
    (with-temp-buffer
      (insert-file-contents result-path)
      (goto-char (point-min))
      (let (records)
        (while (not (eobp))
          (unless (string-empty-p
                   (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position)))
            (push (json-read-from-string
                   (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position)))
                  records))
          (forward-line 1))
        (nreverse records)))))

(ert-deftest elwl-foreign-toplevel-events-and-requests ()
  "Track foreign toplevels, focus changes, close, and requests."
  (let* ((directory (make-temp-file "elwl-foreign-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory))
         (server (elwl-foreign-toplevel-test--start-server
                  socket-path result-path)))
    (unwind-protect
        (progn
          (should (elwl-foreign-toplevel-test--wait-for
                   (lambda () (file-exists-p socket-path)) 5))
          (let ((connection (elwl-connect elwl-foreign-toplevel-test--protocols
                                          socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let ((manager (elwl-foreign-toplevel-manager-bind
                                  registry 3)))
                    (should (elwl-foreign-toplevel-test--pump
                             connection
                             (lambda ()
                               (= (length
                                   (elwl-foreign-toplevel-manager-toplevels
                                    manager))
                                  2))
                             2))
                    (let* ((toplevels (elwl-foreign-toplevel-manager-toplevels
                                       manager))
                           (first (car toplevels))
                           (second (cadr toplevels))
                           (test (elwl-registry-bind registry 'wl-test 1)))
                      (should (equal (elwl-foreign-toplevel-title first)
                                     "First"))
                      (should (equal (elwl-foreign-toplevel-app-id first)
                                     "app.one"))
                      (should (elwl-foreign-toplevel-activated-p first))
                      (should (equal (elwl-foreign-toplevel-state first)
                                     '(maximized activated)))
                      (should (eq (elwl-foreign-toplevel-manager-focused manager)
                                  first))
                      (elwl-request test 'foreign-focus
                                    (list (cons 'toplevel
                                                (elwl-foreign-toplevel-object
                                                 second))))
                      (should (elwl-foreign-toplevel-test--pump
                               connection
                               (lambda ()
                                 (eq (elwl-foreign-toplevel-manager-focused
                                      manager)
                                     second))
                               2))
                      (should-not (elwl-foreign-toplevel-activated-p first))
                      (elwl-foreign-toplevel-set-maximized first)
                      (elwl-foreign-toplevel-unset-maximized first)
                      (elwl-foreign-toplevel-set-minimized first)
                      (elwl-foreign-toplevel-unset-minimized first)
                      (elwl-foreign-toplevel-close first)
                      (elwl-request test 'foreign-close
                                    (list (cons 'toplevel
                                                (elwl-foreign-toplevel-object
                                                 second))))
                      (should (elwl-foreign-toplevel-test--pump
                               connection
                               (lambda ()
                                 (elwl-foreign-toplevel-closed-p second))
                               2))
                      (should (= (length
                                  (elwl-foreign-toplevel-manager-toplevels
                                   manager))
                                 1))
                      (elwl-foreign-toplevel-manager-stop manager)
                      (should (elwl-foreign-toplevel-test--pump
                               connection
                               (lambda ()
                                 (elwl-foreign-toplevel-manager-dead-p
                                  manager))
                               2))))
                (elwl-disconnect connection)))
          (let ((kinds (mapcar (lambda (record) (alist-get 'kind record))
                               (elwl-foreign-toplevel-test--records
                                result-path))))
            (should (member "foreign_manager" kinds))
            (should (member "foreign_focus" kinds))
            (should (member "foreign_close" kinds))
            (should (member "foreign_request" kinds))
            (should (member "foreign_manager_stop" kinds))))
      (when (process-live-p server)
        (delete-process server))
      (delete-directory directory t)))))

(provide 'elwl-foreign-toplevel-test)
;;; elwl-foreign-toplevel-test.el ends here
