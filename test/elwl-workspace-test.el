;;; elwl-workspace-test.el --- ext-workspace tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Code:

(require 'ert)
(require 'json)
(require 'seq)
(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-workspace)

(defconst elwl-workspace-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst elwl-workspace-test--fixture
  (expand-file-name "fixtures/fixture_wayland_server.py"
                    elwl-workspace-test--directory))

(defvar elwl-workspace-test--protocols
  (list (elwl-protocol-load-file
         (expand-file-name "fixtures/wayland-core.xml"
                           elwl-workspace-test--directory))
        (elwl-protocol-load-ext-workspace)))

(defun elwl-workspace-test--start-server (socket-path result-path)
  "Start the fixture server on SOCKET-PATH and RESULT-PATH."
  (make-process
   :name "elwl-workspace-fixture"
   :command (list "python3" elwl-workspace-test--fixture socket-path result-path)
   :connection-type 'pipe
   :noquery t
   :buffer (generate-new-buffer " *elwl-workspace-fixture*")))

(defun elwl-workspace-test--wait-for (predicate seconds)
  "Wait up to SECONDS for PREDICATE."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun elwl-workspace-test--pump (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (elwl-dispatch connection 0.1))
    (funcall predicate)))

(defun elwl-workspace-test--records (result-path)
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

(ert-deftest elwl-workspace-manager-events-and-requests ()
  "Server-created workspace objects are adopted and exposed."
  (let* ((directory (make-temp-file "elwl-workspace-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory))
         (server (elwl-workspace-test--start-server socket-path result-path)))
    (unwind-protect
        (progn
          (should (elwl-workspace-test--wait-for
                   (lambda () (file-exists-p socket-path)) 5))
          (let ((connection (elwl-connect elwl-workspace-test--protocols
                                          socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((changes 0)
                         (manager (elwl-workspace-manager-bind
                                   registry 1
                                   (lambda (_manager) (cl-incf changes)))))
                    (should (elwl-workspace-test--pump
                             connection
                             (lambda () (elwl-workspace-manager-done manager))
                             2))
                    (should (= changes 1))
                    (let* ((groups (elwl-workspace-manager-groups manager))
                           (workspaces (elwl-workspace-manager-workspaces manager))
                           (group (car groups))
                           (workspace (car workspaces)))
                      (should (= (length groups) 1))
                      (should (= (length workspaces) 1))
                      (should (equal (elwl-workspace-name workspace) "ws-one"))
                      (should (equal (elwl-workspace-id workspace) "ws-id"))
                      (should (equal (elwl-workspace-coordinates workspace)
                                     '(1 2)))
                      (should (elwl-workspace-active-p workspace))
                      (should (equal (elwl-workspace-capabilities workspace)
                                     '(activate)))
                      (should (equal (elwl-workspace-group-capabilities group)
                                     '(create-workspace)))
                      (should (eq (elwl-workspace-group workspace) group))
                      (should (memq workspace
                                    (elwl-workspace-group-workspaces group)))
                      (should (= (elwl-object-version
                                  (elwl-workspace-object workspace))
                                 1))
                      (elwl-workspace-activate workspace)
                      (elwl-workspace-deactivate workspace)
                      (elwl-workspace-remove workspace)
                      (elwl-workspace-assign workspace group)
                      (elwl-workspace-manager-commit manager)
                      (elwl-workspace-manager-stop manager)
                      (should (elwl-workspace-test--pump
                               connection
                               (lambda () (elwl-workspace-manager-dead manager))
                               2))
                      (should (>= changes 2))))
                (elwl-disconnect connection)))
          (let ((kinds (mapcar (lambda (record) (alist-get 'kind record))
                               (elwl-workspace-test--records result-path))))
            (should (member "workspace_manager" kinds))
            (should (member "workspace_activate" kinds))
            (should (member "workspace_deactivate" kinds))
            (should (member "workspace_remove" kinds))
            (should (member "workspace_assign" kinds))
            (should (member "workspace_manager_commit" kinds))
            (should (member "workspace_manager_stop" kinds))))
      (when (process-live-p server)
        (delete-process server))
      (delete-directory directory t)))))

(provide 'elwl-workspace-test)
;;; elwl-workspace-test.el ends here
