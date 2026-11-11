;;; elwl-connection-test.el --- W1 connection/registry tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;;; Commentary:

;; W1 tests: connect, dispatch, roundtrip, registry globals/bind, delete_id,
;; protocol errors, and transport close.  They use a local Python Wayland
;; fixture and the fd-fairy module.

;;; Code:

(require 'ert)
(require 'json)
(require 'subr-x)
(require 'elwl-connection)
(require 'elwl-registry)

(defconst elwl-connection-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst elwl-connection-test--fixture
  (expand-file-name "fixtures/fixture_wayland_server.py"
                    elwl-connection-test--directory))

(defconst elwl-connection-test--protocol-file
  (expand-file-name "fixtures/wayland-core.xml"
                    elwl-connection-test--directory))

(defvar elwl-connection-test--protocols
  (list (elwl-protocol-load-file elwl-connection-test--protocol-file)))

(defun elwl-connection-test--start-server (socket-path result-path &optional mode)
  (make-process
   :name "elwl-fixture"
   :command (append (list "python3" elwl-connection-test--fixture
                          socket-path result-path)
                    (when mode (list mode)))
   :connection-type 'pipe
   :noquery t
   :buffer (generate-new-buffer " *elwl-fixture*")))

(defun elwl-connection-test--wait-for (predicate seconds)
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defmacro elwl-connection-test--with-server (socket-path result-path &rest body)
  (declare (indent 2))
  `(let ((server (elwl-connection-test--start-server ,socket-path ,result-path)))
     (unwind-protect
         (progn
           (should (elwl-connection-test--wait-for
                    (lambda () (file-exists-p ,socket-path)) 5))
           ,@body)
       (when (process-live-p server)
         (delete-process server)))))

(defun elwl-connection-test--binds (result-path)
  "Return parsed bind log lines from RESULT-PATH."
  (when (file-exists-p result-path)
    (with-temp-buffer
      (insert-file-contents result-path)
      (goto-char (point-min))
      (let (entries)
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (unless (string-empty-p line)
              (push (json-read-from-string line) entries)))
          (forward-line 1))
        (nreverse entries)))))

(defun elwl-connection-test--connect (socket-path)
  (elwl-connect elwl-connection-test--protocols socket-path))

(ert-deftest elwl-connect-roundtrip-and-globals ()
  "A connection roundtrips and receives initial registry globals."
  (let* ((directory (make-temp-file "elwl-w1-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "binds.jsonl" directory)))
    (unwind-protect
        (elwl-connection-test--with-server socket-path result-path
          (let ((connection (elwl-connection-test--connect socket-path)))
            (unwind-protect
                (progn
                  (should (elwl-connection-live-p connection))
                  (should (= (elwl-object-id
                              (elwl-connection-display connection))
                             1))
                  (let ((registry (elwl-get-registry connection)))
                    (should registry)
                    (elwl-roundtrip connection)
                    (let ((compositor (elwl-registry-find
                                       registry 'wl-compositor))
                          (shm (elwl-registry-find registry "wl_shm")))
                      (should compositor)
                      (should shm)
                      (should (= (plist-get compositor :version) 4))
                      (should (= (plist-get shm :version) 1))
                      (should (elwl-registry-find registry 'wl-test)))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-registry-bind-sends-bind ()
  "Binding a global creates an object and sends wl_registry.bind."
  (let* ((directory (make-temp-file "elwl-w1-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "binds.jsonl" directory)))
    (unwind-protect
        (elwl-connection-test--with-server socket-path result-path
          (let ((connection (elwl-connection-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let ((compositor (elwl-registry-bind
                                     registry 'wl-compositor 4)))
                    (should (eq (elwl-object-interface compositor)
                                'wl-compositor))
                    (should (= (elwl-object-version compositor) 4))
                    (elwl-roundtrip connection)
                    (let ((binds (elwl-connection-test--binds result-path)))
                      (should (= (length binds) 1))
                      (should (equal (alist-get 'interface (car binds))
                                     "wl_compositor"))
                      (should (= (alist-get 'version (car binds)) 4)))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-delete-id-removes-callback ()
  "wl_display.delete_id frees the callback object id."
  (let* ((directory (make-temp-file "elwl-w1-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "binds.jsonl" directory)))
    (unwind-protect
        (elwl-connection-test--with-server socket-path result-path
          (let ((connection (elwl-connection-test--connect socket-path)))
            (unwind-protect
                (let* ((display (elwl-connection-display connection))
                       (callback (elwl-object-create connection 'wl-callback))
                       (id (elwl-object-id callback))
                       (done nil))
                  (elwl-object-add-listener
                   callback 'done
                   (lambda (_object _arguments) (setq done t)))
                  (elwl-request display 'sync
                                (list (cons 'callback callback)))
                  (let ((deadline (+ 5 (float-time))))
                    (while (and (not done) (< (float-time) deadline))
                      (elwl-dispatch connection 0.1)))
                  (should done)
                  ;; delete_id follows done; give dispatch one more chance.
                  (elwl-dispatch connection 0.1)
                  (should-not (elwl-connection-object connection id))
                  (should (memq id (elwl-connection-free-ids connection))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-protocol-error ()
  "A wl_display.error event signals elwl-protocol-error."
  (let* ((directory (make-temp-file "elwl-w1-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "binds.jsonl" directory)))
    (unwind-protect
        (elwl-connection-test--with-server socket-path result-path
          (let ((connection (elwl-connection-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let ((test-object (elwl-registry-bind
                                      registry 'wl-test 1)))
                    (elwl-request test-object 'explode)
                    (should-error
                     (let ((deadline (+ 2 (float-time))))
                       (while (< (float-time) deadline)
                         (elwl-dispatch connection 0.1)))
                     :type 'elwl-protocol-error)))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-global-remove ()
  "global_remove removes a global from the registry."
  (let* ((directory (make-temp-file "elwl-w1-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "binds.jsonl" directory)))
    (unwind-protect
        (elwl-connection-test--with-server socket-path result-path
          (let ((connection (elwl-connection-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (should (elwl-registry-find registry 'wl-shm))
                  (let ((test-object (elwl-registry-bind
                                      registry 'wl-test 1)))
                    (elwl-request test-object 'remove-global '((name . 2)))
                    (should (elwl-connection-test--wait-for
                             (lambda ()
                               (not (elwl-registry-find registry 'wl-shm)))
                             2))
                    (should (elwl-registry-find registry 'wl-compositor))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(defvar elwl-connection-test--close-event nil
  "Last disconnect event captured by the transport-close test.")

(ert-deftest elwl-transport-close ()
  "A closed transport signals elwl-transport-error and runs the close hook."
  (let* ((directory (make-temp-file "elwl-w1-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "binds.jsonl" directory)))
    (unwind-protect
        (let ((server (elwl-connection-test--start-server
                       socket-path result-path "close")))
          (unwind-protect
              (progn
                (should (elwl-connection-test--wait-for
                         (lambda () (file-exists-p socket-path)) 5))
                (let ((hook (lambda (conn reason)
                              (setq elwl-connection-test--close-event
                                    (list conn reason)))))
                  (setq elwl-connection-test--close-event nil)
                  (add-hook 'elwl-disconnect-hook hook)
                  (unwind-protect
                      (let ((connection (elwl-connection-test--connect
                                         socket-path)))
                        (unwind-protect
                            (progn
                              (should-error (elwl-dispatch connection 0.5)
                                            :type 'elwl-transport-error)
                              (should (elwl-connection-test--wait-for
                                       (lambda ()
                                         elwl-connection-test--close-event)
                                       2))
                              (should (eq (car elwl-connection-test--close-event)
                                          connection))
                              (should (eq (cadr elwl-connection-test--close-event)
                                          'transport)))
                          (elwl-disconnect connection)))
                    (remove-hook 'elwl-disconnect-hook hook))))
            (when (process-live-p server)
              (delete-process server))))
      (delete-directory directory t))))

(ert-deftest elwl-connection-interface-multiple-protocols ()
  "Interface lookup over multiple protocols is non-destructive.
A destructive append makes the second lookup circular."
  (let* ((second (elwl-protocol-load-file
                  (expand-file-name "fixtures/test-protocol.xml"
                                    elwl-connection-test--directory)))
         (connection (elwl-connection--make
                      :protocols (append elwl-connection-test--protocols
                                         (list second)))))
    (should (elwl-connection-interface connection 'wl-display))
    (should (elwl-connection-interface connection 'wl-test-child))
    (should (elwl-connection-interface connection 'wl-test-child))
    (should (elwl-connection-interface connection 'wl-display))))

(ert-deftest elwl-nonblocking-pump ()
  "The pump timer dispatches messages without an explicit `elwl-dispatch'."
  (let* ((directory (make-temp-file "elwl-pump-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "binds.jsonl" directory)))
    (unwind-protect
        (elwl-connection-test--with-server socket-path result-path
          (let ((connection (elwl-connection-test--connect socket-path)))
            (unwind-protect
                (progn
                  (let ((timer (elwl-start connection 0.01)))
                    (should (timerp timer))
                    (should (elwl-connection-pump-timer connection))
                    (let ((registry (elwl-get-registry connection)))
                      (should (elwl-connection-test--wait-for
                               (lambda ()
                                 (elwl-registry-find registry 'wl-compositor))
                               2))
                      (should (> (elwl-connection-dispatched connection) 0)))
                    (elwl-stop connection)
                    (should-not (elwl-connection-pump-timer connection))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))


(ert-deftest elwl-adopt-object-id-reuse-and-collision ()
  "Recover from destroyed ids and report live interface collisions."
  (let* ((protocol (elwl-protocol-load-file
                    (expand-file-name "fixtures/test-protocol.xml"
                                      elwl-connection-test--directory)))
         (connection (elwl-connection--make :protocols (list protocol)))
         (destroyed (elwl-object--make
                     :connection connection :id 42 :interface 'wl-test))
         (live (elwl-object--make
                :connection connection :id 43 :interface 'wl-test)))
    (puthash 42 destroyed (elwl-connection-objects connection))
    (puthash 43 live (elwl-connection-objects connection))
    (elwl-object-invalidate destroyed)
    (let ((adopted (elwl-connection-adopt-object
                    connection 42 'wl-test-child 1)))
      (should (= (elwl-object-id adopted) 42))
      (should (eq (elwl-object-interface adopted) 'wl-test-child))
      (should-not (elwl-object-destroyed adopted))
      (should-not (memq 42 (elwl-connection-free-ids connection))))
    (condition-case err
        (progn
          (elwl-connection-adopt-object connection 43 'wl-test-child 1)
          (error "Expected a live-id collision"))
      (error
       (should (string-match-p "already wl-test, cannot adopt wl-test-child"
                               (error-message-string err)))))))

(provide 'elwl-connection-test)
;;; elwl-connection-test.el ends here
