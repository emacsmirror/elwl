;;; elwl-xdg-test.el --- xdg-shell toplevel tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; W2 xdg-shell tests.  They use the local Python Wayland fixture and cover
;; xdg_wm_base ping/pong, xdg_surface configure/ack, xdg_toplevel configure
;; and state decoding, shm buffer commit/release, metadata requests, and close.

;;; Code:

(require 'ert)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-shm)
(require 'elwl-xdg)

(defconst elwl-xdg-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst elwl-xdg-test--fixture
  (expand-file-name "fixtures/fixture_wayland_server.py"
                    elwl-xdg-test--directory))

(defconst elwl-xdg-test--protocol-file
  (expand-file-name "fixtures/wayland-core.xml"
                    elwl-xdg-test--directory))

(defvar elwl-xdg-test--protocols
  (list (elwl-protocol-load-file elwl-xdg-test--protocol-file)))

(defun elwl-xdg-test--start-server (socket-path result-path)
  "Start the fixture server on SOCKET-PATH and RESULT-PATH."
  (make-process
   :name "elwl-xdg-fixture"
   :command (list "python3" elwl-xdg-test--fixture socket-path result-path)
   :connection-type 'pipe
   :noquery t
   :buffer (generate-new-buffer " *elwl-xdg-fixture*")))

(defun elwl-xdg-test--wait-for (predicate seconds)
  "Wait up to SECONDS for PREDICATE."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defmacro elwl-xdg-test--with-server (socket-path result-path &rest body)
  "Run BODY with a fixture server."
  (declare (indent 2))
  `(let ((server (elwl-xdg-test--start-server ,socket-path ,result-path)))
     (unwind-protect
         (progn
           (should (elwl-xdg-test--wait-for
                    (lambda () (file-exists-p ,socket-path)) 5))
           ,@body)
       (when (process-live-p server)
         (delete-process server)))))

(defun elwl-xdg-test--connect (socket-path)
  "Connect to the fixture on SOCKET-PATH."
  (elwl-connect elwl-xdg-test--protocols socket-path))

(defun elwl-xdg-test--records (result-path)
  "Return JSON records from RESULT-PATH."
  (when (file-exists-p result-path)
    (with-temp-buffer
      (insert-file-contents result-path)
      (goto-char (point-min))
      (let (records)
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (unless (string-empty-p line)
              (push (json-read-from-string line) records)))
          (forward-line 1))
        (nreverse records)))))

(defun elwl-xdg-test--records-of-kind (result-path kind)
  "Return records of KIND from RESULT-PATH."
  (seq-filter (lambda (record)
                (equal (alist-get 'kind record) kind))
              (elwl-xdg-test--records result-path)))

(defun elwl-xdg-test--dispatch-until (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (elwl-dispatch connection 0.1)))
  (funcall predicate))

(ert-deftest elwl-xdg-toplevel-configure-and-commit ()
  "Create a toplevel, handle configure/ack, commit shm, and close."
  (let* ((directory (make-temp-file "elwl-xdg-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-xdg-test--with-server socket-path result-path
          (let ((connection (elwl-xdg-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (shm (elwl-registry-bind registry 'wl-shm 1))
                         (wm (elwl-xdg-shell-bind registry 7))
                         (surface (elwl-compositor-create-surface compositor))
                         (toplevel (elwl-xdg-create-toplevel
                                    wm surface
                                    :title "Elwl Test"
                                    :app-id "org.example.elwl")))
                    (should (= (elwl-object-version wm) 7))
                    ;; Flush the ping sent when xdg_wm_base was bound.
                    (elwl-roundtrip connection)
                    (elwl-surface-commit surface)
                    (should (elwl-xdg-test--dispatch-until
                             connection
                             (lambda ()
                               (elwl-xdg-toplevel-configured-p toplevel))
                             2))
                    (should (= (elwl-xdg-toplevel-width toplevel) 640))
                    (should (= (elwl-xdg-toplevel-height toplevel) 480))
                    (should (memq 'maximized
                                  (elwl-xdg-toplevel-states toplevel)))
                    (should (memq 'activated
                                  (elwl-xdg-toplevel-states toplevel)))
                    (should (memq 'maximize
                                  (elwl-xdg-toplevel-capabilities toplevel)))
                    (should (equal (elwl-xdg-toplevel-bounds toplevel)
                                   '(800 . 600)))
                    (let* ((pool (elwl-shm-create-pool shm (* 640 480 4)))
                           (buffer (elwl-shm-pool-create-buffer pool 640 480)))
                      (elwl-shm-buffer-fill buffer #x8000ff00)
                      (elwl-surface-attach surface
                                           (elwl-shm-buffer-object buffer))
                      (elwl-surface-damage surface 0 0 640 480)
                      (elwl-surface-commit surface)
                      (should (elwl-xdg-test--dispatch-until
                               connection
                               (lambda ()
                                 (not (elwl-shm-buffer-busy-p buffer)))
                               2))
                      (elwl-shm-buffer-destroy buffer)
                      (elwl-shm-pool-destroy pool))
                    (elwl-xdg-toplevel-set-window-geometry
                     toplevel 0 0 640 480)
                    (elwl-xdg-toplevel-set-title toplevel "Second Title")
                    (elwl-xdg-toplevel-set-app-id toplevel "org.example.second")
                    (elwl-xdg-toplevel-set-max-size toplevel 1920 1080)
                    (elwl-xdg-toplevel-set-min-size toplevel 320 200)
                    (elwl-xdg-toplevel-set-maximized toplevel)
                    (elwl-xdg-toplevel-set-fullscreen toplevel)
                    (elwl-xdg-toplevel-set-minimized toplevel)
                    (let ((test-object (elwl-registry-bind
                                        registry 'wl-test 1)))
                      (elwl-request test-object 'close-toplevel
                                    (list (cons 'toplevel
                                                (elwl-xdg-toplevel-object
                                                 toplevel))))
                      (should (elwl-xdg-test--dispatch-until
                               connection
                               (lambda ()
                                 (elwl-xdg-toplevel-closed toplevel))
                               2)))
                    (elwl-xdg-toplevel-destroy toplevel)
                    (let ((pongs (elwl-xdg-test--records-of-kind
                                  result-path "xdg_pong"))
                          (acks (elwl-xdg-test--records-of-kind
                                 result-path "xdg_ack"))
                          (titles (elwl-xdg-test--records-of-kind
                                   result-path "xdg_title"))
                          (app-ids (elwl-xdg-test--records-of-kind
                                    result-path "xdg_app_id"))
                          (max-sizes (elwl-xdg-test--records-of-kind
                                      result-path "xdg_max_size"))
                          (min-sizes (elwl-xdg-test--records-of-kind
                                      result-path "xdg_min_size")))
                      (should (seq-some (lambda (record)
                                          (= (alist-get 'serial record) 77))
                                        pongs))
                      (should (seq-some (lambda (record)
                                          (= (alist-get 'serial record) 99))
                                        acks))
                      (should (seq-some (lambda (record)
                                          (equal (alist-get 'title record)
                                                 "Elwl Test"))
                                        titles))
                      (should (seq-some (lambda (record)
                                          (equal (alist-get 'app_id record)
                                                 "org.example.elwl"))
                                        app-ids))
                      (should (seq-some (lambda (record)
                                          (= (alist-get 'width record) 1920))
                                        max-sizes))
                      (should (seq-some (lambda (record)
                                          (= (alist-get 'width record) 320))
                                        min-sizes)))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-xdg-vendored-protocol ()
  "The shipped xdg-shell XML parses and its core requests pack."
  (let* ((protocol (elwl-protocol-load-xdg-shell))
         (wm (elwl-protocol-interface protocol 'xdg-wm-base))
         (surface (elwl-protocol-interface protocol 'xdg-surface))
         (toplevel (elwl-protocol-interface protocol 'xdg-toplevel))
         (get-surface (elwl-interface-request wm 'get-xdg-surface))
         (get-toplevel (elwl-interface-request surface 'get-toplevel)))
    (should (= (elwl-interface-version wm) 7))
    (should (= (elwl-interface-version surface) 7))
    (should (= (elwl-interface-version toplevel) 7))
    (elwl-wire-prepare-codecs (list protocol))
    (let ((packed (elwl-wire-pack wm get-surface
                                  '((id . 7) (surface . 5)))))
      (should (= (length (car packed)) 8)))
    (let ((packed (elwl-wire-pack surface get-toplevel '((id . 8)))))
      (should (= (length (car packed)) 4)))))

(provide 'elwl-xdg-test)
;;; elwl-xdg-test.el ends here
