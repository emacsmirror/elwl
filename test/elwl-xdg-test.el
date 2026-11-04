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
(require 'elwl-seat)
(require 'elwl-input-policy)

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
                      (elwl-shm-buffer-acquire buffer)
                      (elwl-shm-buffer-fill buffer #x8000ff00)
                      (elwl-surface-attach surface
                                           (elwl-shm-buffer-object buffer))
                      (elwl-surface-damage surface 0 0 640 480)
                      (elwl-surface-commit surface)
                      (elwl-shm-buffer-submit buffer)
                      (should (elwl-xdg-test--dispatch-until
                               connection
                               (lambda ()
                                 (elwl-shm-buffer-free-p buffer))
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

(ert-deftest elwl-xdg-popup-and-positioner ()
  "Create a positioner and popup, configure/ack, reposition, and dismiss."
  (let* ((directory (make-temp-file "elwl-xdg-popup-" t))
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
                         (seat (elwl-seat-bind registry 9))
                         (parent-surface (elwl-compositor-create-surface
                                          compositor))
                         (parent (elwl-xdg-create-toplevel
                                  wm parent-surface :title "Parent")))
                    (elwl-surface-commit parent-surface)
                    (should (elwl-xdg-test--dispatch-until
                             connection
                             (lambda ()
                               (elwl-xdg-toplevel-configured-p parent))
                             2))
                    (let* ((parent-pool (elwl-shm-create-pool
                                         shm (* 640 480 4)))
                           (parent-buffer (elwl-shm-pool-create-buffer
                                           parent-pool 640 480)))
                      (elwl-shm-buffer-acquire parent-buffer)
                      (elwl-surface-attach parent-surface
                                           (elwl-shm-buffer-object
                                            parent-buffer))
                      (elwl-surface-damage parent-surface 0 0 640 480)
                      (elwl-surface-commit parent-surface)
                      (elwl-shm-buffer-submit parent-buffer)
                      (elwl-xdg-test--dispatch-until
                       connection
                       (lambda ()
                         (elwl-shm-buffer-free-p parent-buffer))
                       2)
                      (let* ((positioner (elwl-xdg-create-positioner wm)))
                        (elwl-xdg-positioner-set-size positioner 100 50)
                        (elwl-xdg-positioner-set-anchor-rect
                         positioner 0 0 32 32)
                        (elwl-xdg-positioner-set-anchor positioner
                                                        'bottom-right)
                        (elwl-xdg-positioner-set-gravity positioner
                                                         'bottom-right)
                        (elwl-xdg-positioner-set-constraint-adjustment
                         positioner '(slide-x slide-y))
                        (elwl-xdg-positioner-set-offset positioner 4 4)
                        (elwl-xdg-positioner-set-reactive positioner)
                        (elwl-xdg-positioner-set-parent-size
                         positioner 640 480)
                        (elwl-xdg-positioner-set-parent-configure
                         positioner 99)
                        (let* ((popup-surface
                                (elwl-compositor-create-surface compositor))
                               (popup (elwl-xdg-create-popup
                                       wm popup-surface parent positioner))
                               (policy (elwl-input-policy-create seat)))
                          (elwl-surface-commit popup-surface)
                          (should (elwl-xdg-test--dispatch-until
                                   connection
                                   (lambda ()
                                     (elwl-xdg-popup-configured-p popup))
                                   2))
                          (should (= (elwl-xdg-popup-x popup) 10))
                          (should (= (elwl-xdg-popup-y popup) 20))
                          (should (= (elwl-xdg-popup-width popup) 100))
                          (should (= (elwl-xdg-popup-height popup) 50))
                          (let* ((popup-pool (elwl-shm-create-pool
                                              shm (* 100 50 4)))
                                 (popup-buffer (elwl-shm-pool-create-buffer
                                                popup-pool 100 50)))
                            (elwl-shm-buffer-acquire popup-buffer)
                            (elwl-surface-attach popup-surface
                                                 (elwl-shm-buffer-object
                                                  popup-buffer))
                            (elwl-surface-damage popup-surface 0 0 100 50)
                            (elwl-surface-commit popup-surface)
                            (elwl-shm-buffer-submit popup-buffer)
                            (elwl-xdg-test--dispatch-until
                             connection
                             (lambda ()
                               (elwl-shm-buffer-free-p popup-buffer))
                             2)
                            (elwl-input-policy-grab-popup
                             policy popup seat 7)
                            (should (elwl-input-policy--grab-target
                                     policy 'keyboard))
                            (elwl-xdg-popup-reposition popup positioner 7)
                            (should (elwl-xdg-test--dispatch-until
                                     connection
                                     (lambda ()
                                       (equal (elwl-xdg-popup-reposition-token
                                               popup)
                                              7))
                                     2))
                            (let ((test-object
                                   (elwl-registry-bind registry 'wl-test 1)))
                              (elwl-request test-object 'popup-done
                                            (list (cons 'popup
                                                        (elwl-xdg-popup-object
                                                         popup))))
                              (should (elwl-xdg-test--dispatch-until
                                       connection
                                       (lambda ()
                                         (elwl-xdg-popup-done-p popup))
                                       2))
                              (should (null (elwl-input-policy-grab-stack
                                             policy)))
                              (should (elwl-xdg-test--records-of-kind
                                       result-path "xdg_popup_grab")))
                            (elwl-shm-buffer-destroy popup-buffer)
                            (elwl-shm-pool-destroy popup-pool))
                          (elwl-xdg-popup-destroy popup)
                          (elwl-surface-destroy popup-surface))
                        (elwl-xdg-positioner-destroy positioner))
                      (elwl-shm-buffer-destroy parent-buffer)
                      (elwl-shm-pool-destroy parent-pool))
                    (elwl-xdg-toplevel-destroy parent)
                    (elwl-surface-destroy parent-surface)
                    (let ((positioner-size
                           (car (elwl-xdg-test--records-of-kind
                                 result-path "xdg_positioner_size")))
                          (anchor (car (elwl-xdg-test--records-of-kind
                                        result-path "xdg_positioner_anchor")))
                          (gravity (car (elwl-xdg-test--records-of-kind
                                         result-path "xdg_positioner_gravity")))
                          (constraint
                           (car (elwl-xdg-test--records-of-kind
                                 result-path "xdg_positioner_constraint")))
                          (offset (car (elwl-xdg-test--records-of-kind
                                        result-path "xdg_positioner_offset")))
                          (parent-size
                           (car (elwl-xdg-test--records-of-kind
                                 result-path
                                 "xdg_positioner_parent_size")))
                          (parent-configure
                           (car (elwl-xdg-test--records-of-kind
                                 result-path
                                 "xdg_positioner_parent_configure")))
                          (popup-records
                           (elwl-xdg-test--records-of-kind
                            result-path "xdg_popup"))
                          (configure
                           (car (elwl-xdg-test--records-of-kind
                                 result-path "xdg_popup_configure")))
                          (reposition
                           (car (elwl-xdg-test--records-of-kind
                                 result-path "xdg_popup_reposition")))
                          (done (car (elwl-xdg-test--records-of-kind
                                      result-path "xdg_popup_done")))
                          (acks (elwl-xdg-test--records-of-kind
                                 result-path "xdg_ack")))
                      (should (= (alist-get 'width positioner-size) 100))
                      (should (= (alist-get 'height positioner-size) 50))
                      (should (= (alist-get 'anchor anchor) 8))
                      (should (= (alist-get 'gravity gravity) 8))
                      (should (= (alist-get 'adjustment constraint) 3))
                      (should (= (alist-get 'x offset) 4))
                      (should (= (alist-get 'y offset) 4))
                      (should (= (alist-get 'width parent-size) 640))
                      (should (= (alist-get 'height parent-size) 480))
                      (should (= (alist-get 'serial parent-configure) 99))
                      (should (= (length popup-records) 1))
                      (should (= (alist-get 'x configure) 10))
                      (should (= (alist-get 'y configure) 20))
                      (should (= (alist-get 'width configure) 100))
                      (should (= (alist-get 'height configure) 50))
                      (should (= (alist-get 'token reposition) 7))
                      (should done)
                      (should (seq-some (lambda (record)
                                          (= (alist-get 'serial record) 101))
                                        acks))
                      (should (seq-some (lambda (record)
                                          (= (alist-get 'serial record) 102))
                                        acks)))))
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
