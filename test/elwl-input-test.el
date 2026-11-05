;;; elwl-input-test.el --- W4 seat/input/output tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; W4 tests for wl_output, wl_seat, wl_keyboard (including the keymap fd),
;; and wl_pointer.  They use the Python fixture server and fd-fairy.

;;; Code:

(require 'ert)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-output)
(require 'elwl-seat)
(require 'elwl-keyboard)
(require 'elwl-pointer)
(require 'elwl-input-policy)

(defconst elwl-input-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst elwl-input-test--fixture
  (expand-file-name "fixtures/fixture_wayland_server.py"
                    elwl-input-test--directory))

(defconst elwl-input-test--protocol-file
  (expand-file-name "fixtures/wayland-core.xml"
                    elwl-input-test--directory))

(defvar elwl-input-test--protocols
  (list (elwl-protocol-load-file elwl-input-test--protocol-file)))

(defun elwl-input-test--start-server (socket-path result-path)
  "Start the fixture server on SOCKET-PATH and RESULT-PATH."
  (make-process
   :name "elwl-input-fixture"
   :command (list "python3" elwl-input-test--fixture socket-path result-path)
   :connection-type 'pipe
   :noquery t
   :buffer (generate-new-buffer " *elwl-input-fixture*")))

(defun elwl-input-test--wait-for (predicate seconds)
  "Wait up to SECONDS for PREDICATE."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defmacro elwl-input-test--with-server (socket-path result-path &rest body)
  "Run BODY with a fixture server."
  (declare (indent 2))
  `(let ((server (elwl-input-test--start-server ,socket-path ,result-path)))
     (unwind-protect
         (progn
           (should (elwl-input-test--wait-for
                    (lambda () (file-exists-p ,socket-path)) 5))
           ,@body)
       (when (process-live-p server)
         (delete-process server)))))

(defun elwl-input-test--connect (socket-path)
  "Connect to the fixture on SOCKET-PATH."
  (elwl-connect elwl-input-test--protocols socket-path))

(defun elwl-input-test--pump (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (elwl-dispatch connection 0.1)))
  (funcall predicate))

(ert-deftest elwl-output-events ()
  "wl_output geometry, mode, scale, name, and description are recorded."
  (let* ((directory (make-temp-file "elwl-input-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-input-test--with-server socket-path result-path
          (let ((connection (elwl-input-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let ((output (elwl-output-bind registry 4)))
                    (should (elwl-input-test--pump
                             connection
                             (lambda () (elwl-output-done output))
                             2))
                    (should (equal (elwl-output-name output) "HDMI-A-1"))
                    (should (equal (elwl-output-description output)
                                   "Test Output"))
                    (should (= (elwl-output-scale output) 2))
                    (let ((geometry (elwl-output-geometry output)))
                      (should (= (plist-get geometry :physical-width) 600))
                      (should (= (plist-get geometry :physical-height) 340))
                      (should (eq (plist-get geometry :subpixel) 'none))
                      (should (eq (plist-get geometry :transform) 'normal))
                      (should (equal (plist-get geometry :make) "Test Make"))
                      (should (equal (plist-get geometry :model) "Model X")))
                    (let ((mode (car (elwl-output-modes output))))
                      (should (= (plist-get mode :width) 2560))
                      (should (= (plist-get mode :height) 1440))
                      (should (= (plist-get mode :refresh) 60000))
                      (should (memq 'current (plist-get mode :flags))))
                    (elwl-output-release output)))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-seat-keyboard-keymap-and-events ()
  "A seat has capabilities/name and a keyboard keymap fd plus key state."
  (let* ((directory (make-temp-file "elwl-input-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-input-test--with-server socket-path result-path
          (let ((connection (elwl-input-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (_surface (elwl-compositor-create-surface compositor))
                         (seat (elwl-seat-bind registry 9)))
                    (elwl-roundtrip connection)
                    (should (equal (elwl-seat-name seat) "seat0"))
                    (should (memq 'pointer (elwl-seat-capabilities seat)))
                    (should (memq 'keyboard (elwl-seat-capabilities seat)))
                    (let ((keyboard (elwl-seat-get-keyboard seat)))
                      (should (elwl-input-test--pump
                               connection
                               (lambda ()
                                 (and (elwl-keyboard-keymap keyboard)
                                      (elwl-keyboard-last-key keyboard)))
                               2))
                      (should (string-match-p
                               "xkb_keymap"
                               (elwl-keyboard-keymap keyboard)))
                      (should (eq (elwl-keyboard-keymap-format keyboard)
                                  'xkb-v1))
                      (should (= (alist-get 'key
                                            (elwl-keyboard-last-key keyboard))
                                 30))
                      (should (eq (alist-get 'state
                                             (elwl-keyboard-last-key keyboard))
                                  'pressed))
                      (should (= (alist-get
                                  'mods-depressed
                                  (elwl-keyboard-modifiers keyboard))
                                 1))
                      (should (= (alist-get 'rate
                                            (elwl-keyboard-repeat-info keyboard))
                                 25))
                      (should (= (alist-get 'delay
                                            (elwl-keyboard-repeat-info keyboard))
                                 600))
                      (elwl-keyboard-release keyboard))
                  (elwl-seat-release seat)))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-seat-pointer-events ()
  "A pointer records enter, motion, button, axis, and frame events."
  (let* ((directory (make-temp-file "elwl-input-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-input-test--with-server socket-path result-path
          (let ((connection (elwl-input-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (_surface (elwl-compositor-create-surface compositor))
                         (seat (elwl-seat-bind registry 9)))
                    (elwl-roundtrip connection)
                    (let ((pointer (elwl-seat-get-pointer seat)))
                      (should (elwl-input-test--pump
                               connection
                               (lambda ()
                                 (> (elwl-pointer-frame-count pointer) 0))
                               2))
                      (should (= (alist-get
                                  'surface-x (elwl-pointer-enter pointer))
                                 10.5))
                      (should (= (alist-get
                                  'surface-y (elwl-pointer-enter pointer))
                                 20.5))
                      (should (= (alist-get
                                  'surface-x (elwl-pointer-motion pointer))
                                 11.5))
                      (should (= (alist-get
                                  'surface-y (elwl-pointer-motion pointer))
                                 21.5))
                      (should (= (alist-get
                                  'button (elwl-pointer-last-button pointer))
                                 272))
                      (should (eq (alist-get
                                   'state (elwl-pointer-last-button pointer))
                                  'pressed))
                      (should (= (alist-get
                                  'value (elwl-pointer-last-axis pointer))
                                 15.0))
                      (should (eq (alist-get
                                   'axis (elwl-pointer-last-axis pointer))
                                  'vertical-scroll))
                      (should (eq (alist-get
                                   'axis-source
                                   (elwl-pointer-axis-source pointer))
                                  'wheel))
                      (should (= (alist-get
                                  'discrete
                                  (elwl-pointer-axis-discrete pointer))
                                 1))
                      (should (= (alist-get
                                  'value120
                                  (elwl-pointer-axis-value120 pointer))
                                 120))
                      (should (eq (alist-get
                                   'direction
                                   (elwl-pointer-axis-relative-direction
                                    pointer))
                                  'identical))
                      (elwl-pointer-release pointer))
                  (elwl-seat-release seat)))
              (elwl-disconnect connection))))
      (delete-directory directory t))))


(ert-deftest elwl-input-focus-and-grab-redirection ()
  "Fixture-driven focus changes and keyboard/pointer grab redirection."
  (let* ((directory (make-temp-file "elwl-input-policy-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-input-test--with-server socket-path result-path
          (let ((connection (elwl-input-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (surface-a (elwl-compositor-create-surface compositor))
                         (surface-b (elwl-compositor-create-surface compositor))
                         (test-object (elwl-registry-bind
                                       registry 'wl-test 1))
                         (seat (elwl-seat-bind registry 9))
                         (policy (elwl-input-policy-create seat))
                         (keyboard (elwl-seat-keyboard seat))
                         (pointer (elwl-seat-pointer seat))
                         (keyboard-object (elwl-keyboard-object keyboard))
                         (pointer-object (elwl-pointer-object pointer))
                         (events nil)
                         (handler-a (lambda (event)
                                      (push (list 'a event) events)))
                         (handler-b (lambda (event)
                                      (push (list 'b event) events))))
                    ;; Consume the initial get_keyboard/get_pointer events.
                    (elwl-input-test--pump
                     connection
                     (lambda () (elwl-keyboard-keymap keyboard))
                     2)
                    (setq events nil)
                    (elwl-input-policy-register-surface
                     policy surface-a handler-a)
                    (elwl-input-policy-register-surface
                     policy surface-b handler-b)

                    ;; Keyboard focus A.
                    (elwl-request test-object 'kb-enter
                                  (list (cons 'keyboard keyboard-object)
                                        (cons 'surface surface-a)
                                        (cons 'serial 10)))
                    (should (elwl-input-test--pump
                             connection
                             (lambda ()
                               (eq (elwl-input-policy-keyboard-focus policy)
                                   surface-a))
                             2))
                    (elwl-request test-object 'kb-key
                                  (list (cons 'keyboard keyboard-object)
                                        (cons 'serial 11)
                                        (cons 'time 100)
                                        (cons 'key 30)
                                        (cons 'state 'pressed)))
                    (should (elwl-input-test--pump
                             connection (lambda () events) 2))
                    (should (eq (caar events) 'a))

                    ;; Keyboard focus changes to B.
                    (setq events nil)
                    (elwl-request test-object 'kb-enter
                                  (list (cons 'keyboard keyboard-object)
                                        (cons 'surface surface-b)
                                        (cons 'serial 12)))
                    (should (elwl-input-test--pump
                             connection
                             (lambda ()
                               (eq (elwl-input-policy-keyboard-focus policy)
                                   surface-b))
                             2))
                    (elwl-request test-object 'kb-key
                                  (list (cons 'keyboard keyboard-object)
                                        (cons 'serial 13)
                                        (cons 'time 101)
                                        (cons 'key 31)
                                        (cons 'state 'pressed)))
                    (should (elwl-input-test--pump
                             connection (lambda () events) 2))
                    (should (eq (caar events) 'b))

                    ;; Grab A while focused on B.
                    (setq events nil)
                    (elwl-input-policy-grab policy surface-a)
                    (elwl-request test-object 'kb-key
                                  (list (cons 'keyboard keyboard-object)
                                        (cons 'serial 14)
                                        (cons 'time 102)
                                        (cons 'key 32)
                                        (cons 'state 'pressed)))
                    (should (elwl-input-test--pump
                             connection (lambda () events) 2))
                    (should (eq (caar events) 'a))
                    (elwl-input-policy-ungrab policy)

                    ;; Releasing the grab exposes focus B again.
                    (setq events nil)
                    (elwl-request test-object 'kb-key
                                  (list (cons 'keyboard keyboard-object)
                                        (cons 'serial 15)
                                        (cons 'time 103)
                                        (cons 'key 33)
                                        (cons 'state 'pressed)))
                    (should (elwl-input-test--pump
                             connection (lambda () events) 2))
                    (should (eq (caar events) 'b))

                    ;; Pointer focus A.
                    (elwl-request test-object 'ptr-enter
                                  (list (cons 'pointer pointer-object)
                                        (cons 'surface surface-a)
                                        (cons 'serial 20)
                                        (cons 'x 1.5)
                                        (cons 'y 2.5)))
                    (should (elwl-input-test--pump
                             connection
                             (lambda ()
                               (eq (elwl-input-policy-pointer-focus policy)
                                   surface-a))
                             2))
                    (setq events nil)
                    (elwl-request test-object 'ptr-button
                                  (list (cons 'pointer pointer-object)
                                        (cons 'serial 21)
                                        (cons 'time 104)
                                        (cons 'button 272)
                                        (cons 'state 'pressed)))
                    (should (elwl-input-test--pump
                             connection (lambda () events) 2))
                    (should (eq (caar events) 'a))

                    ;; Pointer grab B redirects while focus remains A.
                    (setq events nil)
                    (elwl-input-policy-grab policy surface-b)
                    (elwl-request test-object 'ptr-button
                                  (list (cons 'pointer pointer-object)
                                        (cons 'serial 22)
                                        (cons 'time 105)
                                        (cons 'button 272)
                                        (cons 'state 'pressed)))
                    (should (elwl-input-test--pump
                             connection (lambda () events) 2))
                    (should (eq (caar events) 'b))
                    (elwl-input-policy-ungrab policy)
                    (setq events nil)
                    (elwl-request test-object 'ptr-button
                                  (list (cons 'pointer pointer-object)
                                        (cons 'serial 23)
                                        (cons 'time 106)
                                        (cons 'button 272)
                                        (cons 'state 'pressed)))
                    (should (elwl-input-test--pump
                             connection (lambda () events) 2))
                    (should (eq (caar events) 'a)))
                (elwl-disconnect connection))))
      (delete-directory directory t)))))


(ert-deftest elwl-output-bind-global-and-all ()
  "Multiple outputs can be enumerated and bound individually."
  (let* ((directory (make-temp-file "elwl-out-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-input-test--with-server socket-path result-path
          (let ((connection (elwl-input-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (should (= (length (elwl-registry-find-all
                                      registry 'wl-output))
                             2))
                  (let ((outputs (elwl-output-bind-all registry 4)))
                    (should (= (length outputs) 2))
                    (should (cl-every #'elwl-output-p outputs)))
                  (let ((synced (elwl-output-sync registry)))
                    (should (= (length synced) 2))
                    (should (eq (car synced) (car (elwl-output-sync registry)))))
                  (let* ((global (car (elwl-registry-find-all
                                       registry 'wl-output)))
                         (output (elwl-output-bind-global registry global 4)))
                    (should (= (elwl-object-version
                                (elwl-output-object output)) 4)))
                  (let ((events nil)
                        (test (elwl-registry-bind registry 'wl-test 1)))
                    (elwl-output-watch
                     registry
                     (lambda (action output)
                       (push (list action (elwl-output-name output)) events)))
                    (should (= (length (elwl-output-list registry)) 2))
                    (elwl-request test 'remove-global '((name . 8)))
                    (should (elwl-input-test--pump
                             connection
                             (lambda ()
                               (seq-some (lambda (event) (eq (car event) 'removed))
                                         events))
                             2))
                    (should (= (length (elwl-output-list registry)) 1))
                    (setq events nil)
                    (elwl-request test 'add-global
                                  (list (cons 'name 9)
                                        (cons 'interface "wl_output")
                                        (cons 'version 4)))
                    (should (elwl-input-test--pump
                             connection
                             (lambda ()
                               (seq-some (lambda (event) (eq (car event) 'added))
                                         events))
                             2))
                    (should (= (length (elwl-output-list registry)) 2))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(provide 'elwl-input-test)
;;; elwl-input-test.el ends here
