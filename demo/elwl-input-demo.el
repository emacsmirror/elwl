;;; elwl-input-demo.el --- live wl_seat/input smoke test -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Live smoke test for wl_seat, wl_keyboard, and wl_pointer.  It creates a
;; normal xdg toplevel, maps it, then prints keyboard and pointer events for
;; ELWL_DEMO_SECONDS.  Focus the window and type/move the pointer to exercise
;; the input path.  Run from the elwl repository:
;;
;;   FD_FAIRY_MODULE=../process-send-message/target/debug/libfd_fairy.so \
;;     emacs -Q --batch -L . -L ../process-send-message \
;;     -l demo/elwl-input-demo.el

;;; Code:

(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-shm)
(require 'elwl-output)
(require 'elwl-seat)
(require 'elwl-input-policy)
(require 'elwl-xdg)

(defvar elwl-input-demo-width 400)
(defvar elwl-input-demo-height 200)
(defvar elwl-input-demo-seconds
  (string-to-number (or (getenv "ELWL_DEMO_SECONDS") "5")))
(defvar elwl-input-demo-color #x80204080)

(defun elwl-input-demo--pump (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (condition-case err
          (elwl-dispatch connection 0.1)
        (elwl-transport-error
         (princ (format "transport error: %S\n" err))
         (setq deadline 0))))
    (funcall predicate)))

(defun elwl-input-demo--label (object)
  "Return a short label for OBJECT."
  (if (elwl-object-p object)
      (format "%s#%s"
              (elwl-object-interface object)
              (elwl-object-id object))
    (format "%S" object)))

(defun elwl-input-demo--print-event (event)
  "Print a concise representation of input EVENT."
  (pcase (plist-get event :type)
    ('key
     (princ (format "key: state=%s keycode=%s keysym=%s seq=%S target=%s\n"
                    (plist-get event :state)
                    (plist-get event :keycode)
                    (plist-get event :keysym)
                    (plist-get event :key-sequence)
                    (elwl-input-demo--label (plist-get event :target)))))
    ('pointer
     (princ (format "pointer: %s target=%s
"
                    (plist-get event :event)
                    (elwl-input-demo--label (plist-get event :target)))))))

(defun elwl-input-demo--run ()
  "Run the live input smoke test."
  (let* ((protocols (list (elwl-protocol-load-wayland)
                          (elwl-protocol-load-xdg-shell)))
         (connection (elwl-connect protocols)))
    (unwind-protect
        (let* ((registry (elwl-get-registry connection)))
          (elwl-roundtrip connection)
          (let* ((compositor (elwl-registry-bind registry 'wl-compositor 4))
                 (shm (elwl-registry-bind registry 'wl-shm 1))
                 (wm (elwl-xdg-shell-bind registry 7))
                 (seat (elwl-seat-bind registry 9))
                 (output (when (elwl-registry-find registry 'wl-output)
                           (elwl-output-bind registry 4)))
                 (surface (elwl-compositor-create-surface compositor))
                 (toplevel (elwl-xdg-create-toplevel
                            wm surface
                            :title "elwl input demo"
                            :app-id "org.example.elwl-input-demo"))
                 (pool nil)
                 (buffer nil))
            (elwl-surface-commit surface)
            (unless (elwl-input-demo--pump
                     connection
                     (lambda () (elwl-xdg-toplevel-configured-p toplevel))
                     5)
              (error "Timed out waiting for xdg configure"))
            (let* ((width (or (elwl-xdg-toplevel-width toplevel)
                              elwl-input-demo-width))
                   (height (or (elwl-xdg-toplevel-height toplevel)
                               elwl-input-demo-height)))
              (when (or (zerop width) (zerop height))
                (setq width elwl-input-demo-width
                      height elwl-input-demo-height))
              (setq pool (elwl-shm-create-pool shm (* width height 4)))
              (setq buffer (elwl-shm-pool-create-buffer pool width height))
              (elwl-shm-buffer-fill buffer elwl-input-demo-color)
              (elwl-surface-attach surface (elwl-shm-buffer-object buffer))
              (elwl-surface-damage surface 0 0 width height)
              (elwl-surface-commit surface)
              (let ((policy (elwl-input-policy-create
                             seat
                             :key-handler #'elwl-input-demo--print-event
                             :pointer-handler #'elwl-input-demo--print-event)))
                (elwl-input-policy-register-surface
                 policy surface #'elwl-input-demo--print-event)
                (princ (format "seat: name=%s capabilities=%S\n"
                               (elwl-seat-name seat)
                               (elwl-seat-capabilities seat)))
                (when output
                  (princ (format "output: name=%s scale=%s\n"
                                 (elwl-output-name output)
                                 (elwl-output-scale output))))
                (princ (format "focus the window and type/move for %s seconds\n"
                               elwl-input-demo-seconds))
                (elwl-input-demo--pump connection (lambda () nil)
                                       elwl-input-demo-seconds)))
            (elwl-shm-buffer-destroy buffer)
            (elwl-shm-pool-destroy pool)
            (elwl-xdg-toplevel-destroy toplevel)
            (elwl-surface-destroy surface)))
      (elwl-disconnect connection))))

(elwl-input-demo--run)

;;; elwl-input-demo.el ends here
