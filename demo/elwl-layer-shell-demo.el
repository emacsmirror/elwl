;;; elwl-layer-shell-demo.el --- live layer-shell smoke test -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Live smoke test for the layer-shell path.  It connects to the compositor in
;; WAYLAND_DISPLAY, creates a 320x200 overlay layer surface in the top-left
;; corner, renders a solid shm buffer, waits for configure/ack and buffer
;; release, keeps the surface visible briefly, then cleans up.
;;
;; Run from the elwl repository:
;;
;;   FD_FAIRY_MODULE=../process-send-message/target/debug/libfd_fairy.so \
;;     emacs -Q --batch -L . -L ../process-send-message \
;;     -l demo/elwl-layer-shell-demo.el

;;; Code:

(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-shm)
(require 'elwl-layer-shell)

(defvar elwl-demo-width 320)
(defvar elwl-demo-height 200)
(defvar elwl-demo-seconds
  (string-to-number (or (getenv "ELWL_DEMO_SECONDS") "3")))
(defvar elwl-demo-color #x8000ff00)

(defun elwl-demo--pump (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE is true or SECONDS elapse.
Return non-nil if PREDICATE became true."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (condition-case err
          (elwl-dispatch connection 0.1)
        (elwl-transport-error
         (princ (format "transport error: %S\n" err))
         (setq deadline 0))))
    (funcall predicate)))

(defun elwl-demo--run ()
  "Run the live layer-shell smoke test."
  (let* ((protocols (list (elwl-protocol-load-wayland)
                          (elwl-protocol-load-layer-shell)))
         (connection (elwl-connect protocols))
         (configure nil)
         (released nil))
    (unwind-protect
        (let* ((registry (elwl-get-registry connection)))
          (elwl-roundtrip connection)
          (let* ((compositor (elwl-registry-bind registry 'wl-compositor 4))
                 (shm (elwl-registry-bind registry 'wl-shm 1))
                 (shell (elwl-layer-shell-bind registry 5))
                 (surface (elwl-compositor-create-surface compositor))
                 (layer (elwl-layer-shell-create
                         shell surface
                         :layer 'overlay
                         :namespace "elwl-live-test"))
                 (pool nil)
                 (buffer nil))
            (elwl-object-add-listener
             layer 'configure
             (lambda (_object arguments)
               (setq configure arguments)
               (elwl-layer-surface-ack-configure
                layer (alist-get 'serial arguments))))
            (elwl-layer-surface-set-size layer elwl-demo-width elwl-demo-height)
            (elwl-layer-surface-set-anchor layer '(top left))
            (elwl-layer-surface-set-exclusive-zone layer 0)
            (elwl-layer-surface-set-margin layer 20 0 0 20)
            (elwl-layer-surface-set-keyboard-interactivity layer 'none)
            (elwl-surface-commit surface)
            (unless (elwl-demo--pump connection (lambda () configure) 5)
              (error "Timed out waiting for layer-surface configure"))
            (princ (format "configure: serial=%s width=%s height=%s\n"
                           (alist-get 'serial configure)
                           (alist-get 'width configure)
                           (alist-get 'height configure)))
            (setq pool (elwl-shm-create-pool
                        shm (* elwl-demo-width elwl-demo-height 4)))
            (setq buffer (elwl-shm-pool-create-buffer
                          pool elwl-demo-width elwl-demo-height))
            (elwl-shm-buffer-acquire buffer)
            (elwl-shm-buffer-fill buffer elwl-demo-color)
            (elwl-surface-attach surface (elwl-shm-buffer-object buffer))
            (elwl-surface-damage surface 0 0 elwl-demo-width elwl-demo-height)
            (elwl-surface-commit surface)
            (elwl-shm-buffer-submit buffer)
            ;; A mapped layer surface may keep its only buffer referenced, so
            ;; this is diagnostic rather than a hard requirement.
            (setq released
                  (elwl-demo--pump
                   connection
                   (lambda () (not (elwl-shm-buffer-busy-p buffer)))
                   2))
            (princ (format "buffer release observed: %s\n"
                           (if released "yes" "no (normal while mapped)")))
            (elwl-demo--pump connection
                             (lambda () nil)
                             elwl-demo-seconds)
            (elwl-shm-buffer-destroy buffer)
            (elwl-shm-pool-destroy pool)
            (elwl-layer-surface-destroy layer)
            (elwl-surface-destroy surface)))
      (elwl-disconnect connection))))

(elwl-demo--run)

;;; elwl-layer-shell-demo.el ends here
