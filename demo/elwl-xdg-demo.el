;;; elwl-xdg-demo.el --- live xdg-toplevel smoke test -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Live smoke test for xdg-shell.  It creates a normal toplevel window with an
;; shm buffer, handles configure/ack, keeps it visible briefly, then destroys
;; it.  Run from the elwl repository:
;;
;;   FD_FAIRY_MODULE=../process-send-message/target/debug/libfd_fairy.so \
;;     emacs -Q --batch -L . -L ../process-send-message \
;;     -l demo/elwl-xdg-demo.el

;;; Code:

(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-shm)
(require 'elwl-xdg)

(defvar elwl-xdg-demo-width 320)
(defvar elwl-xdg-demo-height 200)
(defvar elwl-xdg-demo-seconds
  (string-to-number (or (getenv "ELWL_DEMO_SECONDS") "3")))
(defvar elwl-xdg-demo-color #x8000ff00)

(defun elwl-xdg-demo--pump (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (condition-case err
          (elwl-dispatch connection 0.1)
        (elwl-transport-error
         (princ (format "transport error: %S\n" err))
         (setq deadline 0))))
    (funcall predicate)))

(defun elwl-xdg-demo--run ()
  "Run the live xdg-toplevel smoke test."
  (let* ((protocols (list (elwl-protocol-load-wayland)
                          (elwl-protocol-load-xdg-shell)))
         (connection (elwl-connect protocols)))
    (unwind-protect
        (let* ((registry (elwl-get-registry connection)))
          (elwl-roundtrip connection)
          (let* ((compositor (elwl-registry-bind registry 'wl-compositor 4))
                 (shm (elwl-registry-bind registry 'wl-shm 1))
                 (wm (elwl-xdg-shell-bind registry 7))
                 (surface (elwl-compositor-create-surface compositor))
                 (toplevel (elwl-xdg-create-toplevel
                            wm surface
                            :title "elwl xdg demo"
                            :app-id "org.example.elwl-demo"))
                 (pool nil)
                 (buffer nil))
            (elwl-surface-commit surface)
            (unless (elwl-xdg-demo--pump
                     connection
                     (lambda () (elwl-xdg-toplevel-configured-p toplevel))
                     5)
              (error "Timed out waiting for xdg configure"))
            (let ((width (or (elwl-xdg-toplevel-width toplevel)
                             elwl-xdg-demo-width))
                  (height (or (elwl-xdg-toplevel-height toplevel)
                              elwl-xdg-demo-height)))
              (when (or (zerop width) (zerop height))
                (setq width elwl-xdg-demo-width
                      height elwl-xdg-demo-height))
              (princ (format "configure: width=%s height=%s states=%S caps=%S\n"
                             width height
                             (elwl-xdg-toplevel-states toplevel)
                             (elwl-xdg-toplevel-capabilities toplevel)))
              (setq pool (elwl-shm-create-pool shm (* width height 4)))
              (setq buffer (elwl-shm-pool-create-buffer pool width height))
              (elwl-shm-buffer-acquire buffer)
              (elwl-shm-buffer-fill buffer elwl-xdg-demo-color)
              (elwl-surface-attach surface (elwl-shm-buffer-object buffer))
              (elwl-surface-damage surface 0 0 width height)
              (elwl-surface-commit surface)
              (elwl-shm-buffer-submit buffer)
              (elwl-xdg-demo--pump
               connection
               (lambda () (not (elwl-shm-buffer-busy-p buffer)))
               2)
              (princ (format "buffer release observed: %s\n"
                             (if (elwl-shm-buffer-busy-p buffer)
                                 "no (normal while mapped)"
                               "yes")))
              ;; Positioner + popup child, parented to the mapped toplevel.
              (let* ((positioner (elwl-xdg-create-positioner wm))
                     (popup-surface
                      (elwl-compositor-create-surface compositor))
                     (popup (elwl-xdg-create-popup
                             wm popup-surface toplevel positioner))
                     (popup-pool nil)
                     (popup-buffer nil))
                (elwl-xdg-positioner-set-size positioner 120 60)
                (elwl-xdg-positioner-set-anchor-rect positioner 0 0 32 32)
                (elwl-xdg-positioner-set-anchor positioner 'bottom-right)
                (elwl-xdg-positioner-set-gravity positioner 'bottom-right)
                (elwl-xdg-positioner-set-constraint-adjustment
                 positioner '(slide-x slide-y))
                (elwl-xdg-positioner-set-offset positioner 4 4)
                (elwl-xdg-positioner-set-reactive positioner)
                (elwl-xdg-positioner-set-parent-size positioner width height)
                (elwl-surface-commit popup-surface)
                (unless (elwl-xdg-demo--pump
                         connection
                         (lambda () (elwl-xdg-popup-configured-p popup))
                         5)
                  (error "Timed out waiting for popup configure"))
                (let ((popup-width (or (elwl-xdg-popup-width popup) 120))
                      (popup-height (or (elwl-xdg-popup-height popup) 60)))
                  (when (or (zerop popup-width) (zerop popup-height))
                    (setq popup-width 120
                          popup-height 60))
                  (princ (format "popup: x=%s y=%s width=%s height=%s\n"
                                 (elwl-xdg-popup-x popup)
                                 (elwl-xdg-popup-y popup)
                                 popup-width popup-height))
                  (setq popup-pool
                        (elwl-shm-create-pool shm (* popup-width popup-height 4)))
                  (setq popup-buffer
                        (elwl-shm-pool-create-buffer
                         popup-pool popup-width popup-height))
                  (elwl-shm-buffer-fill popup-buffer #x80ff0000)
                  (elwl-surface-attach popup-surface
                                       (elwl-shm-buffer-object popup-buffer))
                  (elwl-surface-damage popup-surface 0 0
                                       popup-width popup-height)
                  (elwl-surface-commit popup-surface)
                  (elwl-xdg-demo--pump connection (lambda () nil)
                                       elwl-xdg-demo-seconds)
                  (elwl-shm-buffer-destroy popup-buffer)
                  (elwl-shm-pool-destroy popup-pool))
                (elwl-xdg-popup-destroy popup)
                (elwl-xdg-positioner-destroy positioner)
                (elwl-surface-destroy popup-surface))
              (elwl-shm-buffer-destroy buffer)
              (elwl-shm-pool-destroy pool))
            (elwl-xdg-toplevel-destroy toplevel)
            (elwl-surface-destroy surface)))
      (elwl-disconnect connection))))

(elwl-xdg-demo--run)

;;; elwl-xdg-demo.el ends here
