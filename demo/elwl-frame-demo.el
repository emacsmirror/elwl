;;; elwl-frame-demo.el --- frame-scheduled animation demo -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Live animation demo using the frame scheduler and two alternating shm
;; buffers.  It creates an xdg toplevel and changes its color on compositor
;; frame callbacks.  Run from the elwl repository:
;;
;;   FD_FAIRY_MODULE=../process-send-message/target/debug/libfd_fairy.so \
;;     emacs -Q --batch -L . -L ../process-send-message \
;;     -l demo/elwl-frame-demo.el

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-shm)
(require 'elwl-frame)
(require 'elwl-xdg)

(defvar elwl-frame-demo-width 320)
(defvar elwl-frame-demo-height 200)
(defvar elwl-frame-demo-seconds
  (string-to-number (or (getenv "ELWL_DEMO_SECONDS") "3")))

(defun elwl-frame-demo--pump (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (condition-case err
          (elwl-dispatch connection 0.05)
        (elwl-transport-error
         (princ (format "transport error: %S\n" err))
         (setq deadline 0))
        (elwl-protocol-error
         (princ (format "protocol error: %S\n" err))
         (setq deadline 0))))
    (funcall predicate)))

(defun elwl-frame-demo--color (frame)
  "Return an ARGB color for FRAME."
  (logior #x80000000
          (logand #xffffff (* 17 (logand frame #xff)))))

(defun elwl-frame-demo--run ()
  "Run the live frame scheduler animation demo."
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
                            :title "elwl frame demo"
                            :app-id "org.example.elwl-frame-demo"))
                 (width elwl-frame-demo-width)
                 (height elwl-frame-demo-height)
                 (pools nil)
                 (buffers nil)
                 (scheduler nil)
                 (frames 0))
            (elwl-surface-commit surface)
            (unless (elwl-frame-demo--pump
                     connection
                     (lambda () (elwl-xdg-toplevel-configured-p toplevel))
                     5)
              (error "Timed out waiting for xdg configure"))
            (setq width (or (elwl-xdg-toplevel-width toplevel) width)
                  height (or (elwl-xdg-toplevel-height toplevel) height))
            (when (or (zerop width) (zerop height))
              (setq width elwl-frame-demo-width
                    height elwl-frame-demo-height))
            (setq pools
                  (list (elwl-shm-create-pool shm (* width height 4))
                        (elwl-shm-create-pool shm (* width height 4))))
            (setq buffers
                  (cl-loop for pool in pools
                           collect (elwl-shm-pool-create-buffer
                                    pool width height)))
            ;; Fresh buffers start busy in the current shm API; the second has
            ;; never been submitted, so make it available immediately.
            (setf (elwl-shm-buffer-busy (cadr buffers)) nil)
            (elwl-surface-attach surface
                                 (elwl-shm-buffer-object (car buffers)))
            (elwl-surface-damage surface 0 0 width height)
            (elwl-surface-commit surface)
            (setq scheduler
                  (elwl-frame-start
                   surface
                   (lambda (_surface _elapsed)
                     ;; wl_surface.frame is associated with the next commit;
                     ;; request it before committing the new buffer.
                     (elwl-frame-request scheduler)
                     (let ((buffer
                            (cl-find-if
                             (lambda (candidate)
                               (not (elwl-shm-buffer-busy-p candidate)))
                             buffers)))
                       (when buffer
                         (setf (elwl-shm-buffer-busy buffer) t)
                         (elwl-shm-buffer-fill buffer
                                               (elwl-frame-demo--color frames))
                         (elwl-surface-attach
                          surface (elwl-shm-buffer-object buffer))
                         (elwl-surface-damage surface 0 0 width height)
                         (elwl-surface-commit surface)
                         (cl-incf frames))))))
            ;; The first frame request needs a commit to become effective.
            (elwl-surface-commit surface)
            (elwl-frame-demo--pump connection (lambda () nil)
                                   elwl-frame-demo-seconds)
            (princ (format "frames rendered: %s\n" frames))
            (elwl-frame-stop scheduler)
            (elwl-shm-buffer-destroy (car buffers))
            (elwl-shm-buffer-destroy (cadr buffers))
            (dolist (pool pools)
              (elwl-shm-pool-destroy pool))
            (elwl-xdg-toplevel-destroy toplevel)
            (elwl-surface-destroy surface)))
      (elwl-disconnect connection))))

(elwl-frame-demo--run)

;;; elwl-frame-demo.el ends here
