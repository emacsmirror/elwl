;;; elwl-layer-bar-demo.el --- full-width layer-shell bar demo -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Live full-width status-bar demo.  It creates a layer surface with
;; set_size(0, height) and top|left|right anchors, lets the compositor choose
;; the width in configure, then renders a solid shm buffer across that width.
;;
;; Run from the elwl repository:
;;
;;   FD_FAIRY_MODULE=../process-send-message/target/debug/libfd_fairy.so \
;;     emacs -Q --batch -L . -L ../process-send-message \
;;     -l demo/elwl-layer-bar-demo.el

;;; Code:

(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-shm)
(require 'elwl-layer-shell)

(defvar elwl-bar-demo-height
  (string-to-number (or (getenv "ELWL_BAR_HEIGHT") "30")))
(defvar elwl-bar-demo-seconds
  (string-to-number (or (getenv "ELWL_DEMO_SECONDS") "3")))
(defvar elwl-bar-demo-color #x80204080)

(defun elwl-bar-demo--pump (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE is true or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (condition-case err
          (elwl-dispatch connection 0.1)
        (elwl-transport-error
         (princ (format "transport error: %S\n" err))
         (setq deadline 0))))
    (funcall predicate)))

(defun elwl-bar-demo--run ()
  "Run the live full-width layer-shell bar demo."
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
                         :layer 'top
                         :namespace "elwl-bar-demo"))
                 (pool nil)
                 (buffer nil)
                 (width nil)
                 (height nil))
            (elwl-object-add-listener
             layer 'configure
             (lambda (_object arguments)
               (setq configure arguments)
               (elwl-layer-surface-ack-configure
                layer (alist-get 'serial arguments))))
            (elwl-layer-surface-set-size layer 0 elwl-bar-demo-height)
            (elwl-layer-surface-set-anchor layer '(top left right))
            (elwl-layer-surface-set-exclusive-zone layer elwl-bar-demo-height)
            (elwl-layer-surface-set-margin layer 0 0 0 0)
            (elwl-layer-surface-set-keyboard-interactivity layer 'none)
            (elwl-layer-surface-set-layer layer 'top)
            (elwl-surface-commit surface)
            (unless (elwl-bar-demo--pump connection (lambda () configure) 5)
              (error "Timed out waiting for layer-surface configure"))
            (setq width (or (alist-get 'width configure) 800)
                  height (or (alist-get 'height configure) elwl-bar-demo-height))
            (when (zerop width)
              (setq width 800))
            (when (zerop height)
              (setq height elwl-bar-demo-height))
            (princ (format "bar configure: serial=%s width=%s height=%s anchors=top|left|right\n"
                           (alist-get 'serial configure) width height))
            (setq pool (elwl-shm-create-pool shm (* width height 4)))
            (setq buffer (elwl-shm-pool-create-buffer pool width height))
            (elwl-shm-buffer-acquire buffer)
            (elwl-shm-buffer-fill buffer elwl-bar-demo-color)
            (elwl-surface-attach surface (elwl-shm-buffer-object buffer))
            (elwl-surface-damage surface 0 0 width height)
            (elwl-surface-commit surface)
            (elwl-shm-buffer-submit buffer)
            (princ (format "bar buffer: %sx%s, pool=%s bytes\n"
                           width height (* width height 4)))
            ;; A mapped layer surface may keep its only buffer referenced.
            (setq released
                  (elwl-bar-demo--pump
                   connection
                   (lambda () (elwl-shm-buffer-free-p buffer))
                   2))
            (princ (format "buffer release observed: %s\n"
                           (if released "yes" "no (normal while mapped)")))
            (elwl-bar-demo--pump connection (lambda () nil)
                                 elwl-bar-demo-seconds)
            (elwl-shm-buffer-destroy buffer)
            (elwl-shm-pool-destroy pool)
            (elwl-layer-surface-destroy layer)
            (elwl-surface-destroy surface)))
      (elwl-disconnect connection))))

(elwl-bar-demo--run)

;;; elwl-layer-bar-demo.el ends here
