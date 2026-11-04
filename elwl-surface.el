;;; elwl-surface.el --- Wayland surfaces and frame callbacks -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Small wl_compositor/wl_surface helpers used by the shm and layer-shell
;; modules.  Surfaces are ordinary objects; these functions only wrap the
;; common request sequences.

;;; Code:

(require 'elwl-connection)
(require 'elwl-object)

(defun elwl-compositor-create-surface (compositor)
  "Create a wl_surface from COMPOSITOR and return it."
  (let* ((connection (elwl-object-connection compositor))
         (surface (elwl-object-create connection 'wl-surface
                                         (elwl-object-version compositor))))
    (elwl-request compositor 'create-surface (list (cons 'id surface)))
    surface))

(defun elwl-surface-attach (surface buffer &optional x y)
  "Attach BUFFER to SURFACE at X, Y.
BUFFER may be nil to detach the current buffer."
  (elwl-request surface 'attach
                (list (cons 'buffer buffer)
                      (cons 'x (or x 0))
                      (cons 'y (or y 0))))
  surface)

(defun elwl-surface-damage (surface x y width height)
  "Mark the rectangle X, Y, WIDTH, HEIGHT of SURFACE dirty."
  (elwl-request surface 'damage
                (list (cons 'x x) (cons 'y y)
                      (cons 'width width) (cons 'height height)))
  surface)

(defun elwl-surface-commit (surface)
  "Commit pending state on SURFACE."
  (elwl-request surface 'commit)
  surface)

(defun elwl-surface-set-buffer-scale (surface scale)
  "Set SURFACE's buffer scale to SCALE.
Requires wl_surface version 3 or newer.  Buffer dimensions are logical
dimensions times SCALE; damage remains in surface coordinates."
  (when (< (elwl-object-version surface) 3)
    (error "Buffer scale requires wl_surface version 3"))
  (elwl-request surface 'set-buffer-scale (list (cons 'scale scale)))
  surface)

(defun elwl-surface-destroy (surface)
  "Destroy SURFACE."
  (elwl-object-destroy surface))

(defun elwl-surface-frame-callback (surface function)
  "Request a frame callback on SURFACE and call FUNCTION with its arguments.
FUNCTION is called as (FUNCTION CALLBACK ARGUMENTS).  Return the callback
object, which the server releases after the event."
  (let ((callback (elwl-object-create
                   (elwl-object-connection surface) 'wl-callback)))
    (when function
      (elwl-object-add-listener callback 'done function))
    (elwl-request surface 'frame (list (cons 'callback callback)))
    callback))

(provide 'elwl-surface)
;;; elwl-surface.el ends here
