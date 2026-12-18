;;; elwl-surface.el --- Wayland surfaces and frame callbacks -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; Small wl_compositor/wl_surface helpers used by the shm and layer-shell
;; modules.  Surfaces are ordinary objects; these functions only wrap the
;; common request sequences.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-object)
(require 'elwl-shm)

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

(defvar elwl-surface-before-commit-functions nil
  "Abnormal hook run with each surface before it commits.
`elwl-layer-shell' uses it to send a queued configure acknowledgement
ahead of the commit, as the protocol requires.")

(defvar elwl-surface-after-unmap-functions nil
  "Abnormal hook run with each surface that `elwl-surface-unmap' unmapped.
`elwl-layer-shell' uses it to drain the configure events that the
compositor invalidated with the unmap commit.")

(defun elwl-surface-commit (surface)
  "Commit pending state on SURFACE.
Runs `elwl-surface-before-commit-functions' first."
  (run-hook-with-args 'elwl-surface-before-commit-functions surface)
  (elwl-request surface 'commit)
  surface)

(defun elwl-surface-unmap (surface)
  "Unmap SURFACE by attaching nil and committing.
A layer surface cannot be remapped until the compositor sends a fresh
configure: reapply its size, anchors, margins and exclusive zone,
request the configure with `elwl-layer-surface-request-configure', and
present the frame from the configure listener."
  (elwl-surface-attach surface nil)
  (elwl-surface-commit surface)
  (run-hook-with-args 'elwl-surface-after-unmap-functions surface)
  surface)

(cl-defun elwl-surface-present (surface buffer &key scale damage x y)
  "Present BUFFER on SURFACE as one atomic state change.
BUFFER may be a wl_buffer object or an `elwl-shm-buffer'.  When SCALE is
non-nil it is applied before attachment and an `elwl-shm-buffer' must have
width and height divisible by SCALE.  DAMAGE is (X Y WIDTH HEIGHT); it
defaults to the full buffer in surface coordinates.  X and Y are the attach
offset.  For shm buffers, the buffer is leased if free and submitted after
commit.  Return SURFACE."
  (unless (and (elwl-object-p surface)
               (eq (elwl-object-interface surface) 'wl-surface))
    (error "Expected a wl-surface object, got %S" surface))
  (when (and scale (not (and (integerp scale) (> scale 0))))
    (error "Invalid buffer scale %S" scale))
  (let* ((shm-buffer (and (elwl-shm-buffer-p buffer) buffer))
         (object (cond
                  ((elwl-shm-buffer-p buffer)
                   (elwl-shm-buffer-object buffer))
                  ((elwl-object-p buffer) buffer)
                  ((null buffer) nil)
                  (t (error "Expected a wl-buffer or elwl-shm-buffer, got %S"
                            buffer))))
         (width (and shm-buffer (elwl-shm-buffer-width shm-buffer)))
         (height (and shm-buffer (elwl-shm-buffer-height shm-buffer)))
         (damage (or damage
                     (when shm-buffer
                       (list 0 0
                             (if scale (/ width scale) width)
                             (if scale (/ height scale) height))))))
    (when (and scale shm-buffer
               (or (/= 0 (% width scale))
                   (/= 0 (% height scale))))
      (error "Buffer %dx%d is not divisible by scale %d"
             width height scale))
    (when (and damage (not (and (listp damage) (= 4 (length damage)))))
      (error "DAMAGE must be a four-element list"))
    (when (and shm-buffer (elwl-shm-buffer-in-flight-p shm-buffer))
      (error "Buffer is already in flight"))
    (let ((acquired nil))
      (when (and shm-buffer (elwl-shm-buffer-free-p shm-buffer))
        (elwl-shm-buffer-acquire shm-buffer)
        (setq acquired t))
      (condition-case err
          (progn
            (when scale
              (elwl-surface-set-buffer-scale surface scale))
            (elwl-surface-attach surface object x y)
            (when damage
              (apply #'elwl-surface-damage surface damage))
            (elwl-surface-commit surface)
            (when shm-buffer
              (elwl-shm-buffer-submit shm-buffer))
            surface)
        (error
         (when acquired
           (elwl-shm-buffer-unlease shm-buffer))
         (signal (car err) (cdr err)))))))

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
