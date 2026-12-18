;;; elwl-pointer.el --- wl_pointer helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; A typed wrapper around wl_pointer.  It records the latest enter, motion,
;; button, and axis data, including versioned axis events.  Event translation
;; into Emacs mouse events is left to a later layer.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-object)

(cl-defstruct (elwl-pointer (:constructor elwl-pointer--make) (:copier nil))
  "A wl_pointer and its latest event state."
  (object nil :read-only t)
  (enter nil)
  (leave nil)
  (motion nil)
  (last-button nil)
  (last-axis nil)
  (axis-source nil)
  (axis-stop nil)
  (axis-discrete nil)
  (axis-value120 nil)
  (axis-relative-direction nil)
  (frame-count 0))

(defun elwl-pointer-create (object)
  "Wrap an existing wl_pointer OBJECT.
Return an `elwl-pointer'; listeners are already installed."
  (unless (and (elwl-object-p object)
               (eq (elwl-object-interface object) 'wl-pointer))
    (error "Expected a wl_pointer object, got %S" object))
  (let ((pointer (elwl-pointer--make :object object)))
    (elwl-object-add-listener
     object 'enter
     (lambda (_object arguments)
       (setf (elwl-pointer-enter pointer) arguments)))
    (elwl-object-add-listener
     object 'leave
     (lambda (_object arguments)
       (setf (elwl-pointer-leave pointer) arguments)))
    (elwl-object-add-listener
     object 'motion
     (lambda (_object arguments)
       (setf (elwl-pointer-motion pointer) arguments)))
    (elwl-object-add-listener
     object 'button
     (lambda (_object arguments)
       (setf (elwl-pointer-last-button pointer) arguments)))
    (elwl-object-add-listener
     object 'axis
     (lambda (_object arguments)
       (setf (elwl-pointer-last-axis pointer) arguments)))
    (elwl-object-add-listener
     object 'frame
     (lambda (_object _arguments)
       (cl-incf (elwl-pointer-frame-count pointer))))
    (elwl-object-add-listener
     object 'axis-source
     (lambda (_object arguments)
       (setf (elwl-pointer-axis-source pointer) arguments)))
    (elwl-object-add-listener
     object 'axis-stop
     (lambda (_object arguments)
       (setf (elwl-pointer-axis-stop pointer) arguments)))
    (elwl-object-add-listener
     object 'axis-discrete
     (lambda (_object arguments)
       (setf (elwl-pointer-axis-discrete pointer) arguments)))
    (elwl-object-add-listener
     object 'axis-value120
     (lambda (_object arguments)
       (setf (elwl-pointer-axis-value120 pointer) arguments)))
    (elwl-object-add-listener
     object 'axis-relative-direction
     (lambda (_object arguments)
       (setf (elwl-pointer-axis-relative-direction pointer) arguments)))
    pointer))

(defun elwl-pointer-add-listener (pointer event function)
  "Add FUNCTION as a listener for EVENT on POINTER."
  (elwl-object-add-listener (elwl-pointer-object pointer) event function))

(defun elwl-pointer-set-cursor (pointer serial surface hotspot-x hotspot-y)
  "Set POINTER's cursor to SURFACE at HOTSPOT-X, HOTSPOT-Y for SERIAL."
  (elwl-request (elwl-pointer-object pointer) 'set-cursor
                (list (cons 'serial serial)
                      (cons 'surface surface)
                      (cons 'hotspot-x hotspot-x)
                      (cons 'hotspot-y hotspot-y)))
  pointer)

(defun elwl-pointer-release (pointer)
  "Release POINTER."
  (elwl-object-destroy (elwl-pointer-object pointer)))

(provide 'elwl-pointer)
;;; elwl-pointer.el ends here
