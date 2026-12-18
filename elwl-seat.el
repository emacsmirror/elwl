;;; elwl-seat.el --- wl_seat helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; wl_seat bind and device creation.  A seat owns its capability set and
;; lazily-created wl_keyboard/wl_pointer wrappers.  Touch objects are returned
;; raw for now; touch event translation is not implemented.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-input)
(require 'elwl-keyboard)
(require 'elwl-object)
(require 'elwl-pointer)
(require 'elwl-registry)

(cl-defstruct (elwl-seat (:constructor elwl-seat--make) (:copier nil))
  "A wl_seat and its input devices."
  (object nil :read-only t)
  (name nil)
  (capabilities nil)
  (keyboard nil)
  (pointer nil)
  (touch nil))

(defun elwl-seat-bind (registry &optional version)
  "Bind wl_seat from REGISTRY and return an `elwl-seat' with optional VERSION."
  (let* ((object (elwl-registry-bind registry 'wl-seat version))
         (seat (elwl-seat--make :object object)))
    (elwl-object-add-listener
     object 'name
     (lambda (_object arguments)
       (setf (elwl-seat-name seat) (alist-get 'name arguments))))
    (elwl-object-add-listener
     object 'capabilities
     (lambda (_object arguments)
       (setf (elwl-seat-capabilities seat)
             (alist-get 'capabilities arguments))))
    seat))

(defun elwl-seat-get-keyboard (seat)
  "Return SEAT's wl_keyboard wrapper, creating it on first use."
  (or (elwl-seat-keyboard seat)
      (let* ((seat-object (elwl-seat-object seat))
             (connection (elwl-object-connection seat-object))
             (object (elwl-object-create connection 'wl-keyboard
                                         (elwl-object-version seat-object)))
             (keyboard (elwl-keyboard-create object)))
        (elwl-request seat-object 'get-keyboard (list (cons 'id object)))
        (setf (elwl-seat-keyboard seat) keyboard)
        keyboard)))

(defun elwl-seat-get-pointer (seat)
  "Return SEAT's wl_pointer wrapper, creating it on first use."
  (or (elwl-seat-pointer seat)
      (let* ((seat-object (elwl-seat-object seat))
             (connection (elwl-object-connection seat-object))
             (object (elwl-object-create connection 'wl-pointer
                                         (elwl-object-version seat-object)))
             (pointer (elwl-pointer-create object)))
        (elwl-request seat-object 'get-pointer (list (cons 'id object)))
        (setf (elwl-seat-pointer seat) pointer)
        pointer)))

(defun elwl-seat-get-touch (seat)
  "Create and return a raw wl_touch object for SEAT.
Touch handling is not wrapped yet; use `elwl-object-add-listener' on the
returned object."
  (or (elwl-seat-touch seat)
      (let* ((seat-object (elwl-seat-object seat))
             (connection (elwl-object-connection seat-object))
             (object (elwl-object-create connection 'wl-touch
                                         (elwl-object-version seat-object))))
        (elwl-request seat-object 'get-touch (list (cons 'id object)))
        (setf (elwl-seat-touch seat) object)
        object)))

(defun elwl-seat-release (seat)
  "Release SEAT's wl_seat object."
  (elwl-object-destroy (elwl-seat-object seat)))

(provide 'elwl-seat)
;;; elwl-seat.el ends here
