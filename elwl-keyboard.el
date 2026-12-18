;;; elwl-keyboard.el --- wl_keyboard helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; A typed wrapper around wl_keyboard.  It reads the descriptor-backed XKB
;; keymap when it arrives and records the latest key, modifier, and repeat
;; state.  `elwl-keyboard-translate-key' uses the small XKB parser in
;; elwl-xkb.el; the raw serial, time, keycode, and state remain available.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-input)
(require 'elwl-object)
(require 'elwl-xkb)

(cl-defstruct (elwl-keyboard (:constructor elwl-keyboard--make)
                             (:copier nil))
  "A wl_keyboard and its latest state."
  (object nil :read-only t)
  (keymap nil)
  (keymap-format nil)
  (keymap-table nil)
  (enter nil)
  (leave nil)
  (last-key nil)
  (modifiers nil)
  (repeat-info nil))

(defun elwl-keyboard-create (object)
  "Wrap an existing wl_keyboard OBJECT.
Return an `elwl-keyboard'; listeners are already installed."
  (unless (and (elwl-object-p object)
               (eq (elwl-object-interface object) 'wl-keyboard))
    (error "Expected a wl_keyboard object, got %S" object))
  (let ((keyboard (elwl-keyboard--make :object object)))
    (elwl-object-add-listener
     object 'keymap
     (lambda (_object arguments)
       (setf (elwl-keyboard-keymap-format keyboard)
             (alist-get 'format arguments))
       (let ((text (elwl-input--read-fd (alist-get 'fd arguments))))
         (setf (elwl-keyboard-keymap keyboard) text)
         (setf (elwl-keyboard-keymap-table keyboard)
               (when (and text
                          (eq (elwl-keyboard-keymap-format keyboard)
                              'xkb-v1))
                 (elwl-xkb-parse text))))))
    (elwl-object-add-listener
     object 'enter
     (lambda (_object arguments)
       (setf (elwl-keyboard-enter keyboard)
             (list :serial (alist-get 'serial arguments)
                   :surface (alist-get 'surface arguments)
                   :keys (elwl-input--u32-array
                          (alist-get 'keys arguments))))))
    (elwl-object-add-listener
     object 'leave
     (lambda (_object arguments)
       (setf (elwl-keyboard-leave keyboard) arguments)))
    (elwl-object-add-listener
     object 'key
     (lambda (_object arguments)
       (setf (elwl-keyboard-last-key keyboard) arguments)))
    (elwl-object-add-listener
     object 'modifiers
     (lambda (_object arguments)
       (setf (elwl-keyboard-modifiers keyboard) arguments)))
    (elwl-object-add-listener
     object 'repeat-info
     (lambda (_object arguments)
       (setf (elwl-keyboard-repeat-info keyboard) arguments)))
    keyboard))

(defun elwl-keyboard-translate-key (keyboard &optional key-event)
  "Translate KEY-EVENT, or the last key event, on KEYBOARD.
Return a plist from `elwl-xkb-translate', or nil if the keymap is unavailable."
  (let* ((event (or key-event (elwl-keyboard-last-key keyboard)))
         (keycode (and event (alist-get 'key event)))
         (table (elwl-keyboard-keymap-table keyboard)))
    (when (and table keycode)
      (elwl-xkb-translate table keycode
                          (elwl-keyboard-modifiers keyboard)))))

(defun elwl-keyboard-add-listener (keyboard event function)
  "Add FUNCTION as a listener for EVENT on KEYBOARD."
  (elwl-object-add-listener (elwl-keyboard-object keyboard) event function))

(defun elwl-keyboard-release (keyboard)
  "Release KEYBOARD."
  (elwl-object-destroy (elwl-keyboard-object keyboard)))

(provide 'elwl-keyboard)
;;; elwl-keyboard.el ends here
