;;; elwl-object.el --- Wayland object identity -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Object identity, listeners, and user data.  Connection-level lifecycle
;; (id allocation, delete_id, dispatch) lives in elwl-connection.el.

;;; Code:

(require 'cl-lib)

(cl-defstruct (elwl-object (:constructor elwl-object--make) (:copier nil))
  "A client-side Wayland object."
  (connection nil :read-only t)
  (id nil :type integer :read-only t)
  (interface nil :type symbol :read-only t)
  (version 1 :type integer :read-only t)
  (listeners nil)
  (user-data nil)
  (destroyed nil))

(defun elwl-object-add-listener (object event function)
  "Call FUNCTION with (OBJECT ARGUMENTS) for EVENT on OBJECT.
Multiple listeners per event are allowed.  Return FUNCTION."
  (let* ((listeners (elwl-object-listeners object))
         (entry (assq event listeners)))
    (if entry
        (setcdr entry (cons function (cdr entry)))
      (setf (elwl-object-listeners object)
            (cons (cons event (list function)) listeners))))
  function)

(defun elwl-object-remove-listener (object event function)
  "Remove FUNCTION from EVENT listeners of OBJECT.  Return FUNCTION."
  (let ((entry (assq event (elwl-object-listeners object))))
    (when entry
      (setcdr entry (delq function (cdr entry)))))
  function)

(defun elwl-object-dispatch (object event arguments)
  "Call all EVENT listeners of OBJECT with ARGUMENTS."
  (dolist (function (cdr (assq event (elwl-object-listeners object))))
    (funcall function object arguments))
  nil)

(provide 'elwl-object)
;;; elwl-object.el ends here
