;;; elwl-object.el --- Wayland object identity -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Minimal object identity used by the wire layer.  The connection layer will
;; add lifecycle, listeners, and user data in W1.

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

(provide 'elwl-object)
;;; elwl-object.el ends here
