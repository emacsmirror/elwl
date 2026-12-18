;;; elwl-output.el --- wl_output helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; A small typed wrapper around wl_output.  It records geometry, modes, scale,
;; name, and description as events arrive; the underlying object still accepts
;; arbitrary listeners through `elwl-object-add-listener'.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-input)
(require 'elwl-object)
(require 'elwl-registry)

(cl-defstruct (elwl-output (:constructor elwl-output--make) (:copier nil))
  "A wl_output and its announced properties."
  (object nil :read-only t)
  (geometry nil)
  (modes nil)
  (scale 1)
  (name nil)
  (description nil)
  (done nil))

(defun elwl-output--wrap (object)
  "Wrap a bound wl_output OBJECT in an `elwl-output'."
  (let ((output (elwl-output--make :object object)))
    (elwl-object-add-listener
     object 'geometry
     (lambda (_object arguments)
       (setf (elwl-output-geometry output)
             (list :x (alist-get 'x arguments)
                   :y (alist-get 'y arguments)
                   :physical-width (alist-get 'physical-width arguments)
                   :physical-height (alist-get 'physical-height arguments)
                   :subpixel (alist-get 'subpixel arguments)
                   :make (alist-get 'make arguments)
                   :model (alist-get 'model arguments)
                   :transform (alist-get 'transform arguments)))))
    (elwl-object-add-listener
     object 'mode
     (lambda (_object arguments)
       (push (list :flags (alist-get 'flags arguments)
                   :width (alist-get 'width arguments)
                   :height (alist-get 'height arguments)
                   :refresh (alist-get 'refresh arguments))
             (elwl-output-modes output))))
    (elwl-object-add-listener
     object 'scale
     (lambda (_object arguments)
       (setf (elwl-output-scale output)
             (alist-get 'factor arguments))))
    (elwl-object-add-listener
     object 'name
     (lambda (_object arguments)
       (setf (elwl-output-name output)
             (alist-get 'name arguments))))
    (elwl-object-add-listener
     object 'description
     (lambda (_object arguments)
       (setf (elwl-output-description output)
             (alist-get 'description arguments))))
    (elwl-object-add-listener
     object 'done
     (lambda (_object _arguments)
       (setf (elwl-output-done output) t)))
    output))

(defun elwl-output-bind (registry &optional version)
  "Bind the first wl_output from REGISTRY and return an `elwl-output'.
Optional VERSION is the wl_output version to bind."
  (elwl-output--wrap (elwl-registry-bind registry 'wl-output version)))

(defun elwl-output-bind-global (registry global &optional version)
  "Bind a specific wl_output GLOBAL from REGISTRY.
Optional VERSION is the wl_output version to bind."
  (elwl-output--wrap
   (elwl-registry-bind-global registry global version)))

(defun elwl-output-bind-all (registry &optional version)
  "Bind all wl_output globals on REGISTRY and return their wrappers.
Optional VERSION is the wl_output version to bind."
  (mapcar (lambda (global)
            (elwl-output-bind-global registry global version))
          (elwl-registry-find-all registry 'wl-output)))

(defun elwl-output-list (registry)
  "Return currently tracked output wrappers for REGISTRY without binding."
  (let ((connection (elwl-object-connection registry)))
    (mapcar #'cdr (gethash registry (elwl-connection-outputs connection)))))

(defun elwl-output-sync (registry &optional callback)
  "Bind new wl_output globals for REGISTRY and release removed ones.
CALLBACK, when non-nil, is called as (CALLBACK ACTION OUTPUT), where ACTION is
`added' or `removed'.  Existing wrappers are reused.  Return the current list."
  (let* ((connection (elwl-object-connection registry))
         (known (gethash registry (elwl-connection-outputs connection)))
         (globals (elwl-registry-find-all registry 'wl-output))
         (names (mapcar (lambda (global) (plist-get global :name)) globals))
         (current nil))
    (dolist (entry known)
      (unless (memq (car entry) names)
        (elwl-output-release (cdr entry))
        (when callback (funcall callback 'removed (cdr entry)))))
    (dolist (global globals)
      (let* ((name (plist-get global :name))
             (entry (assq name known)))
        (if entry
            (push entry current)
          (let ((output (elwl-output-bind-global registry global)))
            (push (cons name output) current)
            (when callback (funcall callback 'added output))))))
    (setq current (nreverse current))
    (puthash registry current (elwl-connection-outputs connection))
    (mapcar #'cdr current)))

(defun elwl-output--watch-sync (registry callback)
  "Sync outputs for REGISTRY after its listener has updated globals.
CALLBACK is passed to `elwl-output-sync'."
  (run-at-time
   0 nil
   (lambda ()
     (when (elwl-connection-live-p (elwl-object-connection registry))
       (elwl-output-sync registry callback)))))

(defun elwl-output-watch (registry &optional callback)
  "Synchronize outputs on REGISTRY for global/global-remove events.
Call once per REGISTRY; CALLBACK is passed to `elwl-output-sync', which is
called immediately and then on later events.  Event-driven syncs are deferred
to the next timer tick so the registry updates its globals table first.
Initial `added' callbacks run before wl_output.name/done events."
  (elwl-object-add-listener
   registry 'global
   (lambda (_object _arguments)
     (elwl-output--watch-sync registry callback)))
  (elwl-object-add-listener
   registry 'global-remove
   (lambda (_object _arguments)
     (elwl-output--watch-sync registry callback)))
  (elwl-output-sync registry callback))

(defun elwl-output-release (output)
  "Release OUTPUT."
  (elwl-object-destroy (elwl-output-object output)))

(provide 'elwl-output)
;;; elwl-output.el ends here
