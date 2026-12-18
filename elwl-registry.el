;;; elwl-registry.el --- Wayland registry and globals -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; W1 registry support: obtain the wl_registry, track global/global_remove,
;; and bind globals to client objects.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)

(defun elwl-registry--wire-name (interface)
  "Return the wire interface name for INTERFACE (symbol or string)."
  (if (symbolp interface)
      (string-replace "-" "_" (symbol-name interface))
    interface))

(defun elwl-registry--symbol (interface)
  "Return the Lisp symbol for wire INTERFACE."
  (intern (string-replace "_" "-" interface)))

(defun elwl-registry--global (registry arguments)
  "Record a wl_registry.global ARGUMENTS event for REGISTRY."
  (let ((connection (elwl-object-connection registry)))
    (puthash (alist-get 'name arguments)
             (list :name (alist-get 'name arguments)
                   :interface (alist-get 'interface arguments)
                   :version (alist-get 'version arguments))
             (elwl-connection-globals connection))))

(defun elwl-registry--global-remove (registry arguments)
  "Handle a wl_registry.global_remove ARGUMENTS event for REGISTRY."
  (let* ((connection (elwl-object-connection registry))
         (name (alist-get 'name arguments))
         (object (gethash name (elwl-connection-global-objects connection))))
    (when object
      (elwl-object-invalidate object)
      (remhash name (elwl-connection-global-objects connection)))
    (remhash name (elwl-connection-globals connection))))

(defun elwl-get-registry (connection)
  "Return CONNECTION's wl_registry, creating it on first use."
  (or (elwl-connection-registry connection)
      (let* ((display (elwl-connection-display connection))
             (registry (elwl-object-create connection 'wl-registry)))
        (setf (elwl-connection-registry connection) registry)
        (elwl-object-add-listener registry 'global #'elwl-registry--global)
        (elwl-object-add-listener registry 'global-remove
                                  #'elwl-registry--global-remove)
        (elwl-request display 'get-registry
                      (list (cons 'registry registry)))
        registry)))

(defun elwl-registry-globals (registry)
  "Return the known global entries for REGISTRY."
  (let ((connection (elwl-object-connection registry)))
    (hash-table-values (elwl-connection-globals connection))))

(defun elwl-registry-find (registry interface)
  "Return the global for INTERFACE (symbol or string) on REGISTRY, or nil."
  (let ((wire (elwl-registry--wire-name interface)))
    (cl-find-if (lambda (global)
                  (equal (plist-get global :interface) wire))
                (elwl-registry-globals registry))))

(defun elwl-registry-find-all (registry interface)
  "Return all globals for INTERFACE on REGISTRY."
  (let ((wire (elwl-registry--wire-name interface)))
    (cl-remove-if-not (lambda (global)
                        (equal (plist-get global :interface) wire))
                      (elwl-registry-globals registry))))

(defun elwl-registry-bind-global (registry global &optional version)
  "Bind a specific GLOBAL plist from REGISTRY.
VERSION defaults to the advertised version and is clamped to it."
  (let* ((connection (elwl-object-connection registry))
         (wire (plist-get global :interface))
         (name (plist-get global :name))
         (available (plist-get global :version))
         (version (min (or version available) available))
         (interface-symbol (elwl-registry--symbol wire))
         (object (elwl-object-create connection interface-symbol version)))
    (elwl-request registry 'bind
                  (list (cons 'name name)
                        (cons 'id object)
                        (cons 'id-interface wire)
                        (cons 'id-version version)))
    (puthash name object (elwl-connection-global-objects connection))
    object))

(defun elwl-registry-bind (registry interface &optional version)
  "Bind the first global INTERFACE on REGISTRY.
VERSION defaults to the advertised version and is clamped to it."
  (let ((global (elwl-registry-find registry interface)))
    (unless global
      (error "Wayland global %s is not available" interface))
    (elwl-registry-bind-global registry global version)))

(provide 'elwl-registry)
;;; elwl-registry.el ends here
