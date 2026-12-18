;;; elwl-foreign-toplevel.el --- wlr foreign-toplevel helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; Helpers for wlr-foreign-toplevel-management-unstable-v1.  The manager's
;; toplevel events carry server-created handles; the connection adopts those
;; objects before these listeners run.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-object)
(require 'elwl-registry)
(require 'elwl-seat)
(require 'elwl-wire)

(cl-defstruct (elwl-foreign-toplevel-manager
               (:constructor elwl-foreign-toplevel-manager--make)
               (:copier nil))
  "A zwlr_foreign_toplevel_manager_v1."
  (object nil :read-only t)
  (toplevel-list nil)
  (change-function nil)
  (dead nil))

(cl-defstruct (elwl-foreign-toplevel
               (:constructor elwl-foreign-toplevel--make)
               (:copier nil))
  "A zwlr_foreign_toplevel_handle_v1."
  (object nil :read-only t)
  (manager nil :read-only t)
  (title nil)
  (app-id nil)
  (outputs nil)
  (state nil)
  (parent nil)
  (done nil)
  (closed nil))

(defun elwl-foreign-toplevel--u32-array (bytes)
  "Decode BYTES as native-endian uint32 values."
  (let ((little (eq elwl-native-endian 'little))
        (values nil))
    (cl-loop for offset from 0 below (length bytes) by 4
             for b0 = (aref bytes offset)
             for b1 = (aref bytes (+ offset 1))
             for b2 = (aref bytes (+ offset 2))
             for b3 = (aref bytes (+ offset 3))
             do (push (if little
                          (logior b0 (ash b1 8) (ash b2 16) (ash b3 24))
                        (logior b3 (ash b2 8) (ash b1 16) (ash b0 24)))
                      values))
    (nreverse values)))

(defun elwl-foreign-toplevel--state-symbols (toplevel values)
  "Map state VALUES to symbols for TOPLEVEL."
  (let* ((connection (elwl-object-connection
                      (elwl-foreign-toplevel-object toplevel)))
         (interface (elwl-connection-interface
                     connection 'zwlr-foreign-toplevel-handle-v1))
         (enum (and interface (elwl-interface-enum interface 'state))))
    (mapcar (lambda (value)
              (or (and enum
                       (elwl-enum-entry-by-value enum value)
                       (elwl-enum-entry-name
                        (elwl-enum-entry-by-value enum value)))
                  value))
            values)))

(defun elwl-foreign-toplevel--changed (manager)
  "Invoke MANAGER's change callback."
  (let ((function (elwl-foreign-toplevel-manager-change-function manager)))
    (when function
      (funcall function manager))))

(defun elwl-foreign-toplevel--add (manager object)
  "Create a toplevel wrapper for OBJECT and add it to MANAGER."
  (let ((toplevel (elwl-foreign-toplevel--make
                   :object object :manager manager)))
    (push toplevel (elwl-foreign-toplevel-manager-toplevel-list manager))
    (elwl-object-add-listener
     object 'title
     (lambda (_object arguments)
       (setf (elwl-foreign-toplevel-title toplevel)
             (alist-get 'title arguments))))
    (elwl-object-add-listener
     object 'app-id
     (lambda (_object arguments)
       (setf (elwl-foreign-toplevel-app-id toplevel)
             (alist-get 'app-id arguments))))
    (elwl-object-add-listener
     object 'output-enter
     (lambda (_object arguments)
       (let ((output (alist-get 'output arguments)))
         (unless (memq output (elwl-foreign-toplevel-outputs toplevel))
           (push output (elwl-foreign-toplevel-outputs toplevel))))))
    (elwl-object-add-listener
     object 'output-leave
     (lambda (_object arguments)
       (setf (elwl-foreign-toplevel-outputs toplevel)
             (delq (alist-get 'output arguments)
                   (elwl-foreign-toplevel-outputs toplevel)))))
    (elwl-object-add-listener
     object 'state
     (lambda (_object arguments)
       (setf (elwl-foreign-toplevel-state toplevel)
             (elwl-foreign-toplevel--state-symbols
              toplevel
              (elwl-foreign-toplevel--u32-array
               (alist-get 'state arguments))))))
    (elwl-object-add-listener
     object 'parent
     (lambda (_object arguments)
       (setf (elwl-foreign-toplevel-parent toplevel)
             (alist-get 'parent arguments))))
    (elwl-object-add-listener
     object 'done
     (lambda (_object _arguments)
       (setf (elwl-foreign-toplevel-done toplevel) t)
       (elwl-foreign-toplevel--changed manager)))
    (elwl-object-add-listener
     object 'closed
     (lambda (_object _arguments)
       (setf (elwl-foreign-toplevel-closed toplevel) t)
       (setf (elwl-foreign-toplevel-manager-toplevel-list manager)
             (delq toplevel
                   (elwl-foreign-toplevel-manager-toplevel-list manager)))
       (elwl-object-destroy object)
       (elwl-foreign-toplevel--changed manager)))
    toplevel))

(defun elwl-foreign-toplevel-manager-bind (registry &optional version change-function)
  "Bind zwlr_foreign_toplevel_manager_v1 from REGISTRY.
VERSION defaults to the advertised version.  CHANGE-FUNCTION is called with
the manager after each toplevel `done' and on close/finish."
  (let* ((object (elwl-registry-bind
                  registry 'zwlr-foreign-toplevel-manager-v1 version))
         (manager (elwl-foreign-toplevel-manager--make
                   :object object :change-function change-function)))
    (elwl-object-add-listener
     object 'toplevel
     (lambda (_object arguments)
       (elwl-foreign-toplevel--add
        manager (alist-get 'toplevel arguments))))
    (elwl-object-add-listener
     object 'finished
     (lambda (_object _arguments)
       (setf (elwl-foreign-toplevel-manager-dead manager) t)
       (elwl-foreign-toplevel--changed manager)))
    manager))

(defun elwl-foreign-toplevel-manager-toplevels (manager)
  "Return live toplevels known to MANAGER."
  (cl-remove-if #'elwl-foreign-toplevel-closed
                (reverse (elwl-foreign-toplevel-manager-toplevel-list manager))))

(defun elwl-foreign-toplevel-manager-focused (manager)
  "Return the activated toplevel for MANAGER, or nil."
  (cl-find-if #'elwl-foreign-toplevel-activated-p
              (elwl-foreign-toplevel-manager-toplevels manager)))

(defun elwl-foreign-toplevel-activated-p (toplevel)
  "Return non-nil when TOPLEVEL is activated."
  (and (memq 'activated (elwl-foreign-toplevel-state toplevel)) t))

(defun elwl-foreign-toplevel-closed-p (toplevel)
  "Return non-nil when TOPLEVEL has been closed."
  (elwl-foreign-toplevel-closed toplevel))

(defun elwl-foreign-toplevel-manager-dead-p (manager)
  "Return non-nil when MANAGER has finished."
  (elwl-foreign-toplevel-manager-dead manager))

(defun elwl-foreign-toplevel-activate (toplevel seat)
  "Activate TOPLEVEL on SEAT."
  (let ((seat-object (if (elwl-object-p seat)
                         seat
                       (elwl-seat-object seat))))
    (elwl-request (elwl-foreign-toplevel-object toplevel) 'activate
                  (list (cons 'seat seat-object))))
  toplevel)

(defun elwl-foreign-toplevel-close (toplevel)
  "Ask TOPLEVEL to close."
  (elwl-request (elwl-foreign-toplevel-object toplevel) 'close)
  toplevel)

(defun elwl-foreign-toplevel-set-maximized (toplevel)
  "Request maximization of TOPLEVEL."
  (elwl-request (elwl-foreign-toplevel-object toplevel) 'set-maximized)
  toplevel)

(defun elwl-foreign-toplevel-unset-maximized (toplevel)
  "Request unmaximization of TOPLEVEL."
  (elwl-request (elwl-foreign-toplevel-object toplevel) 'unset-maximized)
  toplevel)

(defun elwl-foreign-toplevel-set-minimized (toplevel)
  "Request minimization of TOPLEVEL."
  (elwl-request (elwl-foreign-toplevel-object toplevel) 'set-minimized)
  toplevel)

(defun elwl-foreign-toplevel-unset-minimized (toplevel)
  "Request unminimization of TOPLEVEL."
  (elwl-request (elwl-foreign-toplevel-object toplevel) 'unset-minimized)
  toplevel)

(defun elwl-foreign-toplevel-set-fullscreen (toplevel &optional output)
  "Request fullscreen for TOPLEVEL, optionally on OUTPUT."
  (elwl-request (elwl-foreign-toplevel-object toplevel) 'set-fullscreen
                (list (cons 'output output)))
  toplevel)

(defun elwl-foreign-toplevel-unset-fullscreen (toplevel)
  "Request leaving fullscreen for TOPLEVEL."
  (elwl-request (elwl-foreign-toplevel-object toplevel) 'unset-fullscreen)
  toplevel)

(defun elwl-foreign-toplevel-set-rectangle (toplevel surface x y width height)
  "Set TOPLEVEL's rectangle on SURFACE to X, Y, WIDTH, HEIGHT."
  (elwl-request (elwl-foreign-toplevel-object toplevel) 'set-rectangle
                (list (cons 'surface surface)
                      (cons 'x x) (cons 'y y)
                      (cons 'width width) (cons 'height height)))
  toplevel)

(defun elwl-foreign-toplevel-manager-stop (manager)
  "Stop MANAGER from sending new toplevels."
  (elwl-request (elwl-foreign-toplevel-manager-object manager) 'stop)
  manager)

(provide 'elwl-foreign-toplevel)
;;; elwl-foreign-toplevel.el ends here
