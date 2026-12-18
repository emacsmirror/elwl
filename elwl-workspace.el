;;; elwl-workspace.el --- ext-workspace manager helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; Helpers for the staging ext-workspace protocol.  The manager creates
;; workspace-group and workspace objects on the server side; those objects are
;; adopted by the connection layer before these listeners run.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-object)
(require 'elwl-registry)
(require 'elwl-wire)

(cl-defstruct (elwl-workspace-manager
               (:constructor elwl-workspace-manager--make)
               (:copier nil))
  "An ext_workspace_manager_v1 and its child objects."
  (object nil :read-only t)
  (group-list nil)
  (workspace-list nil)
  (change-function nil)
  (done nil)
  (dead nil))

(cl-defstruct (elwl-workspace-group
               (:constructor elwl-workspace-group--make)
               (:copier nil))
  "An ext_workspace_group_handle_v1."
  (object nil :read-only t)
  (manager nil :read-only t)
  (output-list nil)
  (workspace-list nil)
  (capabilities nil)
  (removed nil))

(cl-defstruct (elwl-workspace
               (:constructor elwl-workspace--make)
               (:copier nil))
  "An ext_workspace_handle_v1."
  (object nil :read-only t)
  (manager nil :read-only t)
  (group nil)
  (id nil)
  (name nil)
  (coordinates nil)
  (state nil)
  (capabilities nil)
  (removed nil))

(defun elwl-workspace--u32-array (bytes)
  "Decode BYTES as a sequence of native-endian uint32 values."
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

(defun elwl-workspace--changed (manager)
  "Run MANAGER's change function, if any."
  (let ((function (elwl-workspace-manager-change-function manager)))
    (when function
      (funcall function manager))))

(defun elwl-workspace--find (manager object)
  "Return MANAGER's wrapper for OBJECT, or nil."
  (cl-find object (elwl-workspace-manager-workspace-list manager)
           :key #'elwl-workspace-object :test #'eq))

(defun elwl-workspace--add-group (manager object)
  "Create a group wrapper for OBJECT on MANAGER."
  (let ((group (elwl-workspace-group--make
                :object object :manager manager)))
    (push group (elwl-workspace-manager-group-list manager))
    (elwl-object-add-listener
     object 'capabilities
     (lambda (_object arguments)
       (setf (elwl-workspace-group-capabilities group)
             (alist-get 'capabilities arguments))))
    (elwl-object-add-listener
     object 'output-enter
     (lambda (_object arguments)
       (let ((output (alist-get 'output arguments)))
         (unless (memq output (elwl-workspace-group-output-list group))
           (push output (elwl-workspace-group-output-list group))))))
    (elwl-object-add-listener
     object 'output-leave
     (lambda (_object arguments)
       (setf (elwl-workspace-group-output-list group)
             (delq (alist-get 'output arguments)
                   (elwl-workspace-group-output-list group)))))
    (elwl-object-add-listener
     object 'workspace-enter
     (lambda (_object arguments)
       (let ((workspace (elwl-workspace--find
                         manager (alist-get 'workspace arguments))))
         (when workspace
           (setf (elwl-workspace-group workspace) group)
           (unless (memq workspace (elwl-workspace-group-workspace-list group))
             (push workspace (elwl-workspace-group-workspace-list group)))))))
    (elwl-object-add-listener
     object 'workspace-leave
     (lambda (_object arguments)
       (let ((workspace (elwl-workspace--find
                         manager (alist-get 'workspace arguments))))
         (setf (elwl-workspace-group-workspace-list group)
               (delq workspace (elwl-workspace-group-workspace-list group)))
         (when workspace
           (setf (elwl-workspace-group workspace) nil)))))
    (elwl-object-add-listener
     object 'removed
     (lambda (_object _arguments)
       (setf (elwl-workspace-group-removed group) t)
       (setf (elwl-workspace-manager-group-list manager)
             (delq group (elwl-workspace-manager-group-list manager)))
       (elwl-object-destroy object)
       (elwl-workspace--changed manager)))
    group))

(defun elwl-workspace--add-workspace (manager object)
  "Create a workspace wrapper for OBJECT on MANAGER."
  (let ((workspace (elwl-workspace--make
                    :object object :manager manager)))
    (push workspace (elwl-workspace-manager-workspace-list manager))
    (elwl-object-add-listener
     object 'id
     (lambda (_object arguments)
       (setf (elwl-workspace-id workspace)
             (alist-get 'id arguments))))
    (elwl-object-add-listener
     object 'name
     (lambda (_object arguments)
       (setf (elwl-workspace-name workspace)
             (alist-get 'name arguments))))
    (elwl-object-add-listener
     object 'coordinates
     (lambda (_object arguments)
       (setf (elwl-workspace-coordinates workspace)
             (elwl-workspace--u32-array
              (alist-get 'coordinates arguments)))))
    (elwl-object-add-listener
     object 'state
     (lambda (_object arguments)
       (setf (elwl-workspace-state workspace)
             (alist-get 'state arguments))))
    (elwl-object-add-listener
     object 'capabilities
     (lambda (_object arguments)
       (setf (elwl-workspace-capabilities workspace)
             (alist-get 'capabilities arguments))))
    (elwl-object-add-listener
     object 'removed
     (lambda (_object _arguments)
       (setf (elwl-workspace-removed workspace) t)
       (setf (elwl-workspace-manager-workspace-list manager)
             (delq workspace (elwl-workspace-manager-workspace-list manager)))
       (let ((group (elwl-workspace-group workspace)))
         (when group
           (setf (elwl-workspace-group-workspace-list group)
                 (delq workspace (elwl-workspace-group-workspace-list group)))))
       (elwl-object-destroy object)
       (elwl-workspace--changed manager)))
    workspace))

(defun elwl-workspace-manager-bind (registry &optional version change-function)
  "Bind ext_workspace_manager_v1 from REGISTRY.
VERSION defaults to the advertised version.  CHANGE-FUNCTION, when non-nil,
is called with the manager after each `done' event and on removals."
  (let* ((object (elwl-registry-bind registry 'ext-workspace-manager-v1 version))
         (manager (elwl-workspace-manager--make
                   :object object :change-function change-function)))
    (elwl-object-add-listener
     object 'workspace-group
     (lambda (_object arguments)
       (elwl-workspace--add-group
        manager (alist-get 'workspace-group arguments))))
    (elwl-object-add-listener
     object 'workspace
     (lambda (_object arguments)
       (elwl-workspace--add-workspace
        manager (alist-get 'workspace arguments))))
    (elwl-object-add-listener
     object 'done
     (lambda (_object _arguments)
       (setf (elwl-workspace-manager-done manager) t)
       (elwl-workspace--changed manager)))
    (elwl-object-add-listener
     object 'finished
     (lambda (_object _arguments)
       (setf (elwl-workspace-manager-dead manager) t)
       (elwl-workspace--changed manager)))
    manager))

(defun elwl-workspace-manager-groups (manager)
  "Return live groups known to MANAGER."
  (cl-remove-if #'elwl-workspace-group-removed
                (reverse (elwl-workspace-manager-group-list manager))))

(defun elwl-workspace-manager-workspaces (manager)
  "Return live workspaces known to MANAGER."
  (cl-remove-if #'elwl-workspace-removed
                (reverse (elwl-workspace-manager-workspace-list manager))))

(defun elwl-workspace-group-workspaces (group)
  "Return live workspaces in GROUP."
  (cl-remove-if #'elwl-workspace-removed
                (reverse (elwl-workspace-group-workspace-list group))))

(defun elwl-workspace-group-outputs (group)
  "Return outputs assigned to GROUP."
  (reverse (elwl-workspace-group-output-list group)))

(defun elwl-workspace-active-p (workspace)
  "Return non-nil when WORKSPACE is active."
  (and (memq 'active (elwl-workspace-state workspace)) t))

(defun elwl-workspace-urgent-p (workspace)
  "Return non-nil when WORKSPACE is urgent."
  (and (memq 'urgent (elwl-workspace-state workspace)) t))

(defun elwl-workspace-hidden-p (workspace)
  "Return non-nil when WORKSPACE is hidden."
  (and (memq 'hidden (elwl-workspace-state workspace)) t))

(defun elwl-workspace-activate (workspace)
  "Request activation of WORKSPACE."
  (elwl-request (elwl-workspace-object workspace) 'activate)
  workspace)

(defun elwl-workspace-deactivate (workspace)
  "Request deactivation of WORKSPACE."
  (elwl-request (elwl-workspace-object workspace) 'deactivate)
  workspace)

(defun elwl-workspace-remove (workspace)
  "Request removal of WORKSPACE."
  (elwl-request (elwl-workspace-object workspace) 'remove)
  workspace)

(defun elwl-workspace-assign (workspace group)
  "Request assignment of WORKSPACE to GROUP."
  (elwl-request (elwl-workspace-object workspace) 'assign
                (list (cons 'workspace-group
                            (elwl-workspace-group-object group))))
  workspace)

(defun elwl-workspace-manager-commit (manager)
  "Commit pending ext-workspace requests on MANAGER."
  (elwl-request (elwl-workspace-manager-object manager) 'commit)
  manager)

(defun elwl-workspace-manager-stop (manager)
  "Ask MANAGER to stop sending new workspace groups."
  (elwl-request (elwl-workspace-manager-object manager) 'stop)
  manager)

(provide 'elwl-workspace)
;;; elwl-workspace.el ends here
