;;; elwl-protocol.el --- Wayland protocol XML data model -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;; elwl is free software: you can redistribute it and/or modify it under the
;; terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version.

;;; Commentary:

;; Parse Wayland protocol XML into plain data.  This file deliberately does
;; not generate code forms or bindat closures; the wire layer builds codecs
;; from these structures.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'subr-x)

(defgroup elwl nil
  "Elisp Wayland client."
  :group 'comm)

(cl-defstruct (elwl-arg (:constructor elwl-arg--make) (:copier nil))
  "A Wayland request/event argument."
  (name nil :type symbol :read-only t)
  (type nil :type symbol :read-only t)
  (interface nil :type (or null symbol) :read-only t)
  (enum nil :type (or null symbol) :read-only t)
  (allow-null nil :type boolean :read-only t)
  (summary nil :type (or null string) :read-only t))

(cl-defstruct (elwl-request (:constructor elwl-request--make) (:copier nil))
  "A Wayland request."
  (name nil :type symbol :read-only t)
  (opcode nil :type integer :read-only t)
  (since 1 :type integer :read-only t)
  (args nil :type list :read-only t)
  (destructor nil :type boolean :read-only t)
  (summary nil :type (or null string) :read-only t))

(cl-defstruct (elwl-event (:constructor elwl-event--make) (:copier nil))
  "A Wayland event."
  (name nil :type symbol :read-only t)
  (opcode nil :type integer :read-only t)
  (since 1 :type integer :read-only t)
  (args nil :type list :read-only t)
  (summary nil :type (or null string) :read-only t))

(cl-defstruct (elwl-enum-entry (:constructor elwl-enum-entry--make)
                               (:copier nil))
  (name nil :type symbol :read-only t)
  (value nil :type integer :read-only t)
  (summary nil :type (or null string) :read-only t))

(cl-defstruct (elwl-enum (:constructor elwl-enum--make) (:copier nil))
  (name nil :type symbol :read-only t)
  (entries nil :type list :read-only t)
  (bitfield nil :type boolean :read-only t))

(cl-defstruct (elwl-interface (:constructor elwl-interface--make)
                              (:copier nil))
  (name nil :type symbol :read-only t)
  (version 1 :type integer :read-only t)
  (events nil :type list :read-only t)
  (requests nil :type list :read-only t)
  (enums nil :type list :read-only t)
  (protocol nil :type (or null elwl-protocol))
  (summary nil :type (or null string) :read-only t))

(cl-defstruct (elwl-protocol (:constructor elwl-protocol--make) (:copier nil))
  (name nil :type symbol :read-only t)
  (interfaces nil :type list :read-only t)
  (summary nil :type (or null string) :read-only t)
  (source nil :type (or null string) :read-only t))

(defun elwl--intern (string)
  "Intern STRING as a Wayland XML name, replacing underscores with hyphens."
  (when string
    (intern (string-replace "_" "-" string))))

(defun elwl--number (string &optional default)
  "Parse STRING as a decimal or 0x-prefixed integer.
Return DEFAULT if STRING is nil."
  (cond
   ((null string) default)
   ((string-prefix-p "0x" string)
    (read (concat "#x" (substring string 2))))
   ((string-prefix-p "0X" string)
    (read (concat "#x" (substring string 2))))
   (t (string-to-number string))))

(defun elwl--bool (string)
  "Return non-nil if STRING is the XML boolean \"true\"."
  (equal string "true"))

(defun elwl--children (node tag)
  "Return direct child elements of NODE with TAG."
  (seq-filter (lambda (child)
                (and (consp child)
                     (eq (dom-tag child) tag)))
              (dom-children node)))

(defun elwl--parse-arg (node)
  "Parse the XML NODE for one Wayland argument."
  (elwl-arg--make
   :name (elwl--intern (dom-attr node 'name))
   :type (intern (dom-attr node 'type))
   :interface (elwl--intern (dom-attr node 'interface))
   :enum (elwl--intern (dom-attr node 'enum))
   :allow-null (elwl--bool (dom-attr node 'allow-null))
   :summary (dom-attr node 'summary)))

(defun elwl--parse-args (node)
  "Parse the arg children of NODE."
  (mapcar #'elwl--parse-arg (elwl--children node 'arg)))

(defun elwl--parse-enum (node)
  "Parse the enum NODE."
  (elwl-enum--make
   :name (elwl--intern (dom-attr node 'name))
   :bitfield (elwl--bool (dom-attr node 'bitfield))
   :entries
   (mapcar (lambda (entry)
             (elwl-enum-entry--make
              :name (elwl--intern (dom-attr entry 'name))
              :value (elwl--number (dom-attr entry 'value) 0)
              :summary (dom-attr entry 'summary)))
           (elwl--children node 'entry))))

(defun elwl--parse-event (node opcode)
  "Parse event NODE at OPCODE."
  (elwl-event--make
   :name (elwl--intern (dom-attr node 'name))
   :opcode opcode
   :since (elwl--number (dom-attr node 'since) 1)
   :args (elwl--parse-args node)
   :summary (dom-attr node 'summary)))

(defun elwl--parse-request (node opcode)
  "Parse request NODE at OPCODE."
  (elwl-request--make
   :name (elwl--intern (dom-attr node 'name))
   :opcode opcode
   :since (elwl--number (dom-attr node 'since) 1)
   :args (elwl--parse-args node)
   :destructor (equal (dom-attr node 'type) "destructor")
   :summary (dom-attr node 'summary)))

(defun elwl--parse-interface (node)
  "Parse interface NODE."
  (let ((events (elwl--children node 'event))
        (requests (elwl--children node 'request)))
    (elwl-interface--make
     :name (elwl--intern (dom-attr node 'name))
     :version (elwl--number (dom-attr node 'version) 1)
     :events (cl-loop for event in events
                      for opcode from 0
                      collect (elwl--parse-event event opcode))
     :requests (cl-loop for request in requests
                        for opcode from 0
                        collect (elwl--parse-request request opcode))
     :enums (mapcar #'elwl--parse-enum (elwl--children node 'enum))
     :summary (dom-attr node 'summary))))

(defun elwl-protocol-load-string (xml &optional interfaces source)
  "Parse XML into an `elwl-protocol'.
INTERFACES, if non-nil, is a list of interface name symbols to keep.
SOURCE is stored for diagnostics."
  (with-temp-buffer
    (insert xml)
    (let* ((dom (libxml-parse-xml-region (point-min) (point-max)))
           (interface-nodes (elwl--children dom 'interface))
           (selected (if interfaces
                         (seq-filter
                          (lambda (node)
                            (member (elwl--intern (dom-attr node 'name))
                                    interfaces))
                          interface-nodes)
                       interface-nodes)))
      (let ((protocol (elwl-protocol--make
                       :name (elwl--intern (dom-attr dom 'name))
                       :interfaces (mapcar #'elwl--parse-interface selected)
                       :summary (dom-attr dom 'summary)
                       :source source)))
        (dolist (interface (elwl-protocol-interfaces protocol))
          (setf (elwl-interface-protocol interface) protocol))
        protocol))))

(defun elwl-protocol-load-file (path &optional interfaces)
  "Parse the Wayland protocol XML at PATH.
INTERFACES, if non-nil, is a list of interface name symbols to keep."
  (with-temp-buffer
    (insert-file-contents path)
    (elwl-protocol-load-string (buffer-string) interfaces path)))

(defcustom elwl-protocol-directory nil
  "Directory containing the protocol XML shipped with elwl.
When nil, use the protocols/ directory next to elwl-protocol.el."
  :type '(choice (const nil) directory)
  :group 'elwl)

(defun elwl-protocol--directory ()
  "Return the directory containing the shipped protocol XML."
  (or elwl-protocol-directory
      (expand-file-name
       "protocols"
       (file-name-directory
        (or (locate-library "elwl-protocol")
            load-file-name
            buffer-file-name
            default-directory)))))

(defvar elwl-protocol--pkg-config-cache (make-hash-table :test #'equal)
  "Cache of pkg-config pkgdatadir lookups.")

(defconst elwl-protocol--fallbacks
  '(("wayland.xml"
     "wayland-client" "wayland.xml" "wayland/wayland.xml")
    ("xdg-shell.xml"
     "wayland-protocols" "stable/xdg-shell/xdg-shell.xml"
     "wayland-protocols/stable/xdg-shell/xdg-shell.xml")
    ("wlr-layer-shell-unstable-v1.xml"
     "wlr-protocols" "unstable/wlr-layer-shell-unstable-v1.xml"
     "wlr-protocols/unstable/wlr-layer-shell-unstable-v1.xml")
    ("ext-workspace-v1.xml"
     "wayland-protocols" "staging/ext-workspace/ext-workspace-v1.xml"
     "wayland-protocols/staging/ext-workspace/ext-workspace-v1.xml")
    ("wlr-foreign-toplevel-management-unstable-v1.xml"
     "wlr-protocols" "unstable/wlr-foreign-toplevel-management-unstable-v1.xml"
     "wlr-protocols/unstable/wlr-foreign-toplevel-management-unstable-v1.xml"))
  "Fallback pkg-config package and relative paths for protocol files.")

(defun elwl-protocol--pkg-config-directory (package)
  "Return PACKAGE's pkgdatadir, or nil."
  (let ((cached (gethash package elwl-protocol--pkg-config-cache 'miss)))
    (if (not (eq cached 'miss))
        (unless (eq cached 'none) cached)
      (let* ((output (when (executable-find "pkg-config")
                       (with-output-to-string
                         (call-process "pkg-config" nil standard-output nil
                                       "--variable=pkgdatadir" package))))
             (dir (and output (string-trim output))))
        (setq dir (and dir (not (string-empty-p dir))
                       (file-directory-p dir) dir))
        (puthash package (or dir 'none) elwl-protocol--pkg-config-cache)
        dir))))

(defun elwl-protocol--data-directories ()
  "Return standard data directories to search for protocol XML."
  (let ((dirs (split-string
               (or (getenv "XDG_DATA_DIRS")
                   "/usr/local/share:/usr/share")
               ":" t)))
    (dolist (profile (list (getenv "GUIX_PROFILE")
                           (expand-file-name "~/.guix-home/profile")
                           "/run/current-system/profile"))
      (when profile
        (push (expand-file-name "share" profile) dirs)))
    (delete-dups dirs)))

(defun elwl--protocol-path (filename environment)
  "Return the path of FILENAME, or the value of ENVIRONMENT.
Search the environment override, the configured/shipped directory,
pkg-config pkgdatadir, then XDG/standard data directories."
  (let* ((override (and environment (getenv environment)))
         (shipped (expand-file-name filename (elwl-protocol--directory)))
         (spec (cdr (assoc filename elwl-protocol--fallbacks)))
         (pkg (nth 0 spec))
         (pkg-relative (nth 1 spec))
         (data-relative (nth 2 spec))
         (pkg-dir (and pkg (elwl-protocol--pkg-config-directory pkg)))
         (candidates
          (delq nil
                (append
                 (when pkg-dir
                   (list (expand-file-name pkg-relative pkg-dir)))
                 (mapcar (lambda (dir)
                           (expand-file-name data-relative dir))
                         (elwl-protocol--data-directories))))))
    (or (and override (file-readable-p override) override)
        (and (file-readable-p shipped) shipped)
        (cl-find-if #'file-readable-p candidates)
        (error "Protocol XML %s not found; tried %s"
               filename (delq nil (append (list override shipped)
                                          candidates))))))

(defun elwl-protocol-load-wayland ()
  "Load the Wayland core protocol from the shipped XML."
  (elwl-protocol-load-file
   (elwl--protocol-path "wayland.xml" "ELWL_WAYLAND_XML")))

(defun elwl-protocol-load-layer-shell ()
  "Load the wlr-layer-shell protocol from the shipped XML."
  (elwl-protocol-load-file
   (elwl--protocol-path "wlr-layer-shell-unstable-v1.xml"
                        "ELWL_LAYER_SHELL_XML")))

(defun elwl-protocol-load-ext-workspace ()
  "Load the staging ext-workspace protocol from the shipped XML."
  (elwl-protocol-load-file
   (elwl--protocol-path "ext-workspace-v1.xml"
                        "ELWL_EXT_WORKSPACE_XML")))

(defun elwl-protocol-load-wlr-foreign-toplevel ()
  "Load the wlr foreign-toplevel protocol from the shipped XML."
  (elwl-protocol-load-file
   (elwl--protocol-path "wlr-foreign-toplevel-management-unstable-v1.xml"
                        "ELWL_FOREIGN_TOPLEVEL_XML")))

(defun elwl-protocol-load-xdg-shell ()
  "Load the stable xdg-shell protocol from the shipped XML."
  (elwl-protocol-load-file
   (elwl--protocol-path "xdg-shell.xml" "ELWL_XDG_SHELL_XML")))

(defun elwl-protocol-interface (protocol name)
  "Return the interface NAME from PROTOCOL, or nil."
  (cl-find name (elwl-protocol-interfaces protocol)
           :key #'elwl-interface-name :test #'eq))

(defun elwl-interface-request (interface name)
  "Return the request NAME from INTERFACE, or nil."
  (cl-find name (elwl-interface-requests interface)
           :key #'elwl-request-name :test #'eq))

(defun elwl-interface-event (interface name)
  "Return the event NAME from INTERFACE, or nil."
  (cl-find name (elwl-interface-events interface)
           :key #'elwl-event-name :test #'eq))

(defun elwl-interface-request-by-opcode (interface opcode)
  "Return the request with OPCODE from INTERFACE, or nil."
  (cl-find opcode (elwl-interface-requests interface)
           :key #'elwl-request-opcode :test #'=))

(defun elwl-interface-event-by-opcode (interface opcode)
  "Return the event with OPCODE from INTERFACE, or nil."
  (cl-find opcode (elwl-interface-events interface)
           :key #'elwl-event-opcode :test #'=))

(defun elwl-interface-enum (interface name)
  "Return the enum NAME from INTERFACE, or nil."
  (cl-find name (elwl-interface-enums interface)
           :key #'elwl-enum-name :test #'eq))

(defun elwl-enum-entry-by-name (enum name)
  "Return the entry NAME from ENUM, or nil."
  (cl-find name (elwl-enum-entries enum)
           :key #'elwl-enum-entry-name :test #'eq))

(defun elwl-enum-entry-by-value (enum value)
  "Return the entry with VALUE from ENUM, or nil."
  (cl-find value (elwl-enum-entries enum)
           :key #'elwl-enum-entry-value :test #'=))

(provide 'elwl-protocol)
;;; elwl-protocol.el ends here
