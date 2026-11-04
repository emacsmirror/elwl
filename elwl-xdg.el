;;; elwl-xdg.el --- xdg-shell toplevel helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Helpers for the stable xdg-shell protocol.  This module currently covers
;; xdg_wm_base, xdg_surface, and xdg_toplevel:
;;
;;   bind -> get_xdg_surface -> get_toplevel -> initial commit
;;        -> xdg_toplevel.configure + xdg_surface.configure
;;        -> ack_configure -> attach a buffer -> commit
;;
;; xdg_wm_base ping events are answered automatically.  xdg_surface.configure
;; serials are acknowledged automatically before the configure callback runs,
;; so a callback can attach a buffer and commit immediately.
;;
;; xdg-positioner and xdg-popup are intentionally left for a later module.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-object)
(require 'elwl-registry)
(require 'elwl-wire)

(cl-defstruct (elwl-xdg-toplevel (:constructor elwl-xdg-toplevel--make)
                                 (:copier nil))
  "An xdg_toplevel and its surrounding xdg_surface."
  (wm nil :read-only t)
  (surface nil :read-only t)
  (xdg-surface nil :read-only t)
  (object nil :read-only t)
  (configure-hook nil)
  (close-hook nil)
  (configured nil)
  (width nil)
  (height nil)
  (states nil)
  (bounds nil)
  (capabilities nil)
  (closed nil))

(defun elwl-xdg--u32-array (bytes)
  "Decode BYTES as an array of native-endian uint32 values."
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

(defun elwl-xdg--enum-values (toplevel interface-name enum-name values)
  "Map VALUES through ENUM-NAME on INTERFACE-NAME for TOPLEVEL.
Unknown values are left as integers."
  (let* ((connection (elwl-object-connection
                      (elwl-xdg-toplevel-object toplevel)))
         (interface (elwl-connection-interface connection interface-name))
         (enum (and interface (elwl-interface-enum interface enum-name))))
    (mapcar (lambda (value)
              (or (and enum
                       (elwl-enum-entry-name
                        (elwl-enum-entry-by-value enum value)))
                  value))
            values)))

(defun elwl-xdg-shell-bind (registry &optional version)
  "Bind xdg_wm_base from REGISTRY and answer pings automatically.
VERSION defaults to the advertised version.  Return the xdg_wm_base object."
  (let ((wm (elwl-registry-bind registry 'xdg-wm-base version)))
    (elwl-object-add-listener
     wm 'ping
     (lambda (_object arguments)
       (elwl-request wm 'pong
                     (list (cons 'serial (alist-get 'serial arguments))))))
    wm))

(cl-defun elwl-xdg-create-toplevel (wm surface &key title app-id
                                                on-configure on-close)
  "Create an xdg_toplevel for SURFACE on WM.
TITLE and APP-ID are optional initial metadata.  ON-CONFIGURE is called as
\\(FUNCTION TOPLEVEL ARGUMENTS) after the configure serial has been
acknowledged.  ON-CLOSE is called as \\(FUNCTION TOPLEVEL) when the compositor
asks to close the window.  Return an `elwl-xdg-toplevel'."
  (unless (and (elwl-object-p surface)
               (eq (elwl-object-interface surface) 'wl-surface))
    (error "Expected a wl_surface object, got %S" surface))
  (let* ((connection (elwl-object-connection wm))
         (version (elwl-object-version wm))
         (xdg-surface (elwl-object-create connection 'xdg-surface version))
         (object (elwl-object-create connection 'xdg-toplevel version))
         (toplevel (elwl-xdg-toplevel--make
                    :wm wm
                    :surface surface
                    :xdg-surface xdg-surface
                    :object object
                    :configure-hook on-configure
                    :close-hook on-close)))
    (elwl-request wm 'get-xdg-surface
                  (list (cons 'id xdg-surface)
                        (cons 'surface surface)))
    (elwl-request xdg-surface 'get-toplevel (list (cons 'id object)))
    (elwl-object-add-listener
     object 'configure
     (lambda (_object arguments)
       (setf (elwl-xdg-toplevel-width toplevel) (alist-get 'width arguments))
       (setf (elwl-xdg-toplevel-height toplevel) (alist-get 'height arguments))
       (setf (elwl-xdg-toplevel-states toplevel)
             (elwl-xdg--enum-values
              toplevel 'xdg-toplevel 'state
              (elwl-xdg--u32-array (alist-get 'states arguments))))))
    (elwl-object-add-listener
     object 'configure-bounds
     (lambda (_object arguments)
       (setf (elwl-xdg-toplevel-bounds toplevel)
             (cons (alist-get 'width arguments)
                   (alist-get 'height arguments)))))
    (elwl-object-add-listener
     object 'wm-capabilities
     (lambda (_object arguments)
       (setf (elwl-xdg-toplevel-capabilities toplevel)
             (elwl-xdg--enum-values
              toplevel 'xdg-toplevel 'wm-capabilities
              (elwl-xdg--u32-array (alist-get 'capabilities arguments))))))
    (elwl-object-add-listener
     object 'close
     (lambda (_object _arguments)
       (setf (elwl-xdg-toplevel-closed toplevel) t)
       (when on-close
         (funcall on-close toplevel))))
    (elwl-object-add-listener
     xdg-surface 'configure
     (lambda (_object arguments)
       (let ((serial (alist-get 'serial arguments)))
         (elwl-request xdg-surface 'ack-configure
                       (list (cons 'serial serial)))
         (setf (elwl-xdg-toplevel-configured toplevel) t)
         (when on-configure
           (funcall on-configure toplevel arguments)))))
    (when title
      (elwl-xdg-toplevel-set-title toplevel title))
    (when app-id
      (elwl-xdg-toplevel-set-app-id toplevel app-id))
    toplevel))

(defun elwl-xdg-toplevel-set-title (toplevel title)
  "Set the window TITLE of TOPLEVEL."
  (elwl-request (elwl-xdg-toplevel-object toplevel) 'set-title
                (list (cons 'title title)))
  toplevel)

(defun elwl-xdg-toplevel-set-app-id (toplevel app-id)
  "Set the application id APP-ID of TOPLEVEL."
  (elwl-request (elwl-xdg-toplevel-object toplevel) 'set-app-id
                (list (cons 'app-id app-id)))
  toplevel)

(defun elwl-xdg-toplevel-set-max-size (toplevel width height)
  "Set the maximum size of TOPLEVEL to WIDTH by HEIGHT."
  (elwl-request (elwl-xdg-toplevel-object toplevel) 'set-max-size
                (list (cons 'width width) (cons 'height height)))
  toplevel)

(defun elwl-xdg-toplevel-set-min-size (toplevel width height)
  "Set the minimum size of TOPLEVEL to WIDTH by HEIGHT."
  (elwl-request (elwl-xdg-toplevel-object toplevel) 'set-min-size
                (list (cons 'width width) (cons 'height height)))
  toplevel)

(defun elwl-xdg-toplevel-set-window-geometry (toplevel x y width height)
  "Set the window geometry of TOPLEVEL to X, Y, WIDTH, HEIGHT."
  (elwl-request (elwl-xdg-toplevel-xdg-surface toplevel)
                'set-window-geometry
                (list (cons 'x x) (cons 'y y)
                      (cons 'width width) (cons 'height height)))
  toplevel)

(defun elwl-xdg-toplevel-set-maximized (toplevel)
  "Request that TOPLEVEL be maximized."
  (elwl-request (elwl-xdg-toplevel-object toplevel) 'set-maximized)
  toplevel)

(defun elwl-xdg-toplevel-unset-maximized (toplevel)
  "Request that TOPLEVEL be unmaximized."
  (elwl-request (elwl-xdg-toplevel-object toplevel) 'unset-maximized)
  toplevel)

(defun elwl-xdg-toplevel-set-fullscreen (toplevel &optional output)
  "Request fullscreen for TOPLEVEL, optionally on OUTPUT."
  (elwl-request (elwl-xdg-toplevel-object toplevel) 'set-fullscreen
                (list (cons 'output output)))
  toplevel)

(defun elwl-xdg-toplevel-unset-fullscreen (toplevel)
  "Request that TOPLEVEL leave fullscreen."
  (elwl-request (elwl-xdg-toplevel-object toplevel) 'unset-fullscreen)
  toplevel)

(defun elwl-xdg-toplevel-set-minimized (toplevel)
  "Request that TOPLEVEL be minimized."
  (elwl-request (elwl-xdg-toplevel-object toplevel) 'set-minimized)
  toplevel)

(defun elwl-xdg-toplevel-configured-p (toplevel)
  "Return non-nil once TOPLEVEL has received a configure event."
  (elwl-xdg-toplevel-configured toplevel))

(defun elwl-xdg-toplevel-destroy (toplevel)
  "Destroy TOPLEVEL and its xdg_surface.
The wl_surface is left for the caller to destroy."
  (when (elwl-xdg-toplevel-p toplevel)
    (elwl-object-destroy (elwl-xdg-toplevel-object toplevel))
    (elwl-object-destroy (elwl-xdg-toplevel-xdg-surface toplevel)))
  nil)

(defun elwl-xdg-wm-base-destroy (wm)
  "Destroy the xdg_wm_base object WM."
  (elwl-object-destroy wm))

(provide 'elwl-xdg)
;;; elwl-xdg.el ends here
