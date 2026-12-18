;;; elwl-layer-shell.el --- wlr-layer-shell protocol helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; Helpers for the wlr-layer-shell-unstable-v1 protocol.  Layer surfaces are
;; ordinary Wayland objects; these wrappers cover the common request sequence:
;;
;;   bind -> get_layer_surface -> set_* -> wl_surface.commit
;;        -> configure -> ack_configure -> attach a buffer -> commit
;;
;;   xdg_surface.get_popup(parent=nil) -> layer_surface.get_popup -> commit
;;
;; Configure events can be acknowledged with `elwl-layer-surface-ack-latest',
;; which coalesces a burst of configure events to one newest-serial ack.
;;
;; The protocol XML is loaded with `elwl-protocol-load-layer-shell'.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-object)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-xdg)

(defvar elwl-layer-shell--pending-acks
  (make-hash-table :test #'eq :weakness 'key)
  "Map layer surfaces to (SERIAL . TIMER) for coalesced acknowledgement.")

(defvar elwl-layer-shell--layer-surfaces
  (make-hash-table :test #'eq :weakness 'value)
  "Map layer surfaces to the wl_surface they were created for.")

(defvar elwl-layer-shell--surface-layers
  (make-hash-table :test #'eq :weakness 'key)
  "Map wl_surface objects to the layer surface created for them.")

(defvar elwl-layer-shell--ignore-acks nil
  "When non-nil, `elwl-layer-surface-ack-latest' drops acknowledgements.
`elwl-surface-unmap' binds this while it drains the configure events that
the compositor invalidated with the unmap commit.")

(defun elwl-layer-surface-for-surface (surface)
  "Return the layer surface created for wl_surface SURFACE, or nil."
  (gethash surface elwl-layer-shell--surface-layers))

(defun elwl-layer-shell--flush-ack (layer-surface)
  "Acknowledge the newest queued serial for LAYER-SURFACE."
  (let ((entry (gethash layer-surface elwl-layer-shell--pending-acks)))
    (when entry
      (remhash layer-surface elwl-layer-shell--pending-acks)
      (unless (elwl-object-destroyed layer-surface)
        (condition-case err
            (elwl-layer-surface-ack-configure layer-surface (car entry))
          (error
           (message "Layer-surface ack error: %S" err)))))))

(defun elwl-layer-surface-ack-flush (layer-surface)
  "Send any queued configure acknowledgement for LAYER-SURFACE now.
`elwl-surface-commit' calls this before every commit, so an acknowledgement
always reaches the compositor ahead of the buffer it acknowledges."
  (elwl-layer-shell--flush-ack layer-surface)
  layer-surface)

(defun elwl-layer-surface-ack-latest (layer-surface serial)
  "Queue the newest configure SERIAL for LAYER-SURFACE.
Multiple calls before the next event-loop turn coalesce to one
acknowledgement using the newest serial.  Acknowledgements are dropped
while `elwl-surface-unmap' drains configure events invalidated by the
unmap commit.  Return LAYER-SURFACE."
  (unless (and (elwl-object-p layer-surface)
               (eq (elwl-object-interface layer-surface)
                   'zwlr-layer-surface-v1))
    (error "Expected a zwlr-layer-surface-v1, got %S" layer-surface))
  (unless (or elwl-layer-shell--ignore-acks
              (elwl-object-destroyed layer-surface))
    (let ((entry (gethash layer-surface elwl-layer-shell--pending-acks)))
      (if entry
          (setcar entry serial)
        (puthash layer-surface
                 (cons serial
                       (run-at-time
                        0 nil
                        (lambda ()
                          (elwl-layer-shell--flush-ack layer-surface))))
                 elwl-layer-shell--pending-acks))))
  layer-surface)

(defun elwl-layer-surface-request-configure (layer-surface)
  "Commit LAYER-SURFACE's wl_surface with no new buffer.
The compositor answers with a fresh configure.  Use this to remap a layer
surface after `elwl-surface-unmap': reapply size, anchors, margins and
exclusive zone first, then present the frame from the configure listener."
  (let ((surface (gethash layer-surface elwl-layer-shell--layer-surfaces)))
    (unless surface
      (error "Not a layer surface created by elwl: %S" layer-surface))
    (unless (elwl-object-destroyed surface)
      (elwl-surface-commit surface))
    layer-surface))

(defun elwl-layer-shell--flush-before-commit (surface)
  "Send a queued acknowledgement for SURFACE's layer surface, if any."
  (when-let* ((layer-surface
               (elwl-layer-surface-for-surface surface)))
    (elwl-layer-surface-ack-flush layer-surface)))

(defun elwl-layer-shell--drain-after-unmap (surface)
  "Drain configure events that SURFACE's unmap commit invalidated.
The compositor destroys every configure it sent before it processed the
unmap, so acknowledging one of them afterwards is a protocol error."
  (when (elwl-layer-surface-for-surface surface)
    (let ((elwl-layer-shell--ignore-acks t))
      (elwl-roundtrip (elwl-object-connection surface)))))

(defvar elwl-layer-shell--hooks-installed nil
  "Non-nil once the surface lifecycle hooks have been installed.")

(defun elwl-layer-shell--install-hooks ()
  "Install the surface lifecycle hooks used by layer surfaces."
  (unless elwl-layer-shell--hooks-installed
    (add-hook 'elwl-surface-before-commit-functions
              #'elwl-layer-shell--flush-before-commit)
    (add-hook 'elwl-surface-after-unmap-functions
              #'elwl-layer-shell--drain-after-unmap)
    (setq elwl-layer-shell--hooks-installed t)))

(defun elwl-layer-shell-bind (registry &optional version)
  "Bind zwlr_layer_shell_v1 from REGISTRY.
VERSION defaults to the advertised version.  Return the layer-shell object."
  (elwl-layer-shell--install-hooks)
  (elwl-registry-bind registry 'zwlr-layer-shell-v1 version))

(cl-defun elwl-layer-shell-create (layer-shell surface &key output
                                               (layer 'top)
                                               (namespace "elwl"))
  "Create a layer surface for SURFACE on LAYER-SHELL.
OUTPUT may be nil.  LAYER is one of `background', `bottom', `top', or
`overlay'.  NAMESPACE is the layer namespace string.  Return the new
zwlr_layer_surface_v1 object."
  (elwl-layer-shell--install-hooks)
  (unless (and (elwl-object-p surface)
               (eq (elwl-object-interface surface) 'wl-surface))
    (error "Expected a wl_surface object, got %S" surface))
  (let* ((connection (elwl-object-connection layer-shell))
         (layer-surface (elwl-object-create
                         connection 'zwlr-layer-surface-v1
                         (elwl-object-version layer-shell))))
    (elwl-request layer-shell 'get-layer-surface
                  (list (cons 'id layer-surface)
                        (cons 'surface surface)
                        (cons 'output output)
                        (cons 'layer layer)
                        (cons 'namespace namespace)))
    (puthash layer-surface surface elwl-layer-shell--layer-surfaces)
    (puthash surface layer-surface elwl-layer-shell--surface-layers)
    layer-surface))

(defun elwl-layer-surface-set-size (layer-surface width height)
  "Set LAYER-SURFACE size to WIDTH by HEIGHT pixels."
  (elwl-request layer-surface 'set-size
                (list (cons 'width width) (cons 'height height)))
  layer-surface)

(defun elwl-layer-surface-set-anchor (layer-surface anchor)
  "Set LAYER-SURFACE ANCHOR.
ANCHOR may be an integer bitmask or a list of symbols such as
`(bottom left)'."
  (elwl-request layer-surface 'set-anchor (list (cons 'anchor anchor)))
  layer-surface)

(defun elwl-layer-surface-set-exclusive-zone (layer-surface zone)
  "Set LAYER-SURFACE exclusive ZONE in pixels."
  (elwl-request layer-surface 'set-exclusive-zone (list (cons 'zone zone)))
  layer-surface)

(defun elwl-layer-surface-set-margin (layer-surface top right bottom left)
  "Set LAYER-SURFACE margins TOP, RIGHT, BOTTOM, and LEFT."
  (elwl-request layer-surface 'set-margin
                (list (cons 'top top) (cons 'right right)
                      (cons 'bottom bottom) (cons 'left left)))
  layer-surface)

(defun elwl-layer-surface-set-keyboard-interactivity (layer-surface mode)
  "Set keyboard interactivity MODE on LAYER-SURFACE.
MODE is `none', `exclusive', or `on-demand'."
  (elwl-request layer-surface 'set-keyboard-interactivity
                (list (cons 'keyboard-interactivity mode)))
  layer-surface)

(defun elwl-layer-surface-set-layer (layer-surface layer)
  "Move LAYER-SURFACE to LAYER.
LAYER is `background', `bottom', `top', or `overlay'.  Requires protocol
version 2."
  (elwl-request layer-surface 'set-layer (list (cons 'layer layer)))
  layer-surface)

(defun elwl-layer-surface-set-exclusive-edge (layer-surface edge)
  "Set the exclusive EDGE of LAYER-SURFACE.
EDGE is one of `top', `bottom', `left', or `right'.  Requires protocol
version 5."
  (elwl-request layer-surface 'set-exclusive-edge (list (cons 'edge edge)))
  layer-surface)

(defun elwl-layer-surface-get-popup (layer-surface popup)
  "Assign POPUP as a child of LAYER-SURFACE.
POPUP must be an `elwl-xdg-popup' created with a nil xdg_surface parent.
Call this before committing the popup's initial state."
  (unless (elwl-xdg-popup-p popup)
    (error "Expected an elwl-xdg-popup, got %S" popup))
  (elwl-request layer-surface 'get-popup
                (list (cons 'popup (elwl-xdg-popup-object popup))))
  popup)

(defun elwl-layer-surface-ack-configure (layer-surface serial)
  "Acknowledge the configure event SERIAL on LAYER-SURFACE."
  (elwl-request layer-surface 'ack-configure (list (cons 'serial serial)))
  layer-surface)

(defun elwl-layer-surface-destroy (layer-surface)
  "Destroy LAYER-SURFACE and cancel any queued configure acknowledgement."
  (let ((entry (gethash layer-surface elwl-layer-shell--pending-acks)))
    (when entry
      (cancel-timer (cdr entry))
      (remhash layer-surface elwl-layer-shell--pending-acks)))
  (let ((surface (gethash layer-surface elwl-layer-shell--layer-surfaces)))
    (when surface
      (remhash surface elwl-layer-shell--surface-layers)
      (remhash layer-surface elwl-layer-shell--layer-surfaces)))
  (elwl-object-destroy layer-surface))

(provide 'elwl-layer-shell)
;;; elwl-layer-shell.el ends here
