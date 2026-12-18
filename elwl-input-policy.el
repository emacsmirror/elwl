;;; elwl-input-policy.el --- Focus, grabs, and event routing -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; A small policy layer on top of wl_seat/wl_keyboard/wl_pointer:
;;
;; - tracks keyboard and pointer focus surfaces from enter/leave events;
;; - routes events to per-surface handlers;
;; - maintains a grab stack for popup/menu input;
;; - optionally translates key events through the XKB keymap and, when
;;   explicitly requested, injects the resulting Emacs key sequence via
;;   `elwl-input-inject-key'.  Handlers remain the primary API.
;;
;; It does not implement compositor-side grabs by itself.  A caller that
;; issues xdg_popup.grab should also call `elwl-input-policy-grab' for the
;; popup surface, and release it on popup_done.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-input)
(require 'elwl-keyboard)
(require 'elwl-pointer)
(require 'elwl-xdg)
(require 'elwl-seat)

(cl-defstruct (elwl-input-policy (:constructor elwl-input-policy--make)
                                 (:copier nil))
  "Keyboard/pointer focus and grab policy for a seat."
  (seat nil :read-only t)
  (keyboard nil :read-only t)
  (pointer nil :read-only t)
  (keyboard-focus nil)
  (pointer-focus nil)
  (grab-stack nil)
  (surfaces (make-hash-table :test #'eql))
  (key-handler nil)
  (pointer-handler nil)
  (inject nil))

(defun elwl-input-policy--surface-key (surface)
  "Return the hash key for SURFACE."
  (if (elwl-object-p surface) (elwl-object-id surface) surface))

(defun elwl-input-policy--resolve-surface (policy id)
  "Resolve Wayland surface ID or object through POLICY's connection."
  (cond
   ((null id) nil)
   ((elwl-object-p id) id)
   ((= id 0) nil)
   (t
    (let* ((seat (elwl-input-policy-seat policy))
           (seat-object (and seat (elwl-seat-object seat)))
           (connection (and seat-object
                            (elwl-object-connection seat-object)))
           (object (and connection
                        (elwl-connection-object connection id))))
      (or object id)))))

(defun elwl-input-policy-register-surface (policy surface handler)
  "Route events for SURFACE to HANDLER on POLICY.
HANDLER is called with one event plist.  Return SURFACE."
  (puthash (elwl-input-policy--surface-key surface) handler
           (elwl-input-policy-surfaces policy))
  surface)

(defun elwl-input-policy-unregister-surface (policy surface)
  "Remove SURFACE's handler from POLICY."
  (remhash (elwl-input-policy--surface-key surface)
           (elwl-input-policy-surfaces policy))
  surface)

(cl-defun elwl-input-policy-grab (policy surface &key (keyboard t) (pointer t))
  "Push a grab for SURFACE on POLICY.
KEYBOARD and POINTER select which event streams are grabbed.  Return the
grab frame."
  (let ((frame (list :surface surface
                     :keyboard keyboard
                     :pointer pointer)))
    (push frame (elwl-input-policy-grab-stack policy))
    frame))

(defun elwl-input-policy-ungrab (policy &optional surface)
  "Pop POLICY's most recent grab, or the top grab for SURFACE."
  (let* ((stack (elwl-input-policy-grab-stack policy))
         (cell (if surface
                   (cl-find-if (lambda (frame)
                                 (equal (plist-get frame :surface) surface))
                               stack)
                 (car stack))))
    (when cell
      (setf (elwl-input-policy-grab-stack policy)
            (delq cell stack)))
    cell))

(defun elwl-input-policy--grab-target (policy kind)
  "Return POLICY's active grab surface for KIND, or nil."
  (let ((frame
         (cl-find-if
          (lambda (entry)
            (if (eq kind 'keyboard)
                (plist-get entry :keyboard)
              (plist-get entry :pointer)))
          (elwl-input-policy-grab-stack policy))))
    (and frame (plist-get frame :surface))))

(defun elwl-input-policy--target (policy kind)
  "Return POLICY's target surface for KIND."
  (or (elwl-input-policy--grab-target policy kind)
      (if (eq kind 'keyboard)
          (elwl-input-policy-keyboard-focus policy)
        (elwl-input-policy-pointer-focus policy))))

(defun elwl-input-policy--handler (policy kind target)
  "Return POLICY's handler for TARGET and KIND."
  (or (gethash (elwl-input-policy--surface-key target)
               (elwl-input-policy-surfaces policy))
      (if (eq kind 'keyboard)
          (elwl-input-policy-key-handler policy)
        (elwl-input-policy-pointer-handler policy))))

(defun elwl-input-policy--dispatch (policy kind target event)
  "Dispatch EVENT to TARGET for KIND on POLICY."
  (let ((handler (elwl-input-policy--handler policy kind target)))
    (when handler
      (funcall handler event)))
  event)

(defun elwl-input-policy--dispatch-event (policy kind event)
  "Add POLICY's current target for KIND to EVENT and dispatch it."
  (let* ((target (elwl-input-policy--target policy kind))
         (event (plist-put (copy-sequence event) :target target)))
    (elwl-input-policy--dispatch policy kind target event)))

(defun elwl-input-policy-grab-popup (policy popup seat serial)
  "Issue xdg_popup.grab for POPUP and mirror it in POLICY.
SEAT may be an `elwl-seat' or a raw wl_seat object.  The local grab is
released automatically when POPUP receives popup_done."
  (let* ((surface (elwl-xdg-popup-surface popup))
         (seat-object (if (elwl-seat-p seat)
                          (elwl-seat-object seat)
                        seat)))
    (elwl-xdg-popup-grab popup seat-object serial)
    (elwl-input-policy-grab policy surface)
    (elwl-object-add-listener
     (elwl-xdg-popup-object popup) 'popup-done
     (lambda (_object _arguments)
       (elwl-input-policy-ungrab policy surface)))
    popup))

(defun elwl-input-inject-key (key-sequence)
  "Append KEY-SEQUENCE to `unread-command-events'.
This is an opt-in adapter for keyboard-like clients; it preserves the order
of already queued events."
  (when key-sequence
    (setq unread-command-events
          (append unread-command-events
                  (listify-key-sequence key-sequence))))
  key-sequence)

(defun elwl-input-policy--maybe-inject (policy event)
  "Inject EVENT's key sequence according to POLICY's INJECT setting."
  (let ((inject (elwl-input-policy-inject policy))
        (sequence (plist-get event :key-sequence)))
    (when (and inject sequence (plist-get event :target))
      (if (functionp inject)
          (funcall inject sequence event)
        (elwl-input-inject-key sequence)))))

(defun elwl-input-policy--handle-key (policy arguments)
  "Translate and dispatch a wl_keyboard key event ARGUMENTS on POLICY."
  (let* ((keyboard (elwl-input-policy-keyboard policy))
         (target (elwl-input-policy--target policy 'keyboard))
         (translated (elwl-keyboard-translate-key keyboard arguments))
         (event (append (list :type 'key
                              :target target
                              :raw arguments
                              :serial (alist-get 'serial arguments)
                              :time (alist-get 'time arguments)
                              :state (alist-get 'state arguments))
                        translated)))
    (when (eq (alist-get 'state arguments) 'pressed)
      (elwl-input-policy--maybe-inject policy event))
    (elwl-input-policy--dispatch policy 'keyboard target event)))

(defun elwl-input-policy--handle-pointer (policy event-name arguments)
  "Dispatch a pointer EVENT-NAME with ARGUMENTS on POLICY."
  (let* ((target (elwl-input-policy--target policy 'pointer))
         (event (list :type 'pointer
                      :event event-name
                      :target target
                      :raw arguments)))
    (elwl-input-policy--dispatch policy 'pointer target event)))

(defun elwl-input-policy--keyboard-enter (policy arguments)
  "Update POLICY's keyboard focus from ARGUMENTS."
  (setf (elwl-input-policy-keyboard-focus policy)
        (elwl-input-policy--resolve-surface
         policy (alist-get 'surface arguments))))

(defun elwl-input-policy--keyboard-leave (policy arguments)
  "Clear POLICY's keyboard focus if ARGUMENTS leaves the current surface."
  (let ((surface (elwl-input-policy--resolve-surface
                  policy (alist-get 'surface arguments))))
    (when (equal surface (elwl-input-policy-keyboard-focus policy))
      (setf (elwl-input-policy-keyboard-focus policy) nil))))

(defun elwl-input-policy--pointer-enter (policy arguments)
  "Update POLICY's pointer focus from ARGUMENTS and dispatch an enter event."
  (setf (elwl-input-policy-pointer-focus policy)
        (elwl-input-policy--resolve-surface
         policy (alist-get 'surface arguments)))
  (elwl-input-policy--handle-pointer policy 'enter arguments))

(defun elwl-input-policy--pointer-leave (policy arguments)
  "Dispatch a leave event for ARGUMENTS and clear POLICY's pointer focus."
  (elwl-input-policy--handle-pointer policy 'leave arguments)
  (let ((surface (elwl-input-policy--resolve-surface
                  policy (alist-get 'surface arguments))))
    (when (equal surface (elwl-input-policy-pointer-focus policy))
      (setf (elwl-input-policy-pointer-focus policy) nil))))

(cl-defun elwl-input-policy-create (seat &key key-handler pointer-handler
                                            (inject nil))
  "Create an input policy for SEAT.
KEY-HANDLER and POINTER-HANDLER are fallbacks for events without a
per-surface handler.  INJECT is nil, t, or a function.  With t, pressed
translated keys with a target surface are appended via
`elwl-input-inject-key'; with a function, it is called as
\(FUNCTION KEY-SEQUENCE EVENT).  Handlers still receive every event."
  (let* ((keyboard (elwl-seat-get-keyboard seat))
         (pointer (elwl-seat-get-pointer seat))
         (policy (elwl-input-policy--make
                  :seat seat
                  :keyboard keyboard
                  :pointer pointer
                  :key-handler key-handler
                  :pointer-handler pointer-handler
                  :inject inject)))
    (elwl-object-add-listener
     (elwl-keyboard-object keyboard) 'enter
     (lambda (_object arguments)
       (elwl-input-policy--keyboard-enter policy arguments)))
    (elwl-object-add-listener
     (elwl-keyboard-object keyboard) 'leave
     (lambda (_object arguments)
       (elwl-input-policy--keyboard-leave policy arguments)))
    (elwl-object-add-listener
     (elwl-keyboard-object keyboard) 'key
     (lambda (_object arguments)
       (elwl-input-policy--handle-key policy arguments)))
    (elwl-object-add-listener
     (elwl-pointer-object pointer) 'enter
     (lambda (_object arguments)
       (elwl-input-policy--pointer-enter policy arguments)))
    (elwl-object-add-listener
     (elwl-pointer-object pointer) 'leave
     (lambda (_object arguments)
       (elwl-input-policy--pointer-leave policy arguments)))
    (dolist (event '(motion button axis frame axis-source axis-stop
                     axis-discrete axis-value120 axis-relative-direction))
      (elwl-object-add-listener
       (elwl-pointer-object pointer) event
       (lambda (_object arguments)
         (elwl-input-policy--handle-pointer policy event arguments))))
    policy))

(provide 'elwl-input-policy)
;;; elwl-input-policy.el ends here
