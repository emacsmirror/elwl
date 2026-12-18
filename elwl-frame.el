;;; elwl-frame.el --- Wayland frame scheduling and animation -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; A per-surface frame scheduler built on `wl_surface.frame'.  It:
;;
;; - keeps at most one outstanding frame callback per surface;
;; - coalesces redraw requests made while a callback is outstanding;
;; - calls a render function once per compositor frame;
;; - re-arms only when the render function asks for another frame.
;;
;; This is compositor frame scheduling, not Emacs redisplay.  The render
;; function is responsible for attaching/committing a buffer and for
;; respecting `elwl-shm-buffer-busy-p'.

;;; Code:

(require 'cl-lib)
(require 'elwl-surface)

(cl-defstruct (elwl-frame-scheduler (:constructor elwl-frame--make)
                                    (:copier nil))
  "A frame scheduler for one wl_surface."
  (surface nil :read-only t)
  (function nil :read-only t)
  (callback nil)
  (pending nil)
  (stopped nil)
  (start-time 0.0 :read-only t)
  (frames 0 :type integer))

(defun elwl-frame--arm (scheduler)
  "Arm one frame callback for SCHEDULER."
  (setf (elwl-frame-scheduler-callback scheduler)
        (elwl-surface-frame-callback
         (elwl-frame-scheduler-surface scheduler)
         (lambda (_callback _arguments)
           (elwl-frame--done scheduler)))))

(defun elwl-frame--done (scheduler)
  "Handle a completed frame for SCHEDULER."
  (unless (elwl-frame-scheduler-stopped scheduler)
    (setf (elwl-frame-scheduler-callback scheduler) nil)
    (cl-incf (elwl-frame-scheduler-frames scheduler))
    (let ((pending (elwl-frame-scheduler-pending scheduler))
          (elapsed (- (float-time)
                      (elwl-frame-scheduler-start-time scheduler))))
      (setf (elwl-frame-scheduler-pending scheduler) nil)
      (when pending
        (funcall (elwl-frame-scheduler-function scheduler)
                 (elwl-frame-scheduler-surface scheduler)
                 elapsed)))))

(defun elwl-frame-request (scheduler)
  "Request a redraw frame from SCHEDULER.
Requests made while a frame callback is outstanding are coalesced."
  (unless (elwl-frame-scheduler-p scheduler)
    (signal 'wrong-type-argument (list 'elwl-frame-scheduler-p scheduler)))
  (unless (elwl-frame-scheduler-stopped scheduler)
    (setf (elwl-frame-scheduler-pending scheduler) t)
    (unless (elwl-frame-scheduler-callback scheduler)
      (elwl-frame--arm scheduler)))
  scheduler)

(defun elwl-frame-start (surface function)
  "Start a frame scheduler for SURFACE and call FUNCTION each frame.
FUNCTION is called as \\(FUNCTION SURFACE ELAPSED).  It must call
`elwl-frame-request' to schedule another frame.  Return the scheduler."
  (unless (and (elwl-object-p surface)
               (eq (elwl-object-interface surface) 'wl-surface))
    (error "Expected a wl_surface object, got %S" surface))
  (let ((scheduler (elwl-frame--make
                    :surface surface
                    :function function
                    :start-time (float-time))))
    (elwl-frame-request scheduler)
    scheduler))

(defun elwl-frame-stop (scheduler)
  "Stop SCHEDULER and cancel its outstanding callback listener."
  (when (elwl-frame-scheduler-p scheduler)
    (setf (elwl-frame-scheduler-stopped scheduler) t)
    (setf (elwl-frame-scheduler-pending scheduler) nil)
    (let ((callback (elwl-frame-scheduler-callback scheduler)))
      (when callback
        (elwl-object-invalidate callback)))
    (setf (elwl-frame-scheduler-callback scheduler) nil))
  scheduler)

(provide 'elwl-frame)
;;; elwl-frame.el ends here
