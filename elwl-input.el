;;; elwl-input.el --- Shared input helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; Small helpers shared by the wl_seat, keyboard, pointer, and output modules:
;; native-endian uint32 arrays, enum decoding, and reading descriptor-backed
;; data such as an XKB keymap.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-object)
(require 'elwl-wire)

(defun elwl-input--u32-array (bytes)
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

(defun elwl-input--enum-name (object interface-name enum-name value)
  "Return the enum symbol for VALUE on INTERFACE-NAME for OBJECT.
Unknown values are returned as integers."
  (let* ((connection (elwl-object-connection object))
         (interface (elwl-connection-interface connection interface-name))
         (enum (and interface (elwl-interface-enum interface enum-name)))
         (entry (and enum (elwl-enum-entry-by-value enum value))))
    (or (and entry (elwl-enum-entry-name entry)) value)))

(defun elwl-input--enum-names (object interface-name enum-name value)
  "Return enum symbols for bitmask VALUE on INTERFACE-NAME for OBJECT."
  (let* ((connection (elwl-object-connection object))
         (interface (elwl-connection-interface connection interface-name))
         (enum (and interface (elwl-interface-enum interface enum-name))))
    (when enum
      (cl-loop for entry in (elwl-enum-entries enum)
               when (/= 0 (logand value (elwl-enum-entry-value entry)))
               collect (elwl-enum-entry-name entry)))))

(defun elwl-input--read-fd (fd)
  "Read FD to a string and close it.
This is used for wl_keyboard keymaps.  Returns nil if the descriptor cannot
be read through /proc/self/fd."
  (when (and fd (fd-fairy-process-fd-p fd))
    (unwind-protect
        (let* ((number (fd-fairy-process-fd-number fd))
               (path (format "/proc/self/fd/%d" number)))
          (when (file-exists-p path)
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally path)
              (decode-coding-string (buffer-string) 'utf-8))))
      (fd-fairy-process-close-fd fd))))

(provide 'elwl-input)
;;; elwl-input.el ends here
