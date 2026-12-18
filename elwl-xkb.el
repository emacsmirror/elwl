;;; elwl-xkb.el --- Minimal XKB keymap translation -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; The compositor sends a compiled XKB keymap through wl_keyboard.keymap.  This
;; module parses the parts needed to turn a Wayland keycode + modifier state
;; into an Emacs key sequence: keycode names, the first symbol group, and the
;; standard XKB modifier indices.
;;
;; This is deliberately a small parser, not a full XKB implementation.  It
;; handles the common compiled-keymap shape:
;;
;;   <AD01> = 24;
;;   key <AD01> { [ q, Q ] };
;;
;; Keymaps with multiple groups, complex actions, or unsupported keysyms fall
;; back to raw keycodes via the translated event's :key-sequence being nil.
;; Callers can override `elwl-xkb-emacs-modifiers' or provide their own
;; translation on top of the event plist.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(cl-defstruct (elwl-xkb (:constructor elwl-xkb--make) (:copier nil))
  "A parsed subset of an XKB keymap."
  (keycodes (make-hash-table :test #'equal) :read-only t)
  (symbols (make-hash-table :test #'equal) :read-only t)
  (codes (make-hash-table :test #'eql) :read-only t))

(defconst elwl-xkb--modifier-indices
  '("shift" "lock" "control" "mod1" "mod2" "mod3" "mod4" "mod5")
  "XKB modifier indices in bit order.")

(defcustom elwl-xkb-emacs-modifiers
  '(("control" . "C-")
    ("mod1" . "M-")
    ("mod4" . "s-")
    ("mod5" . "A-"))
  "Mapping from XKB modifier names to Emacs key prefixes.
Shift is represented by choosing the shifted symbol level; Lock toggles it
for alphabetic keys.  Mod2 (usually Num Lock) is ignored."
  :type '(alist :key-type string :value-type string)
  :group 'elwl)

(defconst elwl-xkb--keysym-chars
  '(("space" . 32)
    ("exclam" . 33)
    ("quotedbl" . 34)
    ("numbersign" . 35)
    ("dollar" . 36)
    ("percent" . 37)
    ("ampersand" . 38)
    ("apostrophe" . 39)
    ("quoteright" . 39)
    ("parenleft" . 40)
    ("parenright" . 41)
    ("asterisk" . 42)
    ("plus" . 43)
    ("comma" . 44)
    ("minus" . 45)
    ("period" . 46)
    ("slash" . 47)
    ("colon" . 58)
    ("semicolon" . 59)
    ("less" . 60)
    ("equal" . 61)
    ("greater" . 62)
    ("question" . 63)
    ("at" . 64)
    ("bracketleft" . 91)
    ("backslash" . 92)
    ("bracketright" . 93)
    ("asciicircum" . 94)
    ("underscore" . 95)
    ("grave" . 96)
    ("quoteleft" . 96)
    ("braceleft" . 123)
    ("bar" . 124)
    ("braceright" . 125)
    ("asciitilde" . 126))
  "Common XKB keysym names that map to printable characters.")

(defconst elwl-xkb--keysym-keys
  '(("Return" . "return")
    ("KP_Enter" . "kp-enter")
    ("BackSpace" . "backspace")
    ("Tab" . "tab")
    ("ISO_Left_Tab" . "tab")
    ("Escape" . "escape")
    ("Delete" . "delete")
    ("Insert" . "insert")
    ("Home" . "home")
    ("End" . "end")
    ("Prior" . "prior")
    ("Next" . "next")
    ("Left" . "left")
    ("Right" . "right")
    ("Up" . "up")
    ("Down" . "down")
    ("Shift_L" . nil)
    ("Shift_R" . nil)
    ("Control_L" . nil)
    ("Control_R" . nil)
    ("Alt_L" . nil)
    ("Alt_R" . nil)
    ("Meta_L" . nil)
    ("Meta_R" . nil)
    ("Super_L" . nil)
    ("Super_R" . nil)
    ("Caps_Lock" . nil)
    ("Num_Lock" . nil)
    ("F1" . "f1")
    ("F2" . "f2")
    ("F3" . "f3")
    ("F4" . "f4")
    ("F5" . "f5")
    ("F6" . "f6")
    ("F7" . "f7")
    ("F8" . "f8")
    ("F9" . "f9")
    ("F10" . "f10")
    ("F11" . "f11")
    ("F12" . "f12"))
  "XKB keysym names that map to named Emacs keys.")

(defun elwl-xkb--keysym-info (name)
  "Return (CHAR . EMACS-KEY) for XKB keysym NAME."
  (cond
   ((or (null name) (string= name "NoSymbol") (string= name "VoidSymbol"))
    nil)
   ((= (length name) 1)
    (cons (string-to-char name) nil))
   ((string-match "\\`U\\+\\([0-9A-Fa-f]+\\)\\'" name)
    (cons (string-to-number (match-string 1 name) 16) nil))
   ((string-match "\\`0x\\([0-9A-Fa-f]+\\)\\'" name)
    (cons (string-to-number (match-string 1 name) 16) nil))
   ((assoc name elwl-xkb--keysym-chars)
    (cons (cdr (assoc name elwl-xkb--keysym-chars)) nil))
   ((assoc name elwl-xkb--keysym-keys)
    (let ((key (cdr (assoc name elwl-xkb--keysym-keys))))
      (and key (cons nil key))))
   (t nil)))

(defun elwl-xkb-parse (text)
  "Parse the compiled XKB keymap TEXT into an `elwl-xkb'.
Only the keycodes and the first symbol group per key are retained."
  (let ((xkb (elwl-xkb--make)))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward
              "<\\([^>]+\\)>[ \t]*=[ \t]*\\([0-9]+\\)[ \t]*;"
              nil t)
        (puthash (match-string-no-properties 1)
                 (string-to-number (match-string-no-properties 2))
                 (elwl-xkb-keycodes xkb)))
      (goto-char (point-min))
      (while (re-search-forward
              "^[ \t]*key[ \t]*<\\([^>]+\\)>[ \t]*{\\([^}]*\\)}"
              nil t)
        (let* ((name (match-string-no-properties 1))
               (body (match-string-no-properties 2))
               (open (string-match "\\[" body)))
          (when open
            (let* ((close (string-match "\\]" body open))
                   (names (when close
                            (mapcar #'string-trim
                                    (split-string
                                     (substring body (1+ open) close)
                                     ",")))))
              (when names
                (puthash name names (elwl-xkb-symbols xkb)))))))
      (maphash
       (lambda (name symbols)
         (let ((code (gethash name (elwl-xkb-keycodes xkb))))
           (when code
             (puthash code symbols (elwl-xkb-codes xkb)))))
       (elwl-xkb-symbols xkb)))
    xkb))

(defun elwl-xkb--modifier-names (depressed latched locked)
  "Return XKB modifier names set in DEPRESSED, LATCHED, or LOCKED."
  (let ((mask (logior (or depressed 0) (or latched 0) (or locked 0)))
        (result nil))
    (cl-loop for name in elwl-xkb--modifier-indices
             for bit from 0
             when (/= 0 (logand mask (ash 1 bit)))
             do (push name result))
    (nreverse result)))

(defun elwl-xkb--level (modifiers)
  "Return the symbol level for XKB MODIFIERS.
This handles Shift and Caps Lock for the first group."
  (let ((depressed (or (plist-get modifiers :mods-depressed) 0))
        (locked (or (plist-get modifiers :mods-locked) 0)))
    (if (or (/= 0 (logand depressed 1)) ; Shift
            (/= 0 (logand locked 1)))   ; Lock/Caps
        1
      0)))

(defun elwl-xkb-translate (xkb keycode modifiers)
  "Translate KEYCODE and MODIFIERS with XKB.
MODIFIERS is the keyboard modifier plist.  Return a plist with :keysym,
:char, :key-sequence, and :modifiers."
  (let* ((symbols (gethash keycode (elwl-xkb-codes xkb)))
         (level (elwl-xkb--level modifiers))
         (keysym (or (nth level symbols) (car symbols)))
         (info (and keysym (elwl-xkb--keysym-info keysym)))
         (char (car-safe info))
         (key (cdr-safe info))
         (modifier-names (elwl-xkb--modifier-names
                          (plist-get modifiers :mods-depressed)
                          (plist-get modifiers :mods-latched)
                          (plist-get modifiers :mods-locked)))
         (prefix (mapconcat (lambda (name)
                              (or (cdr (assoc name
                                              elwl-xkb-emacs-modifiers))
                                  ""))
                            modifier-names ""))
         (sequence (cond
                    ((and char prefix)
                     (ignore-error error
                       (kbd (concat prefix
                                    (char-to-string char)))))
                    (char
                     (ignore-error error (kbd (char-to-string char))))
                    (key
                     (ignore-error error (kbd (concat prefix "<" key ">"))))
                    (t nil))))
    (list :keycode keycode
          :keysym keysym
          :char char
          :modifiers modifier-names
          :key-sequence sequence)))

(defun elwl-xkb-translate-key (xkb keycode modifiers)
  "Compatibility alias for `elwl-xkb-translate'.
Translate KEYCODE and MODIFIERS with XKB.
MODIFIERS is the keyboard modifier plist.  Return a plist with :keysym,
:char, :key-sequence, and :modifiers."
  (elwl-xkb-translate xkb keycode modifiers))

(provide 'elwl-xkb)
;;; elwl-xkb.el ends here
