;;; elwl-input-policy-test.el --- input translation and focus/grab tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; Unit tests for the XKB keymap translator and the focus/grab policy.  These
;; do not need a compositor or a fixture server.

;;; Code:

(require 'ert)
(require 'elwl-xkb)
(require 'elwl-keyboard)
(require 'elwl-input-policy)

(defconst elwl-input-policy-test--keymap
  (concat
   "xkb_keymap {\n"
   " xkb_keycodes \"test\" {\n"
   "  <AD01> = 24; <AC01> = 38; <RTRN> = 36;\n"
   " };\n"
   " xkb_symbols \"test\" {\n"
   "  key <AD01> { [ q, Q ] };\n"
   "  key <AC01> { [ a, A ] };\n"
   "  key <RTRN> { [ Return ] };\n"
   " };\n"
   "};\n"))

(ert-deftest elwl-xkb-translate-keymap ()
  "Keycodes, shift levels, modifiers, and named keys translate."
  (let* ((xkb (elwl-xkb-parse elwl-input-policy-test--keymap))
         (plain (elwl-xkb-translate xkb 38 nil))
         (shift (elwl-xkb-translate xkb 38 '(:mods-depressed 1)))
         (control (elwl-xkb-translate xkb 38 '(:mods-depressed 4)))
         (return (elwl-xkb-translate xkb 36 nil)))
    (should (equal (plist-get plain :keysym) "a"))
    (should (= (plist-get plain :char) ?a))
    (should (equal (plist-get shift :keysym) "A"))
    (should (= (plist-get shift :char) ?A))
    (should (equal (plist-get control :key-sequence) (kbd "C-a")))
    (should (equal (plist-get return :keysym) "Return"))
    (should (plist-get return :key-sequence))
    (let ((keyboard (elwl-keyboard--make
                     :keymap-table xkb
                     :modifiers '(:mods-depressed 4)
                     :last-key '((key . 38)))))
      (should (equal (plist-get (elwl-keyboard-translate-key keyboard)
                                :key-sequence)
                     (kbd "C-a"))))))

(ert-deftest elwl-input-policy-focus-and-grab ()
  "Keyboard/pointer focus and grabs route to registered handlers."
  (let* ((calls nil)
         (policy (elwl-input-policy--make
                  :key-handler
                  (lambda (event) (push (list 'global event) calls))))
         (one (lambda (event) (push (list 'one event) calls)))
         (two (lambda (event) (push (list 'two event) calls))))
    (elwl-input-policy-register-surface policy 1 one)
    (elwl-input-policy-register-surface policy 2 two)
    (setf (elwl-input-policy-keyboard-focus policy) 1)
    (elwl-input-policy--dispatch-event policy 'keyboard '(:type key))
    (should (eq (caar calls) 'one))
    (elwl-input-policy-grab policy 2)
    (elwl-input-policy--dispatch-event policy 'keyboard '(:type key))
    (should (eq (caar calls) 'two))
    (elwl-input-policy-ungrab policy)
    (elwl-input-policy--dispatch-event policy 'keyboard '(:type key))
    (should (eq (caar calls) 'one))
    (setf (elwl-input-policy-keyboard-focus policy) nil)
    (elwl-input-policy--dispatch-event policy 'keyboard '(:type key))
    (should (eq (caar calls) 'global))
    (setf (elwl-input-policy-pointer-focus policy) 2)
    (elwl-input-policy--dispatch-event policy 'pointer '(:type pointer))
    (should (eq (caar calls) 'two))))


(ert-deftest elwl-input-injection-adapter ()
  "Explicit injection appends keys and skips releases/unfocused events."
  (let ((unread-command-events (list ?x)))
    (elwl-input-inject-key (kbd "C-a"))
    (should (equal unread-command-events
                   (append (list ?x)
                           (listify-key-sequence (kbd "C-a"))))))
  (let* ((xkb (elwl-xkb-parse elwl-input-policy-test--keymap))
         (keyboard (elwl-keyboard--make
                    :keymap-table xkb
                    :modifiers nil))
         (injected nil)
         (dispatched nil)
         (policy (elwl-input-policy--make
                  :keyboard keyboard
                  :inject
                  (lambda (sequence event)
                    (setq injected (list sequence event))))))
    (elwl-input-policy-register-surface
     policy 1 (lambda (event) (setq dispatched event)))
    (setf (elwl-input-policy-keyboard-focus policy) 1)
    (elwl-input-policy--handle-key
     policy '((key . 38) (state . pressed) (serial 1) (time 2)))
    (should (equal (car injected) "a"))
    (should dispatched)
    (setq injected nil dispatched nil)
    (elwl-input-policy--handle-key
     policy '((key . 38) (state . released) (serial 3) (time 4)))
    (should-not injected)
    (should dispatched)))

(provide 'elwl-input-policy-test)
;;; elwl-input-policy-test.el ends here
