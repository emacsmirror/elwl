;;; elwl-protocol-test.el --- W0 protocol/wire tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;;; Commentary:

;; Tests for the XML data model and wire codecs.  No compositor and no
;; transport are involved.

;;; Code:

(require 'ert)
(require 'elwl-protocol)
(require 'elwl-wire)

(defconst elwl-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defvar elwl-test--protocol
  (elwl-protocol-load-file
   (expand-file-name "fixtures/test-protocol.xml" elwl-test--directory)))

(defvar elwl-test--interface
  (elwl-protocol-interface elwl-test--protocol 'wl-test))

(defun elwl-test--hex (bytes)
  (mapconcat (lambda (byte) (format "%02x" byte)) bytes ""))

(defun elwl-test--unpack (interface message body fds)
  (car (elwl-wire-unpack interface message body fds)))

(defun elwl-test--with-little-endian (function)
  "Call FUNCTION with little-endian wire encoding."
  (let ((elwl-native-endian 'little))
    (elwl-wire-clear-cache)
    (unwind-protect
        (funcall function)
      (elwl-wire-clear-cache))))

(ert-deftest elwl-protocol-parse ()
  "The fixture protocol is parsed into data, with opcodes and metadata."
  (should (eq (elwl-protocol-name elwl-test--protocol) 'test-protocol))
  (should (eq (elwl-interface-name elwl-test--interface) 'wl-test))
  (should (= (elwl-interface-version elwl-test--interface) 2))
  (should (= (elwl-request-opcode
              (elwl-interface-request elwl-test--interface 'create-pool))
             8))
  (should (= (elwl-event-opcode
              (elwl-interface-event elwl-test--interface 'keymap))
             1))
  (should (= (elwl-request-opcode
              (elwl-interface-request-by-opcode elwl-test--interface 8))
             8))
  (should (= (elwl-event-since
              (elwl-interface-event elwl-test--interface 'enum-event))
             2))
  (should (elwl-request-destructor
           (elwl-interface-request elwl-test--interface 'destroy)))
  (let* ((request (elwl-interface-request elwl-test--interface 'create-child))
         (arg (car (elwl-request-args request))))
    (should (eq (elwl-arg-type arg) 'new_id))
    (should (eq (elwl-arg-interface arg) 'wl-test-child)))
  (let* ((request (elwl-interface-request elwl-test--interface 'set-buffer))
         (arg (car (elwl-request-args request))))
    (should (eq (elwl-arg-type arg) 'object))
    (should (elwl-arg-allow-null arg)))
  (let* ((enum (elwl-interface-enum elwl-test--interface 'error))
         (entry (elwl-enum-entry-by-name enum 'worse)))
    (should (= (elwl-enum-entry-value entry) 3))
    (should (eq (elwl-enum-entry-name
                 (elwl-enum-entry-by-value enum 3))
                'worse))
    (should (= (elwl-enum-entry-value
                (elwl-enum-entry-by-name enum 'hex))
               16))))

(ert-deftest elwl-wire-header ()
  "Headers use native byte order and include the header size."
  (elwl-test--with-little-endian
   (lambda ()
     (let ((bytes (elwl-wire-encode-header 3 8 8)))
       (should (equal (elwl-test--hex bytes) "0300000008001000"))
       (let ((header (elwl-wire-decode-header bytes)))
         (should (= (elwl-wire-header-object-id header) 3))
         (should (= (elwl-wire-header-opcode header) 8))
         (should (= (elwl-wire-header-length header) 16))))))
  (let ((elwl-native-endian 'big))
    (elwl-wire-clear-cache)
    (unwind-protect
        (let ((bytes (elwl-wire-encode-header 3 8 8)))
          (should (equal (elwl-test--hex bytes) "0000000300080010"))
          (let ((header (elwl-wire-decode-header bytes)))
            (should (= (elwl-wire-header-object-id header) 3))
            (should (= (elwl-wire-header-length header) 16))))
      (elwl-wire-clear-cache))))

(ert-deftest elwl-wire-create-pool-fd-is-zero-width ()
  "create-pool is 16 bytes: the fd contributes no body bytes."
  (elwl-test--with-little-endian
   (lambda ()
     (let* ((request (elwl-interface-request elwl-test--interface
                                             'create-pool))
            (packed (elwl-wire-pack-message
                     elwl-test--interface 3 request
                     '((id . 7) (fd . 9) (size . 4096))))
            (bytes (car packed)))
       (should (equal (cdr packed) '(9)))
       (should (= (length bytes) 16))
       (should (equal (elwl-test--hex bytes)
                      "03000000080010000700000000100000"))
       (let ((header (elwl-wire-decode-header bytes)))
         (should (= (elwl-wire-header-length header) 16)))
       (should (= (length (substring bytes 8)) 8))))))

(ert-deftest elwl-wire-keymap-event-fd-is-zero-width ()
  "keymap event body is format+size; the fd is ancillary only."
  (elwl-test--with-little-endian
   (lambda ()
     (let* ((event (elwl-interface-event elwl-test--interface 'keymap))
            (body (unibyte-string 1 0 0 0 123 0 0 0))
            (args (elwl-test--unpack elwl-test--interface event body '(99))))
       (should (= (alist-get 'format args) 1))
       (should (= (alist-get 'fd args) 99))
       (should (= (alist-get 'size args) 123))
       (let ((extra (elwl-wire-unpack elwl-test--interface event
                                      body '(99 100))))
         (should (equal (cdr extra) '(100))))))))

(ert-deftest elwl-wire-string ()
  "Strings have a length including NUL, then NUL padding to 4 bytes."
  (elwl-test--with-little-endian
   (lambda ()
     (let* ((request (elwl-interface-request elwl-test--interface 'do-string))
            (packed (elwl-wire-pack elwl-test--interface request
                                    '((text . "abc")))))
       (should (equal (elwl-test--hex (car packed)) "0400000061626300")))
     (let* ((event (elwl-interface-event elwl-test--interface 'string-event))
            (args (elwl-test--unpack
                   elwl-test--interface event
                   (unibyte-string 4 0 0 0 ?a ?b ?c 0)
                   nil)))
       (should (equal (alist-get 'text args) "abc"))))))

(ert-deftest elwl-wire-array ()
  "Arrays are a length, bytes, then padding."
  (elwl-test--with-little-endian
   (lambda ()
     (let* ((request (elwl-interface-request elwl-test--interface 'do-array))
            (packed (elwl-wire-pack elwl-test--interface request
                                    '((data . (1 2 3))))))
       (should (equal (elwl-test--hex (car packed)) "0300000001020300")))
     (let* ((event (elwl-interface-event elwl-test--interface 'array-event))
            (args (elwl-test--unpack
                   elwl-test--interface event
                   (unibyte-string 3 0 0 0 1 2 3 0)
                   nil)))
       (should (equal (alist-get 'data args) (unibyte-string 1 2 3)))))))

(ert-deftest elwl-wire-fixed ()
  "Fixed values are signed 24.8."
  (elwl-test--with-little-endian
   (lambda ()
     (let* ((request (elwl-interface-request elwl-test--interface 'do-fixed))
            (packed (elwl-wire-pack elwl-test--interface request
                                    '((value . 1.5)))))
       (should (equal (elwl-test--hex (car packed)) "80010000")))
     (let* ((event (elwl-interface-event elwl-test--interface 'fixed-event))
            (args (elwl-test--unpack
                   elwl-test--interface event
                   (unibyte-string 128 1 0 0) nil)))
       (should (= (alist-get 'value args) 1.5))))))

(ert-deftest elwl-wire-enum ()
  "Enum arguments accept and return symbols."
  (elwl-test--with-little-endian
   (lambda ()
     (let* ((request (elwl-interface-request elwl-test--interface 'set-enum))
            (packed (elwl-wire-pack elwl-test--interface request
                                    '((code . worse)))))
       (should (equal (elwl-test--hex (car packed)) "03000000")))
     (let* ((event (elwl-interface-event elwl-test--interface 'enum-event))
            (args (elwl-test--unpack
                   elwl-test--interface event (unibyte-string 3 0 0 0) nil)))
       (should (eq (alist-get 'code args) 'worse))))))

(ert-deftest elwl-wire-new-id-and-allow-null ()
  "new_id with interface is one uint; object allow-null maps to nil/0."
  (elwl-test--with-little-endian
   (lambda ()
     (let* ((request (elwl-interface-request elwl-test--interface
                                             'create-child))
            (packed (elwl-wire-pack elwl-test--interface request
                                    '((id . 7)))))
       (should (equal (elwl-test--hex (car packed)) "07000000")))
     (let* ((request (elwl-interface-request elwl-test--interface
                                             'set-buffer))
            (packed (elwl-wire-pack elwl-test--interface request
                                    '((buffer . nil)))))
       (should (equal (elwl-test--hex (car packed)) "00000000")))
     (let* ((event (elwl-interface-event elwl-test--interface 'object-event))
            (args (elwl-test--unpack
                   elwl-test--interface event (unibyte-string 0 0 0 0) nil)))
       (should (null (alist-get 'object args)))))))

(ert-deftest elwl-wire-generic-new-id ()
  "A new_id without interface encodes interface name and version."
  (elwl-test--with-little-endian
   (lambda ()
     (let* ((request (elwl-interface-request elwl-test--interface
                                             'generic-new))
            (packed (elwl-wire-pack
                     elwl-test--interface request
                     '((id . 7)
                       (value . 5)
                       (id-interface . "wl_test_child")
                       (id-version . 1))))
            (body (car packed)))
       ;; 4 (len) + 14 (name+NUL) + 2 pad + 4 (version) + 4 (id) + 4 (value)
       (should (= (length body) 32))
       (should (= (bindat-get-field
                   (bindat-unpack (bindat-type (len uint 32 t))
                                  body)
                   'len)
                  14))))))

(ert-deftest elwl-wire-frame-messages ()
  "Complete messages are split out; partial messages stay buffered."
  (elwl-test--with-little-endian
   (lambda ()
     (let* ((request (elwl-interface-request elwl-test--interface 'do-uint))
            (message-1 (car (elwl-wire-pack-message
                             elwl-test--interface 3 request '((value . 1)))))
            (message-2 (car (elwl-wire-pack-message
                             elwl-test--interface 3 request '((value . 2)))))
            (both (concat message-1 message-2)))
       (let* ((parsed (elwl-wire-parse-messages both))
              (messages (car parsed)))
         (should (= (length messages) 2))
         (should (equal (cdr parsed) ""))
         (should (= (nth 1 (nth 0 messages)) 0))
         (should (= (length (nth 2 (nth 0 messages))) 4))
         (should (= (length (nth 2 (nth 1 messages))) 4)))
       (let* ((split (elwl-wire-parse-messages (substring both 0 5)))
              (rest (cdr split)))
         (should (null (car split)))
         (should (equal rest (substring both 0 5)))
         (let ((parsed (elwl-wire-parse-messages (concat rest (substring both 5)))))
           (should (= (length (car parsed)) 2))))))))

(ert-deftest elwl-real-wayland-xml ()
  "Parse the installed wayland.xml and pin its fd layouts."
  (skip-unless (executable-find "pkg-config"))
  (let* ((directory
          (string-trim
           (shell-command-to-string
            "pkg-config --variable=pkgdatadir wayland-client")))
         (xml (expand-file-name "wayland.xml" directory)))
    (skip-unless (file-exists-p xml))
    (let* ((protocol (elwl-protocol-load-file xml))
           (shm (elwl-protocol-interface protocol 'wl-shm))
           (keyboard (elwl-protocol-interface protocol 'wl-keyboard))
           (create-pool (elwl-interface-request shm 'create-pool))
           (keymap (elwl-interface-event keyboard 'keymap)))
      (should shm)
      (should keyboard)
      (let ((packed (elwl-wire-pack-message
                     shm 3 create-pool
                     '((id . 7) (fd . 9) (size . 4096)))))
        (should (equal (cdr packed) '(9)))
        (should (= (length (car packed)) 16)))
      (let* ((body (unibyte-string 1 0 0 0 123 0 0 0))
             (result (elwl-wire-unpack keyboard keymap body '(99)))
             (args (car result)))
        (should (eq (alist-get 'format args) 'xkb-v1))
        (should (= (alist-get 'fd args) 99))
        (should (= (alist-get 'size args) 123))
        (should (null (cdr result))))
      (let* ((pool (elwl-protocol-interface protocol 'wl-shm-pool))
             (create-buffer (elwl-interface-request pool 'create-buffer))
             (packed (elwl-wire-pack-message
                      pool 5 create-buffer
                      '((id . 7) (offset . 0) (width . 2) (height . 2)
                        (stride . 8) (format . xrgb8888)))))
        (should (= (length (car packed)) 32))))))



(ert-deftest elwl-protocol-pkg-config-fallback ()
  "Load protocol XML via pkg-config when the shipped directory is empty."
  (skip-unless (executable-find "pkg-config"))
  (let ((elwl-protocol-directory (make-temp-file "elwl-empty-" t)))
    (unwind-protect
        (progn
          (should (elwl-protocol-interface
                   (elwl-protocol-load-wayland) 'wl-display))
          (should (elwl-protocol-interface
                   (elwl-protocol-load-xdg-shell) 'xdg-wm-base)))
      (delete-directory elwl-protocol-directory t))))


(ert-deftest elwl-wire-lazy-codec-lexical-binding ()
  "Lazy codecs expand correctly when lexical-binding is dynamically nil."
  (let ((request (elwl-interface-request elwl-test--interface 'do-int)))
    (elwl-wire-clear-cache)
    (let ((lexical-binding nil))
      (should (elwl-wire--functions request))
      (should (stringp (elwl-wire-encode-header 1 0 0)))
      (should (elwl-wire-decode-header
               (elwl-wire-encode-header 1 2 4))))))

(provide 'elwl-protocol-test)
;;; elwl-protocol-test.el ends here
