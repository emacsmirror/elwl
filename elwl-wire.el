;;; elwl-wire.el --- Wayland wire encoding and framing -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; Wayland wire encoding/decoding built from `elwl-protocol' descriptors.
;;
;; Important wire rules:
;;
;; - All integers are in the host's native byte order.
;; - `fd' arguments occupy ZERO bytes in the message body.  The descriptor
;;   travels entirely as SCM_RIGHTS ancillary data.  This is modeled with
;;   bindat's zero-width `unit' type.
;; - `array' is uint32 length, that many bytes, then padding to 4 bytes.
;; - `fixed' is signed 24.8.
;; - A `new_id' without an interface attribute is encoded as interface
;;   length/name, version, then id.
;;
;; The codec uses bindat, but keeps the surface small and testable.  No codec
;; function ever calls the transport directly.

;;; Code:

(require 'bindat)
(require 'cl-lib)
(require 'elwl-protocol)
(require 'elwl-object)

;; bindat's generated codec functions use these two dynamic variables.  They
;; are compile-time/runtime support, not package API; keep them inside
;; `eval-and-compile' so package-lint does not treat them as unprefixed
;; package definitions.
(eval-and-compile (defvar bindat-idx 0) (defvar bindat-raw ""))

(defvar elwl-wire--cache (make-hash-table :test #'eq)
  "Cache of message descriptor -> (LENGTH PACK UNPACK) functions.")

(defun elwl-wire-clear-cache ()
  "Clear cached wire codecs."
  (clrhash elwl-wire--cache))

(defun elwl--guess-native-endian ()
  "Guess the host byte order from `system-configuration'.
This is a heuristic; bind `elwl-native-endian' on unusual platforms."
  (cond
   ((string-match-p "\\(?:le\\|el\\)\\(?:-\\|$\\)" system-configuration)
    'little)
   ((string-match-p "\\(?:s390\\|sparc\\|powerpc\\|ppc\\|mips\\|hppa\\)"
                    system-configuration)
    'big)
   (t 'little)))

(defcustom elwl-native-endian (elwl--guess-native-endian)
  "Host byte order used by Wayland: `little' or `big'.
The default is a heuristic based on `system-configuration'.  Changing this
clears the wire codec cache."
  :type '(choice (const little) (const big))
  :set (lambda (symbol value)
         (set-default symbol value)
         (elwl-wire-clear-cache))
  :group 'elwl)

(defun elwl--le ()
  "Return the bindat little-endian flag for the host."
  (eq elwl-native-endian 'little))

(defun elwl-wire--field (name suffix)
  "Return the field symbol formed by appending SUFFIX to NAME."
  (intern (concat (symbol-name name) "-" suffix)))

(defun elwl-wire--args (message)
  "Return the argument descriptors of MESSAGE."
  (if (elwl-request-p message)
      (elwl-request-args message)
    (elwl-event-args message)))


(defun elwl-wire-prepare-codecs (protocols)
  "Build and cache wire codecs for all messages in PROTOCOLS.
Doing this before any dispatch keeps the bindat state clean and surfaces
unsupported argument types at connection time."
  (let ((bindat-idx 0)
        (bindat-raw ""))
    (dolist (protocol protocols)
      (dolist (interface (elwl-protocol-interfaces protocol))
        (dolist (event (elwl-interface-events interface))
          (elwl-wire--functions event))
        (dolist (request (elwl-interface-requests interface))
          (elwl-wire--functions request)))))
  protocols)

(defun elwl-wire--arg-spec (arg)
  "Return the bindat field spec for ARG."
  (let ((name (elwl-arg-name arg))
        (le (elwl--le)))
    (pcase (elwl-arg-type arg)
      ((or 'uint 'object 'enum)
       `((,name uint 32 ,le)))
      ('int
       `((,name sint 32 ,le)))
      ('fixed
       `((,name sint 32 ,le)))
      ('string
       `((,(elwl-wire--field name "len") uint 32 ,le)
         (,name strz)
         (_ align 4)))
      ('array
       `((,(elwl-wire--field name "len") uint 32 ,le)
         (,name vec ,(elwl-wire--field name "len") u8)
         (_ align 4)))
      ('fd
       `((,name unit nil)))
      ('new_id
       (if (elwl-arg-interface arg)
           `((,name uint 32 ,le))
         `((,(elwl-wire--field name "interface-len") uint 32 ,le)
           (,(elwl-wire--field name "interface") strz)
           (_ align 4)
           (,(elwl-wire--field name "version") uint 32 ,le)
           (,name uint 32 ,le))))
      (_
       (error "Unsupported Wayland argument type %S" (elwl-arg-type arg))))))

(defun elwl-wire--spec (message)
  "Return the bindat spec for MESSAGE, or nil if it has no args."
  ;; Do not use mapcan here: byte-compiled backquoted arg specs can share
  ;; structure, and nconc would turn repeated specs into circular lists.
  (let ((args (apply #'append
                     (mapcar #'elwl-wire--arg-spec
                             (elwl-wire--args message)))))
    (and args (copy-tree args))))

(defun elwl-wire--functions (message)
  "Return (LENGTH PACK UNPACK) functions for MESSAGE, cached."
  (or (gethash message elwl-wire--cache)
      (let* ((spec (elwl-wire--spec message))
             ;; bindat--toplevel returns a (function (lambda ...)) form, not a
             ;; function object, so evaluate it once and cache the result.
             ;; Bind the bindat state explicitly: codecs can be created lazily
             ;; in the middle of a dispatch, and the generated lambdas must not
             ;; inherit a previous message's bindat state.
             (entry (if spec
                        (let ((bindat-idx 0)
                              (bindat-raw ""))
                          (let ((lexical-binding t))
                            (list (eval (bindat--toplevel 'length spec) t)
                                  (eval (bindat--toplevel 'pack spec) t)
                                  (eval (bindat--toplevel 'unpack spec) t))))
                      (list nil nil nil))))
        (puthash message entry elwl-wire--cache)
        entry)))

(defun elwl-wire--object-id (arg value)
  "Return VALUE as a Wayland object id for ARG."
  (cond
   ((null value)
    (if (elwl-arg-allow-null arg)
        0
      (error "Nil value for non-nullable Wayland argument %s"
             (elwl-arg-name arg))))
   ((integerp value) value)
   ((elwl-object-p value) (elwl-object-id value))
   (t
    (error "Expected an object or integer for Wayland argument %s, got %S"
           (elwl-arg-name arg) value))))

(defun elwl-wire--encode-string (value)
  "Encode VALUE as a NUL-terminated UTF-8 unibyte string."
  (unless (stringp value)
    (error "Expected a string, got %S" value))
  (encode-coding-string value 'utf-8))

(defun elwl-wire--normalize-array (value)
  "Return VALUE as a vector of bytes."
  (cond
   ((vectorp value) value)
   ((stringp value) (string-to-vector value))
   ((listp value) (vconcat value))
   (t (error "Expected a string, vector, or list for an array, got %S" value))))


(defun elwl-wire--enum (interface arg)
  "Return the enum descriptor for ARG of INTERFACE.
Handles qualified names such as wl-shm.format by resolving the interface
through the owning protocol."
  (let ((name (elwl-arg-enum arg)))
    (if (and name
             (string-match "\\`\\([^.]+\\)\\.\\(.+\\)\\'" (symbol-name name)))
        (let* ((protocol (elwl-interface-protocol interface))
               (iface-name (intern (match-string 1 (symbol-name name))))
               (enum-name (intern (match-string 2 (symbol-name name))))
               (target (and protocol
                            (elwl-protocol-interface protocol iface-name))))
          (and target (elwl-interface-enum target enum-name)))
      (and name (elwl-interface-enum interface name)))))

(defun elwl-wire--enum-value (interface arg value)
  "Return the integer wire value for VALUE of enum ARG on INTERFACE.
VALUE may be an integer, an enum symbol, or a list of enum symbols for a
bitfield."
  (cond
   ((integerp value) value)
   ((and (consp value) (cl-every #'symbolp value))
    (cl-loop for symbol in value
             sum (elwl-wire--enum-value interface arg symbol)))
   ((symbolp value)
    (let* ((enum (elwl-wire--enum interface arg))
           (entry (and enum (elwl-enum-entry-by-name enum value))))
      (unless entry
        (error "Unknown enum value %s for argument %s"
               value (elwl-arg-name arg)))
      (elwl-enum-entry-value entry)))
   (t
    (error "Expected an enum symbol or integer for %s, got %S"
           (elwl-arg-name arg) value))))

(defun elwl-wire--enum-name (interface arg value)
  "Return the enum symbol for VALUE of ARG on INTERFACE, or VALUE if unknown."
  (let* ((enum (elwl-wire--enum interface arg))
         (entry (and enum (elwl-enum-entry-by-value enum value))))
    (if entry (elwl-enum-entry-name entry) value)))

(defun elwl-wire--prepare (interface message arguments)
  "Return a normalized copy of ARGUMENTS for MESSAGE on INTERFACE."
  (let ((arguments (copy-tree arguments)))
    (dolist (arg (elwl-wire--args message))
      (let* ((name (elwl-arg-name arg))
             (type (elwl-arg-type arg))
             (value (alist-get name arguments)))
        (cond
         ((elwl-arg-enum arg)
          (setf (alist-get name arguments)
                (elwl-wire--enum-value interface arg value)))
         ((eq type 'fixed)
          (unless (numberp value)
            (error "Expected a number for fixed argument %s" name))
          (setf (alist-get name arguments)
                (round (* value 256))))
         ((eq type 'string)
          (let ((encoded (elwl-wire--encode-string value)))
            (setf (alist-get name arguments) encoded)
            (setf (alist-get (elwl-wire--field name "len") arguments)
                  (1+ (length encoded)))))
         ((eq type 'array)
          (let ((bytes (elwl-wire--normalize-array value)))
            (setf (alist-get name arguments) bytes)
            (setf (alist-get (elwl-wire--field name "len") arguments)
                  (length bytes))))
         ((eq type 'object)
          (setf (alist-get name arguments)
                (elwl-wire--object-id arg value)))
         ((eq type 'new_id)
          (if (elwl-arg-interface arg)
              (setf (alist-get name arguments)
                    (elwl-wire--object-id arg value))
            (let* ((interface-name (alist-get
                                    (elwl-wire--field name "interface")
                                    arguments))
                   (version (alist-get (elwl-wire--field name "version")
                                       arguments))
                   (encoded (elwl-wire--encode-string interface-name)))
              (unless version
                (error "Missing version for new_id argument %s" name))
              (setf (alist-get name arguments)
                    (elwl-wire--object-id arg value))
              (setf (alist-get (elwl-wire--field name "interface")
                               arguments)
                    encoded)
              (setf (alist-get (elwl-wire--field name "interface-len")
                               arguments)
                    (1+ (length encoded)))
              (setf (alist-get (elwl-wire--field name "version") arguments)
                    version))))
         ((eq type 'fd)
          (unless value
            (error "Missing file descriptor for argument %s" name))))))
    arguments))

(defun elwl-wire--collect-fds (message arguments)
  "Return the fd values of MESSAGE from ARGUMENTS, in order."
  (cl-loop for arg in (elwl-wire--args message)
           when (eq (elwl-arg-type arg) 'fd)
           collect (alist-get (elwl-arg-name arg) arguments)))

(defun elwl-wire--postprocess (interface message arguments fds)
  "Convert unpacked ARGUMENTS of MESSAGE on INTERFACE using FDS.
Return (ARGUMENTS . REMAINING-FDS); descriptors for later messages stay in
the queue."
  (let ((fds (copy-sequence fds)))
    (dolist (arg (elwl-wire--args message))
      (let ((name (elwl-arg-name arg))
            (type (elwl-arg-type arg)))
        (cond
         ((eq type 'fd)
          (let ((fd (pop fds)))
            (unless fd
              (error "No file descriptor received for argument %s" name))
            (setf (alist-get name arguments) fd)))
         ((elwl-arg-enum arg)
          (let* ((enum (elwl-wire--enum interface arg))
                 (value (alist-get name arguments)))
            (setf (alist-get name arguments)
                  (if (elwl-enum-bitfield enum)
                      (cl-loop for entry in (elwl-enum-entries enum)
                               when (/= 0 (logand value
                                                  (elwl-enum-entry-value entry)))
                               collect (elwl-enum-entry-name entry))
                    (elwl-wire--enum-name interface arg value)))))
         ((eq type 'fixed)
          (setf (alist-get name arguments)
                (/ (alist-get name arguments) 256.0)))
         ((eq type 'array)
          (let ((bytes (alist-get name arguments)))
            (setf (alist-get name arguments)
                  (if bytes
                      (apply #'unibyte-string (append bytes nil))
                    ""))))
         ((eq type 'string)
          (setf (alist-get name arguments)
                (decode-coding-string (alist-get name arguments) 'utf-8)))
         ((memq type '(object new_id))
          (when (and (elwl-arg-allow-null arg)
                     (= 0 (alist-get name arguments)))
            (setf (alist-get name arguments) nil))))))
    (cons arguments fds)))

(defun elwl-wire-pack (interface message arguments)
  "Pack ARGUMENTS for MESSAGE of INTERFACE.
Return (BODY . FDS), where BODY excludes the 8-byte header."
  (let* ((functions (elwl-wire--functions message))
         (length-fn (nth 0 functions))
         (pack-fn (nth 1 functions))
         (arguments (elwl-wire--prepare interface message arguments))
         (fds (elwl-wire--collect-fds message arguments)))
    (let* ((bindat-idx 0)
           (body-length (progn
                          (when length-fn (funcall length-fn arguments))
                          bindat-idx))
           (bindat-idx 0)
           (bindat-raw (make-string body-length 0)))
      (when pack-fn (funcall pack-fn arguments))
      (cons bindat-raw fds))))

(defun elwl-wire-unpack (interface message body fds)
  "Unpack BODY for MESSAGE of INTERFACE using FDS.
Return (ARGUMENTS . REMAINING-FDS); descriptors that belong to later messages
stay in the queue."
  (let* ((functions (elwl-wire--functions message))
         (unpack-fn (nth 2 functions))
         (bindat-idx 0)
         (bindat-raw body)
         (arguments (when unpack-fn (funcall unpack-fn))))
    (elwl-wire--postprocess interface message arguments fds)))

(cl-defstruct (elwl-wire-header (:constructor elwl-wire-header--make)
                                (:copier nil))
  (object-id nil :type integer :read-only t)
  (opcode nil :type integer :read-only t)
  (length nil :type integer :read-only t))

(defun elwl-wire--header-spec ()
  "Return the bindat spec for a Wayland header."
  (let ((le (elwl--le)))
    `((object-id uint 32 ,le)
      (opcode uint 16 ,le)
      (length uint 16 ,le))))

(defconst elwl-wire-header-size 8)

(defun elwl-wire-encode-header (object-id opcode body-length)
  "Encode a Wayland message header for OBJECT-ID, OPCODE, and BODY-LENGTH."
  (let* ((total (+ elwl-wire-header-size body-length))
         (pack (let ((lexical-binding t))
                 (eval (bindat--toplevel 'pack (elwl-wire--header-spec)) t)))
         (bindat-idx 0)
         (bindat-raw (make-string elwl-wire-header-size 0)))
    (when (> total #xffff)
      (error "Wayland message is too large: %d bytes" total))
    (funcall pack `((object-id . ,object-id)
                    (opcode . ,opcode)
                    (length . ,total)))
    bindat-raw))

(defun elwl-wire-decode-header (bytes)
  "Decode the 8-byte Wayland header in BYTES."
  (unless (>= (length bytes) elwl-wire-header-size)
    (error "Wayland header is shorter than %d bytes" elwl-wire-header-size))
  (let* ((unpack (let ((lexical-binding t))
                   (eval (bindat--toplevel 'unpack (elwl-wire--header-spec)) t)))
         (bindat-idx 0)
         (bindat-raw bytes)
         (fields (funcall unpack)))
    (elwl-wire-header--make
     :object-id (alist-get 'object-id fields)
     :opcode (alist-get 'opcode fields)
     :length (alist-get 'length fields))))

(defun elwl-wire-parse-messages (buffer)
  "Parse complete Wayland messages from BUFFER.
Return (MESSAGES . REST), where MESSAGES is a list of
\\(OBJECT-ID OPCODE BODY) and REST is the unconsumed suffix."
  (let ((offset 0)
        (length (length buffer))
        (messages nil)
        (done nil))
    (while (and (not done) (>= (- length offset) elwl-wire-header-size))
      (let* ((header (elwl-wire-decode-header
                      (substring buffer offset
                                 (+ offset elwl-wire-header-size))))
             (message-length (elwl-wire-header-length header)))
        (if (or (< message-length elwl-wire-header-size)
                (> (+ offset message-length) length))
            (setq done t)
          (push (list (elwl-wire-header-object-id header)
                      (elwl-wire-header-opcode header)
                      (substring buffer (+ offset elwl-wire-header-size)
                                 (+ offset message-length)))
                messages)
          (setq offset (+ offset message-length)))))
    (cons (nreverse messages) (substring buffer offset))))

(defun elwl-wire-pack-message (interface object-id request arguments)
  "Pack a complete message for INTERFACE, OBJECT-ID, and REQUEST.
ARGUMENTS is the request argument alist.  Return (BYTES . FDS)."
  (pcase-let ((`(,body . ,fds)
               (elwl-wire-pack interface request arguments)))
    (cons (concat (elwl-wire-encode-header object-id
                                           (elwl-request-opcode request)
                                           (length body))
                  body)
          fds)))

(provide 'elwl-wire)
;;; elwl-wire.el ends here
