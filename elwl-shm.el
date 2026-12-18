;;; elwl-shm.el --- Shared-memory pools and buffers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; wl_shm helpers.  The first implementation uses a temp file, opened with
;; O_RDWR, and sends its descriptor through wl_shm.create_pool.  A memfd or
;; direct pixel-writing module helper can replace this later without changing
;; the public API.

;;; Code:

(require 'cl-lib)
(require 'elwl-connection)
(require 'elwl-object)

(cl-defstruct (elwl-shm-pool (:constructor elwl-shm-pool--make)
                             (:copier nil))
  "A wl_shm_pool backed by a temp file."
  (object nil :read-only t)
  (file nil :type string :read-only t)
  (size 0 :type integer :read-only t)
  (fd nil :read-only t)
  (buffers nil))

(cl-defstruct (elwl-shm-buffer (:constructor elwl-shm-buffer--make)
                               (:copier nil))
  "A wl_buffer backed by a region of an `elwl-shm-pool'."
  (object nil :read-only t)
  (pool nil :read-only t)
  (offset 0 :type integer :read-only t)
  (width 0 :type integer :read-only t)
  (height 0 :type integer :read-only t)
  (stride 0 :type integer :read-only t)
  (format 'argb8888 :read-only t)
  (state 'free :type symbol))

(defun elwl-shm--create-file (size)
  "Create a zero-filled temp file of SIZE bytes and return its path."
  (let* ((runtime (getenv "XDG_RUNTIME_DIR"))
         (directory (if (and runtime (file-writable-p runtime))
                        runtime
                      temporary-file-directory))
         (file (make-temp-file (expand-file-name "elwl-shm-" directory)
                               nil ".data")))
    (let ((coding-system-for-write 'binary))
      (write-region (make-string size 0) nil file nil 'silent))
    (set-file-modes file #o600)
    file))

(defun elwl-shm-create-pool (shm size)
  "Create a wl_shm_pool of SIZE bytes on SHM.
Return an `elwl-shm-pool'.  The temporary file is deleted by
`elwl-shm-pool-destroy'."
  (unless (and (integerp size) (> size 0))
    (error "Invalid shm pool size %S" size))
  (let* ((connection (elwl-object-connection shm))
         (file (elwl-shm--create-file size))
         (fd (fd-fairy-process-open-file file))
         (object (elwl-object-create connection 'wl-shm-pool
                                     (elwl-object-version shm)))
         (pool nil))
    (unwind-protect
        (condition-case err
            (progn
              (elwl-request shm 'create-pool
                            (list (cons 'id object)
                                  (cons 'fd fd)
                                  (cons 'size size)))
              (setq pool (elwl-shm-pool--make
                          :object object :file file :size size :fd fd))
              pool)
          (error
           (ignore-error file-error (delete-file file))
           (signal (car err) (cdr err))))
      (unless pool
        (fd-fairy-process-close-fd fd)))))

(defun elwl-shm-pool-create-buffer (pool width height &optional format offset)
  "Create a wl_buffer on POOL.
WIDTH and HEIGHT are in pixels; FORMAT defaults to `argb8888'; OFFSET
defaults to zero.  Return an `elwl-shm-buffer', initially free."
  (unless (and (integerp width) (> width 0)
               (integerp height) (> height 0))
    (error "Invalid buffer size %Sx%S" width height))
  (let* ((format (or format 'argb8888))
         (offset (or offset 0))
         (stride (* width 4))
         (size (* stride height))
         (pool-object (elwl-shm-pool-object pool)))
    (unless (<= (+ offset size) (elwl-shm-pool-size pool))
      (error "Buffer %dx%d does not fit in shm pool of %d bytes"
             width height (elwl-shm-pool-size pool)))
    (let* ((connection (elwl-object-connection pool-object))
           (object (elwl-object-create connection 'wl-buffer
                                       (elwl-object-version pool-object)))
           (buffer (elwl-shm-buffer--make
                    :object object
                    :pool pool
                    :offset offset
                    :width width
                    :height height
                    :stride stride
                    :format format
                    :state 'free)))
      (elwl-request pool-object 'create-buffer
                    (list (cons 'id object)
                          (cons 'offset offset)
                          (cons 'width width)
                          (cons 'height height)
                          (cons 'stride stride)
                          (cons 'format format)))
      (elwl-object-add-listener
       object 'release
       (lambda (_object _arguments)
         (setf (elwl-shm-buffer-state buffer) 'free)))
      (push buffer (elwl-shm-pool-buffers pool))
      buffer)))

(defun elwl-shm-buffer-free-p (buffer)
  "Return non-nil when BUFFER is free."
  (eq (elwl-shm-buffer-state buffer) 'free))

(defun elwl-shm-buffer-leased-p (buffer)
  "Return non-nil when BUFFER is leased by this client."
  (eq (elwl-shm-buffer-state buffer) 'leased))

(defun elwl-shm-buffer-in-flight-p (buffer)
  "Return non-nil when BUFFER has been submitted to the compositor."
  (eq (elwl-shm-buffer-state buffer) 'in-flight))

(defun elwl-shm-buffer-release-p (buffer)
  "Alias for `elwl-shm-buffer-free-p'.
Return non-nil when BUFFER is free."
  (elwl-shm-buffer-free-p buffer))

(defun elwl-shm-buffer-acquire (buffer)
  "Lease BUFFER and return it.  Signal unless BUFFER is free."
  (unless (elwl-shm-buffer-free-p buffer)
    (error "Buffer is not free (%S)" (elwl-shm-buffer-state buffer)))
  (setf (elwl-shm-buffer-state buffer) 'leased)
  buffer)

(defun elwl-shm-buffer-unlease (buffer)
  "Abandon BUFFER's client lease and return it.
Free buffers are unchanged.  Signal if BUFFER is in-flight."
  (pcase (elwl-shm-buffer-state buffer)
    ('leased (setf (elwl-shm-buffer-state buffer) 'free))
    ('free nil)
    (_ (error "Cannot unlease in-flight buffer")))
  buffer)

(defun elwl-shm-buffer-submit (buffer)
  "Mark leased BUFFER as in-flight after commit.  Return BUFFER."
  (unless (elwl-shm-buffer-leased-p buffer)
    (error "Buffer is not leased (%S)" (elwl-shm-buffer-state buffer)))
  (setf (elwl-shm-buffer-state buffer) 'in-flight)
  buffer)

(defun elwl-shm-acquire-buffer (pool width height &optional format offset)
  "Return a free matching buffer from POOL, creating one if needed.
The returned buffer is marked leased.  WIDTH x HEIGHT is the dimensions
to create or MATCH.  FORMAT defaults to `argb8888'; OFFSET defaults to
zero."
  (let* ((format (or format 'argb8888))
         (offset (or offset 0))
         (buffer (cl-find-if
                  (lambda (candidate)
                    (and (elwl-shm-buffer-free-p candidate)
                         (= (elwl-shm-buffer-width candidate) width)
                         (= (elwl-shm-buffer-height candidate) height)
                         (eq (elwl-shm-buffer-format candidate) format)
                         (= (elwl-shm-buffer-offset candidate) offset)))
                  (elwl-shm-pool-buffers pool))))
    (unless buffer
      (setq buffer (elwl-shm-pool-create-buffer
                    pool width height format offset)))
    (elwl-shm-buffer-acquire buffer)))

(defun elwl-shm-buffer-write (buffer data &optional offset)
  "Write DATA into BUFFER at OFFSET bytes relative to its region.
DATA must be a unibyte string no larger than BUFFER's stride * height.
OFFSET defaults to zero and is relative to the buffer's own offset within
the shared pool.  Writes use `pwrite' through the retained pool descriptor
when available, with a read-modify-write fallback.  Buffers sharing a pool
are not overwritten.  Return BUFFER."
  (unless (stringp data)
    (signal 'wrong-type-argument (list 'stringp data)))
  (when (multibyte-string-p data)
    (signal 'wrong-type-argument (list 'unibyte-string-p data)))
  (let* ((offset (or offset 0))
         (buffer-size (* (elwl-shm-buffer-stride buffer)
                         (elwl-shm-buffer-height buffer)))
         (pool (elwl-shm-buffer-pool buffer))
         (start (+ (elwl-shm-buffer-offset buffer) offset))
         (end (+ start (length data)))
         (file (elwl-shm-pool-file pool)))
    (unless (and (integerp offset) (>= offset 0))
      (error "Invalid shm buffer offset %S" offset))
    (unless (<= (+ offset (length data)) buffer-size)
      (error "Data of %d bytes at offset %d exceeds buffer size %d"
             (length data) offset buffer-size))
    (unless (<= end (elwl-shm-pool-size pool))
      (error "Write extends beyond shm pool"))
    (when (> (length data) 0)
      (if (and (elwl-shm-pool-fd pool)
               (fboundp 'fd-fairy-process-write-fd))
          (fd-fairy-process-write-fd (elwl-shm-pool-fd pool) data start)
        (let ((existing
               (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally file)
                 (buffer-string))))
          (setq existing
                (concat (substring existing 0 start)
                        data
                        (substring existing end)))
          (let ((coding-system-for-write 'binary))
            (write-region existing nil file nil 'silent)))))
    buffer))

(defun elwl-shm-buffer-fill (buffer color)
  "Fill BUFFER with a 32-bit ARGB COLOR.
The pixel bytes are written in little-endian BGRA order, matching the
`argb8888' format on little-endian hosts."
  (let* ((width (elwl-shm-buffer-width buffer))
         (height (elwl-shm-buffer-height buffer))
         (stride (elwl-shm-buffer-stride buffer))
         (pixel (unibyte-string
                 (logand color #xff)
                 (logand (ash color -8) #xff)
                 (logand (ash color -16) #xff)
                 (logand (ash color -24) #xff)))
         (row (apply #'concat (make-list width pixel)))
         (data (apply #'concat (make-list height row))))
    (when (> (length row) stride)
      (error "Internal error: row is wider than stride"))
    (elwl-shm-buffer-write buffer data 0)))

(defun elwl-shm-buffer-busy-p (buffer)
  "Return non-nil unless BUFFER is free."
  (not (elwl-shm-buffer-free-p buffer)))

(defun elwl-shm-buffer-busy (buffer)
  "Compatibility alias for `elwl-shm-buffer-busy-p'.
Return non-nil unless BUFFER is free."
  (elwl-shm-buffer-busy-p buffer))

(defun elwl-shm-buffer-destroy (buffer)
  "Destroy BUFFER's wl_buffer and mark it no longer busy."
  (when (elwl-shm-buffer-p buffer)
    (setf (elwl-shm-buffer-state buffer) 'free)
    (let ((pool (elwl-shm-buffer-pool buffer)))
      (when pool
        (setf (elwl-shm-pool-buffers pool)
              (delq buffer (elwl-shm-pool-buffers pool)))))
    (elwl-object-destroy (elwl-shm-buffer-object buffer)))
  nil)

(defun elwl-shm-pool-destroy (pool)
  "Destroy POOL's wl_shm_pool and delete its temp file."
  (when (elwl-shm-pool-p pool)
    (elwl-object-destroy (elwl-shm-pool-object pool))
    (let ((fd (elwl-shm-pool-fd pool)))
      (when fd
        (fd-fairy-process-close-fd fd)))
    (let ((file (elwl-shm-pool-file pool)))
      (when file
        (ignore-error file-error (delete-file file)))))
  nil)

(provide 'elwl-shm)
;;; elwl-shm.el ends here
