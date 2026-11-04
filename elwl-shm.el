;;; elwl-shm.el --- Shared-memory pools and buffers -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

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
  (size 0 :type integer :read-only t))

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
  (busy t))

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
         (fd (unix-domain-process-open-file file))
         (object (elwl-object-create connection 'wl-shm-pool)))
    (unwind-protect
        (condition-case err
            (progn
              (elwl-request shm 'create-pool
                            (list (cons 'id object)
                                  (cons 'fd fd)
                                  (cons 'size size)))
              (elwl-shm-pool--make :object object :file file :size size))
          (error
           (ignore-errors (delete-file file))
           (signal (car err) (cdr err))))
      (unix-domain-process-close-fd fd))))

(defun elwl-shm-pool-create-buffer (pool width height &optional format offset)
  "Create a wl_buffer on POOL.
WIDTH and HEIGHT are in pixels; FORMAT defaults to `argb8888'; OFFSET
defaults to zero.  Return an `elwl-shm-buffer', initially busy."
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
           (object (elwl-object-create connection 'wl-buffer))
           (buffer (elwl-shm-buffer--make
                    :object object
                    :pool pool
                    :offset offset
                    :width width
                    :height height
                    :stride stride
                    :format format
                    :busy t)))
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
         (setf (elwl-shm-buffer-busy buffer) nil)))
      buffer)))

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
         (data (apply #'concat (make-list height row)))
         (file (elwl-shm-pool-file (elwl-shm-buffer-pool buffer))))
    (when (> (length row) stride)
      (error "Internal error: row is wider than stride"))
    (let ((coding-system-for-write 'binary))
      (write-region data nil file nil 'silent))
    buffer))

(defun elwl-shm-buffer-busy-p (buffer)
  "Return non-nil while BUFFER has not been released by the compositor."
  (elwl-shm-buffer-busy buffer))

(defun elwl-shm-buffer-destroy (buffer)
  "Destroy BUFFER's wl_buffer and mark it no longer busy."
  (when (elwl-shm-buffer-p buffer)
    (setf (elwl-shm-buffer-busy buffer) nil)
    (elwl-object-destroy (elwl-shm-buffer-object buffer)))
  nil)

(defun elwl-shm-pool-destroy (pool)
  "Destroy POOL's wl_shm_pool and delete its temp file."
  (when (elwl-shm-pool-p pool)
    (elwl-object-destroy (elwl-shm-pool-object pool))
    (let ((file (elwl-shm-pool-file pool)))
      (when (and file (file-exists-p file))
        (ignore-errors (delete-file file)))))
  nil)

(provide 'elwl-shm)
;;; elwl-shm.el ends here
