;;; elwl-w3-test.el --- W3 lifecycle, shm, and layer-shell tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; This file is part of elwl.

;;; Commentary:

;; W3 tests: object invalidation, listener removal, connection cleanup,
;; shm pools/buffers and buffer release, frame callbacks, global_remove
;; invalidation, and the wlr-layer-shell request/configure sequence.
;;
;; They use the Python fixture server and the fd-fairy module.

;;; Code:

(require 'ert)
(require 'bindat)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-frame)
(require 'elwl-shm)
(require 'elwl-layer-shell)

(defconst elwl-w3-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst elwl-w3-test--fixture
  (expand-file-name "fixtures/fixture_wayland_server.py"
                    elwl-w3-test--directory))

(defconst elwl-w3-test--protocol-file
  (expand-file-name "fixtures/wayland-core.xml"
                    elwl-w3-test--directory))

(defvar elwl-w3-test--protocols
  (list (elwl-protocol-load-file elwl-w3-test--protocol-file)))

(defun elwl-w3-test--start-server (socket-path result-path)
  "Start the fixture server on SOCKET-PATH, writing records to RESULT-PATH."
  (make-process
   :name "elwl-w3-fixture"
   :command (list "python3" elwl-w3-test--fixture socket-path result-path)
   :connection-type 'pipe
   :noquery t
   :buffer (generate-new-buffer " *elwl-w3-fixture*")))

(defun elwl-w3-test--wait-for (predicate seconds)
  "Wait up to SECONDS for PREDICATE."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defmacro elwl-w3-test--with-server (socket-path result-path &rest body)
  "Run BODY with a fixture server on SOCKET-PATH and RESULT-PATH."
  (declare (indent 2))
  `(let ((server (elwl-w3-test--start-server ,socket-path ,result-path)))
     (unwind-protect
         (progn
           (should (elwl-w3-test--wait-for
                    (lambda () (file-exists-p ,socket-path)) 5))
           ,@body)
       (when (process-live-p server)
         (delete-process server)))))

(defun elwl-w3-test--connect (socket-path)
  "Connect to the fixture on SOCKET-PATH."
  (elwl-connect elwl-w3-test--protocols socket-path))

(defun elwl-w3-test--records (result-path)
  "Return all JSON records written to RESULT-PATH."
  (when (file-exists-p result-path)
    (with-temp-buffer
      (insert-file-contents result-path)
      (goto-char (point-min))
      (let (records)
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (unless (string-empty-p line)
              (push (json-read-from-string line) records)))
          (forward-line 1))
        (nreverse records)))))

(defun elwl-w3-test--records-of-kind (result-path kind)
  "Return RESULT-PATH records whose kind is KIND."
  (seq-filter (lambda (record)
                (equal (alist-get 'kind record) kind))
              (elwl-w3-test--records result-path)))

(defun elwl-w3-test--dispatch-until (connection predicate seconds)
  "Dispatch CONNECTION until PREDICATE is true or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (elwl-dispatch connection 0.1)))
  (funcall predicate))

(ert-deftest elwl-object-listeners-and-invalidation ()
  "Listeners are removable and destroyed objects ignore events."
  (let* ((object (elwl-object--make :connection nil :id 5
                                    :interface 'wl-test))
         (calls nil)
         (first (lambda (_object _arguments) (push 'first calls)))
         (second (lambda (_object _arguments) (push 'second calls))))
    (elwl-object-add-listener object 'done first)
    (elwl-object-add-listener object 'done second)
    (elwl-object-dispatch object 'done nil)
    (should (equal calls '(first second)))
    (elwl-object-remove-listener object 'done first)
    (setq calls nil)
    (elwl-object-dispatch object 'done nil)
    (should (equal calls '(second)))
    (elwl-object-invalidate object)
    (setq calls nil)
    (elwl-object-dispatch object 'done nil)
    (should (null calls))
    (should (elwl-object-destroyed object))))

(ert-deftest elwl-shm-buffer-release-and-pool-file ()
  "A committed shm buffer is released and its pool file is removable."
  (let* ((directory (make-temp-file "elwl-w3-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (shm (elwl-registry-bind registry 'wl-shm 1))
                         (surface (elwl-compositor-create-surface compositor))
                         (pool (elwl-shm-create-pool shm (* 16 16 4)))
                         (buffer (elwl-shm-pool-create-buffer pool 16 16)))
                    (should (elwl-shm-buffer-free-p buffer))
                    (should-error (elwl-shm-buffer-submit buffer))
                    (should (eq (elwl-shm-acquire-buffer pool 16 16)
                                buffer))
                    (should (elwl-shm-buffer-leased-p buffer))
                    (should-error (elwl-shm-buffer-acquire buffer))
                    (should (elwl-shm-buffer-busy-p buffer))
                    (elwl-shm-buffer-unlease buffer)
                    (should (elwl-shm-buffer-free-p buffer))
                    (elwl-shm-buffer-acquire buffer)
                    (elwl-shm-buffer-fill buffer #x80ff0000)
                    (should (= (file-attribute-size
                                (file-attributes (elwl-shm-pool-file pool)))
                               1024))
                    (elwl-surface-attach surface
                                         (elwl-shm-buffer-object buffer))
                    (elwl-surface-damage surface 0 0 16 16)
                    (elwl-surface-commit surface)
                    (elwl-shm-buffer-submit buffer)
                    (should (elwl-shm-buffer-in-flight-p buffer))
                    (should-error (elwl-shm-buffer-unlease buffer))
                    (should (elwl-w3-test--dispatch-until
                             connection
                             (lambda ()
                               (elwl-shm-buffer-free-p buffer))
                             2))
                    (should (elwl-shm-buffer-free-p buffer))
                    (let ((pools (elwl-w3-test--records-of-kind
                                  result-path "pool"))
                          (buffers (elwl-w3-test--records-of-kind
                                    result-path "buffer"))
                          (releases (elwl-w3-test--records-of-kind
                                     result-path "buffer_release")))
                      (should (= (length pools) 1))
                      (should (= (alist-get 'size (car pools)) 1024))
                      (should (= (alist-get 'fd_size (car pools)) 1024))
                      (should (= (length buffers) 1))
                      (should (= (alist-get 'stride (car buffers)) 64))
                      (should (= (length releases) 1)))
                    (elwl-shm-buffer-destroy buffer)
                    (elwl-shm-pool-destroy pool)
                    (should-not (file-exists-p (elwl-shm-pool-file pool)))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-surface-frame-callback ()
  "A frame callback is dispatched and then deleted by the server."
  (let* ((directory (make-temp-file "elwl-w3-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (surface (elwl-compositor-create-surface compositor))
                         (done nil)
                         (callback (elwl-surface-frame-callback
                                    surface
                                    (lambda (_callback _arguments)
                                      (setq done t)))))
                    (should (elwl-w3-test--dispatch-until
                             connection (lambda () done) 2))
                    (elwl-dispatch connection 0.1)
                    (should-not (elwl-connection-object
                                 connection (elwl-object-id callback)))
                    (should (= (length (elwl-w3-test--records-of-kind
                                        result-path "frame"))
                               1))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-layer-shell-configure-and-commit ()
  "Create a layer surface, configure/ack it, and commit a buffer."
  (let* ((directory (make-temp-file "elwl-w3-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (shm (elwl-registry-bind registry 'wl-shm 1))
                         (shell (elwl-layer-shell-bind registry 5))
                         (surface (elwl-compositor-create-surface compositor))
                         (layer (elwl-layer-shell-create
                                 shell surface :layer 'overlay
                                 :namespace "elwl-test"))
                         (configure nil)
                         (serial nil))
                    (should (= (elwl-object-version shell) 5))
                    (elwl-object-add-listener
                     layer 'configure
                     (lambda (_object arguments)
                       (setq configure arguments
                             serial (alist-get 'serial arguments))))
                    (elwl-layer-surface-set-size layer 200 50)
                    (elwl-layer-surface-set-anchor layer '(bottom left))
                    (elwl-layer-surface-set-exclusive-zone layer 0)
                    (elwl-layer-surface-set-margin layer 0 0 0 0)
                    (elwl-layer-surface-set-keyboard-interactivity
                     layer 'none)
                    (elwl-layer-surface-set-layer layer 'top)
                    (elwl-layer-surface-set-exclusive-edge layer 'bottom)
                    (elwl-surface-commit surface)
                    (should (elwl-w3-test--dispatch-until
                             connection (lambda () configure) 2))
                    (should (= serial 42))
                    (should (= (alist-get 'width configure) 200))
                    (should (= (alist-get 'height configure) 50))
                    (elwl-layer-surface-ack-configure layer serial)
                    (let* ((pool (elwl-shm-create-pool shm (* 200 50 4)))
                           (buffer (elwl-shm-pool-create-buffer pool 200 50)))
                      (elwl-shm-buffer-acquire buffer)
                      (elwl-shm-buffer-fill buffer #x8000ff00)
                      (elwl-surface-attach surface
                                           (elwl-shm-buffer-object buffer))
                      (elwl-surface-damage surface 0 0 200 50)
                      (elwl-surface-commit surface)
                      (elwl-shm-buffer-submit buffer)
                      (should (elwl-w3-test--dispatch-until
                               connection
                               (lambda ()
                                 (elwl-shm-buffer-free-p buffer))
                               2))
                      (elwl-shm-buffer-destroy buffer)
                      (elwl-shm-pool-destroy pool))
                    (let ((layer-records (elwl-w3-test--records-of-kind
                                          result-path "layer_surface"))
                          (anchor-records (elwl-w3-test--records-of-kind
                                           result-path "layer_anchor"))
                          (ack-records (elwl-w3-test--records-of-kind
                                        result-path "layer_ack"))
                          (set-records (elwl-w3-test--records-of-kind
                                        result-path "layer_set")))
                      (should (= (length layer-records) 1))
                      (should (equal (alist-get 'namespace
                                                (car layer-records))
                                     "elwl-test"))
                      (should (= (alist-get 'layer (car layer-records)) 3))
                      (should (= (alist-get 'anchor (car anchor-records)) 6))
                      (should (= (alist-get 'serial (car ack-records)) 42))
                      (should (= (alist-get 'layer (car set-records)) 2)))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-global-remove-invalidates-bound-object ()
  "global_remove marks a bound proxy destroyed and stops dispatch."
  (let* ((directory (make-temp-file "elwl-w3-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let ((shm (elwl-registry-bind registry 'wl-shm 1))
                        (test-object (elwl-registry-bind
                                      registry 'wl-test 1)))
                    (should (elwl-registry-find registry 'wl-shm))
                    (elwl-request test-object 'remove-global '((name . 2)))
                    (should (elwl-w3-test--dispatch-until
                             connection
                             (lambda ()
                               (not (elwl-registry-find registry 'wl-shm)))
                             2))
                    (should (elwl-object-destroyed shm))
                    (should-not (elwl-registry-find registry 'wl-shm))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-disconnect-cleanup ()
  "Disconnect releases the object table, globals, fds, and receive buffer."
  (let* ((directory (make-temp-file "elwl-w3-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (let* ((registry (elwl-get-registry connection)))
              (elwl-roundtrip connection)
              (elwl-registry-bind registry 'wl-compositor 4)
              (elwl-disconnect connection)
              (should-not (elwl-connection-live-p connection))
              (should (= (hash-table-count
                          (elwl-connection-objects connection)) 0))
              (should (= (hash-table-count
                          (elwl-connection-globals connection)) 0))
              (should (null (elwl-connection-fds connection)))
              (should (equal (elwl-connection-buffer connection) "")))))
      (delete-directory directory t))))

(ert-deftest elwl-layer-shell-vendored-protocol ()
  "The shipped layer-shell XML parses and its bitfield packs."
  (let* ((protocol (elwl-protocol-load-layer-shell))
         (shell (elwl-protocol-interface protocol 'zwlr-layer-shell-v1))
         (surface (elwl-protocol-interface protocol 'zwlr-layer-surface-v1))
         (anchor (elwl-interface-enum surface 'anchor))
         (set-anchor (elwl-interface-request surface 'set-anchor)))
    (should (= (elwl-interface-version shell) 5))
    (should (= (elwl-interface-version surface) 5))
    (should (elwl-enum-bitfield anchor))
    (elwl-wire-prepare-codecs (list protocol))
    (let* ((packed (elwl-wire-pack surface set-anchor
                                   '((anchor . (bottom left)))))
           (body (car packed))
           (fields (bindat-unpack (bindat-type (anchor uint 32 t)) body)))
      (should (= (length body) 4))
      (should (= (bindat-get-field fields 'anchor) 6)))))

(ert-deftest elwl-frame-scheduler-coalesces-and-rearms ()
  "Frame requests coalesce; render callbacks can re-arm the scheduler."
  (let* ((directory (make-temp-file "elwl-frame-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (surface-a (elwl-compositor-create-surface compositor))
                         (surface-b (elwl-compositor-create-surface compositor))
                         (calls-a 0)
                         (calls-b 0)
                         (scheduler-a nil)
                         (scheduler-b nil))
                    ;; Coalesce multiple requests before the first frame.
                    (setq scheduler-a
                          (elwl-frame-start
                           surface-a
                           (lambda (_surface _elapsed)
                             (cl-incf calls-a))))
                    (elwl-frame-request scheduler-a)
                    (elwl-frame-request scheduler-a)
                    (should (elwl-w3-test--dispatch-until
                             connection (lambda () (>= calls-a 1)) 2))
                    (should (= calls-a 1))
                    (elwl-frame-stop scheduler-a)

                    ;; A render callback can request the next frame.
                    (setq scheduler-b
                          (elwl-frame-start
                           surface-b
                           (lambda (_surface _elapsed)
                             (cl-incf calls-b)
                             (when (< calls-b 2)
                               (elwl-frame-request scheduler-b)))))
                    (should (elwl-w3-test--dispatch-until
                             connection (lambda () (>= calls-b 2)) 2))
                    (should (= calls-b 2))
                    (elwl-frame-stop scheduler-b)
                    (elwl-frame-request scheduler-b)
                    (elwl-w3-test--dispatch-until
                     connection (lambda () nil) 0.1)
                    (should (= calls-b 2))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))


(ert-deftest elwl-shm-buffer-write-offset ()
  "Buffer writes honor their pool offset and do not clobber neighbors."
  (let* ((file (make-temp-file "elwl-shm-write-" nil ".data"))
         (pool (elwl-shm-pool--make :file file :size 16))
         (b1 (elwl-shm-buffer--make
              :pool pool :offset 0 :width 2 :height 1 :stride 8 :state 'free))
         (b2 (elwl-shm-buffer--make
              :pool pool :offset 8 :width 2 :height 1 :stride 8 :state 'free)))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'binary))
            (write-region (make-string 16 0) nil file nil 'silent))
          (elwl-shm-buffer-write b2 (unibyte-string 1 2 3 4 5 6 7 8))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            (should (equal (substring (buffer-string) 0 8) (make-string 8 0)))
            (should (equal (substring (buffer-string) 8 16)
                           (unibyte-string 1 2 3 4 5 6 7 8))))
          (elwl-shm-buffer-fill b1 #x11223344)
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            (should (equal (substring (buffer-string) 0 4)
                           (unibyte-string #x44 #x33 #x22 #x11)))
            (should (equal (substring (buffer-string) 8 16)
                           (unibyte-string 1 2 3 4 5 6 7 8)))))
      (delete-file file))))

(ert-deftest elwl-surface-version-and-scale ()
  "Child surfaces inherit the compositor version and support buffer scale."
  (let* ((directory (make-temp-file "elwl-scale-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (surface (elwl-compositor-create-surface compositor)))
                    (should (= (elwl-object-version surface) 4))
                    (elwl-surface-set-buffer-scale surface 2)
                    (should (elwl-w3-test--wait-for
                             (lambda ()
                               (elwl-w3-test--records-of-kind
                                result-path "surface_scale"))
                             2))
                    (should (= (alist-get
                                'scale
                                (car (elwl-w3-test--records-of-kind
                                      result-path "surface_scale")))
                               2))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))


(ert-deftest elwl-layer-shell-full-width-reconfigure ()
  "Width-0 anchored bar receives configure width and a resize cycle."
  (let* ((directory (make-temp-file "elwl-bar-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (shm (elwl-registry-bind registry 'wl-shm 1))
                         (shell (elwl-layer-shell-bind registry 5))
                         (surface (elwl-compositor-create-surface compositor))
                         (layer (elwl-layer-shell-create
                                 shell surface :layer 'top
                                 :namespace "elwl-bar"))
                         (test-object (elwl-registry-bind
                                       registry 'wl-test 1))
                         (configure nil)
                         (serial nil))
                    (elwl-object-add-listener
                     layer 'configure
                     (lambda (_object arguments)
                       (setq configure arguments
                             serial (alist-get 'serial arguments))))
                    (elwl-layer-surface-set-size layer 0 30)
                    (elwl-layer-surface-set-anchor layer '(top left right))
                    (elwl-layer-surface-set-exclusive-zone layer 30)
                    (elwl-surface-commit surface)
                    (should (elwl-w3-test--dispatch-until
                             connection (lambda () configure) 2))
                    (should (= (alist-get 'width configure) 800))
                    (should (= (alist-get 'height configure) 30))
                    (elwl-layer-surface-ack-configure layer serial)
                    (setq configure nil)
                    (elwl-request test-object 'layer-configure
                                  (list (cons 'layer-surface layer)
                                        (cons 'serial 43)
                                        (cons 'width 640)
                                        (cons 'height 30)))
                    (should (elwl-w3-test--dispatch-until
                             connection
                             (lambda ()
                               (and configure (= serial 43)))
                             2))
                    (should (= (alist-get 'width configure) 640))
                    (elwl-layer-surface-ack-configure layer serial)
                    (let ((anchors (elwl-w3-test--records-of-kind
                                    result-path "layer_anchor"))
                          (sizes (elwl-w3-test--records-of-kind
                                  result-path "layer_size"))
                          (reconfig (elwl-w3-test--records-of-kind
                                     result-path "layer_reconfigure")))
                      (should (= (alist-get 'anchor (car anchors)) 13))
                      (should (= (alist-get 'width (car sizes)) 0))
                      (should (= (alist-get 'serial (car reconfig)) 43)))))
              (elwl-disconnect connection))))
      (delete-directory directory t))))


(ert-deftest elwl-surface-present-validates-scale-and-commits ()
  "Present validates scale divisibility and submits a shm buffer."
  (let* ((directory (make-temp-file "elwl-present-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (shm (elwl-registry-bind registry 'wl-shm 1))
                         (surface (elwl-compositor-create-surface compositor))
                         (bad-pool (elwl-shm-create-pool shm (* 6 2 4)))
                         (bad-buffer (elwl-shm-pool-create-buffer
                                      bad-pool 6 2)))
                    (should-error (elwl-surface-present
                                   surface bad-buffer :scale 4))
                    (should (elwl-shm-buffer-free-p bad-buffer))
                    (let* ((pool (elwl-shm-create-pool shm (* 8 4 4)))
                           (buffer (elwl-shm-pool-create-buffer pool 8 4)))
                      (should (eq (elwl-surface-present
                                   surface buffer :scale 2)
                                  surface))
                      (should (elwl-shm-buffer-in-flight-p buffer))
                      (should (elwl-w3-test--dispatch-until
                               connection
                               (lambda () (elwl-shm-buffer-free-p buffer))
                               2))
                      (let ((damages (elwl-w3-test--records-of-kind
                                      result-path "surface_damage"))
                            (scales (elwl-w3-test--records-of-kind
                                     result-path "surface_scale"))
                            (commits (elwl-w3-test--records-of-kind
                                      result-path "surface_commit")))
                        (should (= (alist-get 'width (car damages)) 4))
                        (should (= (alist-get 'height (car damages)) 2))
                        (should (= (alist-get 'scale (car scales)) 2))
                        (should commits))
                      (elwl-shm-buffer-destroy buffer)
                      (elwl-shm-pool-destroy pool))
                    (elwl-shm-buffer-destroy bad-buffer)
                    (elwl-shm-pool-destroy bad-pool)))
              (elwl-disconnect connection))))
      (delete-directory directory t))))

(ert-deftest elwl-layer-shell-popup-parent ()
  "A parentless xdg popup can be assigned to a layer surface and configured."
  (let* ((directory (make-temp-file "elwl-layer-popup-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (wm (elwl-xdg-shell-bind registry 7))
                         (shell (elwl-layer-shell-bind registry 5))
                         (surface (elwl-compositor-create-surface compositor))
                         (layer (elwl-layer-shell-create
                                 shell surface :layer 'top
                                 :namespace "elwl-popup-test"))
                         (configure nil))
                    (elwl-object-add-listener
                     layer 'configure
                     (lambda (_object arguments)
                       (setq configure arguments)
                       (elwl-layer-surface-ack-configure
                        layer (alist-get 'serial arguments))))
                    (elwl-layer-surface-set-size layer 200 40)
                    (elwl-layer-surface-set-anchor layer '(top left right))
                    (elwl-surface-commit surface)
                    (should (elwl-w3-test--dispatch-until
                             connection (lambda () configure) 2))
                    (let* ((positioner (elwl-xdg-create-positioner wm))
                           (popup-surface
                            (elwl-compositor-create-surface compositor))
                           (popup (elwl-xdg-create-popup
                                   wm popup-surface nil positioner)))
                      (elwl-xdg-positioner-set-size positioner 80 30)
                      (elwl-layer-surface-get-popup layer popup)
                      (elwl-surface-commit popup-surface)
                      (should (elwl-w3-test--dispatch-until
                               connection
                               (lambda ()
                                 (elwl-xdg-popup-configured-p popup))
                               2))
                      (let ((records (elwl-w3-test--records-of-kind
                                      result-path "layer_popup")))
                        (should (= (length records) 1))
                        (should (= (alist-get 'popup (car records))
                                   (elwl-object-id
                                    (elwl-xdg-popup-object popup)))))
                      (elwl-xdg-popup-destroy popup)
                      (elwl-surface-destroy popup-surface)
                      (elwl-xdg-positioner-destroy positioner))
                    (elwl-layer-surface-destroy layer)
                    (elwl-surface-destroy surface)))
              (elwl-disconnect connection))))
      (delete-directory directory t))))


(ert-deftest elwl-layer-shell-unmap-remap ()
  "A layer surface can be unmapped with attach nil and remapped with a buffer."
  (let* ((directory (make-temp-file "elwl-remap-" t))
         (socket-path (expand-file-name "wayland" directory))
         (result-path (expand-file-name "records.jsonl" directory)))
    (unwind-protect
        (elwl-w3-test--with-server socket-path result-path
          (let ((connection (elwl-w3-test--connect socket-path)))
            (unwind-protect
                (let* ((registry (elwl-get-registry connection)))
                  (elwl-roundtrip connection)
                  (let* ((compositor (elwl-registry-bind
                                      registry 'wl-compositor 4))
                         (shm (elwl-registry-bind registry 'wl-shm 1))
                         (shell (elwl-layer-shell-bind registry 5))
                         (surface (elwl-compositor-create-surface compositor))
                         (layer (elwl-layer-shell-create
                                 shell surface :layer 'top
                                 :namespace "elwl-remap"))
                         (configure nil)
                         (width 20) (height 10))
                    (elwl-object-add-listener
                     layer 'configure
                     (lambda (_object arguments)
                       (setq configure arguments)
                       (elwl-layer-surface-ack-configure
                        layer (alist-get 'serial arguments))))
                    (elwl-layer-surface-set-size layer width height)
                    (elwl-layer-surface-set-anchor layer '(top left))
                    (elwl-surface-commit surface)
                    (should (elwl-w3-test--dispatch-until
                             connection (lambda () configure) 2))
                    (let* ((pool (elwl-shm-create-pool
                                  shm (* width height 4 2)))
                           (first (elwl-shm-pool-create-buffer
                                   pool width height nil 0))
                           (second (elwl-shm-pool-create-buffer
                                    pool width height nil (* width height 4))))
                      (elwl-surface-present surface first)
                      (should (elwl-connection-live-p connection))
                      (should (eq layer
                                  (elwl-layer-surface-for-surface surface)))
                      (elwl-surface-unmap surface)
                      (should (elwl-connection-live-p connection))
                      ;; wlroots resets layer-surface state on unmap commits.
                      ;; The client must reapply size/anchors, request a fresh
                      ;; configure, and then present in the configure listener.
                      (elwl-layer-surface-set-size layer width height)
                      (elwl-layer-surface-set-anchor layer '(top left))
                      (elwl-layer-surface-set-exclusive-zone layer 0)
                      (elwl-layer-surface-request-configure layer)
                      (elwl-w3-test--dispatch-until
                       connection (lambda () nil) 0.2)
                      (should (elwl-connection-live-p connection))
                      (setq configure nil)
                      (elwl-surface-present surface second)
                      (should (elwl-connection-live-p connection))
                      (let ((attaches (elwl-w3-test--records-of-kind
                                       result-path "surface_attach")))
                        (should (seq-some (lambda (record)
                                           (= 0 (alist-get 'buffer record)))
                                         attaches))
                        (should (seq-some (lambda (record)
                                           (= (elwl-object-id
                                               (elwl-shm-buffer-object second))
                                              (alist-get 'buffer record)))
                                         attaches)))
                      (elwl-shm-buffer-destroy first)
                      (elwl-shm-buffer-destroy second)
                      (elwl-shm-pool-destroy pool))
                    (elwl-layer-surface-destroy layer)
                    (elwl-surface-destroy surface)))
              (elwl-disconnect connection))))
      (delete-directory directory t))))


(ert-deftest elwl-layer-shell-ack-latest ()
  "Configure acknowledgements coalesce to the newest serial."
  (let ((calls nil)
        (layer (elwl-object--make
                :connection nil :id 1
                :interface 'zwlr-layer-surface-v1)))
    (cl-letf (((symbol-function 'elwl-layer-surface-ack-configure)
               (lambda (_layer serial)
                 (push serial calls))))
      (elwl-layer-surface-ack-latest layer 100)
      (elwl-layer-surface-ack-latest layer 101)
      (elwl-layer-surface-ack-latest layer 102)
      (accept-process-output nil 0.1)
      (should (equal calls '(102))))))

(ert-deftest elwl-layer-shell-ack-dropped-while-unmapping ()
  "Configure acknowledgements are dropped while an unmap drains configures."
  (let ((calls nil)
        (layer (elwl-object--make
                :connection nil :id 1
                :interface 'zwlr-layer-surface-v1)))
    (cl-letf (((symbol-function 'elwl-layer-surface-ack-configure)
               (lambda (_layer serial)
                 (push serial calls))))
      (let ((elwl-layer-shell--ignore-acks t))
        (elwl-layer-surface-ack-latest layer 100))
      (accept-process-output nil 0.1)
      (should-not calls)
      (elwl-layer-surface-ack-latest layer 101)
      (accept-process-output nil 0.1)
      (should (equal calls '(101))))))

(provide 'elwl-w3-test)
;;; elwl-w3-test.el ends here
