;;; elwl-connection.el --- Wayland connection, objects, and dispatch -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;;; Commentary:

;; W1 connection core.  A connection owns:
;;
;; - the `fd-fairy' transport;
;; - an unparsed receive buffer and a FIFO of received fd handles;
;; - the object table and client id allocator;
;; - dispatch of events to object listeners;
;; - `wl_display.sync' roundtrips and protocol errors.
;;
;; No global connection state: callers pass the connection explicitly.

;;; Code:

(require 'cl-lib)
(require 'elwl-protocol)
(require 'elwl-object)
(require 'elwl-wire)
(require 'fd-fairy)

(define-error 'elwl-error "Wayland error")
(define-error 'elwl-protocol-error "Wayland protocol error" 'elwl-error)
(define-error 'elwl-transport-error "Wayland transport error" 'elwl-error)

(cl-defstruct (elwl-connection (:constructor elwl-connection--make)
                               (:copier nil))
  "A Wayland client connection."
  (socket nil :type (or null string))
  (protocols nil :type list :read-only t)
  (process nil)
  (buffer "" :type string)
  (fds nil :type list)
  (objects (make-hash-table :test #'eql) :read-only t)
  (globals (make-hash-table :test #'eql) :read-only t)
  (global-objects (make-hash-table :test #'eql) :read-only t)
  (outputs (make-hash-table :test #'eq) :read-only t)
  (next-id 2 :type integer)
  (free-ids nil :type list)
  (display nil)
  (registry nil)
  (closed nil)
  (error nil)
  (disconnect-notified nil)
  (dispatched 0 :type integer)
  (pump-timer nil)
  (pumping nil))

(defcustom elwl-pump-interval 0.05
  "Interval in seconds between non-blocking pump timer runs."
  :type 'number
  :group 'elwl)

(defcustom elwl-disconnect-hook nil
  "Hook run when an elwl connection closes.
Functions are called with CONNECTION and REASON, where REASON is `transport'
or `user'."
  :type 'hook
  :group 'elwl)

(defun elwl-connection--notify-disconnect (connection reason)
  "Notify `elwl-disconnect-hook' for CONNECTION and REASON once."
  (unless (elwl-connection-disconnect-notified connection)
    (setf (elwl-connection-disconnect-notified connection) t)
    (condition-case err
        (run-hook-with-args 'elwl-disconnect-hook connection reason)
      (error
       (message "elwl disconnect hook error: %S" err)))))

(defun elwl--default-socket ()
  "Return the socket path for WAYLAND_DISPLAY/XDG_RUNTIME_DIR."
  (let* ((display (or (getenv "WAYLAND_DISPLAY") "wayland-0"))
         (runtime (or (getenv "XDG_RUNTIME_DIR") "/run/user/1000")))
    (if (string-prefix-p "/" display)
        display
      (expand-file-name display runtime))))

(defun elwl-connection-interface (connection name)
  "Return the interface descriptor NAME from CONNECTION, or nil."
  ;; Do not use mapcan here: it destructively appends the protocols'
  ;; interface lists, so a second lookup can make the list circular.
  (cl-find name
           (apply #'append
                  (mapcar #'elwl-protocol-interfaces
                          (elwl-connection-protocols connection)))
           :key #'elwl-interface-name :test #'eq))

(defun elwl-connection-object (connection id)
  "Return the object with ID from CONNECTION, or nil."
  (gethash id (elwl-connection-objects connection)))

(defun elwl-connection-allocate-id (connection)
  "Allocate a client object id for CONNECTION, skipping live ids."
  (let (id)
    (while (null id)
      (let ((free (elwl-connection-free-ids connection)))
        (if free
            (progn
              (setq id (car free))
              (setf (elwl-connection-free-ids connection) (cdr free)))
          (setq id (elwl-connection-next-id connection))
          (cl-incf (elwl-connection-next-id connection))))
      (when (gethash id (elwl-connection-objects connection))
        (setq id nil)))
    id))

(defun elwl-connection-adopt-object (connection id interface-name &optional version)
  "Adopt server-created ID as INTERFACE-NAME on CONNECTION.
VERSION defaults to the interface maximum and is clamped to it.  Return the
new object.  If ID is already the same interface, return it unchanged."
  (unless (and (integerp id) (> id 1))
    (error "Invalid server object id %S" id))
  (let ((interface (elwl-connection-interface connection interface-name)))
    (unless interface
      (error "Unknown Wayland interface %s" interface-name))
    (let ((existing (gethash id (elwl-connection-objects connection))))
      ;; A destroyed object may linger until delete_id.  Recover from a
      ;; server-side id reuse instead of reporting a live collision.
      (when (and existing (elwl-object-destroyed existing))
        (elwl-connection-remove-object connection id)
        (setq existing nil))
      (if existing
          (progn
            (unless (eq (elwl-object-interface existing) interface-name)
              (error "Object id %d is already %s, cannot adopt %s"
                     id (elwl-object-interface existing) interface-name))
            existing)
        (let* ((version (min (or version (elwl-interface-version interface))
                             (elwl-interface-version interface)))
               (object (elwl-object--make
                        :connection connection
                        :id id
                        :interface interface-name
                        :version version)))
          (puthash id object (elwl-connection-objects connection))
          (setf (elwl-connection-free-ids connection)
                (delq id (elwl-connection-free-ids connection)))
          object)))))

(defun elwl-connection-remove-object (connection id)
  "Remove object ID from CONNECTION and make its id reusable."
  (let ((object (gethash id (elwl-connection-objects connection))))
    (when object
      (elwl-object-invalidate object)
      (remhash id (elwl-connection-objects connection))
      (maphash (lambda (name bound)
                 (when (eq bound object)
                   (remhash name (elwl-connection-global-objects connection))))
               (elwl-connection-global-objects connection))
      (unless (= id 1)
        (push id (elwl-connection-free-ids connection))))))

(defun elwl-object-create (connection interface-name &optional version)
  "Create a client object of INTERFACE-NAME on CONNECTION."
  (let ((interface (elwl-connection-interface connection interface-name)))
    (unless interface
      (error "Unknown Wayland interface %s" interface-name))
    (let* ((id (elwl-connection-allocate-id connection))
           (version (min (or version (elwl-interface-version interface))
                         (elwl-interface-version interface)))
           (object (elwl-object--make
                    :connection connection
                    :id id
                    :interface interface-name
                    :version version)))
      (puthash id object (elwl-connection-objects connection))
      object)))

(defun elwl-request (object request-name &optional arguments)
  "Send REQUEST-NAME with ARGUMENTS on OBJECT."
  (let* ((connection (elwl-object-connection object))
         (interface-name (elwl-object-interface object))
         (interface (elwl-connection-interface connection interface-name))
         (request (and interface (elwl-interface-request interface request-name))))
    (when (elwl-object-destroyed object)
      (error "Wayland object %s is destroyed" (elwl-object-id object)))
    (unless request
      (error "Unknown Wayland request %s on %s"
             request-name interface-name))
    (when (< (elwl-object-version object) (elwl-request-since request))
      (error "Wayland request %s needs %s version %d, object has %d"
             request-name interface-name
             (elwl-request-since request) (elwl-object-version object)))
    (pcase-let ((`(,bytes . ,fds)
                 (elwl-wire-pack-message interface
                                         (elwl-object-id object)
                                         request arguments)))
      (fd-fairy-process-send (elwl-connection-process connection)
                             bytes fds))
    nil))

(defun elwl-object-destroy (object)
  "Destroy OBJECT, sending its destructor request when it has one."
  (unless (elwl-object-destroyed object)
    (let* ((connection (elwl-object-connection object))
           (interface (elwl-connection-interface
                       connection (elwl-object-interface object)))
           (destructor (and interface
                            (cl-find-if #'elwl-request-destructor
                                        (elwl-interface-requests interface)))))
      (when (and destructor (elwl-connection-live-p connection))
        (elwl-request object (elwl-request-name destructor) nil))
      (elwl-object-invalidate object)))
  object)

(defun elwl-connection-live-p (connection)
  "Return non-nil if CONNECTION is open."
  (and (elwl-connection-p connection)
       (not (elwl-connection-closed connection))
       (let ((process (elwl-connection-process connection)))
         (and process (fd-fairy-process-live-p process)))))

(defun elwl-connection--record-error (connection error)
  "Record ERROR on CONNECTION unless one is already pending."
  (unless (elwl-connection-error connection)
    (setf (elwl-connection-error connection) error)))

(defun elwl-connection--adopt-event-objects (connection parent event arguments)
  "Adopt server-created new_id and resolve object arguments of EVENT.
PARENT provides the inherited object version.  CONNECTION is used to adopt
the new objects.  Modify and return ARGUMENTS."
  (dolist (arg (elwl-event-args event))
    (let ((type (elwl-arg-type arg)))
      (when (memq type '(new_id object))
        (let ((name (elwl-arg-name arg))
              (interface-name (elwl-arg-interface arg))
              (value (alist-get (elwl-arg-name arg) arguments)))
          (when (and interface-name (integerp value) (/= value 0))
            (setf (alist-get name arguments)
                  (if (eq type 'new_id)
                      (elwl-connection-adopt-object
                       connection value interface-name
                       (elwl-object-version parent))
                    (or (elwl-connection-object connection value)
                        value))))))))
  arguments)

(defun elwl-connection--dispatch-message (connection message)
  "Dispatch one parsed MESSAGE on CONNECTION."
  (pcase-let ((`(,id ,opcode ,body) message))
    (let ((object (elwl-connection-object connection id)))
      (when (and object (not (elwl-object-destroyed object)))
        (let* ((interface-name (elwl-object-interface object))
               (interface (elwl-connection-interface connection interface-name))
               (event (and interface
                           (elwl-interface-event-by-opcode interface opcode))))
          (unless event
            (elwl-connection--record-error
             connection
             (list 'internal
                   (list :unknown-event id opcode :interface interface-name))))
          (when event
            (pcase-let ((`(,arguments . ,remaining-fds)
                         (elwl-wire-unpack
                          interface event body
                          (elwl-connection-fds connection))))
              (setf (elwl-connection-fds connection) remaining-fds)
              (setf arguments
                    (elwl-connection--adopt-event-objects
                     connection object event arguments))
              (cl-incf (elwl-connection-dispatched connection))
              (let ((event-name (elwl-event-name event)))
                (cond
                 ((and (eq interface-name 'wl-display)
                       (eq event-name 'error))
                  (elwl-connection--record-error
                   connection
                   (list 'protocol
                         :object-id (alist-get 'object-id arguments)
                         :code (alist-get 'code arguments)
                         :message (alist-get 'message arguments))))
                 ((and (eq interface-name 'wl-display)
                       (eq event-name 'delete-id))
                  (elwl-connection-remove-object
                   connection (alist-get 'id arguments))))
                (elwl-object-dispatch object event-name arguments)))))))))

(defun elwl-connection--parse (connection)
  "Parse and dispatch all complete messages buffered on CONNECTION."
  (let* ((parsed (elwl-wire-parse-messages (elwl-connection-buffer connection)))
         (messages (car parsed)))
    (setf (elwl-connection-buffer connection) (cdr parsed))
    (dolist (message messages)
      (condition-case err
          (elwl-connection--dispatch-message connection message)
        (error
         (elwl-connection--record-error connection (list 'internal err)))))))

(defun elwl-connection--filter (connection _process bytes fds)
  "Receive BYTES and FDS for CONNECTION."
  (setf (elwl-connection-buffer connection)
        (concat (elwl-connection-buffer connection) bytes))
  (when fds
    (setf (elwl-connection-fds connection)
          (append (elwl-connection-fds connection) fds)))
  (condition-case err
      (elwl-connection--parse connection)
    (error
     (elwl-connection--record-error connection (list 'internal err)))))

(defun elwl-connection--sentinel (connection _process event)
  "Mark CONNECTION closed and retain the transport error on EVENT."
  (unless (string-prefix-p "open" event)
    (setf (elwl-connection-closed connection) t)
    (elwl-connection--record-error
     connection
     (list 'transport
           (format "Wayland connection closed: %s" event)))
    (elwl-stop connection)
    (elwl-connection--notify-disconnect connection 'transport)))

(defun elwl-connect (protocols &optional socket)
  "Connect to the Wayland compositor for PROTOCOLS.
PROTOCOLS is an `elwl-protocol' or a list of them.  SOCKET defaults to
WAYLAND_DISPLAY under XDG_RUNTIME_DIR.  Return an `elwl-connection'."
  (when (elwl-protocol-p protocols)
    (setq protocols (list protocols)))
  (unless protocols
    (error "At least one protocol is required"))
  (elwl-wire-prepare-codecs protocols)
  (let* ((socket (or socket (elwl--default-socket)))
         (connection (elwl-connection--make
                      :socket socket
                      :protocols protocols
                      :buffer ""
                      :fds nil
                      :closed nil))
         (display-interface (elwl-connection-interface connection 'wl-display)))
    (unless display-interface
      (error "Protocol data has no wl_display interface"))
    (let ((display (elwl-object--make
                    :connection connection
                    :id 1
                    :interface 'wl-display
                    :version 1)))
      (setf (elwl-connection-display connection) display)
      (puthash 1 display (elwl-connection-objects connection)))
    (setf (elwl-connection-process connection)
          (fd-fairy-process-make
           :name "elwl"
           :service socket
           :filter (lambda (process bytes fds)
                     (elwl-connection--filter connection process bytes fds))
           :sentinel (lambda (process event)
                       (elwl-connection--sentinel connection process event))))
    connection))

(defun elwl-stop (connection)
  "Stop CONNECTION's non-blocking pump timer, if any."
  (when (elwl-connection-p connection)
    (let ((timer (elwl-connection-pump-timer connection)))
      (when timer
        (cancel-timer timer)))
    (setf (elwl-connection-pump-timer connection) nil))
  nil)

(defun elwl-pump (connection)
  "Drain pending output on CONNECTION without blocking.
Signal protocol/transport errors like `elwl-dispatch'."
  (elwl-dispatch connection 0))

(defun elwl-connection--pump-timer (connection)
  "Timer callback for CONNECTION's non-blocking pump."
  (unless (elwl-connection-pumping connection)
    (setf (elwl-connection-pumping connection) t)
    (unwind-protect
        (condition-case err
            (when (elwl-connection-live-p connection)
              (elwl-pump connection))
          (elwl-transport-error
           (elwl-stop connection))
          (elwl-protocol-error
           (elwl-stop connection)
           (message "elwl protocol error while pumping: %S" err))
          (error
           (elwl-stop connection)
           (message "elwl pump error: %S" err)))
      (setf (elwl-connection-pumping connection) nil))))

(defun elwl-start (connection &optional interval)
  "Start a non-blocking pump timer for CONNECTION.
INTERVAL defaults to `elwl-pump-interval'.  Return the timer.  Call
`elwl-stop' or `elwl-disconnect' to stop it."
  (unless (elwl-connection-p connection)
    (signal 'wrong-type-argument (list 'elwl-connection-p connection)))
  (unless (elwl-connection-live-p connection)
    (elwl-connection--sentinel connection nil "closed")
    (signal 'elwl-transport-error
            (list "Wayland connection is not open")))
  (elwl-stop connection)
  (let ((timer (run-at-time
                0 (or interval elwl-pump-interval)
                (lambda ()
                  (elwl-connection--pump-timer connection)))))
    (setf (elwl-connection-pump-timer connection) timer)
    timer))

(defun elwl-connection-cleanup (connection)
  "Release CONNECTION's objects, fds, and receive state."
  (elwl-stop connection)
  (maphash (lambda (_id object)
             (elwl-object-invalidate object))
           (elwl-connection-objects connection))
  (clrhash (elwl-connection-objects connection))
  (clrhash (elwl-connection-globals connection))
  (clrhash (elwl-connection-global-objects connection))
  (dolist (fd (elwl-connection-fds connection))
    (fd-fairy-process-close-fd fd))
  (setf (elwl-connection-fds connection) nil)
  (setf (elwl-connection-buffer connection) "")
  nil)

(defun elwl-disconnect (connection)
  "Close CONNECTION, if open, and release its objects and descriptors."
  (when (elwl-connection-p connection)
    (let ((was-open (not (elwl-connection-closed connection))))
      (elwl-stop connection)
      (setf (elwl-connection-closed connection) t)
      (elwl-connection-cleanup connection)
      (let ((process (elwl-connection-process connection)))
        (when process
          (fd-fairy-process-close process)))
      (when was-open
        (elwl-connection--notify-disconnect connection 'user))))
  nil)

(defun elwl-dispatch (connection &optional timeout)
  "Wait for output on CONNECTION and dispatch it.
TIMEOUT is passed to `fd-fairy-process-accept'.  Return non-nil if at
least one message was dispatched.  Signal `elwl-protocol-error' or
`elwl-transport-error' as appropriate."
  (unless (elwl-connection-p connection)
    (signal 'wrong-type-argument (list 'elwl-connection-p connection)))
  (unless (elwl-connection-live-p connection)
    (elwl-connection--sentinel connection nil "closed")
    (signal 'elwl-transport-error
            (list "Wayland connection is not open")))
  (let ((before (elwl-connection-dispatched connection)))
    (condition-case err
        (fd-fairy-process-accept (elwl-connection-process connection) timeout)
      (error
       (elwl-connection--sentinel connection nil "closed")
       (signal (car err) (cdr err))))
    (elwl-connection--parse connection)
    (let ((pending (elwl-connection-error connection)))
      (when pending
        (setf (elwl-connection-error connection) nil)
        (pcase (car pending)
          ('protocol (signal 'elwl-protocol-error (cdr pending)))
          ('transport (signal 'elwl-transport-error (cdr pending)))
          (_ (signal 'elwl-error (list pending))))))
    (unless (elwl-connection-live-p connection)
      (elwl-connection--sentinel connection nil "closed")
      (signal 'elwl-transport-error
              (list "Wayland connection closed")))
    (> (elwl-connection-dispatched connection) before)))

(defun elwl-roundtrip (connection &optional timeout)
  "Perform a wl_display.sync roundtrip on CONNECTION.
Wait at most TIMEOUT seconds (default 5).  Return non-nil on success."
  (let* ((display (elwl-connection-display connection))
         (callback (elwl-object-create connection 'wl-callback))
         (done nil)
         (deadline (+ (float-time) (or timeout 5))))
    (elwl-object-add-listener
     callback 'done
     (lambda (_object _arguments)
       (setq done t)))
    (elwl-request display 'sync (list (cons 'callback callback)))
    (while (and (not done) (< (float-time) deadline))
      (elwl-dispatch connection 0.1))
    (unless done
      (signal 'elwl-transport-error
              (list "Wayland roundtrip timed out")))
    done))

(provide 'elwl-connection)
;;; elwl-connection.el ends here
