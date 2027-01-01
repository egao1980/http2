(in-package #:http2/server/threaded)

(defclass threaded-dispatcher (base-dispatcher)
  ((connections :accessor get-connections :initarg :connections)
   (workers :accessor get-workers :initform nil
            :documentation
            "List of (THREAD SOCKET CONNECTION) for each running connection thread.")
   (workers-lock :reader get-workers-lock
                 :initform (bt:make-lock "HTTP2 connection threads")))
  (:documentation
   "Specialize DO-NEW-CONNECTION to process new connections each in a separate thread. ")
  (:default-initargs :connections (make-array 10 :fill-pointer 0 :adjustable t)))

(defun track-connection (dispatcher connection)
  (with-slots (connections) dispatcher
    (let ((empty (position nil connections)))
      (if empty (setf (aref connections empty) connection)
          (vector-push-extend connection connections)))))

(defclass tls-threaded-dispatcher (tls-dispatcher-mixin threaded-dispatcher)
  ())

(defclass detached-tls-threaded-dispatcher (detached-server-mixin tls-threaded-dispatcher)
  ())

(defclass detached-threaded-dispatcher (detached-server-mixin threaded-dispatcher)
  ())
(defclass detached-single-client-dispatcher (detached-server-mixin single-client-dispatcher)
  ())

(defmethod do-new-connection (listening-socket (dispatcher threaded-dispatcher))
  (let ((socket (usocket:socket-accept listening-socket
                                       :element-type '(unsigned-byte 8)))
        (context cl+ssl::*ssl-global-context*)
        (connection (make-connection-object dispatcher)))
    (track-connection dispatcher connection)
    (when (typep connection 'threaded-server-mixin)
      (setf (get-fd connection) (cl+ssl:stream-fd (usocket:socket-stream socket))))
    ;; Hold the lock until registered, so a short-lived thread cannot unregister first.
    (bt:with-lock-held ((get-workers-lock dispatcher))
      (push
       (list
        (bt:make-thread
         (lambda ()
           (cl+ssl:with-global-context (context)
             (unwind-protect
                  (with-standard-handlers ()
                    (restart-case
                        (with-open-stream (stream (server-socket-stream socket dispatcher))
                          (http2/server::process-server-stream stream
                                                               :connection connection))
                      (kill-client-connection () nil)))
               (bt:with-lock-held ((get-workers-lock dispatcher))
                 (setf (get-workers dispatcher)
                       (remove (bt:current-thread) (get-workers dispatcher)
                               :key #'first)))
               (setf (aref (get-connections dispatcher) (position connection (get-connections dispatcher)))
                     nil))))            ; FIXME:
         ;; TODO: peer IP and port to name?
         :name "HTTP2 server thread for connection" )
        socket connection)
       (get-workers dispatcher)))))

(defvar *connection-stop-timeout* 5
  "How many seconds the connections of a stopped threaded server have to finish.
After that, their sockets are shut down.")

(defun wait-for-threads (threads timeout)
  "Wait up to TIMEOUT seconds for THREADS to end. Return those that did not."
  (loop with deadline = (+ (get-internal-real-time)
                           (* timeout internal-time-units-per-second))
        for alive = (remove-if-not #'bt:thread-alive-p threads)
        while (and alive (< (get-internal-real-time) deadline))
        do (sleep 0.01)
        finally (return alive)))

(defun stop-connections (dispatcher timeout)
  "Ask the connections of DISPATCHER to finish, and wait for their threads. Shut down
the sockets of those that need more than TIMEOUT seconds."
  ;; The server thread can accept a connection until it is gone.
  (wait-for-threads (list (get-thread dispatcher)) timeout)
  (let ((workers (bt:with-lock-held ((get-workers-lock dispatcher))
                   (copy-list (get-workers dispatcher)))))
    (loop for (nil nil connection) in workers
          when (typep connection 'threaded-server-mixin)
            do (setf (get-shut-down connection) t))
    ;; A handler that stops its own server cannot wait for itself.
    (let* ((threads (remove (bt:current-thread) (mapcar #'first workers)))
           (late (wait-for-threads threads timeout)))
      (loop for (thread socket) in workers
            when (and (member thread late)
                      (open-stream-p (usocket:socket-stream socket)))
              ;; The thread may be closing it right now.
              do (ignore-errors (usocket:socket-shutdown socket :io)))
      (wait-for-threads late timeout))))

(defmethod stop-server :after ((dispatcher threaded-dispatcher) wait)
  (let ((timeout *connection-stop-timeout*))
    (if wait
        (stop-connections dispatcher timeout)
        (bt:make-thread (lambda () (stop-connections dispatcher timeout))
                        :name "HTTP2 server connections shut down"))))

(defclass threaded-server-mixin ()
  ((scheduler :accessor get-scheduler :initarg :scheduler)
   (lock      :accessor get-lock      :initarg :lock)
   (fd        :accessor get-fd        :initform nil
              :documentation "File descriptor of the client socket, if known.")
   (shut-down :accessor get-shut-down :initform nil
              :documentation
              "If set, the connection should finish as soon as possible."))
  (:default-initargs
   :scheduler *scheduler*
   :lock (bt:make-lock))
  (:documentation
   "A mixin for a connection that holds a lock in actions that write to the output network
stream, and provides a second thread for scheduled activities (e.g., periodical
events)."))

(defmethod queue-frame :around ((server threaded-server-mixin) frame)
  (bt:with-lock-held ((get-lock server))
    (call-next-method)))

(defmethod cleanup-connection :after ((connection threaded-server-mixin) &optional error)
    (stop-scheduler-in-thread (get-scheduler connection)))

(defun input-ready-p (stream)
  "True if there is something to read from the STREAM, including a TLS close."
  (handler-case (listen stream)
    (cl+ssl::ssl-error-zero-return () t)))

(defmethod wait-for-frame ((connection threaded-server-mixin) frame-action)
  "Wait for input, and end the connection when the server is being stopped.

This is where the connection thread is neither reading nor writing a frame, so it
can send go-away frames itself. Streams that are still open may finish: the first
go-away frame then only announces the shutdown, and the one with the last
processed stream follows when they are done (see RFC9113, section 6.8)."
  (with-slots (fd shut-down) connection
    (loop
      (let ((ready (input-ready-p (get-network-stream connection)))
            ;; No frame can be sent before the settings.
            (preface-seen (not (eql frame-action #'parse-client-preface))))
        (when shut-down
          (unless (or ready (get-streams connection))
            (when preface-seen
              (http2/core::send-go-away-no-error connection "Shut down requested"))
            (return nil))
          (when (and preface-seen (not (eql shut-down :announced)))
            (setf shut-down :announced)
            (http2/core::send-go-away-no-error connection "Shut down requested"
                                               #x7fffffff)))
        ;; Wake up twice a second to look at the SHUT-DOWN flag.
        (when (or ready (not (integerp fd)) (wait-for-fd fd 500))
          (return t))))))

(defmethod http2/server::server-socket-stream (socket (dispatcher tls-dispatcher-mixin))
  "The cl-ssl server socket."
  (with-slots (certificate-file private-key-file) dispatcher
    (cl+ssl:make-ssl-server-stream
     (call-next-method)
     :certificate certificate-file
     :key private-key-file)))

"For a TLS server wrap the global context."
(defmethod http2/server::start-server-on-socket ((server tls-threaded-dispatcher) socket)
  (cl+ssl:ensure-initialized)
  (cl+ssl:with-global-context ((make-tls-context server) :auto-free-p t)
    (call-next-method)))

(define-condition not-http2-stream (serious-condition)
  ((tls-stream :accessor get-tls-stream :initarg :tls-stream)
   (alpn       :accessor get-alpn       :initarg :alpn))
  (:documentation
   "Signalled to decline handling of TLS stream as HTTP2 stream due to different ALPN.")
  (:report (lambda (condition stream)
             (format stream "The TLS stream ~A is not a HTTP2 stream (ALPN ~s)"
                     (get-tls-stream condition)
                     (get-alpn condition)))))

(defmethod get-peer-name ((object cl+ssl::ssl-stream))
  (get-peer-name (cl+ssl::ssl-stream-socket object)))

#+sbcl
(defmethod get-peer-name ((object sb-bsd-sockets:socket))
  (call-next-method)
;  (sb-bsd-sockets::socket-peerstring object)
  )

#+sbcl
(defmethod get-peer-name ((object sb-sys:fd-stream))
  (http2/tcpip:fd-to-ip (sb-sys::fd-stream-fd object)))

(defmethod get-peer-name ((object stream-based-connection-mixin))
  (get-peer-name (get-network-stream object)))
