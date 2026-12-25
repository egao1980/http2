(in-package #:http2/server/threaded)

(defclass threaded-dispatcher (base-dispatcher)
  ((connections :accessor get-connections :initarg :connections)
   (workers :accessor get-workers :initform nil
            :documentation
            "(THREAD . SOCKET) for each connection thread that is still running.")
   (workers-lock :reader get-workers-lock
                 :initform (bt:make-lock "http2 connection threads")))
  (:documentation
   "Specialize DO-NEW-CONNECTION to process new connections each in a separate thread. ")
  (:default-initargs :connections (make-array 10 :fill-pointer 0 :adjustable t)))

(defun track-connection (dispatcher connection)
  (with-slots (connections) dispatcher
    (let ((empty (position nil connections)))
      (if empty (setf (aref connections empty) connection)
          (vector-push-extend connection connections)))))

(defclass tls-threaded-dispatcher (tls-dispatcher-mixin threaded-dispatcher)
  ((client-verify  :reader get-client-verify  :initarg :client-verify)
   (client-ca-file :reader get-client-ca-file :initarg :client-ca-file))
  (:default-initargs :client-verify nil :client-ca-file nil)
  (:documentation "CLIENT-VERIFY: NIL (no client certificate asked), :OPTIONAL (asked and
verified when sent) or :REQUIRED (a handshake without one fails).  CLIENT-CA-FILE:
PEM file of the CAs a client certificate must chain to; needed with CLIENT-VERIFY."))

(defclass detached-tls-threaded-dispatcher (detached-server-mixin tls-threaded-dispatcher)
  ())

(defclass detached-threaded-dispatcher (detached-server-mixin threaded-dispatcher)
  ())
(defclass detached-single-client-dispatcher (detached-server-mixin single-client-dispatcher)
  ())

(defun retain-ssl-context (context)
  "Take a reference to the SSL_CTX CONTEXT, when it is one, for a connection
thread, and return it. The listener frees its own reference when it stops; a
thread started just before that still has a live context, so SSL_new does not
run on a freed one."
  (when (and (cffi:pointerp context) (not (cffi:null-pointer-p context)))
    (cffi:foreign-funcall "SSL_CTX_up_ref" :pointer context :int)
    context))

(defmethod do-new-connection (listening-socket (dispatcher threaded-dispatcher))
  (let ((socket (usocket:socket-accept listening-socket :element-type '(unsigned-byte 8))))
    (if (http2/server::shutting-down-p dispatcher) (usocket:socket-close socket)
        (let* ((context cl+ssl::*ssl-global-context*)
               (retained (retain-ssl-context context))
               (log-stream *log-stream*)
               (connection (make-connection-object dispatcher)))
          (track-connection dispatcher connection)
          ;; The lock is held until the worker is registered, so a thread that ends
          ;; at once cannot try to unregister itself first.
          (bt:with-lock-held ((get-workers-lock dispatcher))
            (push
             (cons
              (bt:make-thread
               (lambda ()
                 (let ((*log-stream* log-stream))
                   (unwind-protect
                        (cl+ssl:with-global-context (context)
                          (unwind-protect
                               (with-standard-handlers ()
                                 (restart-case
                                     (with-open-stream (stream (server-socket-stream socket dispatcher))
                                       (http2/server::process-server-stream stream
                                                                            :connection connection))
                                   (kill-client-connection () nil)))
                            (setf (aref (get-connections dispatcher) (position connection (get-connections dispatcher)))
                                  nil)        ; FIXME:
                            (bt:with-lock-held ((get-workers-lock dispatcher))
                              (setf (get-workers dispatcher)
                                    (remove (bt:current-thread) (get-workers dispatcher)
                                            :key #'car)))))
                     (when retained (cl+ssl:ssl-ctx-free retained)))))
               ;; TODO: peer IP and port to name?
               :name "HTTP2 server thread for connection")
              socket)
             (get-workers dispatcher)))))))

(defun stop-connection-threads (dispatcher &key (timeout 5))
  "Shut down the socket of each running connection thread of DISPATCHER, then
wait up to TIMEOUT seconds for those threads to finish.

The shutdown ends a blocked read with end of file, so each thread unwinds
through its own handlers and closes its stream. Without this, connection
threads outlive STOP: a client that hangs up later, or the exit of the image,
finds them still running (ws-backend-websocket-driver#17)."
  (let ((workers (bt:with-lock-held ((get-workers-lock dispatcher))
                   (remove (bt:current-thread) (get-workers dispatcher) :key #'car))))
    (dolist (worker workers)
      (handler-case (usocket:socket-shutdown (cdr worker) :io)
        ;; The thread ended after the snapshot and its socket is closed.
        (error () nil)))
    (loop with deadline = (+ (get-internal-real-time)
                             (* timeout internal-time-units-per-second))
          while (and (some (lambda (worker) (bt:thread-alive-p (car worker))) workers)
                     (< (get-internal-real-time) deadline))
          do (sleep 0.01))
    (values)))

(defmethod stop-server :after ((dispatcher threaded-dispatcher))
  (stop-connection-threads dispatcher))

(defclass threaded-server-mixin ()
  ((scheduler :accessor get-scheduler :initarg :scheduler)
   (lock      :accessor get-lock      :initarg :lock))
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

(defmethod http2/server::server-socket-stream (socket (dispatcher tls-dispatcher-mixin))
  "The cl-ssl server socket."
  (with-slots (certificate-file private-key-file) dispatcher
    (cl+ssl:make-ssl-server-stream
     (call-next-method)
     :certificate certificate-file
     :key private-key-file)))

;;; ALPN select without http2/openssl grovel. SSL_TLSEXT_ERR_* are stable.
(defconstant +ssl-tlsext-err-ok+ 0)
(defconstant +ssl-tlsext-err-alert-fatal+ 2)

(cffi:defcfun ("SSL_CTX_set_alpn_select_cb" %ssl-ctx-set-alpn-select-cb) :void
  (ctx :pointer)
  (cb :pointer)
  (arg :pointer))

(cffi:defcallback select-h2-alpn :int
    ((ssl :pointer)
     (out :pointer)
     (outlen :pointer)
     (in :pointer)
     (inlen :unsigned-int)
     (arg :pointer))
  "Select h2 from the client's ALPN list; fatal alert if it was not offered."
  (declare (ignore ssl arg))
  (loop for idx = 0 then (+ idx 1 len)
        while (< idx inlen)
        for len = (logand #xff (cffi:mem-ref in :unsigned-char idx))
        when (and (= len 2)
                  (<= (+ idx 3) inlen)
                  (= (cffi:mem-ref in :unsigned-char (+ 1 idx)) (char-code #\h))
                  (= (cffi:mem-ref in :unsigned-char (+ 2 idx)) (char-code #\2)))
          do (setf (cffi:mem-ref outlen :unsigned-char) 2
                   (cffi:mem-ref out :pointer) (cffi:inc-pointer in (1+ idx)))
             (return +ssl-tlsext-err-ok+)
        finally (return +ssl-tlsext-err-alert-fatal+)))

(cffi:defcfun ("SSL_CTX_set_session_id_context" %ssl-ctx-set-session-id-context) :int
  (ctx :pointer)
  (sid :pointer)
  (length :unsigned-int))

(defun %set-session-id-context (ctx)
  "With client certificates, a resumed session must come from this server:
  OpenSSL refuses to resume without a session id context."
  (cffi:with-foreign-string ((sid length) "http2" :null-terminated-p nil)
    (%ssl-ctx-set-session-id-context ctx sid length)))

(defun %client-verify-mode (verify)
  (ecase verify
    ((nil) cl+ssl:+ssl-verify-none+)
    (:optional cl+ssl:+ssl-verify-peer+)
    (:required (logior cl+ssl:+ssl-verify-peer+
                       cl+ssl:+ssl-verify-fail-if-no-peer-cert+))))

(defun make-cl+ssl-h2-context (dispatcher)
  "SSL_CTX via cl+ssl with ALPN h2. Used by the threaded server (no grovel).
A TLS-THREADED-DISPATCHER's CLIENT-VERIFY and CLIENT-CA-FILE set client
certificate checks (mutual TLS)."
  (let* ((tls-p (typep dispatcher 'tls-threaded-dispatcher))
         (verify (and tls-p (get-client-verify dispatcher)))
         (ca-file (and tls-p (get-client-ca-file dispatcher))))
    (when (and verify (null ca-file))
      (error "Client certificate checks (~S) need :CLIENT-CA-FILE" verify))
    (let ((ctx (cl+ssl:make-context
                :verify-mode (%client-verify-mode verify)
                :verify-location (and ca-file (namestring ca-file))
                :min-proto-version #x0303))) ; TLS1_2_VERSION
      (%ssl-ctx-set-alpn-select-cb ctx (cffi:callback select-h2-alpn) (cffi:null-pointer))
      (when verify (%set-session-id-context ctx))
      ctx)))

"For a TLS server wrap the global context."
(defmethod http2/server::start-server-on-socket ((server tls-threaded-dispatcher) socket)
  (cl+ssl:ensure-initialized)
  (cl+ssl:with-global-context ((make-cl+ssl-h2-context server) :auto-free-p t)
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
  (format nil "fd:~d" (sb-sys:fd-stream-fd object)))

(defmethod get-peer-name ((object stream-based-connection-mixin))
  (get-peer-name (get-network-stream object)))
