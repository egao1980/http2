(mgl-pax:define-package #:http2/tests/server
  (:use #:cl #:fiasco #:http2/server #:http2/utils
        #:mgl-pax #:cffi #:http2/tcpip))

(in-package #:http2/tests/server)

(defsuite
    (http2/tests/server :bind-to-package #:http2/tests/server
                 :in http2/tests::http2/tests))


(deftest test-tls-flags ()
  "Test that TLS flag is correctly set."
  (fiasco:is (http2/server::get-tls (make-instance 'tls-threaded-dispatcher)))
  (fiasco:is (null (http2/server::get-tls (make-instance 'threaded-dispatcher)))))

(defun wait-until (predicate &key (timeout 5))
  (loop with deadline = (+ (get-internal-real-time)
                           (* timeout internal-time-units-per-second))
        until (funcall predicate)
        while (< (get-internal-real-time) deadline)
        do (sleep 0.01))
  (funcall predicate))

(deftest late-data-on-a-reset-stream ()
  "DATA on a stream we reset is dropped and its octets go back to the connection
window; on another closed stream it stays a connection error (RFC 9113 5.1)."
  (dolist (reason '(:reset completed))
    (http2/tests/support:with-dummy-stream (stream :state 'open)
      (let* ((connection (http2/core:get-connection stream))
             (window (http2/core::get-window-size connection))
             (data (make-array 12 :element-type '(unsigned-byte 8)
                               ;; length 3, DATA, END_STREAM, stream 42
                                  :initial-contents '(0 0 3 0 1 0 0 0 42 1 2 3))))
        (setf (http2/core::get-last-id-seen connection) 42)
        (http2/core:close-http2-stream stream reason)
        (if (eq reason :reset)
            (progn
              (http2/core::process-frames connection data)
              (is (= window (http2/core::get-window-size connection))))
            (signals http2/core::closed-stream
                     (http2/core::process-frames connection data)))))))

(defclass refusing-stream (http2/tests/support:dummy-stream) ()
  (:documentation "A stream closed by us on its first DATA frame."))

(defmethod http2/core:apply-data-frame ((stream refusing-stream) data start end)
  (declare (ignore data start end))
  (http2/core:close-http2-stream stream :reset))

(deftest stream-closed-by-its-last-data-frame ()
  (let* ((stream (make-instance 'refusing-stream :state 'open))
         (connection (http2/core:get-connection stream)))
    (setf (http2/core:get-streams connection) (list stream)
          (http2/core::get-last-id-seen connection) 42)
    (http2/core::process-frames
     connection (make-array 10 :element-type '(unsigned-byte 8)
                            ;; length 1, DATA, END_STREAM, stream 42
                               :initial-contents '(0 0 1 0 1 0 0 0 42 1)))
    (is (null (http2/core:get-streams connection)))))

(deftest request-target-has-the-query ()
  (loop for (url target) in '(("https://h/a?x=1&y=%20" "/a?x=1&y=%20")
                              ("https://h/a" "/a")
                              ("https://h" "/")
                              ("https://h/?q" "/?q"))
        do (is (equal target
                      (http2/client::request-target (puri:parse-uri url))))))

(deftest stop-ends-connection-threads ()
  "STOP of a threaded server ends its listener thread and the threads of the
connections it accepted, and returns once they are gone. They used to outlive
it: connection threads blocked in a read on every OS, the listener blocked in
accept on Windows (ws-backend-websocket-driver#17)."
  (multiple-value-bind (server url)
      (start 0 :host "127.0.0.1" :dispatcher 'http2/server::detached-threaded-dispatcher)
    (let ((client nil)
          (threads nil))
      (unwind-protect
           (progn
             ;; A client that connects and never sends its preface: the
             ;; connection thread blocks reading it.
             (setf client (usocket:socket-connect "127.0.0.1" (puri:uri-port url)
                                                  :element-type '(unsigned-byte 8)))
             (is (wait-until (lambda () (http2/server::get-workers server))))
             (setf threads (mapcar #'car (http2/server::get-workers server)))
             (stop server)
             (is (null (http2/server::get-workers server)))
             (is (notany #'bt:thread-alive-p threads))
             (is (not (bt:thread-alive-p (http2/server::get-thread server)))))
        (when client (usocket:socket-close client))
        (when (member server http2/server::*servers*) (stop server))))))

(deftest wake-listener-ends-an-accept ()
  "WAKE-LISTENER makes a listener blocked in accept return, as STOP needs
where the interrupt of DESTROY-THREAD waits for accept (SBCL on Windows)."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (dispatcher (make-instance 'http2/server::detached-threaded-dispatcher))
         (accepted nil)
         (thread (bt:make-thread
                  (lambda ()
                    (let ((socket (usocket:socket-accept listener)))
                      (setf accepted t)
                      (usocket:socket-close socket)))
                  :name "wake-listener test")))
    (unwind-protect
         (progn
           (setf (http2/server::get-listening-address dispatcher)
                 (multiple-value-list (usocket:get-local-name listener)))
           (http2/server::wake-listener dispatcher)
           (is (http2/server::wait-for-thread-end thread 5))
           (is accepted))
      (usocket:socket-close listener))))

(defclass exit-recording-dispatcher (http2/server::detached-threaded-dispatcher)
  ((entered :accessor entered-p :initform nil)
   (exit :accessor exit-of :initform nil))
  (:documentation "Its listener spends 0.3 s in DO-NEW-CONNECTION before the
accept (as in SSL_CTX_new) and records how it left: :RETURNED, or :UNWOUND
(an interrupt unwound it)."))

(defmethod do-new-connection :around (socket (dispatcher exit-recording-dispatcher))
  (let ((normal nil))
    (unwind-protect
         (progn (setf (entered-p dispatcher) t)
           (sleep 0.3)
           (multiple-value-prog1 (call-next-method) (setf normal t)))
      (setf (exit-of dispatcher) (if normal :returned :unwound)))))

(deftest stop-ends-the-listener-without-an-interrupt ()
  "STOP asks the listener to end (flag + wake) instead of DESTROY-THREAD: an
interrupt that lands in an OpenSSL call (SSL_CTX_new at start-up) left a lock
held and the next TLS server hung (http-server-protocol#93)."
  (let ((dispatcher (make-instance 'exit-recording-dispatcher)))
    (create-server 0 dispatcher :host "127.0.0.1")
    (unwind-protect
         (progn
           (progn (wait-until (lambda () (entered-p dispatcher)))
             (stop dispatcher))
           (is (not (bt:thread-alive-p (http2/server::get-thread dispatcher))))
           (is (eq :returned (exit-of dispatcher))))
      (when (bt:thread-alive-p (http2/server::get-thread dispatcher))
        (bt:destroy-thread (http2/server::get-thread dispatcher))))))

(deftest server-threads-keep-log-stream ()
  "A detached server logs to the *LOG-STREAM* bound where it starts: the
listener's \"starting\" line, with the server's name on the same line, and the
connection lines.  The threads used the global value, and PRINT-OBJECT of the
server wrote its name to *STANDARD-OUTPUT*."
  (let ((log (make-string-output-stream)))
    (multiple-value-bind (server url)
        (let ((*log-stream* log))
          (start 0 :host "127.0.0.1"
                   :dispatcher 'http2/server::detached-threaded-dispatcher))
      (unwind-protect
           (let ((client (usocket:socket-connect "127.0.0.1" (puri:uri-port url)
                                                 :element-type '(unsigned-byte 8))))
             (wait-until (lambda () (http2/server::get-workers server)))
             (usocket:socket-close client)
             ;; A connection thread logs Disconnected before it unregisters.
             (wait-until (lambda () (null (http2/server::get-workers server)))))
        (stop server))
      (let* ((text (get-output-stream-string log))
             (start-line (find-if (lambda (line) (search ": starting" line))
                                  (uiop:split-string text :separator '(#\Newline)))))
        (is (search "detached server named HTTP/2 server on" start-line))
        (is (search "Connected, using" text))
        (is (search "Disconnected" text))))))

(defclass idle-dispatcher (http2/server::detached-threaded-dispatcher) ()
  (:documentation "Listens and never accepts: connects wait in the backlog."))

(defmethod http2/server::start-server-on-socket ((dispatcher idle-dispatcher) socket)
  (values dispatcher socket))

(deftest create-server-takes-backlog ()
  "CREATE-SERVER (and START) pass :BACKLOG to the listening socket. The
backlog was usocket's default, 5: a burst of connects got resets or timeouts
before the listener accepted them."
  (multiple-value-bind (dispatcher listener)
      (http2/server::create-server 0 (make-instance 'idle-dispatcher)
                                   :host "127.0.0.1" :backlog 64)
    (declare (ignore dispatcher))
    (let ((port (usocket:get-local-port listener))
          (clients nil)
          (failed 0))
      (unwind-protect
           (progn
             (dotimes (i 30)
               (handler-case
                   (push (usocket:socket-connect "127.0.0.1" port
                                                 :element-type '(unsigned-byte 8)
                                                 :timeout 2)
                         clients)
                 (error () (incf failed))))
             (is (zerop failed)))
        (mapc #'usocket:socket-close clients)
        (usocket:socket-close listener)))))

(cffi:defcfun ("SSL_CTX_get_verify_mode" %ssl-ctx-get-verify-mode) :int (ctx :pointer))

(deftest client-verify-sets-context ()
  "A TLS threaded dispatcher can ask for a client certificate (mutual TLS).

:CLIENT-VERIFY :OPTIONAL asks and verifies one if sent (SSL_VERIFY_PEER);
:REQUIRED also fails a handshake without one (| FAIL_IF_NO_PEER_CERT).
NIL (the default) asks for none."
  (cl+ssl:ensure-initialized)
  (let ((ca (namestring (asdf:system-relative-pathname "http2" "tests/client-ca.pem"))))
    (loop for (verify expected) in '((nil 0) (:optional 1) (:required 3))
          do (let ((ctx (http2/server/threaded::make-cl+ssl-h2-context
                         (make-instance 'tls-threaded-dispatcher
                                        :client-verify verify
                                        :client-ca-file (and verify ca)))))
               (unwind-protect
                    (is (= expected (%ssl-ctx-get-verify-mode ctx))
                        "~S: verify mode ~D" verify expected)
                 (cl+ssl:ssl-ctx-free ctx))))
    (signals error
      (http2/server/threaded::make-cl+ssl-h2-context
       (make-instance 'tls-threaded-dispatcher :client-verify :required)))))
