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

;;;; Stopping of the threaded server
(defun wait-until (predicate &key (timeout 5))
  (loop with deadline = (+ (get-internal-real-time)
                           (* timeout internal-time-units-per-second))
        until (funcall predicate)
        while (< (get-internal-real-time) deadline)
        do (sleep 0.01))
  (funcall predicate))

(defun connection-threads ()
  (remove "HTTP2 server thread for connection" (bt:all-threads)
          :key #'bt:thread-name :test-not #'equal))

(defun call-with-connected-client (fn dispatcher)
  "Call FN with a server using DISPATCHER, stream of a client connected to it (TLS, if
the server uses it), and a function that says whether the connection thread runs."
  (let ((before (connection-threads)))
    (multiple-value-bind (server url) (start 0 :host "127.0.0.1" :dispatcher dispatcher)
      (let* ((socket (usocket:socket-connect "127.0.0.1" (puri:uri-port url)
                                             :element-type '(unsigned-byte 8)))
             (stream (usocket:socket-stream socket)))
        (unwind-protect
             (flet ((running-p ()
                      (set-difference (connection-threads) before)))
               (when (http2/server::get-tls server)
                 (setf stream (cl+ssl:make-ssl-client-stream
                               stream :verify nil :alpn-protocols '("h2"))))
               (is (wait-until #'running-p))
               (bt:with-timeout (20)
                 (funcall fn server stream #'running-p)))
          (close stream :abort t)
          (when (member server http2/server::*servers*) (stop server)))))))

(defun send-octets (stream &rest octets)
  (write-sequence (coerce octets '(vector (unsigned-byte 8))) stream)
  (force-output stream))

(defun send-preface (stream)
  "Send client preface and empty settings."
  (write-sequence http2/core:+client-preface-start+ stream)
  (send-octets stream 0 0 0 4 0 0 0 0 0))

(defun send-get (stream flags)
  "Send headers of GET / on stream 1."
  (send-octets stream 0 0 6 1 flags 0 0 0 1 #x82 #x84 #x87 #x41 1 97))

(defun read-frames (stream &optional (done (constantly nil)))
  "Read frames until the one that satisfies DONE, or end of file. Return list
of (TYPE FLAGS STREAM-ID PAYLOAD)."
  (loop with header = (make-array 9 :element-type '(unsigned-byte 8))
        while (= 9 (read-sequence header stream))
        collect (let ((payload (make-array (aref/wide header 0 3)
                                           :element-type '(unsigned-byte 8))))
                  (read-sequence payload stream)
                  (list (aref header 3) (aref header 4) (aref/wide header 5 4) payload))
          into frames
        until (funcall done (car (last frames)))
        finally (return frames)))

(defun goaways (frames)
  "List of (LAST-STREAM-ID ERROR-CODE) of the go-away FRAMES."
  (loop for (type nil nil payload) in frames
        when (= type 7)
          collect (list (aref/wide payload 0 4) (aref/wide payload 4 4))))

(defun ends-stream-p (frame)
  "True if FRAME is the last one of a response."
  (and (<= (first frame) 1) (logtest 1 (second frame))))

(defmacro do-threaded-dispatchers ((dispatcher) &body body)
  `(dolist (,dispatcher '(http2/server::detached-threaded-dispatcher
                          detached-tls-threaded-dispatcher))
     ,@body))

(deftest stop/idle-tcp-client ()
  "A client that never sends anything does not prevent STOP from finishing."
  (call-with-connected-client
   (lambda (server stream running-p)
     (stop server t)
     (is (null (funcall running-p)))
     (is (null (read-frames stream))))
   'http2/server::detached-threaded-dispatcher))

(deftest stop/sends-goaway ()
  "Connections get go-away with the last processed stream, and their threads end."
  (do-threaded-dispatchers (dispatcher)
    (call-with-connected-client
     (lambda (server stream running-p)
       (send-preface stream)
       (send-get stream 5)
       (is (read-frames stream #'ends-stream-p))
       (stop server t)
       (is (null (funcall running-p)))
       (is (equal '((1 0)) (goaways (read-frames stream)))))
     dispatcher)))

(deftest stop/without-wait ()
  "Without WAIT, STOP returns immediately and streams that are still open can finish."
  (do-threaded-dispatchers (dispatcher)
    (call-with-connected-client
     (lambda (server stream running-p)
       (send-preface stream)
       (send-get stream 4)              ; request is not complete
       (is (read-frames stream #'identity))
       (let ((start (get-internal-real-time)))
         (stop server)
         (is (< (- (get-internal-real-time) start) internal-time-units-per-second)))
       (is (equal '((#x7fffffff 0))
                  (goaways (read-frames stream (lambda (frame) (= 7 (first frame)))))))
       (is (funcall running-p))
       (send-octets stream 0 0 0 0 1 0 0 0 1)
       (let ((frames (read-frames stream)))
         (is (find-if #'ends-stream-p frames))
         (is (equal '((1 0)) (goaways frames))))
       (is (wait-until (lambda () (null (funcall running-p))))))
     dispatcher)))

(deftest stop/timeout ()
  "Connections that do not finish in time are closed."
  (let ((http2/server::*connection-stop-timeout* 1))
    (do-threaded-dispatchers (dispatcher)
      (call-with-connected-client
       (lambda (server stream running-p)
         (send-preface stream)
         (send-get stream 4)            ; request is never completed
         (is (read-frames stream #'identity))
         (sleep 0.1)
         (stop server t)
         (is (null (funcall running-p))))
       dispatcher))))
