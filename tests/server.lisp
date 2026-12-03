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

(deftest stop-ends-connection-threads ()
  "STOP of a threaded server ends the threads of the connections it accepted.
They used to outlive it, blocked in a read (ws-backend-websocket-driver#17)."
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
             (is (notany #'bt:thread-alive-p threads)))
        (when client (usocket:socket-close client))
        (when (member server http2/server::*servers*) (stop server))))))
