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
