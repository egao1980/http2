(cl:defpackage #:http2/tests/tcpip
  (:use #:cl #:fiasco #:mgl-pax #:cffi #:http2/tcpip #:http2/utils))

(in-package #:http2/tests/tcpip)

(defsuite
    (http2/tests/tcpip :bind-to-package #:http2/tests/tcpip
                 :in http2/tests::http2/tests))

(deftest errno/test ()
  (is (equal (progn (http2/tcpip::fcntl -1 0 0)
                    (strerror (errno)))
             "Bad file descriptor")))

(deftest strerror/test ()
  "Test that strerror produces a string (reasonable one)"
  (is (equal "Resource temporarily unavailable" (strerror http2/server/poll::eagain))))

(deftest with-tcp-pair/test ()
  "Make a pair of sockets, write to one and read from the other."
  (with-tcp-pair (a b)
    (write-buffer* a (make-initialized-octet-buffer #(1 2 3 4)) 0 4)
    (read-socket* b)))

(deftest set-nonblock/test ()
  "Check the kernel flags before attempting a read that could block."
  (with-tcp-pair (a b)
    (set-nonblock a)
    (set-nonblock b)
    (flet ((nonblocking-p (fd)
             (let ((flags (checked-syscall (complement #'minusp) #'fcntl
                                           fd http2/tcpip::f-getfl 0)))
               (logtest http2/tcpip::o-nonblock flags))))
      (is (nonblocking-p a))
      (let ((ready (nonblocking-p b)))
        (is ready)
        (when ready
          (is (null (read-socket* b))))))))

(deftest fcntl-nonblock/test ()
  "The variadic F_SETFL argument must reach the kernel on arm64 Darwin."
  (with-tcp-pair (a b)
    (declare (ignore b))
    (let ((flags (fcntl a http2/tcpip::f-getfl 0)))
      (is (not (minusp flags)))
      (is (zerop (fcntl a http2/tcpip::f-setfl
                        (logior flags http2/tcpip::o-nonblock))))
      (is (= (logior flags http2/tcpip::o-nonblock)
             (fcntl a http2/tcpip::f-getfl 0))))))

(deftest checked-syscall/error ()
  (let ((err (signals http2/tcpip::syscall-error (socket-bind -1))))))
