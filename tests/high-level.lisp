(cl:in-package :http2/tests)

(defpackage #:http2/tests/high-level
  (:use #:cl #:fiasco #:http2/server #:http2/client))

(in-package #:http2/tests/high-level)

(fiasco:defsuite
    (http2/tests/high-level :bind-to-package #:http2/tests/high-level
                 :in http2/tests::http2/tests))

(deftest client-server-match ()
  "Run server, fetch a response from it."
  (let ((http2/server:*poll-timeout* 0.5)
        (http2/server:*no-client-poll-timeout* 0.5))
    (dolist (dispatcher-class '(http2/server::detached-poll-dispatcher http2/server::detached-tls-threaded-dispatcher))
      (multiple-value-bind (response code)
          (multiple-value-bind (dispatcher url)
              (start 0 :dispatcher dispatcher-class)
            (unwind-protect
                 (retrieve-url (puri:merge-uris "/doesnotexists" url))
              (stop dispatcher)))
        (is (= code 404))
        (is (search "Not found" response))))))

(deftest poll-server-survives-interrupted-poll ()
  "A signal (a GC, say) ends poll(2) early and leaves the readiness flags of the
call before: the server took them for a new client and blocked in accept."
  (let ((http2/server:*poll-timeout* 5)
        (http2/server:*no-client-poll-timeout* 5))
    (multiple-value-bind (dispatcher url)
        (start 0 :dispatcher 'http2/server::detached-poll-dispatcher)
      (unwind-protect
           (usocket:with-client-socket (socket stream "127.0.0.1" (puri:uri-port url)
                                               :element-type '(unsigned-byte 8))
             (sleep 0.2)                ; the server waits for its first octets
             (let ((server (find "HTTP/2 poll server" (sb-thread:list-all-threads)
                                 :key #'sb-thread:thread-name :test #'equal)))
               (loop repeat 5
                     do (sb-thread:interrupt-thread server (lambda ()))
                        (sleep 0.02)))
             ;; No TLS: a server that still reads closes the connection.
             (write-sequence (make-array 64 :element-type '(unsigned-byte 8)) stream)
             (finish-output stream)
             (is (usocket:wait-for-input socket :timeout 2 :ready-only t)
                 "the server answers"))
        (stop dispatcher)))))

(define-exact-handler "/hello-world"
  (handler (foo :utf-8 nil)
    (with-open-stream (foo foo)
      (send-headers
       '((:status "200")
         ("content-type" "text/html; charset=utf-8")))
      (format foo "Hello World, this is random: ~a" (random 10)))))

(deftest tutorial-server-content ()
  "Run server, fetch a response from it."
  (let ((http2/server:*poll-timeout* 0.5)
        (http2/server:*no-client-poll-timeout* 0.5))
    (dolist (dispatcher-class '(http2/server::detached-poll-dispatcher http2/server::detached-tls-threaded-dispatcher))
      (handler-case
          (multiple-value-bind (response code)
              (multiple-value-bind (dispatcher url)
                  (start 0 :dispatcher dispatcher-class)
                (unwind-protect
                     (handler-case
                         (retrieve-url (puri:merge-uris "/hello-world" url))
                       (cl+ssl::ssl-error-ssl (e) (values (princ-to-string e) 0)))
                  (handler-bind
                      ;; server might be dead when stopping
                      ((SB-THREAD:INTERRUPT-THREAD-ERROR 'continue))
                    (stop dispatcher))))
            (is (= code 200))
            (is (search "Hello World, this is random" response)))))))

(define-exact-handler "/body-and-headers"
  (handler (foo :utf-8 nil)
    (with-open-stream (foo foo)
      (send-headers
       '((:status "200")
         ("content-type" "text; charset=utf-8")))
      (format foo "~a request; ~a ~s; ~s"
         (http2/core::get-method stream)
         (http-stream-to-string stream)
         (http2/core:get-headers stream)
         (http2/core:get-body stream)))))

(deftest tutorial-client-parameters ()
  "Run server, fetch a response from it."
  (dolist (dispatcher '(detached-tls-threaded-dispatcher http2/server::detached-poll-dispatcher))
    (multiple-value-bind (dispatcher url)
        (start 0 :dispatcher dispatcher)
      (unwind-protect
           (progn
             (multiple-value-bind (response code)
                 (retrieve-url (puri:merge-uris "/body-and-headers" url)
                               :content "ABC")
               (is (= code 200))
               (is (equal response "POST request; ABC ((\"content-type\" . \"text/plain; charset=utf-8\")); NIL")))
             (multiple-value-bind (response code)
                 (retrieve-url (puri:merge-uris "/body-and-headers" url)
                               :content #(1 2 3))
               (is (= code 200))
               (is (equal response "POST request;  ((\"content-type\" . \"application/octet-stream\")); #(1 2 3)")))
             (multiple-value-bind (response code)
                 (retrieve-url (puri:merge-uris "/body-and-headers" url)
                               :additional-headers '(("foo" . "bar")))
               (is (= code 200))
               (is (equal response  "GET request;  ((\"foo\" . \"bar\")); NIL"))))
        (stop dispatcher)))))
