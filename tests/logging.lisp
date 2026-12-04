(in-package http2/tests)

(defmethod print-object ((c http2/core::dummy-connection) out)
  (if *print-escape* (call-next-method)
      (princ "Dummy connection" out)))

(defmethod http2/core:get-peer-name ((o http2/core::dummy-connection))
  "dummy peer")

(defvar *correct-responses* (make-hash-table :test 'equalp))

(defun test-log-response-fn (code current)
  (let ((expected (gethash code *correct-responses* 'unset)))
    (cond
       ((equal expected 'unset)
        (warn "Adding new case: ~a" current)
        (setf (gethash code *correct-responses*) current))
       (t (is (equal expected current))))))

(defmacro test-log-response (&body body)
  `(test-log-response-fn ',body
                         (with-output-to-string (*log-stream*)
                       ,@body)))

(deftest test-log-messages ()
  "Catch unexpected changes to log messages."
  (test-log-response
    (http2/core:log-closed-stream
     (make-instance 'http2/client:vanilla-client-stream :connection (make-instance 'http2/core::dummy-connection)
                                                        :stream-id 31
                                                        :path "/"
                                                        :scheme "https"
                                                        :authority "foobar")
     'something-broke))
  (test-log-response
    (http2/server::log-server-connected (make-instance 'http2/core::dummy-connection))))

(deftest stream-path-may-be-nil ()
  "A stream made without :PATH keeps the NIL default. Lisps that check slot
types at MAKE-INSTANCE (CCL) rejected it while PATH was typed STRING."
  (let ((stream (make-instance 'http2/client:vanilla-client-stream
                               :connection (make-instance 'http2/core::dummy-connection)
                               :stream-id 33)))
    (is (null (http2/core::get-path stream)))
    (setf (http2/core::get-path stream) "/later")
    (is (equal "/later" (http2/core::get-path stream)))))

(deftest stream-states-are-of-the-state-type ()
  "The states the stream code sets are of HTTP2-STREAM-STATE, the STATE slot's
type. They were symbols of another package, so CCL, which checks slot types,
rejected every state change."
  (dolist (state '(http2/core::idle open http2/core::closed
                   http2/core::half-closed/local http2/core::half-closed/remote
                   http2/core::reserved/local http2/core::reserved/remote))
    (is (typep state 'http2/utils::http2-stream-state))))
