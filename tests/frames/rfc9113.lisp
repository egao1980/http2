(in-package http2/tests/frames)

;;;; RFC 9113 flow-control and concurrency rules, on an in-process client/server pair. These
;;;; were found by replaying model-based traces (egao1980/http2-spec) against the library.

(defclass pair-client (client-http2-connection write-buffer-connection-mixin) ())
(defclass pair-server (server-http2-connection write-buffer-connection-mixin) ())

(defun take-octets (connection)
  (let* ((buffer (get-to-write connection))
         (octets (coerce buffer '(simple-array (unsigned-byte 8) (*)))))
    (setf (fill-pointer buffer) 0)
    octets))

(defun pump (from to)
  "Deliver FROM's queued frames to TO."
  (let ((octets (take-octets from)))
    (when (plusp (length octets))
      (process-frames to octets))))

(defun make-pair (&rest server-args)
  "Client and server after the connection preface and the SETTINGS exchange."
  (let* ((client (make-instance 'pair-client))
         (server (apply #'make-instance 'pair-server server-args))
         (octets (take-octets client))
         (preface (length http2/core::+client-preface-start+)))
    (http2/core::parse-client-preface server (subseq octets 0 preface))
    (process-frames server (subseq octets preface))
    (pump server client)
    (pump client server)
    (values client server)))

(defun open-request (client)
  (let ((stream (create-new-local-stream client)))
    (send-headers stream '((:method "GET") (:scheme "https") (:path "/") (:authority "test"))
                  :end-stream nil)
    stream))

(defun frame-types (octets)
  "Types and stream ids of the frames in OCTETS, plus the error code of each RST_STREAM."
  (loop with start = 0
        while (< start (length octets))
        collect (let ((len (aref/wide octets start 3))
                      (type (aref octets (+ start 3)))
                      (id (aref/wide octets (+ start 5) 4)))
                  (prog1 (if (= type 3)
                             (list type id (aref/wide octets (+ start 9) 4))
                             (list type id))
                    (incf start (+ 9 len))))))

(fiasco:deftest settings-frame-at-nonzero-offset/test ()
  "Several frames in one buffer: a SETTINGS payload need not start at offset 0."
  (multiple-value-bind (client server) (make-pair)
    (write-settings-frame client '((:initial-window-size . 1000)))
    (write-settings-frame client '((:max-frame-size . 20000)))
    (pump client server)
    (fiasco:is (= 1000 (http2/core::get-initial-peer-window-size server)))
    (fiasco:is (= 20000 (get-max-peer-frame-size server)))))

(fiasco:deftest unknown-setting-is-ignored/test ()
  "§6.5.2: an unknown SETTINGS identifier (GHCR sends 0x4876) is ignored without a
warning, and the frame is still acknowledged."
  (multiple-value-bind (client server) (make-pair)
    (declare (ignore server))
    (let ((frame (make-array 15 :element-type '(unsigned-byte 8)
                                :initial-contents '(0 0 6 4 0 0 0 0 0 #x48 #x76 0 0 0 1)))
          (warnings '()))
      (handler-bind ((warning (lambda (w) (push w warnings) (muffle-warning w))))
        (process-frames client frame))
      (fiasco:is (null warnings))
      ;; the ACK: a 0-length SETTINGS frame with flag 1
      (fiasco:is (equalp #(0 0 0 4 1 0 0 0 0) (take-octets client))))))

(fiasco:deftest initial-window-size-adjusts-streams/test ()
  "§6.9.2: a SETTINGS_INITIAL_WINDOW_SIZE change applies its delta to open streams."
  (multiple-value-bind (client server) (make-pair)
    (let ((stream (open-request client)))
      (pump client server)
      (write-settings-frame server '((:initial-window-size . 100)))
      (pump server client)
      (fiasco:is (= 100 (get-peer-window-size stream)))
      (write-settings-frame server '((:initial-window-size . 200)))
      (pump server client)
      (fiasco:is (= 200 (get-peer-window-size stream))))))

(fiasco:deftest initial-window-size-overflow/test ()
  "§6.9.2: a change pushing a stream window past 2^31-1 is a connection FLOW_CONTROL_ERROR."
  (multiple-value-bind (client server) (make-pair)
    (let ((stream (open-request client)))
      (pump client server)
      (write-window-update-frame (find (http2/core::get-stream-id stream) (get-streams server)
                                       :key #'http2/core::get-stream-id)
                                 (- +max-window-size+ 65535))
      (pump server client)
      (write-settings-frame server '((:initial-window-size . 65536)))
      (fiasco:signals http2/core::window-overflow (pump server client)))))

(fiasco:deftest initial-window-size-too-large/test ()
  "§6.5.2: SETTINGS_INITIAL_WINDOW_SIZE above 2^31-1 is a FLOW_CONTROL_ERROR."
  (multiple-value-bind (client server) (make-pair)
    (write-settings-frame server `((:initial-window-size . ,(1+ +max-window-size+))))
    (handler-case (progn (pump server client) (fiasco:is nil))
      (connection-error (e)
        (fiasco:is (= http2/core::+flow-control-error+ (http2/core::get-code e)))))))

(fiasco:deftest window-update-overflow/test ()
  "§6.9.1: WINDOW_UPDATE past 2^31-1 is a connection error on stream 0, else a stream error."
  (multiple-value-bind (client server) (make-pair)
    (write-window-update-frame server +max-window-size+)
    (fiasco:signals http2/core::window-overflow (pump server client)))
  (multiple-value-bind (client server) (make-pair)
    (let ((stream (open-request client)))
      (pump client server)
      (write-window-update-frame (find (http2/core::get-stream-id stream) (get-streams server)
                                       :key #'http2/core::get-stream-id)
                                 +max-window-size+)
      (fiasco:signals http2/core::stream-window-overflow (pump server client)))))

(fiasco:deftest push-promise-is-a-protocol-error/test ()
  "§8.4: a client that disabled push answers PUSH_PROMISE with a connection PROTOCOL_ERROR."
  (multiple-value-bind (client server) (make-pair)
    (let ((stream (open-request client)))
      (pump client server)
      (write-push-promise-frame (find (http2/core::get-stream-id stream) (get-streams server)
                                      :key #'http2/core::get-stream-id)
                                '() 2)
      (fiasco:signals http2/core::push-promise-refused (pump server client)))))

(fiasco:deftest max-concurrent-streams/test ()
  "§5.1.2: streams above our SETTINGS_MAX_CONCURRENT_STREAMS are refused; the peer learns the limit."
  (multiple-value-bind (client server) (make-pair :max-concurrent-streams 1)
    (fiasco:is (eql 1 (get-peer-max-concurrent-streams client)))
    (open-request client)
    (pump client server)
    (open-request client)
    (pump client server)
    (fiasco:is (equal '((3 3 #.http2/core::+refused-stream+)) (frame-types (take-octets server))))
    (fiasco:is (equal '(1) (mapcar #'http2/core::get-stream-id (get-streams server))))
    (open-request client)
    (pump client server)
    (fiasco:is (equal '((3 5 #.http2/core::+refused-stream+)) (frame-types (take-octets server)))
               "a refused header block still updates HPACK state")))

(defclass window-collecting-stream (server-stream body-collecting-mixin) ()
  (:documentation "Server stream that credits consumed DATA, as grpc-http2-stream does."))

(defclass gzip-window-stream (server-stream header-collecting-mixin gzip-decoding-mixin) ()
  (:documentation "Server stream whose only WINDOW_UPDATE comes from the gzip mixin.

SERVER-STREAM comes first so its ADD-HEADER method records the pseudo-headers.
HEADER-COLLECTING-MIXIN is only here so the gzip mixin can call GET-HEADERS."))

(defun window-update-increments (octets)
  "31-bit increments of WINDOW_UPDATE frames (type 8) in OCTETS."
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (loop with start = 0
          while (< start (length octets))
          for len = (aref/wide octets start 3)
          for type = (aref octets (+ start 3))
          when (= type 8)
            collect (ldb (byte 31 0) (aref/wide octets (+ start 9) 4))
          do (incf start (+ 9 len)))))

(fiasco:deftest empty-data-omits-zero-window-update/test ()
  "§6.9: an empty DATA frame consumes no window, so the receiver must not send WINDOW_UPDATE 0.

gRPC half-closes with an empty DATA + END_STREAM. Increment 0 on stream 0 is a
connection PROTOCOL_ERROR; grpcio and this library both reject it."
  (multiple-value-bind (client server)
      (make-pair :stream-class 'window-collecting-stream)
    (let ((stream (open-request client)))
      (pump client server)
      (write-data-frame stream (make-octet-buffer 0) :end-stream t)
      (pump client server)
      (fiasco:is (null (window-update-increments (get-to-write server))))
      (pump server client)
      (fiasco:is (= 65535 (http2/core::get-window-size server)))
      (fiasco:is (= 65535 (get-peer-window-size client)))))
  (multiple-value-bind (client server)
      (make-pair :stream-class 'window-collecting-stream)
    (let ((stream (open-request client)))
      (pump client server)
      (write-data-frame stream (make-initialized-octet-buffer #(1 2 3)) :end-stream t)
      (pump client server)
      (fiasco:is (equal '(3 3) (window-update-increments (get-to-write server))))
      (pump server client)
      (fiasco:is (= 65535 (get-peer-window-size client)))
      (fiasco:is (= 65535 (get-peer-window-size stream)))))
  (multiple-value-bind (client server)
      (make-pair :stream-class 'gzip-window-stream)
    (let ((stream (open-request client)))
      (pump client server)
      (handler-bind ((warning #'muffle-warning))
        (write-data-frame stream (make-octet-buffer 0) :end-stream t)
        (pump client server))
      (fiasco:is (null (window-update-increments (get-to-write server))))
      (pump server client))))

(fiasco:deftest literal-pseudo-header-names/test ()
  "A literal HPACK name \":method\" is the same pseudo-header as the keyword :METHOD.

Indexed static-table names arrive as keywords. A literal name is a string, and
SERVER-STREAM only records symbols, so a string used to leave METHOD/SCHEME/PATH
empty and RST the stream."
  (fiasco:is (eq :method (http2/core::pseudo-header-name ":method")))
  (fiasco:is (eq :scheme (http2/core::pseudo-header-name ":scheme")))
  (fiasco:is (eq :path (http2/core::pseudo-header-name ":path")))
  (fiasco:is (eq :authority (http2/core::pseudo-header-name ":authority")))
  (fiasco:is (eq :method (http2/core::pseudo-header-name :method)))
  (fiasco:is (equal "content-type" (http2/core::pseudo-header-name "content-type")))
  (let* ((connection (make-instance 'pair-server))
         (stream (make-instance 'server-stream :connection connection)))
    (dolist (pair '((":method" "POST") (":scheme" "https")
                    (":path" "/echo.Echo/Ping") (":authority" "localhost:1")))
      (add-header nil stream (http2/core::pseudo-header-name (first pair)) (second pair)))
    (process-end-headers nil stream)
    (fiasco:is (equal "POST" (get-method stream)))
    (fiasco:is (equal "https" (get-scheme stream)))
    (fiasco:is (equal "/echo.Echo/Ping" (get-path stream)))))

(fiasco:deftest explicit-tls-files-are-kept/test ()
  "A dispatcher must not replace certificate and key paths the caller passed.

EASY-CERTIFICATED-CONTEXT-MIXIN defaults HOSTNAME to localhost and used to
overwrite the slots with /tmp/localhost.* even when both files were initargs.
grpcio then rejects the generated certificate."
  (let ((dispatcher (make-instance 'http2/core::easy-certificated-context-mixin
                                   :certificate-file "/certs/explicit.pem"
                                   :private-key-file "/certs/explicit.key"
                                   :hostname "localhost")))
    (fiasco:is (equal "/certs/explicit.pem"
                      (slot-value dispatcher 'http2/core::certificate-file)))
    (fiasco:is (equal "/certs/explicit.key"
                      (slot-value dispatcher 'http2/core::private-key-file)))))

;;; Request bodies sent through a payload output stream (http-server-protocol#41).

(defun %send-body (size)
  "Client writes SIZE octets on a new stream and closes it; the server credits
what it reads.  Returns the server stream after the exchange settles."
  (multiple-value-bind (client server)
      (make-pair :stream-class 'window-collecting-stream)
    (let* ((stream (open-request client))
           (out (http2/core::make-transport-output-stream stream nil nil)))
      (write-sequence (make-array size :element-type '(unsigned-byte 8)
                                       :initial-element 7)
                      out)
      (close out)
      (loop repeat 50
            do (pump client server)
               (pump server client))
      (first (get-streams server)))))

(fiasco:deftest payload-close-ends-the-stream/test ()
  "§8.1: closing the payload stream ends the HTTP/2 stream, whatever the size.

An empty body, or one that is a whole number of frames, left nothing to carry
END_STREAM: the peer waited forever.  A body past the 65535 octet window was
cut short: the rest waited for a WINDOW_UPDATE that sent nothing."
  (dolist (size '(0 1 16384 32768 65535 65536 70000 200000))
    (let ((stream (%send-body size)))
      (fiasco:is (eq 'http2/core::half-closed/remote (http2/core::get-state stream))
                 "~D octets: stream ended" size)
      (fiasco:is (= size (length (or (http2/core::get-body stream) #())))
                 "~D octets: all of it arrived (got ~D)" size
                 (length (or (http2/core::get-body stream) #()))))))

;;; DRAIN-OUTPUT: a writer in the connection's own thread waits for the window.

(fiasco:deftest small-window-gets-small-frames/test ()
  "A window smaller than the queued frame is used, not waited for."
  (multiple-value-bind (client server) (make-pair :stream-class 'window-collecting-stream)
    (write-settings-frame server '((:initial-window-size . 100)))
    (pump server client)
    (let ((stream (open-request client)))
      (write-sequence-to-stream stream (make-array 1000 :element-type '(unsigned-byte 8)
                                                        :initial-element 7)
                                0 1000)
      (flush-stream-buffer stream t)
      (loop repeat 20 do (pump client server) (pump server client))
      (fiasco:is (= 1000 (length (http2/core::get-body (first (get-streams server))))))))
  (multiple-value-bind (client server) (make-pair :stream-class 'window-collecting-stream)
    (write-settings-frame server '((:initial-window-size . 0)))
    (pump server client)
    (let ((stream (open-request client)))
      (write-sequence-to-stream stream (make-array 5 :element-type '(unsigned-byte 8)
                                                     :initial-element 7)
                                0 5)
      (flush-stream-buffer stream t)
      (fiasco:is (http2/core::data-pending-p stream))
      (write-settings-frame server '((:initial-window-size . 10)))
      (pump server client)
      (fiasco:is (not (http2/core::data-pending-p stream)) "SETTINGS opens the window"))))

(defclass blocking-server (server-http2-connection stream-based-connection-mixin) ())

(defun %frame-octets (type stream-id &rest payload)
  (list* 0 0 (length payload) type 0 0 0 0 stream-id payload))

(defun %drain (size &rest frames)
  "DRAIN-OUTPUT for SIZE octets on stream 1, with a 65535 octet window, when the
peer sends FRAMES.  Returns its value, or the condition it signals, and the
octets left in the queue."
  (let* ((connection (make-instance 'blocking-server))
         (stream (make-instance 'http2-stream :connection connection :stream-id 1
                                              :state 'http2/core::half-closed/remote
                                              :peer-window-size 65535)))
    (setf (get-network-stream connection)
          (make-two-way-stream
           (flexi-streams:make-in-memory-input-stream (apply #'append frames))
           (flexi-streams:make-in-memory-output-stream))
          (http2/core::get-last-id-seen connection) 1
          (get-streams connection) (list stream))
    (write-sequence-to-stream stream (make-array size :element-type '(unsigned-byte 8)
                                                      :initial-element 7)
                              0 size)
    (values (handler-case (http2/stream-overlay:drain-output stream :above 100)
              (end-of-file () 'end-of-file))
            (fill-pointer (http2/core::get-output-buffer stream)))))

(fiasco:deftest drain-output/test ()
  (flet ((is-drain (expected &rest args)
           (fiasco:is (equal expected (multiple-value-list (apply #'%drain args))))))
    ;; Few enough octets: they wait for more, nothing is read.
    (is-drain '(t 100) 100)
    ;; An open window: sent, nothing is read.
    (is-drain '(t 0) 101)
    ;; Few enough are left: they wait for more, not for the window.
    (is-drain '(t 65) 65600)
    ;; 1000 octets over the window: both windows have to open.
    (is-drain '(t 0) 66535 (%frame-octets 8 0 0 0 4 0) (%frame-octets 8 1 0 0 4 0))
    (is-drain '(end-of-file 1000) 66535 (%frame-octets 8 0 0 0 4 0))
    ;; The peer resets the stream, with CANCEL or another code.
    (is-drain '(nil 1000) 66535 (%frame-octets 3 1 0 0 0 8))
    (is-drain '(nil 1000) 66535 (%frame-octets 3 1 0 0 0 0))))

(fiasco:deftest server-survives-a-stream-error/test ()
  "§5.4.2: a stream the client resets, with any code, or breaks closes alone."
  (dolist (breaker (list (lambda (stream) (write-rst-stream-frame stream +internal-error+))
                         (lambda (stream) (write-rst-stream-frame stream +no-error+))
                         (lambda (stream) (write-window-update-frame stream 0))))
    (let* ((client (make-instance 'pair-client))
           (server (make-instance 'blocking-server))
           (first (open-request client)))
      (funcall breaker first)
      (let ((second (open-request client)))
        (http2/server::process-server-stream
         (make-two-way-stream (flexi-streams:make-in-memory-input-stream (take-octets client))
                              (flexi-streams:make-in-memory-output-stream))
         :connection server)
        (fiasco:is (= (http2/core::get-stream-id second) (http2/core::get-last-id-seen server))
                   "the next request was read")))))
