;;;; Copyright 2022,2026 by Tomáš Zellerin

(in-package :http2/hpack)

(defsection @hpack-api (:title "HPACK - RFC7541 implementation.")
  "HPACK (RFC 7541) is the HPACK-BACKEND of encoding-protocol (system
encoding-protocol/hpack). This package keeps the interface the rest of HTTP2
uses: DO-DECODED-HEADERS to decode data, and COMPILE-HEADERS to encode data.

Pseudo-header names are keywords (:METHOD), other names strings."
  (@hpack-decode section)
  (@hpack-encode section)
  (@hpack-context section))

(defsection @hpack-context (:title "HPACK Context")
  (hpack-context class)
  (update-dynamic-table-size function)
  (get-dynamic-table-size function))

(defsection @hpack-decode (:title "Decoding received headers")
  "To prevent resource exhaustion attacks, any decoded integer is limited to 62
bits and any string literal to *MAX-STRING-SIZE* octets. Decoding errors are of
type DECODE-ERROR (ENCODING-PROTOCOL:HPACK-DECODE-ERROR).

You can find COMPUTE-HEADER-SIZE useful in the callback if you want to enforce
maximum header size limit."
  (do-decoded-headers function)
  (*max-string-size* variable)
  (decode-error type)
  (compute-header-size function))

(defsection @hpack-encode (:title "Encoding headers to send")
  (compile-headers function)
  (*use-huffman-coding-by-default* variable))

(defvar *use-huffman-coding-by-default* :maybe
  "Is set, the headers are by default huffman-encoded. Special value :maybe means
whatever is shorter, plain encoding in case of draw.")

(defvar *max-string-size* 65536
  "Maximum size a header string can have. This is to limit possible exhaustion
attacks. See [RFC](https://datatracker.ietf.org/doc/html/rfc7541#section-7.4).

64 KiB, as nghttp2's header field limit: a peer may legitimately send a field
longer than 4 KiB (www.cloudflare.com sends such a `link`/CSP field at times),
and a string that cannot be read breaks the connection's HPACK state.")

(deftype decode-error ()
  "Error decoding packed headers. It should be handled to close the connection -
decoding context can no longer be synced."
  'encoding-protocol:hpack-decode-error)

(defun huffman-mode (huffman)
  "*USE-HUFFMAN-CODING-BY-DEFAULT* style value as encoding-protocol's: T, NIL or :SHORTER."
  (if (eq huffman :maybe) :shorter huffman))

(defclass hpack-context (encoding-protocol:hpack-backend)
  ()
  (:documentation
   "Dynamic headers table and other HPACK context relevant data. Context is needed
twice for each connection, once for each direction of communication."))

(defun get-dynamic-table-size (context)
  "Largest dynamic table size for CONTEXT: what this side announces in
SETTINGS_HEADER_TABLE_SIZE for its decoder, or the peer's limit for its encoder."
  (encoding-protocol:hpack-backend-max-table-size context))

(defun update-dynamic-table-size (context new-size)
  "The peer's SETTINGS_HEADER_TABLE_SIZE is now NEW-SIZE: CONTEXT is our encoder.
The table shrinks now, and the next header block starts with the Dynamic Table
Size Update(s) RFC 7541 §4.2 asks for."
  (encoding-protocol:hpack-change-table-size context new-size))

(defun compute-header-size (header)
  "Size of the header for dynamic cache purposes: 32 octets plus header and name
sizes, including leading : at special header names.

Same value is used to compute headers size for purpose of header size limiting."
  (let* ((name (first header))
         (keyword (keywordp name)))
    (+ (if keyword 33 32)
       (length (if keyword (symbol-name name) name))
       (length (second header)))))

(defun wire-name (name)
  "Header NAME as HPACK carries it: a keyword is a pseudo-header (:METHOD → \":method\")."
  (if (keywordp name)
      (concatenate 'string ":" (string-downcase (symbol-name name)))
      name))

(defun pseudo-header-keyword (name)
  "The RFC 9113 §8.3 pseudo-headers as keywords; other names stay strings."
  (cond ((or (zerop (length name)) (char/= (char name 0) #\:)) name)
        ((string= name ":method") :method)
        ((string= name ":scheme") :scheme)
        ((string= name ":authority") :authority)
        ((string= name ":path") :path)
        ((string= name ":status") :status)
        ((string= name ":protocol") :protocol)
        (t name)))

(defun compile-headers (headers context)
  "Compile headers with given CONTEXT to an array. Context can be NIL; if it is
not, the headers are stored in the dynamic table and the CONTEXT it is updated
appropriately.

Each header is a list of form (NAME VALUE &KEY HUFFMAN NO-INDEX):

- NO-INDEX indicates that it should be stored in the dynamic table (if possible), should not, or use the NEVER encoding (value :never),
- HUFFMAN to use huffman encoding"
  (declare (type (or null hpack-context) context))
  (encoding-protocol:hpack-encode-fields
   context
   (mapcar (lambda (header)
             (destructuring-bind (name value &key (huffman *use-huffman-coding-by-default*)
                                                  no-index)
                 header
               (list (wire-name name) value
                     :huffman (huffman-mode huffman)
                     :index (case no-index ((nil) t) (:never :never) (t nil)))))
           headers)))

(defun do-decoded-headers (fn context data &optional (start 0) (end (length data)))
  "Call FN on each header decoded from DATA between START and END.

Return nil if the complete headers were processed, or index to first unprocessed
octet. Can raise DECODE-ERROR (and possibly some other generic errors as
well). In such case, connection should be aborted, as the context is no longer
in sync.

Callback can also detect stream-level errors. If they are handled by stream
reset - as opposed to connection close - these should not stop processing of
following headers, as this would desync the context."
  (nth-value 1 (encoding-protocol:hpack-decode-fields
                context data :start start :end end :partial t
                             :max-string-length *max-string-size*
                             :function (lambda (name value)
                                         (funcall fn (pseudo-header-keyword name) value)))))
