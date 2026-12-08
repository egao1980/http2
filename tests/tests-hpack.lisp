;;;; Copyright 2022 by Tomáš Zellerin

(in-package :http2/hpack)

;;; The HPACK coder itself is tested in encoding-protocol (RFC 7541 Appendix C,
;;; python-hyper interop). These tests cover the interface HTTP2 uses: keyword
;;; pseudo-headers, NO-INDEX / HUFFMAN options, partial blocks, settings.

(fiasco:defsuite
    (http2/hpack :bind-to-package #:http2/hpack
                 :in http2/tests::http2/tests))

(defun entries (context)
  (encoding-protocol:hpack-backend-entries context))

(fiasco:deftest test-header-decoder (decompression-context encoded headers values)
  (fiasco:is (null
              (do-decoded-headers
                  (lambda (key value)
                    (fiasco:is (equal (pop headers) key)
                        "Key not matching for encoded ~a with decompression-context ~a" encoded decompression-context)
                    (fiasco:is (equal (pop values) value)
                        "Value not matching for encoded ~a with decompression-context ~a" encoded decompression-context))
                decompression-context (vector-from-hex-text encoded))))
  (fiasco:is (null headers))
  (fiasco:is (null values)))

(fiasco:deftest test-atomic (context source)
  "Every strict prefix of a one-field block stops at 0 and leaves the table alone."
  (loop
    with parsed = (vector-from-hex-text source)
    for i from 1 below (length parsed)
    do
       (fiasco:is (equal 0 (do-decoded-headers
                               (lambda (key value)
                                 (declare (ignore key value)) (fiasco:is (null i)))
                             context parsed 0 i))
           "Unexpected NIL from parsing header with ~a ending at ~a" parsed i)
       (fiasco:is (null (entries context))
           "Failed parsing header of ~a ending at ~a should not update dynamic table" parsed i)))

(fiasco:deftest headers-representation ()
  (flet ((test-decode (source-text expect-name expect-value &optional dynamic-table)
           (let ((context (make-instance 'hpack-context)))
             (test-atomic context source-text)
             (test-header-decoder context source-text (list expect-name) (list expect-value))
             (fiasco:is (equal (if dynamic-table
                                   (list (list (wire-name expect-name) expect-value))
                                   '())
                               (entries context))))))
    ;; C.2.1
    (test-decode  "400a637573746f6d2d6b65790d637573746f6d2d686561646572"
                  "custom-key"  "custom-header" t)
    ;; C.2.2.  Literal Header Field without Indexing
    (test-decode "040c2f73616d706c652f70617468" :path  "/sample/path")
    ;; C.2.3.  Literal Header Field Never Indexed
    (test-decode "100870617373776f726406736563726574"
                 "password" "secret")
    ;; C.2.4 Indexed header field
    (test-decode "82" :method "GET")))

(fiasco:deftest test-header-packing (compression-context decompression-context
                                     encoded headers values &key (huffman nil))
  (fiasco:is (equalp (compile-headers (mapcar (lambda (a b) (list a b :huffman huffman))
                                              headers values)
                                      compression-context)
                     (vector-from-hex-text encoded)))
  (test-header-decoder decompression-context encoded headers values)
  (fiasco:is (equal (entries compression-context) (entries decompression-context))))

;; C.3.  Request Examples without Huffman Coding
(fiasco:deftest test-header-packings ()
  (let ((compression-context (make-instance 'hpack-context))
        (decompression-context (make-instance 'hpack-context)))
    (test-header-packing compression-context decompression-context
                         "828684410f7777772e6578616d706c652e636f6d"
                         '(:method :scheme :path :authority)
                         '("GET" "http" "/" "www.example.com"))
    (test-header-packing compression-context decompression-context
                         "828684be58086e6f2d6361636865"
                         '(:method :scheme :path :authority "cache-control")
                         '("GET" "http" "/" "www.example.com" "no-cache"))
    (test-header-packing compression-context decompression-context
                         "828785bf400a637573746f6d2d6b65790c637573746f6d2d76616c7565"
                         '(:method :scheme :path :authority "custom-key")
                         '("GET" "https" "/index.html" "www.example.com" "custom-value"))
    (fiasco:is (equal '(("custom-key" "custom-value") ("cache-control" "no-cache")
                        (":authority" "www.example.com"))
                      (entries decompression-context)))))

;; C.4.  Request Examples with Huffman Coding
(fiasco:deftest test-huffman-packings ()
  (let ((compression-context (make-instance 'hpack-context))
        (decompression-context (make-instance 'hpack-context)))
    (test-header-packing compression-context decompression-context
                         "828684418cf1e3c2e5f23a6ba0ab90f4ff"
                         '(:method :scheme :path :authority)
                         '("GET" "http" "/" "www.example.com")
                         :huffman t)
    (test-header-packing compression-context decompression-context
                         "828684be5886a8eb10649cbf"
                         '(:method :scheme :path :authority "cache-control")
                         '("GET" "http" "/" "www.example.com" "no-cache")
                         :huffman t)
    (test-header-packing compression-context decompression-context
                         "828785bf408825a849e95ba97d7f8925a849e95bb8e8b4bf"
                         '(:method :scheme :path :authority "custom-key")
                         '("GET" "https" "/index.html" "www.example.com" "custom-value")
                         :huffman t)))

;; C.5.  Response Examples without Huffman Coding (256-octet tables)
(fiasco:deftest test-header-packings-response ()
  (let ((decompression-context (make-instance 'hpack-context :max-table-size 256))
        (compression-context (make-instance 'hpack-context :max-table-size 256)))
    (test-header-packing compression-context decompression-context
                         "4803333032580770726976617465611d4d6f6e2c203231204f637420323031332032303a31333a323120474d546e1768747470733a2f2f7777772e6578616d706c652e636f6d"
                         '(:status "cache-control" "date" "location")
                         '("302" "private" "Mon, 21 Oct 2013 20:13:21 GMT" "https://www.example.com"))
    (test-header-packing compression-context decompression-context
                         "4803333037c1c0bf"
                         '(:status "cache-control" "date" "location")
                         '("307" "private" "Mon, 21 Oct 2013 20:13:21 GMT" "https://www.example.com"))
    (test-header-packing compression-context decompression-context
                         "88c1611d4d6f6e2c203231204f637420323031332032303a31333a323220474d54c05a04677a69707738666f6f3d4153444a4b48514b425a584f5157454f50495541585157454f49553b206d61782d6167653d333630303b2076657273696f6e3d31"
                         '(:status "cache-control" "date" "location" "content-encoding" "set-cookie")
                         '("200" "private" "Mon, 21 Oct 2013 20:13:22 GMT" "https://www.example.com" "gzip" "foo=ASDJKHQKBZXOQWEOPIUAXQWEOIU; max-age=3600; version=1"))
    (fiasco:is (= 3 (length (entries decompression-context))))))

(fiasco:deftest test-no-index-options ()
  (let ((context (make-instance 'hpack-context)))
    (fiasco:is (equalp (vector-from-hex-text "040c2f73616d706c652f70617468")
                       (compile-headers '((:path "/sample/path" :no-index t :huffman nil)) context)))
    (fiasco:is (equalp (vector-from-hex-text "100870617373776f726406736563726574")
                       (compile-headers '(("password" "secret" :no-index :never :huffman nil)) context)))
    (fiasco:is (null (entries context)))))

(fiasco:deftest test-peer-table-size ()
  "The peer's SETTINGS_HEADER_TABLE_SIZE shrinks our encoder and the next block
starts with the size update (RFC 7541 §4.2)."
  (let ((encoder (make-instance 'hpack-context))
        (decoder (make-instance 'hpack-context)))
    (do-decoded-headers (constantly nil) decoder (compile-headers '(("x-a" "1")) encoder))
    (update-dynamic-table-size encoder 0)
    (fiasco:is (= 0 (get-dynamic-table-size encoder)))
    (let ((block (compile-headers '(("x-b" "2")) encoder)))
      (fiasco:is (= #x20 (aref block 0)))
      (fiasco:is (null (do-decoded-headers (constantly nil) decoder block))))
    (fiasco:is (null (entries encoder)))
    (fiasco:is (null (entries decoder)))))

;; Test limits
(defun verify-decoder-error (text)
  (fiasco:signals decode-error
    (do-decoded-headers (constantly nil) (make-instance 'hpack-context) (vector-from-hex-text text))))

(fiasco:deftest test-header-too-big-string ()
  "If the signalled size of a encoded string exceeds limit, do not make that
string."
  (verify-decoder-error "00FFD4D18C6318C6318C6318"))

(fiasco:deftest test-header-neg-index ()
  "Would build a too big string"
  (verify-decoder-error "0FFD4D18C6318C6318C63180"))

(fiasco:deftest test-header-zero-index ()
  "Index zero is not an entry."
  (verify-decoder-error "80"))

(fiasco:deftest test-huffman-bad-padding ()
  "Huffman padding longer than 7 bits (RFC 7541 §5.2)."
  (verify-decoder-error "0081ff"))
