(in-package #:http2/tests/frames)

(defsection @overview (:title "")
  "Test frame reading and writing functions defined in frames.lisp."
  )

;;;; FIXME: this seems very similar to test.lisp, content-wise.

(defsuite
    (http2/tests/frames :bind-to-package #:http2/tests/frames
                        :in http2/tests::http2/tests))

(defun test-write-parse-fn (write-fn expected octets &rest pars)
  "Run WRITE-FN on the dummy stream and get the generated octets. Compare them with OCTETS.

Test that
- WRITE-FN applied on the dummy stream with PARS gives OCTETS.
- OCTETS can be parsed back
"
  (with-dummy-stream (stream :state 'open)
    (with-dummy-stream (stream-out :state 'open)
      (let ((connection (get-connection stream-out)))
        (setf (http2/core::get-last-id-seen (get-connection stream)) 42)
        (apply write-fn stream-out pars)
        (let ((res (http2/core::get-to-write connection)))
          (fiasco:is (equalp octets res)
              "Generated octets do not match for parameters~& ~a~&Seen:   ~a~&Wanted: ~a" pars
              res
              octets)
          (process-frames (get-connection stream)
                          (make-initialized-octet-buffer res))
          (fiasco:is (equalp (get-headers stream) (getf expected :headers)))
          stream)))))

(fiasco:deftest with-padding-marks/test ()
  "Test that the padding is removed correctly for further processing."
  (let ((start 0)
        (length 8)
        (http2/core::data #(1 2 3 4 5 6 7 8)))
    (http2/core:with-padding-marks (nil (http2/core:flags-to-code '(:padded t)) start end)
      (fiasco:is (= start 1))
      (fiasco:is (= end 7)))))

(fiasco:deftest body-collecting-is-linear/test ()
  "Appending N DATA slices keeps every octet in order without recopying the
whole body per frame (the old CONCATENATE was quadratic)."
  (let ((stream (make-instance 'http2/core::body-collecting-mixin))
        (frame (make-array 20000 :element-type '(unsigned-byte 8)))
        (expected (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dotimes (i (length frame)) (setf (aref frame i) (mod (* i 7) 256)))
    (dotimes (k 500)
      ;; slices of varying offset and size, like frames sharing one read buffer
      (let ((start (mod (* k 13) 100)) (end (- (length frame) (mod (* k 7) 100))))
        (http2/core::%append-body stream frame start end)
        (loop for i from start below end do (vector-push-extend (aref frame i) expected))))
    (let ((body (http2/core:get-body stream)))
      (fiasco:is (= (length expected) (length body)))
      (fiasco:is (equalp (coerce expected 'list) (coerce body 'list)))
      (fiasco:is (typep body '(vector (unsigned-byte 8)))))
    ;; a body that was set as a plain vector is kept and extended
    (let ((s2 (make-instance 'http2/core::body-collecting-mixin
                             :body (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3)))))
      (http2/core::%append-body s2 #(9 4 5 9) 1 3)
      (fiasco:is (equalp '(1 2 3 4 5) (coerce (http2/core:get-body s2) 'list))))))
