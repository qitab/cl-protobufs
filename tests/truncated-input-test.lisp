;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;; Deserializing must never read past the end of the buffer or past the END
;;; given to the deserializer: truncated or oversized fields signal
;;; cl-protobufs:decode-error before any octet beyond the limit is read.

(defpackage #:cl-protobufs.test.truncated-input
  (:use #:cl
        #:clunit)
  (:local-nicknames (#:pb #:cl-protobufs.truncated-input-test)
                    (#:pi #:cl-protobufs.implementation)
                    (#:proto #:cl-protobufs))
  (:export :run))

(in-package #:cl-protobufs.test.truncated-input)

(defsuite truncated-input-suite (cl-protobufs.test:root-suite))

(defun run (&key use-debugger)
  "Run all tests in the test suite.
Parameters
  USE-DEBUGGER: On assert failure bring up the debugger."
  (clunit:run-suite 'truncated-input-suite :use-debugger use-debugger
                                           :signal-condition-on-fail t))

;; DESERIALIZE-FROM-BYTES uses these generated deserializers; DECODE-SLOW
;; below uses the message-descriptor driven one.  Both are tested.
(pi::make-deserializer pb:inner)
(pi::make-deserializer pb:outer.grp)
(pi::make-deserializer pb:outer)

(defun octets (&rest octets)
  (make-array (length octets) :element-type '(unsigned-byte 8)
                              :initial-contents octets))

(defun decode-fast (type buffer &optional (start 0) (end (length buffer)))
  (proto:deserialize-from-bytes type buffer start end))

(defun decode-slow (type buffer &optional (start 0) (end (length buffer)))
  (pi::%deserialize (proto:find-message-descriptor type) buffer start end))

(defmacro assert-decode-error (buffer &optional (start 0) end)
  "Assert that decoding an Outer message from BUFFER between START and END
signals a decode-error, with both the generated and the descriptor-driven
deserializer."
  (let ((buf (gensym "BUFFER")))
    `(let ((,buf ,buffer))
       (assert-condition proto:decode-error
           (decode-fast 'pb:outer ,buf ,start (or ,end (length ,buf))))
       (assert-condition proto:decode-error
           (decode-slow 'pb:outer ,buf ,start (or ,end (length ,buf)))))))

(deftest decode-error-is-protobuf-error (truncated-input-suite)
  (assert-true (subtypep 'proto:decode-error 'proto:protobuf-error)))

(deftest oversized-length-delimited (truncated-input-suite)
  ;; payload (bytes, field 1) claims 200 octets; 3 are present.
  (assert-decode-error (octets 10 200 1 1 2))
  ;; str (string, field 2) claims 5 octets; 2 are present.
  (assert-decode-error (octets 18 5 97 98))
  ;; inner (message, field 3) claims 10 octets; 2 are present.
  (assert-decode-error (octets 26 10 8 1))
  ;; inners (repeated message, field 12) claims 5 octets; 2 are present.
  (assert-decode-error (octets 98 5 8 1))
  ;; str-map (map entry, field 11) claims 20 octets; 3 are present.
  (assert-decode-error (octets 90 20 10 1 97))
  ;; A length that would wrap a 32-bit index.
  (assert-decode-error (octets 10 #xff #xff #xff #xff #x0f 1)))

(deftest length-delimited-past-end (truncated-input-suite)
  ;; The field fits in the buffer but not below END.
  (let ((buffer (octets 10 3 1 1 2 10 3 7 7 7)))
    (assert-decode-error buffer 0 4)
    (assert-equalp (octets 1 1 2) (pb:payload (decode-fast 'pb:outer buffer 0 5)))
    (assert-equalp (octets 1 1 2) (pb:payload (decode-slow 'pb:outer buffer 0 5)))))

(deftest truncated-varint (truncated-input-suite)
  ;; varint-value (int64, field 5): continuation bits run off the end.
  (assert-decode-error (octets 40 #x80 #x80))
  (assert-decode-error (octets 40))
  ;; Truncated by END, not by the buffer.
  (assert-decode-error (octets 40 #x80 #x01) 0 2)
  ;; A truncated tag.
  (assert-decode-error (octets #x80))
  ;; A truncated length prefix.
  (assert-decode-error (octets 10 #x80)))

(deftest truncated-fixed (truncated-input-suite)
  ;; f64 (fixed64, field 4) has 3 of its 8 octets.
  (assert-decode-error (octets 33 1 2 3))
  ;; dbl (double, field 8) has 4 of its 8 octets.
  (assert-decode-error (octets 65 0 0 0 0))
  ;; All 8 octets are in the buffer but END cuts them off.
  (assert-decode-error (octets 33 1 2 3 4 5 6 7 8) 0 8))

(deftest nested-message-past-parent (truncated-input-suite)
  ;; inner is 3 octets long, but its inner-str claims 5 octets: the octets
  ;; are in the buffer but past the end of the inner message.
  (assert-decode-error (octets 26 3 18 5 97 98 99 100 101))
  ;; inner is 1 octet long: the tag of inner-int fits, its value does not.
  (assert-decode-error (octets 26 1 8 1))
  ;; The inner message itself runs past the END of the outer one.
  (assert-decode-error (octets 26 2 8 1 7 7) 0 3))

(deftest packed-past-end (truncated-input-suite)
  ;; packed-ints (field 6) claims 10 octets; 3 are present.
  (assert-decode-error (octets 50 10 1 2 3))
  ;; The packed run is 1 octet long but its varint continues past it.
  (assert-decode-error (octets 50 1 #x80 #x01))
  ;; packed-fixed (field 7) is 3 octets long: one fixed32 does not fit.
  (assert-decode-error (octets 58 3 1 2 3 4))
  ;; colors (packed enum, field 13) claims 4 octets; 1 is present.
  (assert-decode-error (octets 106 4 1))
  ;; The packed run fits the buffer but not END.
  (assert-decode-error (octets 50 3 1 2 3) 0 4))

(deftest group-past-end (truncated-input-suite)
  ;; grp (group, field 9) without its end-group tag.
  (assert-decode-error (octets 75 80 1))
  ;; The end-group tag is in the buffer but past END.
  (assert-decode-error (octets 75 80 1 76) 0 3))

(deftest unknown-field-past-end (truncated-input-suite)
  ;; Field 15 is unknown to Outer and is skipped.
  ;; Length-delimited: claims 50 octets; 2 are present.
  (assert-decode-error (octets 122 50 1 2))
  ;; Varint: continuation bit set on the last octet.
  (assert-decode-error (octets 120 #x80))
  ;; Fixed64: 2 of its 8 octets.
  (assert-decode-error (octets 121 1 2))
  ;; Fixed32: 2 of its 4 octets.
  (assert-decode-error (octets 125 1 2))
  ;; Group: no end-group tag before the end.
  (assert-decode-error (octets 123 8 1))
  ;; Fits the buffer but not END.
  (assert-decode-error (octets 122 2 1 2) 0 3))

(deftest start-end-sub-range (truncated-input-suite)
  (let* ((msg (pb:make-outer :payload (octets 1 2 3)
                             :str "hello"
                             :inner (pb:make-inner :inner-int 7 :inner-str "in")
                             :f64 12345
                             :varint-value -1
                             :packed-ints '(1 300 70000)
                             :packed-fixed '(1 2)
                             :dbl 1.5d0
                             :inners (list (pb:make-inner :inner-int 1))
                             :colors '(:green :red)))
         (bytes (proto:serialize-to-bytes msg))
         (len (length bytes))
         ;; Garbage before START and after END: an oversized bytes field.
         (buffer (concatenate '(simple-array (unsigned-byte 8) (*))
                              (octets 10 200 1)
                              bytes
                              (octets 10 200 1 2 3))))
    (dolist (decode (list #'decode-fast #'decode-slow))
      (multiple-value-bind (decoded index)
          (funcall decode 'pb:outer buffer 3 (+ 3 len))
        (assert-eql (+ 3 len) index)
        (assert-true (proto:proto-equal msg decoded))
        (assert-equalp (octets 1 2 3) (pb:payload decoded))
        (assert-equal "hello" (pb:str decoded))
        (assert-equal '(1 300 70000) (pb:packed-ints decoded))))))

(deftest invalid-range (truncated-input-suite)
  (let ((buffer (octets 8 1)))
    (assert-condition proto:protobuf-error
        (proto:deserialize-from-bytes 'pb:outer buffer 0 5))
    (assert-condition proto:protobuf-error
        (proto:deserialize-from-bytes 'pb:outer buffer 2 1))))

(deftest wire-level-limits (truncated-input-suite)
  (let ((buffer (octets #x80 #x80 #x01 1 2 3 4 5 6 7 8)))
    ;; The varint ends at index 3: fine with limit 3, an error below.
    (assert-equal '(16384 3) (multiple-value-list (pi::decode-uint64 buffer 0 3)))
    (assert-condition proto:decode-error (pi::decode-uint64 buffer 0 2))
    (assert-condition proto:decode-error (pi::decode-uint32 buffer 0 1))
    (assert-condition proto:decode-error (pi::decode-fixed64 buffer 3 10))
    (assert-condition proto:decode-error (pi::decode-fixed32 buffer 8 11))
    (assert-condition proto:decode-error (pi::decode-double buffer 4 11))
    ;; The default limit is the length of the buffer.
    (assert-condition proto:decode-error (pi::decode-fixed64 buffer 4))
    (assert-condition proto:decode-error (pi::skip-element buffer 4 1))))
