;;; Copyright 2020 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

(defpackage #:cl-protobufs.test.map
  (:use #:cl
        #:clunit
        #:cl-protobufs.map-test
        #:cl-protobufs)
  (:local-nicknames (#:pi #:cl-protobufs.implementation))
  (:export :run))

(in-package #:cl-protobufs.test.map)

(defsuite map-suite (cl-protobufs.test:root-suite))

(defun run (&key use-debugger)
  "Run all tests in the test suite.
 Parameters
  USE-DEBUGGER: On assert failure bring up the debugger."
  (clunit:run-suite 'map-suite :use-debugger use-debugger
                               :signal-condition-on-fail t))

;; Copied from tests/serialization-tests.lisp
(defun clear-serialization-functions ()
  "Clear the optimized serialization functions."
  (dolist (msg '(map-proto val-message map-message
                 map-enum nested-map map-all map-all.inner-msg map-uint64))
    #-sbcl
    (setf (get `,msg :serialize) nil
          (get `,msg :deserialize) nil)
    #+sbcl (fmakunbound (list :protobuf :serialize msg))
    #+sbcl (fmakunbound (list :protobuf :deserialize msg))))

(defun create-serialization-functions ()
  "Create the optimized serialization functions."
  (dolist (msg '(map-proto val-message map-message
                 map-enum nested-map map-all map-all.inner-msg map-uint64))
    (let ((message (find-message-descriptor msg :error-p t)))
      (eval (pi::generate-deserializer message))
      (eval (pi::generate-serializer message)))))

;; Tests that accessor functions are working: setf, gethash, remhash, has.
(deftest accessor-check (map-suite)
  (let ((m (make-map-proto)))
    (assert-false (map-proto.has-map-field m))
    (setf (map-proto.map-field-gethash 1 m) "string")
    (assert-equal (values "string" t)
        (map-proto.map-field-gethash 1 m))
    (clear m)
    (assert-false (map-proto.has-map-field m))
    ;; Ensure that clear made a new empty hash-table.
    (assert-equal (values "" nil)
        (map-proto.map-field-gethash 1 m))
    (setf (map-proto.map-field-gethash 1 m) "string")
    (map-proto.map-field-remhash 1 m)
    ;; Ensure that removing a key works.
    (assert-equal (values "" nil)
        (map-proto.map-field-gethash 1 m))
    ;; Ensure that if removing a key causes the hash-table to be empty,
    ;; then the is-set vector is properly updated.
    (assert-false (has-field m 'map-field))

    (let ((my-hash-table (make-hash-table)))
      (setf (map-proto.map-field m) my-hash-table)
      (assert-false (has-field m 'map-field))

      (setf (gethash 1 my-hash-table) "string")
      (assert-true (has-field m 'map-field))
      (assert-equal (values "string" t)
          (map-proto.map-field-gethash 1 m))
      (clrhash my-hash-table)
      (assert-false (has-field m 'map-field)))))

(deftest descriptor-accessor-check (map-suite)
  (let* ((map-desc (find-map-descriptor 'cl-protobufs.map-test:map-test.map-proto.map-field)))
    (assert-true map-desc)
    (assert-equal 'int32 (proto-key-type map-desc))
    (assert-equal 'string (proto-value-type map-desc))
    (assert-equal :scalar (proto-value-kind map-desc))

    ;; Check that the deprecated map-* APIs work too.
    (assert-equal 'int32 (map-key-type map-desc))
    (assert-equal 'string (map-value-type map-desc))
    (assert-equal :scalar (map-value-kind map-desc))))

;; The same as accessor-check above, except this uses the defmethods.
(deftest method-check (map-suite)
  (let ((m (make-map-proto)))
    (assert-false (has-field m 'map-field))
    (setf (map-field-gethash 1 m) "string")
    (assert-equal (values "string" t) (map-field-gethash 1 m))
    (clear m)
    (assert-equal (values "" nil) (map-field-gethash 1 m))
    (setf (map-field-gethash 1 m) "string")
    (map-field-remhash 1 m)
    (assert-equal (values ""  nil) (map-field-gethash 1 m))
    (assert-false (has-field m 'map-field))))

;; Verify that the map returns the correct default value when unset.
(deftest default-check (map-suite)
  (let ((test (make-map-all)))
    (assert-eq (values 0 nil) (map-all.intmap-gethash 0 test))
    (assert-equal (values "" nil) (map-all.stringmap-gethash 0 test))
    (assert-eq (values nil nil) (map-all.msgmap-gethash 0 test))
    (assert-eql (values :one nil) (map-all.enummap-gethash 0 test))))

;; Verify that the lisp hash-table properly handles string keys
(deftest string-key-check (map-suite)
  (let ((msg (make-map-enum)))
    (setf (map-enum.map-field-gethash "two" msg) :two)
    (assert-eql (values :two t)
        (map-enum.map-field-gethash "two" msg))
    ;; Verify that this works after clearing the hash table, too.
    (map-enum.clear-map-field msg)
    (setf (map-enum.map-field-gethash "two" msg) :two)
    (assert-eql (values :two t)
        (map-enum.map-field-gethash "two" msg))
    (map-enum.clear-map-field msg)
    (setf (map-enum.map-field-gethash "Two" msg) :two)
    (setf (map-enum.map-field-gethash "two" msg) :one)
    ;; Verify that the map is case-sensitive.
    (assert-eql (values :two t)
        (map-enum.map-field-gethash "Two" msg))
    (assert-eql (values :one t)
        (map-enum.map-field-gethash "two" msg))
    ;; Verify that this works after serializing/deserializing
    (loop :for optimized :in '(nil t)
          :do
       (when optimized
         (create-serialization-functions))
       (let* ((bytes (serialize-to-bytes msg 'map-enum))
              (msg-roundtrip (deserialize-from-bytes 'map-enum bytes)))
         (assert-eql (values :two t)
             (map-enum.map-field-gethash "Two" msg-roundtrip))
         (assert-eql (values :one t)
             (map-enum.map-field-gethash "two" msg-roundtrip)))))
  (clear-serialization-functions))

;; Verify that generic (de)serialization works.
(deftest serialization-test (map-suite)
  (let* ((test1 (make-map-proto :strval "test" :intval 1))
         (submsg1 (make-val-message :strval "one"))
         (submsg2 (make-val-message :strval "two"))
         (test2 (make-map-message))
         (test3 (make-map-enum))
         (test4 (make-nested-map :strval "test" :subfield test1)))
    (setf (map-proto.map-field-gethash 1 test1) "one")
    (setf (map-proto.map-field-gethash 2 test1) "two")
    (setf (map-message.map-field-gethash 1 test2) submsg1)
    (setf (map-message.map-field-gethash 2 test2) submsg2)
    (setf (map-enum.map-field-gethash "one" test3)  :one)
    (setf (map-enum.map-field-gethash "two" test3)  :two)
    (let* ((t1ser (serialize-to-bytes test1 'map-proto))
           (t2ser (serialize-to-bytes test2 'map-message))
           (t3ser (serialize-to-bytes test3 'map-enum))
           (t4ser (serialize-to-bytes test4 'nested-map))
           (t1res (deserialize-from-bytes 'map-proto t1ser))
           (t2res (deserialize-from-bytes 'map-message t2ser))
           (t3res (deserialize-from-bytes 'map-enum t3ser))
           (t4res (deserialize-from-bytes 'nested-map t4ser)))
      (assert-true (has-field t1res 'map-field))
      (assert-true (has-field t2res 'map-field))
      (assert-true (has-field t3res 'map-field))
      (assert-true (has-field (nested-map.subfield t4res) 'map-field))
      (assert-true (proto-equal test1 t1res))
      (assert-true (proto-equal test2 t2res))
      (assert-true (proto-equal test3 t3res))
      (assert-true (proto-equal test4 t4res)))))

;; Verify that optimized (de)serialization works.
(deftest optimized-serialization-test (map-suite)
  (create-serialization-functions)
  (let* ((test1 (make-map-proto :strval "test" :intval 1))
         (submsg1 (make-val-message :strval "one"))
         (submsg2 (make-val-message :strval "two"))
         (test2 (make-map-message))
         (test3 (make-map-enum))
         (test4 (make-nested-map :strval "test" :subfield test1)))
    (setf (map-proto.map-field-gethash 1 test1) "one")
    (setf (map-proto.map-field-gethash 2 test1) "two")
    (setf (map-message.map-field-gethash 1 test2) submsg1)
    (setf (map-message.map-field-gethash 2 test2) submsg2)
    (setf (map-enum.map-field-gethash "one" test3)  :one)
    (setf (map-enum.map-field-gethash "two" test3)  :two)
    (let* ((t1ser (serialize-to-bytes test1 'map-proto))
           (t2ser (serialize-to-bytes test2 'map-message))
           (t3ser (serialize-to-bytes test3 'map-enum))
           (t4ser (serialize-to-bytes test4 'nested-map))
           (t1res (deserialize-from-bytes 'map-proto t1ser))
           (t2res (deserialize-from-bytes 'map-message t2ser))
           (t3res (deserialize-from-bytes 'map-enum t3ser))
           (t4res (deserialize-from-bytes 'nested-map t4ser)))
      (assert-true (has-field t1res 'map-field))
      (assert-true (has-field t2res 'map-field))
      (assert-true (has-field t3res 'map-field))
      (assert-true (has-field (nested-map.subfield t4res) 'map-field))
      (assert-true (proto-equal test1 t1res))
      (assert-true (proto-equal test2 t2res))
      (assert-true (proto-equal test3 t3res))
      (assert-true (proto-equal test4 t4res)))
    (clear-serialization-functions)))

(deftest optimized-deserialization-missing-value-test (map-suite)
  (create-serialization-functions)
  (unwind-protect
       (let* ((bytes (make-array 16 :element-type '(unsigned-byte 8)
                                    :initial-contents '(#x0a #x02 #x08 #x07
                                                        #x12 #x02 #x08 #x08
                                                        #x1a #x02 #x08 #x09
                                                        #x22 #x02 #x08 #x0a)))
              (res (deserialize-from-bytes 'map-all bytes)))
         (assert-eq (values 0 t) (map-all.intmap-gethash 7 res))
         (assert-equal (values "" t) (map-all.stringmap-gethash 8 res))
         (assert-eq (values nil t) (map-all.msgmap-gethash 9 res))
         (assert-eql (values :one t) (map-all.enummap-gethash 10 res)))
    (clear-serialization-functions)))

(deftest text-format-test (map-suite)
  (let* ((test1 (make-map-proto :strval "test" :intval 1))
         (submsg1 (make-val-message :strval "one"))
         (submsg2 (make-val-message :strval "two"))
         (test2 (make-map-message :before 1 :after 1))
         (test3 (make-map-enum :before 1 :after 2))
         (test4 (make-nested-map :strval "test" :subfield test1 :after 2)))

    (flet ((round-trip (message)
             (let ((text (with-output-to-string (s)
                           (print-text-format message :stream s))))
               (with-input-from-string (s text)
                 (parse-text-format (type-of message) :stream s)))))

      (setf (map-proto.map-field-gethash 1 test1) "one")
      (setf (map-proto.map-field-gethash 2 test1) "two")
      (setf (map-message.map-field-gethash 1 test2) submsg1)
      (setf (map-message.map-field-gethash 2 test2) submsg2)
      (setf (map-enum.map-field-gethash "one" test3)  :one)
      (setf (map-enum.map-field-gethash "two" test3)  :two)

      (assert-true (proto-equal test1 (round-trip test1)))
      (assert-true (proto-equal test2 (round-trip test2)))
      (assert-true (proto-equal test3 (round-trip test3)))
      (assert-true (proto-equal test4 (round-trip test4))))))

(deftest map-entry-overshoot-test (map-suite)
  ;; The entry is 4 octets long but its value (#x2a) lies past the end of
  ;; the entry. Python protobuf rejects this as corrupt; so do we.
  (let ((bytes (make-array 7 :element-type '(unsigned-byte 8)
                             :initial-contents '(#x0a #x04 #x08 #x80 #x01 #x10 #x2a))))
    (unwind-protect
         (progn
           (clear-serialization-functions)
           (assert-condition cl-protobufs:decode-error
                             (deserialize-from-bytes 'map-all bytes))
           (create-serialization-functions)
           (assert-condition cl-protobufs:decode-error
                             (deserialize-from-bytes 'map-all bytes)))
      (clear-serialization-functions))))

;; Verify that integer maps use EQL so bignum keys (e.g. uint64 on 64-bit Lisps,
;; uint32 > 2^31-1 on 32-bit-fixnum Lisps like ABCL) work across lookups and roundtrips.
(deftest bignum-key-check (map-suite)
  (let* ((k1 #xFFFFFFFFFFFFFFFF)
         (k2 #x7FFFFFFFFFFFFFFF)
         (fresh-k1 (parse-integer "18446744073709551615"))
         (fresh-k2 (parse-integer "9223372036854775807"))
         (msg (make-map-uint64)))
    (assert-eql 'eql (hash-table-test (map-uint64.uint64map msg)))
    (setf (map-uint64.uint64map-gethash k1 msg) "max-u64"
          (map-uint64.uint64map-gethash k2 msg) "max-i64")
    (assert-equal (values "max-u64" t) (map-uint64.uint64map-gethash fresh-k1 msg))
    (assert-equal (values "max-i64" t) (map-uint64.uint64map-gethash fresh-k2 msg))
    (unwind-protect
         (dolist (optimized '(nil t))
           (if optimized
               (create-serialization-functions)
               (clear-serialization-functions))
           (let* ((bytes (serialize-to-bytes msg 'map-uint64))
                  (roundtrip (deserialize-from-bytes 'map-uint64 bytes)))
             (assert-eql 'eql (hash-table-test (map-uint64.uint64map roundtrip)))
             (assert-true (proto-equal msg roundtrip))
             (assert-equal (values "max-u64" t) (map-uint64.uint64map-gethash fresh-k1 roundtrip))
             (assert-equal (values "max-i64" t) (map-uint64.uint64map-gethash fresh-k2 roundtrip))))
      (clear-serialization-functions))
    (let* ((text (with-output-to-string (s) (print-text-format msg :stream s)))
           (roundtrip (with-input-from-string (s text)
                        (parse-text-format 'map-uint64 :stream s))))
      (assert-true (proto-equal msg roundtrip))
      (assert-equal (values "max-u64" t) (map-uint64.uint64map-gethash fresh-k1 roundtrip)))
    (map-uint64.uint64map-remhash fresh-k1 msg)
    (assert-equal (values "" nil) (map-uint64.uint64map-gethash k1 msg))))
