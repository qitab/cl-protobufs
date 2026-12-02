;;; Copyright 2012-2020 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

(defpackage #:cl-protobufs.test.deserialize
  (:use #:cl
        #:clunit)
  (:local-nicknames (#:pb #:cl-protobufs.serialization-test)
                    (#:pi #:cl-protobufs.implementation)
                    (#:proto #:cl-protobufs))
  (:export :run))

(in-package #:cl-protobufs.test.deserialize)


(defsuite deserialize-suite (cl-protobufs.test:root-suite))


(defun run (&key use-debugger)
  "Run all tests in the test suite.
Parameters
  USE-DEBUGGER: On assert failure bring up the debugger."
  (clunit:run-suite 'deserialize-suite :use-debugger use-debugger
                                       :signal-condition-on-fail t))


(deftest test-make-message-with-bytes (deserialize-suite)
  (let* ((msg (pb:make-inner :i 100))
         (msg-bytes (proto:serialize-to-bytes msg)))
    ;; make a new msg using msg's proto serialization bytes
    (let* ((msg-clone (proto:make-message-with-bytes 'pb:inner msg-bytes)))
      (assert-false (pb:inner.has-i msg-clone))
      (assert-equalp msg-bytes (proto:serialize-to-bytes msg-clone))
      ;; modify msg-clone
      (setf (pb:i msg-clone) 1000)
      ;; re-serialize msg-clone; it should still remember the bytes we gave it
      (assert-equalp msg-bytes (proto:serialize-to-bytes msg-clone))
      ;; sanity check: the bytes should not be equal if we actually serialize a message with
      ;; different content
      (let* ((new-msg-bytes (pb:make-inner :i 1000)))
        (assert-true (not (equal msg-bytes new-msg-bytes)))))))

(deftest bytes-in-embedded-obj (deserialize-suite)
  (let* ((msg (pb:make-inner :i 100))
         (msg-bytes (proto:serialize-to-bytes msg))
         (msg-clone (proto:make-message-with-bytes 'pb:inner msg-bytes))
         (outer-with-native (pb:make-outer :simple msg))
         (outer-with-clone (pb:make-outer :simple msg-clone))
         (outer-with-native-bytes (proto:serialize-to-bytes outer-with-native))
         (outer-with-clone-bytes (proto:serialize-to-bytes outer-with-clone)))
    (assert-equalp outer-with-native-bytes outer-with-clone-bytes outer-with-native-bytes)))

(pi:define-message skipped-bytes-v1 ()
  (id :index 1 :type proto:int32 :kind :scalar
      :label (:optional) :field-presence :explicit
      :json-name "id")
  (tags :index 2 :type cl:string :kind :scalar
        :label (:repeated :list) :field-presence :implicit
        :json-name "tags")
  (label :index 5 :type cl:string :kind :scalar
         :label (:optional) :field-presence :explicit
         :json-name "label"))

(pi:define-message skipped-bytes-v2 ()
  (id :index 1 :type proto:int32 :kind :scalar
      :label (:optional) :field-presence :explicit
      :json-name "id")
  (tags :index 2 :type cl:string :kind :scalar
        :label (:repeated :list) :field-presence :implicit
        :json-name "tags")
  (extra-varint :index 3 :type proto:int32 :kind :scalar
                :label (:optional) :field-presence :explicit
                :json-name "extraVarint")
  (extra-payload :index 4 :type cl:string :kind :scalar
                 :label (:optional) :field-presence :explicit
                 :json-name "extraPayload")
  (label :index 5 :type cl:string :kind :scalar
         :label (:optional) :field-presence :explicit
         :json-name "label")
  (trailing-unknown :index 6 :type proto:int32 :kind :scalar
                    :label (:optional) :field-presence :explicit
                    :json-name "trailingUnknown"))

(pi:make-serializer skipped-bytes-v1)
(pi:make-deserializer skipped-bytes-v1)

(deftest test-compiled-deserializer-skipped-bytes-after-known-fields (deserialize-suite)
  (let* ((known-only (make-skipped-bytes-v2 :id 42 :tags '("alpha" "beta") :label "tail"))
         (known-only-bytes (proto:serialize-to-bytes known-only 'skipped-bytes-v2))
         (full-v2 (make-skipped-bytes-v2 :id 42
                                         :tags '("alpha" "beta")
                                         :extra-varint 999
                                         :extra-payload "middle-unknown"
                                         :label "tail"
                                         :trailing-unknown 7777))
         (v2-bytes (proto:serialize-to-bytes full-v2 'skipped-bytes-v2))
         (expected-skipped-len (- (length v2-bytes) (length known-only-bytes))))
    (flet ((verify-round-trip ()
             (let* ((v1 (proto:deserialize-from-bytes 'skipped-bytes-v1 v2-bytes))
                    (skipped (pi::message-%%skipped-bytes v1)))
               (assert-eql 42 (skipped-bytes-v1.id v1))
               (assert-equal '("alpha" "beta") (skipped-bytes-v1.tags v1))
               (assert-equal "tail" (skipped-bytes-v1.label v1))
               (assert-true skipped)
               ;; %%skipped-bytes must contain ONLY the unrecognized fields (3, 4, 6),
               ;; never duplicating preceding known fields (1, 2, 5).
               (assert-eql expected-skipped-len (length skipped))
               (let* ((reserialized (proto:serialize-to-bytes v1 'skipped-bytes-v1))
                      (round-tripped (proto:deserialize-from-bytes 'skipped-bytes-v2 reserialized)))
                 (assert-eql (length v2-bytes) (length reserialized))
                 (assert-eql 42 (skipped-bytes-v2.id round-tripped))
                 (assert-equal '("alpha" "beta") (skipped-bytes-v2.tags round-tripped))
                 (assert-eql 999 (skipped-bytes-v2.extra-varint round-tripped))
                 (assert-equal "middle-unknown" (skipped-bytes-v2.extra-payload round-tripped))
                 (assert-equal "tail" (skipped-bytes-v2.label round-tripped))
                 (assert-eql 7777 (skipped-bytes-v2.trailing-unknown round-tripped))))))
      ;; 1. Default compiled deserializer (direct-struct-p = T)
      (verify-round-trip)
      ;; 2. Constructor-keyword compiled deserializer (direct-struct-p = NIL)
      (unwind-protect
           (progn
             (eval (pi::generate-deserializer
                    (proto:find-message-descriptor 'skipped-bytes-v1)
                    :direct-struct-p nil))
             (verify-round-trip))
        (eval '(pi:make-deserializer skipped-bytes-v1))))))

(deftest test-oversized-length-allocation-error (deserialize-suite)
  (let ((unknown-field-poc
          (make-array 7 :element-type '(unsigned-byte 8)
                        :initial-contents '(#xA2 #x06 #xFF #xFF #xFF #xFF #x07)))
        (oversized-string
          (make-array 6 :element-type '(unsigned-byte 8)
                        :initial-contents '(#x2A #xFF #xFF #xFF #xFF #x07))))
    ;; 1. Optimized (compiled) deserializer for skipped-bytes-v1
    (assert-condition proto:protobuf-error
        (proto:deserialize-from-bytes 'skipped-bytes-v1 unknown-field-poc))
    (assert-condition proto:protobuf-error
        (proto:deserialize-from-bytes 'skipped-bytes-v1 oversized-string))
    ;; 2. Reflective deserializer for skipped-bytes-v1
    (unwind-protect
         (progn
           #-sbcl (setf (get 'skipped-bytes-v1 :deserialize) nil)
           #+sbcl (fmakunbound '(:protobuf :deserialize skipped-bytes-v1))
           (assert-condition proto:protobuf-error
               (proto:deserialize-from-bytes 'skipped-bytes-v1 unknown-field-poc))
           (assert-condition proto:protobuf-error
               (proto:deserialize-from-bytes 'skipped-bytes-v1 oversized-string)))
      (eval '(pi:make-deserializer skipped-bytes-v1)))))

(pi:define-enum oversized-test-enum ()
  (:zero :index 0)
  (:one :index 1))

(pi:define-message oversized-test-message ()
  (sub :index 1 :type pb:inner :kind :message
       :label (:optional) :field-presence :explicit
       :json-name "sub")
  (subs :index 2 :type pb:inner :kind :message
        :label (:repeated :list) :field-presence :implicit
        :json-name "subs")
  (packed-ints :index 3 :type proto:int32 :kind :scalar
               :label (:repeated :list) :field-presence :implicit
               :packed t :json-name "packedInts")
  (packed-enums :index 4 :type oversized-test-enum :kind :enum
                :label (:repeated :list) :field-presence :implicit
                :packed t :json-name "packedEnums"))

(deftest test-oversized-submessage-and-packed-length-error (deserialize-suite)
  (let ((payloads
          (loop for tag in '(#x0A #x12 #x1A #x22)
                collect (make-array 5 :element-type '(unsigned-byte 8)
                                      :initial-contents (list tag #xFF #xFF #xFF #x7F)))))
    (unwind-protect
         (dolist (optimized '(nil t))
           (when optimized
             (eval '(pi:make-deserializer pb:inner))
             (eval '(pi:make-deserializer oversized-test-message)))
           (dolist (payload payloads)
             (assert-condition proto:protobuf-error
                 (proto:deserialize-from-bytes 'oversized-test-message payload))))
      #-sbcl (setf (get 'pb:inner :deserialize) nil
                   (get 'oversized-test-message :deserialize) nil)
      #+sbcl (progn
               (fmakunbound '(:protobuf :deserialize pb:inner))
               (fmakunbound '(:protobuf :deserialize oversized-test-message))))))

(deftest test-malformed-skipped-varint-error (deserialize-suite)
  (flet ((make-bytes (&rest octets)
           (make-array (length octets)
                       :element-type '(unsigned-byte 8)
                       :initial-contents octets)))
    (let ((truncated-after-tag (make-bytes #x18))
          (truncated-varint (make-bytes #x18 #x80))
          (overlong-varint
            (make-bytes #x18 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x01))
          (valid-10-byte-varint
            (make-bytes #x18 #xff #xff #xff #xff #xff #xff #xff #xff #xff #x01))
          ;; pb:outer field 2 (simple, pb:inner) with length 2 ending in truncated
          ;; unknown varint (#x18 #x80), followed by parent field 3 (#x18 #x2a).
          (truncated-submessage-varint
            (make-bytes #x12 #x02 #x18 #x80 #x18 #x2a)))
      (flet ((verify-skipped-v1 ()
               (assert-condition proto:protobuf-error
                   (proto:deserialize-from-bytes 'skipped-bytes-v1 truncated-after-tag))
               (assert-condition proto:protobuf-error
                   (proto:deserialize-from-bytes 'skipped-bytes-v1 truncated-varint))
               (assert-condition proto:protobuf-error
                   (proto:deserialize-from-bytes 'skipped-bytes-v1 overlong-varint))
               (let* ((msg (proto:deserialize-from-bytes 'skipped-bytes-v1 valid-10-byte-varint))
                      (skipped (pi::message-%%skipped-bytes msg)))
                 (assert-equalp valid-10-byte-varint skipped)))
             (verify-nested-limit ()
               (assert-condition proto:protobuf-error
                   (proto:deserialize-from-bytes 'pb:outer truncated-submessage-varint))))
        ;; 1. Compiled (direct-struct-p = T), compiled (direct-struct-p = NIL),
        ;;    and reflective deserializers for skipped-bytes-v1.
        (unwind-protect
             (progn
               (verify-skipped-v1)
               (eval (pi::generate-deserializer
                      (proto:find-message-descriptor 'skipped-bytes-v1)
                      :direct-struct-p nil))
               (verify-skipped-v1)
               #-sbcl (setf (get 'skipped-bytes-v1 :deserialize) nil)
               #+sbcl (fmakunbound '(:protobuf :deserialize skipped-bytes-v1))
               (verify-skipped-v1))
          (eval '(pi:make-deserializer skipped-bytes-v1)))
        ;; 2. Reflective, compiled (direct-struct-p = T), and compiled
        ;;    (direct-struct-p = NIL) deserializers for nested pb:outer / pb:inner.
        (unwind-protect
             (progn
               (verify-nested-limit)
               (eval '(pi:make-deserializer pb:inner))
               (eval '(pi:make-deserializer pb:outer))
               (verify-nested-limit)
               (eval (pi::generate-deserializer
                      (proto:find-message-descriptor 'pb:inner)
                      :direct-struct-p nil))
               (eval (pi::generate-deserializer
                      (proto:find-message-descriptor 'pb:outer)
                      :direct-struct-p nil))
               (verify-nested-limit))
          #-sbcl (setf (get 'pb:inner :deserialize) nil
                       (get 'pb:outer :deserialize) nil)
          #+sbcl (progn
                   (fmakunbound '(:protobuf :deserialize pb:inner))
                   (fmakunbound '(:protobuf :deserialize pb:outer))))))))

(pi:define-message depth-test-node ()
  (val :index 1 :type proto:int32 :kind :scalar
       :label (:optional) :field-presence :explicit
       :json-name "val")
  (child :index 2 :type depth-test-node :kind :message
         :label (:optional) :field-presence :explicit
         :json-name "child")
  (children :index 3 :type depth-test-node :kind :message
            :label (:repeated :list) :field-presence :implicit
            :json-name "children")
  (pi:define-map node-map
     :key-type cl:string
     :value-type depth-test-node
     :json-name "nodeMap"
     :value-kind :message
     :index 4
     :field-presence :explicit)
  (grp :index 5 :type depth-test-node :kind :group
       :label (:optional) :field-presence :explicit
       :json-name "grp"))

(deftest test-recursion-depth-limit (deserialize-suite)
  (labels ((concat-bytes (&rest chunks)
             (let* ((total (reduce #'+ chunks :key #'length))
                    (out (make-array total :element-type '(unsigned-byte 8)))
                    (pos 0))
               (dolist (chunk chunks out)
                 (replace out chunk :start1 pos)
                 (incf pos (length chunk)))))
           (encode-varint-bytes (n)
             (let ((bytes ()))
               (loop do (let ((low (logand n #x7f)))
                          (setf n (ash n -7))
                          (push (if (plusp n) (logior low #x80) low) bytes))
                     while (plusp n))
               (make-array (length bytes)
                           :element-type '(unsigned-byte 8)
                           :initial-contents (nreverse bytes))))
           (make-bytes (&rest octets)
             (make-array (length octets)
                         :element-type '(unsigned-byte 8)
                         :initial-contents octets))
           (wrap-length-delimited (tag-byte payload)
             (concat-bytes (make-bytes tag-byte)
                           (encode-varint-bytes (length payload))
                           payload))
           (make-nested-singular (depth)
             (let ((bytes (make-bytes #x08 #x2A)))
               (dotimes (i depth bytes)
                 (setf bytes (wrap-length-delimited #x12 bytes)))))
           (make-nested-repeated (depth)
             (let ((bytes (make-bytes #x08 #x2A)))
               (dotimes (i depth bytes)
                 (setf bytes (wrap-length-delimited #x1A bytes)))))
           (make-nested-map (depth)
             ;; Field 4 (#x22) map entry: key field 1 ("k" = #x0A #x01 #x6B),
             ;; value field 2 (#x12 <len> <payload>).
             (let ((bytes (make-bytes #x08 #x2A)))
               (dotimes (i depth bytes)
                 (let ((entry (concat-bytes (make-bytes #x0A #x01 #x6B)
                                            (wrap-length-delimited #x12 bytes))))
                   (setf bytes (wrap-length-delimited #x22 entry))))))
           (make-nested-known-group (depth)
             ;; Field 5 group: start tag #x2B, end tag #x2C.
             (let ((bytes (make-bytes #x08 #x2A)))
               (dotimes (i depth bytes)
                 (setf bytes (concat-bytes (make-bytes #x2B) bytes (make-bytes #x2C))))))
           (make-nested-unknown-group (depth)
             ;; Unknown field 100 group: start tag #xA3 #x06, end tag #xA4 #x06.
             (let ((bytes (make-bytes #x08 #x2A)))
               (dotimes (i depth bytes)
                 (setf bytes (concat-bytes (make-bytes #xA3 #x06) bytes (make-bytes #xA4 #x06))))))
           (make-combined-msg-and-skipped-group (msg-depth group-depth)
             (let ((bytes (make-nested-unknown-group group-depth)))
               (dotimes (i msg-depth bytes)
                 (setf bytes (wrap-length-delimited #x12 bytes)))))
           (make-wide-siblings (count)
             (let* ((leaf (wrap-length-delimited #x1A (make-bytes #x08 #x01)))
                    (out (make-array (* count (length leaf))
                                     :element-type '(unsigned-byte 8))))
               (dotimes (i count out)
                 (replace out leaf :start1 (* i (length leaf))))))
           (make-unclosed-group-poc (count)
             (let ((buf (make-array (* 2 count) :element-type '(unsigned-byte 8))))
               (dotimes (i count buf)
                 (setf (aref buf (* 2 i)) #xA3
                       (aref buf (1+ (* 2 i))) #x06)))))
    (let ((poc-bytes (make-unclosed-group-poc 30000))
          (wide-default (make-wide-siblings 150))
          (singular-at-100 (make-nested-singular 100))
          (singular-at-101 (make-nested-singular 101))
          (unknown-grp-at-100 (make-nested-unknown-group 100))
          (unknown-grp-at-101 (make-nested-unknown-group 101)))
      (flet ((verify-current-deserializer ()
               ;; Default limit (100): exact limit succeeds, limit + 1 fails.
               (assert-true (proto:deserialize-from-bytes 'depth-test-node singular-at-100))
               (assert-condition proto:protobuf-error
                   (proto:deserialize-from-bytes 'depth-test-node singular-at-101))
               (assert-true (proto:deserialize-from-bytes 'depth-test-node unknown-grp-at-100))
               (assert-condition proto:protobuf-error
                   (proto:deserialize-from-bytes 'depth-test-node unknown-grp-at-101))
               ;; Large unknown start-group PoC fails cleanly without stack overflow.
               (assert-condition proto:protobuf-error
                   (proto:deserialize-from-bytes 'depth-test-node poc-bytes))
               ;; Sibling breadth (> limit sibling submessages at depth 1) succeeds.
               (let ((wide-msg (proto:deserialize-from-bytes 'depth-test-node wide-default)))
                 (assert-eql 150 (length (depth-test-node.children wide-msg))))
               ;; Every nesting kind at the limit: singular, repeated, map, known group,
               ;; and unknown skipped group.
               (dolist (builder (list #'make-nested-singular
                                      #'make-nested-repeated
                                      #'make-nested-map
                                      #'make-nested-known-group
                                      #'make-nested-unknown-group))
                 (assert-true (proto:deserialize-from-bytes
                               'depth-test-node (funcall builder 100)))
                 (assert-condition proto:protobuf-error
                     (proto:deserialize-from-bytes
                      'depth-test-node (funcall builder 101))))
               ;; Combined depth: 98 nested messages + 2 nested unknown groups = 100 (ok),
               ;; 98 nested messages + 3 nested unknown groups = 101 (error).
               (assert-true (proto:deserialize-from-bytes
                             'depth-test-node
                             (make-combined-msg-and-skipped-group 98 2)))
               (assert-condition proto:protobuf-error
                   (proto:deserialize-from-bytes
                    'depth-test-node
                    (make-combined-msg-and-skipped-group 98 3)))
               ;; Recovery after catching protobuf-error.
               (assert-false pi::*recursion-depth-remaining*)
               (assert-true (proto:deserialize-from-bytes 'depth-test-node singular-at-100))))
        (unwind-protect
             (progn
               ;; 1. Reflective deserializer
               (verify-current-deserializer)
               ;; 2. Compiled deserializer (direct-struct-p = T)
               (eval '(pi:make-deserializer depth-test-node))
               (verify-current-deserializer)
               ;; 3. Compiled deserializer (direct-struct-p = NIL)
               (eval (pi::generate-deserializer
                      (proto:find-message-descriptor 'depth-test-node)
                      :direct-struct-p nil))
               (verify-current-deserializer))
          #-sbcl (setf (get 'depth-test-node :deserialize) nil)
          #+sbcl (fmakunbound '(:protobuf :deserialize depth-test-node)))))))
