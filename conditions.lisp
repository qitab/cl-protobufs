;;; Copyright 2012-2020 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

(in-package #:cl-protobufs.implementation)


(define-condition protobuf-error (simple-error)
  ()
  (:documentation
   "Supertype of all errors explicitly signaled by cl-protobufs.
    As a subtype of simple-error this accepts :format-control and
    :format-argumens init keywords."))

(defun protobuf-error (format-control &rest format-arguments)
  "Signal a protobuf-error using FORMAT-CONTROL and FORMAT-ARGUMENTS to
   construct the error message."
  (error 'protobuf-error
         :format-control format-control
         :format-arguments format-arguments))

(define-condition unknown-type (protobuf-error)
  ()
  (:documentation
   "Indicates that a non-protobuf object was encountered where a protobuf type
    (message,enum, scalar etc.) was expected."))

(define-condition unknown-field-type (unknown-type)
  ()
  (:documentation
   "Indicates that an object that isn't a protocol buffer type was encountered
    while printing, parsing, serializing, or otherwise processing a protocol
    buffer object."))

(define-condition unknown-field (protobuf-error)
  ()
  (:documentation
   "An unknown field was encountered when parsing a text proto."))

(defun unknown-field-type (type field object)
  "Signal an unknown-field-type error for TYPE in relation to FIELD. OBJECT
   is usually the protobuf message being printed or serialized, or the descriptor
   being parsed."
  (error 'unknown-field-type
         :format-control "unknown field type ~S for field ~S in ~S"
         :format-arguments (list type field object)))

;;; Recursion depth limits for deserialization and parsing

(defconstant +max-recursion-depth+ 100
  "Maximum nesting depth permitted when deserializing or parsing protocol
buffer messages, groups, or JSON values.")

(declaim (type (or null fixnum) *recursion-depth-remaining*))
(defvar *recursion-depth-remaining* nil
  "Remaining recursion depth budget during active deserialization or parsing,
or NIL outside a top-level entry point.")

(declaim (notinline recursion-depth-exceeded))
(defun recursion-depth-exceeded ()
  "Signal a protobuf-error when protocol buffer nesting exceeds +max-recursion-depth+."
  (protobuf-error "Maximum recursion depth (~S) exceeded" +max-recursion-depth+))

(defmacro with-top-level-recursion-limit (&body body)
  "Execute BODY with *recursion-depth-remaining* initialized from
+max-recursion-depth+ when NIL, or decremented by 1 on re-entrant calls,
signaling a protobuf-error if the depth budget would be exceeded."
  (with-gensyms (remaining)
    `(let ((,remaining *recursion-depth-remaining*))
       (let ((*recursion-depth-remaining*
               (cond ((null ,remaining)
                      +max-recursion-depth+)
                     ((i<= ,remaining 0)
                      (recursion-depth-exceeded)
                      0)
                     (t
                      (i- ,remaining 1)))))
         ,@body))))

(defmacro with-recursion-depth-limit (&body body)
  "Execute BODY after consuming one level of *recursion-depth-remaining*
(initializing from +max-recursion-depth+ if called directly outside a
top-level entry point), signaling a protobuf-error if the depth budget is
exhausted."
  (with-gensyms (remaining)
    `(let ((,remaining (or *recursion-depth-remaining*
                           +max-recursion-depth+)))
       (declare (type fixnum ,remaining))
       (when (i<= ,remaining 0)
         (recursion-depth-exceeded))
       (let ((*recursion-depth-remaining* (i- ,remaining 1)))
         ,@body))))
