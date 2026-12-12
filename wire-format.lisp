;;; Copyright 2012-2020 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

(in-package #:cl-protobufs.implementation)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; Warning: see comment at the top of utilities.lisp about these settings.
  (defparameter $optimize-serialization *optimize-fast-unsafe*) ; NOLINT

  (defconstant $wire-type-varint 0)
  (defconstant $wire-type-64bit  1)
  (defconstant $wire-type-string 2)
  (defconstant $wire-type-start-group 3)          ;supposedly deprecated, but no such luck
  (defconstant $wire-type-end-group   4)          ;supposedly deprecated
  (defconstant $wire-type-32bit  5)
) ; eval-when

(defun-inline make-wire-tag (wire-type field-number)
  "Create a protobuf field tag, the combination of a WIRE-TYPE (3 bits) and a
   FIELD-NUMBER (29 bits, minimum value 1) that precedes the field data itself."
  (declare (type (unsigned-byte 3) wire-type)
           (type field-number field-number))
  (the (unsigned-byte 32)
       (ilogior wire-type (iash field-number 3))))

(defun make-tag (type index)
  "Given the name of a protobuf type (a keyword symbol) and a field index,
   return the field tag that encodes both of them."
  (declare (type field-number index))
  (locally (declare #.$optimize-serialization)
    (let ((tag-bits (ecase type
                      ((int32 uint32) $wire-type-varint)
                      ((int64 uint64) $wire-type-varint)
                      ((sint32 sint64) $wire-type-varint)
                      ((fixed32 sfixed32) $wire-type-32bit)
                      ((fixed64 sfixed64) $wire-type-64bit)
                      ((string byte-vector) $wire-type-string)
                      ((boolean) $wire-type-varint)
                      ((float) $wire-type-32bit)
                      ((double-float) $wire-type-64bit))))
      (declare (type (unsigned-byte 3) tag-bits))
      (make-wire-tag tag-bits index))))

(define-compiler-macro make-tag (&whole form type index)
  (cond ((typep type 'fixnum)
         `(ilogior ,type (iash ,index 3)))
        ((keywordp type)
         (let ((type (ecase type
                       ((int32 uint32) $wire-type-varint)
                       ((int64 uint64) $wire-type-varint)
                       ((sint32 sint64) $wire-type-varint)
                       ((fixed32 sfixed32) $wire-type-32bit)
                       ((fixed64 sfixed64) $wire-type-64bit)
                       ((string byte-vector) $wire-type-string)
                       ((boolean) $wire-type-varint)
                       ((float) $wire-type-32bit)
                       ((double-float) $wire-type-64bit))))
           `(ilogior ,type (iash ,index 3))))
        (t form)))

(defun packed-tag (index)
  "Takes a field number, INDEX, and returns a tag for a packed field with that same index."
  (declare (type field-number index))
  (make-wire-tag $wire-type-string index))

(defun length-encoded-tag-p (tag)
  "Returns non-nil if TAG represents a length-encoded field.

   Otherwise nil."
  (declare (type (unsigned-byte 32) tag))
  (= $wire-type-string (ldb (byte 3 0) tag)))

(defmacro gen-zig-zag (bits)
  "Generate 32- or 64-bit versions of zig-zag encoder/decoder."
  (assert (and (plusp bits) (zerop (mod bits 8))))
  (let* ((zig-zag-encode (fintern "~A~A" 'zig-zag-encode bits))
         (zig-zag-decode (fintern "~A~A" 'zig-zag-decode bits))
         (zig-zag-shift (1+ (- bits))))
    `(progn
       (defun ,zig-zag-encode (val)
         (declare #.$optimize-serialization)
         (declare (type (signed-byte ,bits) val))
         (logxor (ash val 1) (ash val ,zig-zag-shift)))
       (define-compiler-macro ,zig-zag-encode (&whole form val)
         (if (atom val)
           `(locally (declare #.$optimize-serialization
                              (type (signed-byte ,',bits) ,val))
              (logxor (ash ,val 1) (ash ,val ,',zig-zag-shift)))
           form))
       (defun ,zig-zag-decode (val)
         (declare #.$optimize-serialization)
         (declare (type (unsigned-byte ,bits) val))
         (logxor (ash val -1) (- (logand val 1))))
       (define-compiler-macro ,zig-zag-decode (&whole form val)
         (if (atom val)
           `(locally (declare #.$optimize-serialization
                              (type (unsigned-byte ,',bits) ,val))
              (logxor (ash ,val -1) (- (logand ,val 1))))
           form)))))

(gen-zig-zag 32)
(gen-zig-zag 64)


;;; Serializers

;; Serialize 'val' of scalar type 'type' into the buffer
(declaim (ftype (function (t t (unsigned-byte 32) t) (values fixnum &optional))
                serialize-scalar))
(defun serialize-scalar (val type tag buffer)
  "Serializes a Protobufs scalar value into the buffer at the given index.
   Modifies the buffer in place, and returns the new index into the buffer.
   Watch out, this function turns off most type checking and all array bounds checking.

 Parameters:
  VAL: The value to serialize.
  TYPE: The type of VAL.
  TAG: The protobuf tag to serialize.
  BUFFER: The buffer to serialize to."
  (declare (type (unsigned-byte 32) tag))
  (locally (declare #.$optimize-serialization)
    (i+
     (encode-uint32 tag buffer)
     (ecase type
       ((int32 uint32) (encode-uint32 (ldb (byte 32 0) val) buffer))
       (uint64         (encode-uint64 val buffer))
       (int64          (encode-int64 val buffer))
       (sint32         (encode-uint32 (zig-zag-encode32 val) buffer))
       (sint64         (encode-uint64 (zig-zag-encode64 val) buffer))
       (fixed32        (encode-fixed32 val buffer))
       (sfixed32       (encode-sfixed32 val buffer))
       (fixed64        (encode-fixed64 val buffer))
       (sfixed64       (encode-sfixed64 val buffer))
       (string         (encode-string val buffer))
       (byte-vector    (encode-octets val buffer))
       (boolean        (progn (octet-out buffer (if val 1 0)) 1))
       (float          (encode-single val buffer))
       (double-float   (encode-double val buffer))))))

(defun get-scalar-encoder-form (type val buffer)
  "Returns a form that encodes a value VAL with type TYPE to buffer BUFFER."
  (and (consp type)
       (eq (car type) 'quote)
       (case (second type)
         (uint32   `(encode-uint32 ,val ,buffer))
         (uint64   `(encode-uint64 ,val ,buffer))
         (int32    `(encode-uint32 (ldb (byte 32 0) ,val) ,buffer))
         (int64    `(encode-int64 ,val ,buffer))
         (sint32   `(encode-uint32 (zig-zag-encode32 ,val) ,buffer))
         (sint64   `(encode-uint64 (zig-zag-encode64 ,val) ,buffer))
         (fixed32  `(encode-fixed32 ,val ,buffer))
         (sfixed32 `(encode-sfixed32 ,val ,buffer))
         (fixed64  `(encode-fixed64 ,val ,buffer))
         (sfixed64 `(encode-sfixed64 ,val ,buffer))
         (string   `(encode-string ,val ,buffer))
         (boolean  `(progn (octet-out ,buffer (if ,val 1 0)) 1))
         (float    `(encode-single ,val ,buffer))
         (byte-vector `(encode-octets ,val ,buffer))
         (double-float `(encode-double ,val ,buffer)))))

(defun get-scalar-encoder-function (type)
  "Given a type TYPE, return a function that takes a value of type TYPE
   and a buffer which encodes the value to the buffer."
  (ecase type
    (uint32   #'encode-uint32)
    (uint64   #'encode-uint64)
    (int32    (lambda (val b) (encode-uint32 (ldb (byte 32 0) val) b)))
    (int64    #'encode-int64)
    ;; FIXME: should bury the zigzag algorithm into a specialized encoder.
    ;; Now we're consing bignums to pass to encode-uint64.
    (sint32   (lambda (val b) (encode-uint32 (zig-zag-encode32 val) b)))
    (sint64   (lambda (val b) (encode-uint64 (zig-zag-encode64 val) b)))
    (fixed32  #'encode-fixed32)
    (sfixed32 #'encode-sfixed32)
    (fixed64  #'encode-fixed64)
    (sfixed64 #'encode-sfixed64)
    (boolean  (lambda (val b) (octet-out b (if val 1 0)) 1))
    (float    #'encode-single)
    (double-float #'encode-double)))

(define-compiler-macro serialize-scalar (&whole form val type tag buffer)
  (let ((encoder (get-scalar-encoder-form type val buffer)))
    (if encoder
        `(locally (declare #.$optimize-serialization)
           (+ (encode-uint32 ,tag ,buffer) ,encoder))
        form)))

(declaim (ftype (function (t t &optional t) (values fixnum &optional))
                packed-size))
(defun serialize-packed (values type index buffer &optional vectorp)
  "Serializes a set of packed VALUES of scalar type TYPE into BUFFER starting
   at the given INDEX. Modifies the buffer in place, and returns the new index
   into the buffer."
  (declare (type (unsigned-byte 32) index))
  (locally (declare #.$optimize-serialization)
    #+sbcl (declare (notinline packed-size))
    (when (zerop (length values))
      (return-from serialize-packed 0))
    ;; It's not helpful to "inline" N different calls to MAP if the sequence
    ;; type is unknown - MAP can't be inlined in that case, so has to
    ;; act as a higher-order function. We can do slightly better by
    ;; actually specializing for two subtypes of sequence though.
    ;; Of course, we *could* dispatch on both the sequence type and the
    ;; scalar wire type, to create 22 (= 11 x 2) cases,
    ;; but I'm too lazy to hand-roll that, or even think of a macroish way.
    (let* ((encoder (get-scalar-encoder-function type))
           (tag-len (encode-uint32 (packed-tag index) buffer))
           (payload-len (packed-size values type))
           (prefix-len (encode-uint32 payload-len buffer))
           (sum 0)) ; for double-check
      (declare (fixnum sum))
      (cond (vectorp
             (assert (vectorp values))
             (loop for x across values
                   do (iincf sum (funcall encoder x buffer))))
            (t
             (assert (listp values))
             (dolist (x values)
               (iincf sum (funcall encoder x buffer)))))
      (assert (= sum payload-len))
      (i+ tag-len prefix-len payload-len))))

;; The optimized serializers supply 'vectorp' so we can generate better code
;; In SBCL this would be better as a transform sensitive to the type of VALUES.
;; I mean, really, an argument that decides if another argument is a vector? WTF?!
;;  ... you must be new here :)
;; TODO(cgay): The semantics of the arguments here are totally different than for
;; the function by the same name. Can we make this a regular macro with a different
;; name?
(define-compiler-macro serialize-packed (&whole form values type index buffer
                                         &optional (vectorp nil vectorp-supplied-p))
  (let ((encode (and vectorp-supplied-p
                     (typep vectorp 'boolean)
                     (get-scalar-encoder-form type 'val buffer))))
    (if encode
        ;; FIXME: probably should have ONCE-ONLY for BUFFER
        ;; [Same goes for a lot of the compiler macros]
        `(locally (declare #.$optimize-serialization)
           (if (zerop (length ,values)) 0
               ;; else
               (let* ((tag-len (encode-uint32 (packed-tag ,index) ,buffer))
                      (payload-len (packed-size ,values ,type ,vectorp))
                      (prefix-len (encode-uint32 payload-len ,buffer))
                      (sum 0)) ; for double-check
                 (declare (fixnum sum))
                 (,(if vectorp 'dovector 'dolist) (val ,values) (iincf sum ,encode))
                 (assert (= sum payload-len))
                 (i+ tag-len prefix-len payload-len))))
        form)))

(defun-inline find-enum-value (name value-descriptors)
  "Find the enum value corresponding to NAME by searching for it in
   VALUE-DESCRIPTORS."
  (declare (type (or keyword sfixed32) name))
  (let* ((desc (find name value-descriptors :key #'enum-value-descriptor-name :test #'eq)))
    (the sfixed32
         (cond (desc (enum-value-descriptor-value desc))
               ((integerp name) name)
               (t (parse-integer (cadr (split-string (symbol-name name)))))))))


(defun-inline find-enum-name (value value-descriptors)
  "Find the enum name corresponding to VALUE by searching for it in
   VALUE-DESCRIPTORS."
  (declare (type sfixed32 value))
  (let* ((desc (find value value-descriptors :key #'enum-value-descriptor-value)))
    (the (or keyword sfixed32)
         (if desc
             (enum-value-descriptor-name desc)
             value))))

(defun serialize-enum (name value-descriptors tag buffer)
  "Serializes the protobuf enum value corresponding to NAME (a keyword symbol)
   into BUFFER.  The enum values are in VALUE-DESCRIPTORS. Modifies BUFFER in
   place, and returns the new index into the buffer. TAG is the protobuf field
   number with wire-type tag bits added. Watch out, this function turns off
   most type checking and all array bounds checking."
  (declare (type list value-descriptors)
           (type (unsigned-byte 32) tag))
  (locally (declare #.$optimize-serialization)
    (let ((val (find-enum-value name value-descriptors)))
      (declare (type (unsigned-byte 32) val))
      (i+ (encode-uint32 tag buffer) (encode-uint32 val buffer)))))

(defun serialize-packed-enum (names value-descriptors index buffer)
  "Serializes protobuf enum values corresponding to NAMES (keyword symbols)
   into BUFFER at the given INDEX. The enum value descriptors are in
   VALUE-DESCRIPTORS.  Modifies BUFFER in place, and returns the new index into
   the buffer.  Watch out, this function turns off most type checking and all
   array bounds checking."
  (declare (type list value-descriptors)
           (type (unsigned-byte 32) index))
  (when (zerop (length names))
    (return-from serialize-packed-enum 0))
  (locally (declare #.$optimize-serialization)
    (let* ((tag-len (encode-uint32 (packed-tag index) buffer))
           (payload-len (packed-enum-size names value-descriptors))
           (prefix-len (encode-uint32 payload-len buffer))
           (sum 0)) ; for double-check
      (declare (type fixnum sum))
      (map nil
           (lambda (name)
             (let ((val (find-enum-value name value-descriptors)))
               (declare (type (unsigned-byte 32) val))
               (iincf sum (encode-uint32 (ldb (byte 32 0) val) buffer))))
           names)
      (assert (= sum payload-len))
      (i+ tag-len prefix-len payload-len))))

;;; Deserializers

;;; Wire-level decoders
;;; These are called at the lowest level, so arg types are assumed to be correct

(declaim (ftype (function ((simple-array (unsigned-byte 8) (*))
                           array-index
                           (unsigned-byte 8))
                          (values (unsigned-byte 32)
                                  (unsigned-byte 32)
                                  array-index
                                  &optional))
                %decode-varint-slow)
         (inline %decode-varint-slow))
(defun %decode-varint-slow (a index low-bits)
  "Decode bytes 2..10 of a multi-byte varint in buffer A starting at INDEX,
   given LOW-BITS (the low 7 bits of the first byte).
   Returns (VALUES LOW-32 HIGH-32 NEW-INDEX) so 64-bit SBCL returns unboxed
   fixnums in registers without heap-allocating bignums."
  (declare #.$optimize-serialization
           (type (simple-array (unsigned-byte 8) (*)) a)
           (type array-index index)
           (type (unsigned-byte 8) low-bits))
  ;; Fast-path 2-byte and 3-byte varints (128 .. 2097151) without looping.
  (let ((b1 (aref a index))
        (idx1 (i+ index 1)))
    (when (< b1 128)
      (return-from %decode-varint-slow
        (values (ilogior low-bits (iash b1 7)) 0 idx1)))
    (let ((word14 (ilogior low-bits (iash (ilogand b1 127) 7)))
          (b2 (aref a idx1))
          (idx2 (i+ idx1 1)))
      (when (< b2 128)
        (return-from %decode-varint-slow
          (values (ilogior word14 (iash b2 14)) 0 idx2)))
      #+(and sbcl 64-bit)
      (let ((word (ilogior word14 (iash (ilogand b2 127) 14)))
            (shift 21)
            (idx idx2))
        (declare (type sb-ext:word word)
                 (type (integer 21 63) shift)
                 (type array-index idx))
        (loop
          (let ((byte (aref a idx)))
            (iincf idx)
            (setf word
                  (logior word
                          (logand (ash (logand byte 127) (the (mod 64) shift))
                                  sb-ext:most-positive-word)))
            (when (or (< byte 128) (>= shift 63))
              (return (values (ldb (byte 32 0) word)
                              (ash word -32)
                              idx)))
            (incf shift 7))))
      #-(and sbcl 64-bit)
      (let ((word (ilogior word14 (iash (ilogand b2 127) 14)))
            (shift 21)
            (idx idx2))
        (declare (type (unsigned-byte 64) word)
                 (type (integer 21 63) shift)
                 (type array-index idx))
        (loop
          (let ((byte (aref a idx)))
            (iincf idx)
            (setf word
                  (ldb (byte 64 0)
                       (logior word (ash (logand byte 127) shift))))
            (when (or (< byte 128) (>= shift 63))
              (return (values (ldb (byte 32 0) word)
                              (ldb (byte 32 32) word)
                              idx)))
            (incf shift 7)))))))

(declaim (ftype (function ((simple-array (unsigned-byte 8) (*))
                           array-index
                           (unsigned-byte 8))
                          (values (unsigned-byte 32) array-index &optional))
                %decode-uint32-slow)
         (ftype (function ((simple-array (unsigned-byte 8) (*))
                           array-index
                           (unsigned-byte 8))
                          (values (signed-byte 32) array-index &optional))
                %decode-int32-slow)
         (ftype (function ((simple-array (unsigned-byte 8) (*))
                           array-index
                           (unsigned-byte 8))
                          (values (signed-byte 64) array-index &optional))
                %decode-int64-slow)
         (ftype (function ((simple-array (unsigned-byte 8) (*))
                           array-index
                           (unsigned-byte 8))
                          (values boolean array-index &optional))
                %decode-boolean-slow))

(defun %decode-uint32-slow (a index low-bits)
  (declare #.$optimize-serialization
           (type (simple-array (unsigned-byte 8) (*)) a)
           (type array-index index)
           (type (unsigned-byte 8) low-bits))
  (multiple-value-bind (lo hi next-index)
      (%decode-varint-slow a index low-bits)
    (declare (ignore hi))
    (values lo next-index)))

(defun %decode-int32-slow (a index low-bits)
  (declare #.$optimize-serialization
           (type (simple-array (unsigned-byte 8) (*)) a)
           (type array-index index)
           (type (unsigned-byte 8) low-bits))
  (multiple-value-bind (lo hi next-index)
      (%decode-varint-slow a index low-bits)
    (declare (ignore hi))
    (values (if (logbitp 31 lo)
                (the (signed-byte 32) (logior lo #.(ash -1 32)))
                lo)
            next-index)))

(defun %decode-int64-slow (a index low-bits)
  (declare #.$optimize-serialization
           (type (simple-array (unsigned-byte 8) (*)) a)
           (type array-index index)
           (type (unsigned-byte 8) low-bits))
  (multiple-value-bind (lo hi next-index)
      (%decode-varint-slow a index low-bits)
    (let ((shi (if (logbitp 31 hi)
                   (the (signed-byte 32) (logior hi #.(ash -1 32)))
                   hi)))
      (values (the (signed-byte 64) (logior lo (ash shi 32)))
              next-index))))

(defun %decode-boolean-slow (a index low-bits)
  (declare #.$optimize-serialization
           (type (simple-array (unsigned-byte 8) (*)) a)
           (type array-index index)
           (type (unsigned-byte 8) low-bits))
  (multiple-value-bind (lo hi next-index)
      (%decode-varint-slow a index low-bits)
    (values (not (and (i= lo 0) (i= hi 0))) next-index)))

;; Keep %DECODE-VARINT-SLOW out-of-line in DECODE-VARINT callers now that the
;; four specialized %DECODE-*-SLOW helpers above have inlined it.
(declaim (notinline %decode-varint-slow))

;; TODO(jgodbout): Find all of the different instances of word-size
;; for each language, make a defconstant for word-size, then use it.
(declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) array-index)
                          (values (unsigned-byte 64) array-index &optional))
                decode-varint)
         (inline decode-varint))
(defun decode-varint (a index)
  "Decode the varint in buffer A at INDEX."
  (declare #.$optimize-serialization
           (type (simple-array (unsigned-byte 8) (*)) a)
           (type array-index index))
  (let ((byte (aref a index)))
    (if (< byte 128)
        (values byte (i+ index 1))
        (multiple-value-bind (lo hi next-index)
            (%decode-varint-slow a (i+ index 1) (logand byte 127))
          (values (logior lo (ash hi 32)) next-index)))))

(declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) array-index)
                          (values boolean array-index &optional))
                decode-boolean)
         (inline decode-boolean))
(defun decode-boolean (buffer index)
  "Decodes the next boolean varint in BUFFER at the given INDEX."
  (declare #.$optimize-serialization
           (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type array-index index))
  (let ((byte (aref buffer index)))
    (if (< byte 128)
        (values (not (i= byte 0)) (i+ index 1))
        (%decode-boolean-slow buffer (i+ index 1) (logand byte 127)))))

;; Decode the value from the buffer at the given index,
;; then return the value and new index into the buffer
(defmacro generate-integer-decoders (bits)
  "Generate 32- or 64-bit versions of integer decoders, specified by BITS."
  (assert (and (plusp bits) (zerop (mod bits 8))))
  (let* ((decode-uint (fintern "~A~A" 'decode-uint bits))
         (decode-int  (fintern "~A~A" 'decode-int bits))
         (decode-fixed  (fintern "~A~A" 'decode-fixed bits))
         (decode-sfixed (fintern "~A~A" 'decode-sfixed bits))
         (decode-int-slow (fintern "~A~A~A" '%decode-int bits '-slow))
         (bytes (/ bits 8))
         ;; Accessors for the native fixed-width decoders.
         (sap-ref #+sbcl (ecase bits
                           (32 'sb-sys:sap-ref-32)
                           (64 'sb-sys:sap-ref-64))
                  #-sbcl nil)
         (signed-sap-ref #+sbcl (ecase bits
                                  (32 'sb-sys:signed-sap-ref-32)
                                  (64 'sb-sys:signed-sap-ref-64))
                         #-sbcl nil)
         ;; Given bits, can we use fixnums safely?
         (fixnump (<= bits (integer-length most-negative-fixnum)))
         (ldb (if fixnump 'ildb 'ldb))
         (ash (if fixnump 'iash 'ash))
         (decf (if fixnump 'idecf 'decf))
         (logior (if fixnump 'ilogior 'logior)))
    ;; Each platform's expansion only uses some of these.
    (declare (ignorable sap-ref signed-sap-ref ldb ash decf logior))
    `(progn
       (declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) array-index)
                                 (values (unsigned-byte ,bits) array-index &optional))
                       ,decode-uint)
                (inline ,decode-uint))
       (defun ,decode-uint (buffer index)
         ,(format
           nil
           "Decodes the next ~A-bit varint integer in the buffer at the given index.~
           ~&    Returns both the decoded value and the new index into the buffer.~
           ~&    Watch out, this function turns off all type checking and array bounds checking."
           bits)
         (declare #.$optimize-serialization
                  (type (simple-array (unsigned-byte 8) (*)) buffer)
                  (array-index index))
         ,(if (= bits 32)
              `(let ((byte (aref buffer index)))
                 (if (< byte 128)
                     (values byte (i+ index 1))
                     (%decode-uint32-slow buffer (i+ index 1) (logand byte 127))))
              `(decode-varint buffer index)))
       (declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) array-index)
                                 (values (signed-byte ,bits) array-index &optional))
                       ,decode-int)
                (inline ,decode-int))
       (defun ,decode-int (buffer index)
         ,(format
           nil
           "Decodes the next ~A-bit varint integer in the buffer at the given index.~
           ~&    Returns both the decoded value and the new index into the buffer.~
           ~&    Watch out, this function turns off all type checking and array bounds checking."
           bits)
         (declare #.$optimize-serialization
                  (type (simple-array (unsigned-byte 8) (*)) buffer)
                  (array-index index))
         (let ((byte (aref buffer index)))
           (if (< byte 128)
               (values byte (i+ index 1))
               (,decode-int-slow buffer (i+ index 1) (logand byte 127)))))
       (declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) array-index)
                                 (values (unsigned-byte ,bits) array-index))
                       ,decode-fixed)
                (inline ,decode-fixed))
       (defun ,decode-fixed (buffer index)
         ,(format
           nil
           "Decodes the next ~A-bit unsigned fixed integer in the buffer at the given index.~
           ~&    Returns both the decoded value and the new index into the buffer.~
           ~&    Watch out, this function turns off all type checking and array bounds checking."
           bits)
         (declare #.$optimize-serialization)
         (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
                  (array-index index))
         #+(and sbcl (or arm64 x86-64))
         (values (,sap-ref (sb-sys:vector-sap buffer) index)
                 (i+ index ,bytes))
         #-(and sbcl (or arm64 x86-64))
         ;; Eight bits at a time, least significant bits first
         (let ((val 0))
           (declare (type ,(if fixnump 'fixnum `(unsigned-byte ,bits)) val))
           (loop repeat ,bytes
                 for places fixnum upfrom 0 by 8
                 for byte fixnum = (prog1 (aref buffer index) (iincf index))
                 do (setq val (,logior val (,ash byte places))))
           (values val index)))
       (declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) array-index)
                                 (values (signed-byte ,bits) array-index))
                       ,decode-sfixed)
                (inline ,decode-sfixed))
       (defun ,decode-sfixed (buffer index)
         ,(format
           nil
           "Decodes the next ~A-bit signed fixed integer in the buffer at the given index.~
           ~&    Returns both the decoded value and the new index into the buffer.~
           ~&    Watch out, this function turns off all type checking and array bounds checking."
           bits)
         (declare #.$optimize-serialization)
         (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
                  (array-index index))
         #+(and sbcl (or arm64 x86-64))
         (values (,signed-sap-ref (sb-sys:vector-sap buffer) index)
                 (i+ index ,bytes))
         #-(and sbcl (or arm64 x86-64))
         ;; Eight bits at a time, least significant bits first
         (let ((val 0))
           (declare (type ,(if fixnump 'fixnum `(unsigned-byte ,bits)) val))
           (loop repeat ,bytes
                 for places fixnum upfrom 0 by 8
                 for byte fixnum = (prog1 (aref buffer index) (iincf index))
                 do (setq val (,logior val (,ash byte places))))
           (if (i= (,ldb (byte 1 ,(1- bits)) val) 1)  ; sign bit set, so negative value
               (values (,decf val ,(ash 1 bits)) index)
               (values val index)))))))

(generate-integer-decoders 32)
(generate-integer-decoders 64)

(declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) array-index)
                          (values single-float array-index))
                decode-single)
         (inline decode-single))
(defun decode-single (buffer index)
  "Decodes the next single float in BUFFER at the given INDEX.
   Returns both the decoded value and the new index into BUFFER.
   Watch out, this function turns off all type checking and array bounds checking."
  (declare #.$optimize-serialization)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (array-index index))
  #+sbcl
  (values (sb-sys:sap-ref-single (sb-sys:vector-sap buffer) index)
          (i+ index 4))
  ;; Eight bits at a time, least significant bits first
  #-sbcl
  (let ((bits 0))
    (loop repeat 4
          for places fixnum upfrom 0 by 8
          for byte fixnum = (prog1 (aref buffer index) (iincf index))
          do (setq bits (logior bits (ash byte places))))
    (when (i= (ldb (byte 1 31) bits) 1)             ; sign bit set, so negative value
      (decf bits #.(ash 1 32)))
    (values (float-features:bits-single-float bits) index)))

(declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) array-index)
                          (values double-float array-index))
                decode-double)
         (inline decode-double))
(defun decode-double (buffer index)
  "Decodes the next double float in BUFFER at the given INDEX.
   Returns both the decoded value and the new index into BUFFER.
   Watch out, this function turns off all type checking and array bounds checking."
  (declare #.$optimize-serialization)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (array-index index))
  #+sbcl
  (values (sb-sys:sap-ref-double (sb-sys:vector-sap buffer) index)
          (i+ index 8))
  #-sbcl
  ;; Eight bits at a time, least significant bits first
  (let ((val  0))
    (declare (type (unsigned-byte 64) val))
    (loop repeat 8
          for places fixnum upfrom 0 by 8
          for byte fixnum = (prog1 (aref buffer index) (iincf index))
          do (setq val (logior val (ash byte places))))
    (values (float-features:bits-double-float val) index)))

;; Deserialize the next object of type 'type'
;; FIXME: most of these are bad. QPX does not do much decoding,
;; so I'll not touch them for the time being.
(defun deserialize-scalar (type buffer index)
  "Deserializes the next object of scalar type TYPE.
   Deserializes from the byte vector BUFFER starting at INDEX.
   Returns the value and the new index into the buffer.
   Watch out, this function turns off most type checking and all array bounds checking."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (array-index index))
  (locally (declare #.$optimize-serialization)
    (ecase type
      (int32    (decode-int32 buffer index))
      (int64    (decode-int64 buffer index))
      (uint32   (decode-uint32 buffer index))
      (uint64   (decode-uint64 buffer index))
      (sint32   (multiple-value-bind (val idx)
                    (decode-uint32 buffer index)
                  (values (zig-zag-decode32 val) idx)))
      (sint64   (multiple-value-bind (val idx)
                    (decode-uint64 buffer index)
                  (values (zig-zag-decode64 val) idx)))
      (fixed32  (decode-fixed32 buffer index))
      (sfixed32 (decode-sfixed32 buffer index))
      (fixed64  (decode-fixed64 buffer index))
      (sfixed64 (decode-sfixed64 buffer index))
      (string   (decode-string buffer index))
      (byte-vector (decode-octets buffer index))
      (boolean  (decode-boolean buffer index))
      (float    (decode-single buffer index))
      (double-float (decode-double buffer index)))))

(define-compiler-macro deserialize-scalar (&whole form type buffer index)
  (let* ((scalar-type (if (and (consp type) (eq (car type) 'quote))
                          (second type)
                          type))
         (buf (gensym "BUFFER"))
         (idx (gensym "INDEX"))
         (decoder
           (case scalar-type
             (int32    `(decode-int32 ,buf ,idx))
             (int64    `(decode-int64 ,buf ,idx))
             (uint32   `(decode-uint32 ,buf ,idx))
             (uint64   `(decode-uint64 ,buf ,idx))
             (sint32   `(multiple-value-bind (val next-idx)
                            (decode-uint32 ,buf ,idx)
                          (values (zig-zag-decode32 val) next-idx)))
             (sint64   `(multiple-value-bind (val next-idx)
                            (decode-uint64 ,buf ,idx)
                          (values (zig-zag-decode64 val) next-idx)))
             (fixed32  `(decode-fixed32 ,buf ,idx))
             (sfixed32 `(decode-sfixed32 ,buf ,idx))
             (fixed64  `(decode-fixed64 ,buf ,idx))
             (sfixed64 `(decode-sfixed64 ,buf ,idx))
             (string   `(decode-string ,buf ,idx))
             (byte-vector `(decode-octets ,buf ,idx))
             (boolean  `(decode-boolean ,buf ,idx))
             (float    `(decode-single ,buf ,idx))
             (double-float `(decode-double ,buf ,idx)))))
    (if decoder
        `(let ((,buf ,buffer)
               (,idx ,index))
           (declare #.$optimize-serialization
                    (type (simple-array (unsigned-byte 8) (*)) ,buf)
                    (type array-index ,idx))
           ,decoder)
        form)))

(defun deserialize-packed (type buffer index)
  "Deserializes the next packed values of type 'type'.
   Deserializes from the byte vector 'buffer' starting at 'index'.
   Returns the value and the new index into the buffer.
   Watch out, this function turns off most type checking and all array bounds checking."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (array-index index))
  (locally (declare #.$optimize-serialization)
    (multiple-value-bind (len idx)
        (decode-uint32 buffer index)
      (declare (type (unsigned-byte 32) len)
               (type fixnum idx))
      (when (> len (i- (length buffer) idx))
        (protobuf-error "Packed field length ~D exceeds remaining buffer length ~D"
                        len (i- (length buffer) idx)))
      (let ((end (i+ idx len)))
        (declare (type array-index end))
        (with-collectors ((values collect-value))
          (loop
            (when (>= idx end)
              (return-from deserialize-packed (values values idx)))
            (multiple-value-bind (val nidx)
                (ecase type
                  ((int32)
                   (decode-int32 buffer idx))
                  ((int64)
                   (decode-int64 buffer idx))
                  ((uint32)
                   (decode-uint32 buffer idx))
                  ((uint64)
                   (decode-uint64 buffer idx))
                  ((sint32)
                   (multiple-value-bind (val nidx)
                       (decode-uint32 buffer idx)
                     (values (zig-zag-decode32 val) nidx)))
                  ((sint64)
                   (multiple-value-bind (val nidx)
                       (decode-uint64 buffer idx)
                     (values (zig-zag-decode64 val) nidx)))
                  ((fixed32)
                   (decode-fixed32 buffer idx))
                  ((sfixed32)
                   (decode-sfixed32 buffer idx))
                  ((fixed64)
                   (decode-fixed64 buffer idx))
                  ((sfixed64)
                   (decode-sfixed64 buffer idx))
                  ((boolean)
                   (decode-boolean buffer idx))
                  ((float)
                   (decode-single buffer idx))
                  ((double-float)
                   (decode-double buffer idx)))
              (collect-value val)
              (setq idx nidx))))))))

(define-compiler-macro deserialize-packed (&whole form type buffer index)
  (if (member type '(int32 uint32 int64 uint64 sint32 sint64
                     fixed32 sfixed32 fixed64 sfixed64
                     boolean float double-float))
      `(locally (declare #.$optimize-serialization
                         (type (simple-array (unsigned-byte 8) (*)) ,buffer)
                         (type fixnum ,index))
         (block deserialize-packed
           (multiple-value-bind (len idx)
               (decode-uint32 ,buffer ,index)
             (declare (type (unsigned-byte 32) len)
                      (type fixnum idx))
             (when (> len (i- (length ,buffer) idx))
               (protobuf-error "Packed field length ~D exceeds remaining buffer length ~D"
                               len (i- (length ,buffer) idx)))
             (let ((end (i+ idx len)))
               (declare (type array-index end))
               (with-collectors ((values collect-value))
                 (loop
                   (when (>= idx end)
                     (return-from deserialize-packed (values values idx)))
                   (multiple-value-bind (val nidx)
                       ,(ecase type
                          ((int32)
                           `(decode-int32 ,buffer idx))
                          ((int64)
                           `(decode-int64 ,buffer idx))
                          ((uint32)
                           `(decode-uint32 ,buffer idx))
                          ((uint64)
                           `(decode-uint64 ,buffer idx))
                          ((sint32)
                           `(multiple-value-bind (val nidx)
                                (decode-uint32 ,buffer idx)
                              (values (zig-zag-decode32 val) nidx)))
                          ((sint64)
                           `(multiple-value-bind (val nidx)
                                (decode-uint64 ,buffer idx)
                              (values (zig-zag-decode64 val) nidx)))
                          ((fixed32)
                           `(decode-fixed32 ,buffer idx))
                          ((sfixed32)
                           `(decode-sfixed32 ,buffer idx))
                          ((fixed64)
                           `(decode-fixed64 ,buffer idx))
                          ((sfixed64)
                           `(decode-sfixed64 ,buffer idx))
                          ((boolean)
                           `(decode-boolean ,buffer idx))
                          ((float)
                           `(decode-single ,buffer idx))
                          ((double-float)
                           `(decode-double ,buffer idx)))
                     (collect-value val)
                     (setq idx nidx))))))))
      form))

(defun deserialize-enum (value-descriptors buffer index)
  "Deserializes the next enum value taken from VALUE-DESCRIPTORS.
   Deserializes from the byte vector BUFFER starting at INDEX.
   Returns the enum value name (a keyword symbol) and the new index into the buffer.
   Watch out, this function turns off most type checking and all array bounds checking."
  (declare (type list value-descriptors)
           (type (simple-array (unsigned-byte 8) (*)) buffer)
           (array-index index))
  (locally (declare #.$optimize-serialization)
    (multiple-value-bind (val idx)
        (decode-int32 buffer index)
      (let ((name (find-enum-name val value-descriptors)))
        (values (the (or keyword sfixed32) name) idx)))))

(defun deserialize-packed-enum (value-descriptors buffer index)
  "Deserializes the next packed enum value given in VALUE-DESCRIPTORS.
   Deserializes from the byte vector BUFFER starting at INDEX.  Returns the
   enum value name (a keyword symbol) and the new index into the buffer.  Watch
   out, this function turns off most type checking and all array bounds
   checking."
  (declare (type list value-descriptors)
           (type (simple-array (unsigned-byte 8) (*)) buffer)
           (array-index index))
  (locally (declare #.$optimize-serialization)
    (multiple-value-bind (len idx)
        (decode-uint32 buffer index)
      (declare (type (unsigned-byte 32) len)
               (type fixnum idx))
      (when (> len (i- (length buffer) idx))
        (protobuf-error "Packed enum length ~D exceeds remaining buffer length ~D"
                        len (i- (length buffer) idx)))
      (let ((end (i+ idx len)))
        (declare (type array-index end))
        (with-collectors ((names collect-name))
          (loop
            (when (>= idx end)
              (return-from deserialize-packed-enum (values names idx)))
            (multiple-value-bind (val nidx)
                (decode-int32 buffer idx)
              (collect-name (find-enum-name val value-descriptors))
              (setq idx nidx))))))))

(defun deserialize-packed-into-vector (type buffer index dest)
  "Deserialize packed scalars of TYPE from BUFFER at INDEX, appending to DEST.
   Returns the new index into BUFFER."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type array-index index)
           (type vector dest))
  (locally (declare #.$optimize-serialization)
    (multiple-value-bind (len idx)
        (decode-uint32 buffer index)
      (declare (type (unsigned-byte 32) len)
               (type fixnum idx))
      (when (> len (i- (length buffer) idx))
        (protobuf-error "Packed field length ~D exceeds remaining buffer length ~D"
                        len (i- (length buffer) idx)))
      (let ((end (i+ idx len)))
        (declare (type array-index end))
        (macrolet ((read-loop (elem-type decode-form &optional count-shift)
                     `(let ((vec dest))
                        (declare (type (vector ,elem-type) vec))
                        ,@(if count-shift
                              (let ((elem-bytes (ash 1 (- count-shift))))
                                `((unless (zerop (logand len ,(1- elem-bytes)))
                                    (protobuf-error
                                     "Packed fixed-width field length ~D is not a multiple of ~D"
                                     len ,elem-bytes))
                                  (let ((needed (i+ (fill-pointer vec)
                                                    (ash len ,count-shift))))
                                    (when (> needed (array-total-size vec))
                                      (adjust-array vec needed)))))
                              `((when (and (plusp len) (logbitp 7 (aref buffer (i- end 1))))
                                  (protobuf-error "Truncated varint in packed field"))))
                        (loop
                          (when (>= idx end)
                            (return-from deserialize-packed-into-vector idx))
                          (multiple-value-bind (val nidx) ,decode-form
                            (vector-push-extend val vec)
                            (setq idx nidx))))))
          (ecase type
            (int32 (read-loop (signed-byte 32) (decode-int32 buffer idx)))
            (int64 (read-loop (signed-byte 64) (decode-int64 buffer idx)))
            (uint32 (read-loop (unsigned-byte 32) (decode-uint32 buffer idx)))
            (uint64 (read-loop (unsigned-byte 64) (decode-uint64 buffer idx)))
            (sint32 (read-loop (signed-byte 32)
                               (multiple-value-bind (val nidx)
                                   (decode-uint32 buffer idx)
                                 (values (zig-zag-decode32 val) nidx))))
            (sint64 (read-loop (signed-byte 64)
                               (multiple-value-bind (val nidx)
                                   (decode-uint64 buffer idx)
                                 (values (zig-zag-decode64 val) nidx))))
            (fixed32 (read-loop (unsigned-byte 32) (decode-fixed32 buffer idx) -2))
            (sfixed32 (read-loop (signed-byte 32) (decode-sfixed32 buffer idx) -2))
            (fixed64 (read-loop (unsigned-byte 64) (decode-fixed64 buffer idx) -3))
            (sfixed64 (read-loop (signed-byte 64) (decode-sfixed64 buffer idx) -3))
            (boolean (read-loop t
                                (multiple-value-bind (val nidx)
                                    (decode-uint32 buffer idx)
                                  (values (if (i= val 0) nil t) nidx))))
            (float (read-loop t (decode-single buffer idx) -2))
            (double-float (read-loop double-float (decode-double buffer idx) -3))))))))

(defun deserialize-packed-enum-into-vector (value-descriptors buffer index dest)
  "Deserialize packed enum values given in VALUE-DESCRIPTORS from BUFFER at INDEX,
   appending to DEST. Returns the new index into BUFFER."
  (declare (type list value-descriptors)
           (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type array-index index)
           (type (vector t) dest))
  (locally (declare #.$optimize-serialization)
    (multiple-value-bind (len idx)
        (decode-uint32 buffer index)
      (declare (type (unsigned-byte 32) len)
               (type fixnum idx))
      (when (> len (i- (length buffer) idx))
        (protobuf-error "Packed enum length ~D exceeds remaining buffer length ~D"
                        len (i- (length buffer) idx)))
      (let ((end (i+ idx len)))
        (declare (type array-index end))
        (when (and (plusp len) (logbitp 7 (aref buffer (i- end 1))))
          (protobuf-error "Truncated varint in packed enum field"))
        (loop
          (when (>= idx end)
            (return-from deserialize-packed-enum-into-vector idx))
          (multiple-value-bind (val nidx)
              (decode-int32 buffer idx)
            (vector-push-extend (find-enum-name val value-descriptors) dest)
            (setq idx nidx)))))))

(defun packed-size (values type &optional vectorp)
  "Returns the size in bytes that the packed object will take when serialized.
   Watch out, this function turns off most type checking."
  (declare (ignore vectorp))
  (locally (declare #.$optimize-serialization)
    (let ((sum 0))
      (declare (type fixnum sum))
      (map nil
           (lambda (val)
             (iincf sum (ecase type
                          ((int32 uint32) (length32 val))
                          ((int64 uint64) (length64 val))
                          ((sint32) (length32 (zig-zag-encode32 val)))
                          ((sint64) (length64 (zig-zag-encode64 val)))
                          ((fixed32 sfixed32) 4)
                          ((fixed64 sfixed64) 8)
                          ((boolean)   1)
                          ((float)  4)
                          ((double-float) 8))))
           values)
      sum)))

;; The optimized serializers supply 'vectorp' so we can generate better code
(define-compiler-macro packed-size (&whole form values type
                                    &optional (vectorp nil vectorp-p))
  (let ((size-form
          (case type
            (int32  `(length32 val))
            (int64  `(length64 val))
            (uint32 `(length32 val))
            (uint64 `(length64 val))
            (sint32 `(length32 (zig-zag-encode32 val)))
            (sint64 `(length64 (zig-zag-encode64 val)))
            ((fixed32 sfixed32) 4)
            ((fixed64 sfixed64) 8)
            (boolean   1)
            (float  4)
            (double-float 8))))
    (if (and vectorp-p size-form)
        `(locally (declare #.$optimize-serialization)
           (let ((sum 0))
             (declare (type fixnum sum))
             (,(if vectorp 'dovector 'dolist) (val ,values) (iincf sum ,size-form))
             sum))
        form)))

(defun packed-enum-size (names value-descriptors)
  "Returns the size in bytes that the enum values corresponding to
   NAMES (keyword symbols) will take when serialized. VALUE-DESCRIPTORS are the
   enum-value-descriptor objects for the enum."
  (declare (type list value-descriptors))
  (let ((sum 0))
    (declare (type fixnum sum))
    (map nil
         (lambda (name)
           (let ((val (find-enum-value name value-descriptors)))
             (iincf sum (length32 (ldb (byte 32 0) val)))))
         names)
    sum))

;;; Wire-level encoders
;;; These are called at the lowest level, so arg types are assumed to be correct

;; Todo: macroize the encoding loop for uint{32,64}
;; because it's repeated in a bunch of places.

(defun fast-octet-out-loop (buffer scratchpad count)
  (declare (type (simple-array octet-type 1) scratchpad))
  (dotimes (i count count)
    (fast-octet-out buffer (aref scratchpad i))))

#+(and sbcl (or arm64 x86-64))
(macrolet ((define-fixed-width-encoder (n-bytes name lisp-type accessor)
             `(progn
                (declaim (ftype (function (,lisp-type buffer)
                                          (values (eql ,n-bytes) &optional))
                                ,name))
                (defun ,name (val buffer)
                  (declare ,$optimize-serialization)
                  (declare (type ,lisp-type val))
                  ;; Don't worry about unaligned writes - they're still faster than
                  ;; looping. Todo: featurize for non-x86 and other than SBCL.
                  (if (buffer-ensure-space buffer ,n-bytes)
                      (let ((index (buffer-index buffer)))
                        (setf (,accessor (buffer-sap buffer) index) val
                              (buffer-index buffer) (+ index ,n-bytes))
                        ,n-bytes)
                      (let ((scratchpad (octet-buffer-scratchpad buffer)))
                        (setf (,accessor (sb-sys:vector-sap scratchpad) 0) val)
                        (fast-octet-out-loop buffer scratchpad ,n-bytes)))))))
  (define-fixed-width-encoder 4 encode-fixed32 (unsigned-byte 32) sb-sys:sap-ref-32)
  (define-fixed-width-encoder 8 encode-fixed64 (unsigned-byte 64) sb-sys:sap-ref-64)
  (define-fixed-width-encoder 4 encode-sfixed32 (signed-byte 32) sb-sys:signed-sap-ref-32)
  (define-fixed-width-encoder 8 encode-sfixed64 (signed-byte 64) sb-sys:signed-sap-ref-64)
  (define-fixed-width-encoder 4 encode-single single-float sb-sys:sap-ref-single)
  (define-fixed-width-encoder 8 encode-double double-float sb-sys:sap-ref-double))

;;; TODO(jgodbout):
;;; The amount of repeated code below and in some other places
;;; boggles my mind. This should be reduced...
;;; At least macroize writing 4-byte integer so that you can use
;;; it for fixed32, single float, and (twice) for double-float
#-(and sbcl (or arm64 x86-64))
(progn
  (defmacro generate-integer-encoders (bits)
    "Generate 32- or 64-bit versions of integer encoders given BITS."
    (assert (and (plusp bits) (zerop (mod bits 8))))
    (let* ((encode-uint   (fintern "~A~A" 'encode-uint bits))
           (encode-fixed  (fintern "~A~A" 'encode-fixed bits))
           (encode-sfixed (fintern "~A~A" 'encode-sfixed bits))
           (bytes (/ bits 8))
           ;; Given bits, can we use fixnums safely?
           (fixnump (<= bits (integer-length most-negative-fixnum)))
           (ldb (if fixnump 'ildb 'ldb))
           (ash (if fixnump 'iash 'ash))
           (zerop-val (if fixnump '(i= val 0) '(zerop val))))
      ;; TODO(jgodbout): At this point with a little effort we can collapse these
      ;; into one.
      `(progn
         (defun ,encode-uint (val buffer)
           ,(format nil
                    "Encodes the unsigned ~A-bit integer 'val' as a varint
                   into the buffer at the given index.~
                   Modifies the buffer, and returns the new index into the buffer.~
                   Watch out, this function turns off all type
                   checking and array bounds checking." bits)
           (declare #.$optimize-serialization)
           (let ((val (ldb (byte ,bits 0) val))
                 (nbytes-written ,(if (= bits 32)
                                      '(length32 val)
                                      '(length64 val))))
             (declare (type (unsigned-byte ,bits) val))
             (buffer-ensure-space buffer nbytes-written)
             ;; Seven bits at a time, least significant bits first
             (loop do (let ((bits (,ldb (byte 7 0) val)))
                        (declare (type (unsigned-byte 8) bits))
                        (setq val (,ash val -7))
                        (fast-octet-out buffer (ilogior bits (if ,zerop-val 0 128))))
                   until ,zerop-val)
             nbytes-written))
         (defun ,encode-fixed (val buffer)
           ,(format nil
                    "Encodes the unsigned ~A-bit integer 'val' as a
                    fixed int into the buffer at the given index.~
                   ~&    Modifies the buffer, and returns the new
                    index into the buffer.~
                   ~&    Watch out, this function turns off all
                   type checking and array bounds checking." bits)
           (declare #.$optimize-serialization)
           (declare (type (unsigned-byte ,bits) val))
           (buffer-ensure-space buffer ,bytes)
           (loop repeat ,bytes doing
             (let ((byte (,ldb (byte 8 0) val)))
               (declare (type (unsigned-byte 8) byte))
               (setq val (,ash val -8))
               (fast-octet-out buffer byte)))
           ,bytes)
         (defun ,encode-sfixed (val buffer)
           ,(format nil
                    "Encodes the signed ~A-bit integer 'val' as a
                    fixed int into the buffer at the given index.~
                   ~&    Modifies the buffer, and returns the new
                     index into the buffer.~
                   ~&    Watch out, this function turns off all type
                    checking and array bounds checking." bits)
           (declare #.$optimize-serialization)
           (declare (type (signed-byte ,bits) val))
           (buffer-ensure-space buffer ,bytes)
           (loop repeat ,bytes doing
             (let ((byte (,ldb (byte 8 0) val)))
               (declare (type (unsigned-byte 8) byte))
               (setq val (,ash val -8))
               (fast-octet-out buffer byte)))
           ,bytes))))

  (generate-integer-encoders 32)
  (generate-integer-encoders 64)

  (defun encode-single (val buffer)
    "Encodes the single float VAL into the buffer.
   Modifies the BUFFER, and returns the new index into the buffer.
   Watch out, this function turns off all type checking and array bounds checking."
    (declare #.$optimize-serialization)
    (declare (type single-float val))
    (let ((bits (float-features:single-float-bits val)))
      (declare (type (signed-byte 32) bits))
      (buffer-ensure-space buffer 4)
      (loop repeat 4 doing
        (let ((byte (ldb (byte 8 0) bits)))
          (declare (type (unsigned-byte 8) byte))
          (setq bits (ash bits -8))
          (fast-octet-out buffer byte)))
      4))

  ;; This seems ghastly. Would it make sense for double-float-bits to
  ;; returns all 8 bytes?  Any implementation on which you have to
  ;; call integer-decode-float is going perform so badly anyway that
  ;; returning a bignum is the least of the problems.
  (defun encode-double (val buffer)
    "Encodes the double float VAL into the BUFFER.
   Modifies the buffer, and returns the new index into the buffer.
   Watch out, this function turns off all type checking and array bounds checking."
    (declare #.$optimize-serialization)
    (declare (type double-float val))
    (buffer-ensure-space buffer 8)
    (let ((bits (float-features:double-float-bits val)))
      (loop repeat 8 doing
        (let ((byte (ldb (byte 8 0) bits)))
          (declare (type (unsigned-byte 8) byte))
          (setf bits (ash bits -8))
          (fast-octet-out buffer byte)))
      8)))

#+sbcl
(eval-when (:compile-toplevel :execute)
  ;; this can't really be based on VERSION>= because the cutover to the new logic
  ;; did not occur exactly at a particular release.
  (when (= (length (sb-kernel:%simple-fun-arglist #'sb-impl::utf8->string-aref)) 3)
    (pushnew :old-sbcl-ef-logic *features*)))

(defun-inline fast-utf8-encode (string)
  #+(and sbcl old-sbcl-ef-logic)
  (sb-ext:string-to-octets string :external-format :utf-8)
  #+(and sbcl (not old-sbcl-ef-logic))
  (sb-kernel:with-array-data ((string string) (start 0) (end nil)
                              :check-fill-pointer t)
    ;; This avoids calling GET-EXTERNAL-FORMAT at runtime.
    (funcall (load-time-value
              (sb-impl::ef-string-to-octets-fun
               (sb-impl::get-external-format-or-lose :utf-8)))
             string start end 0 nil))
  #-sbcl
  (string-to-utf8-octets string))

;; The number of bytes to reserve to write a 'uint32' for the length of
;; a sub-message. In theory a uint32 should reserve 5 bytes,
;; but in submessage lengths can't, practically speaking, need that.
(defconstant +SUBMSG-LEN-SPACE-RESERVATION+ 4)

;; Convert a STRING to UTF-8 and write into BUFFER.
;; If the string is purely ASCII, no UTF-8 conversion occurs, and only one
;; pass over the string is required.
(declaim (ftype (function (string buffer) (values (unsigned-byte 32) &optional))
                encode-string))
(defun encode-string (string buffer)
  (declare #.$optimize-serialization)
  ;; The string doesn't technically have to be SIMPLE to allow the single-pass
  ;; optimization but I didn't feel like adding more hair.
  (when (simple-string-p string)
    (let* ((strlen (length string))
           (within-block-p
             (buffer-ensure-space buffer (+ strlen +SUBMSG-LEN-SPACE-RESERVATION+))))
      (if within-block-p
          (macrolet ((scan-contiguous (str-type)
                       `(when (< strlen #.(ash 1 28))
                          (with-bookmark (buffer)
                            (block ascii-scan
                              (let* ((block (buffer-block buffer))
                                     (prefix-len
                                       (if (< strlen 128)
                                           (let ((idx (buffer-index buffer)))
                                             (setf (aref block idx) strlen
                                                   (buffer-index buffer) (i+ idx 1))
                                             1)
                                           (fast-encode-uint32 strlen buffer)))
                                     (out-idx (buffer-index buffer)))
                                (declare (type (simple-array octet-type 1) block)
                                         (type ,str-type string)
                                         (type array-index out-idx)
                                         #+(and sbcl (not dbg))
                                         (optimize (sb-c::insert-array-bounds-checks 0)))
                                (dotimes (i strlen)
                                  (let ((code (char-code (aref string i))))
                                    (unless (< code 128)
                                      (return-from ascii-scan))
                                    (setf (aref block out-idx) code)
                                    (iincf out-idx)))
                                (setf (buffer-index buffer) out-idx)
                                (return-from encode-string
                                  (i+ prefix-len strlen))))))))
            ;; On SBCL with sb-unicode, SIMPLE-BASE-STRING elements are strictly
            ;; 7-bit ASCII (0..127), so all STRLEN bytes can be bulk-copied
            ;; directly into the current buffer block without per-char checks.
            #+(and sbcl sb-unicode)
            (typecase string
              (simple-base-string
               (when (< strlen #.(ash 1 28))
                 (let ((block (buffer-block buffer)))
                   (declare (type (simple-array octet-type 1) block)
                            #+(and sbcl (not dbg))
                            (optimize (sb-c::insert-array-bounds-checks 0)))
                   (if (< strlen 128)
                       (let* ((idx (buffer-index buffer))
                              (payload-idx (i+ idx 1)))
                         (setf (aref block idx) strlen)
                         (sb-kernel:%byte-blt string 0 block payload-idx strlen)
                         (setf (buffer-index buffer) (i+ payload-idx strlen))
                         (return-from encode-string (i+ strlen 1)))
                       (let* ((prefix-len (fast-encode-uint32 strlen buffer))
                              (payload-idx (buffer-index buffer)))
                         (sb-kernel:%byte-blt string 0 block payload-idx strlen)
                         (setf (buffer-index buffer) (i+ payload-idx strlen))
                         (return-from encode-string (i+ prefix-len strlen)))))))
              ((simple-array character (*))
               (scan-contiguous (simple-array character (*)))))
            #-(and sbcl sb-unicode)
            (scan-contiguous simple-string))
          ;; Multi-block simple-string fallback when the string spans a block boundary.
          (macrolet ((scan-multi-block (str-type)
                       `(with-bookmark (buffer)
                          (block ascii-scan
                            (let ((prefix-len (fast-encode-uint32 strlen buffer)))
                              (declare (type ,str-type string))
                              (dotimes (i strlen)
                                (let ((code (char-code (aref string i))))
                                  (unless (< code 128)
                                    (return-from ascii-scan))
                                  (fast-octet-out buffer code)))
                              (return-from encode-string
                                (i+ prefix-len strlen)))))))
            #+(and sbcl sb-unicode)
            (typecase string
              (simple-base-string
               (scan-multi-block simple-base-string))
              ((simple-array character (*))
               (scan-multi-block (simple-array character (*)))))
            #-(and sbcl sb-unicode)
            (scan-multi-block simple-string)))))
  ;; Todo: If UTF-8 encoding is needed, it should be doable without an intermediate
  ;; temporary vector of octets, but the SBCL interface doesn't allow a caller-supplied
  ;; buffer, and the performance of Babel is pretty bad relative to native routines.
  (let* ((octets (the (simple-array octet-type (*)) (fast-utf8-encode string)))
         (len (length octets)))
    (buffer-ensure-space buffer (+ len +SUBMSG-LEN-SPACE-RESERVATION+))
    (incf len (fast-encode-uint32 len buffer)) ; LEN is now the resultant len
    (fast-octets-out buffer octets)
    len))

(defun encode-octets (octets buffer)
  (declare #.$optimize-serialization)
  (declare (type (array (unsigned-byte 8)) octets))
  (let ((len (length octets)))
    (buffer-ensure-space buffer (+ len +SUBMSG-LEN-SPACE-RESERVATION+))
    (incf len (encode-uint32 len buffer))
    (fast-octets-out buffer octets)
    len))

(defun decode-string (buffer index)
  "Decodes the next UTF-8 encoded string in the buffer at the given index.
   Returns both the decoded string and the new index into the buffer.
   Watch out, this function turns off all type checking and array bounds checking."
  (declare #.$optimize-serialization)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (array-index index))
  (multiple-value-bind (len idx)
      (decode-uint32 buffer index)
    (declare (type (unsigned-byte 32) len)
             (type fixnum idx))
    (when (> len (i- (length buffer) idx))
      (protobuf-error "String length ~D exceeds remaining buffer length ~D"
                      len (i- (length buffer) idx)))
    (values #+sbcl
            (let ((str (make-array len :element-type 'base-char)))
              (do ((src-idx (i+ idx len -1) (1- src-idx))
                   (dst-idx (1- len) (1- dst-idx)))
                  ((< dst-idx 0) str)
                (let ((byte (aref buffer src-idx)))
                  (if (< byte 128)
                      (setf (aref str dst-idx) (code-char byte))
                      (return
                        (sb-impl::utf8->string-aref buffer idx (i+ idx len)
                                                    #-old-sbcl-ef-logic nil))))))
            #-sbcl
            (utf8-octets-to-string buffer :start idx :end (i+ idx len))
            (i+ idx len))))

(defun decode-octets (buffer index)
  "Decodes the next octets in the buffer at the given index.
   Returns both the decoded value and the new index into the buffer.
   Watch out, this function turns off all type checking and array bounds checking."
  (declare #.$optimize-serialization)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (array-index index))
  (multiple-value-bind (len idx)
      (decode-uint32 buffer index)
    (declare (type (unsigned-byte 32) len)
             (type fixnum idx))
    (values (subseq buffer idx (i+ idx len)) (i+ idx len))))


;;; Wire-level lengths
;;; These are called at the lowest level, so arg types are assumed to be correct

#+(and sbcl 64-bit)
;; The SBCL code is faster by a factor of 6 than the generic code.
;; This is not very SBCL-specific other than a trick involving 'truly-the'.
(macrolet ((length-per-bits ()
             ;; A is indexed by bit number (0-based) of the highest 1 bit.
             (loop with a = (make-array 64 :element-type '(unsigned-byte 8))
                   for i from 1 to 64 ; I is the number of 1 bits
                   do (setf (aref a (1- i)) (ceiling i 7))
                   finally (return a))))
  (defun length32 (val)
    (declare (fixnum val) #.$optimize-serialization)
    (if (zerop val)
        1
        (aref (length-per-bits) (1- (integer-length (logand val (1- (ash 1 32))))))))
  ;; I didn't feel like pedantically defining separate variations on 'length64'
  ;; to accept signed or unsigned, so I just cheat and say that the number is signed-byte 64.
  ;; By doing that, any bignum is acceptable.
  (defun length64 (val)
    (declare (integer val) #.$optimize-serialization)
    (if (zerop val)
        1
        (aref (length-per-bits)
              (1- (integer-length (logand (sb-ext:truly-the (signed-byte 64) val)
                                          sb-vm::most-positive-word)))))))

#-(and sbcl 64-bit)
(defmacro gen-length (bits)
  "Generate 32- or 64-bit versions of integer length functions."
  (assert (and (plusp bits) (zerop (mod bits 8))))
  (let* (;; Given bits, can we use fixnums safely?
         (fixnump (<= bits (integer-length most-negative-fixnum)))
         (ash (if fixnump 'iash 'ash))
         (zerop-val (if fixnump '(i= val 0) '(zerop val))))
    `(defun ,(fintern "~A~A" 'length bits)
         (input &aux (val (logand input ,(1- (ash 1 bits)))))
       ,(format nil "Returns the length that 'val' will take when encoded as a ~A-bit integer." bits)
       (declare #.$optimize-serialization)
       (declare (type (or (unsigned-byte ,bits) (signed-byte ,bits)) input)
                (type (unsigned-byte ,bits) val))
       (let ((size 0))
         (declare (type fixnum size))
         (loop do (progn
                    (setq val (,ash val -7))
                    (iincf size))
               until ,zerop-val)
         size))))

#-(and sbcl 64-bit)
(progn
  (gen-length 32)
  (gen-length 64))

;;; Skipping elements
;;; This is called at the lowest level, so arg types are assumed to be correct

(declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) array-index array-index)
                          (values (unsigned-byte 32) array-index))
                decode-uint32-bounded)
         (inline decode-uint32-bounded))
(defun decode-uint32-bounded (buffer index bound)
  "Decode a uint32 varint from BUFFER at INDEX without reading at or past BOUND.
   Signals PROTOBUF-ERROR on truncation or varints exceeding 10 bytes."
  (declare #.$optimize-serialization)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type array-index index bound))
  (let ((idx index)
        (val 0)
        (shift 0))
    (declare (type array-index idx)
             (type (unsigned-byte 32) val)
             (type (integer 0 70) shift))
    (loop repeat 10
          do (when (i>= idx bound)
               (protobuf-error
                "Truncated varint while skipping field: reached limit ~D"
                bound))
             (let ((byte (aref buffer idx)))
               (declare (type (unsigned-byte 8) byte))
               (iincf idx)
               (when (i< shift 32)
                 (setf val (ldb (byte 32 0)
                                (logior val (ash (ilogand byte #x7f) shift)))))
               (when (i< byte 128)
                 (return (values val idx)))
               (iincf shift 7))
          finally
            (protobuf-error
             "Malformed varint exceeds 10 bytes while skipping field"))))

(defun skip-element (buffer index tag &optional (limit (length buffer)))
  "Skip an element in BUFFER at INDEX whose wire type is given by TAG,
   bounded by LIMIT (clamped to the buffer length).
   Returns the new index in the buffer.
   Watch out, this function turns off all type checking and all array bounds checking."
  (declare #.$optimize-serialization)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type array-index index limit)
           (type (unsigned-byte 32) tag))
  (let* ((buf-len (length buffer))
         (bound (if (i< limit buf-len) limit buf-len)))
    (declare (type array-index buf-len bound))
    (case (ilogand tag #x7)
      ((#.$wire-type-varint)
       (let ((idx index))
         (declare (type array-index idx))
         (loop repeat 10
               do (when (i>= idx bound)
                    (protobuf-error
                     "Truncated varint while skipping field: reached limit ~D"
                     bound))
                  (let ((byte (aref buffer idx)))
                    (declare (type (unsigned-byte 8) byte))
                    (iincf idx)
                    (when (i< byte 128)
                      (return idx)))
               finally
                 (protobuf-error
                  "Malformed varint exceeds 10 bytes while skipping field"))))
      ((#.$wire-type-string)
       (multiple-value-bind (len idx)
           (decode-uint32-bounded buffer index bound)
         (declare (type (unsigned-byte 32) len)
                  (type array-index idx))
         (when (> len (i- bound idx))
           (protobuf-error "Skipped field length ~D exceeds remaining buffer length ~D"
                           len (i- bound idx)))
         (i+ idx len)))
      ((#.$wire-type-32bit)
       (when (i< (i- bound index) 4)
         (protobuf-error "Truncated 32-bit field while skipping: reached limit ~D" bound))
       (i+ index 4))
      ((#.$wire-type-64bit)
       (when (i< (i- bound index) 8)
         (protobuf-error "Truncated 64-bit field while skipping: reached limit ~D" bound))
       (i+ index 8))
      ((#.$wire-type-start-group)
       (with-recursion-depth-limit
         (loop (multiple-value-bind (new-tag idx)
                   (decode-uint32-bounded buffer index bound)
                 (cond ((not (i= (ilogand new-tag #x7) $wire-type-end-group))
                        ;; If it's not the end of a group, skip the next element
                        (setq index (skip-element buffer idx new-tag bound)))
                       ;; If it's the end of the expected group, we're done
                       ((i= (i- tag $wire-type-start-group) (i- new-tag $wire-type-end-group))
                        (return idx))
                       (t
                        (assert (i= (i- tag $wire-type-start-group)
                                    (i- new-tag $wire-type-end-group))
                                ()
                                "Couldn't find a matching end group tag")))))))
      (t index))))
