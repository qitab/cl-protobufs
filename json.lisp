;;; Copyright 2020 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

(defpackage #:cl-protobufs.json
  (:use #:cl
        #:cl-protobufs)
  ;; Shadow fmt from cl-protobufs text-format so ~/cl-protobufs.json:fmt/
  ;; can coexist with ~/cl-protobufs:fmt/.
  (:shadow #:fmt)
  (:export #:print-json
           #:parse-json
           #:fmt))

(in-package #:cl-protobufs.implementation)

;;; This file implements the protobuf JSON parser and printer.
;;; The exported symbols are parse-json and print-json.

(defun-inline special-json-p (type)
  "Check if the message TYPE has a special JSON mapping."
  (if (member type '(cl-protobufs.google.protobuf:any
                     cl-protobufs.google.protobuf:timestamp
                     cl-protobufs.google.protobuf:duration
                     cl-protobufs.google.protobuf:struct
                     cl-protobufs.google.protobuf:value
                     cl-protobufs.google.protobuf:field-mask
                     cl-protobufs.google.protobuf:list-value
                     cl-protobufs.google.protobuf:bool-value
                     cl-protobufs.google.protobuf:string-value
                     cl-protobufs.google.protobuf:bytes-value
                     cl-protobufs.google.protobuf:double-value
                     cl-protobufs.google.protobuf:float-value
                     cl-protobufs.google.protobuf:int32-value
                     cl-protobufs.google.protobuf:int64-value
                     cl-protobufs.google.protobuf:u-int32-value
                     cl-protobufs.google.protobuf:u-int64-value))
      t
      nil))

(defun write-newline-and-indent (stream count)
  "Write a newline followed by COUNT spaces to STREAM."
  (declare (type stream stream)
           (type fixnum count))
  (write-char #\Newline stream)
  (loop repeat count
        do (write-char #\Space stream)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (#+sbcl sb-ext:defglobal #-sbcl defvar *json-escapes*
    '((#\" . #\") (#\\ . #\\) (#\/ . #\/)
      (#\b . #\Backspace) (#\f . #\Page)
      (#\n . #\Newline) (#\r . #\Return)
      (#\t . #\Tab))
    "Alist mapping RFC 8259 JSON escape characters after '\\' to their decoded characters."))

(defun write-json-escaped-string (value stream)
  "Write STRING VALUE to STREAM enclosed in double quotes with RFC 8259 JSON escaping."
  (declare (type string value)
           (type stream stream))
  (write-char #\" stream)
  (let ((len (length value))
        (start 0))
    (declare (type fixnum len start))
    (dotimes (i len)
      (let ((ch (char value i)))
        (when (or (char= ch #\")
                  (char= ch #\\)
                  (< (char-code ch) 32))
          (when (i> i start)
            (write-string value stream :start start :end i))
          (setf start (i+ i 1))
          (let ((esc (car (rassoc ch '#.*json-escapes*))))
            (cond (esc
                   (write-char #\\ stream)
                   (write-char esc stream))
                  (t
                   (let ((code (char-code ch)))
                     (write-string "\\u00" stream)
                     (write-char (char-downcase (digit-char (ash code -4) 16)) stream)
                     (write-char (char-downcase (digit-char (logand code #xf) 16)) stream))))))))
    (when (i< start len)
      (write-string value stream :start start :end len)))
  (write-char #\" stream))

(defun print-json (object &key (pretty-print-p t) (stream *standard-output*)
                          (camel-case-p t) (numeric-enums-p nil))
  "Prints a protocol buffer message to a stream in JSON format. The parameters
CAMEL-CASE-P and NUMERIC-ENUMS-P implement optional JSON printing options:
https://developers.google.com/protocol-buffers/docs/proto3#json_options.

Parameters:
  OBJECT: The protocol buffer message to print.
  PRETTY-PRINT-P: When true, generate line breaks and other human readable output
    in the json. When false, replace line breaks with spaces.
  STREAM: The stream to print to.
  CAMEL-CASE-P: If true print proto field names in camelCase.
  NUMERIC-ENUMS-P: If true, use enum numeric values rather than names."
  (let ((*print-circle* nil)
        (*print-pretty* nil)
        (*print-base* 10)
        (*print-radix* nil))
    (print-json-impl object (when pretty-print-p 0) stream camel-case-p numeric-enums-p
                     nil)))

(defun print-json-impl (object indent stream camel-case-p numeric-enums-p
                        spliced-p)
  "Prints a protocol buffer message to a stream in JSON format.
Parameters:
  OBJECT: The protocol buffer message to print.
  INDENT: Indent the output by INDENT spaces. If INDENT is NIL, then the
    output will not be pretty-printed.
  STREAM: The stream to print to.
  CAMEL-CASE-P: If true print proto field names in camelCase.
  NUMERIC-ENUMS-P: If true, use enum numeric values rather than names.
  SPLICED-P: Prints a protocol buffer object inside of the printing
    of another protocol buffer object as if they were spliced
    together. Currently only happens while printing a well-known-type.
    This happens because we have to print the well-known-type metadata.
    Example using Any well known type:
      {
        \"url\": \"type.googleapis.com/google.protobuf.Struct\",
        contained-proto
      }"
  (let* ((type (type-of object))
         (message (find-message-descriptor type :error-p t)))
    ;; If TYPE has a special JSON mapping, use that.
    (when (special-json-p type)
      (print-special-json object type stream indent camel-case-p numeric-enums-p)
      (return-from print-json-impl))
    (let ((child-indent (and indent (i+ indent 2)))
          (elem-indent (and indent (i+ indent 4))))
      (unless spliced-p
        (write-char #\{ stream))
      ;; Boolean that tracks if a field is printed. Used for printing commas
      ;; correctly. If this object is spliced into an existing JSON object, then
      ;; a field has been already printed, so always print a comma.
      (let ((field-printed spliced-p))
        (dolist (field (proto-fields message))
          (let ((slot (proto-external-field-name field))
                (kind (proto-kind field)))
            (when (if (eq kind :extends)
                      (has-extension object slot)
                      (has-field object slot))
              (let* ((name (if camel-case-p
                               (proto-json-name field)
                               (proto-name field)))
                     (ftype (proto-class field))
                     (value (if (eq kind :extends)
                                (get-extension object slot)
                                (proto-slot-value object slot))))
                (if field-printed
                    (write-char #\, stream)
                    (setf field-printed t))
                (when child-indent
                  (write-newline-and-indent stream child-indent))
                (write-char #\" stream)
                (write-string name stream)
                (if child-indent
                    (write-string "\": " stream)
                    (write-string "\":" stream))
                (if (not (eq (proto-label field) :repeated))
                    (print-field-to-json value ftype child-indent
                                         stream camel-case-p numeric-enums-p)
                    (let ((repeated-printed nil))
                      (write-char #\[ stream)
                      (doseq (v value)
                        (if repeated-printed
                            (write-char #\, stream)
                            (setf repeated-printed t))
                        (when elem-indent
                          (write-newline-and-indent stream elem-indent))
                        (print-field-to-json v ftype elem-indent
                                             stream camel-case-p numeric-enums-p))
                      (when child-indent
                        (write-newline-and-indent stream child-indent))
                      (write-char #\] stream)))))))
        (dolist (oneof (proto-oneofs message))
          (let* ((oneof-data (slot-value object (oneof-descriptor-internal-name oneof)))
                 (set-field (oneof-set-field oneof-data)))
            (when set-field
              (let* ((field-desc (aref (oneof-descriptor-fields oneof) set-field))
                     (ftype (proto-class field-desc))
                     (value (oneof-value oneof-data))
                     (name (if camel-case-p
                               (proto-json-name field-desc)
                               (proto-name field-desc))))
                (if field-printed
                    (write-char #\, stream)
                    (setf field-printed t))
                (when child-indent
                  (write-newline-and-indent stream child-indent))
                (write-char #\" stream)
                (write-string name stream)
                (if child-indent
                    (write-string "\": " stream)
                    (write-string "\":" stream))
                (print-field-to-json value ftype child-indent
                                     stream camel-case-p numeric-enums-p))))))
      (when indent
        (write-newline-and-indent stream indent))
      (write-char #\} stream))))

(defun print-field-to-json (value type indent stream camel-case-p numeric-enums-p)
  "Print a field to JSON format.

 Parameters:
  VALUE: The value held by the field
  TYPE: The proto-class slot of the field.
  INDENT: If non-nil, the amount to indent when pretty-printing.
  STREAM: The stream to print to.
  CAMEL-CASE-P: Passed recursively to PRINT-JSON.
  NUMERIC-ENUMS-P: Passed recursively to PRINT-ENUM-TO-JSON and PRINT-JSON."
  (let (descriptor)
    (cond
      ((scalarp type)
       (print-scalar-to-json value type stream))
      ((find-message-descriptor type)
       (print-json-impl value indent stream camel-case-p numeric-enums-p nil))
      ((find-enum-descriptor type)
       (print-enum-to-json value type stream numeric-enums-p))
      ((setf descriptor (find-map-descriptor type))
       (print-map-to-json value descriptor indent
                          stream camel-case-p numeric-enums-p)))))

(defun print-scalar-to-json (value type stream)
  "Print scalar VALUE of type TYPE to STREAM."
  (declare (type stream stream))
  (ecase type
    ((int32 fixed32 uint32 sfixed32 sint32)
     (princ value stream))
    ((int64 fixed64 uint64 sfixed64 sint64)
     (format stream "\"~A\"" value))
    ((float double-float)
     (format stream "~F" value))
    ((string)
     (write-json-escaped-string value stream))
    ((boolean)
     (write-string (if value "true" "false") stream))
    ((byte-vector)
     (write-char #\" stream)
     (cl-base64:usb8-array-to-base64-stream value stream)
     (write-char #\" stream))))

(defun print-enum-to-json (value type stream numeric-enums-p)
  "Print an enum VALUE of type TYPE to STREAM. If NUMERIC-ENUMS-P, then print the enums value
rather than its name."
  (declare (type stream stream))
  (when (eql type 'cl-protobufs.google.protobuf:null-value)
    (write-string "null" stream)
    (return-from print-enum-to-json))
  (if numeric-enums-p
      (princ (enum-keyword-to-int type value) stream)
      (let ((json-str (enum-keyword-to-json type value)))
        (if json-str
            (write-string json-str stream)
            (let ((int-val (or (and (integerp value) value)
                               (enum-keyword-to-int type value)
                               (and (symbolp value)
                                    (let* ((name (symbol-name value))
                                           (dash (position #\- name :from-end t)))
                                      (and dash (parse-integer name :start (1+ dash)
                                                               :junk-allowed t)))))))
              (if int-val
                  (princ int-val stream)
                  (format stream "\"~A\"" (the string (enum-name->proto value)))))))))

(defun print-map-to-json (value map-descriptor indent stream camel-case-p numeric-enums-p)
  "Print a map type to JSON.

Parameters:
  VALUE: The hash-table to print.
  MAP-DESCRIPTOR: The map-descriptor of the map.
  INDENT: If non-nil, the amount to indent when pretty-printing.
  STREAM: The stream to print to.
  CAMEL-CASE-P, NUMERIC-ENUMS-P: passed recursively to PRINT-FIELD-TO-JSON."
  (declare (type stream stream))
  (write-char #\{ stream)
  (let ((pair-printed nil)
        (child-indent (and indent (i+ indent 2)))
        (key-type (proto-key-type map-descriptor))
        (val-type (proto-value-type map-descriptor)))
    (loop for k being the hash-key of value using (hash-value v)
          do (if pair-printed
                 (write-char #\, stream)
                 (setf pair-printed t))
             (when child-indent
               (write-newline-and-indent stream child-indent))
             (cond ((eq key-type 'string)
                    (write-json-escaped-string k stream))
                   ((eq key-type 'boolean)
                    (write-string (if k "\"true\"" "\"false\"") stream))
                   (t
                    (format stream "\"~A\"" k)))
             (if child-indent
                 (write-string ": " stream)
                 (write-char #\: stream))
             (print-field-to-json v val-type child-indent
                                  stream camel-case-p numeric-enums-p)))
  (when indent
    (write-newline-and-indent stream indent))
  (write-char #\} stream))

;;; Parse objects that were serialized using JSON format.

(defun build-json-field-map (msg-desc)
  "Build a hash table mapping JSON and proto field names to field-descriptors for MSG-DESC."
  (let ((table (make-hash-table :test #'equal)))
    (flet ((put (key field)
             (when (and key (plusp (length key)) (not (gethash key table)))
               (setf (gethash key table) field))))
      ;; Precedence matches (or (find-field-descriptor msg-desc name)
      ;;                        (find-field-descriptor-by-json-name msg-desc name)).
      (dolist (field (proto-fields msg-desc))
        (put (proto-name field) field)
        (put (proto-qualified-name field) field))
      (dolist (oneof (proto-oneofs msg-desc))
        (loop for field across (oneof-descriptor-fields oneof)
              do (put (proto-name field) field)
                 (put (proto-qualified-name field) field)))
      (dolist (field (proto-fields msg-desc))
        (put (proto-json-name field) field))
      (dolist (oneof (proto-oneofs msg-desc))
        (loop for field across (oneof-descriptor-fields oneof)
              do (put (proto-json-name field) field))))
    table))

(defun-inline json-field-map (msg-desc)
  "Return the cached name-to-field-descriptor hash table for MSG-DESC."
  (or (proto-json-field-map msg-desc)
      (setf (proto-json-field-map msg-desc)
            (build-json-field-map msg-desc))))

(defun unescape-json-chars (stream output)
  "Read a JSON escape sequence after '\\' from STREAM and write character(s) to OUTPUT."
  (declare (type stream stream output))
  (let ((esc (read-char stream nil)))
    (unless esc
      (protobuf-error "End of stream reached while reading JSON escape at position ~D"
                      (file-position stream)))
    (let ((ch (cdr (assoc esc '#.*json-escapes*))))
      (when ch
        (write-char ch output)
        (return-from unescape-json-chars)))
    (unless (char= esc #\u)
      (protobuf-error "Invalid JSON escape character ~S at position ~D"
                      esc (file-position stream)))
    (let ((code (read-fixed-hex-digits stream 4)))
      (declare (type (unsigned-byte 16) code))
      (cond ((<= #xD800 code #xDBFF)
             (unless (and (eql (read-char stream nil) #\\)
                          (eql (read-char stream nil) #\u))
               (protobuf-error
                "Unpaired UTF-16 high surrogate \\u~4,'0X at position ~D"
                code (file-position stream)))
             (let ((low (read-fixed-hex-digits stream 4)))
               (declare (type (unsigned-byte 16) low))
               (unless (<= #xDC00 low #xDFFF)
                 (protobuf-error
                  "Invalid UTF-16 low surrogate \\u~4,'0X after \\u~4,'0X at position ~D"
                  low code (file-position stream)))
               #.(if (>= char-code-limit #x110000)
                     '(write-char
                       (code-char (+ #x10000 (ash (- code #xD800) 10) (- low #xDC00)))
                       output)
                     '(progn
                        (write-char (code-char code) output)
                        (write-char (code-char low) output)))))
            ((<= #xDC00 code #xDFFF)
             (protobuf-error "Unpaired UTF-16 low surrogate \\u~4,'0X at position ~D"
                             code (file-position stream)))
            (t
             (write-char (code-char code) output))))))

(defun parse-json-string (stream)
  "Parse an RFC 8259 double-quoted JSON string from STREAM and skip trailing whitespace."
  (declare (type stream stream))
  (let ((ch0 (read-char stream nil)))
    (unless (eql ch0 #\")
      (if ch0
          (progn
            (unread-char ch0 stream)
            (protobuf-error "Expected '\"' to start JSON string, found ~S at position ~D"
                            ch0 (file-position stream)))
          (protobuf-error
           "Unexpected end of stream while expecting JSON string at position ~D"
           (file-position stream)))))
  (prog1
      (with-compact-output-to-string (s)
        (loop for ch = (or (read-char stream nil)
                           (protobuf-error
                            "Unexpected end of stream while reading JSON string at position ~D"
                            (file-position stream)))
              until (char= ch #\")
              do (cond ((char= ch #\\)
                        (unescape-json-chars stream s))
                       ((< (char-code ch) #x20)
                        (protobuf-error
                         "Unescaped control character ~S in JSON string at position ~D"
                         ch (file-position stream)))
                       (t
                        (write-char ch s)))))
    (skip-whitespace stream)))

(defun expect-json-string (stream expected)
  "Read a JSON string from STREAM and signal PROTOBUF-ERROR unless it equals EXPECTED."
  (declare (type stream stream))
  (let ((str (parse-json-string stream)))
    (if (string= str expected)
        str
        (protobuf-error "No ~S found at position ~D" expected (file-position stream)))))

(defun parse-json (type
                   &key (stream *standard-input*) ignore-unknown-fields-p)
  "Parses JSON text into a protobuf messsage of type TYPE.

Parameters:
  TYPE: The object type as a symbol.
  STREAM: The stream to read from.
  IGNORE-UNKNOWN-FIELDS-P: If true, then skip fields which are not defined in the
    message TYPE descriptor. Otherwise, throw an error."
  (declare (type symbol type))
  (let ((message (find-message-descriptor type :error-p t))
        (*parse-comments* nil))
    (with-top-level-recursion-limit
      (parse-json-impl message stream ignore-unknown-fields-p nil))))

(defun parse-json-impl (msg-desc stream ignore-unknown-fields-p spliced-p)
  "Parse a JSON formatted message with descriptor MSG-DESC from STREAM. If IGNORE-UNKNOWN-FIELDS-P
is true, then skip fields which are not defined in MSG-DESC. Otherwise, throw an error. If
SPLICED-P is true, then do not attempt to parse an opening bracket."
  (declare (type message-descriptor msg-desc))
  (let ((msg-class (proto-class msg-desc)))
    (when (special-json-p msg-class)
      (return-from parse-json-impl
        (parse-special-json msg-class stream ignore-unknown-fields-p)))
    (let ((object (funcall (get-constructor-name msg-class)))
          (field-map (json-field-map msg-desc)))
      (unless spliced-p
        (expect-char stream #\{)
        (when (eql (peek-char nil stream nil) #\})
          (expect-char stream #\})
          (return-from parse-json-impl object)))
      (loop
        (let* ((name (parse-json-string stream))
               (field (gethash name field-map))
               (type (and field (proto-class field)))
               (slot (and field (proto-external-field-name field))))
          (expect-char stream #\:)
          (if (null field)
              ;; If FIELD is null, then we assume that MSG-DESC describes a
              ;; different version of the proto on the wire which doesn't
              ;; have FIELD, and continue.
              (if ignore-unknown-fields-p
                  (skip-json-value stream)
                  (error 'unknown-field-type
                         :format-control "unknown field ~S encountered in message ~S"
                         :format-arguments (list name msg-desc)))
              (let (val error-p null-p)
                (cond
                  ((eql (peek-char nil stream nil) #\n)
                   (expect-token-or-string stream "null")
                   (setf null-p t))
                  ((eq (proto-label field) :repeated)
                   (expect-char stream #\[)
                   (let* ((vector-p (eq (proto-container field) :vector))
                          (extends-p (eq (proto-kind field) :extends))
                          (vec (when (and vector-p slot)
                                 (if extends-p
                                     (get-extension object slot)
                                     (proto-slot-value object slot)))))
                     (unless (eql (peek-char nil stream nil) #\])
                       (loop
                         (multiple-value-bind (data err)
                             (parse-value-from-json
                              type :stream stream
                              :ignore-unknown-fields-p ignore-unknown-fields-p)
                           (cond (err (setf error-p t))
                                 ((not vector-p)
                                  (push data val))
                                 (vec
                                  (vector-push-extend data vec))))
                         (if (eql (peek-char nil stream nil) #\,)
                             (expect-char stream #\,)
                             (return))))
                     (expect-char stream #\])
                     (setf val (if vector-p vec (nreverse val)))))
                  (t
                   (multiple-value-setq (val error-p)
                     (parse-value-from-json type
                                            :stream stream
                                            :ignore-unknown-fields-p ignore-unknown-fields-p))))
                (cond
                  (null-p nil)
                  (error-p
                   (unknown-field-type type field msg-desc)
                   (return-from parse-json-impl))
                  ((eq (proto-kind field) :map)
                   (dolist (pair val)
                     (setf (gethash (car pair) (proto-slot-value object slot))
                           (cdr pair))))
                  ((eq (proto-kind field) :extends)
                   (when slot
                     (set-extension object slot val)))
                  ;; Non-extension :vector elements were already appended above.
                  ((eq (proto-container field) :vector))
                  (t
                   (when slot
                     (setf (proto-slot-value object slot) val)))))))
        (if (eql (peek-char nil stream nil) #\,)
            (expect-char stream #\,)
            (progn
              (expect-char stream #\})
              (return-from parse-json-impl object)))))))

(defun parse-json-int-map-key (string key-type stream)
  "Parse JSON map key STRING as a base-10 integer of protobuf KEY-TYPE from STREAM."
  (let* ((len (length string))
         (signed-p (not (member key-type '(uint32 fixed32 uint64 fixed64))))
         (valid-start (and (plusp len)
                           (or (digit-char-p (char string 0))
                               (and signed-p
                                    (char= (char string 0) #\-)
                                    (> len 1)
                                    (digit-char-p (char string 1)))))))
    (when valid-start
      (multiple-value-bind (val end) (parse-integer string :radix 10 :junk-allowed t)
        (when (and val (= end len) (typep val key-type))
          (return-from parse-json-int-map-key val))))
    (protobuf-error "Invalid ~A map key ~S at position ~D"
                    key-type string (file-position stream))))

(defun parse-value-from-json (type &key (stream *standard-input*) ignore-unknown-fields-p)
  "Parse a single JSON value of type TYPE from STREAM. IGNORE-UNKNOWN-FIELDS-P is passed
   to recursive calls to PARSE-JSON-IMPL."
  (let (desc)
    (cond ((scalarp type)
           (case type
             ((float) (parse-float stream))
             ((double-float) (parse-double stream :append-d0 t))
             ((string) (parse-json-string stream))
             ((boolean)
              (let ((token (parse-token stream)))
                (cond ((string= token "true") t)
                      ((string= token "false") nil)
                      ;; Parsing failed, return T as a second
                      ;; value to indicate a failure.
                      (t (values nil t)))))
             ((byte-vector)
              (cl-base64:base64-string-to-usb8-array (parse-json-string stream)))
             ((uint32 fixed32 uint64 fixed64)
              (if (eql (peek-char nil stream nil) #\")
                  (let (ret)
                    (expect-char stream #\")
                    (setf ret (parse-unsigned-int stream))
                    (expect-char stream #\")
                    ret)
                  (parse-unsigned-int stream)))
             (otherwise
              (if (eql (peek-char nil stream nil) #\")
                  (let (ret)
                    (expect-char stream #\")
                    (setf ret (parse-signed-int stream))
                    (expect-char stream #\")
                    ret)
                  (parse-signed-int stream)))))
          ((setf desc (find-message-descriptor type))
           (with-recursion-depth-limit
             (parse-json-impl desc stream ignore-unknown-fields-p nil)))
          ((find-enum-descriptor type)
           (let* ((string-p (eql (peek-char nil stream nil) #\"))
                  (name (if string-p
                            (parse-json-string stream)
                            (parse-token stream '(#\-)))))
             ;; special handling for well known enum NullValue.
             (when (eql type 'cl-protobufs.google.protobuf:null-value)
               (if (string= name "null")
                   (return-from parse-value-from-json :null-value)
                   (protobuf-error
                    "~S is not a valid keyword for well-known enum NullValue" name)))
             (if string-p
                 ;; String names a keyword, custom json-name, or integer.
                 (enum-json-to-keyword type name)
                 ;; Unquoted token is an integer enum value.
                 (let ((val (and name (parse-integer name :junk-allowed t))))
                   (and val (enum-int-to-keyword type val))))))
          ;; In the case of maps, return a list of key-value pairs.
          ((setf desc (find-map-descriptor type))
           (expect-char stream #\{)
           (if (eql (peek-char nil stream nil) #\})
               (progn
                 (expect-char stream #\})
                 nil)
               (loop with pairs = ()
                     with key-type = (proto-key-type desc)
                     with val-type = (proto-value-type desc)
                     for raw-key = (parse-json-string stream)
                     for key = (cond ((eql key-type 'string) raw-key)
                                     ((eql key-type 'boolean)
                                      (cond ((string= raw-key "true") t)
                                            ((string= raw-key "false") nil)
                                            (t (protobuf-error
                                                "Invalid boolean map key ~S at position ~D"
                                                raw-key (file-position stream)))))
                                     (t
                                      (parse-json-int-map-key raw-key key-type stream)))
                     do (expect-char stream #\:)
                        (multiple-value-bind (val err)
                            (parse-value-from-json
                             val-type
                             :stream stream
                             :ignore-unknown-fields-p ignore-unknown-fields-p)
                          (when err
                            (return-from parse-value-from-json (values nil t)))
                          (push (cons key val) pairs))
                        (if (eql (peek-char nil stream nil) #\,)
                            (expect-char stream #\,)
                            (progn
                              (expect-char stream #\})
                              (return (nreverse pairs)))))))
          (t (values nil t)))))

(defun skip-json-value (stream)
  "Skip a single JSON value in STREAM. This can
be either an array, object, or primitive."
  (skip-whitespace stream)
  (case (peek-char nil stream nil)
    ((#\{) (skip-json-object stream))
    ((#\[) (skip-json-array stream))
    ((#\") (parse-json-string stream))
    (t
     (unless (parse-token stream '(#\- #\+))
       (protobuf-error "Unexpected JSON value at position ~D"
                       (file-position stream))))))

(defun skip-json-array (stream)
  "Skip a JSON array in STREAM."
  (with-recursion-depth-limit
    (expect-char stream #\[)
    (unless (eql (peek-char nil stream nil) #\])
      (loop do (skip-json-value stream)
               (if (eql (peek-char nil stream nil) #\,)
                   (expect-char stream #\,)
                   (return))))
    (skip-whitespace stream)
    (expect-char stream #\])))

(defun skip-json-object (stream)
  "Skip a JSON object in STREAM."
  (with-recursion-depth-limit
    (expect-char stream #\{)
    (unless (eql (peek-char nil stream nil) #\})
      (loop do (parse-json-string stream)
               (expect-char stream #\:)
               (skip-json-value stream)
               (if (eql (peek-char nil stream nil) #\,)
                   (expect-char stream #\,)
                   (return))))
    (skip-whitespace stream)
    (expect-char stream #\})))

;; Special JSON mappings for well known types below

(defun wrapper-message->type (type)
  "For a well known wrapper type TYPE, return the type being wrapped."
  (ecase type
    ((cl-protobufs.google.protobuf:bool-value) 'boolean)
    ((cl-protobufs.google.protobuf:string-value) 'string)
    ((cl-protobufs.google.protobuf:bytes-value) 'byte-vector)
    ((cl-protobufs.google.protobuf:double-value) 'double-float)
    ((cl-protobufs.google.protobuf:float-value) 'float)
    ((cl-protobufs.google.protobuf:int32-value) 'int32)
    ((cl-protobufs.google.protobuf:int64-value) 'int64)
    ((cl-protobufs.google.protobuf:u-int32-value) 'uint32)
    ((cl-protobufs.google.protobuf:u-int64-value) 'uint64)))


(defun print-special-json (object type stream indent camel-case-p numeric-enums-p)
  "For an OBJECT whose TYPE is a well-known type, print the object's special JSON mapping
to STREAM. INDENT, CAMEL-CASE-P, and NUMERIC-ENUMS-P are passed recursively to
PRINT-JSON-IMPL for any types."
  (declare (type symbol type))
  (case type
    ((cl-protobufs.google.protobuf:any)
     (let ((url (cl-protobufs.google.protobuf:any.type-url object))
           (packed-message (cl-protobufs.well-known-types:unpack-any object)))
       (format stream "{")
       (if indent
           (format stream "~%~V,0T\"url\": \"~A\"" (+ indent 2) url)
           (format stream "\"url\": \"~A\"" url))
       (if (special-json-p (type-of packed-message))
           ;; special handling for nested special json mapping within an ANY.
           (progn
             (if indent
                 (format stream ",~%~V,0T\"value\": " (+ indent 2))
                 (format stream ",\"value\":"))
             (print-special-json packed-message (type-of packed-message) stream
                                 (and indent (+ indent 2)) camel-case-p numeric-enums-p)
             (if indent
                 (format stream "~%~V,0T}" indent)
                 (format stream "}")))
           (print-json-impl packed-message indent stream camel-case-p
                            numeric-enums-p t))))
    ((cl-protobufs.google.protobuf:timestamp)
     (let* ((nsec (cl-protobufs.google.protobuf:timestamp.nanos object))
            (timestamp (local-time:unix-to-timestamp
                        (cl-protobufs.google.protobuf:timestamp.seconds object)
                        :nsec nsec))
            (prefix '((:year 4) #\- (:month 2) #\- (:day 2) #\T
                      (:hour 2) #\: (:min 2) #\: (:sec 2)))
            (suffix '(:gmt-offset-or-z))
            (format (cond ((= nsec 0) (append prefix suffix))
                          ((= (mod nsec 1000000) 0) (append prefix '(#\. (:msec 3)) suffix))
                          ((= (mod nsec 1000) 0) (append prefix '(#\. (:usec 6)) suffix))
                          (t (append prefix '(#\. (:nsec 9)) suffix)))))
       (format stream "~S" (local-time:format-timestring
                            nil timestamp
                            :format format
                            :timezone local-time:+utc-zone+))))
    ((cl-protobufs.google.protobuf:duration)
     (let ((seconds (cl-protobufs.google.protobuf:duration.seconds object))
           (nanos (cl-protobufs.google.protobuf:duration.nanos object)))
       (unless (eql (signum seconds) (signum nanos))
         (protobuf-error "Duration seconds ~D and nanos ~D must have the same sign."
                         seconds nanos))
       (format stream "\"~D.~V,VDs\"" seconds 9 #\0 (abs nanos))))
    ((cl-protobufs.google.protobuf:field-mask)
     (let ((paths (cl-protobufs.google.protobuf:field-mask.paths object)))
       (format stream "\"~{~a~^,~}\"" (mapcar (lambda (name)
                                            (camel-case-but-one name '(#\_)))
                                              paths))))
    ((cl-protobufs.google.protobuf:struct)
     (let ((field (%find-field-descriptor (find-message-descriptor type)
                                          'cl-protobufs.google.protobuf::%fields)))
       (print-map-to-json (cl-protobufs.google.protobuf:fields object)
                          (find-map-descriptor (proto-class field))
                          indent stream camel-case-p numeric-enums-p)))
    ((cl-protobufs.google.protobuf:list-value)
     (format stream "[")
     (loop for print-comma-p = nil then t
           for value in (cl-protobufs.google.protobuf:values object)
           do (when print-comma-p (format stream ","))
              (when indent (format stream "~%~V,0T" (+ 2 indent)))
              (print-field-to-json value 'cl-protobufs.google.protobuf:value
                                   (and indent (+ indent 2))
                                   stream camel-case-p numeric-enums-p))
     (if indent
         (format stream "~%~V,0T]" indent)
         (format stream "]")))
    ((cl-protobufs.google.protobuf:value)
     (let* ((oneof-data (slot-value object 'cl-protobufs.google.protobuf::%kind))
            ;; The wkt Value consists of a single oneof, so the first oneof in the
            ;; descriptor's list is the one we are looking for.
            (oneof-desc (first (proto-oneofs (find-message-descriptor type))))
            (set-field (oneof-set-field oneof-data)))
       (unless set-field
         (protobuf-error
          "Message ~S must have a set 'kind' oneof as it has well-known-type 'Value'." object))
       (let* ((field (aref (oneof-descriptor-fields oneof-desc)
                           (oneof-set-field oneof-data)))
              (value (oneof-value oneof-data)))
         (print-field-to-json value (proto-class field)
                              indent stream camel-case-p numeric-enums-p))))
    ;; Otherwise, TYPE is a wrapper type.
    (t (if object
           (print-scalar-to-json (cl-protobufs.google.protobuf:value object)
                                 (wrapper-message->type type)
                                 stream)
           (format stream "null")))))

(defun parse-special-json (type stream ignore-unknown-fields-p)
  "Parse a well known type TYPE from STREAM. IGNORE-UNKNOWN-FIELDS-P is passed to recursive
calls to PARSE-JSON-IMPL."
  ;; If the stream starts with 'n', then the data is NULL. In which case, return NIL.
  ;; In all cases except the `Value` well-known-type, we return NIL. However, if TYPE is
  ;; GOOGLE:VALUE, then we return the wrapper enum that represents null as per the spec.
  (when (eql (peek-char nil stream nil) #\n)
    (expect-token-or-string stream "null")
    (return-from parse-special-json
      (and (eql type 'cl-protobufs.google.protobuf:value)
           (cl-protobufs.google.protobuf:make-value :null-value :null-value))))
  (case type
    ((cl-protobufs.google.protobuf:any)
     (expect-char stream #\{)
     (expect-json-string stream "url")
     (expect-char stream #\:)
     (let* ((type-url (parse-json-string stream))
            (type (cl-protobufs.well-known-types::resolve-type-url type-url)))
       (expect-char stream #\,)
       (if (not (special-json-p type))
           ;; Parse the remaining elements in the object into a new message, then pack that message.
           (cl-protobufs.well-known-types:pack-any
            (with-recursion-depth-limit
              (parse-json-impl (find-message-descriptor type :error-p t)
                               stream ignore-unknown-fields-p t)))
           ;; If URL names a well-known-type, then the next element in the object has key "VALUE",
           ;; and the value is the special JSON format. Parse that and close the object.
           (let (ret)
             (expect-json-string stream "value")
             (expect-char stream #\:)
             (setf ret (with-recursion-depth-limit
                         (parse-special-json type stream ignore-unknown-fields-p)))
             (expect-char stream #\})
             (cl-protobufs.well-known-types:pack-any ret)))))

    ((cl-protobufs.google.protobuf:timestamp)
     (let* ((timestring (parse-json-string stream))
            (timestamp (local-time:parse-rfc3339-timestring timestring)))
       (cl-protobufs.google.protobuf:make-timestamp
        :seconds (local-time:timestamp-to-unix timestamp)
        :nanos (local-time:nsec-of timestamp))))

    ;; Durations can feasibly have 64-bit seconds place, so parsing a float/double is lossy.
    ((cl-protobufs.google.protobuf:duration)
     (expect-char stream #\")
     (let ((seconds (parse-signed-int stream)))
       (case (peek-char nil stream nil)
         ;; Duration has no decimal component.
         ((#\s)
          (expect-char stream #\s)
          (expect-char stream #\")
          (cl-protobufs.google.protobuf:make-duration :seconds seconds))
         ((#\.)
          (expect-char stream #\.)
          ;; Parse the decimal part of the string, and convert to nanoseconds.
          (let ((remainder (parse-token stream)))
            (unless (and remainder
                         (plusp (length remainder))
                         (eql (char remainder (1- (length remainder))) #\s))
              (protobuf-error
               "Duration string ~S.~A does not end with \"s\" at position ~D"
               seconds remainder (file-position stream)))
            (expect-char stream #\")
            (let* ((decimals (subseq remainder 0 (1- (length remainder))))
                   ;; If there are more than 9 decimal points, trim to length 9.
                   (decimals (if (< 9 (length decimals))
                                 (subseq decimals 0 10)
                                 decimals))
                   (dec-length (length decimals)))
              (cl-protobufs.google.protobuf:make-duration
               :seconds seconds
               ;; Nanoseconds are in the range 0 through 999,999,999. Pad the decimal string
               ;; with 0s to make the string have total length 9.
               ;; Lastly, multiply by the sign of SECONDS, as NANOS and and SECONDS must
               ;; have the same sign.
               :nanos (* (if (= 0 seconds) 1 (signum seconds))
                         (parse-integer (concatenate 'string
                                                     decimals
                                                     (make-string (- 9 dec-length)
                                                                  :initial-element #\0))))))))
         (otherwise
          (protobuf-error "Invalid duration character ~S at position ~D"
                          (peek-char nil stream nil) (file-position stream))))))

    ;; Field masks are in the form \"camelCasePath1,path2,path3\". We need to first split,
    ;; then convert to proto field name format (lowercase, separated by underscore).
    ((cl-protobufs.google.protobuf:field-mask)
     (let ((camel-case-paths (split-string (parse-json-string stream)
                                                       :separators '(#\,))))
       (cl-protobufs.google.protobuf:make-field-mask
        :paths (mapcar (lambda (path) (nstring-downcase (uncamel-case path #\_)))
                       camel-case-paths))))

    ((cl-protobufs.google.protobuf:struct)
     (expect-char stream #\{)
     (when (eql (peek-char nil stream nil) #\})
       (expect-char stream #\})
       (return-from parse-special-json (cl-protobufs.google.protobuf:make-struct)))
     (loop with ret = (cl-protobufs.google.protobuf:make-struct)
           for key = (parse-json-string stream)
           do (expect-char stream #\:)
              (setf (cl-protobufs.google.protobuf:struct.fields-gethash key ret)
                    (parse-special-json 'cl-protobufs.google.protobuf:value
                                        stream ignore-unknown-fields-p))
              (if (eql (peek-char nil stream nil) #\,)
                  (expect-char stream #\,)
                  (progn
                    (expect-char stream #\})
                    (return ret)))))

    ((cl-protobufs.google.protobuf:list-value)
     (expect-char stream #\[)
     (when (eql (peek-char nil stream nil) #\])
       (expect-char stream #\])
       (return-from parse-special-json (cl-protobufs.google.protobuf:make-list-value)))
     (loop with ret = (cl-protobufs.google.protobuf:make-list-value)
           do (push (parse-special-json 'cl-protobufs.google.protobuf:value
                                        stream ignore-unknown-fields-p)
                    (cl-protobufs.google.protobuf:list-value.values ret))
              (if (eql (peek-char nil stream nil) #\,)
                  (expect-char stream #\,)
                  (progn
                    (expect-char stream #\])
                    (return ret)))))

    ((cl-protobufs.google.protobuf:value)
     (case (peek-char nil stream nil)
       ((#\{) (cl-protobufs.google.protobuf:make-value
               :struct-value
               (with-recursion-depth-limit
                 (parse-special-json 'cl-protobufs.google.protobuf:struct
                                     stream ignore-unknown-fields-p))))
       ((#\[) (cl-protobufs.google.protobuf:make-value
               :list-value
               (with-recursion-depth-limit
                 (parse-special-json 'cl-protobufs.google.protobuf:list-value
                                     stream ignore-unknown-fields-p))))
       ((#\") (cl-protobufs.google.protobuf:make-value :string-value (parse-json-string stream)))
       ((#\t)
        (expect-token-or-string stream "true")
        (cl-protobufs.google.protobuf:make-value :bool-value t))
       ((#\f)
        (expect-token-or-string stream "false")
        (cl-protobufs.google.protobuf:make-value :bool-value nil))
       ;; Otherwise, the value has type double.
       (t (cl-protobufs.google.protobuf:make-value
           :number-value (parse-double stream :append-d0 t)))))

    ;; Otherwise, the well known type is a wrapper type.
    (t (let ((object (funcall (get-constructor-name type)))
             (value (parse-value-from-json (wrapper-message->type type) :stream stream)))
         (setf (cl-protobufs.google.protobuf:value object) value)
         object))))

(defun cl-protobufs.json:fmt (stream proto colon-p at-sign-p &optional width &rest other-args)
  "Format command for protobufs
   ~/cl-protobufs.json:fmt/ emits a non-pretty-printed protobuf of PROTO to STREAM.
   ~@/cl-protobufs.json:fmt/ emits a pretty-printed protobuf of PROTO to STREAM.
   COLON-P and AT-SIGN-P are the usual for format directives.
   WIDTH and OTHER-ARGS are ignored."
  (declare (ignore width))
  (cond (other-args (protobuf-error
                     "FORMAT directive ~~/cl-protobufs.json:fmt/ takes only one argument."))
        (colon-p (protobuf-error
                  "FORMAT directive ~~/cl-protobufs.json:fmt/ does not take colons."))
        (t (print-json proto :stream stream :pretty-print-p at-sign-p))))
