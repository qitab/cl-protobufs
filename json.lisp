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
  (let ((*print-circle* nil))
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
    (unless spliced-p
      (format stream "{"))
    ;; Boolean that tracks if a field is printed. Used for printing commas
    ;; correctly. If this object is spliced into an existing JSON object, then
    ;; a field has been already printed, so always print a comma.
    (let ((field-printed spliced-p))
      (dolist (field (proto-fields message))
        (when (if (eq (proto-kind field) :extends)
                  (has-extension object (proto-external-field-name field))
                  (has-field object (proto-external-field-name field)))
          (let* ((name (if camel-case-p
                           (proto-json-name field)
                           (proto-name field)))
                 (type (proto-class field))
                 (value
                   (if (eq (proto-kind field) :extends)
                       (get-extension object (proto-external-field-name field))
                       (proto-slot-value object (proto-external-field-name field)))))
            (if field-printed
                (format stream ",")
                (setf field-printed t))
            (if indent
                (format stream "~%~V,0T\"~A\": " (+ indent 2) name)
                (format stream "\"~A\":" name))
            (if (not (eq (proto-label field) :repeated))
                (print-field-to-json value type (and indent (+ indent 2))
                                     stream camel-case-p numeric-enums-p)
                (let (repeated-printed)
                  (format stream "[")
                  (doseq (v value)
                    (if repeated-printed
                        (format stream ",")
                        (setf repeated-printed t))
                    (when indent (format stream "~%~V,0T" (+ indent 4)))
                    (print-field-to-json v type (and indent (+ indent 4))
                                         stream camel-case-p numeric-enums-p))
                  (if indent
                      (format stream "~%~V,0T]" (+ indent 2))
                      (format stream "]")))))))
      (dolist (oneof (proto-oneofs message))
        (let* ((oneof-data (slot-value object (oneof-descriptor-internal-name oneof)))
               (set-field (oneof-set-field oneof-data)))
          (when set-field
            (let* ((field-desc (aref (oneof-descriptor-fields oneof) set-field))
                   (type (proto-class field-desc))
                   (value (oneof-value oneof-data))
                   (name (if camel-case-p
                             (proto-json-name field-desc)
                             (proto-name field-desc))))
              (if field-printed
                  (format stream ",")
                  (setf field-printed t))
              (if indent
                  (format stream "~%~V,0T\"~A\": " (+ indent 2) name)
                  (format stream "\"~A\":" name))
              (print-field-to-json value type (and indent (+ indent 2))
                                   stream camel-case-p numeric-enums-p))))))
    (if indent
        (format stream "~%~V,0T}" indent)
        (format stream "}"))))

(defun print-field-to-json (value type indent stream camel-case-p numeric-enums-p)
  "Print a field to JSON format.

 Parameters:
  VALUE: The value held by the field
  TYPE: The proto-class slot of the field.
  INDENT: If non-nil, the amount to indent when pretty-printing.
  STREAM: The stream to print to.
  CAMEL-CASE-P: Passed recursively to PRINT-JSON.
  NUMERIC-ENUMS-P: Passed recursively to PRINT-ENUM-TO-JSON and PRINT-JSON."
  (let ((descriptor (or (find-message-descriptor type)
                        (find-enum-descriptor type)
                        (find-map-descriptor type))))
    (cond
      ((scalarp type)
       (print-scalar-to-json value type stream))
      ((typep descriptor 'message-descriptor)
       (print-json-impl value indent stream camel-case-p numeric-enums-p nil))
      ((typep descriptor 'enum-descriptor)
       (print-enum-to-json value type stream numeric-enums-p))
      ((typep descriptor 'map-descriptor)
       (print-map-to-json value descriptor indent
                          stream camel-case-p numeric-enums-p)))))

(defun print-scalar-to-json (value type stream)
  "Print scalar VALUE of type TYPE to STREAM."
  (ecase type
    ((int32 fixed32 uint32 sfixed32 sint32)
     (format stream "~D" value))
    ((int64 fixed64 uint64 sfixed64 sint64)
     (format stream "\"~D\"" value))
    ((float double-float)
     (format stream "~F" value))
    ((string)
     (format stream "\"~A\"" value))
    ((boolean)
     (format stream "~A" (if value "true" "false")))
    ((byte-vector)
     (format stream "\"~A\"" (cl-base64:usb8-array-to-base64-string value)))))

(defun print-enum-to-json (value type stream numeric-enums-p)
  "Print an enum VALUE of type TYPE to STREAM. If NUMERIC-ENUMS-P, then print the enums value
rather than its name."
  (when (eql type 'cl-protobufs.google.protobuf:null-value)
    (write-string "null" stream)
    (return-from print-enum-to-json))
  (if numeric-enums-p
      (format stream "~D" (enum-keyword-to-int type value))
      (let ((json-str (enum-keyword-to-json type value)))
        (if json-str
            (write-string json-str stream)
            (let ((int-val (or (and (integerp value) value)
                               (enum-keyword-to-int type value)
                               (and (symbolp value)
                                    (let* ((name (symbol-name value))
                                           (dash (position #\- name :from-end t)))
                                      (and dash (parse-integer (subseq name (1+ dash))
                                                               :junk-allowed t)))))))
              (if int-val
                  (format stream "~D" int-val)
                  (format stream "\"~A\"" (enum-name->proto value))))))))

(defun print-map-to-json (value map-descriptor indent stream camel-case-p numeric-enums-p)
  "Print a map type to JSON.

Parameters:
  VALUE: The hash-table to print.
  MAP-DESCRIPTOR: The map-descriptor of the map.
  INDENT: If non-nil, the amount to indent when pretty-printing.
  STREAM: The stream to print to.
  CAMEL-CASE-P, NUMERIC-ENUMS-P: passed recursively to PRINT-FIELD-TO-JSON."
  (format stream "{")
  (let ((pair-printed nil))
    (loop for k being the hash-key of value using (hash-value v)
          do (if pair-printed
                 (format stream ",")
                 (setf pair-printed t))
             (if indent
                 (format stream "~%~V,0T\"~A\": " (+ indent 2) k)
                 (format stream "\"~A\":"  (write-to-string k)))
             (print-field-to-json v (proto-value-type map-descriptor)
                                  (and indent (+ indent 2)) stream camel-case-p numeric-enums-p)))
    (if indent
        (format stream "~%~V,0T}" indent)
        (format stream "}")))

;;; Parse objects that were serialized using JSON format.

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
  (let ((object (funcall (get-constructor-name (proto-class msg-desc))))
        ;; Repeated slot names, tracks which slots need to be nreversed.
        (rslots ()))
    (when (special-json-p (proto-class msg-desc))
      (return-from parse-json-impl
        (parse-special-json (proto-class msg-desc)
                            stream
                            ignore-unknown-fields-p)))
    (unless spliced-p
      (expect-char stream #\{))
    (loop
      (let* ((name  (parse-string stream))
             (field (or (find-field-descriptor msg-desc name)
                        (find-field-descriptor-by-json-name msg-desc name)))
             (type  (and field (proto-class field)))
             (slot  (and field (proto-external-field-name field))))
        (expect-char stream #\:)
        (if (null field)
            ;; If FIELD is null, then we assume that MSG-DESC describes a
            ;; different version of the proto on the wire which doesn't
            ;; have FIELD, and continue,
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
                 (unless (eql (peek-char nil stream nil) #\])
                   (loop
                     (multiple-value-bind (data err)
                         (parse-value-from-json
                          type :stream stream :ignore-unknown-fields-p ignore-unknown-fields-p)
                       (cond (err (setf error-p t))
                             ((not (eq (proto-container field) :vector))
                              (push data val))
                             (slot
                              (vector-push-extend data (proto-slot-value object slot)))))
                     (if (eql (peek-char nil stream nil) #\,)
                         (expect-char stream #\,)
                         (return))))
                 (expect-char stream #\]))
                (t (multiple-value-setq (val error-p)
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
                ;; :vector elements were already appended above.
                ((eq (proto-container field) :vector))
                (t
                 (when slot
                   (setf (proto-slot-value object slot) val)
                   (when (eq (proto-label field) :repeated)
                     (pushnew slot rslots))))))))
      (if (eql (peek-char nil stream nil) #\,)
        (expect-char stream #\,)
        (progn
          (expect-char stream #\})
          (dolist (slot rslots)
            (setf (proto-slot-value object slot)
                  (nreverse (proto-slot-value object slot))))
          (return-from parse-json-impl object))))))

(defun parse-value-from-json (type &key (stream *standard-input*) ignore-unknown-fields-p)
  "Parse a single JSON value of type TYPE from STREAM. IGNORE-UNKNOWN-FIELDS-P is passed
   to recursive calls to PARSE-JSON-IMPL."
  (let ((desc (or (find-message-descriptor type)
                  (find-enum-descriptor type)
                  (find-map-descriptor type))))
    (cond ((scalarp type)
           (case type
             ((float) (parse-float stream))
             ((double-float) (parse-double stream :append-d0 t))
             ((string) (parse-string stream))
             ((boolean)
              (let ((token (parse-token stream)))
                (cond ((string= token "true") t)
                      ((string= token "false") nil)
                      ;; Parsing failed, return T as a second
                      ;; value to indicate a failure.
                      (t (values nil t)))))
             ((byte-vector)
              (cl-base64:base64-string-to-usb8-array (parse-string stream)))
             (otherwise
              (if (eql (peek-char nil stream nil) #\")
                  (let (ret)
                    (expect-char stream #\")
                    (setf ret (parse-signed-int stream))
                    (expect-char stream #\")
                    ret)
                  (parse-signed-int stream)))))
          ((typep desc 'message-descriptor)
           (with-recursion-depth-limit
             (parse-json-impl desc stream ignore-unknown-fields-p nil)))
          ((typep desc 'enum-descriptor)
           (multiple-value-bind (name type-parsed)
               (parse-token-or-string stream)
             ;; special handling for well known enum NullValue.
             (when (eql type 'cl-protobufs.google.protobuf:null-value)
               (if (string= name "null")
                   (return-from parse-value-from-json :null-value)
                   (protobuf-error
                     "~S is not a valid keyword for well-known enum NullValue" name)))
             (if (eql type-parsed 'symbol)
                 ;; If the parsed type is a symbol, then the enum was printed as an integer.
                 (let ((val (and name (parse-integer name :junk-allowed t))))
                   (and val (enum-int-to-keyword type val)))
                 ;; Otherwise, it is a string which names a keyword, custom json-name, or integer.
                 (enum-json-to-keyword type name))))
          ;; In the case of maps, return a list of key-value pairs.
          ((typep desc 'map-descriptor)
           (expect-char stream #\{)
           (loop with pairs = ()
                 with key-type = (proto-key-type desc)
                 with val-type = (proto-value-type desc)
                 for pair = (cons nil nil)
                 do (setf (car pair)
                          (if (eql key-type 'string)
                              (parse-string stream)
                              (parse-integer (parse-string stream))))
                    (expect-char stream #\:)
                    (setf (cdr pair) (parse-value-from-json val-type :stream stream))
                    (push pair pairs)
                    (if (eql (peek-char nil stream nil) #\,)
                        (expect-char stream #\,)
                        (progn
                          (expect-char stream #\})
                          (return pairs)))))
          (t (values nil t)))))

(defun skip-json-value (stream)
  "Skip a single JSON value in STREAM. This can
be either an array, object, or primitive."
  (skip-whitespace stream)
  (case (peek-char nil stream nil)
    ((#\{) (skip-json-object stream))
    ((#\[) (skip-json-array stream))
    (t (parse-token-or-string stream))))

(defun skip-json-array (stream)
  "Skip a JSON array in STREAM."
  (with-recursion-depth-limit
    (expect-char stream #\[)
    (loop do (skip-json-value stream)
             (if (eql (peek-char nil stream nil) #\,)
                 (expect-char stream #\,)
                 (return)))
    (skip-whitespace stream)
    (expect-char stream #\])))

(defun skip-json-object (stream)
  "Skip a JSON object in STREAM."
  (with-recursion-depth-limit
    (expect-char stream #\{)
    (loop do (parse-string stream)
             (expect-char stream #\:)
             (skip-json-value stream)
             (if (eql (peek-char nil stream nil) #\,)
                 (expect-char stream #\,)
                 (return)))
    (skip-whitespace stream)
    (expect-char stream #\})))

(defun find-field-descriptor-by-json-name (msg-desc name)
  "Return the field-descriptor with json-name NAME in MSG-DESC."
  (or (find name (proto-fields msg-desc) :key #'proto-json-name :test #'string=)
      (loop for oneof in (proto-oneofs msg-desc)
              thereis (find name (oneof-descriptor-fields oneof)
                            :key #'proto-json-name
                            :test #'string=))))

;; Special JSON mappings for well known types below

(defun special-json-p (type)
  "Check if the message TYPE has a special JSON mapping."
  (member type '(cl-protobufs.google.protobuf:any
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
                 cl-protobufs.google.protobuf:u-int64-value)))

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
     (expect-token-or-string stream "url")
     (expect-char stream #\:)
     (let* ((type-url (parse-string stream))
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
             (expect-token-or-string stream "value")
             (expect-char stream #\:)
             (setf ret (with-recursion-depth-limit
                         (parse-special-json type stream ignore-unknown-fields-p)))
             (expect-char stream #\})
             (cl-protobufs.well-known-types:pack-any ret)))))

    ((cl-protobufs.google.protobuf:timestamp)
     (let* ((timestring (parse-string stream))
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
     (let ((camel-case-paths (split-string (parse-string stream)
                                                       :separators '(#\,))))
       (cl-protobufs.google.protobuf:make-field-mask
        :paths (mapcar (lambda (path) (nstring-downcase (uncamel-case path #\_)))
                       camel-case-paths))))

    ((cl-protobufs.google.protobuf:struct)
     (expect-char stream #\{)
     (loop with ret = (cl-protobufs.google.protobuf:make-struct)
           for key = (parse-string stream)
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
       ((#\") (cl-protobufs.google.protobuf:make-value :string-value (parse-string stream)))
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
