;;; Copyright 2020 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;; Tests that extensions may work properly.

(defpackage #:cl-protobufs.test.extend
  (:use #:cl
        #:clunit
        #:cl-protobufs
        #:cl-protobufs.extend-test)
  (:local-nicknames (#:pi #:cl-protobufs.implementation))
  (:export :run))

(in-package #:cl-protobufs.test.extend)

(defsuite extend-suite (cl-protobufs.test:root-suite))


(defun run (&key use-debugger)
  "Run all tests in the test suite.
Parameters
  USE-DEBUGGER: On assert failure bring up the debugger."
  (clunit:run-suite 'extend-suite :use-debugger use-debugger
                                  :signal-condition-on-fail t))


(defun generic-serialize-to-bytes (object type)
  "Serialize OBJECT of TYPE via the generic descriptor-driven serializer."
  (let ((buf (pi::make-octet-buffer 100)))
    (pi::serialize-message object (find-message-descriptor type :error-p t) buf)
    (pi::concatenate-blocks (pi::compactify-blocks buf))))

(defun generic-deserialize-from-bytes (type bytes)
  "Deserialize BYTES as TYPE via the generic descriptor-driven deserializer."
  (pi::%deserialize type bytes 0 (length bytes)))


(deftest test-local-bar (extend-suite)
  (let ((a (make-foo)))
    (setf (bar.foo-227 a) (make-bar))
    (assert-true (get-extension a 'bar.foo-227))
    (assert-true (has-extension a 'bar.foo-227))
    (clear-extension a 'bar.foo-227)
    (assert-true (not (get-extension a 'bar.foo-227)))
    (assert-true (not (has-extension a 'bar.foo-227)))
    (set-extension a 'bar.foo-227 (make-bar))
    (assert-true (get-extension a 'bar.foo-227))
    (assert-true (has-extension a 'bar.foo-227))))

(deftest test-base-bar (extend-suite)
  (let ((a (make-foo)))
    (setf (bar.foo-228 a) (cl-protobufs.extend-base::make-bar))
    (assert-true (get-extension a 'bar.foo-228))
    (assert-true (has-extension a 'bar.foo-228))
    (clear-extension a 'bar.foo-228)
    (assert-true (not (get-extension a 'bar.foo-228)))
    (assert-true (not (has-extension a 'bar.foo-228)))
    (set-extension a 'bar.foo-228 (cl-protobufs.extend-base::make-bar))
    (assert-true (get-extension a 'bar.foo-228))
    (assert-true (has-extension a 'bar.foo-228))))

(deftest test-base-foo-local-bar (extend-suite)
  (let ((a (cl-protobufs.extend-base::make-foo)))
    (setf (bar.foo-127 a) (make-bar))
    (assert-true (get-extension a 'bar.foo-127))
    (assert-true (has-extension a 'bar.foo-127))
    (clear-extension a 'bar.foo-127)
    (assert-true (not (get-extension a 'bar.foo-127)))
    (assert-true (not (has-extension a 'bar.foo-127)))
    (set-extension a 'bar.foo-127 (make-bar))
    (assert-true (get-extension a 'bar.foo-127))
    (assert-true (has-extension a 'bar.foo-127))))

(deftest test-base-foo-base-bar (extend-suite)
  (let ((a (cl-protobufs.extend-base::make-foo)))
    (setf (bar.foo-128 a) (cl-protobufs.extend-base::make-bar))
    (assert-true (get-extension a 'bar.foo-128))
    (assert-true (has-extension a 'bar.foo-128))
    (clear-extension a 'bar.foo-128)
    (assert-true (not (get-extension a 'bar.foo-128)))
    (assert-true (not (has-extension a 'bar.foo-128)))
    (set-extension a 'bar.foo-128 (cl-protobufs.extend-base::make-bar))
    (assert-true (get-extension a 'bar.foo-128))
    (assert-true (has-extension a 'bar.foo-128))))

(deftest test-nonlocal-base-local-extension-local-object (extend-suite)
  (let ((a (cl-protobufs.extend-base::make-baz)))
    (setf (quux.ext a) (make-quux))
    (assert-true (get-extension a 'quux.ext))
    (assert-true (has-extension a 'quux.ext))
    (clear-extension a 'quux.ext)
    (assert-true (not (get-extension a 'quux.ext)))
    (assert-true (not (has-extension a 'quux.ext)))
    (set-extension a 'quux.ext (make-quux))
    (assert-true (get-extension a 'quux.ext))
    (assert-true (has-extension a 'quux.ext))))

(deftest test-group-inside-extend (extend-suite)
  (let ((foo (make-foo)))
    (assert-false (has-extension foo 'bar.zoo))
    (setf (bar.zoo foo) (make-bar.zoo :abc '("abc")))
    (assert-true (has-extension foo 'bar.zoo))
    (assert-equal '("abc") (abc (get-extension foo 'bar.zoo)))
    (clear-extension foo 'bar.zoo)
    (assert-false (get-extension foo 'bar.zoo))
    (assert-false (has-extension foo 'bar.zoo))
    (set-extension foo 'bar.zoo (make-bar.zoo))
    (assert-true (get-extension foo 'bar.zoo))
    (assert-true (has-extension foo 'bar.zoo))))

(deftest test-colliding-nested-extensions (extend-suite)
  (let ((a (make-foo)))
    ;; Defaults and presence are independent across ScopeA and ScopeB.
    (assert-false (has-extension a 'scope-a.shared-ext))
    (assert-false (has-extension a 'scope-b.shared-ext))
    (assert-eql 42 (scope-a.shared-ext a))
    (assert-eql 42 (get-extension a 'scope-a.shared-ext))
    (assert-equal "hello" (scope-b.shared-ext a))
    (assert-equal "hello" (get-extension a 'scope-b.shared-ext))
    ;; Setting one does not affect the other.
    (setf (scope-a.shared-ext a) 123)
    (assert-true (has-extension a 'scope-a.shared-ext))
    (assert-false (has-extension a 'scope-b.shared-ext))
    (assert-eql 123 (get-extension a 'scope-a.shared-ext))
    (assert-equal "hello" (get-extension a 'scope-b.shared-ext))
    (set-extension a 'scope-b.shared-ext "world")
    (assert-true (has-extension a 'scope-b.shared-ext))
    (assert-equal "world" (scope-b.shared-ext a))
    ;; Generic wire round-trip preserves both colliding nested extensions.
    (let* ((bytes (generic-serialize-to-bytes a 'foo))
           (decoded (generic-deserialize-from-bytes 'foo bytes)))
      (assert-true (has-extension decoded 'scope-a.shared-ext))
      (assert-true (has-extension decoded 'scope-b.shared-ext))
      (assert-eql 123 (scope-a.shared-ext decoded))
      (assert-equal "world" (scope-b.shared-ext decoded)))
    ;; Clearing one preserves the other.
    (clear-extension a 'scope-a.shared-ext)
    (assert-false (has-extension a 'scope-a.shared-ext))
    (assert-eql 42 (scope-a.shared-ext a))
    (assert-true (has-extension a 'scope-b.shared-ext))
    (assert-equal "world" (scope-b.shared-ext a))))

(deftest test-cross-file-extensions (extend-suite)
  ;; Verify both independently compiled files' extensions are present on
  ;; extend_base.Foo simultaneously.
  (let* ((desc (find-message-descriptor 'cl-protobufs.extend-base:foo :error-p t))
         (field-names (mapcar #'proto-external-field-name (proto-fields desc)))
         (ext-names (mapcar #'proto-external-field-name
                            (pi::proto-extended-fields desc))))
    (dolist (sym '(bar.foo-127 bar.foo-128 other-ext other-scope.foo-127))
      (assert-true (member sym field-names))
      (assert-true (member sym ext-names))))
  ;; Verify defaults, independent accessors, and generic wire round-trip.
  (let ((msg (cl-protobufs.extend-base:make-foo)))
    (assert-eql 99 (other-ext msg))
    (assert-equal "other" (other-scope.foo-127 msg))
    (setf (bar.foo-127 msg) (make-bar)
          (bar.foo-128 msg) (cl-protobufs.extend-base:make-bar)
          (other-ext msg) 555
          (other-scope.foo-127 msg) "from-other-file")
    (let* ((bytes (generic-serialize-to-bytes msg 'cl-protobufs.extend-base:foo))
           (decoded (generic-deserialize-from-bytes 'cl-protobufs.extend-base:foo bytes)))
      (assert-true (has-extension decoded 'bar.foo-127))
      (assert-true (typep (get-extension decoded 'bar.foo-127) 'bar))
      (assert-true (has-extension decoded 'bar.foo-128))
      (assert-true (typep (get-extension decoded 'bar.foo-128) 'cl-protobufs.extend-base:bar))
      (assert-true (has-extension decoded 'other-ext))
      (assert-eql 555 (other-ext decoded))
      (assert-true (has-extension decoded 'other-scope.foo-127))
      (assert-equal "from-other-file" (other-scope.foo-127 decoded)))))

(deftest test-record-extension-fields-cache-invalidation-and-idempotency (extend-suite)
  (let* ((type 'cl-protobufs.extend-base:foo)
         (orig-desc (find-message-descriptor type :error-p t))
         (orig-fields-count (length (proto-fields orig-desc)))
         (orig-ext-count (length (pi::proto-extended-fields orig-desc))))
    (unwind-protect
        (progn
          ;; Populate the cached field-map vector on the current descriptor.
          (let ((orig-map (pi::message-field-metadata-vector orig-desc)))
            (assert-true (pi::proto-field-vect orig-desc))
            (assert-false (pi::find-in-field-map 190 orig-map)))
          ;; Re-recording an existing extension is idempotent (no duplicates)
          ;; and produces a fresh descriptor with :field-vect nil.
          (let* ((existing-fd (find-field-descriptor orig-desc 127))
                 (reloaded (pi::record-extension-fields type (list existing-fd))))
            (assert-false (eq reloaded orig-desc))
            (assert-false (pi::proto-field-vect reloaded))
            (assert-eql orig-fields-count (length (proto-fields reloaded)))
            (assert-eql orig-ext-count (length (pi::proto-extended-fields reloaded)))
            ;; Populate cache on reloaded descriptor before adding a new field.
            (pi::message-field-metadata-vector reloaded)
            (assert-true (pi::proto-field-vect reloaded))
            ;; Dynamically record a new extension at tag 190 and verify cache
            ;; invalidation and idempotent re-recording.
            (let* ((dynamic-fd (pi:make-field-descriptor
                                :name "dynamic_ext"
                                :class 'cl-protobufs:int32
                                :type 'cl-protobufs:int32
                                :kind :extends
                                :label :optional
                                :index 190
                                :internal-field-name '%dynamic-ext
                                :external-field-name 'dynamic-ext
                                :json-name "dynamicExt"
                                :field-presence :explicit))
                   (after-add (pi::record-extension-fields type (list dynamic-fd))))
              (assert-false (eq after-add reloaded))
              (assert-false (pi::proto-field-vect after-add))
              (assert-eql (1+ orig-fields-count) (length (proto-fields after-add)))
              (assert-eql (1+ orig-ext-count) (length (pi::proto-extended-fields after-add)))
              (assert-true (pi::find-in-field-map
                            190 (pi::message-field-metadata-vector after-add)))
              ;; Recording the same dynamic field again must not duplicate it.
              (let ((after-dup (pi::record-extension-fields type (list dynamic-fd))))
                (assert-eql (1+ orig-fields-count) (length (proto-fields after-dup)))
                (assert-eql (1+ orig-ext-count)
                            (length (pi::proto-extended-fields after-dup)))))))
      (pi::record-protobuf-object type orig-desc :message))))

(deftest test-message-set-extensions-skipped (extend-suite)
  ;; The MessageSet message struct and item message structs are still generated.
  (let ((ms (make-test-message-set))
        (item-a (make-message-set-item-a :value 10))
        (item-b (make-message-set-item-b :label "b"))
        (desc (find-message-descriptor 'test-message-set :error-p t))
        (pkg (find-package '#:cl-protobufs.extend-test)))
    (assert-true (typep ms 'test-message-set))
    (assert-eql 10 (value item-a))
    (assert-equal "b" (label item-b))
    ;; No extension ranges or extended fields are recorded for MessageSet.
    (assert-false (pi::proto-extensions desc))
    (assert-false (pi::proto-extended-fields desc))
    ;; No message-set-extension symbols are exported.
    (dolist (name '("MESSAGE-SET-EXTENSION"
                    "MESSAGE-SET-ITEM-A.MESSAGE-SET-EXTENSION"
                    "MESSAGE-SET-ITEM-B.MESSAGE-SET-EXTENSION"))
      (multiple-value-bind (sym status) (find-symbol name pkg)
        (declare (ignore sym))
        (assert-false (eq status :external))))))

(deftest test-forward-and-self-extending-messages (extend-suite)
  (let ((target (make-forward-target)))
    (assert-false (has-extension target 'forward-extender.forward-ext))
    (assert-false (has-extension target 'forward-target.self-ext))
    (assert-eql 7 (forward-extender.forward-ext target))
    (assert-equal "self" (forward-target.self-ext target))
    (setf (forward-extender.forward-ext target) 77
          (forward-target.self-ext target) "updated")
    (assert-true (has-extension target 'forward-extender.forward-ext))
    (assert-true (has-extension target 'forward-target.self-ext))
    (let* ((bytes (generic-serialize-to-bytes target 'forward-target))
           (decoded (generic-deserialize-from-bytes 'forward-target bytes)))
      (assert-true (has-extension decoded 'forward-extender.forward-ext))
      (assert-eql 77 (forward-extender.forward-ext decoded))
      (assert-true (has-extension decoded 'forward-target.self-ext))
      (assert-equal "updated" (forward-target.self-ext decoded)))))

(deftest test-define-message-nested-define-extend (extend-suite)
  ;; Hand-written define-message containing a nested define-extend before its
  ;; define-extension range must defer the extension until after the range,
  ;; struct definition, and base descriptor registration.
  (let ((*package* (find-package '#:cl-protobufs.test.extend))
        (pi::*current-file-descriptor* nil))
    (eval '(pi:define-message hand-written-self-ext ()
             (pi:define-extend hand-written-self-ext ()
               (hand-written-self-ext.inline-ext
                :index 101 :type cl-protobufs:int32 :kind :scalar :label (:optional)
                :field-presence :explicit :json-name "inlineExt" :default 11))
             (pi:define-extension 100 199))))
  (let* ((desc (find-message-descriptor 'hand-written-self-ext :error-p t))
         (msg (funcall 'make-hand-written-self-ext)))
    (assert-true (find-field-descriptor desc 101))
    (assert-eql 11 (get-extension msg 'hand-written-self-ext.inline-ext))
    (set-extension msg 'hand-written-self-ext.inline-ext 88)
    (let* ((bytes (generic-serialize-to-bytes msg 'hand-written-self-ext))
           (decoded (generic-deserialize-from-bytes 'hand-written-self-ext bytes)))
      (assert-true (has-extension decoded 'hand-written-self-ext.inline-ext))
      (assert-eql 88 (get-extension decoded 'hand-written-self-ext.inline-ext)))))

(deftest test-fast-deserializer-extensions (extend-suite)
  (pi:make-serializer bar)
  (pi:make-serializer bar.zoo)
  (pi:make-serializer quux)
  (pi:make-serializer foo)
  (pi:make-serializer forward-target)
  (pi:make-serializer cl-protobufs.extend-base:bar)
  (pi:make-serializer cl-protobufs.extend-base:foo)
  (pi:make-serializer cl-protobufs.extend-base:baz)
  (pi:make-deserializer bar)
  (pi:make-deserializer bar.zoo)
  (pi:make-deserializer quux)
  (pi:make-deserializer foo)
  (pi:make-deserializer forward-target)
  (pi:make-deserializer cl-protobufs.extend-base:bar)
  (pi:make-deserializer cl-protobufs.extend-base:foo)
  (pi:make-deserializer cl-protobufs.extend-base:baz)
  ;; Local Foo with multiple extensions (first only, second only, both)
  ;; and colliding nested extensions (ScopeA.shared_ext and ScopeB.shared_ext).
  (let ((f1 (make-foo))
        (f2 (make-foo))
        (f3 (make-foo)))
    (setf (bar.foo-227 f1) (make-bar)
          (scope-a.shared-ext f1) 101)
    (setf (bar.foo-228 f2) (cl-protobufs.extend-base:make-bar)
          (scope-b.shared-ext f2) "fast-b")
    (setf (bar.foo-227 f3) (make-bar)
          (bar.foo-228 f3) (cl-protobufs.extend-base:make-bar)
          (scope-a.shared-ext f3) 202
          (scope-b.shared-ext f3) "fast-both")
    (let ((d1 (deserialize-from-bytes 'foo (serialize-to-bytes f1 'foo)))
          (d2 (deserialize-from-bytes 'foo (serialize-to-bytes f2 'foo)))
          (d3 (deserialize-from-bytes 'foo (serialize-to-bytes f3 'foo))))
      (assert-true (has-extension d1 'bar.foo-227))
      (assert-false (has-extension d1 'bar.foo-228))
      (assert-eql 101 (scope-a.shared-ext d1))
      (assert-false (has-extension d1 'scope-b.shared-ext))
      (assert-false (has-extension d2 'bar.foo-227))
      (assert-true (has-extension d2 'bar.foo-228))
      (assert-false (has-extension d2 'scope-a.shared-ext))
      (assert-equal "fast-b" (scope-b.shared-ext d2))
      (assert-true (has-extension d3 'bar.foo-227))
      (assert-true (has-extension d3 'bar.foo-228))
      (assert-eql 202 (scope-a.shared-ext d3))
      (assert-equal "fast-both" (scope-b.shared-ext d3))))
  ;; Cross-package extend_base.Foo with extensions from both extend.proto and
  ;; independently compiled extend-other.proto.
  (let ((bf1 (cl-protobufs.extend-base:make-foo))
        (bf2 (cl-protobufs.extend-base:make-foo))
        (bf3 (cl-protobufs.extend-base:make-foo)))
    (setf (bar.foo-127 bf1) (make-bar))
    (setf (bar.foo-128 bf2) (cl-protobufs.extend-base:make-bar))
    (setf (bar.foo-127 bf3) (make-bar)
          (bar.foo-128 bf3) (cl-protobufs.extend-base:make-bar)
          (other-ext bf3) 888
          (other-scope.foo-127 bf3) "fast-other")
    (let ((d1 (deserialize-from-bytes
               'cl-protobufs.extend-base:foo
               (serialize-to-bytes bf1 'cl-protobufs.extend-base:foo)))
          (d2 (deserialize-from-bytes
               'cl-protobufs.extend-base:foo
               (serialize-to-bytes bf2 'cl-protobufs.extend-base:foo)))
          (d3 (deserialize-from-bytes
               'cl-protobufs.extend-base:foo
               (serialize-to-bytes bf3 'cl-protobufs.extend-base:foo))))
      (assert-true (has-extension d1 'bar.foo-127))
      (assert-false (has-extension d1 'bar.foo-128))
      (assert-false (has-extension d1 'other-ext))
      (assert-false (has-extension d2 'bar.foo-127))
      (assert-true (has-extension d2 'bar.foo-128))
      (assert-true (has-extension d3 'bar.foo-127))
      (assert-true (has-extension d3 'bar.foo-128))
      (assert-true (has-extension d3 'other-ext))
      (assert-eql 888 (other-ext d3))
      (assert-true (has-extension d3 'other-scope.foo-127))
      (assert-equal "fast-other" (other-scope.foo-127 d3))))
  ;; Cross-package extend_base.Baz with quux.ext
  (let ((baz (cl-protobufs.extend-base:make-baz)))
    (setf (quux.ext baz) (make-quux))
    (let ((dbaz (deserialize-from-bytes
                 'cl-protobufs.extend-base:baz
                 (serialize-to-bytes baz 'cl-protobufs.extend-base:baz))))
      (assert-true (has-extension dbaz 'quux.ext))
      (assert-true (typep (get-extension dbaz 'quux.ext) 'quux))))
  ;; Forward-referenced and self-extending message fast round-trip
  (let ((target (make-forward-target)))
    (setf (forward-extender.forward-ext target) 321
          (forward-target.self-ext target) "fast-self")
    (let ((dtarget (deserialize-from-bytes
                    'forward-target
                    (serialize-to-bytes target 'forward-target))))
      (assert-true (has-extension dtarget 'forward-extender.forward-ext))
      (assert-eql 321 (forward-extender.forward-ext dtarget))
      (assert-true (has-extension dtarget 'forward-target.self-ext))
      (assert-equal "fast-self" (forward-target.self-ext dtarget)))))

