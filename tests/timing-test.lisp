;;; Copyright 2012-2020 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

(defpackage #:cl-protobufs.test.timing
  (:use #:cl
        #:clunit
        #:cl-protobufs)
  (:local-nicknames
   (#:serial-proto #:cl-protobufs.serialization-test)
   (#:oneof-proto #:cl-protobufs.oneof-test)
   (#:proto3-proto #:cl-protobufs.proto3-test)
   (#:map-proto #:cl-protobufs.map-test)
   (#:text-pb #:cl-protobufs.test-proto)
   (#:pi #:cl-protobufs.implementation)
   (#:benchmark #:org.shirakumo.trivial-benchmark))
  (:export #:run))

(in-package #:cl-protobufs.test.timing)

(defsuite timing-suite (cl-protobufs.test:root-suite))

(defstruct benchmark-result
  "Result of a single benchmark execution for benchy JSON output."
  (name "" :type string)
  (iterations 0 :type fixnum)
  (cpu-time-ns 0.0d0 :type double-float)
  (real-time-ns 0.0d0 :type double-float)
  (cycles 0.0d0 :type double-float)
  (bytes-consed 0.0d0 :type double-float))

(defvar *benchmark-mode* nil
  "When non-NIL, collect structured benchmark results instead of printing clunit tables.")

(defvar *benchmark-filter* ".*"
  "Filter pattern for selecting which benchmarks to execute in benchmark mode.")

(defvar *benchmark-min-time* nil
  "Optional --benchmark_min_time value (<N>x iterations or <S>s seconds).")

(defvar *benchmark-repetitions* 1
  "Number of repetitions to execute per benchmark in a single process run.")

(defvar *benchmark-results* nil
  "List of BENCHMARK-RESULT structs collected during a benchmark run.")

(defun split-string-by (string delimiter)
  "Split STRING into a list of substrings separated by DELIMITER (a non-empty string)."
  (let ((delim-len (length delimiter))
        (str-len (length string)))
    (loop for start = 0 then (+ pos delim-len)
          for pos = (search delimiter string :start2 start)
          collect (subseq string start (or pos str-len))
          while pos)))

(defun single-pattern-matches-p (pattern name)
  "Return T if a single regex-like PATTERN (supporting ^, $, and .*) matches NAME."
  (let* ((anchored-start (and (plusp (length pattern))
                              (char= (char pattern 0) #\^)))
         (anchored-end (and (plusp (length pattern))
                            (char= (char pattern (1- (length pattern))) #\$)))
         (core (subseq pattern
                       (if anchored-start 1 0)
                       (- (length pattern) (if anchored-end 1 0))))
         (segments (split-string-by core ".*"))
         (pos 0)
         (name-len (length name)))
    (loop for i from 0
          for seg in segments
          for seg-len = (length seg)
          for last-p = (= i (1- (length segments)))
          do (cond
               ((zerop seg-len)
                (when (and last-p anchored-end (not (= i 0)))
                  (setf pos name-len)))
               ((and (= i 0) anchored-start last-p anchored-end)
                (unless (string= seg name)
                  (return-from single-pattern-matches-p nil))
                (setf pos name-len))
               ((and (= i 0) anchored-start)
                (unless (and (<= seg-len name-len)
                             (string= seg name :end2 seg-len))
                  (return-from single-pattern-matches-p nil))
                (setf pos seg-len))
               ((and last-p anchored-end)
                (let ((end-start (- name-len seg-len)))
                  (unless (and (>= end-start pos)
                               (string= seg name :start2 end-start))
                    (return-from single-pattern-matches-p nil))
                  (setf pos name-len)))
               (t
                (let ((found (search seg name :start2 pos)))
                  (unless found
                    (return-from single-pattern-matches-p nil))
                  (setf pos (+ found seg-len))))))
    t))

(defun benchmark-filter-matches-p (filter name)
  "Return T if NAME matches FILTER (supporting .*, ^, $, and |-separated alternatives)."
  (or (null filter)
      (string= filter "")
      (string= filter ".*")
      (some (lambda (alt) (single-pattern-matches-p alt name))
            (split-string-by filter "|"))))

(defun parse-min-time (min-time-str)
  "Parse --benchmark_min_time=<NUM>{x,s}. Returns (VALUES KIND VALUE) where KIND
is :ITERATIONS, :SECONDS, or NIL."
  (when (and min-time-str (plusp (length min-time-str)))
    (let* ((len (length min-time-str))
           (last-char (char-downcase (char min-time-str (1- len)))))
      (cond
        ((char= last-char #\x)
         (let ((iters (parse-integer min-time-str :end (1- len) :junk-allowed t)))
           (when (and iters (plusp iters))
             (values :iterations iters))))
        (t
         (let* ((num-str (if (char= last-char #\s)
                             (subseq min-time-str 0 (1- len))
                             min-time-str))
                (val (let ((*read-eval* nil))
                       (ignore-errors (read-from-string num-str)))))
           (when (and (realp val) (plusp val))
             (values :seconds (float val 0.0d0)))))))))

(defun measure-iterations (iterations thunk)
  "Execute THUNK ITERATIONS times and return (VALUES CPU-NS REAL-NS CYCLES BYTES-CONSED) per op."
  #+sbcl
  (let ((user-us 0)
        (sys-us 0)
        (real-us 0)
        (cycles 0)
        (bytes 0))
    (sb-ext:gc)
    (multiple-value-bind (sec0 usec0) (sb-ext:get-time-of-day)
      (sb-ext:call-with-timing
       (lambda (&rest plist)
         (setf user-us (getf plist :user-run-time-us 0)
               sys-us (getf plist :system-run-time-us 0)
               cycles (getf plist :processor-cycles 0)
               bytes (getf plist :bytes-consed 0)))
       (lambda ()
         (loop repeat iterations do (funcall thunk))))
      (multiple-value-bind (sec1 usec1) (sb-ext:get-time-of-day)
        (setf real-us (+ (* (- sec1 sec0) 1000000) (- usec1 usec0)))))
    (values (/ (* (float (+ user-us sys-us) 0.0d0) 1000.0d0) iterations)
            (/ (* (float (max 0 real-us) 0.0d0) 1000.0d0) iterations)
            (/ (float cycles 0.0d0) iterations)
            (/ (float bytes 0.0d0) iterations)))
  #-sbcl
  (let* ((run0 (get-internal-run-time))
         (real0 (get-internal-real-time))
         (_ (loop repeat iterations do (funcall thunk)))
         (run1 (get-internal-run-time))
         (real1 (get-internal-real-time))
         (scale (/ 1.0d9 (float internal-time-units-per-second 0.0d0))))
    (declare (ignore _))
    (values (/ (* (float (- run1 run0) 0.0d0) scale) iterations)
            (/ (* (float (- real1 real0) 0.0d0) scale) iterations)
            0.0d0
            0.0d0)))

(defun run-single-benchmark (name default-iterations thunk)
  "Run benchmark NAME according to active benchy settings and record results."
  (when (benchmark-filter-matches-p *benchmark-filter* name)
    (multiple-value-bind (kind min-val) (parse-min-time *benchmark-min-time*)
      (loop repeat (max 1 *benchmark-repetitions*)
            do (let ((iterations (if (eq kind :iterations) min-val default-iterations)))
                 (when (eq kind :seconds)
                   ;; Calibrate iteration count to run for at least MIN-VAL seconds.
                   (multiple-value-bind (cpu-ns real-ns)
                       (measure-iterations default-iterations thunk)
                     (declare (ignore cpu-ns))
                     (let ((total-sec (/ (* (max 1.0d0 real-ns) default-iterations) 1.0d9)))
                       (when (< total-sec min-val)
                         (setf iterations
                               (max default-iterations
                                    (ceiling (* default-iterations (/ min-val total-sec)))))))))
                 (multiple-value-bind (cpu-ns real-ns cycles bytes)
                     (measure-iterations iterations thunk)
                   (push (make-benchmark-result
                          :name name
                          :iterations iterations
                          :cpu-time-ns cpu-ns
                          :real-time-ns real-ns
                          :cycles cycles
                          :bytes-consed bytes)
                         *benchmark-results*)))))))

(defmacro run-timed-section (benchmark-name label default-iterations &body body)
  "In normal clunit mode, print LABEL and run BENCHMARK:WITH-TIMING.
In benchy mode, measure BODY for BENCHMARK-NAME and record JSON metrics."
  `(if *benchmark-mode*
       (run-single-benchmark ,benchmark-name ,default-iterations (lambda () ,@body))
       (progn
         (print ,label)
         ;; trivial-benchmark's table formatter errors on CCL's FORMAT (~v{ inside ~{).
         #+ccl
         (multiple-value-bind (cpu-ns real-ns)
             (measure-iterations ,default-iterations (lambda () ,@body))
           (format t "~&~A: ~,2f ns/op cpu, ~,2f ns/op real (~D iters)~%"
                   ,label cpu-ns real-ns ,default-iterations))
         #-ccl
         (benchmark:with-timing (,default-iterations)
           ,@body))))

(defun print-benchy-json (results &optional (stream *standard-output*))
  "Write RESULTS to STREAM in the JSON format expected by go/benchy (cppGoogle3)."
  (format stream "{~%  \"context\": {~%    \"buildtarget\": ")
  (format stream "\"//third_party/lisp/cl_protobufs/tests:timing-test\"~%  },~%")
  (format stream "  \"benchmarks\": [~%")
  (loop for (res . rest) on results
        do (format stream "    {~%")
           (format stream "      \"name\": ~s,~%" (benchmark-result-name res))
           (format stream "      \"iterations\": ~d,~%" (benchmark-result-iterations res))
           (format stream "      \"cpu_time_ns\": ~,3f,~%" (benchmark-result-cpu-time-ns res))
           (format stream "      \"real_time_ns\": ~,3f,~%" (benchmark-result-real-time-ns res))
           (format stream "      \"CYCLES\": ~,3f,~%" (benchmark-result-cycles res))
           (format stream "      \"max_heapbytes_used\": ~,3f~%"
                   (benchmark-result-bytes-consed res))
           (format stream "    }~:[~;,~]~%" rest))
  (format stream "  ]~%}~%")
  (finish-output stream))

(defun extract-flag-value (arg prefix)
  "If ARG starts with PREFIX, return the substring after PREFIX, else NIL."
  (let ((prefix-len (length prefix)))
    (when (and (>= (length arg) prefix-len)
               (string= arg prefix :end1 prefix-len))
      (subseq arg prefix-len))))

(defun parse-benchmark-argv (&optional (argv #+sbcl sb-ext:*posix-argv* #-sbcl nil))
  "Parse Google Benchmark CLI flags from ARGV.
Returns (VALUES BENCHMARK-MODE-P FORMAT FILTER MIN-TIME REPETITIONS)."
  (let ((bench-mode nil)
        (format "console")
        (filter ".*")
        (min-time nil)
        (repetitions 1))
    (dolist (arg argv)
      (when (extract-flag-value arg "--benchmark_")
        (setf bench-mode t))
      (let ((val (extract-flag-value arg "--benchmark_format=")))
        (when val (setf format val)))
      (let ((val (extract-flag-value arg "--benchmark_filter=")))
        (when val (setf filter val)))
      (let ((val (extract-flag-value arg "--benchmark_min_time=")))
        (when val (setf min-time val)))
      (let ((val (extract-flag-value arg "--benchmark_repetitions=")))
        (when val
          (let ((parsed (parse-integer val :junk-allowed t)))
            (when (and parsed (plusp parsed))
              (setf repetitions parsed))))))
    (values bench-mode format filter min-time repetitions)))

(defun run (&key use-debugger)
  "Run all tests in the test suite, or execute in go/benchy benchmark mode when
invoked with --benchmark_* flags.
Parameters
  USE-DEBUGGER: On assert failure bring up the debugger."
  (multiple-value-bind (bench-mode format filter min-time repetitions)
      (parse-benchmark-argv)
    (if (not bench-mode)
        (clunit:run-suite 'timing-suite :use-debugger use-debugger
                                        :signal-condition-on-fail t)
        (if (string= filter "NOTHING_TO_MATCH")
            ;; Fast path for go/benchy framework auto-detection probe.
            t
            (let ((*benchmark-mode* t)
                  (*benchmark-filter* filter)
                  (*benchmark-min-time* min-time)
                  (*benchmark-repetitions* repetitions)
                  (*benchmark-results* nil)
                  (json-out *standard-output*))
              (let ((*standard-output* *error-output*))
                (clunit:run-suite 'timing-suite :use-debugger use-debugger
                                                :report-progress nil
                                                :print-results-summary nil
                                                :signal-condition-on-fail t))
              (let ((results (nreverse *benchmark-results*)))
                (when (string= format "json")
                  (print-benchy-json results json-out))
                t))))))

(deftest basic-function-times (timing-suite)
  (let ((iterations (if *benchmark-mode* 500000 10000)))
    (run-timed-section "BM_Basic_Optional_Field" "Optional Field Test" iterations
      (let ((optional-message (serial-proto:make-optional-message)))
        (serial-proto:optional-message.has-optional-no-default optional-message)
        (setf (serial-proto:optional-message.optional-no-default optional-message) 2)
        (serial-proto:optional-message.has-optional-no-default optional-message)
        (serial-proto:optional-message.clear-optional-no-default optional-message)))
    (run-timed-section "BM_Basic_Required_Field" "Required Field Test" iterations
      (let ((required-message (serial-proto:make-required-message)))
        (serial-proto:required-message.has-required-no-default required-message)
        (setf (serial-proto:required-message.required-no-default required-message) 2)
        (serial-proto:required-message.has-required-no-default required-message)
        (serial-proto:required-message.clear-required-no-default required-message)))
    (run-timed-section "BM_Basic_Oneof_Field" "Oneof Field Test" iterations
      (let ((oneof-proto (oneof-proto:make-oneof-proto :intval 2)))
        (oneof-proto:oneof-proto.has-intval oneof-proto)
        (setf (oneof-proto:oneof-proto.intval oneof-proto) 2)
        (oneof-proto:oneof-proto.has-intval oneof-proto)
        (oneof-proto:oneof-proto.clear-intval oneof-proto)))
    (run-timed-section "BM_Basic_Map_Field" "Map Field Test" iterations
      (let ((map-proto (map-proto:make-map-all)))
        (map-proto:map-all.has-intmap map-proto)
        (setf (map-proto:map-all.intmap-gethash 1 map-proto) 1)
        (map-proto:map-all.has-intmap map-proto)
        (map-proto:map-all.clear-intmap map-proto)))
    (run-timed-section "BM_Basic_Singular_Field" "Singular Field Test" iterations
      (let ((singular-proto (proto3-proto:make-all-singular)))
        (proto3-proto::all-singular.%%has-int32-value singular-proto)
        (setf (proto3-proto::all-singular.int32-value singular-proto) 1)
        (proto3-proto::all-singular.%%has-int32-value singular-proto)
        (proto3-proto:all-singular.clear-int32-value singular-proto)))
    (unless *benchmark-mode*
      (assert-true (benchmark-filter-matches-p ".*" "BM_Proto2_Serialize_Optimized"))
      (assert-true (benchmark-filter-matches-p "Proto2.*Optimized" "BM_Proto2_Serialize_Optimized"))
      (assert-false (benchmark-filter-matches-p "NOTHING_TO_MATCH" "BM_Proto2_Serialize_Optimized"))
      (multiple-value-bind (bench-p fmt filter min-time reps)
          (parse-benchmark-argv '("timing-test"
                                  "--benchmark_format=json"
                                  "--benchmark_filter=Proto2"
                                  "--benchmark_min_time=500x"
                                  "--benchmark_repetitions=3"))
        (assert-true bench-p)
        (assert-equal "json" fmt)
        (assert-equal "Proto2" filter)
        (assert-equal "500x" min-time)
        (assert-eql 3 reps)))))

(defvar *presidents*
  '("George Washington" "John Adams" "Thomas Jefferson"
    "James Madison" "James Monroe" "John Quincy Adams"
    "Andrew Jackson" "Martin Van Buren" "William Henry Harrison"
    "John Tyler" "James K. Polk" "Zachary Taylor"
    "Millard Fillmore" "Franklin Pierce" "James Buchanan"
    "Abraham Lincoln" "Andrew Johnson" "Ulysses S. Grant"
    "Rutherford B. Hayes" "James A. Garfield" "Chester A. Arthur"
    "Grover Cleveland" "Benjamin Harrison" "Grover Cleveland"
    "William McKinley" "Theodore Roosevelt" "William Howard Taft"
    "Woodrow Wilson" "Warren G. Harding" "Calvin Coolidge"
    "Herbert Hoover" "Franklin D. Roosevelt" "Harry S. Truman"
    "Dwight D. Eisenhower" "John F. Kennedy" "Lyndon B. Johnson"
    "Richard Nixon" "Gerald Ford" "Jimmy Carter"
    "Ronald Reagan" "George H. W. Bush" "Bill Clinton"
    "George W. Bush" "Barack Obama" "Donald Trump" "Joe Biden")
  "A list of presidents from George Washington until now.")

(defun clear-serialization-functions (proto-name)
  #-sbcl
  (setf (get `,proto-name :serialize) nil
        (get `,proto-name :deserialize) nil)
  #+sbcl (fmakunbound (list :protobuf :serialize proto-name))
  #+sbcl (fmakunbound (list :protobuf :deserialize proto-name)))

(defun clear-proto3-serialization-functions ()
  (loop for message in '(proto3-proto:population
                         proto3-proto:address
                         proto3-proto:person)
        do
     (clear-serialization-functions message)))

(defun proto3-create-serialization-functions ()
  (pi::make-serializer proto3-proto:population)
  (pi::make-serializer proto3-proto:person)
  (pi::make-serializer proto3-proto:address)
  (pi::make-deserializer proto3-proto:population)
  (pi::make-deserializer proto3-proto:person)
  (pi::make-deserializer proto3-proto:address))

(deftest proto3-serialization-times (timing-suite)
  (let ((population (proto3-proto:make-population))
        (count 0))
    (loop for name in *presidents* do
      (let ((address (proto3-proto:make-address))
            (person (proto3-proto:make-person))
            (spouse (proto3-proto:make-person)))
        (incf count)
        (setf (proto3-proto:address.street address) name)
        (setf (proto3-proto:address.s-number address) count)
        (setf (proto3-proto:person.id spouse) 123456)
        (setf (proto3-proto:person.name spouse) "Spouse")
        (setf (proto3-proto:person.id person) count)
        (setf (proto3-proto:person.name person) name)
        (setf (proto3-proto:person.home person) address)
        (setf (proto3-proto:person.spouse person) spouse)
        (setf (proto3-proto:person.odd-p person) (oddp count))
        (push person (proto3-proto:population.people population))))
    (run-timed-section "BM_Proto3_Serialize_Reflective"
                       "Proto3 Performance Test Serialization"
                       1000
      (serialize-to-bytes population (type-of population)))
    (let* ((buffer (serialize-to-bytes population (type-of population)))
           (result (deserialize-from-bytes (type-of population) buffer)))
      (assert-true (proto-equal population result :exact t))

      (run-timed-section "BM_Proto3_Deserialize_Reflective"
                         "Proto3 Performance Test Deserialization"
                         1000
        (deserialize-from-bytes (type-of population) buffer)))
    (proto3-create-serialization-functions)
    (run-timed-section "BM_Proto3_Serialize_Optimized"
                       "Proto3 Performance Test Serialization Optimized"
                       1000
      (serialize-to-bytes population (type-of population)))
    (let* ((buffer (serialize-to-bytes population (type-of population)))
           (result (deserialize-from-bytes (type-of population) buffer)))
      (assert-true (proto-equal population result :exact t))

      (run-timed-section "BM_Proto3_Deserialize_Optimized"
                         "Proto3 Performance Test Deserialization Optimized"
                         1000
        (deserialize-from-bytes (type-of population) buffer)))
    (clear-proto3-serialization-functions)))

(defun clear-proto2-serialization-functions ()
  (loop for message in '(serial-proto:population
                         serial-proto:address
                         serial-proto:person)
        do
     (clear-serialization-functions message)))

(defun proto2-create-serialization-functions ()
  (pi::make-serializer serial-proto:population)
  (pi::make-serializer serial-proto:person)
  (pi::make-serializer serial-proto:address)
  (pi::make-deserializer serial-proto:population)
  (pi::make-deserializer serial-proto:person)
  (pi::make-deserializer serial-proto:address))

(deftest proto2-serialization-times (timing-suite)
  (let ((population (serial-proto:make-population))
        (count 0))
    (loop for name in *presidents* do
      (let ((address (serial-proto:make-address))
            (person (serial-proto:make-person))
            (spouse (serial-proto:make-person)))
        (incf count)
        (setf (serial-proto:address.street address) name)
        (setf (serial-proto:address.s-number address) count)
        (setf (serial-proto:person.id spouse) 123456)
        (setf (serial-proto:person.name spouse) "Spouse")
        (setf (serial-proto:person.id person) count)
        (setf (serial-proto:person.name person) name)
        (setf (serial-proto:person.home person) address)
        (setf (serial-proto:person.spouse person) spouse)
        (setf (serial-proto:person.odd-p person) (oddp count))
        (push person (serial-proto:population.people population))))
    (run-timed-section "BM_Proto2_Serialize_Reflective"
                       "Proto2 Performance Test Serialization"
                       1000
      (serialize-to-bytes population (type-of population)))
    (let* ((buffer (serialize-to-bytes population (type-of population)))
           (result (deserialize-from-bytes (type-of population) buffer)))
      (assert-true (proto-equal population result :exact t))

      (run-timed-section "BM_Proto2_Deserialize_Reflective"
                         "Proto2 Performance Test Deserialization"
                         1000
        (deserialize-from-bytes (type-of population) buffer)))
    (proto2-create-serialization-functions)
    (run-timed-section "BM_Proto2_Serialize_Optimized"
                       "Proto2 Performance Test Serialization Optimized"
                       1000
      (serialize-to-bytes population (type-of population)))
    (let* ((buffer (serialize-to-bytes population (type-of population)))
           (result (deserialize-from-bytes (type-of population) buffer)))
      (assert-true (proto-equal population result :exact t))

      (run-timed-section "BM_Proto2_Deserialize_Optimized"
                         "Proto2 Performance Test Deserialization Optimized"
                         1000
        (deserialize-from-bytes (type-of population) buffer)))
    (clear-proto2-serialization-functions)))

(pi:define-enum sparse-timing-enum ()
  (:s0 :index 0)
  (:s1 :index 7)
  (:s2 :index 14)
  (:s3 :index 21)
  (:s4 :index 28)
  (:s5 :index 35)
  (:s6 :index 42)
  (:s7 :index 49)
  (:s8 :index 56)
  (:s9 :index 63)
  (:s10 :index 70)
  (:s11 :index 77)
  (:s12 :index 84)
  (:s13 :index 91)
  (:s14 :index 98)
  (:s15 :index 105)
  (:s16 :index 112)
  (:s17 :index 119)
  (:s18 :index 126)
  (:s19 :index 133)
  (:s20 :index 140)
  (:s21 :index 147)
  (:s22 :index 154)
  (:s23 :index 161))

(pi:define-message sparse-enum-holder ()
  (single :index 1 :type sparse-timing-enum :kind :enum
          :label (:optional) :field-presence :explicit :default :s0
          :json-name "single")
  (unpacked :index 2 :type sparse-timing-enum :kind :enum
            :label (:repeated :list) :packed nil :field-presence :implicit
            :json-name "unpacked")
  (packed :index 3 :type sparse-timing-enum :kind :enum
          :label (:repeated :list) :packed t :field-presence :implicit
          :json-name "packed"))

(defun run-enum-benchmarks (size msg make-optimized)
  "Time reflective, then optimized, serialization of the enum-holding MSG.
SIZE names the enum in the benchmark name. MAKE-OPTIMIZED is a function that
generates the optimized (de)serializers for MSG's type."
  (let ((type (type-of msg)))
    (flet ((run-pair (mode)
             (run-timed-section (format nil "BM_Enum_~A_Serialize_~A" size mode)
                                (format nil "~A Enum Serialization ~A" size mode)
                                10000
               (serialize-to-bytes msg type))
             (let ((buffer (serialize-to-bytes msg type)))
               (assert-true (proto-equal msg (deserialize-from-bytes type buffer) :exact t))
               (run-timed-section (format nil "BM_Enum_~A_Deserialize_~A" size mode)
                                  (format nil "~A Enum Deserialization ~A" size mode)
                                  10000
                 (deserialize-from-bytes type buffer)))))
      (run-pair "Reflective")
      (funcall make-optimized)
      (run-pair "Optimized"))))

(defun install-optimized-codecs (message-type)
  "Generate and install compiled (de)serializers for MESSAGE-TYPE at runtime."
  (let ((desc (find-message-descriptor message-type :error-p t)))
    (handler-bind ((style-warning #'muffle-warning))
      (eval (pi::generate-serializer desc))
      (eval (pi::generate-deserializer desc)))))

(deftest enum-serialization-times (timing-suite)
  (let ((small (loop for i below 64 collect (if (oddp i) :baz :auto)))
        (large (loop for i below 64 collect (intern (format nil "S~D" (mod i 24)) :keyword))))
    (run-enum-benchmarks "Small"
                         (serial-proto:make-message-v2 :e :baz :e3 small :e4 small)
                         (lambda () (install-optimized-codecs 'serial-proto:message-v2)))
    (run-enum-benchmarks "Large"
                         (make-sparse-enum-holder :single :s23 :unpacked large :packed large)
                         (lambda () (install-optimized-codecs 'sparse-enum-holder)))))

(pi:define-message vector-timing-holder ()
  (int-values :index 1 :type cl-protobufs:int64 :kind :scalar
              :label (:repeated :vector) :packed nil :field-presence :implicit
              :json-name "intValues"))

(pi:define-message packed-vector-timing-holder ()
  (int-values :index 1 :type cl-protobufs:int64 :kind :scalar
              :label (:repeated :vector) :packed t :field-presence :implicit
              :json-name "intValues"))

(defun run-vector-benchmarks (label msg make-optimized)
  "Time reflective, then optimized, serialization of the vector-holding MSG.
LABEL names the benchmark variant. MAKE-OPTIMIZED generates the optimized
(de)serializers for MSG's type."
  (let ((type (type-of msg)))
    (flet ((run-pair (mode)
             (run-timed-section (format nil "BM_Vector_~A_Serialize_~A" label mode)
                                (format nil "~A Vector Serialization ~A" label mode)
                                10000
               (serialize-to-bytes msg type))
             (let ((buffer (serialize-to-bytes msg type)))
               (assert-true (proto-equal msg (deserialize-from-bytes type buffer) :exact t))
               (run-timed-section (format nil "BM_Vector_~A_Deserialize_~A" label mode)
                                  (format nil "~A Vector Deserialization ~A" label mode)
                                  10000
                 (deserialize-from-bytes type buffer)))))
      (run-pair "Reflective")
      (funcall make-optimized)
      (run-pair "Optimized")
      (clear-serialization-functions type))))

(deftest vector-serialization-times (timing-suite)
  (let ((one-msg (make-vector-timing-holder))
        (many-msg (make-vector-timing-holder))
        (packed-msg (make-packed-vector-timing-holder)))
    (vector-timing-holder.push-int-values 42 one-msg)
    (loop for i below 64 do
      (vector-timing-holder.push-int-values i many-msg)
      (packed-vector-timing-holder.push-int-values i packed-msg))
    (run-vector-benchmarks "1Elem"
                           one-msg
                           (lambda () (install-optimized-codecs 'vector-timing-holder)))
    (run-vector-benchmarks "64Elem"
                           many-msg
                           (lambda () (install-optimized-codecs 'vector-timing-holder)))
    (run-vector-benchmarks "Packed64Elem"
                           packed-msg
                           (lambda () (install-optimized-codecs 'packed-vector-timing-holder)))))

(defparameter *bench-repeated-message-count* 20
  "Number of repeated_message entries in the text-format and JSON benchmark inputs.")

(defun bench-text-format-input (&key commented)
  "Return a representative TextFormatTest text-format string.
When COMMENTED, add indentation and # comment lines to stress whitespace skipping."
  (with-output-to-string (s)
    (flet ((line (indent fmt &rest args)
             (when commented
               (format s "~v@T# comment line before the next field~%" indent))
             (format s "~v@T~?~%" (if commented indent 0) fmt args)))
      (line 2 "int_field: 100")
      (line 2 "sint_field: -1")
      (line 2 "uint_field: 1")
      (line 2 "float_field: 1.5")
      (line 2 "double_field: 1.5d0")
      (line 2 "string_field: \"A somewhat longer string value with \\\"escapes\\\" and\\ttabs\"")
      (dolist (str '("First" "Second" "Third" "Fourth"))
        (line 2 "string_fields: '~A'" str))
      (line 2 "enum_vals: NONE")
      (line 2 "enum_vals: TWENTY_ONE")
      (line 2 "two_level_nesting { int_field: 2 }")
      (line 2 "map_field { key: 1 value: 'one' }")
      (line 2 "map_field { key: 2 value: 'two' }")
      (dotimes (i *bench-repeated-message-count*)
        (line 2 "repeated_message { int_field: ~D message_2 { int_field: ~D } }" i (* 2 i)))
      (line 2 "int64_field: 123456789012")
      (line 2 "bool_field: true")
      (line 2 "oneof_int_field: 5"))))

(defun bench-json-input ()
  "Return a representative camelCase JSON string for TextFormatTest."
  (with-output-to-string (s)
    (format s "{\"intField\":100,\"sintField\":-1,\"uintField\":1,\"floatField\":1.5,")
    (format s "\"doubleField\":1.5,")
    (format s "\"stringField\":\"A somewhat longer string value with \\\"escapes\\\" and\\ttabs\",")
    (format s "\"stringFields\":[\"First\",\"Second\",\"Third\",\"Fourth\"],")
    (format s "\"enumVals\":[\"NONE\",\"TWENTY_ONE\"],")
    (format s "\"twoLevelNesting\":{\"intField\":2},")
    (format s "\"mapField\":{\"1\":\"one\",\"2\":\"two\"},")
    (format s "\"repeatedMessage\":[")
    (dotimes (i *bench-repeated-message-count*)
      (format s "~:[~;,~]{\"intField\":~D,\"message2\":{\"intField\":~D}}" (plusp i) i (* 2 i)))
    (format s "],\"int64Field\":\"123456789012\",\"boolField\":true,\"oneofIntField\":5}")))

(defun bench-parse-text (text)
  "Parse TEXT as a text-format TextFormatTest message."
  (parse-text-format 'text-pb:text-format-test :stream (make-string-input-stream text)))

(defun bench-parse-json (json)
  "Parse JSON as a TextFormatTest message."
  (parse-json 'text-pb:text-format-test :stream (make-string-input-stream json)))

(deftest text-format-and-json-times (timing-suite)
  (let ((plain (bench-text-format-input))
        (commented (bench-text-format-input :commented t))
        (json (bench-json-input))
        (sink (make-broadcast-stream)))
    ;; Sanity-check the inputs outside the timed sections.
    (dolist (msg (list (bench-parse-text plain)
                       (bench-parse-text commented)
                       (bench-parse-json json)))
      (assert-eql 100 (text-pb:int-field msg))
      (assert-eql *bench-repeated-message-count* (length (text-pb:repeated-message msg)))
      (assert-equal '("First" "Second" "Third" "Fourth") (text-pb:string-fields msg)))
    (run-timed-section "BM_TextFormat_Parse" "Text Format Parse" 2000
      (bench-parse-text plain))
    (run-timed-section "BM_TextFormat_Parse_Commented" "Text Format Parse (commented)" 2000
      (bench-parse-text commented))
    (run-timed-section "BM_Json_Parse" "JSON Parse" 2000
      (bench-parse-json json))
    (let ((msg (bench-parse-json json)))
      (run-timed-section "BM_Json_Print_Compact" "JSON Print (compact)" 2000
        (print-json msg :stream sink :pretty-print-p nil))
      (run-timed-section "BM_Json_Print_Pretty" "JSON Print (pretty)" 2000
        (print-json msg :stream sink :pretty-print-p t)))))
