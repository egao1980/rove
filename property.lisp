(in-package #:cl-user)
(defpackage #:rove/property
  (:use #:cl)
  (:import-from #:rove/core/test
                #:deftest)
  (:export ;; generators
           #:generator
           #:gen-integer
           #:gen-float
           #:gen-boolean
           #:gen-character
           #:gen-string
           #:gen-list
           #:gen-alist
           #:gen-instance
           #:gen-constant
           #:gen-element
           ;; combinators
           #:gen-map
           #:gen-bind
           #:gen-such-that
           #:gen-filter
           #:gen-one-of
           #:gen-tuple
           #:gen-frequency
           #:sample
           ;; running
           #:*property-seed*
           #:*property-examples*
           #:*property-deadline*
           #:*property-max-shrinks*
           #:check-property
           #:for-all
           #:defproperty
           ;; results
           #:property-result
           #:property-result-passed-p
           #:property-result-seed
           #:property-result-examples-run
           #:property-result-original
           #:property-result-counterexample
           #:property-result-shrinks
           #:property-result-condition
           ;; conditions and restarts
           #:property-error
           #:generator-exhausted
           #:generator-exhausted-generator
           #:generator-exhausted-tries
           #:property-unsatisfiable
           #:deadline-exceeded
           #:deadline-exceeded-elapsed
           #:deadline-exceeded-deadline
           #:skip-example))
(in-package #:rove/property)

;;; Property-based testing with shrinking (Hypothesis role).
;;; Opt-in secondary system: plain "rove" does not load this file.

(defun not-implemented (name)
  (error "rove/property: ~S is not implemented yet" name))

;;; Settings

(defvar *property-seed* nil
  "Seed for the next property run: a non-negative integer, or NIL for a
fresh random seed. The seed used is always printed on failure.")

(defvar *property-examples* 100
  "Number of examples a property tries before it passes.")

(defvar *property-deadline* nil
  "Per-example time limit in seconds (a real), or NIL for none. An
example over the limit fails with DEADLINE-EXCEEDED and is shrunk like
any other failure.")

(defvar *property-max-shrinks* 1000
  "Upper bound on successful shrink steps after the first failure.")

;;; Conditions

(define-condition property-error (error)
  ()
  (:documentation "Base class of rove/property errors."))

(define-condition generator-exhausted (property-error)
  ((generator :initarg :generator :reader generator-exhausted-generator)
   (tries :initarg :tries :reader generator-exhausted-tries))
  (:report (lambda (c s)
             (format s "Generator ~S found no value after ~D tries"
                     (generator-exhausted-generator c)
                     (generator-exhausted-tries c))))
  (:documentation "GEN-SUCH-THAT gave up. The runner offers the
SKIP-EXAMPLE restart: the example is discarded and the run goes on."))

(define-condition property-unsatisfiable (property-error)
  ((skipped :initarg :skipped :reader property-unsatisfiable-skipped))
  (:report (lambda (c s)
             (format s "Property unsatisfiable: ~D examples skipped, none run"
                     (property-unsatisfiable-skipped c))))
  (:documentation "Every example was skipped; nothing was tested."))

(define-condition deadline-exceeded (property-error)
  ((elapsed :initarg :elapsed :reader deadline-exceeded-elapsed)
   (deadline :initarg :deadline :reader deadline-exceeded-deadline))
  (:report (lambda (c s)
             (format s "Example took ~,3Fs, deadline ~,3Fs"
                     (deadline-exceeded-elapsed c)
                     (deadline-exceeded-deadline c))))
  (:documentation "One example ran longer than *PROPERTY-DEADLINE*."))

;;; Generators

(defclass generator ()
  ()
  (:documentation "A source of random values that knows how to shrink
them. Build generators with the GEN-* functions; the generation and
shrink protocol is internal in v1."))

(defun gen-integer (&key min max)
  "Integers in [MIN, MAX] (either bound may be NIL: unbounded). Shrinks
toward 0, or toward the bound nearest to 0."
  (declare (ignore min max))
  (not-implemented 'gen-integer))

(defun gen-float (&key min max)
  "Finite double-floats in [MIN, MAX]. No NaN or infinities. Shrinks
toward simple values: small integral floats first (0.0d0, 1.0d0, …)."
  (declare (ignore min max))
  (not-implemented 'gen-float))

(defun gen-boolean ()
  "T or NIL. Shrinks to NIL."
  (not-implemented 'gen-boolean))

(defun gen-character (&key alphabet)
  "Characters, from the string or list ALPHABET when given. Shrinks
toward the first ALPHABET element, else toward #\\0."
  (declare (ignore alphabet))
  (not-implemented 'gen-character))

(defun gen-string (&key alphabet (min-length 0) max-length)
  "Strings of GEN-CHARACTER characters. Shrinks by dropping characters,
then shrinking each one."
  (declare (ignore alphabet min-length max-length))
  (not-implemented 'gen-string))

(defun gen-list (element &key (min-length 0) max-length)
  "Lists of ELEMENT values. Shrinks by dropping elements, then
shrinking each element left to right."
  (declare (ignore element min-length max-length))
  (not-implemented 'gen-list))

(defun gen-alist (key value &key (min-length 0) max-length)
  "Alists of (KEY-value . VALUE-value) conses. Shrinks like GEN-LIST."
  (declare (ignore key value min-length max-length))
  (not-implemented 'gen-alist))

(defun gen-instance (class &rest initarg-generators)
  "Instances of CLASS (a class or its name) built with MAKE-INSTANCE.
INITARG-GENERATORS is a plist: initarg, generator, …. Shrinks each
initarg value, left to right."
  (declare (ignore class initarg-generators))
  (not-implemented 'gen-instance))

(defun gen-constant (value)
  "Always VALUE."
  (declare (ignore value))
  (not-implemented 'gen-constant))

(defun gen-element (sequence)
  "One element of SEQUENCE. Shrinks toward the first element."
  (declare (ignore sequence))
  (not-implemented 'gen-element))

;;; Combinators

(defun gen-map (function generator &rest more-generators)
  "Apply FUNCTION to a value from each generator. Shrinks the inputs."
  (declare (ignore function generator more-generators))
  (not-implemented 'gen-map))

(defun gen-bind (generator function)
  "Draw a value from GENERATOR, then from the generator FUNCTION returns
for it."
  (declare (ignore generator function))
  (not-implemented 'gen-bind))

(defun gen-such-that (predicate generator &key (max-tries 100))
  "Values of GENERATOR that satisfy PREDICATE. Shrunk values still
satisfy it. After MAX-TRIES misses in a row, signals
GENERATOR-EXHAUSTED."
  (declare (ignore predicate generator max-tries))
  (not-implemented 'gen-such-that))

(defun gen-filter (predicate generator &key (max-tries 100))
  "Same as GEN-SUCH-THAT."
  (gen-such-that predicate generator :max-tries max-tries))

(defun gen-one-of (generator &rest more-generators)
  "A value from one of the generators. Shrinks toward the first one."
  (declare (ignore generator more-generators))
  (not-implemented 'gen-one-of))

(defun gen-tuple (&rest generators)
  "A list with one value from each generator. Shrinks left to right."
  (declare (ignore generators))
  (not-implemented 'gen-tuple))

(defun gen-frequency (&rest weighted-generators)
  "WEIGHTED-GENERATORS are (weight generator) lists; a branch is picked
with probability weight / total. A weight of 0 is never picked. Shrinks
toward the first branch."
  (declare (ignore weighted-generators))
  (not-implemented 'gen-frequency))

(defun sample (generator &key (count 10) seed)
  "List of COUNT values from GENERATOR. Same SEED, same list."
  (declare (ignore generator count seed))
  (not-implemented 'sample))

;;; Results

(defclass property-result ()
  ((passed-p :initarg :passed-p :reader property-result-passed-p)
   (seed :initarg :seed :reader property-result-seed
         :documentation "The seed used; rerun with it to replay.")
   (examples-run :initarg :examples-run :initform 0
                 :reader property-result-examples-run)
   (original :initarg :original :initform nil
             :reader property-result-original
             :documentation "First failing argument list, before shrinking.")
   (counterexample :initarg :counterexample :initform nil
                   :reader property-result-counterexample
                   :documentation "Shrunk failing argument list.")
   (shrinks :initarg :shrinks :initform 0 :reader property-result-shrinks)
   (condition :initarg :condition :initform nil
              :reader property-result-condition
              :documentation "Condition from the shrunk example, if any."))
  (:documentation "Outcome of CHECK-PROPERTY."))

;;; Running

(defun check-property (generators function &key (seed *property-seed*)
                                               (examples *property-examples*)
                                               (deadline *property-deadline*)
                                               (max-shrinks *property-max-shrinks*))
  "Run FUNCTION on argument lists drawn from GENERATORS (one per
argument) and return a PROPERTY-RESULT.

An example fails when FUNCTION returns NIL, signals an ERROR, a Rove
assertion inside it fails, or it exceeds DEADLINE. The first failure
is shrunk to a small counterexample. Assertions made while searching
and shrinking are not reported. Signals PROPERTY-UNSATISFIABLE when
every example was skipped."
  (declare (ignore generators function seed examples deadline max-shrinks))
  (not-implemented 'check-property))

(defun run-for-all (generators function &rest options)
  "Runtime of FOR-ALL: CHECK-PROPERTY, then one Rove assertion. On
failure it reruns the shrunk example with assertions reported and
names the counterexample and the seed."
  (declare (ignore generators function options))
  (not-implemented 'for-all))

(defun parse-options (body)
  "Split leading keyword options (:seed :examples :deadline
:max-shrinks) off BODY."
  (let ((options '()))
    (loop while (and (keywordp (first body)) (rest body))
          do (let ((key (pop body)))
               (unless (member key '(:seed :examples :deadline :max-shrinks))
                 (error "FOR-ALL: unknown option ~S" key))
               (push key options)
               (push (pop body) options)))
    (values (nreverse options) body)))

(defmacro for-all (bindings &body body)
  "Check BODY for values drawn from the generators in BINDINGS.

  (for-all ((var generator-form)*)
    [:seed s] [:examples n] [:deadline seconds] [:max-shrinks n]
    body*)

Use inside DEFTEST. Records one Rove assertion. An example fails when
BODY returns NIL, signals an error or a Rove assertion in it fails."
  (multiple-value-bind (options body) (parse-options body)
    `(run-for-all (list ,@(mapcar #'second bindings))
                  (lambda ,(mapcar #'first bindings) ,@body)
                  ,@options)))

(defmacro defproperty (name bindings &body body)
  "(deftest NAME (for-all BINDINGS . BODY)). BODY may start with the
FOR-ALL options."
  `(deftest ,name
     (for-all ,bindings ,@body)))
