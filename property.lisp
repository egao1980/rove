(in-package #:cl-user)
(defpackage #:rove/property
  (:use #:cl)
  (:import-from #:rove/core/test
                #:deftest)
  (:import-from #:rove/core/stats
                #:*stats*
                #:stats
                #:with-context
                #:stats-failed-tests)
  (:import-from #:rove/core/assertion
                #:*debug-on-error*
                #:pass
                #:fail)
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
           #:property-unsatisfiable-skipped
           #:deadline-exceeded
           #:deadline-exceeded-elapsed
           #:deadline-exceeded-deadline
           #:skip-example))
(in-package #:rove/property)

;;; Property-based testing with shrinking (Hypothesis role).
;;; Opt-in secondary system: plain "rove" does not load this file.
;;;
;;; Design (minithesis style): every generator draws non-negative
;;; integer "choices" from a test case. A value is a pure function of
;;; its choice vector. Shrinking edits the vector and replays the
;;; generators; a candidate is kept when it still fails and its choices
;;; are shortlex-smaller. Combinators shrink through for free.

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

;;; PRNG: splitmix64, portable (no implementation random state).

(defparameter *mask64* #xFFFFFFFFFFFFFFFF)

(defstruct (rng (:constructor %make-rng (state)))
  (state 0 :type (unsigned-byte 64)))

(defun make-rng (seed)
  "RNG seeded from the non-negative integer SEED (64-bit chunks XORed)."
  (check-type seed (integer 0))
  (let ((s 0))
    (loop do (setf s (logxor s (logand seed *mask64*))
                   seed (ash seed -64))
          while (plusp seed))
    (%make-rng s)))

(defun next-u64 (rng)
  (let ((z (setf (rng-state rng)
                 (logand (+ (rng-state rng) #x9E3779B97F4A7C15) *mask64*))))
    (setf z (logand (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9) *mask64*)
          z (logand (* (logxor z (ash z -27)) #x94D049BB133111EB) *mask64*))
    (logxor z (ash z -31))))

(defun random-below (rng n)
  "Uniform integer in [0, N). Bignum-safe (rejection sampling)."
  (declare (type (integer 1) n))
  (if (= n 1)
      0
      (let* ((words (ceiling (integer-length n) 64))
             (range (ash 1 (* 64 words)))
             (limit (* n (floor range n))))
        (loop (let ((r 0))
                (dotimes (i words)
                  (setf r (logior (ash r 64) (next-u64 rng))))
                (when (< r limit)
                  (return (mod r n))))))))

(defun random-unit (rng)
  "Double-float in [0, 1)."
  (* (ash (next-u64 rng) -11) (scale-float 1d0 -53)))

(defun fresh-seed ()
  "The only non-deterministic step: a new seed when none is given."
  (random (ash 1 62) (make-random-state t)))

;;; Test cases and choices

(defstruct (test-case (:conc-name tc-))
  (prefix #() :type simple-vector)
  (rng nil)                             ; NIL = replay: pad with 0
  (choices (make-array 8 :adjustable t :fill-pointer 0))
  (kinds (make-array 8 :adjustable t :fill-pointer 0))
  (max-size 4096))

(defun choice (tc bound &key (kind :plain) sampler)
  "Next choice in [0, BOUND]: from the prefix, else from SAMPLER (or
uniform) when generating, else 0. Out of range or too many choices
throws to INVALID."
  (let ((i (fill-pointer (tc-choices tc))))
    (when (>= i (tc-max-size tc))
      (throw 'invalid :overrun))
    (let ((v (cond ((< i (length (tc-prefix tc)))
                    (svref (tc-prefix tc) i))
                   ((tc-rng tc)
                    (if sampler
                        (funcall sampler (tc-rng tc))
                        (random-below (tc-rng tc) (1+ bound))))
                   (t 0))))
      (when (or (minusp v) (> v bound))
        (throw 'invalid :out-of-range))
      (vector-push-extend v (tc-choices tc))
      (vector-push-extend kind (tc-kinds tc))
      v)))

(defun zigzag (n)
  "0 1 -1 2 -2 … → 0 1 2 3 4 …"
  (cond ((zerop n) 0)
        ((plusp n) (1- (* 2 n)))
        (t (* -2 n))))

(defun unzigzag (c)
  (if (oddp c) (ash (1+ c) -1) (- (ash c -1))))

;;; Generators

(defclass generator ()
  ()
  (:documentation "A source of random values that knows how to shrink
them. Build generators with the GEN-* functions; the generation and
shrink protocol is internal in v1."))

(defclass drawing-generator (generator)
  ((name :initarg :name :reader generator-name)
   (drawer :initarg :drawer :reader generator-drawer
           :type function))
  (:documentation "Generator backed by a function of the test case."))

(defmethod print-object ((g drawing-generator) stream)
  (print-unreadable-object (g stream :type t :identity t)
    (prin1 (generator-name g) stream)))

(defgeneric draw (generator test-case)
  (:documentation "Draw one value from GENERATOR, recording choices in
TEST-CASE.")
  (:method ((g drawing-generator) tc)
    (funcall (generator-drawer g) tc)))

(defun make-gen (name drawer)
  (make-instance 'drawing-generator :name name :drawer drawer))

(defparameter *big-bound* (ash 1 200))

(defun sample-magnitude (rng)
  "Small values often, else log-uniform up to 2^64."
  (if (zerop (random-below rng 4))
      (random-below rng 17)
      (random-below rng (ash 1 (random-below rng 65)))))

(defun sample-signed (rng)
  (let ((m (sample-magnitude rng)))
    (if (zerop (random-below rng 2)) m (- m))))

(defun gen-integer (&key min max)
  "Integers in [MIN, MAX] (either bound may be NIL: unbounded). Shrinks
toward 0, or toward the bound nearest to 0."
  (check-type min (or null integer))
  (check-type max (or null integer))
  (when (and min max (> min max))
    (error "GEN-INTEGER: min ~S is greater than max ~S" min max))
  (cond
    ;; Offset up from MIN.
    ((and min (>= min 0))
     (let ((bound (if max (- max min) *big-bound*)))
       (make-gen (list 'gen-integer :min min :max max)
                 (lambda (tc)
                   (+ min (choice tc bound
                                  :sampler (if max
                                               (lambda (rng) (random-below rng (1+ bound)))
                                               #'sample-magnitude)))))))
    ;; Offset down from MAX.
    ((and max (<= max 0))
     (let ((bound (if min (- max min) *big-bound*)))
       (make-gen (list 'gen-integer :min min :max max)
                 (lambda (tc)
                   (- max (choice tc bound
                                  :sampler (if min
                                               (lambda (rng) (random-below rng (1+ bound)))
                                               #'sample-magnitude)))))))
    ;; Straddles 0 (or unbounded): one zigzag choice.
    (t
     (flet ((sampler (rng)
              (let ((n (if (and min max)
                           (+ min (random-below rng (1+ (- max min))))
                           (sample-signed rng))))
                (when (and max (> n max)) (setf n (- max (- n max))))
                (when (and min (< n min)) (setf n (+ min (- min n))))
                (zigzag n))))
       (make-gen (list 'gen-integer :min min :max max)
                 (lambda (tc)
                   (let ((n (unzigzag (choice tc *big-bound*
                                              :kind :zigzag :sampler #'sampler))))
                     (when (or (and min (< n min)) (and max (> n max)))
                       (throw 'invalid :out-of-range))
                     n)))))))

;;; Floats: choices [k zz f s?]. k 0 = integral (value zz), k 1 =
;;; integer part zz plus a 52-bit fraction f; sign s only when the
;;; integer part is 0. Every integral float is simpler than every
;;; fractional one.

(defconstant +fraction-bits+ 52)
(defparameter *float-int-limit* (ash 1 1000))

(defun encode-float (u)
  "Choice components (k zz f s?) of the double-float U."
  (let ((r (rational u)))
    (if (and (integerp r) (< (abs r) (ash 1 53)))
        (list 0 (zigzag r))
        (let* ((ip (truncate r))
               (f (min (1- (ash 1 +fraction-bits+))
                       (round (* (abs (- r ip)) (ash 1 +fraction-bits+))))))
          (if (zerop ip)
              (list 1 0 f (if (minusp u) 1 0))
              (list 1 (zigzag ip) f))))))

(defun sample-float (rng dmin dmax)
  (cond ((and dmin dmax)
         (case (random-below rng 10)
           (0 dmin)
           (1 dmax)
           (t (min dmax (max dmin (+ dmin (* (random-unit rng) (- dmax dmin))))))))
        (t
         (let ((u (if (zerop (random-below rng 4))
                      (float (- (random-below rng 33) 16) 1d0)
                      (let ((ip (if (zerop (random-below rng 2))
                                    0
                                    (random-below rng (ash 1 (random-below rng 64)))))
                            (f (random-unit rng)))
                        (* (if (zerop (random-below rng 2)) 1 -1)
                           (+ (float ip 1d0) f))))))
           (when dmin (setf u (if (< u dmin) (+ dmin (- dmin u)) u)))
           (when dmax (setf u (if (> u dmax) (- dmax (- u dmax)) u)))
           (when dmin (setf u (max u dmin)))
           u))))

(defun gen-float (&key min max)
  "Finite double-floats in [MIN, MAX]. No NaN or infinities. Shrinks
toward simple values: small integral floats first (0.0d0, 1.0d0, …)."
  (check-type min (or null real))
  (check-type max (or null real))
  (when (and min max (> min max))
    (error "GEN-FLOAT: min ~S is greater than max ~S" min max))
  (let ((dmin (and min (float min 1d0)))
        (dmax (and max (float max 1d0))))
    (make-gen
     (list 'gen-float :min min :max max)
     (lambda (tc)
       (let* ((parts (when (tc-rng tc)
                       (encode-float (sample-float (tc-rng tc) dmin dmax))))
              (next (lambda (rng) (declare (ignore rng)) (pop parts)))
              (k (choice tc 1 :kind :index :sampler next))
              (ip (unzigzag (choice tc *big-bound* :kind :zigzag :sampler next))))
         (when (> (abs ip) *float-int-limit*)
           (throw 'invalid :out-of-range))
         (let ((v (if (zerop k)
                      (float ip 1d0)
                      (let* ((f (choice tc (1- (ash 1 +fraction-bits+))
                                        :sampler next))
                             (sign (cond ((plusp ip) 1)
                                         ((minusp ip) -1)
                                         ((zerop (choice tc 1 :kind :flag :sampler next)) 1)
                                         (t -1))))
                        (float (+ ip (* sign f (expt 2 (- +fraction-bits+)))) 1d0)))))
           (when dmin (setf v (max v dmin)))
           (when dmax (setf v (min v dmax)))
           v))))))

(defun gen-boolean ()
  "T or NIL. Shrinks to NIL."
  (make-gen '(gen-boolean)
            (lambda (tc) (= 1 (choice tc 1 :kind :flag)))))

(defparameter *default-characters*
  (concatenate 'string
               "0123456789abcdefghijklmnopqrstuvwxyz"
               "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
               " !\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~")
  "Default character pool. The first 62 (digits and letters) are drawn
most often; shrinking goes toward #\\0.")

(defun gen-character (&key alphabet)
  "Characters, from the string or list ALPHABET when given. Shrinks
toward the first ALPHABET element, else toward #\\0."
  (let* ((pool (coerce (or alphabet *default-characters*) 'simple-vector))
         (n (length pool)))
    (when (zerop n)
      (error "GEN-CHARACTER: empty alphabet"))
    (make-gen (list 'gen-character :alphabet alphabet)
              (lambda (tc)
                (svref pool
                       (choice tc (1- n)
                               :kind :index
                               :sampler (if alphabet
                                            nil
                                            (lambda (rng)
                                              (if (zerop (random-below rng 4))
                                                  (random-below rng n)
                                                  (random-below rng (min n 62)))))))))))

(defun draw-elements (tc draw-one min-length max-length)
  "Collect MIN-LENGTH forced elements, then one stop/continue flag
before each optional element (0 = stop)."
  (let ((items '()) (count 0))
    (loop while (< count min-length)
          do (push (funcall draw-one tc) items)
             (incf count))
    (loop while (or (null max-length) (< count max-length))
          do (when (zerop (choice tc 1 :kind :flag
                                       :sampler (lambda (rng)
                                                  (if (zerop (random-below rng 6)) 0 1))))
               (return))
             (push (funcall draw-one tc) items)
             (incf count))
    (nreverse items)))

(defun check-lengths (who min-length max-length)
  (check-type min-length (integer 0))
  (check-type max-length (or null (integer 0)))
  (when (and max-length (< max-length min-length))
    (error "~A: max-length ~S is less than min-length ~S" who max-length min-length)))

(defun gen-string (&key alphabet (min-length 0) max-length)
  "Strings of GEN-CHARACTER characters. Shrinks by dropping characters,
then shrinking each one."
  (check-lengths 'gen-string min-length max-length)
  (let ((char-gen (gen-character :alphabet alphabet)))
    (make-gen (list 'gen-string :alphabet alphabet)
              (lambda (tc)
                (coerce (draw-elements tc (lambda (tc) (draw char-gen tc))
                                       min-length max-length)
                        'string)))))

(defun gen-list (element &key (min-length 0) max-length)
  "Lists of ELEMENT values. Shrinks by dropping elements, then
shrinking each element left to right."
  (check-type element generator)
  (check-lengths 'gen-list min-length max-length)
  (make-gen (list 'gen-list element)
            (lambda (tc)
              (draw-elements tc (lambda (tc) (draw element tc))
                             min-length max-length))))

(defun gen-alist (key value &key (min-length 0) max-length)
  "Alists of (KEY-value . VALUE-value) conses. Shrinks like GEN-LIST."
  (check-type key generator)
  (check-type value generator)
  (check-lengths 'gen-alist min-length max-length)
  (make-gen (list 'gen-alist key value)
            (lambda (tc)
              (draw-elements tc (lambda (tc)
                                  (let* ((k (draw key tc))
                                         (v (draw value tc)))
                                    (cons k v)))
                             min-length max-length))))

(defun gen-instance (class &rest initarg-generators)
  "Instances of CLASS (a class or its name) built with MAKE-INSTANCE.
INITARG-GENERATORS is a plist: initarg, generator, …. Shrinks each
initarg value, left to right."
  (check-type class (or symbol class))
  (loop for gen in (rest initarg-generators) by #'cddr
        do (check-type gen generator))
  (make-gen (list 'gen-instance class)
            (lambda (tc)
              (apply #'make-instance class
                     (loop for (initarg gen) on initarg-generators by #'cddr
                           collect initarg
                           collect (draw gen tc))))))

(defun gen-constant (value)
  "Always VALUE."
  (make-gen (list 'gen-constant value)
            (lambda (tc) (declare (ignore tc)) value)))

(defun gen-element (sequence)
  "One element of SEQUENCE. Shrinks toward the first element."
  (let* ((items (coerce sequence 'simple-vector))
         (n (length items)))
    (when (zerop n)
      (error "GEN-ELEMENT: empty sequence"))
    (make-gen (list 'gen-element sequence)
              (lambda (tc) (svref items (choice tc (1- n) :kind :index))))))

;;; Combinators

(defun gen-map (function generator &rest more-generators)
  "Apply FUNCTION to a value from each generator. Shrinks the inputs."
  (let ((gens (cons generator more-generators)))
    (dolist (g gens) (check-type g generator))
    (make-gen (list 'gen-map function)
              (lambda (tc)
                (apply function
                       (loop for g in gens collect (draw g tc)))))))

(defun gen-bind (generator function)
  "Draw a value from GENERATOR, then from the generator FUNCTION returns
for it."
  (check-type generator generator)
  (make-gen (list 'gen-bind function)
            (lambda (tc)
              (draw (funcall function (draw generator tc)) tc))))

(defun gen-such-that (predicate generator &key (max-tries 100))
  "Values of GENERATOR that satisfy PREDICATE. Shrunk values still
satisfy it. After MAX-TRIES misses in a row, signals
GENERATOR-EXHAUSTED."
  (check-type generator generator)
  (check-type max-tries (integer 1))
  (let (self)
    (setf self
          (make-gen (list 'gen-such-that predicate)
                    (lambda (tc)
                      (block draw-one
                        (loop repeat max-tries
                              do (let ((v (draw generator tc)))
                                   (when (funcall predicate v)
                                     (return-from draw-one v))))
                        (error 'generator-exhausted :generator self
                                                    :tries max-tries)))))
    self))

(defun gen-filter (predicate generator &key (max-tries 100))
  "Same as GEN-SUCH-THAT."
  (gen-such-that predicate generator :max-tries max-tries))

(defun gen-one-of (generator &rest more-generators)
  "A value from one of the generators. Shrinks toward the first one."
  (let* ((gens (coerce (cons generator more-generators) 'simple-vector))
         (n (length gens)))
    (loop for g across gens do (check-type g generator))
    (make-gen '(gen-one-of)
              (lambda (tc)
                (draw (svref gens (choice tc (1- n) :kind :index)) tc)))))

(defun gen-tuple (&rest generators)
  "A list with one value from each generator. Shrinks left to right."
  (dolist (g generators) (check-type g generator))
  (make-gen '(gen-tuple)
            (lambda (tc)
              (loop for g in generators collect (draw g tc)))))

(defun gen-frequency (&rest weighted-generators)
  "WEIGHTED-GENERATORS are (weight generator) lists; a branch is picked
with probability weight / total. A weight of 0 is never picked. Shrinks
toward the first branch."
  (let* ((weights (coerce (mapcar #'first weighted-generators) 'simple-vector))
         (gens (coerce (mapcar #'second weighted-generators) 'simple-vector))
         (n (length gens))
         (total (reduce #'+ weights)))
    (loop for w across weights do (check-type w (integer 0)))
    (loop for g across gens do (check-type g generator))
    (unless (plusp total)
      (error "GEN-FREQUENCY: no branch has a positive weight"))
    (make-gen '(gen-frequency)
              (lambda (tc)
                (let ((i (choice tc (1- n)
                                 :kind :index
                                 :sampler (lambda (rng)
                                            (let ((r (random-below rng total)))
                                              (loop for i from 0
                                                    for w across weights
                                                    do (if (< r w)
                                                           (return i)
                                                           (decf r w))))))))
                  (when (zerop (svref weights i))
                    (throw 'invalid :zero-weight))
                  (draw (svref gens i) tc))))))

;;; Drawing with the SKIP-EXAMPLE restart

(defun draw-arguments (tc generators)
  "List of values, one per generator, or :SKIP when a generator was
exhausted or the test case ran out of room. :INVALID when a replay
choice was out of range."
  (let ((outcome :invalid) (args nil))
    (catch 'invalid
      (restart-case
          (handler-bind ((generator-exhausted
                           (lambda (c)
                             (let ((r (find-restart 'skip-example c)))
                               (when r (invoke-restart r))))))
            (setf args (loop for g in generators collect (draw g tc))
                  outcome :ok))
        (skip-example ()
          :report "Discard this example and go on with the next one."
          (setf outcome :skip))))
    (if (and (eq outcome :invalid) (tc-rng tc))
        (values :skip nil)
        (values outcome args))))

;;; Running one example (assertions go to a private, silent stats)

(defun run-case (tc generators function deadline)
  "Run FUNCTION on values drawn into TC.
Values: status (:pass :fail :skip :invalid), arguments, condition."
  (let ((*stats* (make-instance 'stats))
        (*debug-on-error* nil))
    (with-context (context :name "property-example")
      (multiple-value-bind (outcome args) (draw-arguments tc generators)
        (unless (eq outcome :ok)
          (return-from run-case (values outcome args nil)))
        (let ((start (get-internal-real-time))
              (result nil)
              (condition nil))
          (handler-case (setf result (apply function args))
            (error (e) (setf condition e)))
          (let ((elapsed (/ (float (- (get-internal-real-time) start) 1d0)
                            internal-time-units-per-second)))
            (cond (condition (values :fail args condition))
                  ((plusp (length (stats-failed-tests context)))
                   (values :fail args nil))
                  ((and deadline (> elapsed deadline))
                   (values :fail args (make-condition 'deadline-exceeded
                                                      :elapsed elapsed
                                                      :deadline deadline)))
                  ((null result) (values :fail args nil))
                  (t (values :pass args nil)))))))))

;;; Shrinking

(defun shortlex< (a b)
  (let ((la (length a)) (lb (length b)))
    (cond ((< la lb) t)
          ((> la lb) nil)
          (t (loop for x across a
                   for y across b
                   do (cond ((< x y) (return t))
                            ((> x y) (return nil)))
                   finally (return nil))))))

(defstruct (shrinker (:conc-name sh-))
  generators function deadline
  best best-kinds args condition
  (shrinks 0) (attempts 0)
  (max-shrinks 0) (max-attempts 0)
  (cache (make-hash-table :test 'equalp)))

(defun sh-done-p (sh)
  (or (>= (sh-shrinks sh) (sh-max-shrinks sh))
      (>= (sh-attempts sh) (sh-max-attempts sh))))

(defun consider (sh candidate)
  "Run CANDIDATE (a simple-vector of choices). Adopt it when it still
fails and its recorded choices are shortlex-smaller. True on adoption."
  (when (and (not (sh-done-p sh))
             (shortlex< candidate (sh-best sh)))
    ;; A candidate seen before cannot improve on the current best.
    (unless (gethash candidate (sh-cache sh))
      (setf (gethash (copy-seq candidate) (sh-cache sh)) t)
      (let ((tc (make-test-case :prefix candidate)))
        (incf (sh-attempts sh))
        (multiple-value-bind (status args condition)
            (run-case tc (sh-generators sh) (sh-function sh) (sh-deadline sh))
          (let ((got (coerce (tc-choices tc) 'simple-vector)))
            (when (and (eq status :fail) (shortlex< got (sh-best sh)))
              (setf (sh-best sh) got
                    (sh-best-kinds sh) (coerce (tc-kinds tc) 'simple-vector)
                    (sh-args sh) args
                    (sh-condition sh) condition)
              (incf (sh-shrinks sh))
              t)))))))

(defun replace-at (sh i value &optional j jvalue)
  (let ((b (copy-seq (sh-best sh))))
    (when (and (< i (length b)) (or (null j) (< j (length b))))
      (setf (svref b i) value)
      (when j (setf (svref b j) jvalue))
      (consider sh b))))

(defun bin-search-down (lo hi pred)
  "Smallest K in [LO, HI] with PRED true, assuming PRED (HI) holds."
  (if (funcall pred lo)
      lo
      (loop while (< (1+ lo) hi)
            do (let ((mid (floor (+ lo hi) 2)))
                 (if (funcall pred mid) (setf hi mid) (setf lo mid)))
            finally (return hi))))

(defun pass-delete (sh)
  (let ((progress nil))
    (dolist (k '(8 4 3 2 1) progress)
      (loop for i downfrom (- (length (sh-best sh)) k) to 0
            do (let ((b (sh-best sh)))
                 (when (<= (+ i k) (length b))
                   (when (consider sh (concatenate 'simple-vector
                                                   (subseq b 0 i)
                                                   (subseq b (+ i k))))
                     (setf progress t))))))))

(defun pass-zero (sh)
  (let ((progress nil))
    (dolist (k '(8 4 2 1) progress)
      (loop for i downfrom (- (length (sh-best sh)) k) to 0
            do (let ((b (sh-best sh)))
                 (when (and (<= (+ i k) (length b))
                            (find-if #'plusp b :start i :end (+ i k)))
                   (let ((c (copy-seq b)))
                     (fill c 0 :start i :end (+ i k))
                     (when (consider sh c) (setf progress t)))))))))

(defun pass-lower (sh)
  (let ((progress nil))
    (loop for i from 0
          while (< i (length (sh-best sh)))
          do (block one
               (flet ((current () (if (< i (length (sh-best sh))) (svref (sh-best sh) i) 0)))
                 (when (zerop (current)) (return-from one))
                 (when (replace-at sh i 0)
                   (setf progress t)
                   (return-from one))
                 (dolist (stride '(1 2 4))
                   (let* ((c (current))
                          (base (mod c stride))
                          (hi (floor (- c base) stride)))
                     (when (plusp hi)
                       (let ((before (sh-shrinks sh)))
                         (bin-search-down 0 hi
                                          (lambda (k)
                                            (replace-at sh i (+ base (* stride k)))))
                         (when (> (sh-shrinks sh) before) (setf progress t))))))
                 (loop for d from 1 to 4
                       do (let ((c (current)))
                            (when (and (>= (- c d) 0) (replace-at sh i (- c d)))
                              (setf progress t)))))))
    progress))

;;; Duplicated choices (Hypothesis minimize_duplicated_choices). Two
;;; equal values the property needs equal, like (n n) or a run "bbb",
;;; fail to shrink one at a time: lowering one breaks the equality. So
;;; every choice of the same kind and value is lowered as one.

(defun replace-many (sh indices value)
  (let ((b (copy-seq (sh-best sh))))
    (when (every (lambda (i) (< i (length b))) indices)
      (dolist (i indices) (setf (svref b i) value))
      (consider sh b))))

(defun duplicated-groups (sh)
  "Index lists of non-zero choices that share kind and value, two or
more per group, ordered by first index."
  (let ((table (make-hash-table :test 'equal))
        (order '()))
    (loop for v across (sh-best sh)
          for k across (sh-best-kinds sh)
          for i from 0
          when (plusp v)
            do (let ((key (cons k v)))
                 (unless (gethash key table) (push key order))
                 (push i (gethash key table))))
    (loop for key in (nreverse order)
          for group = (reverse (gethash key table))
          when (rest group) collect group)))

(defun group-value (sh group)
  "Shared value of GROUP in the current best, or NIL when an earlier
adoption changed any of its choices."
  (let ((b (sh-best sh)) (kinds (sh-best-kinds sh)) (i0 (first group)))
    (when (every (lambda (i) (and (< i (length b))
                                  (eql (svref b i) (svref b i0))
                                  (eq (svref kinds i) (svref kinds i0))))
                 group)
      (svref b i0))))

(defun pass-lower-duplicates (sh)
  "Binary-search one shared, lower value for each group of equal choices."
  (let ((progress nil))
    (dolist (group (duplicated-groups sh) progress)
      (let ((v (group-value sh group)))
        (when (and v (plusp v))
          (let ((before (sh-shrinks sh)))
            (bin-search-down 0 v (lambda (k) (replace-many sh group k)))
            (when (> (sh-shrinks sh) before) (setf progress t))))))))

(defun decode-numeric (kind c)
  (ecase kind (:plain c) (:zigzag (unzigzag c))))

(defun encode-numeric (kind n)
  (ecase kind
    (:plain (if (minusp n) nil n))
    (:zigzag (zigzag n))))

(defun pass-redistribute (sh)
  "Move value from an earlier numeric choice onto a later one."
  (let ((progress nil))
    (loop for i from 0
          while (< i (length (sh-best sh)))
          do (loop for j from (1+ i) to (+ i 8)
                   while (< j (length (sh-best sh)))
                   do (let ((ki (svref (sh-best-kinds sh) i))
                            (kj (svref (sh-best-kinds sh) j)))
                        (when (and (member ki '(:plain :zigzag))
                                   (member kj '(:plain :zigzag)))
                          (let* ((a (decode-numeric ki (svref (sh-best sh) i)))
                                 (b (decode-numeric kj (svref (sh-best sh) j)))
                                 (sigma (signum a)))
                            (unless (zerop a)
                              (loop for k = (abs a) then (floor k 2)
                                    while (plusp k)
                                    do (let ((ci (encode-numeric ki (- a (* sigma k))))
                                             (cj (encode-numeric kj (+ b (* sigma k)))))
                                         (when (and ci cj (replace-at sh i ci j cj))
                                           (setf progress t)
                                           (return))))))))))
    progress))

(defun pass-sweep (sh)
  "Lower choice I, then try small values at a nearby choice J."
  (let ((progress nil))
    (loop for i from 0
          while (< i (length (sh-best sh)))
          do (let ((c (svref (sh-best sh) i)))
               (when (plusp c)
                 (dolist (ci (remove-duplicates (list (1- c) 0)))
                   (loop for j from (1+ i) to (+ i 4)
                         while (< j (length (sh-best sh)))
                         do (loop for v from 0 to 16
                                  do (when (replace-at sh i ci j v)
                                       (setf progress t)
                                       (return))))))))
    progress))

(defun shrink (sh)
  (loop until (sh-done-p sh)
        do (let ((progress nil))
             (dolist (pass (list #'pass-delete #'pass-zero #'pass-lower
                                 #'pass-lower-duplicates #'pass-redistribute))
               (when (funcall pass sh) (setf progress t)))
             (unless progress
               (setf progress (pass-sweep sh)))
             (unless progress (return))))
  sh)

;;; Sampling

(defun sample (generator &key (count 10) seed)
  "List of COUNT values from GENERATOR. Same SEED, same list."
  (check-type generator generator)
  (check-type count (integer 0))
  (let ((rng (make-rng (or seed (fresh-seed))))
        (out '())
        (n 0)
        (tries 0))
    (loop while (< n count)
          do (if (> (incf tries) (max 100 (* 10 count)))
                 ;; Too many skips: draw once more without the restart,
                 ;; so GENERATOR-EXHAUSTED reaches the caller.
                 (progn (push (draw generator (make-test-case :rng rng)) out)
                        (incf n))
                 (let ((tc (make-test-case :rng rng)))
                   (multiple-value-bind (outcome args)
                       (draw-arguments tc (list generator))
                     (when (eq outcome :ok)
                       (push (first args) out)
                       (incf n))))))
    (nreverse out)))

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

(defmethod print-object ((r property-result) stream)
  (print-unreadable-object (r stream :type t)
    (format stream "~:[FAILED~;PASSED~] seed=~D examples=~D"
            (property-result-passed-p r)
            (property-result-seed r)
            (property-result-examples-run r))))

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
  (check-type seed (or null (integer 0)))
  (check-type examples (integer 0))
  (check-type deadline (or null (real 0)))
  (check-type max-shrinks (integer 0))
  (dolist (g generators) (check-type g generator))
  (let* ((seed (or seed (fresh-seed)))
         (rng (make-rng seed))
         (run 0)
         (skipped 0))
    (dotimes (i examples)
      (let ((tc (make-test-case :rng rng)))
        (multiple-value-bind (status args condition)
            (run-case tc generators function deadline)
          (ecase status
            (:skip (incf skipped))
            (:pass (incf run))
            (:fail
             (incf run)
             (let ((sh (make-shrinker
                        :generators generators :function function
                        :deadline deadline
                        :best (coerce (tc-choices tc) 'simple-vector)
                        :best-kinds (coerce (tc-kinds tc) 'simple-vector)
                        :args args :condition condition
                        :max-shrinks max-shrinks
                        :max-attempts (max 2000 (* 20 max-shrinks)))))
               (shrink sh)
               (return-from check-property
                 (make-instance 'property-result
                                :passed-p nil :seed seed :examples-run run
                                :original args
                                :counterexample (sh-args sh)
                                :shrinks (sh-shrinks sh)
                                :condition (sh-condition sh)))))))))
    (when (and (zerop run) (plusp skipped))
      (error 'property-unsatisfiable :skipped skipped))
    (make-instance 'property-result :passed-p t :seed seed :examples-run run)))

(defun run-for-all (generators function &rest options)
  "Runtime of FOR-ALL: CHECK-PROPERTY, then one Rove assertion. On
failure it reruns the shrunk example with assertions reported and
names the counterexample and the seed."
  (let ((result (apply #'check-property generators function options)))
    (if (property-result-passed-p result)
        (pass (format nil "Property holds for ~D examples (seed ~D)"
                      (property-result-examples-run result)
                      (property-result-seed result)))
        (let ((counterexample (property-result-counterexample result)))
          ;; Rerun with assertions visible.
          (if *debug-on-error*
              (apply function counterexample)
              (handler-case (apply function counterexample)
                (error () nil)))
          (fail (let ((*print-readably* nil)
                      (*print-length* nil)
                      (*print-level* nil))
                  (format nil "Property failed for ~S (seed ~D, ~D shrink~:P)~@[: ~A~]"
                          counterexample
                          (property-result-seed result)
                          (property-result-shrinks result)
                          (property-result-condition result))))))))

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
