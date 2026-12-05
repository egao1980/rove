(defpackage #:rove/tests/property
  (:use #:cl #:rove #:rove/property))
(in-package #:rove/tests/property)

;;; Shrinking parity: tests/data/property-gold.sexp holds Hypothesis'
;;; minimal counterexamples (scripts/property-gold.py). Each case here is
;;; the same generator and property; a property returns true to pass.

(defclass point ()
  ((x :initarg :x :reader point-x)
   (y :initarg :y :reader point-y)))

(defun point-plist (p)
  (list :x (point-x p) :y (point-y p)))

(defun rle-encode (string)
  "\"aaab\" => \"3a1b\": each run as its length in decimal, then the character."
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length string))
          do (let* ((c (char string i))
                    (j (or (position c string :start i :test-not #'char=)
                           (length string))))
               (format out "~d~c" (- j i) c)
               (setf i j)))))

(defun rle-decode-buggy (code)
  "The bug: reads one digit per count, so a run of 10 or more breaks."
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length code))
          do (loop repeat (or (digit-char-p (char code i))
                              (error "Not a count digit: ~S" (char code i)))
                   do (write-char (char code (1+ i)) out))
             (incf i 2))))

(defparameter *cases*
  ;; name → (generator-thunk property &optional normalize)
  (list
   (list "int-lt-1000" (lambda () (gen-integer)) (lambda (x) (< x 1000)))
   (list "int-gt-minus-1000" (lambda () (gen-integer)) (lambda (x) (> x -1000)))
   (list "int-min-10-always-fails" (lambda () (gen-integer :min 10))
         (constantly nil))
   (list "float-lt-1.5" (lambda () (gen-float)) (lambda (x) (< x 1.5d0)))
   (list "float-not-positive" (lambda () (gen-float)) (lambda (x) (<= x 0)))
   (list "string-no-a" (lambda () (gen-string))
         (lambda (s) (not (find #\a s))))
   (list "list-len-lt-3" (lambda () (gen-list (gen-integer)))
         (lambda (l) (< (length l) 3)))
   (list "list-min-length-2-always-fails"
         (lambda () (gen-list (gen-integer) :min-length 2))
         (constantly nil))
   (list "list-sum-lt-100" (lambda () (gen-list (gen-integer :min 0)))
         (lambda (l) (< (reduce #'+ l) 100)))
   (list "alist-values-lt-10"
         (lambda () (gen-alist (gen-integer) (gen-integer)))
         (lambda (a) (every (lambda (e) (< (cdr e) 10)) a)))
   (list "instance-sum-lt-10"
         (lambda () (gen-instance 'point :x (gen-integer) :y (gen-integer)))
         (lambda (p) (< (+ (point-x p) (point-y p)) 10))
         #'point-plist)
   (list "map-double-lt-100"
         (lambda () (gen-map (lambda (x) (* 2 x)) (gen-integer)))
         (lambda (x) (< x 100)))
   (list "such-that-even-lt-100"
         (lambda () (gen-such-that #'evenp (gen-integer)))
         (lambda (x) (< x 100)))
   (list "one-of-not-string"
         (lambda () (gen-one-of (gen-integer) (gen-string)))
         (lambda (v) (not (stringp v))))
   (list "tuple-ordered"
         (lambda () (gen-tuple (gen-integer) (gen-integer)))
         (lambda (pair) (<= (first pair) (second pair))))
   ;; Equal choices that must shrink together (cl-stack#606).
   (list "equal-pair-ge-5"
         (lambda () (gen-list (gen-integer :min 0 :max 100)))
         (lambda (l) (not (and (= (length l) 2) (= (first l) (second l))
                               (>= (first l) 5)))))
   (list "run-of-3" (lambda () (gen-string :alphabet "ab"))
         (lambda (s) (not (or (search "aaa" s) (search "bbb" s)))))
   (list "rle-roundtrip" (lambda () (gen-string :alphabet "ab"))
         (lambda (s) (string= s (rle-decode-buggy (rle-encode s)))))))

(defun gold-rows ()
  (with-open-file (in (asdf:system-relative-pathname
                       "rove" "tests/data/property-gold.sexp"))
    (let ((*read-eval* nil)
          (*package* (find-package '#:rove/tests/property)))
      (mapcar (lambda (entry)
                (list (getf entry :name) (getf entry :expected)))
              (read in)))))

(deftest-parametrize shrinks-to-hypothesis-minimum
    ((name expected) :rows (gold-rows))
  (destructuring-bind (make-gen property &optional (normalize #'identity))
      (rest (or (assoc name *cases* :test #'string=)
                (error "No Lisp case for gold entry ~S" name)))
    (let ((result (check-property (list (funcall make-gen)) property
                                  :seed 20261205 :examples 1000)))
      (ng (property-result-passed-p result) name)
      (ok (equal expected
                 (funcall normalize
                          (first (property-result-counterexample result))))
          name))))

(defparameter *coupled-cases* '("equal-pair-ge-5" "run-of-3" "rle-roundtrip")
  "Cases whose minimum needs equal choices lowered together.")

(defparameter *coupled-seeds* '(1 2 3 4 5 6 7 8 9 10))

(defun coupled-rows ()
  (loop for (name expected) in (gold-rows)
        when (member name *coupled-cases* :test #'string=)
          append (loop for seed in *coupled-seeds*
                       collect (list name expected seed))))

(deftest-parametrize coupled-choices-shrink-together-on-every-seed
    ((name expected seed) :rows (coupled-rows))
  (destructuring-bind (make-gen property &optional (normalize #'identity))
      (rest (assoc name *cases* :test #'string=))
    ;; 10000 examples, as the gold script: every seed finds a failure.
    (let ((result (check-property (list (funcall make-gen)) property
                                  :seed seed :examples 10000)))
      (ng (property-result-passed-p result) name)
      (ok (equal expected
                 (funcall normalize
                          (first (property-result-counterexample result))))
          (format nil "~A seed ~D: ~S" name seed
                  (first (property-result-counterexample result)))))))

(deftest every-gold-entry-has-a-case
  (ok (equal (sort (mapcar #'first (gold-rows)) #'string<)
             (sort (mapcar #'first *cases*) #'string<))))

;;; Seeds

(deftest same-seed-same-first-counterexample
  (flet ((run-it ()
           (check-property (list (gen-list (gen-integer)))
                           (lambda (l) (< (length l) 3))
                           :seed 12345)))
    (let ((a (run-it))
          (b (run-it)))
      (ok (eql 12345 (property-result-seed a)))
      (ok (property-result-original a))
      (ok (equal (property-result-original a) (property-result-original b)))
      (ok (equal (property-result-counterexample a)
                 (property-result-counterexample b))))))

(deftest random-seed-is-reported-and-replayable
  (let* ((*property-seed* nil)
         (property (lambda (x) (< x 1000)))
         (first-run (check-property (list (gen-integer)) property))
         (seed (property-result-seed first-run)))
    (ok (typep seed '(integer 0)))
    (let ((replay (let ((*property-seed* seed))
                    (check-property (list (gen-integer)) property))))
      (ok (eql seed (property-result-seed replay)))
      (ok (equal (property-result-original first-run)
                 (property-result-original replay))))))

(deftest sample-is-deterministic-per-seed
  (ok (equal (sample (gen-integer) :count 20 :seed 7)
             (sample (gen-integer) :count 20 :seed 7)))
  (ok (= 20 (length (sample (gen-integer) :count 20 :seed 7)))))

;;; Settings

(deftest passing-property-runs-the-example-count
  (let ((calls 0))
    (let ((result (check-property (list (gen-integer))
                                  (lambda (x) (incf calls) (integerp x))
                                  :examples 37)))
      (ok (property-result-passed-p result))
      (ok (= 37 (property-result-examples-run result)))
      (ok (= 37 calls))))
  (let ((*property-examples* 5)
        (calls 0))
    (check-property (list (gen-integer)) (lambda (x) (declare (ignore x)) (incf calls)))
    (ok (= 5 calls))))

(deftest deadline-fails-slow-examples
  (let ((result (check-property (list (gen-integer :min 0 :max 3))
                                (lambda (x) (declare (ignore x)) (sleep 0.05) t)
                                :examples 3 :deadline 0.01 :seed 1)))
    (ng (property-result-passed-p result))
    (ok (typep (property-result-condition result) 'deadline-exceeded))
    (ok (equal '(0) (property-result-counterexample result)))))

(deftest error-counts-as-failure
  (let ((result (check-property (list (gen-integer))
                                (lambda (x) (when (> x 10) (error "boom")) t)
                                :seed 3 :examples 500)))
    (ng (property-result-passed-p result))
    (ok (equal '(11) (property-result-counterexample result)))
    (ok (typep (property-result-condition result) 'simple-error))))

(deftest unsatisfiable-filter-signals
  (ok (signals (check-property (list (gen-such-that (constantly nil) (gen-integer)
                                                    :max-tries 5))
                               (constantly t)
                               :examples 10 :seed 1)
               'property-unsatisfiable)))

(deftest unsatisfiable-reports-skipped-count
  (ok (eq :external
          (nth-value 1 (find-symbol "PROPERTY-UNSATISFIABLE-SKIPPED" :rove/property))))
  (let ((c (handler-case
               (check-property (list (gen-such-that (constantly nil) (gen-integer)
                                                    :max-tries 5))
                               (constantly t)
                               :examples 10 :seed 1)
             (property-unsatisfiable (c) c))))
    (ok (typep c 'property-unsatisfiable))
    (ok (eql 10 (property-unsatisfiable-skipped c)))))

;;; Generator shapes

(deftest generators-respect-bounds
  (ok (every (lambda (x) (<= -5 x 5))
             (sample (gen-integer :min -5 :max 5) :count 200 :seed 1)))
  (ok (every (lambda (x) (and (typep x 'double-float) (<= 0 x 1)))
             (sample (gen-float :min 0 :max 1) :count 200 :seed 1)))
  (ok (every (lambda (s) (and (stringp s) (every (lambda (c) (find c "xyz")) s)))
             (sample (gen-string :alphabet "xyz") :count 100 :seed 1)))
  (ok (every (lambda (l) (<= 2 (length l) 4))
             (sample (gen-list (gen-boolean) :min-length 2 :max-length 4)
                     :count 100 :seed 1)))
  (ok (every (lambda (a) (every (lambda (e) (and (consp e) (integerp (car e))
                                                 (stringp (cdr e))))
                                a))
             (sample (gen-alist (gen-integer) (gen-string)) :count 50 :seed 1)))
  (ok (every (lambda (p) (and (typep p 'point) (integerp (point-x p))))
             (sample (gen-instance 'point :x (gen-integer) :y (gen-integer))
                     :count 20 :seed 1))))

(deftest combinators-shape-values
  (ok (every #'evenp (sample (gen-map (lambda (x) (* 2 x)) (gen-integer))
                             :count 100 :seed 1)))
  (ok (every #'evenp (sample (gen-filter #'evenp (gen-integer)) :count 100 :seed 1)))
  (ok (every (lambda (v) (member v '(:a :b)))
             (sample (gen-one-of (gen-constant :a) (gen-constant :b)) :count 50 :seed 1)))
  (ok (every (lambda (v) (eq v :a))
             (sample (gen-frequency (list 1 (gen-constant :a))
                                    (list 0 (gen-constant :b)))
                     :count 100 :seed 1)))
  (ok (every (lambda (v) (and (integerp (first v)) (stringp (second v))))
             (sample (gen-tuple (gen-integer) (gen-string)) :count 50 :seed 1)))
  (ok (every (lambda (l) (= 3 (length l)))
             (sample (gen-bind (gen-constant 3)
                               (lambda (n) (gen-list (gen-boolean)
                                                     :min-length n :max-length n)))
                     :count 20 :seed 1)))
  (ok (every (lambda (v) (member v '(x y z)))
             (sample (gen-element '(x y z)) :count 50 :seed 1))))

;;; FOR-ALL / DEFPROPERTY inside Rove

(defun run-quietly (name)
  (let ((rove:*debug-on-error* nil)
        (*enable-colors* nil)
        (output (make-string-output-stream)))
    (let ((passed (let ((*standard-output* output))
                    (rove:run-test name :style :spec))))
      (values passed (get-output-stream-string output)))))

(defmacro with-temp-test ((name) definer &body body)
  `(let ((,name (intern (string (gensym "PROP")) :rove/tests/property)))
     (eval (,@definer))
     (unwind-protect (progn ,@body)
       (rove:remove-test ,name))))

(deftest for-all-passing-records-a-pass
  (with-temp-test (name)
      (list 'deftest name
            '(for-all ((x (gen-integer)) (y (gen-integer)))
               :examples 50
               (= (+ x y) (+ y x))))
    (ok (run-quietly name))))

(deftest for-all-failure-names-counterexample-and-seed
  (with-temp-test (name)
      (list 'deftest name
            '(for-all ((x (gen-integer)))
               :seed 4242 :examples 1000
               (< x 1000)))
    (multiple-value-bind (passed output) (run-quietly name)
      (ng passed)
      (ok (search "1000" output) output)
      (ok (search "4242" output) output))))

(deftest for-all-uses-special-seed
  (with-temp-test (name)
      (list 'deftest name
            '(for-all ((x (gen-integer))) (< x 1000)))
    (let ((*property-seed* 777))
      (multiple-value-bind (passed output) (run-quietly name)
        (ng passed)
        (ok (search "777" output) output)))))

(deftest for-all-rove-assertions-count-as-failures
  (with-temp-test (name)
      (list 'deftest name
            '(for-all ((s (gen-string)))
               :seed 9 :examples 1000
               (ok (not (find #\a s)))
               t))
    (multiple-value-bind (passed output) (run-quietly name)
      (ng passed)
      (ok (search "\"a\"" output) output))))

(deftest defproperty-defines-a-test
  (with-temp-test (name)
      (list 'defproperty name '((l (gen-list (gen-integer))))
            :examples 20
            '(equal l (reverse (reverse l))))
    (ok (run-quietly name))))
