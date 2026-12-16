(defpackage #:rove/tests/gaps
  (:import-from #:process-protocol)
  (:use #:cl #:rove)
  (:import-from #:rove/core/marks
                #:test-marks
                #:eval-mark-expr
                #:test-selected-by-marks-p
                #:*mark-expr*)
  (:import-from #:rove/core/diff #:format-value-diff #:maybe-value-diff)
  (:import-from #:rove/reporter/junit #:write-junit-report #:junit-reporter)
  (:import-from #:rove/core/result #:passed-test #:capture-stack #:*captured-frames*))
(in-package #:rove/tests/gaps)

(deftest (marked-slow :marks (:slow))
  (ok t))

(deftest (marked-fast :marks (:fast))
  (ok t))

(deftest mark-metadata
  (ok (equal '(:slow) (test-marks 'marked-slow)))
  (ok (eval-mark-expr :slow '(:slow)))
  (ng (eval-mark-expr :slow '(:fast)))
  (ok (eval-mark-expr '(not :slow) '(:fast)))
  (ok (eval-mark-expr '(or :slow :fast) '(:fast)))
  (ng (eval-mark-expr '(and :slow :fast) '(:slow)))
  (let ((*mark-expr* :slow))
    (ok (test-selected-by-marks-p 'marked-slow))
    (ng (test-selected-by-marks-p 'marked-fast)))
  (let ((*mark-expr* '(not :slow)))
    (ng (test-selected-by-marks-p 'marked-slow))
    (ok (test-selected-by-marks-p 'marked-fast))))

(defvar *fx-count* 0)
(defvar *fx-teardown* 0)

(deffixture bump-counter ()
  (incf *fx-count*)
  (yield *fx-count*)
  (incf *fx-teardown*))

(deffixture suite-token (:scope :suite)
  (yield :once))

(deftest fixture-test-scope
  (let ((*fx-count* 0)
        (*fx-teardown* 0))
    (with-fixture (n bump-counter)
      (ok (= n 1)))
    (ok (= *fx-count* 1))
    (ok (= *fx-teardown* 1))
    (with-fixtures ((a bump-counter) (b bump-counter))
      (ok (= a 2))
      (ok (= b 3)))
    (ok (= *fx-teardown* 3))))

(deftest fixture-suite-scope
  (with-fixture (a suite-token)
    (with-fixture (b suite-token)
      (ok (eq a :once))
      (ok (eq b :once)))))

;;; WITH-FIXTURE returns the body's values, whatever the scope, on the
;;; first (cache-miss) call and on the cached call alike.
(deffixture suite-resource (:scope :suite)
  (yield :resource))

(deffixture session-resource (:scope :session)
  (yield :resource))

(deffixture test-resource ()
  (yield :resource)
  :teardown-value)

(defun fixture-body-values (name)
  (multiple-value-list
   (rove/core/fixture::call-with-fixture
    name (lambda (v) (values :body 42 v)))))

(deftest fixture-returns-body-values
  (testing ":suite scope, first and cached call"
    (clear-fixture-caches :suite t)
    (ok (equal '(:body 42 :resource) (fixture-body-values 'suite-resource)))
    (ok (equal '(:body 42 :resource) (fixture-body-values 'suite-resource))))
  (testing ":session scope, first and cached call"
    (remhash 'session-resource rove/core/fixture:*session-fixture-cache*)
    (ok (equal '(:body 42 :resource) (fixture-body-values 'session-resource)))
    (ok (equal '(:body 42 :resource) (fixture-body-values 'session-resource))))
  (testing ":test scope returns body values, not teardown's"
    (ok (equal '(:body 42 :resource) (fixture-body-values 'test-resource))))
  (testing "WITH-FIXTURE macro, no values and one value"
    (clear-fixture-caches :suite t)
    (ok (equal '() (multiple-value-list
                    (with-fixture (v suite-resource) (declare (ignore v)) (values)))))
    (ok (equal '(:x) (multiple-value-list
                      (with-fixture (v suite-resource) (declare (ignore v)) :x))))))

(deftest local-env-restores-absence-and-duplicates
  (let* ((key "ROVE_LOCAL_ENV_RESTORE_TEST")
         (original (process-protocol:environment-variable key)))
    (unwind-protect
         (progn
           (process-protocol:unset-environment-variable key)
           (catch 'done
             (with-local-envs (list (cons key "first") (cons key "second"))
               (ok (equal "second" (process-protocol:environment-variable key)))
               (throw 'done t)))
           (ok (null (process-protocol:environment-variable key)))
           (setf (process-protocol:environment-variable key) "prior")
           (with-local-envs (list (cons key "temporary"))
             (ok (equal "temporary" (process-protocol:environment-variable key))))
           (ok (equal "prior" (process-protocol:environment-variable key))))
      (setf (process-protocol:environment-variable key) original))))

(deftest value-diff-text
  (let ((diff (format-value-diff "a" "b")))
    (ok (search "expected:" diff))
    (ok (search "actual:" diff)))
  (ok (search "expected:" (maybe-value-diff '(equal x y) '("aa" "bb"))))
  (ng (maybe-value-diff '(plusp n) '(1))))

(deftest timeout-records-failure
  (let ((name (intern (string (gensym "TO")) :rove/tests/gaps))
        (rove:*debug-on-error* nil))
    (eval `(deftest (,name :timeout 0.05)
             (sleep 1)))
    (unwind-protect
         (ng (rove:run-test name :style :none))
      (rove:remove-test name))))

(deftest junit-xml-shape
  (let ((reporter (make-instance 'junit-reporter
                                 :stream (make-broadcast-stream))))
    (rove/core/stats:record reporter
                            (make-instance 'passed-test
                                           :name "ok-case"
                                           :description "ok"))
    (let ((xml (with-output-to-string (s)
                 (write-junit-report s reporter :suite-name "gaps"))))
      (ok (search "<?xml" xml))
      (ok (search "testsuite" xml))
      (ok (search "ok-case" xml)))))

(deftest junit-xml-characters
  (let* ((reporter (make-instance 'junit-reporter :stream (make-broadcast-stream)))
         (label (format nil "a~Cb" (code-char 27)))
         (failure (make-instance 'rove/core/result:failed-assertion
                                 :desc label
                                 :diff (format nil "~C~C~C~C" (code-char 0)
                                               #\Tab #\Newline #\Return))))
    (rove/core/stats:record reporter
                            (make-instance 'rove/core/result:failed-test
                                           :name label :description "failed"
                                           :failed (list failure)))
    (let ((xml (with-output-to-string (s)
                 (write-junit-report s reporter
                                     :suite-name (format nil "λ<&>~C'~C~C~C~C"
                                                         #\" #\Tab #\Newline #\Return
                                                         (code-char 31))))))
      (ok (search "λ&lt;&amp;&gt;&quot;&apos;&#x9;&#xA;&#xD;\\u001F" xml))
      (ok (search "name=\"a\\u001Bb\"" xml))
      (ok (search "message=\"a\\u001Bb\"" xml))
      (ok (search (format nil ">a\\u001Bb\\u0000~C~%&#xD;" #\Tab) xml))
      (ng (find (code-char 27) xml))
      (ng (find (code-char 0) xml)))))

(deftest junit-xml-unicode
  (let* ((reporter (make-instance 'junit-reporter :stream (make-broadcast-stream)))
         (face (if (= char-code-limit #x10000)
                   (coerce (list (code-char #xd83d) (code-char #xde00)) 'string)
                   (string (code-char #x1f600))))
         (label (format nil "~A~C-~C~C~C" face (code-char #xd800) (code-char #xdfff)
                        (code-char #xfffe) (code-char #xffff))))
    (rove/core/stats:record reporter
                            (make-instance 'passed-test :name label :description "Unicode"))
    (let ((xml (with-output-to-string (s) (write-junit-report s reporter))))
      (ok (search (concatenate 'string face "\\uD800-\\uDFFF\\uFFFE\\uFFFF") xml)))))

(deftest shard-indices
  (let ((tests '(a b c d))
        (shard-0 '())
        (shard-1 '()))
    (loop for test in tests
          for i from 0
          if (zerop (mod i 2))
            do (push test shard-0)
          else
            do (push test shard-1))
    (ok (equal '(c a) shard-0))
    (ok (equal '(d b) shard-1))))


;;; Stacks are rendered when the failure happens, not at report time: frame
;;; arguments may be dynamic-extent objects that are dead by then.
(deftest capture-stack-renders-eagerly
  (let ((stack (capture-stack)))
    (ok (every #'stringp stack))
    (ok (<= (length stack) *captured-frames*))))

;;; cl-stack#357: ROVE must not export a generic YIELD (it clashed with
;;; SXQL/SQL-TYPE:YIELD for packages using both). Bare YIELD still works in
;;; DEFFIXTURE bodies, as does the exported FIXTURE-YIELD.
(deffixture explicit-yield ()
  (fixture-yield :explicit))

(deftest rove-does-not-export-yield
  (ng (eq :external (nth-value 1 (find-symbol "YIELD" :rove))))
  (ng (eq :external (nth-value 1 (find-symbol "YIELD" :rove/core/fixture))))
  (ok (eq :external (nth-value 1 (find-symbol "FIXTURE-YIELD" :rove))))
  (ok (eq (intern "YIELD" :rove/tests/gaps)
          (find-symbol "YIELD" :rove/tests/gaps)))
  (with-fixture (v explicit-yield)
    (ok (eq v :explicit))))

(deftest rove-coexists-with-foreign-yield
  (let ((other (or (find-package "ROVE/TESTS/GAPS-OTHER-YIELD")
                   (make-package "ROVE/TESTS/GAPS-OTHER-YIELD" :use '()))))
    (export (intern "YIELD" other) other)
    (let ((user (or (find-package "ROVE/TESTS/GAPS-YIELD-USER")
                    (make-package "ROVE/TESTS/GAPS-YIELD-USER"
                                  :use (list "CL" "ROVE" other)))))
      (ok (eq (find-symbol "YIELD" user)
              (find-symbol "YIELD" other)))
      ;; A fixture read in that package binds the foreign YIELD lexically.
      (let ((*package* user))
        (eval (read-from-string
               "(rove:deffixture foreign-yield-fx () (yield :foreign))")))
      (rove/core/fixture::call-with-fixture
       (find-symbol "FOREIGN-YIELD-FX" user)
       (lambda (v) (ok (eq v :foreign)))))))
