(defpackage #:rove/tests/mock
  (:use #:cl #:rove #:rove/mock))
(in-package #:rove/tests/mock)

;;; Functions and methods the tests replace.

;; ECL calls functions of the same file directly unless they are NOTINLINE.
(declaim (notinline greet add2 calls-greet))

(defun greet (name) (format nil "hello ~A" name))
(defun add2 (a b) (+ a b))
(defun calls-greet (name) (greet name))

(declaim (inline inline-answer))
(defun inline-answer () 42)
(defun calls-inline-answer () (inline-answer))

(defstruct mock-row v)

(defun with-compiler-macro (x) x)
(define-compiler-macro with-compiler-macro (&whole form x)
  (declare (ignore x))
  form)

(defgeneric area (shape))
(defgeneric describe-shape (shape &key verbose))
(defclass shape () ())
(defclass square (shape) ((side :initarg :side :reader side)))
(defclass circle (shape) ())
(defmethod area ((s square)) (* (side s) (side s)))
(defmethod describe-shape ((s shape) &key verbose)
  (if verbose "a shape, verbosely" "a shape"))

(defparameter *original-greet* #'greet
  "GREET as this file defined it; DEFPARAMETER so a reload of the file refreshes it.")

;;; with-mocked-functions

(deftest replaces-and-records
  (with-mocked-functions ((greet (lambda (name) (format nil "hi ~A" name)) :as m))
    (ok (equal "hi bob" (calls-greet "bob")))
    (ok (equal "hi ann" (greet "ann")))
    (ok (= 2 (mock-call-count m)))
    (ok (mock-called-p m))
    (ok (equal '(("bob") ("ann")) (mock-call-args-list m)))
    (ok (equal '("ann") (mock-last-call-args m)))
    (ok (equal '("hi bob") (mock-call-values (first (mock-calls m)))))
    (ok (mock-called-with-p m "ann"))
    (ng (mock-called-with-p m "bob"))
    (ok (mock-any-call-p m "bob"))
    (ng (mock-called-once-with-p m "ann"))
    (ok (eq 'greet (mock-name m))))
  (ok (eq *original-greet* (fdefinition 'greet)))
  (ok (equal "hello bob" (calls-greet "bob"))))

(deftest returns-and-wraps
  (with-mocked-functions ((greet :returns (values "x" 2) :as m)
                          (add2 :wraps t :as spy))
    (ok (equal '("x" 2) (multiple-value-list (greet "a"))))
    (ok (= 5 (add2 2 3)))
    (ok (mock-called-once-with-p spy 2 3))
    (ok (equal '(5) (mock-call-values (first (mock-calls spy)))))
    (ok (mock-called-once-with-p m "a")))
  (with-mocked-functions ((greet :as m))
    (ok (null (greet "a")))
    (ok (= 1 (mock-call-count m)))))

(deftest reset-clears-calls
  (with-mocked-functions ((greet :returns 1 :as m))
    (greet 1)
    (mock-reset m)
    (ok (zerop (mock-call-count m)))
    (ng (mock-called-p m))
    (ok (null (mock-last-call-args m)))))

(deftest restores-on-non-local-exit
  (ok (signals (with-mocked-functions ((greet :returns 1))
                 (error "boom"))
               'simple-error))
  (ok (eq *original-greet* (fdefinition 'greet)))
  (catch 'out
    (with-mocked-functions ((greet :returns 1)
                            (add2 :returns 2))
      (throw 'out nil)))
  (ok (eq *original-greet* (fdefinition 'greet)))
  (ok (= 3 (add2 1 2)))
  (block early
    (with-mocked-functions ((greet :returns 1))
      (return-from early nil)))
  (ok (eq *original-greet* (fdefinition 'greet))))

(deftest nested-mocks-restore-in-order
  (with-mocked-functions ((greet :returns :outer :as outer))
    (with-mocked-functions ((greet :returns :inner :as inner))
      (ok (eq :inner (greet 1)))
      (ok (= 1 (mock-call-count inner))))
    (ok (eq :outer (greet 1)))
    (ok (= 1 (mock-call-count outer))))
  (ok (eq *original-greet* (fdefinition 'greet))))

(deftest returns-body-values
  (ok (equal '(1 2)
             (multiple-value-list
              (with-mocked-functions ((greet :returns 0))
                (values 1 2))))))

(deftest records-calls-from-other-threads
  (with-mocked-functions ((add2 :wraps t :as m))
    (let ((threads (loop repeat 4
                         collect (bt2:make-thread
                                  (lambda ()
                                    (loop for i below 50 do (add2 i 1)))))))
      (mapc #'bt2:join-thread threads)
      (ok (= 200 (mock-call-count m)))
      (ok (= 4 (length (remove-duplicates
                        (mapcar #'mock-call-thread (mock-calls m))))))
      (ok (every #'mock-call-returned-p (mock-calls m)))))
  (ok (= 3 (add2 1 2))))

(deftest undefined-function
  (ok (signals (with-mocked-functions ((rove-tests-mock-no-such-fn :returns 1))
                 nil)
               'mock-undefined-function))
  (ok (equal 7 (with-mocked-functions ((rove-tests-mock-no-such-fn :returns 7 :create t))
                 (funcall 'rove-tests-mock-no-such-fn))))
  (ng (fboundp 'rove-tests-mock-no-such-fn))
  (ok (equal 8 (handler-bind ((mock-undefined-function
                                (lambda (c)
                                  (declare (ignore c))
                                  (invoke-restart 'create-function))))
                 (with-mocked-functions ((rove-tests-mock-no-such-fn :returns 8))
                   (funcall 'rove-tests-mock-no-such-fn)))))
  (ng (fboundp 'rove-tests-mock-no-such-fn)))

(deftest refuses-macros-and-cl
  (ok (signals (with-mocked-functions ((when :returns 1)) nil) 'mock-error))
  (ok (signals (with-mocked-functions ((car :returns 1)) nil) 'mock-error))
  (ok (eq #'car (fdefinition 'car))))

(deftest compiler-macro-warning-before-first-call
  (let ((warnings nil))
    (handler-bind ((mock-inline-warning
                     (lambda (c)
                       (push c warnings)
                       (muffle-warning c))))
      (with-mocked-functions ((with-compiler-macro :returns 1))
        (ok (= 1 (length warnings)))))
    (when warnings
      (ok (eq 'with-compiler-macro (mock-error-name (first warnings))))
      (ok (search "compiler macro" (mock-inline-warning-reason (first warnings)))))))

#+sbcl
(deftest inline-functions-are-reported
  (let ((warned nil))
    (handler-bind ((mock-inline-warning
                     (lambda (c)
                       (setf warned c)
                       (muffle-warning c))))
      (with-mocked-functions ((inline-answer :returns 0))
        (ok (= 0 (funcall (fdefinition 'inline-answer))))
        (ok (= 42 (calls-inline-answer)))))
    (ok (typep warned 'mock-inline-warning))
    (ok (eq 'inline-answer (mock-error-name warned)))
    (ok (search "declaimed inline" (mock-inline-warning-reason warned)))))

;;; What sees the mock of an inlined function or accessor.
#+sbcl
(deftest inline-cases-that-see-the-mock
  (handler-bind ((mock-inline-warning #'muffle-warning))
    (with-mocked-functions ((inline-answer :returns 0) (mock-row-v :returns 1))
      (let ((row (make-mock-row :v 9))
            (name 'mock-row-v))
        ;; Compiled during the mock, inline: still the original.
        (ok (= 42 (funcall (compile nil '(lambda () (inline-answer))))))
        (ok (= 0 (funcall (compile nil '(lambda () (declare (notinline inline-answer))
                                         (inline-answer))))))
        ;; Accessor: a constant (funcall 'acc x) is a direct call.
        (ok (= 9 (funcall (compile nil '(lambda (r) (funcall 'mock-row-v r))) row)))
        (ok (= 1 (funcall name row)) "symbol in a variable")
        (ok (= 1 (funcall (fdefinition 'mock-row-v) row)) "fdefinition")))))

(deftest inline-warning-names-what-sees-the-mock
  (let ((text (princ-to-string (make-condition 'mock-inline-warning
                                               :name 'f :reason "it is declaimed inline"))))
    (ok (search "NOTINLINE" text))
    (ok (search "FDEFINITION" text))))

(deftest standalone-mock
  (let* ((m (make-mock :name 'callback :returns :ok))
         (f (mock-function m)))
    (ok (eq f (mock-function m)))
    (ok (eq :ok (funcall f 1 2)))
    (ok (eq :ok (funcall f 3)))
    (ok (equal '((1 2) (3)) (mock-call-args-list m)))
    (ok (mock-called-with-p m 3)))
  (let ((m (make-mock :function #'+)))
    (ok (= 6 (funcall (mock-function m) 1 2 3)))
    (ok (mock-called-once-with-p m 1 2 3))))

;;; with-mocked-methods

(deftest method-on-new-class
  (with-mocked-methods (((area :as m) ((c circle)) 3))
    (ok (= 3 (area (make-instance 'circle))))
    (ok (= 4 (area (make-instance 'square :side 2))))
    (ok (= 1 (mock-call-count m))))
  (ok (signals (area (make-instance 'circle)) 'error))
  (ok (= 4 (area (make-instance 'square :side 2)))))

(deftest method-replaces-and-restores
  (let ((before (find-method #'area '() (list (find-class 'square)))))
    (with-mocked-methods (((area :as m) ((s square)) (declare (ignore s)) 100))
      (ok (= 100 (area (make-instance 'square :side 2))))
      (ok (mock-called-once-with-p m (first (mock-last-call-args m)))))
    (ok (eq before (find-method #'area '() (list (find-class 'square)))))
    (ok (= 4 (area (make-instance 'square :side 2))))))

(deftest method-around-and-next-method
  (with-mocked-methods (((area :as m) :around ((s square)) (* 10 (call-next-method))))
    (ok (= 40 (area (make-instance 'square :side 2))))
    (ok (equal '(40) (mock-call-values (first (mock-calls m))))))
  (ok (= 4 (area (make-instance 'square :side 2))))
  (ok (null (find-method #'area '(:around) (list (find-class 'square)) nil))))

(deftest method-with-keys-records-all-args
  (with-mocked-methods (((describe-shape :as m) ((s square) &key verbose)
                         (if verbose "square!" "square")))
    (let ((sq (make-instance 'square :side 1)))
      (ok (equal "square!" (describe-shape sq :verbose t)))
      (ok (equal "a shape" (describe-shape (make-instance 'circle))))
      (ok (mock-called-once-with-p m sq :verbose t))))
  (ok (equal "a shape" (describe-shape (make-instance 'square :side 1)))))

(deftest method-eql-specializer
  (with-mocked-methods ((area ((s (eql :unit))) 1))
    (ok (= 1 (area :unit))))
  (ok (signals (area :unit) 'error)))

(deftest method-restores-on-non-local-exit
  (ok (signals (with-mocked-methods ((area ((s square)) 0))
                 (error "boom"))
               'simple-error))
  (ok (= 4 (area (make-instance 'square :side 2)))))

(deftest method-on-new-generic-function
  (with-mocked-methods (((rove-tests-mock-new-gf :as m) ((x integer)) (1+ x)))
    (ok (= 2 (funcall 'rove-tests-mock-new-gf 1)))
    (ok (= 1 (mock-call-count m))))
  (ng (fboundp 'rove-tests-mock-new-gf)))

(deftest method-on-plain-function-is-an-error
  (ok (signals (with-mocked-methods ((greet ((x string)) x)) nil)
               'mock-error))
  (ok (eq *original-greet* (fdefinition 'greet))))
