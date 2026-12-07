(in-package #:cl-user)
(defpackage #:rove/mock
  (:use #:cl)
  (:import-from #:bordeaux-threads)
  (:import-from #:closer-mop)
  (:export #:mock
           #:make-mock
           #:mock-name
           #:mock-function
           #:mock-calls
           #:mock-call-count
           #:mock-called-p
           #:mock-call-args-list
           #:mock-last-call-args
           #:mock-called-with-p
           #:mock-called-once-with-p
           #:mock-any-call-p
           #:mock-reset
           #:mock-call
           #:mock-call-args
           #:mock-call-values
           #:mock-call-thread
           #:mock-call-returned-p
           #:with-mocked-functions
           #:with-mocked-methods
           #:mock-error
           #:mock-error-name
           #:mock-undefined-function
           #:mock-inline-warning
           #:mock-inline-warning-reason
           #:create-function))
(in-package #:rove/mock)

;;; Contract stubs: the API exists, nothing works yet.

(define-condition mock-error (error)
  ((name :initarg :name :reader mock-error-name)))
(define-condition mock-undefined-function (mock-error) ())
(define-condition mock-inline-warning (warning)
  ((name :initarg :name :reader mock-error-name)
   (reason :initarg :reason :reader mock-inline-warning-reason)))

(defclass mock () ())
(defclass mock-call () ())

(macrolet ((stubs (&rest names)
             `(progn
                ,@(loop for n in names
                        collect `(defun ,n (&rest args)
                                   (declare (ignore args))
                                   (error "rove/mock: ~S is not implemented" ',n))))))
  (stubs make-mock mock-name mock-function mock-calls mock-call-count
         mock-called-p mock-call-args-list mock-last-call-args
         mock-called-with-p mock-called-once-with-p mock-any-call-p mock-reset
         mock-call-args mock-call-values mock-call-thread mock-call-returned-p))

(defmacro with-mocked-functions (bindings &body body)
  (declare (ignore bindings body))
  `(error "rove/mock: WITH-MOCKED-FUNCTIONS is not implemented"))

(defmacro with-mocked-methods (bindings &body body)
  (declare (ignore bindings body))
  `(error "rove/mock: WITH-MOCKED-METHODS is not implemented"))
