(in-package #:cl-user)
(defpackage #:rove/mock
  (:use #:cl)
  (:import-from #:bordeaux-threads)
  (:import-from #:concurrency-protocol)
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

;;; Function and method mocks (unittest.mock role).
;;; Opt-in secondary system: plain "rove" does not load this file.
;;;
;;; - WITH-MOCKED-FUNCTIONS swaps the global definition of a function
;;;   name for the extent of the body; WITH-MOCKED-METHODS adds a method
;;;   to a generic function (or replaces the one with the same
;;;   qualifiers and specializers) for the extent of the body.
;;; - Both are global: every thread sees the mock while the form runs.
;;;   The original comes back in an UNWIND-PROTECT cleanup.
;;; - Each mock records its calls (arguments, values, thread) under a lock.

;;; Conditions

(define-condition mock-error (error)
  ((name :initarg :name :reader mock-error-name)
   (message :initarg :message :initform nil :reader mock-error-message))
  (:report (lambda (c s)
             (format s "Cannot mock ~S~@[: ~A~]"
                     (mock-error-name c) (mock-error-message c))))
  (:documentation "A function name that cannot be mocked: a macro, a
special operator, a COMMON-LISP function, or a plain function given to
WITH-MOCKED-METHODS."))

(define-condition mock-undefined-function (mock-error)
  ()
  (:report (lambda (c s)
             (format s "Cannot mock ~S: it is not defined (use :create t)"
                     (mock-error-name c))))
  (:documentation "The function to mock is not defined. Restart
CREATE-FUNCTION defines it for the extent of the form; it is unbound
again afterwards."))

(define-condition mock-inline-warning (warning)
  ((name :initarg :name :reader mock-error-name)
   (reason :initarg :reason :reader mock-inline-warning-reason))
  (:report (lambda (c s)
             (format s "Mocking ~S: ~A, so callers may not see the mock. ~
Calls that see it: a NOTINLINE call, FUNCALL of the symbol held in a ~
variable, (FUNCALL (FDEFINITION '~S) ...)."
                     (mock-error-name c) (mock-inline-warning-reason c)
                     (mock-error-name c))))
  (:documentation "The function may be compiled into its callers
(declaimed inline, a compiler macro, an SBCL source transform such as a
DEFSTRUCT accessor). Such callers keep the original, also code compiled
while the mock is in place: on SBCL an inline function is still inlined,
and (FUNCALL 'ACCESSOR X) with a constant symbol compiles to a direct,
transformed call. Calls that see the mock: one declared NOTINLINE,
FUNCALL / APPLY of the symbol held in a variable, and (FDEFINITION
'NAME)."))

;;; Mock objects

(defstruct (mock-call (:constructor make-mock-call (args thread)))
  "One recorded call: its arguments, the values it returned (NIL until
it returns), whether it returned normally, and the calling thread."
  (args nil :read-only t)
  (values nil)
  (returned-p nil)
  (thread nil :read-only t))

(defclass mock ()
  ((name :initarg :name :initform nil :reader mock-name)
   (behaviour :initarg :behaviour :initform nil :reader mock-behaviour)
   (lock :initform (stack-concurrency:make-lock :name "rove/mock") :reader mock-lock)
   (calls :initform '() :accessor %mock-calls)
   (count :initform 0 :accessor %mock-count)
   (function :initform nil :accessor %mock-function))
  (:documentation "Records calls. Made by MAKE-MOCK, WITH-MOCKED-FUNCTIONS
and WITH-MOCKED-METHODS (:as var)."))

(defmethod print-object ((m mock) stream)
  (print-unreadable-object (m stream :type t :identity t)
    (format stream "~@[~S ~]~D call~:P" (mock-name m) (mock-call-count m))))

(defun %constant-behaviour (values)
  (lambda (&rest args)
    (declare (ignore args))
    (values-list values)))

(defun make-mock (&key name function (returns nil returns-p))
  "A standalone mock. Calling (MOCK-FUNCTION mock) records the call, then
applies FUNCTION to the arguments, or returns RETURNS, or NIL."
  (when (and function returns-p)
    (error "MAKE-MOCK: give :function or :returns, not both"))
  (make-instance 'mock
                 :name name
                 :behaviour (cond (function (coerce function 'function))
                                  (returns-p (%constant-behaviour (list returns))))))

(defun %record-call (mock args thunk)
  "Record a call to MOCK with ARGS, then return THUNK's values."
  (let ((call (make-mock-call args (bt2:current-thread))))
    (stack-concurrency:with-lock ((mock-lock mock))
      (push call (%mock-calls mock))
      (incf (%mock-count mock)))
    (let ((values (multiple-value-list (funcall thunk))))
      (setf (mock-call-values call) values
            (mock-call-returned-p call) t)
      (values-list values))))

(defun mock-function (mock)
  "The function that records calls to MOCK (the same object each time)."
  (or (%mock-function mock)
      (setf (%mock-function mock)
            (lambda (&rest args)
              (%record-call mock (copy-list args)
                            (lambda ()
                              (let ((b (mock-behaviour mock)))
                                (and b (apply b args)))))))))

;;; Inspection (unittest.mock names in the docstrings)

(defun mock-calls (mock)
  "Recorded calls, oldest first (a list of MOCK-CALL)."
  (stack-concurrency:with-lock ((mock-lock mock))
    (reverse (%mock-calls mock))))

(defun mock-call-count (mock)
  "Number of calls (call_count)."
  (stack-concurrency:with-lock ((mock-lock mock))
    (%mock-count mock)))

(defun mock-called-p (mock)
  "True when MOCK was called at least once (called)."
  (plusp (mock-call-count mock)))

(defun mock-call-args-list (mock)
  "Argument lists of every call, oldest first (call_args_list)."
  (mapcar #'mock-call-args (mock-calls mock)))

(defun mock-last-call-args (mock)
  "Argument list of the latest call, or NIL (call_args)."
  (stack-concurrency:with-lock ((mock-lock mock))
    (let ((last (first (%mock-calls mock))))
      (and last (mock-call-args last)))))

(defun mock-called-with-p (mock &rest args)
  "True when the latest call had ARGS (EQUAL); assert_called_with."
  (stack-concurrency:with-lock ((mock-lock mock))
    (let ((last (first (%mock-calls mock))))
      (and last (equal args (mock-call-args last))))))

(defun mock-called-once-with-p (mock &rest args)
  "True when MOCK was called exactly once, with ARGS; assert_called_once_with."
  (stack-concurrency:with-lock ((mock-lock mock))
    (and (= 1 (%mock-count mock))
         (equal args (mock-call-args (first (%mock-calls mock)))))))

(defun mock-any-call-p (mock &rest args)
  "True when any call had ARGS (EQUAL); assert_any_call."
  (stack-concurrency:with-lock ((mock-lock mock))
    (and (member args (%mock-calls mock) :key #'mock-call-args :test #'equal)
         t)))

(defun mock-reset (mock)
  "Forget the recorded calls (reset_mock). Returns MOCK."
  (stack-concurrency:with-lock ((mock-lock mock))
    (setf (%mock-calls mock) '()
          (%mock-count mock) 0))
  mock)

;;; Function mocks

(defun %function-symbol (name)
  (if (consp name) (second name) name))

(defun %check-mockable (name)
  (unless (or (symbolp name)
              (and (consp name) (eq (first name) 'setf)
                   (symbolp (second name)) (null (cddr name))))
    (error 'mock-error :name name :message "not a function name"))
  (when (and (symbolp name)
             (or (special-operator-p name) (macro-function name)))
    (error 'mock-error :name name :message "it is a macro or special operator"))
  (when (eq (symbol-package (%function-symbol name)) (find-package :cl))
    (error 'mock-error :name name
                       :message "functions in COMMON-LISP cannot be redefined")))

(defun %inline-reasons (name)
  (let ((reasons '()))
    (when (compiler-macro-function name)
      (push "it has a compiler macro" reasons))
    #+sbcl
    (let ((info (find-symbol "INFO" "SB-INT")))
      (when (and info (fboundp info))
        (let ((inlinep (ignore-errors (funcall info :function :inlinep name))))
          (when (and inlinep (string= (symbol-name inlinep) "INLINE"))
            (push "it is declaimed inline" reasons)))
        (when (ignore-errors (funcall info :function :source-transform name))
          (push "SBCL has a source transform for it (e.g. a DEFSTRUCT accessor)"
                reasons))))
    (nreverse reasons)))

(defun %prepare-function-mock (name create)
  "Check NAME and return its current definition, or NIL when it is
undefined and may be created."
  (%check-mockable name)
  (cond ((fboundp name)
         (let ((reasons (%inline-reasons name)))
           (when reasons
             (warn 'mock-inline-warning
                   :name name
                   :reason (format nil "~{~A~^, ~}" reasons))))
         (fdefinition name))
        (create nil)
        (t
         (restart-case (error 'mock-undefined-function :name name)
           (create-function ()
             :report "Define it for the extent of the form."
             nil)))))

(defun %restore-function (name original)
  (cond ((null original) (fmakunbound name))
        ((not (eq (fdefinition name) original))
         (setf (fdefinition name) original))))

(defun %parse-function-binding (binding)
  (destructuring-bind (name &rest rest) binding
    (let ((replacement nil) (replacement-p nil))
      (when (and rest (not (keywordp (first rest))))
        (setf replacement (pop rest) replacement-p t))
      (destructuring-bind (&key as (returns nil returns-p) wraps create) rest
        (when (< 1 (count t (list replacement-p returns-p (and wraps t))))
          (error "WITH-MOCKED-FUNCTIONS ~S: give one of a replacement, :returns or :wraps"
                 name))
        (values name as replacement replacement-p returns returns-p wraps create)))))

(defun %expand-function-binding (binding body)
  (multiple-value-bind (name as replacement replacement-p returns returns-p wraps create)
      (%parse-function-binding binding)
    (let ((original (gensym "ORIGINAL"))
          (mock (or as (gensym "MOCK"))))
      `(let* ((,original (%prepare-function-mock ',name ,create))
              (,mock (make-instance
                      'mock
                      :name ',name
                      :behaviour ,(cond (replacement-p `(coerce ,replacement 'function))
                                        (returns-p `(%constant-behaviour
                                                     (multiple-value-list ,returns)))
                                        (wraps original)))))
         (declare (ignorable ,mock))
         (unwind-protect
              (progn
                (setf (fdefinition ',name) (mock-function ,mock))
                ,@body)
           (%restore-function ',name ,original))))))

(defmacro with-mocked-functions (bindings &body body)
  "Replace global function definitions for the extent of BODY.

BINDING is (name [replacement] &key as returns wraps create):
  replacement  a function form; the mock applies it to the arguments
  :returns     a form evaluated once; its values are returned by every call
  :wraps t     call the original (a spy)
  (none)       the mock returns NIL
  :as var      bind VAR to the MOCK object in BODY
  :create t    allow an undefined NAME (unbound again afterwards)

The original definition comes back on any exit from BODY. The swap is
global: other threads see the mock while BODY runs, and their calls are
recorded. Callers that compiled the function in (inline, compiler macro,
SBCL source transform) keep the original, also ones compiled while BODY
runs; MOCK-INLINE-WARNING reports such names and the calls that do see
the mock (NOTINLINE, symbol in a variable, FDEFINITION)."
  (if (null bindings)
      `(progn ,@body)
      (%expand-function-binding
       (first bindings)
       (list `(with-mocked-functions ,(rest bindings) ,@body)))))

;;; Method mocks

(defun %find-same-method (methods new)
  (find-if (lambda (m)
             (and (equal (method-qualifiers m) (method-qualifiers new))
                  (equal (closer-mop:method-specializers m)
                         (closer-mop:method-specializers new))))
           methods))

(defun %add-mock-method (name make-method)
  "Call MAKE-METHOD (a DEFMETHOD) and return the new method, the method
it replaced (or NIL), and whether the generic function existed."
  (%check-mockable name)
  (let* ((existed (fboundp name))
         (gf (and existed (fdefinition name))))
    (when (and existed (not (typep gf 'generic-function)))
      (error 'mock-error :name name :message "it is not a generic function"))
    (let* ((before (and gf (copy-list (closer-mop:generic-function-methods gf))))
           (new (handler-bind ((style-warning #'muffle-warning))
                  (funcall make-method))))
      (values new (%find-same-method before new) existed))))

(defun %remove-mock-method (name new old existed)
  (when (and new (fboundp name))
    (let ((gf (fdefinition name)))
      (remove-method gf new)
      (when old (add-method gf old))))
  (unless existed
    (fmakunbound name)))

(defun %split-body (body)
  "Leading declarations (IGNORE turned into IGNORABLE, the mock reads
every argument) and the remaining forms."
  (let ((decls '()))
    (loop while (or (and (consp (first body)) (eq (first (first body)) 'declare))
                    (and (stringp (first body)) (rest body)))
          do (let ((form (pop body)))
               (when (consp form)
                 (push (cons 'declare
                             (mapcar (lambda (d)
                                       (if (and (consp d) (eq (first d) 'ignore))
                                           (cons 'ignorable (rest d))
                                           d))
                                     (rest form)))
                       decls))))
    (values (nreverse decls) body)))

(defun %method-lambda-list (lambda-list)
  "LAMBDA-LIST with &rest added before &key when missing, and the form
that lists the call's arguments."
  (let ((required '()) (optional '()) (rest nil) (state :required) (out '()))
    (dolist (item lambda-list)
      (cond ((member item lambda-list-keywords)
             (when (and (eq item '&key) (null rest))
               (setf rest (gensym "ARGS"))
               (push '&rest out)
               (push rest out))
             (setf state item)
             (push item out))
            (t
             (case state
               (:required (push (if (consp item) (first item) item) required))
               (&optional (push (if (consp item) (first item) item) optional))
               (&rest (setf rest item)))
             (push item out))))
    (values (nreverse out)
            (let ((fixed (append (reverse required) (reverse optional))))
              (if rest `(list* ,@fixed ,rest) `(list ,@fixed)))
            rest)))

(defun %parse-method-binding (binding)
  (destructuring-bind (spec &rest more) binding
    (multiple-value-bind (name as)
        (if (and (consp spec) (not (eq (first spec) 'setf)))
            (destructuring-bind (name &key as) spec (values name as))
            (values spec nil))
      (let ((qualifiers (loop while (and more (not (listp (first more))))
                              collect (pop more))))
        (destructuring-bind (lambda-list &rest body) more
          (values name as qualifiers lambda-list body))))))

(defun %expand-method-binding (binding body)
  (multiple-value-bind (name as qualifiers lambda-list method-body)
      (%parse-method-binding binding)
    (multiple-value-bind (lambda-list args-form rest) (%method-lambda-list lambda-list)
      (multiple-value-bind (decls forms) (%split-body method-body)
        (let ((mock (or as (gensym "MOCK")))
              (new (gensym "NEW")) (old (gensym "OLD")) (existed (gensym "EXISTED")))
          `(let ((,mock (make-instance 'mock :name ',name))
                 (,new nil) (,old nil) (,existed t))
             (declare (ignorable ,mock))
             (unwind-protect
                  (progn
                    (multiple-value-setq (,new ,old ,existed)
                      (%add-mock-method
                       ',name
                       (lambda ()
                         (defmethod ,name ,@qualifiers ,lambda-list
                           ,@decls
                           ,@(when rest `((declare (ignorable ,rest))))
                           (%record-call ,mock ,args-form
                                         (lambda () ,@forms))))))
                    ,@body)
               (%remove-mock-method ',name ,new ,old ,existed))))))))

(defmacro with-mocked-methods (bindings &body body)
  "Add methods to generic functions for the extent of BODY.

BINDING is like a DEFMETHOD without the operator:
  (name {qualifier}* specialized-lambda-list &body method-body)
NAME may be (name :as var) to bind VAR to the MOCK that records calls.

A method with the same qualifiers and specializers is replaced and put
back on exit; a new method is removed. CALL-NEXT-METHOD works. A generic
function that did not exist is created and unbound again afterwards.
With &key the mock records the keyword arguments too; &optional
arguments are recorded with their defaults filled in."
  (if (null bindings)
      `(progn ,@body)
      (%expand-method-binding
       (first bindings)
       (list `(with-mocked-methods ,(rest bindings) ,@body)))))
