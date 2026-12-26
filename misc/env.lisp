(in-package #:cl-user)
(defpackage #:rove/misc/env
  (:use #:cl)
  (:import-from #:uiop)
  (:export #:*environment-setter*
           #:environment-setter-missing
           #:set-environment-variable))
(in-package #:rove/misc/env)

;;; UIOP reads and sets environment variables, but it cannot unset one, and it
;;; cannot set one on every Lisp.

(define-condition environment-setter-missing (error)
  ((name :initarg :name :reader environment-setter-missing-name))
  (:report (lambda (condition stream)
             (format stream "Rove cannot change the environment variable ~A on ~A. ~
                             Load the system \"cl-stack-rove\", or set ~
                             ROVE:*ENVIRONMENT-SETTER* to a function that can."
                     (environment-setter-missing-name condition)
                     (lisp-implementation-type))))
  (:documentation "This Lisp has no way of its own to change its environment."))

(defun change-environment-variable (name value)
  "Set NAME to the string VALUE, or unset it when VALUE is NIL, with what this Lisp offers."
  #+sbcl
  (progn
    (require :sb-posix)
    (if value
        (uiop:symbol-call :sb-posix :setenv name value 1)
        (uiop:symbol-call :sb-posix :unsetenv name)))
  #+ccl (if value (ccl:setenv name value) (ccl:unsetenv name))
  #+ecl (ext:setenv name value)
  #+lispworks (hcl:setenv name value)
  #+miser (setf (miser-sys:getenv name) value)
  #-(or sbcl ccl ecl lispworks miser)
  (error 'environment-setter-missing :name name))

(defvar *environment-setter* #'change-environment-variable
  "Function of NAME and VALUE that changes the environment of this process: it
sets NAME to the string VALUE, or unsets it when VALUE is NIL.")

(defun set-environment-variable (name value)
  (funcall *environment-setter* name value))
