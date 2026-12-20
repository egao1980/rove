(defpackage #:rove/tests/nested-operate
  (:use #:cl #:rove)
  (:import-from #:rove/core/suite
                #:inside-asdf-action-p
                #:system-load-needed-p))
(in-package #:rove/tests/nested-operate)

;;; ROVE:RUN inside an ASDF TEST-OP perform must not nest an OPERATE
;;; (ASDF warns "Deprecated recursive use of (OPERATE ...)"), while a
;;; direct call still loads the system.

(defvar *recording* nil
  "Bound to T while the tests below count LOAD-OP operations.")
(defvar *loaded* '()
  "Names of systems that got a LOAD-OP OPERATE while *RECORDING*.")

(defmethod asdf:operate :before ((operation asdf:load-op) (component asdf:system)
                                 &key &allow-other-keys)
  (when *recording*
    (push (asdf:component-name component) *loaded*)))

(defvar *in-perform* nil
  "What the fixture's TEST-OP perform saw: a plist.")

(defparameter +fixture+ "rove-nested-operate-fixture")

(defun fixture-perform (system)
  (setf *in-perform*
        (list :inside (inside-asdf-action-p)
              :load-needed (system-load-needed-p system)
              :passed (run system :style :none))))

;; An empty system whose test-op perform uses the canonical consumer
;; wiring: (rove:run c).
;; Registered in memory, without a source file, so ASDF never reloads it.
(defclass fixture-system (asdf:system) ())

(defmethod asdf:perform ((o asdf:test-op) (c fixture-system))
  (fixture-perform c))

(uiop:symbol-call :asdf :register-system (make-instance 'fixture-system :name +fixture+))

(defun recursive-operate-type ()
  (find-symbol "RECURSIVE-OPERATE" :asdf))

(defmacro with-fresh-session (&body body)
  "Run BODY as a toplevel call: no enclosing ASDF session, even when this
suite itself runs from a TEST-OP perform."
  (let ((var (find-symbol "*ASDF-SESSION*" :asdf)))
    (if var
        `(let ((,var nil)) ,@body)
        `(progn ,@body))))

(defun call-counting (thunk)
  "Call THUNK. Return the number of RECURSIVE-OPERATE warnings and the
names of systems loaded meanwhile."
  (let ((warnings 0)
        (type (recursive-operate-type))
        (*loaded* '())
        (*recording* t))
    (handler-bind ((warning (lambda (w)
                              (when (and type (typep w type))
                                (incf warnings)
                                (muffle-warning w)))))
      (funcall thunk))
    (values warnings *loaded*)))

(deftest run-inside-test-op-skips-load
  (setf *in-perform* nil)
  (if (null (find-symbol "*ASDF-SESSION*" :asdf)) (skip "ASDF before 3.3 (ECL's 3.1) has no sessions and no recursive-operate warning")
      (multiple-value-bind (warnings loaded)
          (call-counting (lambda ()
                           (with-fresh-session
                             (asdf:test-system +fixture+))))
        (ok (getf *in-perform* :inside) "perform runs inside an ASDF action")
        (ng (getf *in-perform* :load-needed) "loaded system is not loaded again")
        (ok (getf *in-perform* :passed) "rove:run still runs and passes")
        (ok (= 0 warnings) "no recursive-operate warning")
        ;; TEST-OP loads the fixture as a plan step; rove:run must not add an
        ;; OPERATE of its own.
        (ng (member +fixture+ loaded :test #'string=)
            "no nested load-system on the fixture"))))

(deftest run-direct-call-loads
  (with-fresh-session
    (asdf:load-system +fixture+)
    (ng (inside-asdf-action-p) "a toplevel call is not inside an action")
    (ok (system-load-needed-p (asdf:find-system +fixture+)))
    (multiple-value-bind (warnings loaded)
        (call-counting (lambda () (run +fixture+ :style :none)))
      (ok (= 0 warnings))
      (ok (member +fixture+ loaded :test #'string=)
          "a direct rove:run still calls load-system"))))
