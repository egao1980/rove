(in-package #:cl-user)
(defpackage #:rove/core/suite
  (:use #:cl
        #:rove/core/assertion
        #:rove/core/result
        #:rove/core/test
        #:rove/core/stats)
  (:import-from #:rove/core/suite/package
                #:get-test
                #:remove-test
                #:system-suites
                #:suite-name
                #:run-suite-tests
                #:package-suite
                #:all-suites
                #:find-suite
                #:*before-test-hooks*
                #:*after-test-hooks*
                #:*shard*
                #:*shard-count*)
  (:import-from #:rove/core/fixture
                #:clear-fixture-caches)
  (:import-from #:rove/core/marks
                #:*mark-expr*)
  (:import-from #:rove/core/suite/file
                #:system-packages)
  (:export #:run-suite-tests
           #:run-system
           #:run-test-functions
           #:all-suites
           #:find-suite
           #:*last-suite-report*
           #:*rove-standard-output*
           #:*rove-error-output*
           #:*before-test-hooks*
           #:*after-test-hooks*
           #:*shard*
           #:*shard-count*
           #:get-test
           #:remove-test))
(in-package #:rove/core/suite)

(defvar *last-suite-report* nil)

(defparameter *rove-standard-output* nil)
(defparameter *rove-error-output* nil)

;; RUN-SYSTEM is often called from an ASDF TEST-OP perform:
;;   :perform (test-op (o c) (symbol-call :rove :run c))
;; TEST-OP already did LOAD-OP on the system, and loading it again from
;; inside the perform nests an OPERATE, which makes ASDF warn
;; "Deprecated recursive use of (OPERATE ...)". So skip the load there.
;; A direct (REPL) call still loads, which also picks up edited files.

(defun inside-asdf-action-p ()
  "True while ASDF is performing an action, i.e. a nested OPERATE here
would signal ASDF's RECURSIVE-OPERATE warning. Looked up by name so
an ASDF older than 3.3 (no sessions) simply answers NIL."
  (let ((session-var (find-symbol "*ASDF-SESSION*" :asdf))
        (actions-fn (find-symbol "VISITING-ACTION-LIST" :asdf)))
    (and session-var actions-fn
         (boundp session-var)
         (let ((session (symbol-value session-var)))
           (and session
                (fboundp actions-fn)
                (not (null (funcall actions-fn session))))))))

(defun system-load-needed-p (system)
  "Whether RUN-SYSTEM should load SYSTEM before running its suites:
always, unless we are inside an ASDF action and SYSTEM is already loaded."
  (not (and (inside-asdf-action-p)
            (asdf:component-loaded-p system))))

(defgeneric run-system (system)
  (:method ((system symbol))
    (run-system (asdf:find-system system)))
  (:method ((system string))
    (run-system (asdf:find-system system)))
  (:method ((system asdf:system))
    (when (system-load-needed-p system)
      #+quicklisp (ql:quickload (asdf:component-name system) :silent t)
      #-quicklisp (asdf:load-system (asdf:component-name system)))

    (system-tests-begin *stats* system)
    (with-context (context :name (asdf:component-name system))
      (typecase system
        (asdf:package-inferred-system
          (let* ((package-name (string-upcase (asdf:component-name system)))
                 (package (find-package package-name)))
            (unless package
              (setf package (find-package package-name)))
            ;; Loading dependencies beforehand
            (let ((pkgs (system-packages system)))
              (dolist (package pkgs)
                (let ((suite (package-suite package)))
                  (when suite
                    (run-suite-tests suite)))))

            (when package
              (let ((suite (package-suite package)))
                (when suite
                  (run-suite-tests suite))))))
        (otherwise
          (dolist (suite (system-suites system))
            (run-suite-tests suite)))))
    (system-tests-finish *stats* system)))

(defun call-with-suite (function)
  (let ((*stats* (or *stats*
                     (make-instance 'stats)))
        (*standard-output* (or *rove-standard-output*
                               *standard-output*))
        (*error-output* (or *rove-error-output*
                            *error-output*)))
    (clear-fixture-caches :suite t :session t)
    (initialize *stats*)

    (handler-case
        (funcall function)
      (quit-early ()
        (format *error-output* "~&Failed test, with the abort option enabled. ~%")))

    (summarize *stats*)

    (setf *last-suite-report* (stats-results *stats*))
    (values (passedp *stats*)
            (stats-results *stats*))))

(defun run-system-tests (system-designators)
  (let ((system-designators (if (listp system-designators)
                                system-designators
                                (list system-designators))))
    (call-with-suite
     (lambda ()
       (dolist (system system-designators)
         (run-system system))))))

(defun run-test-functions (test-functions)
  (call-with-suite
   (lambda ()
     (dolist (test test-functions)
       (funcall test)))))
