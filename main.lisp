(uiop:define-package #:rove
  (:nicknames #:rove/main)
  (:import-from #:process-protocol)
  (:use #:cl)
  (:use-reexport #:rove/core/assertion)
  (:use-reexport #:rove/core/test)
  (:use-reexport #:rove/core/parametrize)
  (:use-reexport #:rove/core/suite)
  (:use-reexport #:rove/core/result)
  (:use-reexport #:rove/core/marks)
  (:use-reexport #:rove/core/fixture)
  (:use-reexport #:rove/reporter)
  (:import-from #:rove/core/suite
                #:run-system-tests
                #:*shard*
                #:*shard-count*)
  (:import-from #:rove/core/marks
                #:*mark-expr*)
  (:import-from #:rove/reporter/junit
                #:*junit-output-file*)
  (:import-from #:rove/core/stats
                #:plan)
  (:import-from #:rove/misc/color
                #:*enable-colors*)
  (:import-from #:rove/reporter/spec
                #:spec-reporter)
  (:import-from #:rove/reporter/dot)
  (:import-from #:rove/reporter/none)
  (:import-from #:uiop)
  (:import-from #:cl-ppcre)
  (:export #:run
           #:run*
           #:run-test
           #:run-tests
           #:run-suite
           #:with-local-envs
           #:*default-reporter*
           #:*default-env*

           #:plan
           #:*enable-colors*
           #:*junit-output-file*))
(in-package #:rove/main)

(defvar *default-env* '())
(defvar *default-reporter*
  (or (let ((default-reporter-symbol (intern (string :*rove-default-reporter*) :cl-user)))
        (and (boundp default-reporter-symbol)
             (symbol-value default-reporter-symbol)))
      :spec))

(defmacro with-local-envs (env &body body)
  "Bind environment entries in order and restore them, including absent names."
  (let ((saved (gensym "SAVED"))
        (pair (gensym "PAIR"))
        (name (gensym "NAME")))
    `(let ((,saved nil))
       (unwind-protect
            (progn
              (dolist (,pair ,env)
                (let* ((,name (car ,pair))
                       (old (process-protocol:environment-variable ,name)))
                  (setf (process-protocol:environment-variable ,name) (cdr ,pair))
                  (push (cons ,name old) ,saved)))
              ,@body)
         (dolist (,pair ,saved)
           (setf (process-protocol:environment-variable (car ,pair)) (cdr ,pair)))))))

(defgeneric run-test (test-name &key style)
  (:documentation "Run a single test function."))

(defgeneric run (target &key style env marks shard shards junit-file)
  (:documentation "Run a test package."))

(defun ensure-test (test-name)
  (let ((test (get-test test-name)))
    (unless test
      (error "No test found for ~S" test-name))
    test))

(defmethod run-test (test-name &key (style :spec))
  (let ((test (ensure-test test-name)))
    (with-reporter style
      (let ((result (testing nil
                      (funcall test))))
        (values (passedp rove/core/stats:*stats*)
                result)))))

(defmethod run-tests (test-names &key (style :spec))
  (let ((tests (mapcar #'ensure-test test-names)))
    (with-reporter style
      (run-test-functions tests))))

(defgeneric run-suite (suite &key style)
  (:method (suite &key (style :spec))
    (with-reporter style
      (run-suite-tests suite))))

(defmethod run (target &key (style *default-reporter*) (env *default-env*)
                            marks shard shards junit-file)
  (let ((*mark-expr* marks)
        (*shard* shard)
        (*shard-count* shards)
        (*junit-output-file* junit-file))
    (with-local-envs env
      (with-reporter style
        (run-system-tests target)))))

(defun compile-wild-card (pattern)
  (check-type pattern string)
  (let* ((regex-string
           (format nil "^~{~A~}$"
                   (mapcar (lambda (part)
                             (if (string= "*" part)
                                 ".*"
                                 (ppcre:quote-meta-chars part)))
                           (ppcre:split "(\\*)" pattern :with-registers-p t))))
         (re (ppcre:create-scanner regex-string)))
    (lambda (value)
      (check-type value string)
      (and (ppcre:scan re value)
           t))))

(defun run* (target-pattern &rest args &key style env marks shard shards junit-file)
  (declare (ignore style env marks shard shards junit-file))
  (let ((target-pattern (etypecase target-pattern
                          (string target-pattern)
                          (symbol (let ((*print-case* :downcase))
                                    (princ-to-string target-pattern))))))
    (let* ((pattern-main-part (first (ppcre:split "\\*" target-pattern :limit 2)))
           (pattern-/-pos (position #\/ pattern-main-part :from-end t)))
      (or (asdf:find-system pattern-main-part nil)
          (asdf:find-system (subseq target-pattern 0 pattern-/-pos) nil)))
    (let* ((matcher (compile-wild-card target-pattern))
           (system-names
             (remove-if-not matcher (asdf:registered-systems))))
      (when system-names
        (apply #'run system-names args)))))

;; Enable the default reporter
(use-reporter *default-reporter*)
