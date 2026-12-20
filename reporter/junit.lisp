(in-package #:cl-user)
(defpackage #:rove/reporter/junit
  (:use #:cl
        #:rove/reporter
        #:rove/core/stats
        #:rove/core/result)
  (:import-from #:rove/core/result
                #:test-kind
                #:test-plan)
  (:export #:junit-reporter
           #:write-junit-report
           #:write-junit-file))
(in-package #:rove/reporter/junit)

(defclass junit-reporter (reporter)
  ((output :initform (make-hash-table :test 'eq)
           :reader junit-output
           :documentation "DEFTEST result -> DIAG text written while it ran.")
   (pending-output :initform '()
                   :accessor junit-pending-output)
   (last-test :initform nil
              :accessor junit-last-test)))

(defmethod rove/reporter::print-message ((reporter junit-reporter) desc)
  ;; Kept for <system-out>; printing it would break the XML.
  (push (princ-to-string desc) (junit-pending-output reporter)))

(defun testcase-output (reporter test)
  (gethash test (junit-output reporter)))

(defun flush-output (reporter test)
  (when (junit-pending-output reporter)
    (setf (gethash test (junit-output reporter))
          (format nil "~@[~A~]~{~A~%~}"
                  (gethash test (junit-output reporter))
                  (reverse (junit-pending-output reporter))))
    (setf (junit-pending-output reporter) '())))

(defmethod record :after ((reporter junit-reporter) (object test))
  ;; Each DEFTEST is one <testcase>.
  (when (eq (test-kind object) :deftest)
    (flush-output reporter object)
    (setf (junit-last-test reporter) object)))

(defun xml-escape (object &key attribute)
  "OBJECT's text as XML 1.0 character data, or as an attribute value when
ATTRIBUTE. Characters XML 1.0 does not allow, even as references, are
written as \\uXXXX so nothing is lost."
  (with-output-to-string (out)
    (loop with text = (princ-to-string object)
          for i from 0 below (length text)
          for c = (char text i)
          for code = (char-code c)
          do (case c
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\& (write-string "&amp;" out))
               (#\" (write-string "&quot;" out))
               (#\' (write-string "&apos;" out))
               ;; Prevent XML whitespace and line-ending normalization.
               (#\Tab (if attribute (write-string "&#x9;" out) (write-char c out)))
               (#\Newline (if attribute (write-string "&#xA;" out) (write-char c out)))
               (#\Return (write-string "&#xD;" out))
               (t
                (cond
                  ((or (<= #x20 code #xd7ff) (<= #xe000 code #xfffd)
                       (<= #x10000 code #x10ffff))
                   (write-char c out))
                  ;; On UTF-16 Lisps a pair represents one legal character.
                  ((and (= char-code-limit #x10000)
                        (<= #xd800 code #xdbff)
                        (< (1+ i) (length text))
                        (<= #xdc00 (char-code (char text (1+ i))) #xdfff))
                   (write-string text out :start i :end (+ i 2))
                   (incf i))
                  (t (format out "\\u~4,'0X" code))))))))

(defun children (test)
  (test-results test))

(defun child-tests (test)
  (remove-if-not (lambda (object) (typep object 'test)) (children test)))

(defun leaf-assertions (test)
  "All assertions recorded under TEST, including those in nested TESTING blocks."
  (loop for object in (children test)
        if (typep object 'test)
          append (leaf-assertions object)
        else
          collect object))

(defun test-seconds (test)
  (/ (or (test-duration test) 0) 1000.0))

(defun test-classname (test default)
  (let ((name (test-name test)))
    (if (and (symbolp name) (symbol-package name))
        (string-downcase (package-name (symbol-package name)))
        default)))

(defun testcase-name (test)
  (let ((name (test-name test)))
    (or (test-description test)
        (if (symbolp name)
            (let ((*print-case* :downcase)) (princ-to-string name))
            name))))

(defun collect-testcases (objects classname)
  (let ((testcases nil)
        (failures-by-owner (make-hash-table :test 'equal)))
    (labels ((add-failure (assertion classname kind)
               (let* ((hook-system (assertion-hook-system assertion))
                      (owner (or hook-system classname))
                      (key (cons (if hook-system :system kind) owner))
                      (entry (or (gethash key failures-by-owner)
                                 (setf (gethash key failures-by-owner)
                                       (first (push (list owner) testcases))))))
                 (push assertion (cdr entry))))
             (walk (objects classname kind)
               (dolist (object objects)
                 (typecase object
                   (test
                    (case (test-kind object)
                      ((:system :suite)
                       (walk (children object) (test-name object) (test-kind object)))
                      (:deftest
                       (push (cons (test-classname object classname) object) testcases))
                      (otherwise
                       (push (cons classname object) testcases))))
                   (assertion
                    (when (typep object 'failed)
                      (add-failure object classname kind)))))))
      (walk objects classname nil))
    (maphash (lambda (key entry)
               (setf (cdr entry)
                     (make-instance 'failed-test
                                    :name (format nil "Assertions outside a deftest~@[ (~(~A~))~]"
                                                  (car key))
                                    :description nil
                                    :results (nreverse (cdr entry)))))
             failures-by-owner)
    (nreverse testcases)))

(defun group-by-classname (testcases)
  (let ((groups '()))
    (dolist (testcase testcases)
      (let ((group (assoc (car testcase) groups :test #'string=)))
        (if group
            (push (cdr testcase) (cdr group))
            (push (list (car testcase) (cdr testcase)) groups))))
    (mapcar (lambda (group) (cons (car group) (reverse (cdr group))))
            (nreverse groups))))

(defun plan-messages (test)
  "Plan mismatches in TEST and its nested TESTING blocks, worded as the spec reporter does."
  (let ((ran (length (children test))))
    (append (and (test-plan test)
                 (/= (test-plan test) ran)
                 (list (format nil "Looks like you planned ~D test~:*~P but ran ~A."
                               (test-plan test) ran)))
            (loop for child in (child-tests test)
                  append (plan-messages child)))))

(defun testcase-status (test)
  (let ((assertions (leaf-assertions test)))
    (cond
      ((or (typep test 'failed-test)
           (some (lambda (a) (typep a 'failed)) assertions))
       :failed)
      ((and assertions (every (lambda (a) (typep a 'pending)) assertions)) :skipped)
      (t :passed))))

(defun failure-text (test)
  (with-output-to-string (out)
    (dolist (assertion (leaf-assertions test))
      (when (typep assertion 'failed)
        (format out "~A~%" (assertion-description assertion))
        (when (assertion-reason assertion)
          (format out "~A~%" (assertion-reason assertion)))
        (when (assertion-diff assertion)
          (format out "~A~%" (assertion-diff assertion)))))
    (dolist (message (plan-messages test))
      (format out "~A~%" message))))

(defun failure-message (test)
  (let ((assertion (find-if (lambda (a) (typep a 'failed)) (leaf-assertions test))))
    (or (and assertion (assertion-description assertion))
        (first (plan-messages test))
        "")))

(defun write-testcase (stream classname test &optional output)
  (let ((status (testcase-status test)))
    (format stream "    <testcase classname=\"~A\" name=\"~A\" time=\"~,3F\""
            (xml-escape classname :attribute t)
            (xml-escape (testcase-name test) :attribute t)
            (test-seconds test))
    (if (and (eq status :passed) (null output))
        (format stream "/>~%")
        (progn
          (format stream ">~%")
          (ecase status
            (:passed)
            (:skipped
             (format stream "      <skipped/>~%"))
            (:failed
             (format stream "      <failure message=\"~A\">~A</failure>~%"
                     (xml-escape (failure-message test) :attribute t)
                     (xml-escape (failure-text test)))))
          (when output
            (format stream "      <system-out>~A</system-out>~%" (xml-escape output)))
          (format stream "    </testcase>~%")))))

(defun count-status (tests status)
  (count status tests :key #'testcase-status))

(defun write-junit-report (stream results &key (name "rove") output)
  "Write RESULTS, the second value of RUN, as JUnit XML.
OUTPUT, if given, is a function of a test that returns text for its
<system-out> or NIL."
  (let* ((testcases (collect-testcases (reverse results) name))
         (groups (group-by-classname testcases))
         (tests (mapcar #'cdr testcases)))
    (format stream "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
    (format stream "<testsuites name=\"~A\" tests=\"~D\" failures=\"~D\" skipped=\"~D\" time=\"~,3F\">~%"
            (xml-escape name :attribute t)
            (length tests)
            (count-status tests :failed)
            (count-status tests :skipped)
            (reduce #'+ tests :key #'test-seconds :initial-value 0.0))
    (loop for (classname . suite-tests) in groups
          do (format stream "  <testsuite name=\"~A\" tests=\"~D\" failures=\"~D\" skipped=\"~D\" time=\"~,3F\">~%"
                     (xml-escape classname :attribute t)
                     (length suite-tests)
                     (count-status suite-tests :failed)
                     (count-status suite-tests :skipped)
                     (reduce #'+ suite-tests :key #'test-seconds :initial-value 0.0))
             (dolist (test suite-tests)
               (write-testcase stream classname test (and output (funcall output test))))
             (format stream "  </testsuite>~%"))
    (format stream "</testsuites>~%")))

(defun write-junit-file (pathname results)
  "Write RESULTS, the second value of RUN, to PATHNAME as JUnit XML."
  (ensure-directories-exist pathname)
  (with-open-file (out pathname :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create)
    (write-junit-report out results))
  (values))

(defmethod summarize ((reporter junit-reporter))
  ;; DIAG after the last DEFTEST goes with that test.
  (when (junit-last-test reporter)
    (flush-output reporter (junit-last-test reporter)))
  (write-junit-report (reporter-stream reporter) (stats-results reporter)
                      :output (lambda (test) (testcase-output reporter test))))
