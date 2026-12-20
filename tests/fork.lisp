(defpackage #:rove/tests/fork
  (:use #:cl #:rove)
  (:import-from #:process-protocol)
  (:import-from #:rove/reporter/junit
                #:write-junit-report))
(in-package #:rove/tests/fork)

;;; What the egao1980 fork keeps on top of upstream Rove.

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

(defun junit-xml (tests &rest args)
  (with-output-to-string (s)
    (apply #'write-junit-report s tests args)))

;;; cl-stack#881: XML 1.0 stays valid and parsed whitespace is kept.
(deftest junit-xml-characters
  (let* ((label (format nil "a~Cb" (code-char 27)))
         (failure (make-instance 'rove/core/result:failed-assertion
                                 :desc label
                                 :diff (format nil "~C~C~C~C" (code-char 0)
                                               #\Tab #\Newline #\Return)))
         (test (make-instance 'rove/core/result:failed-test
                              :name label :description nil
                              :results (list failure)
                              :failed (list failure)))
         (xml (junit-xml (list test)
                         :name (format nil "λ<&>~C'~C~C~C~C"
                                       #\" #\Tab #\Newline #\Return
                                       (code-char 31)))))
    (ok (search "λ&lt;&amp;&gt;&quot;&apos;&#x9;&#xA;&#xD;\\u001F" xml))
    (ok (search "name=\"a\\u001Bb\"" xml))
    (ok (search "message=\"a\\u001Bb\"" xml))
    (ok (search (format nil "\\u0000~C~%&#xD;" #\Tab) xml))
    (ng (find (code-char 27) xml))
    (ng (find (code-char 0) xml))))

(deftest junit-xml-unicode
  (let* ((face (if (= char-code-limit #x10000)
                   (coerce (list (code-char #xd83d) (code-char #xde00)) 'string)
                   (string (code-char #x1f600))))
         ;; CCL has no characters for lone surrogates: CODE-CHAR gives NIL.
         (surrogates-p (and (code-char #xd800) (code-char #xdfff) t))
         (label (format nil "~A~:[~2*~;~C-~C~]~C~C" face surrogates-p
                        (code-char #xd800) (code-char #xdfff)
                        (code-char #xfffe) (code-char #xffff)))
         (test (make-instance 'rove/core/result:passed-test
                              :name label :description nil)))
    (ok (search (concatenate 'string face
                             (if surrogates-p "\\uD800-\\uDFFF" "")
                             "\\uFFFE\\uFFFF")
                (junit-xml (list test))))))

(deftest rove-exports-upstream-hooks
  (dolist (name '("SUITE-AROUND" "EACH-AROUND" "EACH-SETUP" "EACH-TEARDOWN"
                  "SYSTEM-AROUND" "SYSTEM-SETUP" "SYSTEM-TEARDOWN"
                  "DEFTEST-PARAMETRIZE"))
    (ok (eq :external (nth-value 1 (find-symbol name :rove))) name))
  (dolist (name '("DEFFIXTURE" "WITH-FIXTURE" "WITH-FIXTURES"))
    (ng (find-symbol name :rove) name)))
