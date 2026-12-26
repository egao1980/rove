(defpackage #:rove/tests/fork
  (:use #:cl #:rove)
  (:import-from #:rove/reporter/junit
                #:write-junit-report)
  (:export #:environment-changeable-p))
(in-package #:rove/tests/fork)

;;; What the egao1980 fork keeps on top of upstream Rove.

;;; Not every Lisp has a setter of its own (ABCL has none).
(defun environment-changeable-p ()
  (handler-case (progn (with-local-envs '(("ROVE_SETTER_PROBE" . "x")) t))
    (environment-setter-missing () nil)))

(deftest local-env-restores-absence-and-duplicates
  (if (environment-changeable-p)
      (let* ((key "ROVE_LOCAL_ENV_RESTORE_TEST")
             (original (uiop:getenv key)))
        (unwind-protect
             (progn
               (funcall *environment-setter* key nil)
               (catch 'done
                 (with-local-envs (list (cons key "first") (cons key "second"))
                   (ok (equal "second" (uiop:getenv key)))
                   (throw 'done t)))
               (ok (null (uiop:getenv key)))
               (funcall *environment-setter* key "prior")
               (with-local-envs (list (cons key "temporary"))
                 (ok (equal "temporary" (uiop:getenv key))))
               (ok (equal "prior" (uiop:getenv key))))
          (funcall *environment-setter* key original)))
      (skip "this Lisp cannot set environment variables")))

(deftest environment-setter-is-a-hook
  (let ((calls '()))
    (let ((*environment-setter* (lambda (name value) (push (list name value) calls))))
      (with-local-envs '(("ROVE_SETTER_HOOK_TEST" . "x")) nil))
    (ok (equal '(("ROVE_SETTER_HOOK_TEST" "x") ("ROVE_SETTER_HOOK_TEST" nil))
               (reverse calls)))))

(deftest missing-environment-setter-names-the-hook
  (let ((message (princ-to-string (make-condition 'environment-setter-missing :name "X"))))
    (ok (search "cannot set environment variables" message))
    (ok (search "ROVE:*ENVIRONMENT-SETTER*" message)))
  #+abcl
  (let ((*environment-setter* #'rove/misc/env::change-environment-variable))
    (ok (signals (with-local-envs '(("ROVE_SETTER_HOOK_TEST" . "x")) nil)
                 'environment-setter-missing))))

(defun junit-xml (tests &rest args)
  (with-output-to-string (s)
    (apply #'write-junit-report s tests args)))

;;; XML 1.0 stays valid and parsed whitespace is kept.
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
