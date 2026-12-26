(defsystem "rove"
  :class :package-inferred-system
  :version "0.16.3"
  :author "Eitaro Fukamachi"
  :license "BSD 3-Clause"
  :depends-on ("rove/main"
               ;; Non-SBCL only; listed so the OCI package metadata carries them
               ;; (package-inferred imports are not seen by the packager).
               (:feature (:not :sbcl) "dissect")
               (:feature (:not :sbcl) "bordeaux-threads")
               (:feature (:not :sbcl) "trivial-gray-streams")
               ;; Never loaded ((:or) is false); puts the dependencies of rove/mock
               ;; in the OCI package metadata (egao1980/cl-repository#164).
               ;; Plain name inside: qlot cannot read (:feature X (:version ...))
               ;; and drops every rove dependency (cl-repository#345).
               (:feature (:or) "closer-mop")
               (:feature (:or) "bordeaux-threads"))
  :description "Yet another testing framework intended to be a successor of Prove"
  :in-order-to ((test-op (test-op "rove/tests"))))

(defsystem "rove/misc/stream"
  :depends-on #-sbcl ("trivial-gray-streams") #+sbcl ()
  :components
  ((:file "misc/stream")))

(defsystem "rove/cli"
  :depends-on ("rove")
  :components
  ((:file "cli")))

(defsystem "rove/tests"
  :class :package-inferred-system
  :depends-on ("rove"
               "bordeaux-threads"
               "cl-ppcre"
               "trivial-gray-streams"
               "rove/tests/main"
               "rove/tests/marks"
               "rove/tests/no-suite-warning"
               "rove/tests/two-packages-in-file"
               "rove/tests/summary"
               "rove/tests/summary-deftest-names"
               "rove/tests/quiet-reporter"
               "rove/tests/print-case"
               "rove/tests/quiet-line-start"
               "rove/tests/cli-entry"
               "rove/tests/cli-help"
               "rove/tests/cli-json"
               "rove/tests/cli-select"
               "rove/tests/cli-target"
               "rove/tests/cli-target-lisp"
               "rove/tests/cli-target-multiple"
               "rove/tests/cli-bare-system-target"
               "rove/tests/cli-rerun"
               "rove/tests/cli-bail"
               "rove/tests/cli-randomize"
               "rove/tests/run-logic-in-core"
               "rove/tests/github-annotations"
               #+sbcl
               "rove/tests/backtrace"
               "rove/tests/agent-default-reporter"
               "rove/tests/rove-ros-exit-codes"
               "rove/tests/rove-command"
               "rove/tests/installer-fixes"
               "rove/tests/current-behavior"
               "rove/tests/run-test-hooks"
               "rove/tests/suite-around"
               "rove/tests/system-hooks"
               "rove/tests/cheaper-ok"
               "rove/tests/drop-cl-ppcre"
               "rove/tests/drop-dissect"
               "rove/tests/drop-bordeaux-threads"
               "rove/tests/stream-write-string"
               "rove/tests/model"
               "rove/tests/snapshot"
               "rove/tests/update-snapshots-in-test-op"
               "rove/tests/literal-expectations"
               "rove/tests/junit-outside"
               "rove/tests/report"
               "rove/tests/parametrize"
               "rove/tests/nested-operate"
               "rove/tests/property"
               "rove/tests/mock"
               "rove/tests/fork")
  :perform (test-op (o c) (symbol-call :rove/tests/main :run-all-tests)))
