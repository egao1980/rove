(defsystem "rove"
  :class :package-inferred-system
  :version "0.13.6"
  :author "Eitaro Fukamachi"
  :license "BSD 3-Clause"
  :depends-on ((:version "process-protocol" "0.5.0") "rove/main" "dissect"
               ;; Never loaded ((:or) is false); puts rove/mock's dependency
               ;; in the OCI package metadata (egao1980/cl-repository#164).
               ;; Plain name inside: qlot cannot read (:feature X (:version ...))
               ;; and drops every rove dependency (cl-repository#345).
               (:feature (:or) "closer-mop")
               (:feature (:or) "concurrency-protocol"))
  :description "Yet another testing framework intended to be a successor of Prove"
  :in-order-to ((test-op (test-op "rove/tests"))))

(defsystem "rove/tests"
  :class :package-inferred-system
  :depends-on ("rove"
               "rove/tests/main"
               "rove/tests/parametrize"
               "rove/tests/gaps"
               "rove/tests/nested-operate"
               "rove/tests/property"
               "rove/tests/mock")
  :perform (test-op (o c) (symbol-call :rove/tests/main :run-all-tests)))
