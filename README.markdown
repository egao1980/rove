# Rove

[![Quicklisp dist](http://quickdocs.org/badge/rove.svg)](http://quickdocs.org/rove/)

Rove is a unit testing framework for Common Lisp applications. This is intended to be a successor of [Prove](https://github.com/fukamachi/prove).

## Warning

This software is still BETA quality. The APIs will be likely to change.

## Differences from Prove

* Supports ASDF package-inferred-system
* Fewer dependencies (Only depends on Trivial-Gray-Streams and UIOP)
* Reports details of failure tests
* Thread-support
* Allows setup/teardown and before/after hooks

[Slides at Kansai Lisp #3](https://www.slideshare.net/fukamachi/rove-testing-is-a-pity-in-common-lisp)

## Usage

```common-lisp
(defpackage jsonrpc/tests/request
  (:use :cl
        :rove
        :jsonrpc/request))
(in-package :jsonrpc/tests/request)

(deftest parse-message-test
  (testing "invalid message"
    (ok (signals (parse-message "xxx") 'jsonrpc-parse-error)
        "Parse error")))
```

```
$ rove tests/request.lisp
$ rove -r spec tests/request.lisp
```

## Installation

```common-lisp
(ql:quickload :rove)
```

Optionally, install the binary with [Roswell](https://github.com/roswell/roswell/wiki):

```
$ ros install rove
```

## API Reference

### ok (form &optional description)

```common-lisp
(ok (= a 10))
;-> ✓ Expect (= A 10) to be true.

(ok (= a 0))
;-> × 0) Expect (= A 0) to be true.
```

### ng (form &optional description)

```common-lisp
(ng (= a 10))
;-> × 0) Expect (= A 10) to be false.

(ng (= a 0))
;-> ✓ Expect (= A 0) to be false.
```

### signals (form &optional condition)

```common-lisp
(ok (signals (raise-error-form)))
```

### outputs (form content &optional stream)

```common-lisp
(ok (outputs (write-string "a") "a"))
;-> ✓ Expect (OUTPUTS (WRITE-STRING a) a) to be true.
```

### expands (form expanded-form &optional env)

```common-lisp
(defmacro defun-addn (n)
  (let ((m (gensym "m")))
    `(defun ,(intern (format nil "ADD~A" n)) (,m)
       (+ ,m ,n))))

(ok (expands '(defun-addn 10)
             `(defun add10 (#:m)
                (+ #:m 10))))
```

### pass (description)

```common-lisp
(pass "Okay. It's passed")
;-> ✓ Okay. It's passed
```

### fail (description)

```common-lisp
(fail "Oops. It's failed")
;-> × Oops. It's failed
```

### skip (description)

```common-lisp
(skip "Skipped for now.")
;-> - Skipped for now.
```

### deftest (name &body body)

```common-lisp
(deftest testing-length
  (ok (= (length #(1 2 3)) 3)))

;; Optional marks + per-test timeout (seconds):
(deftest (slow-query :marks (:slow :db) :timeout 5)
  (ok (query)))
```

### deftest-parametrize (name bindings &body body)

Define one `deftest` per parameter row. Useful when the same assertions should run against many input vectors.

```common-lisp
(deftest-parametrize add
    ((a b expected)
     (1 2 3)
     (0 0 0)
     (-1 1 0))
  (ok (= (+ a b) expected)))
;; registers ADD/0, ADD/1, ADD/2

(deftest-parametrize doubles
    ((n expected) :ids ("two" "four")
     (1 2)
     (2 4))
  (ok (= (* n 2) expected)))
;; registers DOUBLES/TWO, DOUBLES/FOUR

;; Table from a load-time form:
(defparameter *cases* '((1 2 3) (4 5 9)))
(deftest-parametrize add-dyn
    ((a b expected) :rows *cases*)
  (ok (= (+ a b) expected)))
```

`parametrize-test-name` builds the per-row symbol (`NAME/0` or `NAME/ID`).

### testing (description &body body)

```common-lisp
(deftest testing-length
  (testing "array"
    (ok (= (length #(1 2 3)) 3)))

  (testing "list"
    (ok (= (length (list 1 2 3)) 3))))
```

### failing (description &body body)

Expects all assertions within the body to fail. If any assertion passes, the test fails and reports which assertions unexpectedly passed. This is useful for testing code that is known to be broken or not yet implemented.

```common-lisp
(deftest incomplete-feature
  (failing "TODO: implement addition"
    (ok (= (add 1 2) 3))
    (ok (= (add 5 5) 10))))
;-> ✓ Expect (= (ADD 1 2) 3) to be true.
;-> ✓ Expect (= (ADD 5 5) 10) to be true.
;
; Summary shows:
; 0) INCOMPLETE-FEATURE
;      › TODO: implement addition
;    Expected to fail: Expect (= (ADD 1 2) 3) to be true.
```

### setup (&body body)

Evaluates before testing the package once. This would be useful for initialization of tests, like establishment to the DB or creating a temporary directory.

Use `(defhook :before ...)` instead for running before each test.

```common-lisp
(setup
  (ensure-directories-exist *tmp-directory*))
```

### teardown (&body body)

Evaluates after testing the package once. This is executed even when the test is interrupted with some reason. This would be useful for cleanup of tests, like disconnecting from DB or deleting a temporary directory.

Use `(defhook :after ...)` instead for running after each test.

```common-lisp
(teardown
  (uiop:delete-directory-tree *tmp-directory* validate t :if-does-not-exist :ignore))
```

### defhook (name mode &body body)

Evaluates before/after running a each test in the package.

```common-lisp
(defhook my-db-hook :before
  ...)
```

### deffixture / with-fixture

```common-lisp
(deffixture tmp-dir ()
  (let ((dir (ensure-directories-exist (uiop:temporary-directory))))
    (yield dir)
    (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))

(deftest writes-file
  (with-fixture (dir tmp-dir)
    (ok (probe-file dir))))
```

`:scope :test` (default) re-runs setup/teardown each `with-fixture`. `:suite` / `:session` cache the yielded value (teardown after `yield` is skipped — use `teardown` / `defhook`). `with-fixture` returns its body's values in every scope, on the first call and on cached calls.

`yield` is bound lexically inside `deffixture` bodies (as the symbol `YIELD` of the package the fixture is read in); `rove` does not export it, so packages using both `rove` and a library that exports `yield` (e.g. sxql) do not get a name conflict. `fixture-yield` is the exported equivalent.

### Property tests (rove/property)

Opt-in system: depend on `"rove/property"` and use package `rove/property`. Plain `rove` does not load it.

```common-lisp
(deftest reverse-twice
  (for-all ((l (gen-list (gen-integer))))
    :examples 200
    (equal l (reverse (reverse l)))))

(defproperty below-1000 ((x (gen-integer)))
  (< x 1000))   ; fails; shrinks to X = 1000, prints the seed
```

Generators: `gen-integer` `gen-float` `gen-boolean` `gen-character` `gen-string` `gen-list` `gen-alist` `gen-instance` `gen-constant` `gen-element`. Combinators: `gen-map` `gen-bind` `gen-such-that` (`gen-filter`) `gen-one-of` `gen-tuple` `gen-frequency`. Settings: `*property-seed*` `*property-examples*` `*property-deadline*` `*property-max-shrinks*`, or `:seed` `:examples` `:deadline` `:max-shrinks` before the body. `check-property` returns a `property-result` for programmatic use.

### Mocks (rove/mock)

Opt-in system: depend on `"rove/mock"` and use package `rove/mock`. Plain `rove` does not load it.

```common-lisp
(deftest crawl-uses-fetch
  (with-mocked-functions ((fetch-url :returns "<html/>" :as m))
    (crawl "https://example.com")
    (ok (mock-called-once-with-p m "https://example.com"))))

(deftest square-area-is-stubbed
  (with-mocked-methods (((area :as m) ((s square)) (declare (ignore s)) 100))
    (ok (= 100 (area (make-instance 'square))))
    (ok (= 1 (mock-call-count m)))))
```

- `with-mocked-functions ((name [replacement] &key as returns wraps create)*)`: `replacement` is a function the mock applies to the arguments; `:returns` is evaluated once and its values returned by every call; `:wraps t` calls the original (a spy); with none of them the mock returns NIL. `:as var` binds the `mock`.
- `with-mocked-methods ((name-or-(name :as var) {qualifier}* lambda-list . body)*)`: a `defmethod` for the extent of the body. A method with the same qualifiers and specializers is replaced and put back; `call-next-method` works; a generic function that did not exist is removed again.
- Inspect: `mock-calls` (`mock-call-args` `mock-call-values` `mock-call-returned-p` `mock-call-thread`), `mock-call-count`, `mock-called-p`, `mock-call-args-list`, `mock-last-call-args`, `mock-called-with-p`, `mock-called-once-with-p`, `mock-any-call-p`, `mock-reset`. Arguments compare with `equal`. `make-mock` + `mock-function` give a standalone recording callback.
- Restore: the original definition or method comes back on any exit (`unwind-protect`), errors and `throw` included. Nested mocks of the same name restore in order.
- Threads: the swap is global, as with `unittest.mock.patch`. Every thread sees the mock while the form runs, and calls from all threads are recorded (under a lock, with the calling thread). Do not mock the same name from two threads at once: each form puts back what it saw on entry.
- Compiled-in calls: a caller that inlined the function (`declaim inline`, a compiler macro, SBCL source transforms such as `defstruct` accessors) keeps the original. So does code compiled while the mock is in place: on SBCL an inline function is still inlined, and `(funcall 'accessor x)` with a constant symbol compiles to a direct, transformed call. The mock signals `mock-inline-warning` for such names. Calls that do see the mock: a call declared `notinline`, `funcall` / `apply` of the symbol held in a variable, and `(fdefinition 'name)`. A `#'name` captured before the form keeps the original too, like `from mod import f` with `patch`. On SBCL, code compiled in the same file as the `defun` may also trust the function's derived return type (CLHS 3.2.2.3): a mock that returns another type to such a caller can signal a `type-error`. Keep mocked functions and their callers in different files, or return values of the same type.
- Errors: `mock-error` for macros, special operators, `COMMON-LISP` functions and plain functions given to `with-mocked-methods`; `mock-undefined-function` (restart `create-function`, or `:create t`) for an undefined name.

Python `unittest.mock` names: `patch` → `with-mocked-functions` (`return_value` → `:returns`, `side_effect` function → replacement, `wraps` → `:wraps t`, `create=True` → `:create t`), `patch.object` on a class → `with-mocked-methods`, `call_count` → `mock-call-count`, `called` → `mock-called-p`, `call_args` / `call_args_list` → `mock-last-call-args` / `mock-call-args-list`, `assert_called_with` / `assert_called_once_with` / `assert_any_call` → `(ok (mock-called-with-p …))` / `mock-called-once-with-p` / `mock-any-call-p`, `reset_mock` → `mock-reset`. No auto-specced attribute mocks: Lisp mocks are functions.

### run (package &key style env marks shard shards junit-file)

```common-lisp
(run :myapp/tests)                              ; Defaults to spec-style output.
(run :myapp/tests :style :spec)                 ; Detailed test output.
(run :myapp/tests :style :dot)                  ; One-dot-per-test output.
(run :myapp/tests :style :none)                 ; Minimal test output with filenames only.
(run :myapp/tests :style :junit :junit-file #p"report.xml")
(run :myapp/tests :marks '(not :slow))          ; pytest -m
(run :myapp/tests :shard 0 :shards 4)           ; CI sharding
(run :myapp/tests :env '(("APP_ENV" . "test")))
```

The JUnit reporter renders characters forbidden by XML 1.0 as visible
Unicode escapes in names, messages and failure text. For example, an
ESC character appears as `\u001B`. Tabs and line breaks in attributes
survive XML parsing.

### run* (package-pattern &key style env)

Same as `run` except it takes a pattern for test package names.

```common-lisp
(run* "myapp/tests/*")
```

## Coverage report

Coverage report can be enabled by setting the environment variable COVERAGE other than an empty string.
This feature is an experimental and supported only for SBCL (The option is just ignored for other implementations).

```
$ COVERAGE=1 rove example.asd
```

## FAQ

### Q. How to run tests when loading files?

Add `(rove:run-suite *package*)` at the end of test files.

```common-lisp
(defpackage #:rove-example
  (:use #:cl
        #:rove))
(in-package #:rove-example)

(deftest example-test
  (ok (= 1 1)))

(run-suite *package*)
```

## Examples

* [fukamachi/sanitized-params](https://github.com/fukamachi/sanitized-params)
* [fukamachi/jsonrpc](https://github.com/fukamachi/jsonrpc) (package-inferred-system)

## Portability

Developed for SBCL and tested successfully with:

- ABCL 1.5.0 and 1.6.0-dev
- CLISP 2.49.92
- ClozureCL 1.11.5
- ECL 16.1.3

## Author

* Eitaro Fukamachi (e.arrows@gmail.com)

## Copyright

Copyright (c) 2017 Eitaro Fukamachi

## License

Licensed under the BSD 3-Clause License.
