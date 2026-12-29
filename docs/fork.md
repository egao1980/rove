# egao1980 fork additions

This fork tracks [fukamachi/rove](https://github.com/fukamachi/rove) `master`
and adds what is below. Everything else, hooks included, is upstream Rove:
see [Test hooks](hooks.md) and [Lisp API](api.md).

Dependencies on top of upstream: none for `rove`; `closer-mop` and
`bordeaux-threads` for the opt-in `rove/mock`.

## Fixtures

The fork's built-in fixtures (`deffixture`, `with-fixture`, `with-fixtures`)
are gone. Upstream closed them (fukamachi/rove#79) in favour of the hooks:
`suite-around`, `each-around`, `each-setup`, `each-teardown`, `system-around`,
`system-setup`, `system-teardown` ([Test hooks](hooks.md)). Named fixtures
with a value and a teardown are in the separate system
[`rove-fixtures`](https://github.com/egao1980/rove-fixtures), built on those hooks.

## deftest-parametrize (name bindings &body body)

One `deftest` per parameter row.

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

## Left/right diffs and JUnit XML

Both are upstream now (fukamachi/rove#78): see [Lisp API](api.md). The fork
differs in one place: characters XML 1.0 forbids are written as visible
escapes in JUnit names, messages and failure text (an ESC character appears
as `\u001B`; upstream drops them), and tabs and line breaks in attributes
survive XML parsing.

## Property tests (rove/property)

Opt-in system: depend on `"rove/property"` and use package `rove/property`.

```common-lisp
(deftest reverse-twice
  (for-all ((l (gen-list (gen-integer))))
    :examples 200
    (equal l (reverse (reverse l)))))

(defproperty below-1000 ((x (gen-integer)))
  (< x 1000))   ; fails; shrinks to X = 1000, prints the seed
```

Generators: `gen-integer` `gen-float` `gen-boolean` `gen-character`
`gen-string` `gen-list` `gen-alist` `gen-instance` `gen-constant`
`gen-element`. Combinators: `gen-map` `gen-bind` `gen-such-that`
(`gen-filter`) `gen-one-of` `gen-tuple` `gen-frequency`. Settings:
`*property-seed*` `*property-examples*` `*property-deadline*`
`*property-max-shrinks*`, or `:seed` `:examples` `:deadline` `:max-shrinks`
before the body. `check-property` returns a `property-result`.

## Mocks (rove/mock)

Opt-in system: depend on `"rove/mock"` and use package `rove/mock`.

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
- Threads: the swap is global. Every thread sees the mock while the form runs, and calls from all threads are recorded under a lock, with the calling thread (`bt2:current-thread`). Do not mock the same name from two threads at once.
- Compiled-in calls can keep the original function, even in code compiled while the mock is active. A compiler can turn `(funcall 'name x)` into a direct call. To reach the replacement, declare the call `notinline`, pass the symbol at runtime to `funcall` or `apply`, or use `(funcall (fdefinition 'name) x)`.
- `mock-inline-warning` checks for a compiler macro on every implementation. On SBCL it also checks for an `inline` declaration and source transforms such as `defstruct` accessors. A missing warning does not guarantee that the caller will use the mock.
- On SBCL, code compiled in the same file as the `defun` may trust the function's derived return type. Keep mocked functions and their callers in different files, or return values of the same type. On ECL, a call to a function defined in the same file is a direct call. Declare the function `notinline` to mock it there.
- Errors: `mock-error` for macros, special operators, `COMMON-LISP` functions and plain functions given to `with-mocked-methods`; `mock-undefined-function` (restart `create-function`, or `:create t`) for an undefined name.

## Smaller changes

- `with-local-envs` (and `run :env`): a name that was unset before is unset
  again afterwards. They change the environment through
  `rove:*environment-setter*`, a function of a name and a string, or `NIL` to
  unset. The default uses what the Lisp offers (SBCL, CCL, ECL, LispWorks,
  Miser). On a Lisp that offers nothing (ABCL) the default signals
  `rove:environment-setter-missing`; set `rove:*environment-setter*` to a
  function that can do it.
- `rove:run` called from an ASDF `test-op` perform does not load the already
  loaded system again (no nested `OPERATE`, no recursive-operate warning).
- Rove scans package-inferred systems whose `:depends-on` uses
  `(:version ...)` or `(:feature ...)` entries.
- Windows launcher `bin/rove.cmd` (fork-only): the same CLI as `bin/rove`,
  through `scripts/run.lisp`. Needs `sbcl` on `PATH` and rove's dependencies
  on the ASDF registry (`cl-repo run -- bin\rove.cmd ...`).

## Lisps

CI runs the suite on SBCL, ECL, CCL and ABCL (Linux). Fork fixes for them:

- ECL: worker thread bindings no longer `eval` `(funcall '#<function>)`,
  which ECL rejects; CLI file targets match by namestring (ECL's
  `*load-pathname*` has version `:newest`).
- CCL: the run log is opened `:sharing :lock`, so test threads can write to
  it under `:style :jsonl`; captured values print with `write-to-string`
  (CCL's `format ~W` loops on a circular list).
- Source locations (`file:line`, GitHub annotation `file=`) stay SBCL-only.
  Tests that need them, compiled backtrace frames (ECL) or ASDF sessions
  (ECL's ASDF 3.1) are skipped or adjusted there.
