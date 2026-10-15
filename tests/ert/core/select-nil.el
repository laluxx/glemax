;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.select-nil
:TEST-CONTEXT emacs.lisp.emacs-lisp.ert-select-tests
:TEST-PURPOSE Match ERT's empty selector semantics.
:TEST-ATOM nil-selector
:TEST-EXPECT A nil selector returns no tests even when the universe is nonempty.
:TEST-TIER compatibility
:TEST-CATEGORY ert.core

(ert-deftest ert-core-select-nil-is-empty ()
  (let ((universe (list (ert-get-test 'ert-core-select-nil-is-empty))))
    (should (= (length (ert-select-tests nil universe)) 0))))
