;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.assert-false
:TEST-CONTEXT monad.context.elisp.ert
:TEST-PURPOSE Pass a negative ERT assertion when its form returns false.
:TEST-ATOM should-not-false
:TEST-EXPECT should-not passes for a false form and returns nil.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-should-not.

(ert-deftest ert-core-negative-assertion ()
  (should-not (= 19 23)))

(ert-deftest ert-core-should-not-returns-nil ()
  (should (eq (should-not nil) nil)))
