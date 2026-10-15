;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.should-error-requires-signal
:TEST-CONTEXT monad.context.elisp.ert
:TEST-PURPOSE Reject ERT should-error forms that return normally.
:TEST-ATOM should-error-requires-condition
:TEST-EXPECT Outer should-error catches the inner missing-error failure.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-should-error.

(ert-deftest ert-core-should-error-requires-signal ()
  (should-error (should-error (+ 1 1))))
