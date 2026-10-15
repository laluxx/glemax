;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.should-error
:TEST-CONTEXT monad.context.elisp.ert
:TEST-PURPOSE Match a raised condition with ERT should-error.
:TEST-ATOM should-error-caught-condition
:TEST-EXPECT Return a cons with the signaled condition symbol.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-should-error.

(ert-deftest ert-core-should-error-catches-condition ()
  (let ((condition (should-error (error "expected ERT failure"))))
    (should (consp condition))
    (should (symbolp (car condition)))))
