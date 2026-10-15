;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.should-value
:TEST-CONTEXT monad.context.elisp.ert
:TEST-PURPOSE Preserve the value returned by a successful should form.
:TEST-ATOM should-value
:TEST-EXPECT Return quoted symbols unchanged through nested should forms.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-should-value.

(ert-deftest ert-core-should-preserves-value ()
  (should (eq (should 'foo) 'foo))
  (should (eq (should 'bar) 'bar)))
