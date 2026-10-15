;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.test-unbound
:TEST-CONTEXT monad.context.elisp.ert
:TEST-PURPOSE Report false for symbols without registered tests.
:TEST-ATOM test-registration-absence
:TEST-EXPECT An unregistered symbol is not a test name.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-test-boundp.

(ert-deftest ert-core-test-unbound ()
  (should-not (ert-test-boundp 'ert-not-a-test)))
