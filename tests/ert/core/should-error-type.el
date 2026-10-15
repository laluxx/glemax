;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.should-error-type
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-should-error
:TEST-PURPOSE Match a signaled ERT condition against the requested type.
:TEST-ATOM should-error-condition-type
:TEST-EXPECT An exact condition type requested with :type matches.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-should-error.

(ert-deftest ert-core-should-error-matches-condition-type ()
  (let ((condition (should-error (error "expected ERT failure")
                                 :type 'error)))
    (should (eq (car condition) 'error))))
