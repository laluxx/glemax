;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.should-error-wrong-type
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-should-error
:TEST-PURPOSE Reject a signaled condition that does not match :type.
:TEST-ATOM should-error-condition-type
:TEST-EXPECT An unexpected condition type yields a failed ERT result.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-should-error.

(ert-deftest ert-core-should-error-rejects-wrong-condition-type ()
  (let ((test
         (make-ert-test
          :body (lambda ()
                  (should-error (error "expected ERT failure")
                               :type 'wrong-type-argument)))))
    (should (ert-test-failed-p (ert-run-test test)))))
