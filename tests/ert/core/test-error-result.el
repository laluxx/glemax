;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.test-error-result
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-error
:TEST-PURPOSE Convert an error raised by a test body into an ERT failure.
:TEST-ATOM error-condition-result
:TEST-EXPECT The result is failed and retains the original error condition.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-error.

(ert-deftest ert-core-test-error-result ()
  (let ((test (make-ert-test :body (lambda () (error "Error message")))))
    (let ((result (ert-run-test test)))
      (should (ert-test-failed-p result))
      (should (eq (car (ert-test-result-with-condition-condition result))
                   'error)))))
