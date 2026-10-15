;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.test-failed-result
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-fail
:TEST-PURPOSE Preserve an intentional ERT failure condition in the result.
:TEST-ATOM failed-condition-accessor
:TEST-EXPECT ERT marks the result failed and exposes the condition payload.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-fail.

(ert-deftest ert-core-test-failed-result-condition ()
  (let ((test (make-ert-test
               :body (lambda () (ert-fail "failure message")))))
    (let ((result (ert-run-test test)))
      (should (ert-test-failed-p result))
      (should (equal (ert-test-result-with-condition-condition result)
                     '(ert-test-failed "failure message"))))))
