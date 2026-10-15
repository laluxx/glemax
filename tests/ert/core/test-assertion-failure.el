;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.test-assertion-failure
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-should
:TEST-PURPOSE Turn a false ERT assertion into a failed test result.
:TEST-ATOM nested-assertion-failure-result
:TEST-EXPECT The test executor reports the failed assertion and its condition.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-should.

(ert-deftest ert-core-test-assertion-failure-result ()
  (let ((test (make-ert-test :body (lambda () (should nil)))))
    (let ((result (ert-run-test test)))
      (should (ert-test-failed-p result))
      (should (eq (car (ert-test-result-with-condition-condition result))
                  'ert-test-failed)))))
