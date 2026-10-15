;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.test-run-test
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-nested-test-body-runs
:TEST-PURPOSE Run an explicit ERT test object through the test executor.
:TEST-ATOM explicit-test-body-execution
:TEST-EXPECT The constructed body runs and the executor returns a passing result.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-nested-test-body-runs.

(defvar ert-core-test-body-ran nil)

(ert-deftest ert-core-test-run-test ()
  (setq ert-core-test-body-ran nil)
  (let ((test (make-ert-test :body
                             (lambda () (setq ert-core-test-body-ran t)))))
    (should (ert-test-p test))
    (should-not ert-core-test-body-ran)
    (should (ert-test-passed-p (ert-run-test test)))
    (should ert-core-test-body-ran)))
