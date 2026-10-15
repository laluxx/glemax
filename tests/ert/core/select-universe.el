;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.select.universe
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-select-and
:TEST-PURPOSE Select from an explicit ERT test universe.
:TEST-ATOM explicit-test-universe-selection
:TEST-EXPECT Only registered tests present in the supplied universe are considered.
:TEST-TIER regression
:TEST-CATEGORY ert.core

(ert-deftest ert-core-select-explicit-universe ()
  (let* ((test (ert-get-test 'ert-core-select-explicit-universe))
         (selected
          (ert-select-tests 'ert-core-select-explicit-universe (list test))))
    (should (= (length selected) 1))
    (should (eq (ert-test-name (car selected))
                (ert-test-name test)))))
