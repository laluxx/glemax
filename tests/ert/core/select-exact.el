;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.select-exact
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-select-symbol
:TEST-PURPOSE Select a registered ERT test by its exact symbol.
:TEST-ATOM exact-test-symbol-selection
:TEST-EXPECT The result contains only the named test.
:TEST-TIER regression
:TEST-CATEGORY ert.core

(ert-deftest ert-core-select-exact-test ()
  (let ((selected (ert-select-tests 'ert-core-select-exact-test t)))
    (should (= (length selected) 1))
    (should (eq (ert-test-name (car selected))
                'ert-core-select-exact-test))))
