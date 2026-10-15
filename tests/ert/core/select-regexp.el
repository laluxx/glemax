;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.select-regexp
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-select-regexp
:TEST-PURPOSE Select registered tests by matching their names as regexps.
:TEST-ATOM regexp-test-name-selection
:TEST-EXPECT An anchored pattern selects exactly its matching test.
:TEST-TIER regression
:TEST-CATEGORY ert.core

(ert-deftest ert-core-select-regexp-test ()
  (let ((selected (ert-select-tests "^ert-core-select-regexp-test$" t)))
    (should (= (length selected) 1))
    (should (eq (ert-test-name (car selected))
                'ert-core-select-regexp-test))))
