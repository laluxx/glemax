;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.select.test-object
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-select-test
:TEST-PURPOSE Select a registered test by its ERT test object.
:TEST-ATOM test-object-selection
:TEST-EXPECT The result contains the test named by the selected ERT object.
:TEST-TIER regression
:TEST-CATEGORY ert.core

(ert-deftest ert-core-select-test-object ()
  (let* ((test (ert-get-test 'ert-core-select-test-object))
         (selected (ert-select-tests test t)))
    (should (= (length selected) 1))
    (should (eq (ert-test-name (car selected))
                (ert-test-name test)))))
