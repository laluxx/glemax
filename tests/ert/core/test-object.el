;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.test-object
:TEST-CONTEXT monad.context.elisp.ert
:TEST-PURPOSE Expose registered test names through ERT accessors.
:TEST-ATOM test-object-name
:TEST-EXPECT Retrieve the registered definition and preserve its symbol name.
:TEST-TIER regression
:TEST-CATEGORY ert.core

(ert-deftest ert-core-test-object-accessors ()
  (let ((test (ert-get-test 'ert-core-test-object-accessors)))
    (should (ert-test-p test))
    (should (eq (ert-test-name test) 'ert-core-test-object-accessors))))
