;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.test-boundp
:TEST-CONTEXT monad.context.elisp.ert
:TEST-PURPOSE Report whether an ERT test name is registered.
:TEST-ATOM test-registration-query
:TEST-EXPECT The running test's name is reported as registered.
:TEST-TIER regression
:TEST-CATEGORY ert.core

(ert-deftest ert-core-test-boundp ()
  (should (ert-test-boundp 'ert-core-test-boundp)))
