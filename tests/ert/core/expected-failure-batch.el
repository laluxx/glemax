;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.expected-failure-batch
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-test-result-expected-p
:TEST-PURPOSE Classify a test failure that matches its declared expected result.
:TEST-ATOM expected-failure-batch-status
:TEST-EXPECT The batch runner reports an expected failure without failing the lane.
:TEST-TIER compatibility
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-test-result-expected-p.

(ert-deftest ert-core-expected-failure-batch ()
  :expected-result :failed
  (ert-fail "expected failure"))
