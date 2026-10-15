;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.test-documentation
:TEST-CONTEXT monad.context.elisp.ert
:TEST-PURPOSE Preserve the documentation string on an ERT test.
:TEST-ATOM test-documentation-accessor
:TEST-EXPECT The test object exposes its defining docstring.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-deftest.

(ert-deftest ert-core-test-documentation ()
  "Test documentation is available through the registered test object."
  (should
   (equal (ert-test-documentation (ert-get-test 'ert-core-test-documentation))
          "Test documentation is available through the registered test object.")))
