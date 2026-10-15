;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.deftest-tags
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-deftest
:TEST-PURPOSE Preserve tag metadata declared in an ERT test definition.
:TEST-ATOM deftest-tag-storage
:TEST-EXPECT The registered test exposes its declared tags.
:TEST-TIER compatibility
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-deftest.

(ert-deftest ert-core-deftest-tags ()
  "Test tags are retained on the ERT test object."
  :expected-result :passed
  :tags '(core editor)
  (let* ((test (ert-get-test 'ert-core-deftest-tags))
         (tags (ert-test-tags test))
         (expected-result (ert-test-expected-result-type test)))
    (should (equal (symbol-name expected-result) ":passed"))
    (should (= (length tags) 2))))
