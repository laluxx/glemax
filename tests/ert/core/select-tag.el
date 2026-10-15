;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.select-tag
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-select-tag
:TEST-PURPOSE Select tests by their declared tags.
:TEST-ATOM tag-selector
:TEST-EXPECT A tag selector matches tagged tests and excludes untagged tests.
:TEST-TIER compatibility
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-select-tag.

(ert-deftest ert-core-select-tag ()
  :tags '(editor)
  (let* ((universe (list (ert-get-test 'ert-core-select-tag)))
         (selected (ert-select-tests '(tag editor)
                                     universe))
         (absent (ert-select-tests '(tag absent) universe)))
    (should (= (length selected) 1))
    (should (= (length absent) 0))))
