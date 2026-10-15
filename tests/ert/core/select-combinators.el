;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.select-combinators
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-select-and
:TEST-PURPOSE Compose ERT selectors using and, or, not, and eql.
:TEST-ATOM composite-selector
:TEST-EXPECT Composed selectors return only tests satisfying every branch.
:TEST-TIER compatibility
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-select-and.

(ert-deftest ert-core-select-combinators ()
  (let* ((test (ert-get-test 'ert-core-select-combinators))
         (universe (list test))
         (and-selected (ert-select-tests
                        '(and (eql ert-core-select-combinators)
                              (not (tag absent)))
                        universe))
         (or-selected
          (ert-select-tests
           '(or (and (tag absent))
                (eql ert-core-select-combinators))
           universe)))
    (should (= (length and-selected) 1))
    (should (= (length or-selected) 1))))
