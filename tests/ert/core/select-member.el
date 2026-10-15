;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.select.member
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-select-member
:TEST-PURPOSE Select a registered test through an ERT member selector.
:TEST-ATOM member-test-name-selection
:TEST-EXPECT The member selector returns only the listed registered test.
:TEST-TIER regression
:TEST-CATEGORY ert.core

(ert-deftest ert-core-select-member-test ()
  (let ((selected (ert-select-tests '(member ert-core-select-member-test) t)))
    (should (= (length selected) 1))
    (should (eq (ert-test-name (car selected))
                'ert-core-select-member-test))))
