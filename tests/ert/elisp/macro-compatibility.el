;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.elisp.macro-compatibility
:TEST-CONTEXT monad.context.elisp.macros
:TEST-PURPOSE Execute ordinary Elisp macro forms in the Monad ERT lane.
:TEST-ATOM elisp-definition-and-sequencing-macros
:TEST-EXPECT defvar, defun, progn, eq, and equal preserve visible values.
:TEST-TIER regression
:TEST-CATEGORY ert.elisp

(defvar ert-elisp--macro-progn-count 0
  "Counter used to check Elisp progn and setq expansion.")

(progn
  (setq ert-elisp--macro-progn-count
        (+ ert-elisp--macro-progn-count 1))
  (setq ert-elisp--macro-progn-count
        (+ ert-elisp--macro-progn-count 1)))

(defun ert-elisp--macro-add (left right)
  "Add LEFT and RIGHT for the ERT Elisp macro compatibility test."
  (+ left right))

(ert-deftest ert-elisp-macro-compatibility ()
  (should (= ert-elisp--macro-progn-count 2))
  (should (= (ert-elisp--macro-add 20 22) 42))
  (should (eq 'ert-elisp--macro-symbol 'ert-elisp--macro-symbol))
  (should (equal (list 1 2 3) (list 1 2 3))))
