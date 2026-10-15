;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.assert-true
:TEST-CONTEXT monad.context.elisp.ert
:TEST-PURPOSE Pass an ERT assertion when its form returns true.
:TEST-ATOM should-true
:TEST-EXPECT should accepts an arithmetic expression equal to 42.
:TEST-TIER regression
:TEST-CATEGORY ert.core

(ert-deftest ert-core-assertion-returns-value ()
  (should (= (+ 19 23) 42)))
