;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.reader.characters.control
:TEST-CONTEXT monad.context.elisp.reader.character
:TEST-PURPOSE Read an Elisp caret-prefixed control character literal.
:TEST-ATOM character-literal-control-prefix
:TEST-EXPECT ?\^A evaluates to character code 1.
:TEST-TIER regression
:TEST-CATEGORY ert.reader

(ert-deftest ert-reader-control-character-literal ()
  (should (= ?\^A 1)))
