;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.reader.characters.newline
:TEST-CONTEXT monad.context.elisp.reader-character
:TEST-PURPOSE Read Elisp escaped newline character syntax.
:TEST-ATOM elisp-char-newline
:TEST-EXPECT ?\n evaluates to character code 10.
:TEST-TIER regression
:TEST-CATEGORY ert.reader

(ert-deftest ert-reader-escaped-character-literal ()
  (should (= ?\n 10)))
