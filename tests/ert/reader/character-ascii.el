;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.reader.characters.ascii
:TEST-CONTEXT monad.context.elisp.reader-character
:TEST-PURPOSE Read Elisp question-mark character literals in Monad.
:TEST-ATOM elisp-char-ascii
:TEST-EXPECT ?A evaluates to character code 65.
:TEST-TIER regression
:TEST-CATEGORY ert.reader

(ert-deftest ert-reader-ascii-character-literal ()
  (should (= ?A 65)))


