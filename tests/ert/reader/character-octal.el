;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.reader.characters.octal
:TEST-CONTEXT monad.context.elisp.reader.character
:TEST-PURPOSE Read an Elisp octal character escape.
:TEST-ATOM character-literal-octal-escape
:TEST-EXPECT ?\101 evaluates to character code 65.
:TEST-TIER regression
:TEST-CATEGORY ert.reader

(ert-deftest ert-reader-octal-character-literal ()
  (should (= ?\101 65)))
