# Emacs Lisp module ports

For ERT implementation, fixtures, runner behavior, and compatibility work, use
the authoritative procedure in
[`skills/ert-compatibility/SKILL.md`](skills/ert-compatibility/SKILL.md).
This file covers general Elisp module-port style only; do not maintain a
parallel ERT workflow here.

When implementing or porting an Emacs Lisp module in Glemax, write the
Monad source in Emacs Lisp form wherever the language supports it:

- Prefer `defun`, `defvar`, `progn`, `setq`, `defface`, and
  standard Lisp argument lists over Monad-specific `define`/lambda spellings.
  Use parenthesized binding lists for `let`, `let*`, and `letrec`, and
  parenthesized clauses for `cond`; the Monad reader accepts those Lisp forms.
- If a commonly used Emacs Lisp form is missing, add a source-level macro
  with Emacs Lisp syntax in `lisp/subr.mon`; add compiler/runtime support only
  when the existing syntax representation cannot express the construct.
- Keep typed Monad signatures only where the Emacs Lisp-compatible form cannot
  yet express the required type/effect contract, such as typed signatures or
  rest-argument lambdas. Document that boundary.
- Square brackets also denote Monad arrays and typed forms. Convert only
  syntactic binding/condition clauses; never rewrite brackets globally or with
  blind text substitutions.
- Preserve Emacs-visible semantics, not just spelling. Add a consumer-facing
  regression test for behavior, edge cases, state changes, and cleanup.
- When a user provides an Emacs module as a reference, inspect it and port the
  actual public behavior and keymaps instead of approximating a subset.
