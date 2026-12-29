#pragma once

/* Rewrite every `define-minor-mode' and `define-globalized-minor-mode' in
 * SOURCE as ordinary definitions, on the same lines.  NULL when there is none;
 * otherwise free it.
 *
 * This works on text, before the interpreter or the compiler sees it, because
 * both read how a command gets its arguments from there. */
char *expand_mode_definitions(const char *source);
