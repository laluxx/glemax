#pragma once
#include "lisp.h"
#include "monad_image.h"
#include <stdbool.h>

/* Direct evaluation of simple source text.
 *
 * Compiling anything makes a baked image rebuild its compiler first, which
 * takes seconds.  Calls of host primitives and of commands with literal or
 * variable arguments need no compiler, and they are most of what theme files
 * and M-: contain. */
typedef enum InterpretStatus {
  INTERPRET_UNSUPPORTED, // Nothing has run; compile SOURCE instead
  INTERPRET_OK,
  INTERPRET_FAILED,
} InterpretStatus;

/* The owned value of FORM, a mode line's (:eval FORM), or nil if it signals an
 * error, which is reported once. */
Lisp interpret_mode_line_form(Lisp form);

/* Evaluate every form in SOURCE, printing the last value if PRINT.  On failure
 * *ERROR is an owned message. */
InterpretStatus interpret_source(GlemaxMonadImage *image, const char *source,
                                 bool print, char **error);
