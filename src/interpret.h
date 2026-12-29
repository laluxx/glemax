#pragma once
#include "lisp.h"
#include "monad_image.h"
#include <stdbool.h>

/* Evaluation without the compiler.
 *
 * Compiling anything makes a baked image rebuild its compiler first, which
 * takes seconds and hundreds of megabytes.  Until something needs that, new
 * code is interpreted, as it is in Emacs. */
typedef enum InterpretStatus {
  INTERPRET_UNSUPPORTED, // Nothing has run; compile SOURCE instead
  INTERPRET_OK,
  INTERPRET_FAILED,
} InterpretStatus;

/* The owned value of FORM, a mode line's (:eval FORM), or nil if it signals an
 * error, which is reported once. */
Lisp interpret_mode_line_form(Lisp form);

/* Evaluate every form in SOURCE, the text of FILE or, if that is NULL, typed in,
 * printing the last value if PRINT.  On failure
 * *ERROR is an owned message. */
InterpretStatus interpret_source(GlemaxMonadImage *image, const char *file,
                                 const char *source, bool print, char **error);

/* Evaluate SOURCE and set *VALUE, which is owned.  False if nothing has run,
 * because only the compiler could do it.  Errors are signaled as usual. */
bool interpret_value(const char *source, Lisp *value);

/* Compile SOURCE, from LINE of FILE unless that is NULL. */
typedef bool (*InterpretCompile)(void *image, const char *source,
                                 const char *file, int line);
/* Pass what was defined by interpretation to the compiler.  Call this before
 * compiling anything else. */
void interpret_hand_over(GlemaxMonadImage *image, InterpretCompile compile);

/* What the last source that was not supported had that needs the compiler, or
 * NULL; owned. */
char *interpret_take_reason(void);

/* Is FUNCTION an interpreted one? */
bool interpreted_procedure(Lisp function);
/* Whether `defvar' sets a variable that has a value, as `eval-last-sexp' does */
void interpret_redefine(bool again);
/* Has NAME a value that is not a function? */
bool interpret_variable_bound(const char *name);
/* Was the variable NAME defined by interpreted code? */
bool interpreted_variable(const char *name);
/* Fill in INFO if NAME was defined by interpreted code. */
bool interpreted_definition_info(const char *name,
                                 GlemaxMonadDefinitionInfo *info);
/* Define the variable NAME without the compiler.  False before startup is over,
 * when everything is compiled. */
bool interpret_define_variable(const char *name, Lisp value);

/// Questions about names, for those who write code to be interpreted

/* Nothing is called NAME, so that a local variable can be. */
bool interpret_name_free(const char *name);
/* NAME is a function. */
bool interpret_function(const char *name);
/* How many parameters the Lisp function NAME has, without a &rest one; 0 for
 * functions of the host, which fill in what is missing themselves. */
int interpret_function_named(const char *name);
/* NAME can be called with COUNT arguments, or only the compiler knows it. */
bool interpret_function_takes(const char *name, int count);
