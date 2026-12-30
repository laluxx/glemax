#pragma once
#include <stdbool.h>

/* Emacs Lisp source as the forms that the interpreter and the compiler know.
 *
 * SOURCE is read with Emacs's syntax and its macros are expanded: `push',
 * `setf', `pcase', `cl-loop', backquotes, those of `defmacro' ... What is left
 * are functions and the special forms of a .mon file, each on its old line. */

bool path_is_elisp(const char *path);

/* The new text, or NULL and what is wrong with SOURCE in *ERROR.  Both are to
 * be freed. */
char *elisp_expand(const char *source, char **error);
/* The same.  *RAN, also to be freed or NULL, is what had to be evaluated for
 * that: macros and the files they are in. */
/* While LATE, the functions of a file call each other by name, so that one
 * that does not compile is of no concern to the others. */
void elisp_call_late(bool late);
char *elisp_expand_recording(const char *source, char **error, char **ran);
/* Evaluate that again, for its effects. */
void elisp_run_again(const char *ran);

/* Is NAME a special form or a macro that needs no definition? */
/* Is a file being expanded, maybe by a macro that runs? */
bool elisp_expanding(void);
bool elisp_knows_macro(const char *name);

/* Does SOURCE, which nobody has said is Emacs Lisp, use some of its syntax or
 * macros that Monad lacks? */
bool elisp_only(const char *source);
