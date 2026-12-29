#pragma once
#include "lisp.h"
#include "monad_image_internal.h"

/* Errors as Lisp sees them, (SYMBOL . DATA), and the control structures that
 * run closures: `condition-case', `unwind-protect', `save-excursion' ...
 *
 * Between a host primitive and compiled code an error is only a message.  The
 * symbol and data that belong to the last one are remembered here. */

/* Take the error a host primitive has thrown.  Returns its owned message. */
char *condition_take_host_error(void);

/* Signal the error of a procedure that ended with MESSAGE: the last one
 * remembered, or a plain `error'. */
void condition_signal_message(const char *message);

/* The error just taken, both owned. */
bool condition_last(Lisp *symbol, Lisp *data);

/* The same from MESSAGE alone, which is what is left of an error that the
 * compiler has reported: "Symbol’s function definition is void: foo". */
bool condition_from_message(const char *message, Lisp *symbol, Lisp *data);

/* Show the message of the error just taken, unless it is one for the debugger:
 * then false. */
bool condition_message(void);

/* The implementation of the control structure NAME, or NULL. */
ImagePrimitive condition_primitive(const char *name);

void init_condition_bindings(void);
