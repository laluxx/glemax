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

/* The implementation of the control structure NAME, or NULL. */
ImagePrimitive condition_primitive(const char *name);

void init_condition_bindings(void);
