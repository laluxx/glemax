#pragma once
#include "lisp.h"
#include <stdbool.h>

/* Lisp variables that are really fields of the current buffer, such as
 * `buffer-read-only'.  Compiled code reads and assigns the cell of a variable
 * directly, so the two are compared whenever control passes between it and C:
 * this must stay cheap. */

/* C has run: show Lisp what the fields are. */
void host_variables_publish(void);
/* Lisp has run: set the fields that it has assigned. */
void host_variables_collect(void);

bool is_host_variable(const char *name);
/* The owned value of the variable NAME in BUFFER, or NULL if it is no field. */
Lisp host_variable_value(const char *name, const Buffer *buffer);
/* Set it; false if it is no field. */
bool host_variable_set(const char *name, Buffer *buffer, Lisp value);
