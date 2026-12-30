#pragma once

#include <stdbool.h>

/* Programs that run alongside the editor.  What Lisp calls a process, with its
 * buffer, filter and sentinel, is in lisp/process.el; this starts them, moves
 * bytes and says when there is news. */
void init_subprocess_bindings(void);

/* Let Lisp handle what has arrived.  False if there was nothing. */
bool subprocess_dispatch(void);
