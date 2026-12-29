#pragma once

/* Where functions, variables and faces are defined and used, in C and in Lisp.
 *
 * The files themselves are searched each time, which takes milliseconds: the
 * answer is right even after they were changed, and there is no table that
 * could be out of date. */
void source_index_init(void);
