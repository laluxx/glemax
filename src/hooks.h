#pragma once
#include "lisp.h"
#include <stdint.h>

/* Hooks are variables: a list of functions or their names, or just one of
 * them.  In a buffer's own value `t' stands for the functions of all buffers. */

/* Run the hook NAME.  What its functions signal is shown, and a function that
 * fails is taken off a hook that runs all the time. */
void run_hook(const char *name);
void run_hook1(const char *name, Lisp argument);
void run_hook2(const char *name, Lisp first, Lisp second);
void run_hook3(const char *name, Lisp first, Lisp second, Lisp third);
/* Run the hook NAME until one of its functions returns nil: false then. */
bool run_hook_until_failure(const char *name);

/* How often `post-self-insert-hook' was empty, for the profile of keys. */
void hooks_reset_profile(void);
uint64_t hooks_self_insert_skips(void);

void init_hook_bindings(void);
