#pragma once
#include <stdbool.h>

/* Directories whose changes the kernel reports.  `directories-changed-functions'
 * run with the list of those that changed, once per burst of changes. */

/* Tell Lisp of changes if it is time.  True if there were any. */
bool file_watch_dispatch(void);

void init_file_watch_bindings(void);
