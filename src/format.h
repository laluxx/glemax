#ifndef GLEMAX_FORMAT_H
#define GLEMAX_FORMAT_H

#include "lisp.h"

/* FORMAT, a string, with its %-sequences replaced by ARGS as Emacs's `format'
 * does.  WHO names the function to report an invalid format for.  The caller
 * frees the result. */
char *lisp_format_arguments(const char *who, Lisp format, Lisp args);

#endif
