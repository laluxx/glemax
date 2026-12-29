#ifndef GLEMAX_FORMAT_H
#define GLEMAX_FORMAT_H

#include "lisp.h"

/* FORMAT, a string, with its %-sequences replaced by ARGS as Emacs's `format'
 * does.  WHO names the function to report an invalid format for.  The caller
 * frees the result. */
char *lisp_format_arguments(const char *who, Lisp format, Lisp args);
/* The same as a string, with the text properties of FORMAT and ARGS. */
Lisp lisp_format_string(const char *who, Lisp format, Lisp args);

#endif
