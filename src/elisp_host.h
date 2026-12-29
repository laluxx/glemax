#pragma once
#include "lisp.h"

/* The value of PLAIN, which `elisp_expand' has made. */
Lisp elisp_evaluate(const char *plain);
/* The same, but an error is returned as an owned message. */
char *elisp_evaluate_protected(const char *plain, Lisp *value);

/* Functions of Emacs Lisp that lisp/elisp.el cannot define itself. */
void init_elisp_host_bindings(void);
