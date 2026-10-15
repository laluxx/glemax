#include "lisp.h"

#include <stdio.h>
#include <stdlib.h>

/* Command-loop evaluation uses the persistent embedded Monad image. */

void lisp_eval_and_print(const char *source) {
    if (!lisp_monad_eval(source))
        lisp_misc_error("eval", "Monad evaluation failed", LISP_NIL);
}
