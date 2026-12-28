#pragma once
#include "lisp.h"
#include <stdbool.h>

/* For host primitives that work on the values of the live image directly.
 * Only monad_image.c knows what is inside one. */

typedef struct RuntimeValue RuntimeValue;
typedef RuntimeValue *(*ImagePrimitive)(int argc, RuntimeValue **argv);

/* Call CLOSURE.  False means that it has signalled an error, which
 * `glemax_monad_image_diagnostic' describes. */
bool image_call(RuntimeValue *closure, int argc, RuntimeValue **argv,
                RuntimeValue **result);
Lisp image_value_to_lisp(RuntimeValue *value);
RuntimeValue *image_value_from_lisp(Lisp value);
