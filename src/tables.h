#pragma once
#include "lisp.h"

/* Vectors and hash tables: Lisp objects of the host that can be changed. */

typedef struct Vector {
  size_t count;
  Lisp items[];
} Vector;

/* Takes the references in ITEMS; NULL for a vector of nil. */
Lisp vector_create(size_t count, Lisp const *items);
Vector *vector_of(Lisp value); /* Or NULL */
bool vector_equal(Lisp a, Lisp b);

/* VALUE as it is printed, or NULL if it is neither; owned. */
char *table_describe(Lisp value, bool display);

void init_table_bindings(void);
