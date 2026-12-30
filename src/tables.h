#pragma once
#include "lisp.h"

/* Vectors and hash tables: Lisp objects of the host that can be changed. */

typedef struct Vector {
  size_t count;
  bool record; /* Its first item names its type */
  Lisp items[];
} Vector;

/* Takes the references in ITEMS; NULL for a vector of nil. */
Lisp vector_create(size_t count, Lisp const *items);
Vector *vector_of(Lisp value); /* Or NULL */
bool vector_equal(Lisp a, Lisp b);

/* VALUE as it is printed, or NULL if it is neither; owned. */
char *table_describe(Lisp value, bool display);

void init_table_bindings(void);

/* The keys that PREDICATE accepts with their values, or all; a new list. */
Lisp lisp_hash_table_keys(Lisp table, Lisp predicate);

/* Whether a key of TABLE is NAME, or a symbol with that name. */
bool lisp_hash_table_has(Lisp table, const char *name, bool ignore_case);
