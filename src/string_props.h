#pragma once
#include "lisp.h"
#include "textprop.h"
#include <stdbool.h>
#include <stddef.h>

/* Text properties of strings.
 *
 * A Lisp string is only bytes, and compiled code copies them whenever it boxes
 * a string.  So the properties are kept beside, by the address of the bytes,
 * and copies made on the way between compiled code and the host share them. */

void string_props_init(void);

/* TO, a new string, is FROM passed on: what one is given the other has. */
void string_props_share(const char *from, const char *to);

/* A buffer without text that has the properties of STRING, for the functions
 * of textprop.h, or NULL if it has none and CREATE is false.  Only until the
 * matching call of string_props_close. */
Buffer *string_props_open(Lisp string, bool create);
void string_props_close(void);
bool string_props_any(Lisp string);

/* The properties of the characters START to END of FROM, also for those of TO
 * from AT on. */
void string_props_copy(Lisp from, size_t start, size_t end, Lisp to, size_t at);
/* The same to and from the text of a buffer. */
void string_props_insert(Lisp from, Buffer *buffer, size_t at);
void string_props_take(Buffer *buffer, size_t start, size_t end, Lisp to);
