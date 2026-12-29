#pragma once

#include "lisp.h"
#include <stdatomic.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

typedef struct Buffer Buffer;

typedef struct Marker {
  uint64_t foreign_generation;
  Buffer *buffer;
  size_t position;
  bool insertion_type;
  atomic_bool finalizer_pending;
  struct Marker *prev;
  struct Marker *next;
  struct Marker *all_prev;
  struct Marker *all_next;
  struct Marker *finalizer_next;
} Marker;

Marker *marker_create(void);
void marker_destroy(Marker *marker);
void marker_detach(Marker *marker);
void marker_detach_buffer(Buffer *buffer);
void marker_set(Marker *marker, Buffer *buffer, size_t position);
void marker_adjust_insert(Buffer *buffer, size_t pos, size_t count);
void marker_adjust_delete(Buffer *buffer, size_t start, size_t end);
/* COUNT characters replace those from START to END: markers after them stay
 * after them. */
void marker_adjust_replace(Buffer *buffer, size_t start, size_t end,
                           size_t count);
void marker_reap_finalized(void);

Lisp get_or_make_marker_object(Marker *marker);
bool lisp_is_marker(Lisp obj);
Marker *lisp_to_marker_checked(Lisp obj);
void init_marker_bindings(void);

/* The marker that OBJECT is, or NULL if it is none or was deleted. */
Marker *marker_of(Lisp object);

/* The integer VALUE, or the position of the marker that it is.  Else argument
 * ARGUMENT of WHO has the wrong type. */
int64_t integer_or_marker(const char *who, int argument, Lisp value);
