#pragma once
#include "buffer.h"

/* The text above and below the accessible portion of a narrowed buffer is
 * neither shown nor edited.  buffer_begin() and buffer_end() bound it. */

void narrow(Buffer *buffer, size_t start, size_t end);
void widen(Buffer *buffer);

/* Whether any of [START, END] is hidden. */
bool narrowing_hides(const Buffer *buffer, size_t start, size_t end);
/* Follow an edit that may be outside of the accessible portion. */
void narrow_apply_edit(Buffer *buffer, size_t position, size_t deleted,
                       size_t inserted);

typedef struct SavedRestriction SavedRestriction;
SavedRestriction *restriction_save(Buffer *buffer);
void restriction_restore(SavedRestriction *saved);

void init_narrow_bindings(void);
