#pragma once
#include "lisp.h"
#include "textprop.h"
#include <stdbool.h>
#include <stddef.h>

typedef struct Buffer Buffer;
typedef struct Overlay Overlay;

/* The overlays of a buffer by where they start. */
typedef struct OverlayList {
  Overlay **items;
  size_t *reach; // The furthest end of this one and those before it
  size_t count, capacity, reach_valid;
} OverlayList;

/* Follow an edit. */
void overlays_adjust_insert(Buffer *buffer, size_t position, size_t count);
void overlays_adjust_delete(Buffer *buffer, size_t start, size_t end);
void overlays_forget_buffer(Buffer *buffer);

/* The value of PROPERTY at POSITION that takes precedence, borrowed, or nil. */
Lisp overlay_property_at(Buffer *buffer, size_t position, Lisp property);
/* The same, or else that of the text. */
Lisp char_property_at(Buffer *buffer, size_t position, Lisp property);
/* Whether any text of BUFFER may have PROPERTY from either. */
bool char_property_used(Buffer *buffer, Lisp property);
/* Where an overlay starts or ends after POSITION, at most LIMIT. */
size_t overlay_next_change(Buffer *buffer, size_t position, size_t limit);
size_t char_property_next_change(Buffer *buffer, size_t position,
                                 Lisp property, size_t limit);

/* FACE of the text with the faces of the overlays there on top. */
int overlay_face_over(Buffer *buffer, size_t position, int face);

/* Call VISIT with each overlay of BUFFER that has PROPERTY. */
typedef void OverlayVisitor(void *data, size_t start, size_t end, Lisp value);
void overlays_visit(Buffer *buffer, Lisp property, OverlayVisitor *visit,
                    void *data);

void init_overlay_bindings(void);
