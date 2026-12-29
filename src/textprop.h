#pragma once
/*
 * textprop.h — Unified text property store.
 *
 * ONE flat sorted array of TextPropSpan covers ALL properties:
 * treesit face spans, read-only, field, display, user-set face, etc.
 * No rope markers. No HLStore. No AVL tree. No GC pressure per span.
 *
 * Edits shift every span after them at once.  A buffer only has the spans of
 * what was highlighted so far, and shifting even 100 000 takes some 50 us.
 *
 * ── Array layout ─────────────────────────────────────────────────────────────
 *
 * spans[] is sorted by start asc, end desc (standard interval sort).
 * Queries use binary search: O(log N).
 * treesit replaces ranges atomically via textprop_replace_range():
 *   one memmove + one memcpy, no rebalancing.
 * Persistent props (read-only, field, …) are inserted via put_text_property()
 * which does a small linear scan of overlapping spans — rare and tiny.
 */

#include "lisp.h"
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

typedef struct Buffer Buffer;

// Linked list of key->value pairs on a span
typedef struct PropValue {
  Lisp key;
  Lisp value;
  struct PropValue *next;
} PropValue;

// One interval with its properties
typedef struct {
  size_t start;     // inclusive, char position
  size_t end;       // exclusive, char position
  PropValue *props; // NULL for face-only spans (use face_id directly)
  int face_id;      // FACE_DEFAULT (-1) if not a face span
} TextPropSpan;     // 32 bytes on 64-bit

// The single store per buffer
typedef struct {
  TextPropSpan *spans;
  size_t count;
  size_t cap;

  size_t visible_start;  // current viewport top (char pos)
  size_t visible_end;    // current viewport bottom (char pos)

  size_t highlighted_end;

  /* Monotonic semantic generation for prepared redisplay caches. */
  uint64_t generation;

  /* Some face here may be taller than the default one, as of the faces of
   * `tall_generation'. */
  bool tall_faces;
  uint64_t tall_generation;

  /* What `textprop_property_present' found out. */
  struct {
    Lisp key; // Borrowed: a symbol that is never freed
    uint64_t added, generation;
    size_t span; // One that has it
    bool present;
  } presence[2];

  /* Display-only mouse-face override. Never rewrite the persistent plist. */
  bool hover_valid;
  size_t hover_start, hover_end;
  int hover_face;
} TextPropStore;

void textprop_store_init(TextPropStore *s);
void textprop_store_free(TextPropStore *s);
void textprop_store_clear(TextPropStore *s);

// Viewport tracking (called by draw_buffer)

void textprop_set_viewport(Buffer *buf, size_t vis_start, size_t vis_end);
uint64_t textprop_generation(const Buffer *buf);

// Edit notifications (called from insert / delete_impl)
// NOTE Must be called AFTER the rope mutation, with the new char counts.
void textprop_adjust_insert(Buffer *buf, size_t pos, size_t count);
void textprop_adjust_delete(Buffer *buf, size_t pos, size_t end);

// Queries

// Returns FACE_DEFAULT if no face span covers pos. O(log N).
int textprop_get_face(Buffer *buf, size_t pos);

// Combined face + next boundary query. O(log N).
// Sets *next_change to the nearest boundary > pos and <= limit.
int textprop_get_face_and_next_change(Buffer *buf, size_t pos, size_t limit,
                                      size_t *next_change);
Lisp textprop_face_remapping_value(Buffer *buf);
int textprop_get_face_and_next_change_with_remappings(Buffer *buf, size_t pos,
                                                      size_t limit,
                                                      size_t *next_change,
                                                      Lisp remappings);

// Returns LISP_NIL if prop not found at pos. O(log N).
Lisp textprop_get(Buffer *buf, size_t pos, Lisp prop);

/* The names and values of the properties at POS, one after the other. */
Lisp textprop_list_at(Buffer *buf, size_t pos);
/* The characters of the string whose properties a buffer without text holds. */
extern size_t textprop_string_length;

// Boundary scanning.
size_t textprop_next_change(Buffer *buf, size_t pos);
size_t textprop_prev_change(Buffer *buf, size_t pos);
size_t textprop_next_single_change(Buffer *buf, size_t pos, Lisp prop);
/* The same, or LIMIT if that is less: nothing is looked at from there on. */
size_t textprop_next_change_before(Buffer *buf, size_t pos, Lisp prop,
                                   size_t limit);
size_t textprop_prev_single_change(Buffer *buf, size_t pos, Lisp prop);

bool textprop_is_readonly(Buffer *buf, size_t start, size_t end);
bool textprop_property_present(Buffer *buf, Lisp prop);

/* A deep, GC-safe snapshot of text-property spans clipped to a range.  Span
 * coordinates are relative to the start of that range, so the snapshot can be
 * reattached when undo reinserts the text at the same logical position. */
typedef struct {
  TextPropSpan *spans;
  size_t count;
  size_t extent; // full snapped range length, including property-free gaps
} TextPropSnapshot;

void textprop_snapshot_init(TextPropSnapshot *snapshot);
bool textprop_snapshot_range(Buffer *buf, size_t start, size_t end,
                             TextPropSnapshot *snapshot);
void textprop_snapshot_restore(Buffer *buf, size_t start,
                               const TextPropSnapshot *snapshot);
bool textprop_snapshot_append(TextPropSnapshot *dst,
                              const TextPropSnapshot *tail);
void textprop_snapshot_free(TextPropSnapshot *snapshot);

// Mutations

// Full put: splits overlapping spans correctly.
void textprop_put(Buffer *buf, size_t start, size_t end, Lisp prop, Lisp value);

// Add/remove one face in the real `face' property while preserving any other
// face already present on the range.  The renderer resolves face lists in
// order, so the added face has precedence just like an Emacs overlay.
void textprop_add_face(Buffer *buf, size_t start, size_t end, Lisp face);
// The same with the lowest precedence: the faces already there win.
void textprop_append_face(Buffer *buf, size_t start, size_t end, Lisp face);
void textprop_remove_face(Buffer *buf, size_t start, size_t end, Lisp face);

// Fast put: no overlap handling - for treesit bulk emit into a fresh range.
void textprop_put_fast(Buffer *buf, size_t start, size_t end, Lisp prop,
                       Lisp value);

// Atomic range replacement - for treesit_apply_highlights_range.
// Replaces all spans overlapping [start, end) with new_spans[0..n).
// new_spans must be sorted by start asc, within [start, end).
void textprop_replace_range(Buffer *buf, size_t start, size_t end,
                            const TextPropSpan *new_spans, size_t n);

// Copy and reapply a property range, used by the internal kill ring.  Copies
// own protected Lisp values and must be released with textprop_free_spans().
bool textprop_copy_range(Buffer *buf, size_t start, size_t end,
                         TextPropSpan **out_spans, size_t *out_count);
bool textprop_clone_spans(const TextPropSpan *spans, size_t count,
                          TextPropSpan **out_spans);
void textprop_free_spans(TextPropSpan *spans, size_t count);
void textprop_apply_spans(Buffer *buf, size_t destination,
                          const TextPropSpan *spans, size_t count);

// Remove all props from [start, end) (splits overlapping spans).
void textprop_remove(Buffer *buf, size_t start, size_t end);

// Remove one property from [start, end), preserving every other property and
// any face-only span.  This is used by transient display features such as
// show-paren, which must never erase font-lock or user properties.
void textprop_remove_property(Buffer *buf, size_t start, size_t end, Lisp prop);

static inline void notify_text_modified(Buffer *buf) { (void)buf; } // no-op now

// Compatibility wrappers
void put_text_property(Buffer *buf, size_t start, size_t end, Lisp prop,
                       Lisp value);
void put_text_property_fast(Buffer *buf, size_t start, size_t end, Lisp prop,
                            Lisp value);
Lisp get_text_property(Buffer *buf, size_t pos, Lisp prop);
/* The names of the properties of the character at POS; owned. */
Lisp textprop_names_at(Buffer *buf, size_t pos);
int get_text_property_face(Buffer *buf, size_t pos);
int get_face_id_and_next_change(Buffer *buf, size_t pos, size_t limit,
                                size_t *next_change);
Lisp get_text_property_field(Buffer *buf, size_t pos);
size_t next_property_change(Buffer *buf, size_t pos);
size_t previous_property_change(Buffer *buf, size_t pos);
size_t next_single_property_change(Buffer *buf, size_t pos, Lisp prop);
size_t previous_single_property_change(Buffer *buf, size_t pos, Lisp prop);
void remove_text_properties(Buffer *buf, size_t start, size_t end);
void remove_text_property(Buffer *buf, size_t start, size_t end, Lisp prop);
void clear_text_properties(Buffer *buf);
bool is_range_readonly(Buffer *buf, size_t start, size_t end);

// Low-level helper still needed by a few callers
Lisp prop_get(PropValue *pv, Lisp key);

void init_textprop_bindings(void);

/* Activate an Emacs-style text button; action receives its character position.
 */
bool textprop_activate_button(Buffer *buffer, size_t position);

/* Return true when the display override changed. */
bool textprop_set_mouse_face(Buffer *buffer, size_t position, bool inside);

/* The face that the value of a `face' property names, or -1. */
int textprop_face_value_id(Lisp value);

/* For overlays, whose properties are the same list. */
PropValue *textprop_plist_put(PropValue *list, Lisp key, Lisp value);
void textprop_plist_free(PropValue *list);
/* Something else than text properties changed how the text looks. */
void textprop_touch(Buffer *buffer);
/* The face showing the COUNT values of `face' VALUES over the face BASE. */
int textprop_merge_faces(const Lisp *values, size_t count, int base);

/// Text taller than the default

bool textprop_face_value_is_tall(Lisp value);
bool textprop_has_tall_faces(Buffer *buffer);

typedef void TextPropVisitor(void *data, size_t start, size_t end, Lisp value);
/* Call VISIT with each stretch of text that has PROPERTY. */
void textprop_visit_property(Buffer *buffer, Lisp property,
                             TextPropVisitor *visit, void *data);
/* Call VISIT with each stretch of text whose face is a tall one. */
void textprop_visit_tall_faces(Buffer *buffer, TextPropVisitor *visit,
                               void *data);
