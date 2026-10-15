#pragma once

#include <stdbool.h>
#include <stddef.h>
#include "textprop.h"

typedef struct Buffer Buffer;

typedef struct {
    char *text;
    size_t bytes;
    size_t chars;
    TextPropSnapshot properties;
} BufferFragment;

void buffer_fragment_init(BufferFragment *fragment);
bool buffer_fragment_capture(Buffer *buffer, size_t start, size_t count,
                             BufferFragment *fragment);
void buffer_fragment_free(BufferFragment *fragment);
bool buffer_fragment_append(BufferFragment *dst, const BufferFragment *tail);

enum BufferEditFlags {
    BUFFER_EDIT_RECORD_UNDO = 1u << 0,
    BUFFER_EDIT_CHECK_READ_ONLY = 1u << 1,
    BUFFER_EDIT_VISUAL_EVENT = 1u << 2,
    BUFFER_EDIT_PRESERVE_PROPERTIES = 1u << 3,
};

/* Group several primitive edits into one undo unit.  Nesting is supported.
 * These scopes are intended for C-only transforms; a scope must not span a
 * Scheme callback that can nonlocally exit. */
void buffer_edit_transaction_begin(Buffer *buffer);
void buffer_edit_transaction_end(Buffer *buffer);

/* Canonical mutation primitive. Positions/counts are characters; INSERT_BYTES
 * is UTF-8 byte length.  All secondary editor state (properties, moving
 * markers, Tree-sitter, window points, caches, modified state and undo) is
 * updated in one transaction. */
bool buffer_edit_replace(Buffer *buffer,
                         size_t pos,
                         size_t delete_chars,
                         const char *insert_text,
                         size_t insert_bytes,
                         unsigned flags,
                         const TextPropSnapshot *restore_properties,
                         size_t *inserted_chars_out);

bool buffer_edit_insert(Buffer *buffer,
                        size_t pos,
                        const char *text,
                        size_t bytes,
                        unsigned flags,
                        size_t *inserted_chars_out);

bool buffer_edit_delete(Buffer *buffer,
                        size_t pos,
                        size_t count,
                        unsigned flags);

bool buffer_edit_replace_fragment(Buffer *buffer,
                                  size_t pos,
                                  size_t delete_chars,
                                  const BufferFragment *fragment,
                                  unsigned flags);

bool buffer_edit_insert_fragment(Buffer *buffer,
                                 size_t pos,
                                 const BufferFragment *fragment,
                                 unsigned flags);
