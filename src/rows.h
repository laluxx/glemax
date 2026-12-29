#pragma once
/* Where text is on the screen: which rows a buffer has, hidden text and tall
 * lines included. */
#include "lisp.h"
#include "obsidian.h"
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

typedef struct Buffer Buffer;

/// Hidden text

/* What `buffer-invisibility-spec' makes of the `invisible' property. */
typedef struct Visibility {
  Buffer *buffer;
  Lisp spec; // Borrowed
  bool used; // Some text may be hidden
} Visibility;

Visibility visibility_of(Buffer *buffer);
bool visibility_hides(const Visibility *visibility, Lisp value,
                      bool *ellipsis);
/* The end of the hidden text at POSITION, or POSITION if it is visible.
 * ELLIPSIS, if not NULL, is set if there are dots in its place. */
size_t hidden_end(const Visibility *visibility, size_t position,
                  bool *ellipsis);
/* Where the hidden text before POSITION starts, or POSITION. */
size_t hidden_start(const Visibility *visibility, size_t position);
/* Where hidden text may start next, after the visible POSITION; LIMIT if not
 * before it. */
size_t next_hidden(const Visibility *visibility, size_t position,
                   size_t limit);
/* The start of the line after the one of POSITION on the screen. */
size_t visible_next_line(const Visibility *visibility, size_t position);
size_t visible_line_start(const Visibility *visibility, size_t position);
/* The dots shown in BUFFER. */
const char *buffer_ellipsis(Buffer *buffer);
float ellipsis_width(Buffer *buffer, Font *font);

/// Rows

/* What makes the rows of a buffer more than its lines and wraps. */
typedef struct RowIndex {
  struct HiddenLines {
    size_t start, end;
    size_t before; // Newlines hidden before this one
    size_t count;  // and by it
  } *hidden;
  size_t hidden_count, hidden_capacity;
  struct TallText {
    size_t start, end;
    float extra;
    Font *font;
  } *tall_text;
  size_t tall_text_count, tall_text_capacity;
  struct TallRow {
    size_t row;
    float extra;
    float above; // Extra height of this one and those before
  } *tall;
  size_t tall_count, tall_capacity;
  /* What it was made for */
  bool valid, rows_valid, truncate;
  uint64_t properties, faces, edits;
  uint64_t wraps;
  Font *font;
  Lisp spec; // The `buffer-invisibility-spec', owned
} RowIndex;

typedef struct Rows {
  Buffer *buffer;
  bool truncate;
  float height; // Of a plain row
  const RowIndex *index;
} Rows;

/* The rows of BUFFER in a window with WIDTH for text. */
Rows rows_of_buffer(Buffer *buffer, float width);
/* The same for a caller that knows whether lines are truncated. */
Rows rows_of_lines(Buffer *buffer, float width, bool truncate);
size_t rows_count(const Rows *rows);
size_t row_at_position(const Rows *rows, size_t position);
size_t row_start(const Rows *rows, size_t row);
/* Pixels above ROW, and the one that Y is in. */
float row_top(const Rows *rows, size_t row);
float row_height(const Rows *rows, size_t row);
size_t row_at_y(const Rows *rows, float y);
/* The first and last of the accessible portion. */
size_t rows_first(const Rows *rows);
size_t rows_last(const Rows *rows);

/// Inside of a row

typedef struct TextLayout {
  Buffer *buffer;
  float column, tab; // Widths
  bool replaced;     // Some text is shown as something else
} TextLayout;

TextLayout text_layout(Buffer *buffer);
/* The width of C at POSITION, whose left edge is X from that of the row. */
float text_advance(const TextLayout *layout, size_t position, uint32_t c,
                   Font *font, float x);
/* How far the tab at X goes. */
float tab_advance(const TextLayout *layout, float x);

/* Where POSITION is from the left edge of its row. */
float row_x_of(const Rows *rows, size_t position);
/* The position in ROW whose character covers X, or, if NEAREST, whose left
 * edge is the closest to it. */
size_t row_position_at(const Rows *rows, size_t row, float x, bool nearest);

/* No line of BUFFER is folded or taller than others. */
bool rows_are_plain(Buffer *buffer);

/* Hidden text or the size of some changed. */
void rows_invalidate(Buffer *buffer);
void rows_forget(Buffer *buffer);
/* Text of another size than the default, for wrapping. */
void index_tall_text(Buffer *buffer);
Font *font_of_text(Buffer *buffer, size_t position, Font *plain,
                   size_t *next);
