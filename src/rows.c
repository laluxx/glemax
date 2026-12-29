#include "rows.h"
#include "buffer.h"
#include "faces.h"
#include "overlay.h"
#include "narrow.h"
#include "wm.h"
#include <math.h>
#include <stdlib.h>
#include <string.h>

static Lisp symbol(Lisp *cache, const char *name) {
  return lisp_cached_symbol(cache, name);
}
static Lisp invisible_symbol, face_symbol;

/// Hidden text

Visibility visibility_of(Buffer *buffer) {
  static Lisp spec_symbol;
  Visibility visibility = {.buffer = buffer};
  Lisp spec = buffer_local_value(
      symbol(&spec_symbol, "buffer-invisibility-spec"), buffer);
  visibility.spec = spec; // The variable keeps it
  visibility.used =
      !lisp_is_false(spec) &&
      char_property_used(buffer, symbol(&invisible_symbol, "invisible"));
  lisp_drop(&spec);
  return visibility;
}

static bool spec_has(Lisp spec, Lisp value, bool *ellipsis) {
  for (; lisp_is_pair(spec); spec = lisp_cdr_borrowed(spec)) {
    Lisp entry = lisp_car_borrowed(spec);
    if (lisp_is_pair(entry)) {
      if (!lisp_eq(lisp_car_borrowed(entry), value))
        continue;
      *ellipsis = !lisp_is_false(lisp_cdr_borrowed(entry));
      return true;
    }
    if (lisp_eq(entry, value))
      return true;
  }
  return false;
}

bool visibility_hides(const Visibility *visibility, Lisp value,
                      bool *ellipsis) {
  *ellipsis = false;
  if (lisp_is_false(value))
    return false;
  if (!lisp_is_pair(visibility->spec))
    return !lisp_is_false(visibility->spec);
  if (spec_has(visibility->spec, value, ellipsis))
    return true;
  for (; lisp_is_pair(value); value = lisp_cdr_borrowed(value))
    if (spec_has(visibility->spec, lisp_car_borrowed(value), ellipsis))
      return true;
  return false;
}

/* Is the character at POSITION hidden?  A string that the text itself has to
 * show instead of it is seen even so, but not in a fold, made by an overlay. */
static bool character_hidden(const Visibility *visibility, size_t position,
                             bool *ellipsis) {
  static Lisp display;
  Lisp property = symbol(&invisible_symbol, "invisible");
  Buffer *buffer = visibility->buffer;
  Lisp value = char_property_at(buffer, position, property);
  if (!visibility_hides(visibility, value, ellipsis))
    return false;
  return !display_strings_present(buffer) ||
         !lisp_is_string(
             textprop_get(buffer, position, symbol(&display, "display"))) ||
         !lisp_eq(value, textprop_get(buffer, position, property));
}

size_t hidden_end(const Visibility *visibility, size_t position,
                  bool *ellipsis) {
  if (ellipsis)
    *ellipsis = false;
  if (!visibility->used)
    return position;
  Buffer *buffer = visibility->buffer;
  size_t length = rope_char_length(buffer->rope);
  Lisp property = symbol(&invisible_symbol, "invisible");
  while (position < length) {
    bool dots;
    if (!character_hidden(visibility, position, &dots))
      break;
    if (ellipsis)
      *ellipsis |= dots;
    size_t next = char_property_next_change(buffer, position, property, length);
    position = next > position ? next : position + 1;
  }
  return position < length ? position : length;
}

size_t hidden_start(const Visibility *visibility, size_t position) {
  if (!visibility->used)
    return position;
  Lisp property = symbol(&invisible_symbol, "invisible");
  Buffer *buffer = visibility->buffer;
  bool dots;
  while (position > 0 && character_hidden(visibility, position - 1, &dots)) {
    size_t before = textprop_prev_single_change(buffer, position, property);
    size_t least = before < position ? before : position - 1;
    /* Overlays may end between; go to the last place one does. */
    size_t at = least;
    for (size_t next; at < position - 1; at = next) {
      next = overlay_next_change(buffer, at, position);
      if (next >= position)
        break;
    }
    position = at < position ? at : position - 1;
  }
  return position;
}

size_t next_hidden(const Visibility *visibility, size_t position,
                   size_t limit) {
  Buffer *buffer = visibility->buffer;
  size_t length = rope_char_length(buffer->rope);
  if (limit > length)
    limit = length;
  return visibility->used && position < limit
             ? char_property_next_change(
                   buffer, position, symbol(&invisible_symbol, "invisible"),
                   limit)
             : limit;
}

size_t visible_next_line(const Visibility *visibility, size_t position) {
  Buffer *buffer = visibility->buffer;
  size_t length = rope_char_length(buffer->rope);
  size_t next = next_line_at_char(buffer, position);
  while (visibility->used && next > 0 && next < length &&
         rope_char_at(buffer->rope, next - 1) == '\n') {
    size_t end = hidden_end(visibility, next - 1, NULL);
    if (end < next)
      break;
    next = next_line_at_char(buffer, end);
  }
  return next;
}

size_t visible_line_start(const Visibility *visibility, size_t position) {
  Buffer *buffer = visibility->buffer;
  size_t start = line_at_char(buffer, position);
  while (visibility->used && start > 0 &&
         hidden_end(visibility, start - 1, NULL) >= start)
    start = line_at_char(buffer, hidden_start(visibility, start));
  return start;
}

const char *buffer_ellipsis(Buffer *buffer) {
  static Lisp name;
  Lisp value =
      buffer_local_value(symbol(&name, "selective-display-ellipsis"), buffer);
  const char *dots = lisp_is_string(value) ? lisp_c_string(value) : "...";
  lisp_drop(&value); // The variable keeps it
  return dots;
}

float ellipsis_width(Buffer *buffer, Font *font) {
  const char *dots = buffer_ellipsis(buffer);
  float width = 0;
  size_t left = strlen(dots), size;
  for (; left; dots += size, left -= size)
    width += character_width(font, utf8_decode(dots, left, &size));
  return width;
}

/// Index

static bool reserve(void **items, size_t *capacity, size_t count,
                    size_t size) {
  if (count < *capacity)
    return true;
  size_t more = *capacity ? *capacity * 2 : 16;
  void *grown = realloc(*items, more * size);
  if (!grown)
    return false;
  *items = grown;
  *capacity = more;
  return true;
}

typedef struct HiddenScan {
  Visibility visibility;
  size_t line; // Newlines before where the scan is
} HiddenScan;

/* Add what is hidden from START to END if there is a newline in it.  Those
 * visited come in the order they start. */
static void add_hidden(void *data, size_t start, size_t end, Lisp value) {
  HiddenScan *scan = data;
  Buffer *buffer = scan->visibility.buffer;
  RowIndex *index = &buffer->rows;
  const NewlineCache *lines = &buffer->newline_cache;
  while (scan->line < lines->count &&
         lines->newline_positions[scan->line] < start)
    scan->line++;
  bool dots;
  if (scan->line == lines->count ||
      lines->newline_positions[scan->line] >= end ||
      !visibility_hides(&scan->visibility, value, &dots) ||
      !reserve((void **)&index->hidden, &index->hidden_capacity,
               index->hidden_count, sizeof(*index->hidden)))
    return;
  index->hidden[index->hidden_count++] =
      (struct HiddenLines){.start = start, .end = end};
}

static int by_hidden_start(const void *a, const void *b) {
  const struct HiddenLines *left = a, *right = b;
  return left->start < right->start ? -1 : left->start > right->start;
}

static void index_hidden_lines(Buffer *buffer) {
  RowIndex *index = &buffer->rows;
  HiddenScan scan = {.visibility = visibility_of(buffer)};
  if (!scan.visibility.used)
    return;
  newline_cache_ensure(buffer);
  Lisp invisible = symbol(&invisible_symbol, "invisible");
  overlays_visit(buffer, invisible, add_hidden, &scan);
  scan.line = 0;
  textprop_visit_property(buffer, invisible, add_hidden, &scan);
  if (!index->hidden_count)
    return;
  qsort(index->hidden, index->hidden_count, sizeof(*index->hidden),
        by_hidden_start);
  size_t kept = 1;
  for (size_t i = 1; i < index->hidden_count; i++) {
    struct HiddenLines *last = &index->hidden[kept - 1];
    if (index->hidden[i].start > last->end)
      index->hidden[kept++] = index->hidden[i];
    else if (index->hidden[i].end > last->end)
      last->end = index->hidden[i].end;
  }
  index->hidden_count = kept;
  size_t before = 0;
  for (size_t i = 0; i < kept; i++) {
    struct HiddenLines *lines = &index->hidden[i];
    lines->before = before;
    lines->count = line_index_at_pos(buffer, lines->end) -
                   line_index_at_pos(buffer, lines->start);
    before += lines->count;
  }
}

typedef struct TallScan {
  Buffer *buffer;
  float height;
} TallScan;

/* Add what is taller than plain text between START and END. */
static void add_tall(void *data, size_t start, size_t end, Lisp value) {
  TallScan *scan = data;
  RowIndex *index = &scan->buffer->rows;
  if (!lisp_is_false(value) && !textprop_face_value_is_tall(value))
    return; // Of an overlay
  while (start < end) {
    size_t next = end;
    Face *shown = get_face(
        get_face_id_and_next_change(scan->buffer, start, end, &next));
    Font *used = shown ? get_buffer_face_font(scan->buffer, shown) : NULL;
    float extra = used ? used->ascent + used->descent - scan->height : 0;
    if (next <= start)
      next = start + 1;
    if (extra > 0.5f &&
        reserve((void **)&index->tall_text, &index->tall_text_capacity,
                index->tall_text_count, sizeof(*index->tall_text)))
      index->tall_text[index->tall_text_count++] =
          (struct TallText){start, next, extra, used};
    start = next;
  }
}

static int by_start(const void *a, const void *b) {
  const struct TallText *left = a, *right = b;
  return left->start < right->start ? -1 : left->start > right->start;
}

static int by_row(const void *a, const void *b) {
  const struct TallRow *left = a, *right = b;
  return left->row < right->row ? -1 : left->row > right->row;
}

static Font *plain_font(Buffer *buffer) {
  Face *face = get_face(FACE_DEFAULT);
  return face ? get_buffer_face_font(buffer, face) : NULL;
}

/* The part that does not depend on wrapping. */
static RowIndex *index_text(Buffer *buffer) {
  RowIndex *index = &buffer->rows;
  Font *font = plain_font(buffer);
  uint64_t properties = textprop_generation(buffer);
  uint64_t faces = face_render_generation();
  Visibility visibility = visibility_of(buffer);
  if (index->spec != visibility.spec) {
    if (index->spec)
      lisp_drop(&index->spec);
    index->spec = lisp_own(visibility.spec);
    if (visibility.used) {
      textprop_touch(buffer);
      properties = textprop_generation(buffer);
      buffer->wrap_cache.valid = false;
    }
    index->valid = false;
  }
  if (index->valid && index->properties == properties &&
      index->faces == faces && index->edits == buffer->edit_serial &&
      index->font == font)
    return index;
  index->properties = properties;
  index->faces = faces;
  index->edits = buffer->edit_serial;
  index->font = font;
  index->valid = true;
  index->rows_valid = false;
  index->hidden_count = index->tall_text_count = index->tall_count = 0;

  index_hidden_lines(buffer);
  if (font) {
    TallScan scan = {buffer, font->ascent + font->descent};
    Lisp face = symbol(&face_symbol, "face");
    overlays_visit(buffer, face, add_tall, &scan);
    textprop_visit_tall_faces(buffer, add_tall, &scan);
    if (index->tall_text_count > 1) {
      qsort(index->tall_text, index->tall_text_count,
            sizeof(*index->tall_text), by_start);
      size_t kept = 1;
      for (size_t i = 1; i < index->tall_text_count; i++)
        if (index->tall_text[i].start >= index->tall_text[kept - 1].end)
          index->tall_text[kept++] = index->tall_text[i];
      index->tall_text_count = kept;
    }
  }
  return index;
}

void index_tall_text(Buffer *buffer) { (void)index_text(buffer); }

Font *font_of_text(Buffer *buffer, size_t position, Font *plain,
                   size_t *next) {
  const RowIndex *index = &buffer->rows;
  size_t low = 0, high = index->tall_text_count;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    if (index->tall_text[middle].end <= position)
      low = middle + 1;
    else
      high = middle;
  }
  *next = SIZE_MAX;
  if (low == index->tall_text_count)
    return plain;
  const struct TallText *text = &index->tall_text[low];
  *next = text->start > position ? text->start : text->end;
  return text->start > position ? plain : text->font;
}

void rows_invalidate(Buffer *buffer) {
  buffer->rows.valid = false;
  buffer->wrap_cache.valid = false;
  wm_invalidate_scroll();
}

void rows_forget(Buffer *buffer) {
  free(buffer->rows.hidden);
  free(buffer->rows.tall_text);
  free(buffer->rows.tall);
  if (buffer->rows.spec)
    lisp_drop(&buffer->rows.spec);
  buffer->rows = (RowIndex){0};
}

/// Rows

/* The row of POSITION as if no newlines were hidden. */
static size_t raw_row(const Rows *rows, size_t position) {
  return rows->truncate ? line_index_at_pos(rows->buffer, position)
                        : wrap_cache_visual_line_at(rows->buffer, position);
}

size_t row_at_position(const Rows *rows, size_t position) {
  const RowIndex *index = rows->index;
  size_t low = 0, high = index->hidden_count;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    if (index->hidden[middle].start < position)
      low = middle + 1;
    else
      high = middle;
  }
  if (!low)
    return raw_row(rows, position);
  const struct HiddenLines *lines = &index->hidden[low - 1];
  if (position <= lines->end)
    return raw_row(rows, lines->start) - lines->before;
  return raw_row(rows, position) - lines->before - lines->count;
}

size_t row_start(const Rows *rows, size_t row) {
  const RowIndex *index = rows->index;
  /* The hidden lines that start in a row above. */
  size_t low = 0, high = index->hidden_count;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    const struct HiddenLines *lines = &index->hidden[middle];
    if (raw_row(rows, lines->start) - lines->before < row)
      low = middle + 1;
    else
      high = middle;
  }
  if (low)
    row += index->hidden[low - 1].before + index->hidden[low - 1].count;
  return rows->truncate ? line_start_for_line(rows->buffer, row)
                        : wrap_cache_line_start_at(rows->buffer, row);
}

size_t rows_count(const Rows *rows) {
  const RowIndex *index = rows->index;
  size_t count = buffer_line_count(rows->buffer);
  if (!rows->truncate && rows->buffer->wrap_cache.valid)
    count += rows->buffer->wrap_cache.count;
  if (index->hidden_count) {
    const struct HiddenLines *last = &index->hidden[index->hidden_count - 1];
    count -= last->before + last->count;
  }
  return count ? count : 1;
}

/* Those that the tall text is on. */
static void index_tall_rows(const Rows *rows) {
  RowIndex *index = &rows->buffer->rows;
  uint64_t wraps = rows->truncate ? 0 : rows->buffer->wrap_cache.serial;
  if (index->rows_valid && index->truncate == rows->truncate &&
      index->wraps == wraps)
    return;
  index->rows_valid = true;
  index->truncate = rows->truncate;
  index->wraps = wraps;
  index->tall_count = 0;
  size_t hidden = 0;
  for (size_t i = 0; i < index->tall_text_count; i++) {
    const struct TallText *text = &index->tall_text[i];
    while (hidden < index->hidden_count &&
           index->hidden[hidden].end <= text->start)
      hidden++;
    if (hidden < index->hidden_count &&
        index->hidden[hidden].start <= text->start)
      continue;
    size_t row = row_at_position(rows, text->start);
    size_t last = row_at_position(rows, text->end - 1);
    for (; row <= last; row++)
      if (reserve((void **)&index->tall, &index->tall_capacity,
                  index->tall_count, sizeof(*index->tall)))
        index->tall[index->tall_count++] =
            (struct TallRow){.row = row, .extra = text->extra};
  }
  if (!index->tall_count)
    return;
  qsort(index->tall, index->tall_count, sizeof(*index->tall), by_row);
  size_t kept = 0;
  for (size_t i = 0; i < index->tall_count; i++) {
    if (kept && index->tall[kept - 1].row == index->tall[i].row)
      index->tall[kept - 1].extra =
          fmaxf(index->tall[kept - 1].extra, index->tall[i].extra);
    else
      index->tall[kept++] = index->tall[i];
  }
  index->tall_count = kept;
  float above = 0;
  for (size_t i = 0; i < kept; i++)
    index->tall[i].above = above += index->tall[i].extra;
}

Rows rows_of_lines(Buffer *buffer, float width, bool truncate) {
  Rows rows = {.buffer = buffer,
               .truncate = truncate,
               .index = index_text(buffer)};
  Font *font = rows.index->font;
  rows.height = font ? font->ascent + font->descent : 1.0f;
  if (!truncate)
    wrap_cache_ensure(buffer, width, width);
  index_tall_rows(&rows);
  return rows;
}

Rows rows_of_buffer(Buffer *buffer, float width) {
  static Lisp name;
  Lisp value = buffer_local_value(symbol(&name, "truncate-lines"), buffer);
  bool truncate = lisp_is_true(value);
  lisp_drop(&value);
  return rows_of_lines(buffer, width, truncate);
}

/* How many tall rows are above ROW. */
static size_t tall_above(const RowIndex *index, size_t row) {
  size_t low = 0, high = index->tall_count;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    if (index->tall[middle].row < row)
      low = middle + 1;
    else
      high = middle;
  }
  return low;
}

float row_top(const Rows *rows, size_t row) {
  size_t tall = tall_above(rows->index, row);
  return (float)row * rows->height +
         (tall ? rows->index->tall[tall - 1].above : 0.0f);
}

float row_height(const Rows *rows, size_t row) {
  const RowIndex *index = rows->index;
  size_t tall = tall_above(index, row);
  return rows->height + (tall < index->tall_count && index->tall[tall].row == row
                             ? index->tall[tall].extra
                             : 0.0f);
}

size_t row_at_y(const Rows *rows, float y) {
  if (y <= 0)
    return 0;
  const RowIndex *index = rows->index;
  /* The last tall row that starts at Y or above. */
  size_t low = 0, high = index->tall_count;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    const struct TallRow *tall = &index->tall[middle];
    if ((float)tall->row * rows->height + tall->above - tall->extra <=
        y + 0.01f)
      low = middle + 1;
    else
      high = middle;
  }
  if (!low)
    return (size_t)((y + 0.01f) / rows->height);
  const struct TallRow *tall = &index->tall[low - 1];
  size_t row = (size_t)fmaxf((y + 0.01f - tall->above) / rows->height, 0.0f);
  return row > tall->row ? row : tall->row;
}

/// Inside of a row

TextLayout text_layout(Buffer *buffer) {
  static Lisp name;
  Lisp value = buffer_local_value(symbol(&name, "tab-width"), buffer);
  int tab = lisp_is_integer(value) ? lisp_to_int(value) : 0;
  lisp_drop(&value);
  Font *font = plain_font(buffer);
  float column = font ? character_width(font, ' ') : 1.0f;
  return (TextLayout){.buffer = buffer,
                      .column = column,
                      .tab = column * (float)(tab > 0 ? tab : 8),
                      .replaced = display_strings_present(buffer)};
}

float tab_advance(const TextLayout *layout, float x) {
  /* A tab at a stop goes to the next one. */
  return (floorf(x / layout->tab + 0.01f) + 1.0f) * layout->tab - x;
}

/* The width that the `display' property (space ...) gives a tab. */
static bool space_advance(const TextLayout *layout, Lisp display, float x,
                          float *advance) {
  static Lisp space, align_to, width;
  if (!lisp_is_pair(display) ||
      lisp_car_borrowed(display) != symbol(&space, "space"))
    return false;
  for (Lisp rest = lisp_cdr_borrowed(display);
       lisp_is_pair(rest) && lisp_is_pair(lisp_cdr_borrowed(rest));
       rest = lisp_cdr_borrowed(lisp_cdr_borrowed(rest))) {
    Lisp key = lisp_car_borrowed(rest);
    Lisp value = lisp_car_borrowed(lisp_cdr_borrowed(rest));
    if (!lisp_is_number(value))
      continue;
    if (key == symbol(&align_to, ":align-to")) {
      *advance = fmaxf((float)lisp_to_double(value) - x, 0.0f);
      return true;
    }
    if (key == symbol(&width, ":width")) {
      *advance = (float)lisp_to_double(value) * layout->column;
      return true;
    }
  }
  return false;
}

float text_advance(const TextLayout *layout, size_t position, uint32_t c,
                   Font *font, float x) {
  float advance;
  if (layout->replaced) {
    static Lisp display;
    if (display_string_at(layout->buffer, position, font, &advance))
      return advance;
    if (c == '\t' &&
        space_advance(layout,
                      char_property_at(layout->buffer, position,
                                       symbol(&display, "display")),
                      x, &advance))
      return advance;
  }
  if (c == '\t')
    return tab_advance(layout, x);
  if (c < ' ' || c == 127) // Shown as ^X
    return character_width(font, '^') +
           character_width(font, c == 127 ? '?' : c + 64);
  Character *info = font_get_character(font, c);
  return info ? info->ax : 0.0f;
}

typedef struct RowWalk {
  const Rows *rows;
  size_t start, end; // Without the newline
  bool wrapped;      // The text goes on in the next row
} RowWalk;

static RowWalk row_walk(const Rows *rows, size_t row) {
  Buffer *buffer = rows->buffer;
  size_t first = buffer_begin(buffer), last = buffer_end(buffer);
  size_t start = row_start(rows, row);
  size_t end = row + 1 < rows_count(rows) ? row_start(rows, row + 1)
                                          : rope_char_length(buffer->rope);
  RowWalk walk = {.rows = rows,
                  .start = start < first  ? first
                           : start > last ? last
                                          : start,
                  .end = end < last ? end : last};
  if (end <= last && end > walk.start &&
      row + 1 < rows_count(rows)) {
    if (rope_char_at(buffer->rope, end - 1) == '\n')
      walk.end--;
    else
      walk.wrapped = true;
  }
  return walk;
}

/* Go from the start of the row to LIMIT, or to where X is.  Returns the
 * position and sets X to where that is. */
static size_t walk_row(const RowWalk *walk, size_t limit, float *goal,
                       bool nearest) {
  Buffer *buffer = walk->rows->buffer;
  Visibility visibility = visibility_of(buffer);
  TextLayout layout = text_layout(buffer);
  Font *plain = walk->rows->index->font, *font = plain;
  size_t at = walk->start, look = at, run_end = at;
  size_t hidden = SIZE_MAX; // The start of what is hidden before AT
  float x = 0.0f, wanted = *goal, tail_x = 0.0f;
  int scale = buffer_text_scale_amount(buffer);
  rope_iter_t text;
  rope_iter_init(&text, buffer->rope, at);
  uint32_t c;
  while (at < walk->end && at < limit) {
    if (visibility.used && at >= look) {
      bool dots;
      size_t end = hidden_end(&visibility, at, &dots);
      if (end > at) {
        float width = dots ? ellipsis_width(buffer, font) : 0.0f;
        if (limit < end ||
            (width > 0 && (nearest ? x + width * 0.5f >= wanted
                                   : x + width > wanted)))
          break;
        hidden = at;
        tail_x = x;
        x += width;
        at = look = end;
        rope_iter_destroy(&text);
        rope_iter_init(&text, buffer->rope, at);
        continue;
      }
      look = next_hidden(&visibility, at, walk->end);
    }
    if (!rope_iter_next_char(&text, &c))
      break;
    if (at >= run_end) {
      Face *face =
          get_face(get_face_id_and_next_change(buffer, at, walk->end,
                                               &run_end));
      font = face ? get_face_font_at_scale(face, scale) : plain;
      if (!font)
        font = plain;
      if (run_end <= at)
        run_end = at + 1;
    }
    float width = text_advance(&layout, at, c, font, x);
    if (nearest ? x + width * 0.5f >= wanted : x + width > wanted)
      break;
    x += width;
    at++;
    hidden = SIZE_MAX;
  }
  rope_iter_destroy(&text);
  if (at >= walk->end && limit > walk->end && wanted < INFINITY) {
    if (hidden != SIZE_MAX) {
      at = hidden;
      x = tail_x;
    } else if (walk->wrapped && walk->end > walk->start) {
      at = walk->end - 1;
    }
  }
  *goal = x;
  return at;
}

float row_x_of(const Rows *rows, size_t position) {
  if (!rows->index->font)
    return 0.0f;
  RowWalk walk = row_walk(rows, row_at_position(rows, position));
  float x = INFINITY;
  (void)walk_row(&walk, position, &x, false);
  return x;
}

size_t row_position_at(const Rows *rows, size_t row, float x, bool nearest) {
  RowWalk walk = row_walk(rows, row);
  return rows->index->font ? walk_row(&walk, SIZE_MAX, &x, nearest)
                           : walk.start;
}

bool rows_are_plain(Buffer *buffer) {
  return !buffer->rows.hidden_count && !buffer->rows.tall_text_count &&
         !buffer->overlays.count && !buffer->props.tall_faces;
}

/// Ends

size_t rows_first(const Rows *rows) {
  size_t start = buffer_begin(rows->buffer);
  return start ? row_at_position(rows, start) : 0;
}

size_t rows_last(const Rows *rows) {
  return rows->buffer->narrow_tail
             ? row_at_position(rows, buffer_end(rows->buffer))
             : rows_count(rows) - 1;
}
