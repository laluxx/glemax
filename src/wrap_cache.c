/* Where the lines of a buffer continue on another screen line.
 *
 * The breaks of a line depend on nothing outside it, so an edit recomputes
 * those of the lines it touched and moves the later ones along. */
#include "buffer.h"
#include "faces.h"
#include "trace.h"
#include "wrap_index.h"
#include <stdlib.h>
#include <string.h>

typedef struct {
  size_t *positions;
  size_t count;
  size_t capacity;
} Breaks;

static bool add_break(Breaks *breaks, size_t position) {
  if (breaks->count == breaks->capacity) {
    size_t capacity = breaks->capacity ? breaks->capacity * 2 : 256;
    size_t *grown = realloc(breaks->positions, capacity * sizeof(*grown));
    if (!grown)
      return false;
    breaks->positions = grown;
    breaks->capacity = capacity;
  }
  breaks->positions[breaks->count++] = position;
  return true;
}

/* How many bytes the line AT takes, with its end, if it is plain text that
 * surely fits in MOST characters; else 0. */
static size_t short_line(const char *at, const char *end, size_t most) {
  size_t room = (size_t)(end - at);
  const char *stop = memchr(at, '\n', room <= most ? room : most + 1);
  if (!stop)
    return 0;
  unsigned char odd = 0;
  for (const char *c = at; c < stop; c++)
    odd |= (unsigned char)((unsigned char)*c - ' ') > '~' - ' ';
  return odd ? 0 : (size_t)(stop - at) + 1;
}

static const char *skip_characters(const char *at, const char *end,
                                   size_t count) {
  for (; count > 0 && at < end; count--)
    do
      at++;
    while (at < end && ((unsigned char)*at & 0xC0) == 0x80);
  return at;
}

/* Add the breaks between START, the beginning of a line, and END.  With WORDS
 * they are after a space if there is one in the row; spaces that do not fit
 * stay at its end. */
static bool find_breaks(Buffer *buffer, Font *plain, float width, size_t start,
                        size_t end, bool words, Breaks *breaks) {
  float ascii[128], widest = 1.0f;
  for (uint32_t c = ' '; c < 128; c++) {
    Character *info = font_get_character(plain, c);
    ascii[c] = info ? info->ax : 0.0f;
    if (c < 127 && ascii[c] > widest)
      widest = ascii[c];
  }
  size_t surely_fit = width > widest ? (size_t)(width / widest) - 1 : 0;
  index_tall_text(buffer);
  Visibility visibility = visibility_of(buffer);
  TextLayout layout = text_layout(buffer);
  Font *font = plain;
  size_t font_end = start, look = visibility.used ? start : SIZE_MAX;
  float x = 0.0f, word_x = 0.0f;
  size_t word = SIZE_MAX; // The first after the last space of the row
  size_t first_byte = rope_char_to_byte(buffer->rope, start);
  size_t length = rope_char_to_byte(buffer->rope, end) - first_byte;
  char *text = malloc(length + 1);
  if (!text)
    return false;
  rope_copy_bytes(buffer->rope, first_byte, length, text, length);
  const char *next = text, *text_end = text + length;
  bool ok = true;
  for (size_t at = start; ok && at < end; at++) {
    if (at >= look) {
      bool dots;
      size_t visible = hidden_end(&visibility, at, &dots);
      if (visible > at) {
        if (dots)
          x += ellipsis_width(buffer, font);
        next = skip_characters(next, text_end, visible - at);
        at = visible;
        if (at >= end)
          break;
      }
      look = next_hidden(&visibility, at, end);
    }
    if (at >= font_end)
      font = font_of_text(buffer, at, plain, &font_end);
    if (x == 0.0f && font == plain && !layout.replaced) {
      size_t limit = font_end < look ? font_end : look;
      size_t line = short_line(next, text_end, surely_fit);
      if (line && at + line <= limit) {
        next += line;
        at += line - 1;
        word = SIZE_MAX;
        continue;
      }
    }
    if (next >= text_end)
      break;
    size_t bytes = 1;
    uint32_t character = (unsigned char)*next;
    if (character >= 0x80)
      character = utf8_decode(next, (size_t)(text_end - next), &bytes);
    next += bytes ? bytes : 1;
    if (character == '\n') {
      x = 0.0f;
      word = SIZE_MAX;
      continue;
    }
    float advance = character >= ' ' && character < 127 && !layout.replaced &&
                            font == plain
                        ? ascii[character]
                        : text_advance(&layout, at, character, font, x);
    bool space = words && (character == ' ' || character == '\t');
    if (x + advance > width && !space) {
      bool before = word != SIZE_MAX && word <= at;
      ok = add_break(breaks, before ? word : at);
      x = before ? x - word_x : 0.0f;
      word = SIZE_MAX;
      if (ok && x > 0.0f && x + advance > width) { // Nor does the word fit
        ok = add_break(breaks, at);
        x = 0.0f;
      }
      if (character == '\t')
        advance = tab_advance(&layout, 0.0f);
    }
    x += advance;
    if (space) {
      word = at + 1;
      word_x = x;
    }
  }
  free(text);
  return ok;
}

void wrap_cache_invalidate(Buffer *buffer) {
  buffer->wrap_cache.valid = false;
  buffer->wrap_cache.count = 0;
  buffer->wrap_cache.serial++;
}

void wrap_cache_ensure(Buffer *buffer, float window_width, float max_x) {
  TRACE_SCOPE(TRACE_WRAP_CACHE);
  Face *face = get_face(FACE_DEFAULT);
  Font *font = face ? get_buffer_face_font(buffer, face) : NULL;
  WrapCache *cache = &buffer->wrap_cache;
  static Lisp name;
  Lisp value =
      buffer_local_value(lisp_cached_symbol(&name, "word-wrap"), buffer);
  bool words = lisp_is_true(value);
  lisp_drop(&value);
  if (!font || (cache->valid && cache->cached_window_width == window_width &&
                cache->cached_font == font && cache->words == words))
    return;
  Breaks breaks = {cache->wrap_positions, 0, cache->capacity};
  cache->valid = find_breaks(buffer, font, max_x, 0,
                             rope_char_length(buffer->rope), words, &breaks);
  cache->words = words;
  cache->wrap_positions = breaks.positions;
  cache->capacity = breaks.capacity;
  cache->count = cache->valid ? breaks.count : 0;
  cache->cached_window_width = window_width;
  cache->cached_font = font;
  cache->serial++;
}

static size_t first_at_or_after(const WrapCache *cache, size_t position) {
  size_t low = 0, high = cache->count;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    if (cache->wrap_positions[middle] < position)
      low = middle + 1;
    else
      high = middle;
  }
  return low;
}

void wrap_cache_apply_edit(Buffer *buffer, size_t position, size_t deleted,
                           size_t inserted) {
  WrapCache *cache = &buffer->wrap_cache;
  if (!cache->valid)
    return;
  /* Fonts and faces may have changed since; do not use a stale pointer. */
  Face *face = get_face(FACE_DEFAULT);
  if (!face || get_buffer_face_font(buffer, face) != cache->cached_font) {
    wrap_cache_invalidate(buffer);
    return;
  }
  Visibility visibility = visibility_of(buffer);
  size_t start = visible_line_start(&visibility, position);
  size_t end = visible_next_line(&visibility, position + inserted);
  cache->serial++;
  Breaks breaks = {0};
  if (!find_breaks(buffer, cache->cached_font, cache->cached_window_width,
                   start, end, cache->words, &breaks)) {
    free(breaks.positions);
    wrap_cache_invalidate(buffer);
    return;
  }

  size_t first = first_at_or_after(cache, start);
  size_t after = first_at_or_after(cache, end - inserted + deleted);
  size_t rest = cache->count - after;
  size_t count = first + breaks.count + rest;
  if (count > cache->capacity) {
    size_t capacity = count + count / 2;
    size_t *grown =
        realloc(cache->wrap_positions, capacity * sizeof(*grown));
    if (!grown) {
      free(breaks.positions);
      wrap_cache_invalidate(buffer);
      return;
    }
    cache->wrap_positions = grown;
    cache->capacity = capacity;
  }
  size_t *moved = cache->wrap_positions + first + breaks.count;
  if (rest)
    memmove(moved, cache->wrap_positions + after, rest * sizeof(*moved));
  if (inserted != deleted)
    for (size_t i = 0; i < rest; i++)
      moved[i] = moved[i] - deleted + inserted;
  if (breaks.count)
    memcpy(cache->wrap_positions + first, breaks.positions,
           breaks.count * sizeof(*breaks.positions));
  cache->count = count;
  free(breaks.positions);
}

size_t wrap_cache_next_break(const Buffer *buffer, size_t position) {
  const WrapCache *cache = &buffer->wrap_cache;
  size_t next = cache->valid ? first_at_or_after(cache, position + 1)
                             : cache->count;
  return next < cache->count ? cache->wrap_positions[next] : SIZE_MAX;
}

/* The screen line of POSITION, counting from 0. */
size_t wrap_cache_visual_line_at(Buffer *buffer, size_t position) {
  const WrapCache *cache = &buffer->wrap_cache;
  newline_cache_ensure(buffer);
  return wrap_index_visual_line_at(
      buffer->newline_cache.newline_positions, buffer->newline_cache.count,
      cache->wrap_positions, cache->valid ? cache->count : 0, position);
}

size_t wrap_cache_line_start_at(Buffer *buffer, size_t visual_line) {
  const WrapCache *cache = &buffer->wrap_cache;
  newline_cache_ensure(buffer);
  return wrap_index_line_start(
      buffer->newline_cache.newline_positions, buffer->newline_cache.count,
      cache->wrap_positions, cache->valid ? cache->count : 0, visual_line);
}
