/* The mode line, after `display_mode_element' and `decode_mode_spec' of Emacs.
 *
 * A construct is expanded into plain text and a list of runs carrying what
 * `:propertize' said about it: face, highlighting, help and mouse commands.
 * Each window keeps its last expansion and reuses it until something it can
 * show has changed. */
#include "modeline.h"
#include "faces.h"
#include "frame.h"
#include "interpret.h"
#include "lisp.h"
#include "string_props.h"
#include "textprop.h"
#include <ctype.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

enum { MAX_DEPTH = 100, SPEC_BYTES = 512 };

/* What the enclosing `:propertize' forms say.  The Lisp values are borrowed. */
typedef struct Properties {
  int face_id; // -1 for none
  int mouse_face_id;
  Lisp help_echo;
  Lisp map;
} Properties;

static const Properties no_properties = {.face_id = -1, .mouse_face_id = -1};

typedef struct Ctx {
  ModeLineText *out;
  size_t capacity;
  size_t span_capacity;
  Window *window;
  Buffer *buffer;
  size_t point;
  size_t tab_width;
  bool string_target; // For `format-mode-line' instead of the screen
} Ctx;

/// Output

static bool reserve(Ctx *ctx, size_t extra) {
  size_t needed = ctx->out->length + extra + 1;
  if (needed <= ctx->capacity)
    return true;
  size_t capacity = ctx->capacity ? ctx->capacity : 256;
  while (capacity < needed)
    capacity *= 2;
  char *text = realloc(ctx->out->text, capacity);
  if (!text)
    return false;
  ctx->out->text = text;
  ctx->capacity = capacity;
  return true;
}

static void add_span(Ctx *ctx, size_t start, size_t end,
                     const Properties *properties) {
  if (end <= start || (properties->face_id < 0 &&
                       properties->mouse_face_id < 0 &&
                       !properties->help_echo && !properties->map))
    return;
  ModeLineText *out = ctx->out;
  if (out->span_count) {
    ModeLineSpan *last = &out->spans[out->span_count - 1];
    if (last->end == start && last->face_id == properties->face_id &&
        last->mouse_face_id == properties->mouse_face_id &&
        last->help_echo == properties->help_echo &&
        last->map == properties->map) {
      last->end = end;
      return;
    }
  }
  if (out->span_count == ctx->span_capacity) {
    size_t capacity = ctx->span_capacity ? ctx->span_capacity * 2 : 16;
    ModeLineSpan *spans = realloc(out->spans, capacity * sizeof(*spans));
    if (!spans)
      return;
    out->spans = spans;
    ctx->span_capacity = capacity;
  }
  out->spans[out->span_count++] = (ModeLineSpan){
      .start = start,
      .end = end,
      .face_id = properties->face_id,
      .mouse_face_id = properties->mouse_face_id,
      .help_echo =
          properties->help_echo ? lisp_own(properties->help_echo) : NULL,
      .map = properties->map ? lisp_own(properties->map) : NULL,
  };
}

/* Append LENGTH bytes of TEXT, at most PRECISION characters if that is
 * positive, padded with spaces to FIELD_WIDTH.  Return the characters added. */
static int emit(Ctx *ctx, const char *text, size_t length, int field_width,
                int precision, const Properties *properties) {
  int count = 0;
  size_t bytes = 0;
  while (bytes < length && (precision <= 0 || count < precision)) {
    bytes++;
    while (bytes < length && ((unsigned char)text[bytes] & 0xC0) == 0x80)
      bytes++;
    count++;
  }
  int padding = field_width > count ? field_width - count : 0;
  if (!reserve(ctx, bytes + (size_t)padding))
    return 0;
  size_t start = ctx->out->length;
  char *end = ctx->out->text + start;
  for (size_t i = 0; i < bytes; i++) // A mode line is a single line
    end[i] = !ctx->string_target && (text[i] == '\n' || text[i] == '\t') ? ' ' : text[i];
  memset(end + bytes, ' ', (size_t)padding);
  end[bytes + (size_t)padding] = '\0';
  ctx->out->length += bytes + (size_t)padding;
  add_span(ctx, start, ctx->out->length, properties);
  return count + padding;
}

/// Frame rate

static double fps_seconds;
static uint32_t fps_frames;
static float fps_display_value;

/* Frames are only drawn when something changes, so this is how many could be
 * drawn in a second. */
void modeline_note_frame(double seconds) {
  static double shown_at;
  fps_seconds += seconds;
  fps_frames++;
  double now = getTime();
  if (now - shown_at < 0.25 || fps_seconds <= 0.0)
    return;
  fps_display_value = (float)((double)fps_frames / fps_seconds);
  fps_seconds = 0.0;
  fps_frames = 0;
  shown_at = now;
}

float modeline_fps_value(void) { return fps_display_value; }

static int modeline_fps_face_id(void) {
  float fps = modeline_fps_value();
  if (fps >= 120.0f)
    return FACE_SUCCESS;
  if (fps >= 30.0f)
    return FACE_WARNING;
  return FACE_ERROR;
}

/// Values

static bool named(Lisp value, const char *name) {
  return lisp_is_symbol(value) && strcmp(lisp_symbol_name(value), name) == 0;
}

/* The owned value SYMBOL has in the buffer shown, or NULL if it has none. */
static Lisp symbol_value(Ctx *ctx, Lisp symbol) {
  if (local_variable_p(symbol, ctx->buffer))
    return buffer_local_value(symbol, ctx->buffer);
  bool found = false;
  Lisp value = lisp_lookup(lisp_symbol_name(symbol), &found);
  if (!found)
    lisp_drop(&value);
  return found ? value : NULL;
}

/* Whether SYMBOL's value is non-nil.  Functions and variables share their
 * names here, so a minor mode's own name is bound to its command; the state is
 * in MODE--enabled, or in the buffer's list of active modes. */
static bool symbol_true(Ctx *ctx, Lisp symbol) {
  Lisp value = symbol_value(ctx, symbol);
  if (!value)
    return false;
  bool truth = lisp_is_true(value);
  if (lisp_is_procedure(value)) {
    char name[256];
    snprintf(name, sizeof(name), "%s--enabled", lisp_symbol_name(symbol));
    Lisp state_symbol = lisp_symbol(name);
    Lisp state = symbol_value(ctx, state_symbol);
    truth = state ? lisp_is_true(state)
                  : minor_mode_active_p(symbol, ctx->buffer);
    lisp_drop(&state);
    lisp_drop(&state_symbol);
  }
  lisp_drop(&value);
  return truth;
}

/// %-constructs

static size_t current_column_of(Ctx *ctx) {
  Buffer *buf = ctx->buffer;
  size_t pos = ctx->point;
  size_t ls = line_at_char(buf, pos); // char pos of line start (buffer.c)
  size_t col = 0;
  size_t tw = ctx->tab_width;

  rope_iter_t iter;
  rope_iter_init(&iter, buf->rope, ls);
  uint32_t ch;
  size_t i = ls;
  while (i < pos && rope_iter_next_char(&iter, &ch)) {
    col = (ch == '\t') ? ((col / tw) + 1) * tw : col + 1;
    i++;
  }
  rope_iter_destroy(&iter);
  return col;
}

static int percent99(size_t part, size_t whole) {
  if (!whole)
    return 0;
  int percent = (int)(((double)whole - 1 + 100.0 * (double)part) / (double)whole);
  return percent < 99 ? percent : 99;
}

/* SIZE scaled to three digits and a power letter, like 1.2k. */
static void human_readable(char *text, size_t capacity, int width,
                           size_t size) {
  static const char power[] = "\0kMGTPEZYRQ";
  int exponent = 0;
  size_t quotient = size, remainder = 0;
  while (quotient >= 1000) {
    remainder = quotient % 1000;
    quotient /= 1000;
    exponent++;
  }
  int tenths = -1;
  if (exponent && quotient <= 9) {
    tenths = (int)((remainder + 50) / 100);
    if (tenths == 10) {
      quotient++;
      tenths = quotient == 10 ? -1 : 0;
    }
  } else if (exponent && remainder >= 500 && ++quotient == 1000) {
    quotient = 1;
    exponent++;
    tenths = 0;
  }
  char number[32];
  if (tenths >= 0)
    snprintf(number, sizeof(number), "%zu.%d", quotient, tenths);
  else
    snprintf(number, sizeof(number), "%zu", quotient);
  snprintf(text, capacity, "%*s%.1s", width, number, &power[exponent]);
}

static bool remote_directory(Buffer *buffer) {
  Lisp symbol = lisp_symbol("default-directory");
  Lisp directory = buffer_local_value(symbol, buffer);
  lisp_drop(&symbol);
  bool remote = false;
  if (lisp_is_string(directory)) { // /METHOD:HOST:FILE
    const char *name = lisp_c_string(directory);
    size_t method = name[0] == '/' ? strspn(name + 1, "abcdefghijklmnopqrstuvwxyz0123456789") : 0;
    remote = method > 1 && name[method + 1] == ':';
  }
  lisp_drop(&directory);
  return remote;
}

static const char *window_position(Ctx *ctx, char spec, char *text,
                                   size_t capacity) {
  size_t top = 0, bottom = 0;
  window_visible_range(ctx->window, ctx->buffer, &top, &bottom);
  size_t begin = buffer_begin(ctx->buffer);
  size_t size = buffer_end(ctx->buffer) - begin;
  top -= begin;
  bottom -= begin;
  bool at_top = top == 0, at_bottom = bottom >= size;
  if (at_top && at_bottom)
    return spec == 'q' ? "All   " : "All";
  switch (spec) {
  case 'o':
    if (at_top || at_bottom)
      return at_top ? "Top" : "Bottom";
    snprintf(text, capacity, "%2d%%", percent99(top, top + (size - bottom)));
    break;
  case 'p':
    if (at_top || at_bottom)
      return at_bottom ? "Bottom" : "Top";
    snprintf(text, capacity, "%2d%%", percent99(top, size));
    break;
  case 'P':
    if (at_bottom)
      return "Bottom";
    snprintf(text, capacity, at_top ? "Top%2d%%" : "%2d%%",
             percent99(bottom, size));
    break;
  default: {
    int first = at_top ? 0 : percent99(top, size);
    int last = at_bottom ? 100 : percent99(bottom, size);
    if (first == last)
      snprintf(text, capacity, "%d%%", first);
    else
      snprintf(text, capacity, "%d-%d%%", first, last);
  }
  }
  return text;
}

static int text_scale(Buffer *buffer) {
  static Lisp symbol = 0;
  Lisp amount = buffer_local_value(
      lisp_cached_symbol(&symbol, "text-scale-mode-amount"), buffer);
  int scale = lisp_is_integer(amount) ? lisp_to_int(amount) : 0;
  lisp_drop(&amount);
  scale += lisp_get_int("global-text-scale-mode-amount", 0);
  return scale < GLEMAX_TEXT_SCALE_MIN   ? GLEMAX_TEXT_SCALE_MIN
         : scale > GLEMAX_TEXT_SCALE_MAX ? GLEMAX_TEXT_SCALE_MAX
                                         : scale;
}

/* Expansion of %SPEC, in TEXT or static.  Numbers are aligned to the right in
 * WIDTH. */
static const char *decode_spec(Ctx *ctx, char spec, int width, char *text,
                               size_t capacity) {
  Buffer *buffer = ctx->buffer;
  switch (spec) {
  case '%':
    return "%";
  case '*':
    return buffer->read_only ? "%" : buffer->modified ? "*" : "-";
  case '+':
    return buffer->modified ? "*" : buffer->read_only ? "%" : "-";
  case '&':
    return buffer->modified ? "*" : "-";
  case 'b':
    return buffer->name ? buffer->name : "";
  case 'f':
    return buffer->filename ? buffer->filename : "";
  case 'F':
    snprintf(text, capacity, "F%llu",
             (unsigned long long)frame_number(frame_of_window(ctx->window)));
    return text;
  case 'l':
    snprintf(text, capacity, "%*zu", width,
             (size_t)count_lines(buffer, buffer_begin(buffer), ctx->point) + 1);
    return text;
  case 'c':
  case 'C':
    snprintf(text, capacity, "%*zu", width,
             current_column_of(ctx) + (spec == 'C'));
    return text;
  case 'i':
    snprintf(text, capacity, "%*zu", width, (buffer_end(buffer) - buffer_begin(buffer)));
    return text;
  case 'I':
    human_readable(text, capacity, width, (buffer_end(buffer) - buffer_begin(buffer)));
    return text;
  case 'o':
  case 'p':
  case 'P':
  case 'q':
    return window_position(ctx, spec, text, capacity);
  case 'm': {
    static Lisp symbol = 0;
    Lisp name =
        buffer_local_value(lisp_cached_symbol(&symbol, "mode-name"), buffer);
    if (lisp_is_string(name))
      snprintf(text, capacity, "%s", lisp_c_string(name));
    else
      text[0] = '\0';
    lisp_drop(&name);
    return text;
  }
  case 's':
    return "no process"; // Buffers have none
  case '@':
    return remote_directory(buffer) ? "@" : "-";
  case 'z':
    return "U"; // All text is UTF-8 with
  case 'Z':
    return "U:"; // line feeds
  case '-': {
    if (ctx->string_target)
      return "--";
    // Enough to reach the edge, where drawing stops
    size_t columns = capacity - 1;
    memset(text, '-', columns);
    text[columns] = '\0';
    return text;
  }
  case 'n':
    return buffer_narrowed(buffer) ? " Narrow" : "";
  default: // Among them %[ and %]: no recursive editing
    return "";
  }
}

/// Constructs

static int element(Ctx *ctx, int depth, int field_width, int precision,
                   Lisp construct, const Properties *properties);

static int expand_string(Ctx *ctx, int depth, int field_width, int precision,
                         const char *text, const Properties *properties) {
  int n = 0;
  while (*text && (precision <= 0 || n < precision)) {
    size_t plain = strcspn(text, "%");
    int remaining = precision <= 0 ? 0 : precision - n;
    if (plain) {
      n += emit(ctx, text, plain, 0, remaining, properties);
      text += plain;
      continue;
    }
    text++;
    int field = 0;
    for (; isdigit((unsigned char)*text); text++)
      if (field < SPEC_BYTES)
        field = field * 10 + (*text - '0');
    if (!*text)
      break;
    // Don't pad beyond the total padding allowed
    if (field_width - n > 0 && field > field_width - n)
      field = field_width - n;
    if (field >= SPEC_BYTES)
      field = SPEC_BYTES - 1;

    char buffer[SPEC_BYTES];
    if (*text == 'M') {
      Lisp symbol = lisp_symbol("global-mode-string");
      Lisp value = symbol_value(ctx, symbol);
      lisp_drop(&symbol);
      if (value)
        n += element(ctx, depth, field, remaining, value, properties);
      lisp_drop(&value);
    } else if (strncmp(text, "fps", 3) == 0) { // Frames per second
      Properties colored = *properties;
      colored.face_id = modeline_fps_face_id();
      snprintf(buffer, sizeof(buffer), "%*.0f", field, modeline_fps_value());
      n += emit(ctx, buffer, strlen(buffer), 0, remaining, &colored);
      ctx->out->shows_fps = true;
      text += 2;
    } else if (strncmp(text, "ts", 2) == 0) { // Text scale
      int scale = text_scale(ctx->buffer);
      if (scale)
        snprintf(buffer, sizeof(buffer), "(%+d)", scale);
      else
        buffer[0] = '\0';
      n += emit(ctx, buffer, strlen(buffer), field, remaining, properties);
      text++;
    } else {
      const char *value =
          decode_spec(ctx, *text, field, buffer, sizeof(buffer));
      n += emit(ctx, value, strlen(value), field, remaining, properties);
    }
    text++;
  }
  return n;
}

/* Add the plist to PROPERTIES.  An inner face goes over the outer one, and
 * the other properties replace those outside. */
static Properties propertize(const Properties *outer, Lisp plist,
                             int *min_width) {
  Properties properties = *outer;
  while (lisp_is_pair(plist) && lisp_is_pair(lisp_cdr_borrowed(plist))) {
    Lisp key = lisp_car_borrowed(plist);
    plist = lisp_cdr_borrowed(plist);
    Lisp value = lisp_car_borrowed(plist);
    plist = lisp_cdr_borrowed(plist);
    if (named(key, "face")) {
      int ids[] = {textprop_face_value_id(value), outer->face_id};
      if (ids[0] >= 0)
        properties.face_id = ids[1] >= 0 ? merged_face_id(ids, 2) : ids[0];
    } else if (named(key, "mouse-face"))
      properties.mouse_face_id = textprop_face_value_id(value);
    else if (named(key, "help-echo"))
      properties.help_echo = value;
    else if (named(key, "local-map") || named(key, "keymap"))
      properties.map = value;
    else if (named(key, "display") && lisp_is_pair(value) &&
             named(lisp_car_borrowed(value), "min-width")) {
      Lisp width = lisp_cdr_borrowed(value); // (min-width (COLUMNS))
      while (lisp_is_pair(width))
        width = lisp_car_borrowed(width);
      if (lisp_is_number(width))
        *min_width = (int)lisp_to_double(width);
    }
  }
  return properties;
}

static int element(Ctx *ctx, int depth, int field_width, int precision,
                   Lisp construct, const Properties *properties);

/* (space :align-to COLUMN) */
static bool align_to(Ctx *ctx, Lisp display) {
  if (!lisp_is_pair(display) || !named(lisp_car_borrowed(display), "space"))
    return false;
  Lisp rest = lisp_cdr_borrowed(display);
  if (!lisp_is_pair(rest) || !named(lisp_car_borrowed(rest), ":align-to") ||
      !lisp_is_pair(lisp_cdr_borrowed(rest)))
    return false;
  Lisp column = lisp_car_borrowed(lisp_cdr_borrowed(rest));
  int target = lisp_is_number(column) ? (int)lisp_to_double(column) : 0;
  int used = ctx->out->text ? (int)lisp_string_characters(ctx->out->text,
                                                          ctx->out->length)
                            : 0;
  if (!used)
    ctx->out->from_text = true;
  if (target > used)
    emit(ctx, "", 0, target - used, 0, &no_properties);
  return true;
}

/* A string whose parts have text properties. */
static int expand_propertied(Ctx *ctx, int depth, int field_width,
                             int precision, Lisp string, bool literal,
                             const Properties *properties) {
  static Lisp display_name;
  lisp_cached_symbol(&display_name, "display");
  const char *text = lisp_c_string(string);
  size_t bytes = strlen(text), length = lisp_string_characters(text, bytes);
  int n = 0;
  for (size_t at = 0, next; at < length && (precision <= 0 || n < precision);
       at = next) {
    Buffer *opened = string_props_open(string, false);
    Lisp list = textprop_list_at(opened, at);
    Lisp display = lisp_own(textprop_get(opened, at, display_name));
    next = textprop_next_change(opened, at);
    string_props_close();
    if (next <= at)
      next = length;
    int ignored = 0;
    Properties inner = propertize(properties, list, &ignored);
    size_t from = lisp_string_byte_offset(text, bytes, at);
    size_t to = lisp_string_byte_offset(text, bytes, next);
    int remaining = precision <= 0 ? 0 : precision - n;
    if (lisp_is_string(display)) {
      const char *shown = lisp_c_string(display);
      n += emit(ctx, shown, strlen(shown), 0, remaining, &inner);
    } else if (!align_to(ctx, display)) {
      char *part = strndup(text + from, to - from);
      n += literal ? emit(ctx, part, to - from, 0, remaining, &inner)
                   : expand_string(ctx, depth, 0, remaining, part, &inner);
      free(part);
    }
    lisp_drop(&display);
    lisp_drop(&list);
  }
  (void)field_width;
  return n;
}

/* Text after this point is aligned to the right edge. */
static void align_right(Ctx *ctx) {
  ctx->out->align_right_at = ctx->out->length;
  ctx->out->aligns_right = true;
  if (ctx->string_target)
    emit(ctx, " ", 1, 0, 0, &no_properties);
}

static int cons_element(Ctx *ctx, int depth, int field_width, int precision,
                        Lisp list, const Properties *properties) {
  Lisp car = lisp_car_borrowed(list);
  Lisp rest = lisp_cdr_borrowed(list);
  if (named(car, ":eval")) {
    if (!lisp_is_pair(rest))
      return 0;
    Lisp value = interpret_mode_line_form(lisp_car_borrowed(rest));
    /* The expansion outlives VALUE, but its spans own what they refer to. */
    int n = element(ctx, depth, field_width, precision, value, properties);
    lisp_drop(&value);
    return n;
  }
  if (named(car, ":propertize")) {
    if (!lisp_is_pair(rest))
      return 0;
    int min_width = 0;
    Properties inner =
        propertize(properties, lisp_cdr_borrowed(rest), &min_width);
    if (min_width > field_width)
      field_width = min_width;
    return element(ctx, depth, field_width, precision, lisp_car_borrowed(rest),
                   &inner);
  }
  if (lisp_nil_p(car) || lisp_is_symbol(car)) { // (SYMBOL THEN ELSE)
    if (!lisp_is_pair(rest))
      return emit(ctx, "*invalid*", 9, field_width, precision, properties);
    if (lisp_nil_p(car) || !symbol_true(ctx, car))
      rest = lisp_cdr_borrowed(rest);
    return element(ctx, depth, field_width, precision,
                   lisp_is_pair(rest) ? lisp_car_borrowed(rest) : LISP_NIL,
                   properties);
  }
  if (lisp_is_integer(car)) { // (WIDTH REST...)
    int limit = lisp_to_int(car);
    if (limit < 0)
      precision = precision <= 0 || -limit < precision ? -limit : precision;
    else if (limit > 0) {
      if (precision > 0 && precision < limit)
        limit = precision;
      if (limit > field_width)
        field_width = limit;
    }
    return element(ctx, depth, field_width, precision, rest, properties);
  }
  if (!lisp_is_string(car) && !lisp_is_pair(car))
    return 0;
  int n = 0;
  for (; lisp_is_pair(list) && (precision <= 0 || n < precision);
       list = lisp_cdr_borrowed(list)) {
    bool last = !lisp_is_pair(lisp_cdr_borrowed(list));
    n += element(ctx, depth, last ? field_width - n : 0,
                 precision <= 0 ? 0 : precision - n, lisp_car_borrowed(list),
                 properties);
  }
  return n;
}

/* Expand CONSTRUCT to at least FIELD_WIDTH and, if that is positive, at most
 * PRECISION characters.  Return how many. */
static int element(Ctx *ctx, int depth, int field_width, int precision,
                   Lisp construct, const Properties *properties) {
  int n = 0;
  if (++depth > MAX_DEPTH)
    n = emit(ctx, "*too-deep*", 10, 0, precision, properties);
  else if (lisp_is_string(construct) && string_props_any(construct))
    n = expand_propertied(ctx, depth, field_width, precision, construct, false,
                          properties);
  else if (lisp_is_string(construct))
    n = expand_string(ctx, depth, field_width, precision,
                      lisp_c_string(construct), properties);
  else if (lisp_is_pair(construct))
    n = cons_element(ctx, depth, field_width, precision, construct, properties);
  else if (named(construct, "mode-line-format-right-align"))
    align_right(ctx);
  else if (lisp_is_symbol(construct)) {
    Lisp value = symbol_value(ctx, construct);
    /* A string that is a variable's value is shown literally. */
    if (value && lisp_is_string(value)) {
      const char *text = lisp_c_string(value);
      n = string_props_any(value)
              ? expand_propertied(ctx, depth, field_width, precision, value,
                                  true, properties)
              : emit(ctx, text, strlen(text), 0, precision, properties);
    } else if (value && !lisp_is_symbol(value) && !lisp_is_procedure(value))
      n = element(ctx, depth, field_width, precision, value, properties);
    lisp_drop(&value);
  } else if (!lisp_nil_p(construct) && !lisp_is_eq(construct, LISP_T))
    n = emit(ctx, "*invalid*", 9, 0, precision, properties);
  if (n < field_width)
    n += emit(ctx, "", 0, field_width - n, 0, &no_properties);
  return n;
}

/// API

static Lisp mode_line_format_value(Buffer *buffer) {
  static Lisp s_fmt = 0;
  lisp_cached_symbol(&s_fmt, "mode-line-format");
  if (local_variable_p(s_fmt, buffer))
    return buffer_local_value(s_fmt, buffer);

  bool found = false;
  Lisp format = lisp_lookup("mode-line-format", &found);
  if (!found) {
    lisp_drop(&format);
    return lisp_own(LISP_NIL);
  }
  return format;
}

bool modeline_format_visible(Buffer *buffer) {
  if (!buffer)
    return false;
  Lisp format = mode_line_format_value(buffer);
  bool visible = !lisp_is_false(format);
  lisp_drop(&format);
  return visible;
}

static Lisp header_line_format_value(Buffer *buffer) {
  static Lisp name;
  Lisp value =
      buffer_local_value(lisp_cached_symbol(&name, "header-line-format"),
                         buffer);
  return value && !LISP_UNBOUND_P(value) ? value : lisp_own(LISP_NIL);
}

bool header_line_format_visible(Buffer *buffer) {
  if (!buffer)
    return false;
  Lisp format = header_line_format_value(buffer);
  bool visible = !lisp_is_false(format) && !lisp_nil_p(format);
  lisp_drop(&format);
  return visible;
}

static ModeLineText expand(Window *window, Buffer *buffer, Lisp format,
                           bool string_target) {
  ModeLineText out = {.visible = true};
  static Lisp symbol = 0;
  Lisp width =
      buffer_local_value(lisp_cached_symbol(&symbol, "tab-width"), buffer);
  Ctx ctx = {
      .out = &out,
      .window = window,
      .buffer = buffer,
      .point = window->buffer == buffer && !window->is_selected
                   ? window->point
                   : buffer->pt,
      .tab_width = lisp_is_integer(width) && lisp_to_int(width) > 0
                       ? lisp_to_size_t(width)
                       : 8,
      .string_target = string_target,
  };
  lisp_drop(&width);
  /* Forms run with the window and its buffer current. */
  Buffer *saved_buffer = current_buffer;
  size_t saved_point = buffer->pt;
  Window *saved_window = selected_frame->wm.selected;
  current_buffer = buffer;
  buffer->pt = ctx.point;
  selected_frame->wm.selected = window;
  element(&ctx, 0, 0, 0, format, &no_properties);
  selected_frame->wm.selected = saved_window;
  buffer->pt = saved_point;
  current_buffer = saved_buffer;
  if (!out.text)
    out.text = calloc(1, 1);
  return out;
}

static ModeLineText format_line(Window *window, bool header) {
  if (!window || !window->buffer)
    return (ModeLineText){0};
  Lisp format = header ? header_line_format_value(window->buffer)
                       : mode_line_format_value(window->buffer);
  ModeLineText line = {0};
  if (!lisp_is_false(format))
    line = expand(window, window->buffer, format, false);
  lisp_drop(&format);
  return line;
}

ModeLineText format_mode_line(Window *window) {
  return format_line(window, false);
}

void free_mode_line_text(ModeLineText *line) {
  if (!line)
    return;
  for (size_t i = 0; i < line->span_count; i++) {
    lisp_drop(&line->spans[i].help_echo);
    lisp_drop(&line->spans[i].map);
  }
  free(line->text);
  free(line->spans);
  *line = (ModeLineText){0};
}

/// Reuse

/* Everything that the usual constructs show.  Commands and timers can change
 * any variable, and advance the tick. */
typedef struct State {
  uint64_t generation, edits, tick;
  Window *window;
  Buffer *buffer;
  size_t point;
  double shown_at;
  float width, height, scrolly;
  unsigned frames;
  bool selected, modified, read_only, header;
} State;

typedef struct Expansion {
  State state;
  ModeLineText line;
  float fps;
} Expansion;

enum { EXPANSIONS = 32 };
static Expansion expansions[EXPANSIONS];
static uint64_t update_tick;

/* Forms may read the clock or a file, so nothing is kept longer than this. */
static const double maximum_age = 0.5;

void force_mode_line_update(void) { update_tick++; }

static ModeLineText *window_line(Window *window, bool header) {
  Buffer *buffer = window->buffer;
  double now = getTime();
  State state;
  memset(&state, 0, sizeof(state));
  state.generation = window->foreign_generation;
  state.edits = buffer->edit_serial;
  state.tick = update_tick;
  state.window = window;
  state.buffer = buffer;
  state.point = window->is_selected ? buffer->pt : window->point;
  state.width = window->width;
  state.height = window->height;
  state.scrolly = window->scrolly;
  state.frames = (unsigned)live_frame_count();
  state.selected = window->is_selected;
  state.modified = buffer->modified;
  state.read_only = buffer->read_only;
  state.header = header;

  Expansion *entry = NULL, *oldest = &expansions[0];
  for (size_t i = 0; i < EXPANSIONS && !entry; i++) {
    if (expansions[i].state.window == window &&
        expansions[i].state.header == header)
      entry = &expansions[i];
    else if (expansions[i].state.shown_at < oldest->state.shown_at)
      oldest = &expansions[i];
  }
  if (!entry)
    entry = oldest;
  state.shown_at = entry->state.shown_at;
  if (memcmp(&state, &entry->state, sizeof(state)) == 0 &&
      now - state.shown_at < maximum_age &&
      (!entry->line.shows_fps || entry->fps == modeline_fps_value()))
    return &entry->line;
  free_mode_line_text(&entry->line);
  state.shown_at = now;
  entry->state = state;
  entry->fps = modeline_fps_value();
  entry->line = format_line(window, header);
  return &entry->line;
}

ModeLineText *window_mode_line(Window *window) {
  return window_line(window, false);
}

ModeLineText *window_header_line(Window *window) {
  return window_line(window, true);
}

ModeLineSpan *mode_line_span_at(Window *window, float x) {
  ModeLineText *line = window_mode_line(window);
  for (size_t i = 0; i < line->span_count; i++)
    if (x >= line->spans[i].left && x < line->spans[i].right)
      return &line->spans[i];
  return NULL;
}

const char *mode_line_span_command(const ModeLineSpan *span,
                                   const char *button) {
  for (Lisp map = span ? span->map : LISP_NIL; lisp_is_pair(map);
       map = lisp_cdr_borrowed(map)) {
    Lisp binding = lisp_car_borrowed(map);
    if (lisp_is_pair(binding) && named(lisp_car_borrowed(binding), button) &&
        lisp_is_symbol(lisp_cdr_borrowed(binding)))
      return lisp_symbol_name(lisp_cdr_borrowed(binding));
  }
  return NULL;
}

/* (format-mode-line FORMAT &optional FACE WINDOW BUFFER) */
static Lisp lisp_format_mode_line(Lisp format, Lisp face, Lisp window,
                                  Lisp buffer) {
  (void)face; // Strings carry no properties
  Window *shown = window_arg("format-mode-line", 3, window);
  Buffer *text = LISP_UNBOUND_P(buffer) || lisp_is_false(buffer)
                     ? shown->buffer
                     : lisp_to_buffer(buffer);
  ModeLineText line = expand(shown, text, format, true);
  Lisp result = lisp_from_utf8_string(line.text ? line.text : "");
  free_mode_line_text(&line);
  return result;
}

char *mode_line_string(Window *window, Lisp format) {
  ModeLineText line = expand(window, window->buffer, format, true);
  char *text = line.text;
  line.text = NULL;
  free_mode_line_text(&line);
  return text;
}

static Lisp lisp_force_mode_line_update(Lisp all) {
  (void)all;
  force_mode_line_update();
  return lisp_own(LISP_NIL);
}

void init_modeline_bindings(void) {
  lisp_c_define_gsubr("format-mode-line", 1, 3, 0, lisp_format_mode_line);
  lisp_c_define_gsubr("force-mode-line-update", 0, 1, 0,
                      lisp_force_mode_line_update);
}
