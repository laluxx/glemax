#include "modeline.h"
#include "faces.h"
#include "frame.h"
#include "lisp.h"
#include <ctype.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
  char *data;
  size_t length;
  size_t capacity;
  ModeLineSpan *spans;
  size_t span_count;
  size_t span_capacity;
} StrBuf;

static inline void strbuf_init(StrBuf *b) {
  b->capacity = 256;
  b->length = 0;
  b->data = malloc(b->capacity);
  if (b->data)
    b->data[0] = '\0';
  else
    b->capacity = 0;
  b->spans = NULL;
  b->span_count = 0;
  b->span_capacity = 0;
}

static void strbuf_add_span(StrBuf *b, size_t start, size_t end, int face_id) {
  if (end <= start)
    return;
  if (b->span_count == b->span_capacity) {
    if (b->span_capacity > SIZE_MAX / 2)
      return;
    size_t next = b->span_capacity ? b->span_capacity * 2 : 4;
    if (next > SIZE_MAX / sizeof(*b->spans))
      return;
    ModeLineSpan *spans = realloc(b->spans, next * sizeof(*spans));
    if (!spans)
      return;
    b->spans = spans;
    b->span_capacity = next;
  }
  b->spans[b->span_count++] = (ModeLineSpan){start, end, face_id};
}

static inline bool strbuf_ensure(StrBuf *b, size_t extra) {
  if (extra > SIZE_MAX - b->length - 1)
    return false;
  size_t needed = b->length + extra + 1;
  if (needed <= b->capacity)
    return true;
  size_t capacity = b->capacity ? b->capacity : 256;
  while (needed > capacity) {
    if (capacity > SIZE_MAX / 2)
      return false;
    capacity *= 2;
  }
  char *grown = realloc(b->data, capacity);
  if (!grown)
    return false;
  b->data = grown;
  b->capacity = capacity;
  return true;
}

static inline void strbuf_append(StrBuf *b, const char *s) {
  if (!s)
    return;
  size_t n = strlen(s);
  if (!strbuf_ensure(b, n))
    return;
  memcpy(b->data + b->length, s, n + 1);
  b->length += n;
}

static inline void strbuf_append_char(StrBuf *b, char c) {
  if (!strbuf_ensure(b, 1))
    return;
  b->data[b->length++] = c;
  b->data[b->length] = '\0';
}

// (computed once per format_mode_line, lazily filled)
typedef struct {
  Window *win;
  Buffer *buf;
  size_t tab_width;
  // Lazy fields — 0/SIZE_MAX means "not yet computed"
  size_t line; // 1-based; 0 = not computed
  size_t col;  // 0-based; SIZE_MAX = not computed
} Ctx;

static double fps_last_time;
static uint32_t fps_sample_frames;
static float fps_display_value;

void modeline_frame_tick(void) {
  double now = getTime();
  if (fps_last_time == 0.0) {
    fps_last_time = now;
    return;
  }

  fps_sample_frames++;
  double elapsed = now - fps_last_time;
  if (elapsed < 0.25)
    return;

  float sample = (float)((double)fps_sample_frames / elapsed);
  fps_display_value =
      fps_display_value == 0.0f
          ? sample
          : fps_display_value + (sample - fps_display_value) * 0.35f;
  fps_sample_frames = 0;
  fps_last_time = now;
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

// Column: walk from line_start to point — only the current line, not whole
// buffer
static size_t compute_col(Ctx *ctx) {
  Buffer *buf = ctx->buf;
  size_t pos = ctx->win->point;
  size_t ls = line_at_char(buf, pos); // char pos of line start (buffer.c)
  size_t col = 0;
  size_t tw = ctx->tab_width ? ctx->tab_width : 1;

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

// %-construct expander
static void ml_construct(StrBuf *out, Lisp construct, Ctx *ctx);

/* Mode-line forms are immutable while they are being rendered.  Borrowing
 * their list links avoids a retain/release pair for every list node; the
 * caller keeps the root Lisp value alive for the complete walk. */
static Lisp ml_nth_borrowed(Lisp list, size_t index) {
  while (index-- > 0 && lisp_is_pair(list))
    list = lisp_cdr_borrowed(list);
  return lisp_is_pair(list) ? lisp_car_borrowed(list) : LISP_NIL;
}

static void ml_percent(StrBuf *out, const char *str, Ctx *ctx) {
  Buffer *buf = ctx->buf;
  char tmp[32];

  // Fast path: most mode-line strings carry no '%' escape at all, and the
  // loop below would then just copy them one character at a time. Append
  // such strings wholesale -- identical output, far fewer calls.
  if (!strchr(str, '%')) {
    strbuf_append(out, str);
    return;
  }

  for (size_t i = 0; str[i];) {
    if (str[i] != '%') {
      strbuf_append_char(out, str[i++]);
      continue;
    }
    i++;
    if (!str[i])
      break;

    // Optional numeric field width (consumed but only used for '%-')
    int fw = 0;
    while (isdigit((unsigned char)str[i]))
      fw = fw * 10 + (str[i++] - '0');

    switch (str[i]) {
    case 'b':
    case 'f':
      if (str[i] == 'f' && str[i + 1] != '\0' && str[i + 1] == 'p' &&
          str[i + 2] != '\0' && str[i + 2] == 's') {
        size_t start = out->length;
        snprintf(tmp, sizeof tmp, "%.0f", modeline_fps_value());
        strbuf_append(out, tmp);
        strbuf_add_span(out, start, out->length, modeline_fps_face_id());
        i += 2;
      } else {
        strbuf_append(out, buf->name);
      }
      break;
    case 'l':
      if (!ctx->line)
        ctx->line = (size_t)line_number_at_pos(buf, ctx->win->point);
      snprintf(tmp, sizeof tmp, "%zu", ctx->line);
      strbuf_append(out, tmp);
      break;
    case 'c':
      if (ctx->col == (size_t)-1)
        ctx->col = compute_col(ctx);
      snprintf(tmp, sizeof tmp, "%zu", ctx->col);
      strbuf_append(out, tmp);
      break;
    case 'C':
      if (ctx->col == (size_t)-1)
        ctx->col = compute_col(ctx);
      snprintf(tmp, sizeof tmp, "%zu", ctx->col + 1);
      strbuf_append(out, tmp);
      break;
    case 'i':
      snprintf(tmp, sizeof tmp, "%zu", rope_char_length(buf->rope));
      strbuf_append(out, tmp);
      break;
    case 'F': {
      Frame *frame = frame_of_window(ctx->win);
      if (!lisp_get_bool("mode-line-show-frame-number", true) ||
          live_frame_count() <= 1)
        break;
      strbuf_append(out, " [frame ");
      size_t start = out->length;
      snprintf(tmp, sizeof tmp, "%llu",
               (unsigned long long)frame_number(frame));
      strbuf_append(out, tmp);
      strbuf_add_span(out, start, out->length,
                      frame == selected_frame ? FACE_MODE_LINE_ACTIVE
                                              : FACE_MODE_LINE_INACTIVE);
      strbuf_append_char(out, ']');
      break;
    }
    case 't':
      if (str[i + 1] == 's') {
        static Lisp s_text_scale = 0;
        Lisp amount = buffer_local_value(
            lisp_cached_symbol(&s_text_scale, "text-scale-mode-amount"), buf);
        int scale = lisp_is_integer(amount) ? lisp_to_int(amount) : 0;
        scale += lisp_get_int("global-text-scale-mode-amount", 0);
        lisp_drop(&amount);
        if (scale < GLEMAX_TEXT_SCALE_MIN)
          scale = GLEMAX_TEXT_SCALE_MIN;
        if (scale > GLEMAX_TEXT_SCALE_MAX)
          scale = GLEMAX_TEXT_SCALE_MAX;
        if (scale != 0) {
          snprintf(tmp, sizeof tmp, "(%+d)", scale);
          strbuf_append(out, tmp);
        }
        i++;
      } else {
        strbuf_append_char(out, '%');
        strbuf_append_char(out, str[i]);
      }
      break;
    case '*':
      strbuf_append_char(out, buf->read_only ? '%' : buf->modified ? '*' : '-');
      break;
    case '+':
      strbuf_append_char(out, (buf->modified && buf->read_only) ? '*'
                              : buf->read_only                  ? '%'
                              : buf->modified                   ? '*'
                                                                : '-');
      break;
    case '&':
      strbuf_append_char(out, buf->modified ? '*' : '-');
      break;
    case 'p':
    case 'P':
      strbuf_append(out, "Top"); // TODO: real scroll %
      break;
    case '-': {
      int n = fw > 0 ? fw : 10;
      strbuf_ensure(out, n);
      memset(out->data + out->length, '-', n);
      out->length += n;
      out->data[out->length] = '\0';
      break;
    }
    case '%':
      strbuf_append_char(out, '%');
      break;
    default:
      strbuf_append_char(out, '%');
      strbuf_append_char(out, str[i]);
      break;
    }
    i++;
  }
}

static void ml_list(StrBuf *out, Lisp list, Ctx *ctx) {
  if (!lisp_is_pair(list))
    return;
  Lisp car = lisp_car_borrowed(list);

  if (lisp_is_symbol(car)) {
    // Intern once — zero-alloc comparisons on every call after first
    static Lisp s_eval = 0, s_prop = 0;
    if (lisp_is_eq(car, lisp_cached_symbol(&s_eval, ":eval"))) {
      if (lisp_is_pair(lisp_cdr_borrowed(list))) {
        Lisp value = lisp_eval_value(ml_nth_borrowed(list, 1));
        ml_construct(out, value, ctx);
        lisp_drop(&value);
      }
      return;
    }
    if (lisp_is_eq(car, lisp_cached_symbol(&s_prop, ":propertize"))) {
      if (lisp_is_pair(lisp_cdr_borrowed(list)))
        ml_construct(out, ml_nth_borrowed(list, 1), ctx);
      return;
    }

    // (SYMBOL then-form else-form) conditional
    Lisp value = lisp_variable_ref(car);
    bool truthy = lisp_is_true(value);
    lisp_drop(&value);
    if (truthy) {
      if (lisp_is_pair(lisp_cdr_borrowed(list)))
        ml_construct(out, ml_nth_borrowed(list, 1), ctx);
    } else {
      if (lisp_is_pair(lisp_cdr_borrowed(list)) &&
          lisp_is_pair(lisp_cdr_borrowed(lisp_cdr_borrowed(list))))
        ml_construct(out, ml_nth_borrowed(list, 2), ctx);
    }
    return;
  }

  if (lisp_is_integer(car)) {
    // (N form) — width hint, just process form
    if (lisp_is_pair(lisp_cdr_borrowed(list)))
      ml_construct(out, ml_nth_borrowed(list, 1), ctx);
    return;
  }

  // Plain list — recurse each element
  while (lisp_is_pair(list)) {
    ml_construct(out, lisp_car_borrowed(list), ctx);
    list = lisp_cdr_borrowed(list);
  }
}

static void ml_construct(StrBuf *out, Lisp c, Ctx *ctx) {
  if (lisp_is_false(c) || lisp_is_null(c))
    return;

  if (lisp_is_string(c)) {
    char *s = lisp_to_locale_string(c);
    ml_percent(out, s, ctx);
    free(s);
    return;
  }

  if (lisp_is_symbol(c)) {
    Lisp val = lisp_variable_ref(c);
    if (lisp_is_false(val)) {
      lisp_drop(&val);
      return;
    }
    if (lisp_is_string(val)) {
      char *s = lisp_to_locale_string(val);
      ml_percent(out, s, ctx);
      free(s);
    } else {
      ml_construct(out, val, ctx);
    }
    lisp_drop(&val);
    return;
  }

  if (lisp_is_pair(c)) {
    ml_list(out, c, ctx);
    return;
  }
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

ModeLineText format_mode_line(Window *win) {
  if (!win || !win->buffer)
    return (ModeLineText){
        .text = strdup(""), .spans = NULL, .span_count = 0, .visible = false};

  static Lisp s_tab_width = 0;
  Lisp tw = buffer_local_value(lisp_cached_symbol(&s_tab_width, "tab-width"),
                               win->buffer);
  Lisp format = mode_line_format_value(win->buffer);
  if (lisp_is_false(format)) {
    lisp_drop(&format);
    lisp_drop(&tw);
    return (ModeLineText){
        .text = strdup(""), .spans = NULL, .span_count = 0, .visible = false};
  }

  Ctx ctx = {
      .win = win,
      .buf = win->buffer,
      .tab_width = (lisp_is_integer(tw) && lisp_to_size_t(tw) > 0)
                       ? lisp_to_size_t(tw)
                       : 8,
      .line = 0,
      .col = (size_t)-1,
  };

  StrBuf buf;
  strbuf_init(&buf);
  ml_construct(&buf, format, &ctx);
  lisp_drop(&format);
  lisp_drop(&tw);
  if (!buf.data)
    buf.data = strdup("");
  return (ModeLineText){
      .text = buf.data,
      .spans = buf.spans,
      .span_count = buf.span_count,
      .visible = true,
  };
}

void free_mode_line_text(ModeLineText *line) {
  if (!line)
    return;
  free(line->text);
  free(line->spans);
  *line = (ModeLineText){0};
}
