/* Cards of text that lie over the windows.
 *
 * (popup--show NAME ROWS OPTIONS) shows ROWS, each a string or a list of up to
 * three: what is at the left (an icon), the text itself, and what is aligned to
 * the right.  Strings may have faces.  OPTIONS is a property list:
 *
 *   :at POSITION         under (or over) this place of the selected window
 *   :beside NAME         next to that other popup
 *   :directions LIST     where then: `right', `left', `vertical'
 *   :current N           the row that is highlighted
 *   :first N :total N    what the rows are part of, for the scroll bar
 *   :wrap t :height N    break long rows; show at most N of them from :first on
 *   :min-width, :max-width, :margin, :bar-width     in columns
 *   :border-width, :radius                          in pixels
 *   :face, :current-face, :border-face, :bar-face
 *   :shadow, :animate    booleans
 *
 * It returns (FIRST . TOTAL).  Everything is measured and cut once, here;
 * drawing only places glyphs. */
#include "popup.h"
#include "buffer.h"
#include "event_loop.h"
#include "faces.h"
#include "frame.h"
#include "lisp_internal.h"
#include "string_props.h"
#include "textprop.h"
#include <math.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
  size_t start, end; // Bytes
  Font *font;
  Color fg, bg;
  bool has_fg, has_bg, underline, strike;
} Span;

/* A string with its faces, shared by the rows it was broken into. */
typedef struct {
  char *text;
  Span *spans;
  size_t span_count;
} Text;

typedef struct {
  const Text *text;
  size_t start, end;
  float width;
} Cell;

enum { ICON, BODY, NOTE, CELLS };

typedef struct {
  Cell cells[CELLS];
} Row;

typedef struct Popup {
  char *name;
  uint64_t window; // `foreign_generation' of the one it belongs to
  Text *texts;
  size_t text_count;
  Row *rows;
  int row_count;
  int shown, skipped; // How many rows there is place for, after how many
  float widths[CELLS]; // Of the columns

  size_t position;
  char *beside;
  char directions[4]; // 'r', 'l', 'v'
  int current, first, total;
  float min_width, max_width, margin, bar_width, border_width, radius;
  Color bg, current_bg, current_fg, border, bar;
  bool has_current_fg, shadow, animate;

  bool drawn, above;
  float x, y, width, height, row_height; // Where it is; Y is its lower edge
  float highlight, bar_at;               // What moves towards CURRENT, FIRST
  double shown_at, drawn_at;
  struct Popup *next;
} Popup;

static Popup *popups; // One that is beside another comes after it

static struct {
  float x, y, height, anchor_x;
  bool cursor, anchor;
} place;

static Popup *find_popup(const char *name) {
  for (Popup *popup = popups; popup; popup = popup->next)
    if (strcmp(popup->name, name) == 0)
      return popup;
  return NULL;
}

static void free_contents(Popup *popup) {
  for (size_t i = 0; i < popup->text_count; i++) {
    free(popup->texts[i].text);
    free(popup->texts[i].spans);
  }
  free(popup->texts);
  free(popup->rows);
  free(popup->beside);
  popup->texts = NULL;
  popup->rows = NULL;
  popup->beside = NULL;
  popup->text_count = 0;
  popup->row_count = 0;
}

/// Text

static void add_span(Text *text, Span span) {
  text->spans =
      realloc(text->spans, (text->span_count + 1) * sizeof(*text->spans));
  if (!text->spans)
    abort();
  text->spans[text->span_count++] = span;
}

static bool same_color(Color a, Color b) {
  return a.r == b.r && a.g == b.g && a.b == b.b && a.a == b.a;
}

static Span span_of_face(const Face *face, size_t start, size_t end) {
  const Face *plain = get_face(FACE_DEFAULT);
  return (Span){
      .start = start,
      .end = end,
      .font = get_face_font((Face *)face),
      .fg = face->fg,
      .bg = face->bg,
      .has_fg = !same_color(face->fg, plain->fg),
      .has_bg = !same_color(face->bg, plain->bg),
      .underline = face->underline,
      .strike = face->strike_through,
  };
}

/* Every string of ROWS becomes a Text once; TEXT->spans cover all of it. */
static void read_text(Text *text, Lisp string) {
  const char *bytes = lisp_is_string(string) ? lisp_c_string(string) : "";
  size_t size = strlen(bytes);
  *text = (Text){.text = strdup(bytes)};
  if (!text->text)
    abort();
  if (!size || !string_props_any(string)) {
    add_span(text, span_of_face(get_face(FACE_DEFAULT), 0, size));
    return;
  }
  Buffer *properties = string_props_open(string, false);
  size_t length = lisp_string_characters(bytes, size);
  for (size_t at = 0, next; at < length; at = next) {
    next = textprop_next_change(properties, at);
    if (next <= at || next > length)
      next = length;
    add_span(text, span_of_face(get_face(get_text_property_face(properties, at)),
                                lisp_string_byte_offset(bytes, size, at),
                                lisp_string_byte_offset(bytes, size, next)));
  }
  string_props_close();
}

/* Call for each character of CELL; EACH returns false to stop. */
typedef bool (*Visit)(void *data, const Span *span, uint32_t character,
                      size_t at, size_t bytes);

static void visit_cell(const Cell *cell, Visit each, void *data) {
  if (!cell->text)
    return;
  for (size_t i = 0; i < cell->text->span_count; i++) {
    const Span *span = &cell->text->spans[i];
    size_t at = span->start > cell->start ? span->start : cell->start;
    size_t end = span->end < cell->end ? span->end : cell->end;
    while (at < end) {
      size_t bytes = 1;
      uint32_t character = utf8_decode(cell->text->text + at, end - at, &bytes);
      bytes = bytes ? bytes : 1;
      if (!each(data, span, character, at, bytes))
        return;
      at += bytes;
    }
  }
}

static float advance_of(const Span *span, uint32_t character) {
  return character == '\t' ? 4 * character_width(span->font, ' ')
                           : character_width(span->font, character);
}

static bool add_width(void *data, const Span *span, uint32_t character,
                      size_t at, size_t bytes) {
  (void)at;
  (void)bytes;
  *(float *)data += advance_of(span, character);
  return true;
}

static Cell cell_of(const Text *text, size_t start, size_t end) {
  Cell cell = {.text = text, .start = start, .end = end};
  visit_cell(&cell, add_width, &cell.width);
  return cell;
}

typedef struct {
  float width, limit;
  size_t start, space, end; // SPACE: after the last one; END: where it is full
  bool full;
} Break;

static bool find_break(void *data, const Span *span, uint32_t character,
                       size_t at, size_t bytes) {
  Break *line = data;
  line->width += advance_of(span, character);
  if (line->width > line->limit && at > line->start) {
    line->end = at;
    line->full = true;
    return false;
  }
  if (character == ' ')
    line->space = at + bytes;
  return true;
}

static void add_row(Popup *popup, int *capacity, Row row) {
  if (popup->row_count == *capacity) {
    *capacity = *capacity ? *capacity * 2 : 32;
    popup->rows = realloc(popup->rows, (size_t)*capacity * sizeof(Row));
    if (!popup->rows)
      abort();
  }
  popup->rows[popup->row_count++] = row;
}

static void add_wrapped(Popup *popup, int *capacity, const Text *text,
                        float limit) {
  size_t size = strlen(text->text), at = 0;
  do {
    Cell rest = {.text = text, .start = at, .end = size};
    Break line = {.limit = limit, .start = at, .end = size};
    visit_cell(&rest, find_break, &line);
    size_t end = !line.full              ? size
                 : line.space > at       ? line.space
                 : line.end > at         ? line.end
                                         : size;
    add_row(popup, capacity, (Row){.cells = {[BODY] = cell_of(text, at, end)}});
    at = end;
  } while (at < size);
}

/// Options

static Lisp option_of(Lisp options, const char *name) {
  for (; lisp_is_cons(options) && lisp_is_cons(lisp_cdr_borrowed(options));
       options = lisp_cdr_borrowed(lisp_cdr_borrowed(options))) {
    const char *key = lisp_is_symbol(lisp_car_borrowed(options)) ||
                              lisp_is_keyword(lisp_car_borrowed(options))
                          ? lisp_symbol_name(lisp_car_borrowed(options))
                          : "";
    if (strcmp(key + (*key == ':'), name) == 0)
      return lisp_car_borrowed(lisp_cdr_borrowed(options));
  }
  return LISP_NIL;
}

static float number_option(Lisp options, const char *name, float otherwise) {
  Lisp value = option_of(options, name);
  return lisp_is_number(value) ? (float)lisp_to_double(value) : otherwise;
}

static Face *face_option(Lisp options, const char *name) {
  Lisp value = option_of(options, name);
  int id = lisp_is_symbol(value) && !lisp_nil_p(value)
               ? face_id_from_name(lisp_symbol_name(value))
               : -1;
  return id >= 0 ? get_face(id) : NULL;
}

static void read_options(Popup *popup, Lisp options) {
  Font *font = get_face_font(get_face(FACE_DEFAULT));
  float column = character_width(font, ' ');
  Lisp at = option_of(options, "at"), beside = option_of(options, "beside");
  popup->position = lisp_is_int(at) ? (size_t)lisp_c_int(at) : SIZE_MAX;
  popup->beside = lisp_is_string(beside) ? strdup(lisp_c_string(beside)) : NULL;
  size_t count = 0;
  for (Lisp each = option_of(options, "directions");
       lisp_is_cons(each) && count < 3; each = lisp_cdr_borrowed(each))
    if (lisp_is_symbol(lisp_car_borrowed(each)))
      popup->directions[count++] = *lisp_symbol_name(lisp_car_borrowed(each));
  popup->directions[count] = '\0';
  popup->min_width = number_option(options, "min-width", 0) * column;
  popup->max_width = number_option(options, "max-width", 100) * column;
  popup->margin = number_option(options, "margin", 0.5f) * column;
  popup->bar_width = number_option(options, "bar-width", 0.25f) * column;
  popup->border_width = number_option(options, "border-width", 1);
  popup->radius = number_option(options, "radius", 6);
  popup->shadow = lisp_is_true(option_of(options, "shadow"));
  popup->animate = lisp_is_true(option_of(options, "animate"));
  const Face *plain = get_face(FACE_DEFAULT);
  const Face *face = face_option(options, "face"),
             *current = face_option(options, "current-face"),
             *border = face_option(options, "border-face"),
             *bar = face_option(options, "bar-face");
  popup->bg = face ? face->bg : plain->bg;
  popup->current_bg = current ? current->bg : plain->fg;
  popup->has_current_fg = current && !same_color(current->fg, plain->fg);
  popup->current_fg = current ? current->fg : plain->bg;
  popup->border = border ? border->bg : plain->fg;
  popup->bar = bar ? bar->bg : plain->fg;
  popup->row_height = roundf((font->ascent + font->descent) * 1.08f);
}

static size_t count_items(Lisp list) {
  size_t count = 0;
  for (; lisp_is_cons(list); list = lisp_cdr_borrowed(list))
    count++;
  return count;
}

static Lisp show(Lisp name, Lisp rows, Lisp options) {
  if (!lisp_is_string(name))
    lisp_wrong_type_arg("popup--show", 1, name);
  if (!lisp_is_cons(rows) && !lisp_nil_p(rows))
    lisp_wrong_type_arg("popup--show", 2, rows);
  Window *window = selected_frame->wm.selected;
  Popup *popup = find_popup(lisp_c_string(name));
  if (!popup) {
    popup = calloc(1, sizeof(*popup));
    if (!popup || !(popup->name = strdup(lisp_c_string(name))))
      abort();
    popup->shown_at = getTime();
    popup->highlight = -1;
    Popup **last = &popups;
    while (*last)
      last = &(*last)->next;
    *last = popup;
  }
  free_contents(popup);
  popup->window = window->foreign_generation;
  read_options(popup, options);

  popup->texts = calloc(count_items(rows) * CELLS + 1, sizeof(Text));
  if (!popup->texts)
    abort();
  bool wrap = lisp_is_true(option_of(options, "wrap"));
  int capacity = 0;
  for (; lisp_is_cons(rows); rows = lisp_cdr_borrowed(rows)) {
    Lisp row = lisp_car_borrowed(rows);
    if (!lisp_is_cons(row)) {
      Text *text = &popup->texts[popup->text_count++];
      read_text(text, row);
      if (wrap)
        add_wrapped(popup, &capacity, text, popup->max_width);
      else
        add_row(popup, &capacity,
                (Row){.cells = {[BODY] = cell_of(text, 0, strlen(text->text))}});
      continue;
    }
    Row made = {0};
    for (int i = 0; i < CELLS && lisp_is_cons(row);
         i++, row = lisp_cdr_borrowed(row)) {
      if (!lisp_is_string(lisp_car_borrowed(row)))
        continue;
      Text *text = &popup->texts[popup->text_count++];
      read_text(text, lisp_car_borrowed(row));
      made.cells[i] = cell_of(text, 0, strlen(text->text));
    }
    add_row(popup, &capacity, made);
  }

  memset(popup->widths, 0, sizeof(popup->widths));
  for (int i = 0; i < popup->row_count; i++)
    for (int k = 0; k < CELLS; k++)
      popup->widths[k] = fmaxf(popup->widths[k], popup->rows[i].cells[k].width);

  int first = (int)number_option(options, "first", 0);
  int height = (int)number_option(options, "height", 0);
  popup->total = (int)number_option(options, "total", (float)popup->row_count);
  if (height > 0 && popup->row_count > height) { // Rows of its own are hidden
    popup->total = popup->row_count;
    first = first > popup->total - height ? popup->total - height : first;
    first = first < 0 ? 0 : first;
    memmove(popup->rows, popup->rows + first, (size_t)height * sizeof(Row));
    popup->row_count = height;
  } else if (height > 0) {
    first = 0;
    popup->total = popup->row_count;
  }
  int current = (int)number_option(options, "current", -1);
  if (!popup->animate || popup->highlight < 0 || current < 0 ||
      popup->first != first)
    popup->highlight = (float)current;
  if (!popup->animate || !popup->drawn)
    popup->bar_at = (float)first;
  if (popup->first != first)
    popup->skipped = 0;
  popup->first = first;
  popup->current = current;
  popup->shown = popup->row_count;
  redraw_soon();
  Lisp left = lisp_int(first), right = lisp_int(popup->total);
  Lisp result = lisp_cons(left, right);
  lisp_drop(&left);
  lisp_drop(&right);
  return result;
}

static Lisp hide(Lisp name) {
  if (!lisp_is_string(name))
    lisp_wrong_type_arg("popup--hide", 1, name);
  for (Popup **at = &popups; *at; at = &(*at)->next)
    if (strcmp((*at)->name, lisp_c_string(name)) == 0) {
      Popup *popup = *at;
      *at = popup->next;
      free_contents(popup);
      free(popup->name);
      free(popup);
      redraw_soon();
      return lisp_own(LISP_T);
    }
  return lisp_own(LISP_NIL);
}

static Lisp visible(Lisp name) {
  return lisp_bool(lisp_is_string(name) && find_popup(lisp_c_string(name)));
}

/// Places

size_t popup_anchor_in(const Window *window) {
  if (!popups || window != selected_frame->wm.selected)
    return SIZE_MAX;
  place.anchor = place.cursor = false;
  return popups->window == window->foreign_generation ? popups->position
                                                      : SIZE_MAX;
}

void popup_note_anchor(float x) {
  place.anchor_x = x;
  place.anchor = true;
}

void popup_note_cursor(float x, float y, float height) {
  place.x = x;
  place.y = y;
  place.height = height;
  place.cursor = true;
}

/* Glyphs of icons are wider than they say. */
static float icon_gap(const Popup *popup) {
  return popup->widths[ICON] ? popup->widths[ICON] * 0.6f + popup->margin : 0;
}

static float width_of(const Popup *popup) {
  float width = 2 * (popup->margin + popup->border_width);
  float icon = popup->widths[ICON], note = popup->widths[NOTE];
  float gap = 2 * popup->margin + 2 * popup->bar_width;
  float text = popup->widths[BODY] + icon + icon_gap(popup) +
               (note ? note + gap : 0);
  text = fminf(fmaxf(text, popup->min_width), popup->max_width);
  if (popup->total > popup->shown)
    width += popup->bar_width;
  return ceilf(width + text);
}

static float height_of(const Popup *popup, int rows) {
  return (float)rows * popup->row_height + 2 * popup->border_width +
         popup->radius * 0.66f;
}

/* Show as many rows as ROOM is high enough for, the current one among them. */
static void fit_rows(Popup *popup, float room) {
  int rows = (int)((room - height_of(popup, 0)) / popup->row_height);
  rows = rows < 1 ? 1 : rows > popup->row_count ? popup->row_count : rows;
  int most = popup->row_count - rows, current = popup->current;
  if (current >= 0 && current < popup->skipped)
    popup->skipped = current;
  if (current >= popup->skipped + rows)
    popup->skipped = current - rows + 1;
  if (popup->skipped > most)
    popup->skipped = most;
  popup->shown = rows;
  popup->height = height_of(popup, rows);
}

/* False if there is no place for it now. */
static bool put_popup(Popup *popup) {
  float right = (float)selected_frame->width,
        top = (float)selected_frame->height;
  popup->width = fminf(width_of(popup), right - 8);
  popup->height = height_of(popup, popup->row_count);
  const float space = 4;
  if (!popup->beside) {
    if (!place.cursor)
      return false;
    float inset = popup->margin + popup->border_width +
                  popup->widths[ICON] + icon_gap(popup);
    float x = (place.anchor ? place.anchor_x : place.x) - inset;
    float under = place.y - 2, over = top - (place.y + place.height) - 2;
    if (popup->above ? over < popup->height : under >= popup->height)
      popup->above = false;
    if (!popup->above && under < popup->height && over > under)
      popup->above = true;
    fit_rows(popup, (popup->above ? over : under) - space);
    popup->x = fmaxf(space, fminf(x, right - popup->width - space));
    popup->y = popup->above ? place.y + place.height + 2
                            : place.y - 2 - popup->height;
    return true;
  }
  const Popup *other = find_popup(popup->beside);
  if (!other || !other->drawn)
    return false;
  const char *directions = *popup->directions ? popup->directions : "rlv";
  /* The first where it fits, otherwise where it is least narrow. */
  float left_room = other->x - 2 * space,
        right_room = right - other->x - other->width - 2 * space;
  char chosen = 0;
  for (const char *at = directions; *at && !chosen; at++)
    if ((*at == 'r' && right_room >= popup->width) ||
        (*at == 'l' && left_room >= popup->width) || *at == 'v')
      chosen = *at;
  if (!chosen)
    chosen = right_room >= left_room ? 'r' : 'l';
  if (chosen == 'v') {
    popup->x = fmaxf(space, fminf(other->x, right - popup->width - space));
    float room = other->above ? top - other->y - other->height : other->y;
    if (room < height_of(popup, popup->row_count < 3 ? popup->row_count : 3) +
                   2 * space)
      return false;
    fit_rows(popup, room - 2 * space);
    popup->y = other->above ? other->y + other->height + space
                            : other->y - popup->height - space;
  } else {
    fit_rows(popup, top - 2 * space);
    popup->width = fminf(popup->width, chosen == 'r' ? right_room : left_room);
    popup->x = chosen == 'r' ? other->x + other->width + space
                             : other->x - popup->width - space;
    popup->y = other->above ? other->y : other->y + other->height - popup->height;
  }
  popup->y = fmaxf(space, fminf(popup->y, top - popup->height - space));
  return popup->width > 40;
}

/// Drawing

typedef struct {
  float x, y, limit, alpha;
  const Popup *popup;
  bool current;
} Pen;

static Color faded(Color color, float alpha) {
  color.a *= alpha;
  return color;
}

static bool draw_character(void *data, const Span *span, uint32_t character_,
                           size_t at, size_t bytes) {
  (void)at;
  (void)bytes;
  Pen *pen = data;
  float advance = advance_of(span, character_);
  bool cut = pen->x + advance > pen->limit;
  Color color = pen->current && pen->popup->has_current_fg && !span->has_fg
                    ? pen->popup->current_fg
                    : span->fg;
  color = faded(color, pen->alpha);
  float height = span->font->ascent + span->font->descent;
  float y = pen->y + floorf((pen->popup->row_height - height) / 2);
  if (cut) {
    character(span->font, 0x2026, pen->x - character_width(span->font, 0x2026) / 4,
              y + span->font->descent * 2, color);
    return false;
  }
  if (span->has_bg && !pen->current)
    quad2D((vec2){pen->x, y}, (vec2){advance, height},
           faded(span->bg, pen->alpha));
  if (character_ != '\t')
    character(span->font, character_, pen->x, y + span->font->descent * 2,
              color);
  if (span->underline)
    quad2D((vec2){pen->x, y + 1}, (vec2){advance, 1}, color);
  if (span->strike)
    quad2D((vec2){pen->x, y + height / 2}, (vec2){advance, 1}, color);
  pen->x += advance;
  return true;
}

static void draw_cell(const Popup *popup, const Cell *cell, float x, float y,
                      float limit, float alpha, bool current) {
  Pen pen = {.x = x, .y = y, .limit = limit, .alpha = alpha, .popup = popup,
             .current = current};
  visit_cell(cell, draw_character, &pen);
}

static void rounded(float x, float y, float width, float height, float radius,
                    float border, Color border_color, Color color) {
  radius = fminf(radius, fminf(width, height) / 2);
  exQuad2D((vec2){x, y}, (vec2){width, height},
           (vec4){radius, radius, radius, radius}, border, border_color, color);
}

/* Move *AT towards TO; true once it is there. */
static bool approach(float *at, float to, double seconds) {
  *at += (to - *at) * (1.0f - expf(-28.0f * (float)seconds));
  if (fabsf(to - *at) > 0.02f)
    return false;
  *at = to;
  return true;
}

static void draw_popup(Popup *popup) {
  double now = getTime();
  double seconds = fmin(now - popup->drawn_at, 0.05);
  popup->drawn_at = now;
  float alpha = 1;
  bool still = true;
  if (popup->animate) {
    alpha = fminf(1, 0.25f + (float)(now - popup->shown_at) / 0.09f);
    still = alpha >= 1;
    if (popup->current >= 0)
      still &= approach(&popup->highlight, (float)popup->current, seconds);
    still &= approach(&popup->bar_at, (float)popup->first, seconds);
  }
  float x = popup->x, y = popup->y, width = popup->width,
        height = popup->height, border = popup->border_width;
  if (popup->shadow)
    for (int i = 6; i > 0; i--) {
      Color shade = {0, 0, 0, 0.055f * alpha};
      float reach = (float)i * 2;
      rounded(x - reach, y - reach - 3, width + 2 * reach, height + 2 * reach,
              popup->radius + reach, 0, shade, shade);
    }
  rounded(x, y, width, height, popup->radius, border,
          faded(popup->border, alpha), faded(popup->bg, alpha));

  bool bar = popup->total > popup->shown;
  float right = x + width - border - (bar ? popup->bar_width : 0);
  float top = y + height - border - popup->radius * 0.33f;
  if (popup->current >= 0 && popup->current < popup->row_count)
    rounded(x + border + 2,
            top - fmaxf(popup->highlight - (float)popup->skipped + 1, 1) *
                      popup->row_height,
            right - x - border - 4, popup->row_height,
            fmaxf(0, popup->radius - 2), 0, faded(popup->current_bg, alpha),
            faded(popup->current_bg, alpha));
  float left = x + border + popup->margin;
  float body = left + popup->widths[ICON] + icon_gap(popup);
  float edge = right - popup->margin;
  for (int k = 0; k < popup->shown; k++) {
    int i = k + popup->skipped;
    const Row *row = &popup->rows[i];
    float row_y = roundf(top - (float)(k + 1) * popup->row_height);
    bool current = i == popup->current;
    draw_cell(popup, &row->cells[ICON], left, row_y, edge, alpha, current);
    /* The text goes before what is said of it, which gets at least a third. */
    float room = edge - body, note = row->cells[NOTE].width;
    float note_room = fminf(note, fmaxf(room / 3, room - row->cells[BODY].width -
                                                      popup->margin * 2));
    if (note)
      draw_cell(popup, &row->cells[NOTE], edge - note_room, row_y, edge + 1,
                alpha, current);
    draw_cell(popup, &row->cells[BODY], body, row_y,
              edge + 1 - (note ? note_room + popup->margin : 0), alpha, current);
  }
  if (bar) {
    float track = (float)popup->shown * popup->row_height;
    float size = fmaxf(track * (float)popup->shown / (float)popup->total,
                       popup->row_height * 0.75f);
    float most = (float)(popup->total - popup->shown);
    float at = (track - size) * fminf(1, (popup->bar_at + (float)popup->skipped) / most);
    rounded(x + width - border - popup->bar_width - 1, top - at - size,
            popup->bar_width, size, popup->bar_width / 2, 0,
            faded(popup->bar, alpha), faded(popup->bar, alpha));
  }
  if (!still)
    redraw_soon();
}

void popup_draw(void) {
  const Window *selected = selected_frame->wm.selected;
  for (Popup *popup = popups; popup; popup = popup->next)
    popup->drawn = popup->window == selected->foreign_generation &&
                   popup->row_count && put_popup(popup);
  for (Popup *popup = popups; popup; popup = popup->next)
    if (popup->drawn)
      draw_popup(popup);
}

/// Mouse

bool popup_mouse(float x, float y, const char *event) {
  for (Popup *popup = popups; popup; popup = popup->next)
    if (popup->drawn && x >= popup->x && x < popup->x + popup->width &&
        y >= popup->y && y < popup->y + popup->height) {
      float top = popup->y + popup->height - popup->border_width;
      int row = (int)((top - y) / popup->row_height);
      row = row >= popup->shown ? popup->shown - 1 : row < 0 ? 0 : row;
      row += popup->skipped;
      Lisp arguments[] = {lisp_string(popup->name), lisp_symbol(event),
                          lisp_int(row)};
      Lisp result = lisp_call_named("popup-mouse-event", 3, arguments);
      lisp_drop(&result);
      for (int i = 0; i < 3; i++)
        lisp_drop(&arguments[i]);
      return true;
    }
  return false;
}

void init_popup_bindings(void) {
  lisp_c_define_gsubr("popup--show", 3, 0, 0, show);
  lisp_c_define_gsubr("popup--hide", 1, 0, 0, hide);
  lisp_c_define_gsubr("popup-visible-p", 1, 0, 0, visible);
}
