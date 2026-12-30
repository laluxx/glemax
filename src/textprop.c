#include "textprop.h"
#include "buffer.h"
#include "faces.h"
#include "overlay.h"
#include "lisp.h"
#include "rope.h"
#include "string_props.h"
#include "undo.h"
#include "trace.h"
#include "treesit.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/// PropValue helpers

/* Properties are nearly always symbols, for which being equal is being eq. */
static bool same_key(Lisp a, Lisp b) {
  if (lisp_is_eq(a, b))
    return true;
  return !(lisp_is_symbol(a) && lisp_is_symbol(b)) &&
         lisp_is_true(lisp_equal_p(a, b));
}

Lisp prop_get(PropValue *pv, Lisp key) {
  while (pv) {
    if (same_key(pv->key, key))
      return pv->value;
    pv = pv->next;
  }
  return LISP_NIL;
}

/* How often a property that redisplay asks for was given to some text.  While
 * that does not change, a buffer without it stays so. */
static struct {
  Lisp key;
  uint64_t count;
} additions[2];

static void note_addition(Lisp key) {
  for (size_t i = 0; i < sizeof(additions) / sizeof(*additions); i++)
    if (additions[i].key == key)
      additions[i].count++;
}

static PropValue *prop_set(PropValue *pv, Lisp key, Lisp value) {
  for (PropValue *p = pv; p; p = p->next) {
    if (same_key(p->key, key)) {
      note_addition(key);
      (void)lisp_own(value);
      lisp_drop(&p->value);
      p->value = value;
      return pv;
    }
  }
  PropValue *n = malloc(sizeof *n);
  if (!n)
    return pv;
  note_addition(key);
  (void)lisp_own(key);
  (void)lisp_own(value);
  n->key = key;
  n->value = value;
  n->next = pv;
  return n;
}

static PropValue *prop_remove_key(PropValue *pv, Lisp key) {
  PropValue **link = &pv;
  while (*link) {
    PropValue *item = *link;
    if (same_key(item->key, key)) {
      *link = item->next;
      lisp_drop(&item->key);
      lisp_drop(&item->value);
      free(item);
      continue;
    }
    link = &item->next;
  }
  return pv;
}

static void prop_free(PropValue *pv) {
  while (pv) {
    PropValue *nx = pv->next;
    lisp_drop(&pv->key);
    lisp_drop(&pv->value);
    free(pv);
    pv = nx;
  }
}

static PropValue *prop_copy(PropValue *src) {
  PropValue *head = NULL, **tail = &head;
  while (src) {
    PropValue *n = malloc(sizeof *n);
    if (!n)
      break;
    note_addition(src->key);
    (void)lisp_own(src->key);
    (void)lisp_own(src->value);
    n->key = src->key;
    n->value = src->value;
    n->next = NULL;
    *tail = n;
    tail = &n->next;
    src = src->next;
  }
  return head;
}

/// Store lifecycle

void textprop_store_init(TextPropStore *s) {
  s->spans = NULL;
  s->count = 0;
  s->cap = 0;
  s->visible_start = 0;
  s->visible_end = 0;
  s->highlighted_end = 0;
  s->generation = 1;
  memset(s->presence, 0, sizeof(s->presence));
  s->hover_valid = false;
  s->hover_start = s->hover_end = 0;
  s->hover_face = FACE_DEFAULT;
}

void textprop_store_free(TextPropStore *s) {
  for (size_t i = 0; i < s->count; i++)
    prop_free(s->spans[i].props);
  free(s->spans);
  textprop_store_init(s);
}

static inline void textprop_bump_generation(TextPropStore *s) {
  s->hover_valid = false;
  if (++s->generation == 0)
    s->generation = 1;
}

void textprop_store_clear(TextPropStore *s) {
  textprop_bump_generation(s);
  for (size_t i = 0; i < s->count; i++)
    prop_free(s->spans[i].props);
  s->count = 0;
  s->highlighted_end = 0;
}

// Internal: array growth

static bool store_grow(TextPropStore *s, size_t needed) {
  if (needed <= s->cap)
    return true;
  size_t nc = s->cap ? s->cap * 2 : 256;
  while (nc < needed)
    nc *= 2;
  TextPropSpan *p = realloc(s->spans, nc * sizeof *p);
  if (!p)
    return false;
  s->spans = p;
  s->cap = nc;
  return true;
}

// Internal: binary searches

/* first index where spans[i].start >= pos */
static size_t lb_start(const TextPropStore *s, size_t pos) {
  size_t lo = 0, hi = s->count;
  while (lo < hi) {
    size_t mid = (lo + hi) >> 1;
    if (s->spans[mid].start < pos)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo;
}

/* first index where spans[i].start > pos */
static size_t ub_start(const TextPropStore *s, size_t pos) {
  size_t lo = 0, hi = s->count;
  while (lo < hi) {
    size_t mid = (lo + hi) >> 1;
    if (s->spans[mid].start <= pos)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo;
}

/// Viewport tracking

void textprop_set_viewport(Buffer *buf, size_t vis_start, size_t vis_end) {
  TextPropStore *s = &buf->props;


  s->visible_start = vis_start;
  s->visible_end = vis_end;

  /* Only rehighlight if we've scrolled past the previously highlighted end.
     Use a lookahead of 2x the viewport size so scrolling doesn't trigger
     a rehighlight on every frame. */
  if (vis_end > s->highlighted_end && buf->ts_state && buf->ts_state->tree &&
      buf->ts_state->hl_query && !buf->ts_state->needs_reparse) {

    size_t viewport_size = vis_end > vis_start ? vis_end - vis_start : 1000;
    size_t highlight_to = vis_end + viewport_size; /* 1 viewport lookahead */

    uint32_t sb = (uint32_t)treesit_char_to_byte(buf, s->highlighted_end);
    uint32_t eb = (uint32_t)treesit_char_to_byte(buf, highlight_to);
    size_t total_bytes = rope_byte_length(buf->rope);
    if (eb > (uint32_t)total_bytes)
      eb = (uint32_t)total_bytes;

    if (sb < eb)
      treesit_apply_highlights_range(buf, sb, eb);

    s->highlighted_end = highlight_to;
  }
}

uint64_t textprop_generation(const Buffer *buf) {
  return buf ? buf->props.generation : 0;
}

/// Edit adjustments

void textprop_adjust_insert(Buffer *buf, size_t pos, size_t count) {
  TextPropStore *s = &buf->props;
  if (!count || !s->count)
    return;
  size_t first = lb_start(s, pos);
  if (first > 0 && s->spans[first - 1].end > pos)
    s->spans[first - 1].end += count;
  for (size_t i = first; i < s->count; i++) {
    s->spans[i].start += count;
    s->spans[i].end += count;
  }
}

void textprop_adjust_delete(Buffer *buf, size_t pos, size_t end_pos) {
  TextPropStore *s = &buf->props;
  if (pos >= end_pos || !s->count)
    return;
  size_t count = end_pos - pos;
  size_t first = lb_start(s, pos);
  if (first > 0 && s->spans[first - 1].end > pos) {
    size_t end = s->spans[first - 1].end;
    s->spans[first - 1].end = end <= end_pos ? pos : end - count;
  }

  size_t kept = first;
  for (size_t i = first; i < s->count; i++) {
    TextPropSpan span = s->spans[i];
    if (span.end <= end_pos) {
      prop_free(span.props);
      continue;
    }
    span.start = span.start < end_pos ? pos : span.start - count;
    span.end -= count;
    s->spans[kept++] = span;
  }
  s->count = kept;
}

/// Queries

enum { MAX_MERGED_FACES = 8 };

typedef struct FaceList {
  int ids[MAX_MERGED_FACES];
  int count;
} FaceList;

static void face_list_add(FaceList *list, int id) {
  if (id >= 0 && list->count < MAX_MERGED_FACES)
    list->ids[list->count++] = id;
}

/* Collect the faces that VALUE names, the first taking precedence.  Font-lock
 * and highlighting can leave a dotted pair, so both halves are walked. */
static void face_list_collect(FaceList *list, Lisp value) {
  if (lisp_is_pair(value) && lisp_is_keyword(lisp_car_borrowed(value))) {
    face_list_add(list, anonymous_face(value));
    return;
  }
  for (; lisp_is_pair(value); value = lisp_cdr_borrowed(value))
    face_list_collect(list, lisp_car_borrowed(value));
  if (lisp_is_integer(value))
    face_list_add(list, lisp_to_int(value));
  else if (lisp_is_symbol(value))
    face_list_add(list, face_id_from_name(lisp_symbol_name(value)));
  else if (lisp_is_string(value)) {
    char *name = lisp_to_locale_string(value);
    face_list_add(list, face_id_from_name(name));
    free(name);
  }
}

/* The face showing a `face' property.  A lone face replaces the syntax face
 * BASE, while a list was merged onto the text by highlighting it, and so the
 * syntax shows through. */
static int face_value_over(Lisp value, int base) {
  FaceList list = {0};
  face_list_collect(&list, value);
  if (list.count && lisp_is_pair(value) && base > FACE_DEFAULT)
    face_list_add(&list, base);
  return list.count ? merged_face_id(list.ids, list.count) : -1;
}

static int face_value_id(Lisp value) { return face_value_over(value, -1); }

int textprop_face_value_id(Lisp value) { return face_value_id(value); }

int textprop_merge_faces(const Lisp *values, size_t count, int base) {
  FaceList list = {0};
  for (size_t i = 0; i < count; i++)
    face_list_collect(&list, values[i]);
  if (!list.count)
    return base;
  if (base > FACE_DEFAULT)
    face_list_add(&list, base);
  return merged_face_id(list.ids, list.count);
}

PropValue *textprop_plist_put(PropValue *list, Lisp key, Lisp value) {
  return prop_set(list, key, value);
}

void textprop_plist_free(PropValue *list) { prop_free(list); }

void textprop_touch(Buffer *buffer) {
  textprop_bump_generation(&buffer->props);
}

/// Text taller than the default

static bool face_is_tall(int id) {
  static struct {
    int id;
    bool tall;
  } known[256];
  static uint64_t generation;
  if (id <= FACE_DEFAULT)
    return false;
  if (generation != face_render_generation()) {
    generation = face_render_generation();
    for (size_t i = 0; i < sizeof(known) / sizeof(*known); i++)
      known[i].id = -1;
  }
  size_t slot = (size_t)id % (sizeof(known) / sizeof(*known));
  if (known[slot].id != id) {
    Font *font = get_face_font(get_face(id));
    Font *plain = get_face_font(get_face(FACE_DEFAULT));
    known[slot].id = id;
    known[slot].tall = font && plain &&
                       font->ascent + font->descent >
                           plain->ascent + plain->descent + 0.5f;
  }
  return known[slot].tall;
}

bool textprop_face_value_is_tall(Lisp value) {
  if (lisp_is_false(value))
    return false;
  FaceList list = {0};
  face_list_collect(&list, value);
  for (int i = 0; i < list.count; i++)
    if (face_is_tall(list.ids[i]))
      return true;
  return false;
}

static bool span_is_tall(const TextPropSpan *span) {
  static Lisp face;
  return face_is_tall(span->face_id) ||
         (span->props &&
          textprop_face_value_is_tall(
              prop_get(span->props, lisp_cached_symbol(&face, "face"))));
}

bool textprop_has_tall_faces(Buffer *buffer) {
  TextPropStore *s = &buffer->props;
  if (s->tall_generation != face_render_generation()) {
    s->tall_generation = face_render_generation();
    s->tall_faces = false;
    for (size_t i = 0; i < s->count && !s->tall_faces; i++)
      s->tall_faces = span_is_tall(&s->spans[i]);
  }
  return s->tall_faces;
}

/* Text of another height is laid out anew. */
static void note_tall_text(Buffer *buffer) {
  buffer->props.tall_faces = true;
  buffer->wrap_cache.valid = false;
}

static void note_added(Buffer *buffer, Lisp property, Lisp value) {
  static Lisp face;
  if (property == lisp_cached_symbol(&face, "face") &&
      textprop_face_value_is_tall(value))
    note_tall_text(buffer);
}

static void note_removed(Buffer *buffer) {
  if (buffer->props.tall_faces)
    buffer->wrap_cache.valid = false;
}

void textprop_visit_tall_faces(Buffer *buffer, TextPropVisitor *visit,
                               void *data) {
  if (!textprop_has_tall_faces(buffer))
    return;
  for (size_t i = 0; i < buffer->props.count; i++) {
    const TextPropSpan *span = &buffer->props.spans[i];
    if (span_is_tall(span))
      visit(data, span->start, span->end, LISP_NIL);
  }
}

void textprop_visit_property(Buffer *buffer, Lisp property,
                             TextPropVisitor *visit, void *data) {
  if (!textprop_property_present(buffer, property))
    return;
  for (size_t i = 0; i < buffer->props.count; i++) {
    const TextPropSpan *span = &buffer->props.spans[i];
    Lisp value = span->props ? prop_get(span->props, property) : LISP_NIL;
    if (!lisp_is_false(value))
      visit(data, span->start, span->end, value);
  }
}

Lisp textprop_face_remapping_value(Buffer *buf) {
  static Lisp remappings_symbol = 0;
  return buffer_local_value(
      lisp_cached_symbol(&remappings_symbol, "face-remapping--resolved-alist"),
      buf);
}

static int textprop_remap_face_with_remappings(Lisp remappings, int face_id) {
  TRACE_SCOPE(TRACE_TEXTPROP_FACE_REMAP_SCAN);
  for (Lisp entries = remappings; lisp_is_pair(entries);
       entries = lisp_cdr(entries)) {
    Lisp entry = lisp_car(entries);
    if (!lisp_is_pair(entry))
      continue;
    Lisp face = lisp_car(entry);
    if (!lisp_is_symbol(face))
      continue;
    int mapped_face = face_id_from_name(lisp_symbol_name(face));
    if (mapped_face != face_id)
      continue;
    for (Lisp specs = lisp_cdr(entry); lisp_is_pair(specs);
         specs = lisp_cdr(specs)) {
      Lisp spec = lisp_car(specs);
      if (!lisp_is_symbol(spec))
        continue;
      int spec_face = face_id_from_name(lisp_symbol_name(spec));
      if (spec_face >= 0)
        return spec_face;
    }
  }
  return face_id;
}

/* The face of the text at POS and of the overlays there. */
static int face_with_overlays(Buffer *buffer, size_t pos, int face) {
  return buffer->overlays.count ? overlay_face_over(buffer, pos, face) : face;
}

static int textprop_remap_face(Buffer *buf, int face_id) {
  TRACE_SCOPE(TRACE_TEXTPROP_FACE_REMAP);
  TRACE_SCOPE(TRACE_TEXTPROP_FACE_REMAP_LOOKUP);
  Lisp remappings = textprop_face_remapping_value(buf);
  return textprop_remap_face_with_remappings(remappings, face_id);
}

/* The face of the text itself. */
static int text_face_at(Buffer *buf, size_t pos) {
  TextPropStore *s = &buf->props;
  if (!s->count) {
    int delimiter_face = treesit_delimiter_face_at(buf, pos);
    return delimiter_face >= 0 ? delimiter_face : FACE_DEFAULT;
  }


  /* Find last span with start <= pos */
  size_t i = ub_start(s, pos);
  /* Walk backwards to find spans containing pos */
  /* Since spans are sorted by start asc, end desc — check i-1, i-2, etc. */
  while (i > 0) {
    i--;
    if (s->spans[i].start > pos)
      continue;
    if (s->spans[i].end <= pos) {
      if (s->spans[i].start < pos)
        break; /* sorted: nothing earlier contains pos */
      continue;
    }
    /* spans[i] contains pos */
    if (s->spans[i].props) {
      static Lisp s_face = 0;
      Lisp fv =
          prop_get(s->spans[i].props, lisp_cached_symbol(&s_face, "face"));
      int syntax_face = treesit_delimiter_face_at(buf, pos);
      int id = face_value_over(fv, syntax_face >= 0 ? syntax_face
                                                    : s->spans[i].face_id);
      if (id >= 0)
        return id;
    }
    int delimiter_face = treesit_delimiter_face_at(buf, pos);
    if (delimiter_face >= 0)
      return delimiter_face;
    if (s->spans[i].face_id != FACE_DEFAULT)
      return s->spans[i].face_id;
  }
  int delimiter_face = treesit_delimiter_face_at(buf, pos);
  if (delimiter_face >= 0)
    return delimiter_face;
  return FACE_DEFAULT;
}

int textprop_get_face(Buffer *buf, size_t pos) {
  const TextPropStore *s = &buf->props;
  if (s->hover_valid && pos >= s->hover_start && pos < s->hover_end)
    return s->hover_face;
  return textprop_remap_face(
      buf, face_with_overlays(buf, pos, text_face_at(buf, pos)));
}

int textprop_get_face_and_next_change(Buffer *buf, size_t pos, size_t limit,
                                      size_t *next_change) {
  return textprop_get_face_and_next_change_with_remappings(
      buf, pos, limit, next_change, textprop_face_remapping_value(buf));
}

int textprop_get_face_and_next_change_with_remappings(Buffer *buf, size_t pos,
                                                      size_t limit,
                                                      size_t *next_change,
                                                      Lisp remappings) {
  TRACE_SCOPE(TRACE_TEXTPROP_FACE_QUERY);
  *next_change = limit;
  TextPropStore *s = &buf->props;
  if (!s->count) {
    int delimiter_face = treesit_delimiter_face_at(buf, pos);
    size_t delimiter_pos = treesit_next_delimiter_face(buf, pos);
    if (delimiter_pos < *next_change)
      *next_change = delimiter_pos == pos ? pos + 1 : delimiter_pos;
    *next_change = overlay_next_change(buf, pos, *next_change);
    return textprop_remap_face_with_remappings(
        remappings,
        face_with_overlays(buf, pos,
                           delimiter_face >= 0 ? delimiter_face
                                               : FACE_DEFAULT));
  }


  static Lisp s_face = 0;
  lisp_cached_symbol(&s_face, "face");

  int result_face = FACE_DEFAULT;
  bool explicit_face = false;
  int delimiter_face = treesit_delimiter_face_at(buf, pos);

  /* Find the span containing pos */
  size_t i = ub_start(s, pos);
  size_t containing = SIZE_MAX;
  size_t j = i;
  while (j > 0) {
    j--;
    if (s->spans[j].end <= pos)
      break;
    if (s->spans[j].start <= pos) {
      containing = j;
      break;
    }
  }

  if (containing != SIZE_MAX) {
    /* Extract face */
    Lisp sf = s->spans[containing].props
                  ? prop_get(s->spans[containing].props, s_face)
                  : LISP_NIL;
    int property_face =
        face_value_over(sf, delimiter_face >= 0 ? delimiter_face
                                                : s->spans[containing].face_id);
    if (property_face >= 0) {
      result_face = property_face;
      explicit_face = true;
    } else if (s->spans[containing].face_id != FACE_DEFAULT)
      result_face = s->spans[containing].face_id;
    /* End of this span is a boundary */
    if (s->spans[containing].end < *next_change)
      *next_change = s->spans[containing].end;
  }

  /* Next span starting after pos */
  if (i < s->count && s->spans[i].start < *next_change)
    *next_change = s->spans[i].start;

  if (delimiter_face >= 0 && !explicit_face)
    result_face = delimiter_face;
  size_t delimiter_pos = treesit_next_delimiter_face(buf, pos);
  if (delimiter_pos < *next_change)
    *next_change = delimiter_pos == pos ? pos + 1 : delimiter_pos;
  if (s->hover_valid) {
    if (pos < s->hover_start && s->hover_start < *next_change)
      *next_change = s->hover_start;
    if (pos >= s->hover_start && pos < s->hover_end) {
      result_face = s->hover_face;
      if (s->hover_end < *next_change)
        *next_change = s->hover_end;
    }
  }
  if (s->hover_valid && pos >= s->hover_start && pos < s->hover_end)
    return result_face;
  *next_change = overlay_next_change(buf, pos, *next_change);
  return textprop_remap_face_with_remappings(
      remappings, face_with_overlays(buf, pos, result_face));
}

bool textprop_clone_spans(const TextPropSpan *spans, size_t count,
                          TextPropSpan **out_spans) {
  *out_spans = NULL;
  if (!count)
    return true;

  TextPropSpan *copy = calloc(count, sizeof(*copy));
  if (!copy)
    return false;

  for (size_t i = 0; i < count; i++) {
    copy[i].start = spans[i].start;
    copy[i].end = spans[i].end;
    copy[i].face_id = spans[i].face_id;
    copy[i].props = prop_copy(spans[i].props);
  }
  *out_spans = copy;
  return true;
}

void textprop_free_spans(TextPropSpan *spans, size_t count) {
  if (!spans)
    return;
  for (size_t i = 0; i < count; i++)
    prop_free(spans[i].props);
  free(spans);
}

bool textprop_copy_range(Buffer *buf, size_t start, size_t end,
                         TextPropSpan **out_spans, size_t *out_count) {
  *out_spans = NULL;
  *out_count = 0;
  if (!buf || start >= end)
    return true;

  TextPropStore *s = &buf->props;

  size_t count = 0;
  for (size_t i = 0; i < s->count; i++) {
    if (s->spans[i].end > start && s->spans[i].start < end)
      count++;
  }
  if (!count)
    return true;

  TextPropSpan *copy = calloc(count, sizeof(*copy));
  if (!copy)
    return false;

  size_t out = 0;
  for (size_t i = 0; i < s->count; i++) {
    TextPropSpan source = s->spans[i];
    if (source.end <= start || source.start >= end)
      continue;
    copy[out].start = source.start < start ? 0 : source.start - start;
    copy[out].end = source.end > end ? end - start : source.end - start;
    copy[out].face_id = source.face_id;
    copy[out].props = prop_copy(source.props);
    out++;
  }

  *out_spans = copy;
  *out_count = out;
  return true;
}

void textprop_apply_spans(Buffer *buf, size_t destination,
                          const TextPropSpan *spans, size_t count) {
  if (!buf)
    return;
  static Lisp s_face = 0;
  lisp_cached_symbol(&s_face, "face");

  for (size_t i = 0; i < count; i++) {
    size_t start = destination + spans[i].start;
    size_t end = destination + spans[i].end;
    if (start >= end)
      continue;

    if (spans[i].face_id != FACE_DEFAULT)
      textprop_put(buf, start, end, s_face, lisp_from_int(spans[i].face_id));

    for (PropValue *pv = spans[i].props; pv; pv = pv->next)
      textprop_put(buf, start, end, pv->key, pv->value);
  }
}

Lisp textprop_get(Buffer *buf, size_t pos, Lisp prop) {
  TextPropStore *s = &buf->props;
  if (!s->count)
    return LISP_NIL;


  size_t i = ub_start(s, pos);
  while (i > 0) {
    i--;
    if (s->spans[i].end <= pos)
      break;
    if (s->spans[i].start <= pos && s->spans[i].props) {
      Lisp v = prop_get(s->spans[i].props, prop);
      /* Property presence is independent of Monad truth: frame index 0
       * is data, not an absent property. */
      if (!lisp_nil_p(v))
        return v;
    }
  }
  return LISP_NIL;
}

Lisp textprop_names_at(Buffer *buf, size_t pos) {
  TextPropStore *s = &buf->props;
  Lisp names = lisp_own(LISP_NIL);
  for (size_t i = ub_start(s, pos); i-- > 0 && s->spans[i].end > pos;)
    for (PropValue *p = s->spans[i].props; p; p = p->next) {
      Lisp known = lisp_memq(p->key, names);
      if (!lisp_is_cons(known) && !lisp_nil_p(p->value)) {
        Lisp longer = lisp_cons(p->key, names);
        lisp_drop(&names);
        names = longer;
      }
      lisp_drop(&known);
    }
  return names;
}

Lisp textprop_list_at(Buffer *buf, size_t pos) {
  Lisp names = textprop_names_at(buf, pos);
  Lisp list = lisp_own(LISP_NIL);
  for (Lisp at = names; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp name = lisp_car_borrowed(at);
    Lisp value = textprop_get(buf, pos, name);
    Lisp rest = lisp_cons(value ? value : LISP_NIL, list);
    lisp_drop(&list);
    list = lisp_cons(name, rest);
    lisp_drop(&rest);
  }
  lisp_drop(&names);
  return list;
}

size_t textprop_string_length;

static size_t text_length(const Buffer *buffer) {
  return buffer->rope ? rope_char_length(buffer->rope) : textprop_string_length;
}

size_t textprop_next_change(Buffer *buf, size_t pos) {
  TextPropStore *s = &buf->props;
  size_t buf_len = text_length(buf);
  if (!s->count)
    return buf_len;


  size_t nearest = buf_len;
  size_t i = ub_start(s, pos); /* first with start > pos */

  /* Span containing pos may end before nearest */
  if (i > 0 && s->spans[i - 1].end > pos && s->spans[i - 1].end < nearest)
    nearest = s->spans[i - 1].end;
  /* Next span starting after pos */
  if (i < s->count && s->spans[i].start < nearest)
    nearest = s->spans[i].start;

  return nearest;
}

size_t textprop_prev_change(Buffer *buf, size_t pos) {
  TextPropStore *s = &buf->props;
  if (!s->count || pos == 0)
    return 0;


  size_t nearest = 0;
  size_t i = lb_start(s, pos); /* first with start >= pos */

  if (i > 0) {
    /* Start of previous span */
    if (s->spans[i - 1].start > nearest)
      nearest = s->spans[i - 1].start;
    /* End of previous span (if < pos) */
    if (s->spans[i - 1].end < pos && s->spans[i - 1].end > nearest)
      nearest = s->spans[i - 1].end;
  }
  return nearest;
}

static bool property_changes_at(Buffer *buffer, size_t boundary, Lisp key) {
  if (!boundary)
    return false;
  Lisp left = textprop_get(buffer, boundary - 1, key);
  Lisp right = textprop_get(buffer, boundary, key);
  return !lisp_is_eq(left, right) && !lisp_equal(left, right);
}

size_t textprop_next_single_change(Buffer *buf, size_t pos, Lisp prop) {
  return textprop_next_change_before(buf, pos, prop, SIZE_MAX);
}

size_t textprop_next_change_before(Buffer *buf, size_t pos, Lisp prop,
                                   size_t limit) {
  TextPropStore *s = &buf->props;
  size_t length = text_length(buf);
  if (limit > length)
    limit = length;
  if (!s->count || pos >= limit)
    return limit;
  size_t nearest = limit;
  size_t first = ub_start(s, pos);
  while (first > 0 && s->spans[first - 1].end > pos)
    first--;
  /* Only intervals carrying this key can introduce its boundary. */
  for (size_t i = first; i < s->count; i++) {
    TextPropSpan *span = &s->spans[i];
    if (span->start >= nearest) /* In order: so do all others */
      break;
    if (span->end <= pos || !span->props ||
        lisp_nil_p(prop_get(span->props, prop)))
      continue;
    if (span->start > pos && property_changes_at(buf, span->start, prop))
      nearest = span->start;
    if (span->end > pos && span->end < nearest &&
        property_changes_at(buf, span->end, prop))
      nearest = span->end;
  }
  return nearest;
}

size_t textprop_prev_single_change(Buffer *buf, size_t pos, Lisp prop) {
  TextPropStore *s = &buf->props;
  if (!s->count || !pos)
    return 0;
  size_t nearest = 0;
  for (size_t i = lb_start(s, pos); i > 0;) {
    TextPropSpan *span = &s->spans[--i];
    if (!span->props || lisp_nil_p(prop_get(span->props, prop)))
      continue;
    if (span->start > nearest && property_changes_at(buf, span->start, prop))
      nearest = span->start;
    if (span->end < pos && span->end > nearest &&
        property_changes_at(buf, span->end, prop))
      nearest = span->end;
  }
  return nearest;
}

/* The first span from index FROM that has PROP, or the number of spans. */
static size_t property_span(const TextPropStore *s, Lisp prop, size_t from) {
  size_t i = from;
  while (i < s->count &&
         !(s->spans[i].props && !lisp_nil_p(prop_get(s->spans[i].props, prop))))
    i++;
  return i < s->count ? i : s->count;
}

bool textprop_property_present(Buffer *buf, Lisp prop) {
  if (!buf)
    return false;
  TextPropStore *s = &buf->props;
  size_t slot = 0;
  enum { SLOTS = sizeof(additions) / sizeof(*additions) };
  while (slot < SLOTS && additions[slot].key && additions[slot].key != prop)
    slot++;
  if (slot == SLOTS)
    return property_span(s, prop, 0) < s->count;
  additions[slot].key = prop;
  if (s->presence[slot].key == prop &&
      (s->presence[slot].generation == s->generation ||
       (!s->presence[slot].present &&
        s->presence[slot].added == additions[slot].count)))
    return s->presence[slot].present;

  /* Often the span that had it still does. */
  size_t span = property_span(s, prop, s->presence[slot].span);
  if (span == s->count && s->presence[slot].span)
    span = property_span(s, prop, 0);
  s->presence[slot].key = prop;
  s->presence[slot].generation = s->generation;
  s->presence[slot].added = additions[slot].count;
  s->presence[slot].present = span < s->count;
  s->presence[slot].span = span < s->count ? span : 0;
  return span < s->count;
}

bool textprop_is_readonly(Buffer *buf, size_t start, size_t end) {
  TextPropStore *s = &buf->props;
  if (!s->count)
    return false;


  static Lisp s_ro = 0;
  lisp_cached_symbol(&s_ro, "read-only");

  size_t i = ub_start(s, start);
  if (i > 0 && s->spans[i - 1].end > start)
    i--;

  for (; i < s->count && s->spans[i].start < end; i++) {
    if (s->spans[i].end <= start)
      continue;
    if (!s->spans[i].props)
      continue;
    if (lisp_is_true(prop_get(s->spans[i].props, s_ro)))
      return true;
  }
  return false;
}

/// Mutations

/*
 * textprop_replace_range — atomic range replacement for treesit.
 *
 * Replaces all overlapping spans with new_spans. This is the ONLY mutation treesit calls.
 * Cost: one memmove + one memcpy. No rebalancing.
 */
void textprop_replace_range(Buffer *buf, size_t start, size_t end,
                            const TextPropSpan *new_spans, size_t n) {
  TextPropStore *s = &buf->props;
  textprop_bump_generation(s);
  note_removed(buf);
  for (size_t i = 0; i < n; i++)
    if (face_is_tall(new_spans[i].face_id)) {
      note_tall_text(buf);
      break;
    }

  /* Tree-sitter owns the face_id part of a span, but it must not own the
   * whole `face' property.  The latter also contains user/font-lock faces,
   * rainbow delimiters, and transient show-paren faces.  Save those
   * properties before replacing syntax spans, then put them back below, also
   * where the replaced span reached out of the range. */
  typedef struct PreservedProps {
    size_t start, end;
    PropValue *props;
  } PreservedProps;
  size_t first = lb_start(s, start);
  if (first > 0 && s->spans[first - 1].end > start)
    first--;

  size_t old_last = lb_start(s, end);
  while (old_last < s->count && s->spans[old_last].start < end)
    old_last++;

  size_t preserved_count = 0;
  for (size_t i = first; i < old_last; i++)
    if (s->spans[i].props && s->spans[i].end > start)
      preserved_count++;

  PreservedProps *preserved =
      preserved_count ? calloc(preserved_count, sizeof *preserved) : NULL;
  if (preserved_count && !preserved)
    return;

  size_t preserved_used = 0;
  for (size_t i = first; i < old_last; i++) {
    TextPropSpan *old = &s->spans[i];
    if (!old->props || old->end <= start)
      continue;
    preserved[preserved_used++] = (PreservedProps){
        .start = old->start,
        .end = old->end,
        .props = prop_copy(old->props),
    };
  }

  /* Find the range of existing spans to replace. */
  size_t last = old_last;

  /* Free props of replaced spans.  Preserved copies above own their GC
   * references independently. */
  for (size_t i = first; i < last; i++)
    prop_free(s->spans[i].props);

  size_t old_n = last - first;
  if (!store_grow(s, s->count - old_n + n)) {
    for (size_t i = 0; i < preserved_used; i++)
      prop_free(preserved[i].props);
    free(preserved);
    return;
  }

  if (n != old_n && last < s->count)
    memmove(s->spans + first + n, s->spans + last,
            (s->count - last) * sizeof(TextPropSpan));

  s->count = s->count - old_n + n;

  if (n)
    memcpy(s->spans + first, new_spans, n * sizeof(TextPropSpan));

  /* Restore persistent and transient properties after the syntax replacement
   * has installed its face-only spans.  textprop_put merges them with the
   * new face_id without changing the syntax owner of the range. */
  for (size_t i = 0; i < preserved_used; i++) {
    for (PropValue *p = preserved[i].props; p; p = p->next)
      textprop_put(buf, preserved[i].start, preserved[i].end, p->key, p->value);
    prop_free(preserved[i].props);
  }
  free(preserved);
}

static bool same_props(const PropValue *a, PropValue *b) {
  size_t count = 0;
  for (; a; a = a->next, count++) {
    PropValue *other = b;
    while (other && !same_key(other->key, a->key))
      other = other->next;
    if (!other || !lisp_is_eq(other->value, a->value))
      return false;
  }
  for (; b; b = b->next)
    count--;
  return count == 0;
}

/* Join the spans from FIRST up to LAST with the ones before them when they are
 * next to each other and alike. */
static void join_spans(TextPropStore *s, size_t first, size_t last) {
  if (first == 0)
    first = 1;
  if (last > s->count)
    last = s->count;
  size_t kept = first;
  for (size_t i = first; i < last; i++) {
    TextPropSpan *before = &s->spans[kept - 1], *span = &s->spans[i];
    if (before->end == span->start && before->face_id == span->face_id &&
        same_props(before->props, span->props)) {
      before->end = span->end;
      prop_free(span->props);
    } else {
      s->spans[kept++] = *span;
    }
  }
  if (kept == last || first >= last)
    return;
  memmove(s->spans + kept, s->spans + last,
          (s->count - last) * sizeof(*s->spans));
  s->count -= last - kept;
}

void textprop_put(Buffer *buf, size_t start, size_t end, Lisp prop,
                  Lisp value) {
  if (!buf || start >= end)
    return;
  TextPropStore *s = &buf->props;
  textprop_bump_generation(s);
  note_added(buf, prop, value);



  size_t first = lb_start(s, start);
  if (first > 0 && s->spans[first - 1].end > start)
    first--;
  size_t last = first;
  while (last < s->count && s->spans[last].start < end)
    last++;

  if (first == last) {
    /* No overlapping spans — simple insert */
    if (!store_grow(s, s->count + 1))
      return;
    memmove(s->spans + first + 1, s->spans + first,
            (s->count - first) * sizeof(TextPropSpan));
    s->spans[first] = (TextPropSpan){.start = start,
                                     .end = end,
                                     .props = prop_set(NULL, prop, value),
                                     .face_id = FACE_DEFAULT};
    s->count++;
    join_spans(s, first, first + 2);
    return;
  }

  /* Overlay one key while preserving each unrelated property's exact
   * range. Merging all overlapping plists into one center used to spread
   * buttons, read-only, and faces across the entire assigned range. */
  size_t old_count = last - first;
  if (old_count > (SIZE_MAX - 3) / 2)
    return;
  size_t capacity = old_count * 2 + 3;
  TextPropSpan *replacement = calloc(capacity, sizeof(*replacement));
  if (!replacement)
    return;
  size_t used = 0, cursor = start;
  for (size_t i = first; i < last; i++) {
    TextPropSpan *span = &s->spans[i];
    if (span->start < start)
      replacement[used++] = (TextPropSpan){
          span->start, start, prop_copy(span->props), span->face_id};
    size_t begin = span->start > start ? span->start : start;
    size_t finish = span->end < end ? span->end : end;
    if (cursor < begin)
      replacement[used++] = (TextPropSpan){
          cursor, begin, prop_set(NULL, prop, value), FACE_DEFAULT};
    if (begin < finish) {
      replacement[used++] = (TextPropSpan){
          begin, finish, prop_set(prop_copy(span->props), prop, value),
          span->face_id};
      cursor = finish;
    }
    if (span->end > end)
      replacement[used++] = (TextPropSpan){
          end, span->end, prop_copy(span->props), span->face_id};
  }
  if (cursor < end)
    replacement[used++] = (TextPropSpan){
        cursor, end, prop_set(NULL, prop, value), FACE_DEFAULT};
  size_t count = s->count - old_count + used;
  if (!store_grow(s, count)) {
    for (size_t i = 0; i < used; i++)
      prop_free(replacement[i].props);
    free(replacement);
    return;
  }
  for (size_t i = first; i < last; i++)
    prop_free(s->spans[i].props);
  memmove(s->spans + first + used, s->spans + last,
          (s->count - last) * sizeof(*s->spans));
  memcpy(s->spans + first, replacement, used * sizeof(*replacement));
  s->count = count;
  free(replacement);
  join_spans(s, first, first + used + 1);
}

static bool face_value_equal(Lisp a, Lisp b) { return same_key(a, b); }

static bool face_value_contains(Lisp value, Lisp face) {
  if (lisp_is_pair(value)) {
    return face_value_contains(lisp_car_borrowed(value), face) ||
           face_value_contains(lisp_cdr_borrowed(value), face);
  }
  return !lisp_is_false(value) && face_value_equal(value, face);
}

static Lisp face_value_prepend(Lisp value, Lisp face) {
  if (lisp_is_false(value))
    return face;
  if (lisp_is_pair(value))
    return lisp_cons(face, value);
  return lisp_list_2(face, value);
}

static Lisp face_value_append(Lisp value, Lisp face) {
  if (lisp_is_false(value))
    return face;
  if (lisp_is_pair(value))
    return lisp_cons(lisp_car(value), face_value_append(lisp_cdr(value), face));
  return lisp_nil_p(value) ? lisp_list_1(face) : lisp_list_2(value, face);
}

static Lisp face_value_remove(Lisp value, Lisp face, bool *removed) {
  *removed = false;
  if (!lisp_is_pair(value)) {
    if (face_value_equal(value, face)) {
      *removed = true;
      return LISP_NIL;
    }
    return value;
  }

  /* Face properties can be proper lists or dotted pairs.  Treat both as
   * a small face expression tree; the old list-only loop silently skipped
   * the cdr of (face-a . face-b), leaving transient faces impossible to
   * remove. */
  bool removed_head = false;
  bool removed_tail = false;
  Lisp head = face_value_remove(lisp_car(value), face, &removed_head);
  Lisp tail = face_value_remove(lisp_cdr(value), face, &removed_tail);
  *removed = removed_head || removed_tail;
  if (!*removed)
    return value;
  if (lisp_is_false(head))
    return tail;
  if (lisp_is_false(tail))
    return head;
  return lisp_cons(head, tail);
}

static void add_face(Buffer *buf, size_t start, size_t end, Lisp face,
                     bool append) {
  if (!buf || start >= end)
    return;
  static Lisp s_face = 0;
  lisp_cached_symbol(&s_face, "face");

  /* Every face already there survives, including syntax spans that the range
   * only partly covers. */
  size_t next;
  for (size_t pos = start; pos < end; pos = next) {
    next = textprop_next_change(buf, pos);
    if (next <= pos || next > end)
      next = end;
    Lisp old = textprop_get(buf, pos, s_face);
    if (face_value_contains(old, face))
      continue;
    /* A list lets the syntax face beneath show through. */
    Lisp value = append ? face_value_append(old, face)
                        : face_value_prepend(old, face);
    if (!append && !lisp_is_pair(value) &&
        textprop_get_face(buf, pos) != FACE_DEFAULT)
      value = lisp_list_1(face);
    textprop_put(buf, pos, next, s_face, value);
  }
}

void textprop_add_face(Buffer *buf, size_t start, size_t end, Lisp face) {
  add_face(buf, start, end, face, false);
}

void textprop_append_face(Buffer *buf, size_t start, size_t end, Lisp face) {
  add_face(buf, start, end, face, true);
}

void textprop_remove_face(Buffer *buf, size_t start, size_t end, Lisp face) {
  if (!buf || start >= end)
    return;
  TextPropStore *s = &buf->props;
  textprop_bump_generation(s);
  note_removed(buf);

  static Lisp s_face = 0;
  lisp_cached_symbol(&s_face, "face");
  size_t first = lb_start(s, start);
  while (first > 0 && s->spans[first - 1].end > start)
    first--;
  for (size_t i = first; i < s->count && s->spans[i].start < end; i++) {
    TextPropSpan *span = &s->spans[i];
    if (!span->props)
      continue;
    for (PropValue *p = span->props; p; p = p->next) {
      if (!same_key(p->key, s_face))
        continue;
      if (!face_value_contains(p->value, face))
        break;
      bool removed = false;
      Lisp value = face_value_remove(p->value, face, &removed);
      if (removed) {
        if (lisp_is_false(value))
          span->props = prop_remove_key(span->props, s_face);
        else {
          /* It may be a part of the old value: own it before that goes. */
          (void)lisp_own(value);
          lisp_drop(&p->value);
          p->value = value;
        }
      }
      break;
    }
  }
}

void textprop_put_fast(Buffer *buf, size_t start, size_t end, Lisp prop,
                       Lisp value) {
  if (!buf || start >= end)
    return;
  TextPropStore *s = &buf->props;
  textprop_bump_generation(s);
  note_added(buf, prop, value);
  if (!store_grow(s, s->count + 1))
    return;
  /* Append (treesit emits in order) */
  s->spans[s->count++] = (TextPropSpan){.start = start,
                                        .end = end,
                                        .props = prop_set(NULL, prop, value),
                                        .face_id = FACE_DEFAULT};
}

void textprop_remove(Buffer *buf, size_t start, size_t end) {
  if (!buf || start >= end)
    return;
  TextPropStore *s = &buf->props;
  textprop_bump_generation(s);
  note_removed(buf);



  size_t first = lb_start(s, start);
  if (first > 0 && s->spans[first - 1].end > start)
    first--;

  typedef struct {
    size_t s, e;
    PropValue *p;
    int face_id;
  } Snap;
  size_t cap = 8;
  Snap *snaps = malloc(cap * sizeof *snaps);
  size_t n_snaps = 0;
  if (!snaps)
    return;

  size_t last = first;
  while (last < s->count && s->spans[last].start < end) {
    if (n_snaps >= cap) {
      cap *= 2;
      snaps = realloc(snaps, cap * sizeof *snaps);
    }
    snaps[n_snaps++] = (Snap){s->spans[last].start, s->spans[last].end,
                              s->spans[last].props, s->spans[last].face_id};
    s->spans[last].props = NULL;
    last++;
  }

  s->count -= (last - first);
  memmove(s->spans + first, s->spans + last,
          (s->count - first) * sizeof(TextPropSpan));

  for (size_t si = 0; si < n_snaps; si++) {
    size_t ns = snaps[si].s, ne = snaps[si].e; /* stored coords */
    PropValue *snap = snaps[si].p;

    if (ns < start) {
      size_t ins = lb_start(s, ns);
      if (store_grow(s, s->count + 1)) {
        memmove(s->spans + ins + 1, s->spans + ins,
                (s->count - ins) * sizeof(TextPropSpan));
        s->spans[ins] = (TextPropSpan){.start = ns,
                                       .end = start,
                                       .props = prop_copy(snap),
                                       .face_id = snaps[si].face_id};
        s->count++;
      }
    }
    if (ne > end) {
      size_t ins = lb_start(s, end);
      if (store_grow(s, s->count + 1)) {
        memmove(s->spans + ins + 1, s->spans + ins,
                (s->count - ins) * sizeof(TextPropSpan));
        s->spans[ins] = (TextPropSpan){.start = end,
                                       .end = ne,
                                       .props = prop_copy(snap),
                                       .face_id = snaps[si].face_id};
        s->count++;
      }
    }
    prop_free(snap);
  }
  free(snaps);
}

/* Make POS a boundary of the span at INDEX if it is inside. */
static bool split_span(TextPropStore *s, size_t index, size_t pos) {
  TextPropSpan *span = &s->spans[index];
  if (pos <= span->start || pos >= span->end)
    return false;
  if (!store_grow(s, s->count + 1))
    return false;
  span = &s->spans[index];
  memmove(span + 2, span + 1, (s->count - index - 1) * sizeof(*span));
  s->count++;
  span[1] = (TextPropSpan){pos, span->end, prop_copy(span->props), span->face_id};
  span->end = pos;
  return true;
}

void textprop_remove_property(Buffer *buf, size_t start, size_t end,
                              Lisp prop) {
  if (!buf || start >= end)
    return;
  TextPropStore *s = &buf->props;
  textprop_bump_generation(s);
  note_removed(buf);

  /* Only the spans that have the property change; the others keep theirs, such
   * as faces, exactly. */
  size_t first = lb_start(s, start), i;
  if (first > 0 && s->spans[first - 1].end > start)
    first--;
  for (i = first; i < s->count && s->spans[i].start < end; i++) {
    bool found = false;
    for (PropValue *p = s->spans[i].props; p && !found; p = p->next)
      found = same_key(p->key, prop);
    if (!found)
      continue;
    if (split_span(s, i, start))
      i++;
    split_span(s, i, end);
    s->spans[i].props = prop_remove_key(s->spans[i].props, prop);
  }
  join_spans(s, first, i + 1);
}

/* ── Property snapshots for undo ────────────────────────────────────────── */

void textprop_snapshot_init(TextPropSnapshot *snapshot) {
  if (!snapshot)
    return;
  snapshot->spans = NULL;
  snapshot->count = 0;
  snapshot->extent = 0;
}

void textprop_snapshot_free(TextPropSnapshot *snapshot) {
  if (!snapshot)
    return;
  for (size_t i = 0; i < snapshot->count; i++)
    prop_free(snapshot->spans[i].props);
  free(snapshot->spans);
  textprop_snapshot_init(snapshot);
}

bool textprop_snapshot_range(Buffer *buf, size_t start, size_t end,
                             TextPropSnapshot *snapshot) {
  if (!snapshot)
    return false;
  textprop_snapshot_free(snapshot);
  if (!buf || start >= end)
    return true;
  snapshot->extent = end - start;
  if (!buf->props.count)
    return true;

  TextPropStore *s = &buf->props;
  size_t first = lb_start(s, start);
  if (first > 0 && s->spans[first - 1].end > start)
    first--;

  size_t count = 0;
  for (size_t i = first; i < s->count && s->spans[i].start < end; i++)
    if (s->spans[i].end > start)
      count++;
  if (!count)
    return true;

  snapshot->spans = calloc(count, sizeof *snapshot->spans);
  if (!snapshot->spans)
    return false;

  for (size_t i = first; i < s->count && s->spans[i].start < end; i++) {
    const TextPropSpan *src = &s->spans[i];
    if (src->end <= start)
      continue;
    size_t clipped_start = src->start < start ? start : src->start;
    size_t clipped_end = src->end > end ? end : src->end;
    TextPropSpan *dst = &snapshot->spans[snapshot->count++];
    dst->start = clipped_start - start;
    dst->end = clipped_end - start;
    dst->props = prop_copy(src->props);
    dst->face_id = src->face_id;
  }
  return true;
}

bool textprop_snapshot_append(TextPropSnapshot *dst,
                              const TextPropSnapshot *tail) {
  if (!dst || !tail)
    return false;
  if (tail->extent > SIZE_MAX - dst->extent ||
      tail->count > SIZE_MAX - dst->count)
    return false;

  size_t base = dst->extent;
  if (!tail->count) {
    dst->extent += tail->extent;
    return true;
  }
  size_t total = dst->count + tail->count;
  if (total > SIZE_MAX / sizeof *dst->spans)
    return false;
  TextPropSpan *grown = realloc(dst->spans, total * sizeof *grown);
  if (!grown)
    return false;
  dst->spans = grown;

  size_t old_count = dst->count;
  for (size_t i = 0; i < tail->count; i++) {
    const TextPropSpan *src = &tail->spans[i];
    TextPropSpan *out = &dst->spans[old_count + i];
    *out = (TextPropSpan){
        .start = base + src->start,
        .end = base + src->end,
        .props = prop_copy(src->props),
        .face_id = src->face_id,
    };
  }
  dst->count = total;
  dst->extent += tail->extent;
  return true;
}

void textprop_snapshot_restore(Buffer *buf, size_t start,
                               const TextPropSnapshot *snapshot) {
  if (buf)
    textprop_bump_generation(&buf->props);
  if (!buf || !snapshot || !snapshot->extent)
    return;
  TextPropStore *s = &buf->props;

  /* Insertion can inherit/extend a span crossing the insertion point.  Undo
   * needs the deleted interval exactly as it was, including gaps where the
   * deleted text carried no properties, so clear the *entire* snapped range
   * before splicing the deep snapshot back in. */
  textprop_remove(buf, start, start + snapshot->extent);

  for (size_t i = 0; i < snapshot->count; i++) {
    const TextPropSpan *src = &snapshot->spans[i];
    size_t at = lb_start(s, start + src->start);
    if (!store_grow(s, s->count + 1))
      return;
    memmove(s->spans + at + 1, s->spans + at,
            (s->count - at) * sizeof *s->spans);
    if (span_is_tall(src))
      note_tall_text(buf);
    s->spans[at] = (TextPropSpan){
        .start = start + src->start,
        .end = start + src->end,
        .props = prop_copy(src->props),
        .face_id = src->face_id,
    };
    s->count++;
  }
}

/// Compatibility wrappers

/* Text shown differently wraps differently. */
static void note_display_change(Buffer *buf, Lisp prop) {
  static Lisp display;
  static Lisp invisible;
  if (lisp_is_eq(prop, lisp_cached_symbol(&display, "display")) ||
      lisp_is_eq(prop, lisp_cached_symbol(&invisible, "invisible")))
    buf->wrap_cache.valid = false;
}

void put_text_property(Buffer *buf, size_t start, size_t end, Lisp prop,
                       Lisp value) {
  note_display_change(buf, prop);
  textprop_put(buf, start, end, prop, value);
}

void put_text_property_fast(Buffer *buf, size_t start, size_t end, Lisp prop,
                            Lisp value) {
  textprop_put_fast(buf, start, end, prop, value);
}

Lisp get_text_property(Buffer *buf, size_t pos, Lisp prop) {
  return textprop_get(buf, pos, prop);
}

int get_text_property_face(Buffer *buf, size_t pos) {
  return textprop_get_face(buf, pos);
}

int get_face_id_and_next_change(Buffer *buf, size_t pos, size_t limit,
                                size_t *nc) {
  return textprop_get_face_and_next_change(buf, pos, limit, nc);
}

Lisp get_text_property_field(Buffer *buf, size_t pos) {
  static Lisp s_field = 0;
  return textprop_get(buf, pos, lisp_cached_symbol(&s_field, "field"));
}

size_t next_property_change(Buffer *buf, size_t pos) {
  return textprop_next_change(buf, pos);
}

size_t previous_property_change(Buffer *buf, size_t pos) {
  return textprop_prev_change(buf, pos);
}

size_t next_single_property_change(Buffer *buf, size_t pos, Lisp prop) {
  return textprop_next_single_change(buf, pos, prop);
}

size_t previous_single_property_change(Buffer *buf, size_t pos, Lisp prop) {
  return textprop_prev_single_change(buf, pos, prop);
}

void remove_text_properties(Buffer *buf, size_t start, size_t end) {
  textprop_remove(buf, start, end);
}

void remove_text_property(Buffer *buf, size_t start, size_t end, Lisp prop) {
  note_display_change(buf, prop);
  textprop_remove_property(buf, start, end, prop);
}

void clear_text_properties(Buffer *buf) { textprop_store_clear(&buf->props); }

bool is_range_readonly(Buffer *buf, size_t start, size_t end) {
  return textprop_is_readonly(buf, start, end);
}

/// Lisp

/* What has the properties that OBJECT, the last argument, means.  For a string
 * that is NULL if it has none and CREATE is false.  To be closed. */
static Buffer *open_object(Lisp object, bool create) {
  if (!object || lisp_nil_p(object))
    return current_buffer;
  return lisp_is_string(object) ? string_props_open(object, create)
                                : buffer_from_lisp_checked(object);
}

static void close_object(Buffer *opened) {
  if (opened && !opened->rope)
    string_props_close();
}

/* The position that VALUE, argument ARGUMENT of WHO, is. */
static size_t position_of(const char *who, int argument, Lisp value) {
  int64_t position = integer_or_marker(who, argument, value);
  return position < 0 ? 0 : (size_t)position;
}

static Lisp lisp_put_text_property(Lisp start, Lisp end, Lisp prop,
                                   Lisp value, Lisp object) {
  size_t from = position_of("put-text-property", 1, start);
  size_t to = position_of("put-text-property", 2, end);
  Buffer *buffer = open_object(object, true);
  undo_record_property(buffer, from, to, prop);
  put_text_property(buffer, from, to, prop, value);
  close_object(buffer);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_get_text_property(Lisp pos, Lisp prop, Lisp object) {
  size_t position = position_of("get-text-property", 1, pos);
  Buffer *buffer = open_object(object, false);
  if (!buffer)
    return lisp_own(LISP_NIL);
  /* textprop_get returns a borrowed value held by the span.  Primitive
   * results cross the embedding ABI as owned references; retain the value
   * before the bridge releases the returned result. */
  Lisp value = get_text_property(buffer, position, prop);
  value = lisp_own(value ? value : LISP_NIL);
  close_object(buffer);
  return value;
}

/* Those of START to END, or of all of it, become the plist PROPERTIES. */
static void set_properties(Buffer *buffer, size_t start, size_t end,
                           Lisp properties) {
  for (; lisp_is_pair(properties) &&
         lisp_is_pair(lisp_cdr_borrowed(properties));
       properties = lisp_cdr_borrowed(lisp_cdr_borrowed(properties))) {
    undo_record_property(buffer, start, end, lisp_car_borrowed(properties));
    put_text_property(buffer, start, end, lisp_car_borrowed(properties),
                      lisp_car_borrowed(lisp_cdr_borrowed(properties)));
  }
}

static Lisp propertize(Lisp string, Lisp properties) {
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("propertize", 1, string);
  size_t bytes = lisp_string_length(string);
  Lisp result = lisp_string_n(lisp_c_string(string), bytes);
  size_t length = lisp_string_characters(lisp_c_string(string), bytes);
  string_props_copy(string, 0, length, result, 0);
  set_properties(string_props_open(result, true), 0, length, properties);
  string_props_close();
  return result;
}

/* Return the effective face used by the renderer at POS.  This deliberately
 * goes through the same resolver as draw_buffer(), so display-only features
 * such as show-paren cannot pass a property test while remaining invisible. */
static Lisp lisp_face_id_at_position(Lisp pos) {
  if (!lisp_is_integer(pos))
    lisp_wrong_type_arg("face-id-at-position", 1, pos);
  if (!current_buffer)
    return lisp_from_int(FACE_DEFAULT);
  treesit_reparse_if_needed(current_buffer);
  return lisp_from_int(
      get_text_property_face(current_buffer, lisp_to_size_t(pos)));
}

static Lisp lisp_remove_text_properties(Lisp start, Lisp end, Lisp props,
                                        Lisp object) {
  size_t beg = position_of("remove-text-properties", 1, start);
  size_t finish = position_of("remove-text-properties", 2, end);
  Buffer *buffer = open_object(object, false);
  if (!buffer)
    return LISP_NIL;
  if (lisp_is_null(props))
    remove_text_properties(buffer, beg, finish);
  while (lisp_is_pair(props)) {
    undo_record_property(buffer, beg, finish, lisp_car(props));
    remove_text_property(buffer, beg, finish, lisp_car(props));
    props = lisp_cdr(props);
    if (lisp_is_pair(props)) // Its value, which does not matter
      props = lisp_cdr(props);
  }
  close_object(buffer);
  return LISP_T;
}

static Lisp set_text_properties(Lisp start, Lisp end, Lisp properties,
                                Lisp object) {
  size_t from = position_of("set-text-properties", 1, start);
  size_t to = position_of("set-text-properties", 2, end);
  Buffer *buffer = open_object(object, lisp_is_pair(properties));
  if (!buffer)
    return lisp_own(LISP_NIL);
  textprop_remove(buffer, from, to);
  set_properties(buffer, from, to, properties);
  close_object(buffer);
  return lisp_own(LISP_T);
}

static Lisp text_properties_at(Lisp position, Lisp object) {
  size_t at = position_of("text-properties-at", 1, position);
  Buffer *buffer = open_object(object, false);
  if (!buffer)
    return lisp_own(LISP_NIL);
  Lisp list = textprop_list_at(buffer, at);
  close_object(buffer);
  return list;
}

static Lisp clear_properties(Lisp start, Lisp end) {
  textprop_remove(current_buffer, lisp_to_size_t(start), lisp_to_size_t(end));
  return lisp_own(LISP_NIL);
}

static Lisp lisp_next_property_change(Lisp pos_lisp) {
  if (!current_buffer)
    return LISP_NIL;
  size_t pos =
      lisp_is_integer(pos_lisp) ? lisp_to_size_t(pos_lisp) : current_buffer->pt;
  return lisp_from_size_t(next_property_change(current_buffer, pos));
}

static Lisp lisp_previous_property_change(Lisp pos_lisp) {
  if (!current_buffer)
    return LISP_NIL;
  size_t pos =
      lisp_is_integer(pos_lisp) ? lisp_to_size_t(pos_lisp) : current_buffer->pt;
  return lisp_from_size_t(previous_property_change(current_buffer, pos));
}

/* These take a position and a property, as in Emacs, or the other way round.
 * Without a change up to LIMIT they return that, or nil. */
static Lisp single_property_change(Lisp position, Lisp property, Lisp object,
                                   Lisp limit, bool forward) {
  bool swapped_order = lisp_is_symbol(position) && !lisp_nil_p(position);
  if (swapped_order) {
    Lisp swapped = position;
    position = property;
    property = swapped;
  }
  Buffer *buffer = !object || LISP_UNBOUND_P(object) || lisp_nil_p(object)
                       ? current_buffer
                       : buffer_from_lisp_checked(object);
  if (!buffer)
    return lisp_own(LISP_NIL);
  Marker *marker = marker_of(position);
  size_t from = marker                      ? marker->position
                : lisp_is_integer(position) ? lisp_to_size_t(position)
                                            : buffer->pt;
  if (!LISP_UNBOUND_P(limit) && (marker = marker_of(limit)))
    limit = lisp_from_size_t(marker->position);
  bool limited = !LISP_UNBOUND_P(limit) && lisp_is_integer(limit);
  size_t end = rope_char_length(buffer->rope);
  size_t bound = limited ? lisp_to_size_t(limit) : forward ? end : 0;
  size_t change =
      forward ? next_single_property_change(buffer, from, property)
              : previous_single_property_change(buffer, from, property);
  bool found = forward ? change > from && change < bound
                       : change < from && change > bound;
  if (found || swapped_order)
    return lisp_from_size_t(change);
  return limited ? lisp_own(limit) : lisp_own(LISP_NIL);
}

/* The same in STRING, where the end is no change. */
static Lisp string_property_change(Lisp position, Lisp property, Lisp string,
                                   Lisp limit, bool forward) {
  if (!lisp_is_integer(position))
    lisp_wrong_type_arg("next-single-property-change", 1, position);
  size_t from = lisp_to_size_t(position), change = 0, end = 0;
  Buffer *properties = string_props_open(string, false);
  if (properties) {
    end = textprop_string_length;
    if (forward)
      change = property ? next_single_property_change(properties, from, property)
                        : next_property_change(properties, from);
    else
      change = property
                   ? previous_single_property_change(properties, from, property)
                   : previous_property_change(properties, from);
    string_props_close();
  }
  bool limited = limit && !LISP_UNBOUND_P(limit) && lisp_is_integer(limit);
  size_t bound = limited ? lisp_to_size_t(limit) : forward ? end : 0;
  bool found = properties && (forward ? change > from && change < bound
                                      : change < from && change > bound);
  return found     ? lisp_from_size_t(change)
         : limited ? lisp_own(limit)
                   : lisp_own(LISP_NIL);
}

static Lisp lisp_next_single_property_change(Lisp position, Lisp property,
                                             Lisp object, Lisp limit) {
  if (object && lisp_is_string(object))
    return string_property_change(position, property, object, limit, true);
  return single_property_change(position, property, object, limit, true);
}

static Lisp lisp_previous_single_property_change(Lisp position, Lisp property,
                                                 Lisp object, Lisp limit) {
  if (object && lisp_is_string(object))
    return string_property_change(position, property, object, limit, false);
  return single_property_change(position, property, object, limit, false);
}

bool textprop_set_mouse_face(Buffer *buffer, size_t position, bool inside) {
  if (!buffer)
    return false;
  TextPropStore *store = &buffer->props;
  static Lisp mouse_face = 0;
  Lisp key = lisp_cached_symbol(&mouse_face, "mouse-face");
  Lisp value = inside ? textprop_get(buffer, position, key) : LISP_NIL;
  int face = face_value_id(value);
  bool valid = face >= 0;
  size_t start = position, end = position;
  if (valid) {
    /* Walk the property's contiguous range, including spans split by
     * independent faces or metadata. */
    while (start > 0 &&
           face_value_equal(textprop_get(buffer, start - 1, key), value))
      start = textprop_prev_single_change(buffer, start, key);
    end = textprop_next_single_change(buffer, position, key);
    size_t limit = rope_char_length(buffer->rope);
    while (end < limit &&
           face_value_equal(textprop_get(buffer, end, key), value))
      end = textprop_next_single_change(buffer, end, key);
  }
  if (valid == store->hover_valid &&
      (!valid || (start == store->hover_start && end == store->hover_end &&
                  face == store->hover_face)))
    return false;
  textprop_bump_generation(store);
  store->hover_valid = valid;
  store->hover_start = start;
  store->hover_end = end;
  store->hover_face = face;
  return true;
}

static Lisp lisp_text_property_hover(Lisp position) {
  bool inside = lisp_is_integer(position);
  textprop_set_mouse_face(current_buffer, inside ? lisp_to_size_t(position) : 0,
                          inside);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_add_face_text_property(Lisp start, Lisp end, Lisp face,
                                        Lisp append, Lisp object) {
  if (!lisp_is_integer(start) || !lisp_is_integer(end))
    lisp_errorf("add-face-text-property", "positions must be integers");
  Buffer *buffer = open_object(object, true);
  add_face(buffer, lisp_to_size_t(start), lisp_to_size_t(end), face,
           !LISP_UNBOUND_P(append) && lisp_is_true(append));
  close_object(buffer);
  return lisp_own(LISP_NIL);
}

/* Take each of FACES away from the text, and leave its other faces. */
static Lisp lisp_remove_faces(Lisp start, Lisp end, Lisp faces) {
  if (!lisp_is_integer(start) || !lisp_is_integer(end))
    lisp_errorf("remove-faces", "positions must be integers");
  size_t from = lisp_to_size_t(start), to = lisp_to_size_t(end);
  for (; lisp_is_cons(faces); faces = lisp_cdr_borrowed(faces))
    textprop_remove_face(current_buffer, from, to, lisp_car_borrowed(faces));
  return lisp_own(LISP_NIL);
}

/* Add faces to several parts at once: SPANS are (START END FACE), counted from
 * OFFSET, and later ones come before the earlier. */
static Lisp lisp_add_face_spans(Lisp offset, Lisp spans) {
  if (!lisp_is_integer(offset))
    lisp_errorf("add-face-spans", "positions must be integers");
  size_t origin = lisp_to_size_t(offset);
  size_t length = rope_char_length(current_buffer->rope);
  for (; lisp_is_cons(spans); spans = lisp_cdr_borrowed(spans)) {
    Lisp span = lisp_car_borrowed(spans);
    if (!lisp_is_cons(span) || !lisp_is_cons(lisp_cdr_borrowed(span)) ||
        !lisp_is_cons(lisp_cdr_borrowed(lisp_cdr_borrowed(span))) ||
        !lisp_is_integer(lisp_car_borrowed(span)) ||
        !lisp_is_integer(lisp_car_borrowed(lisp_cdr_borrowed(span))))
      lisp_wrong_type_arg("add-face-spans", 2, span);
    Lisp rest = lisp_cdr_borrowed(span);
    size_t start = origin + lisp_to_size_t(lisp_car_borrowed(span));
    size_t end = origin + lisp_to_size_t(lisp_car_borrowed(rest));
    if (start < end && end <= length)
      add_face(current_buffer, start, end,
               lisp_car_borrowed(lisp_cdr_borrowed(rest)), false);
  }
  return lisp_own(LISP_NIL);
}

static Lisp lisp_remove_face_text_property(Lisp start, Lisp end, Lisp property,
                                           Lisp face) {
  (void)property; // Always `face', as in the Emacs function's callers
  if (!lisp_is_integer(start) || !lisp_is_integer(end))
    lisp_errorf("font-lock--remove-face-from-text-property",
                "positions must be integers");
  textprop_remove_face(current_buffer, lisp_to_size_t(start),
                       lisp_to_size_t(end), face);
  return lisp_own(LISP_NIL);
}

bool textprop_activate_button(Buffer *buffer, size_t position) {
  if (!buffer)
    return false;
  Lisp key = lisp_from_utf8_symbol("category");
  bool typed = lisp_is_true(char_property_at(buffer, position, key));
  lisp_drop(&key);
  if (typed) { /* One of button.el */
    Lisp at = lisp_from_size_t(position);
    Lisp pushed = lisp_call_named("push-button", 1, &at);
    bool done = lisp_is_true(pushed);
    lisp_drop(&pushed);
    lisp_drop(&at);
    return done;
  }
  key = lisp_from_utf8_symbol("button");
  bool button = !lisp_is_false(textprop_get(buffer, position, key));
  lisp_drop(&key);
  if (!button)
    return false;
  key = lisp_from_utf8_symbol("action");
  Lisp action = lisp_own(textprop_get(buffer, position, key));
  lisp_drop(&key);
  if (lisp_is_symbol(action)) {
    Lisp symbol_text = lisp_symbol_to_string(action);
    char *name = lisp_to_locale_string(symbol_text);
    lisp_drop(&symbol_text);
    lisp_drop(&action);
    action = lisp_lookup(name, NULL);
    free(name);
  }
  if (!lisp_is_true(lisp_procedure_p(action))) {
    lisp_drop(&action);
    return false;
  }
  /* Keep action alive even if it kills the buffer holding its property. */
  Lisp argument = lisp_from_size_t(position);
  Lisp result = lisp_call_1(action, argument);
  lisp_drop(&result);
  lisp_drop(&argument);
  lisp_drop(&action);
  return true;
}

/* (textprop--set-viewport START END): what drawing tells about a window.
 * Tests need it, as nothing is drawn in batch mode. */
static Lisp lisp_set_viewport(Lisp start, Lisp end) {
  textprop_set_viewport(current_buffer, lisp_to_size_t(start),
                        lisp_to_size_t(end));
  return LISP_NIL;
}

void init_textprop_bindings(void) {
  string_props_init();
  lisp_c_define_gsubr("elisp--propertize", 1, 0, 1, propertize);
  lisp_c_define_gsubr("set-text-properties", 3, 1, 0, set_text_properties);
  lisp_c_define_gsubr("text-properties-at", 1, 1, 0, text_properties_at);
  lisp_c_define_gsubr("textprop--set-viewport", 2, 0, 0, lisp_set_viewport);
  lisp_c_define_gsubr("%text-property-hover", 1, 0, 0,
                      lisp_text_property_hover);
  lisp_c_define_gsubr("font-lock--remove-face-from-text-property", 4, 0, 0,
                      lisp_remove_face_text_property);
  lisp_c_define_gsubr("add-face-text-property", 3, 2, 0,
                      lisp_add_face_text_property);
  lisp_c_define_gsubr("remove-faces", 3, 0, 0, lisp_remove_faces);
  lisp_c_define_gsubr("add-face-spans", 2, 0, 0, lisp_add_face_spans);
  lisp_c_define_gsubr("put-text-property", 4, 1, 0, lisp_put_text_property);
  lisp_c_define_gsubr("get-text-property", 2, 1, 0, lisp_get_text_property);
  lisp_c_define_gsubr("face-id-at-position", 1, 0, 0, lisp_face_id_at_position);
  lisp_c_define_gsubr("remove-text-properties", 3, 1, 0,
                      lisp_remove_text_properties);
  lisp_c_define_gsubr("elisp--clear-text-properties", 2, 0, 0,
                      clear_properties);
  lisp_c_define_gsubr("next-property-change", 0, 1, 0,
                      lisp_next_property_change);
  lisp_c_define_gsubr("previous-property-change", 0, 1, 0,
                      lisp_previous_property_change);
  lisp_c_define_gsubr("next-single-property-change", 1, 3, 0,
                      lisp_next_single_property_change);
  lisp_c_define_gsubr("previous-single-property-change", 1, 3, 0,
                      lisp_previous_single_property_change);
}
