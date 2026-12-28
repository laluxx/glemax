#include "textprop.h"
#include "buffer.h"
#include "faces.h"
#include "lisp.h"
#include "rope.h"
#include "trace.h"
#include "treesit.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/// PropValue helpers

Lisp prop_get(PropValue *pv, Lisp key) {
  while (pv) {
    if (lisp_is_eq(pv->key, key) || lisp_is_true(lisp_equal_p(pv->key, key)))
      return pv->value;
    pv = pv->next;
  }
  return LISP_NIL;
}

static PropValue *prop_set(PropValue *pv, Lisp key, Lisp value) {
  for (PropValue *p = pv; p; p = p->next) {
    if (lisp_is_eq(p->key, key) || lisp_is_true(lisp_equal_p(p->key, key))) {
      lisp_gc_protect_object(value);
      lisp_gc_unprotect_object(p->value);
      p->value = value;
      return pv;
    }
  }
  PropValue *n = malloc(sizeof *n);
  if (!n)
    return pv;
  lisp_gc_protect_object(key);
  lisp_gc_protect_object(value);
  n->key = key;
  n->value = value;
  n->next = pv;
  return n;
}

static PropValue *prop_remove_key(PropValue *pv, Lisp key) {
  PropValue **link = &pv;
  while (*link) {
    PropValue *item = *link;
    if (lisp_is_eq(item->key, key) ||
        lisp_is_true(lisp_equal_p(item->key, key))) {
      *link = item->next;
      lisp_gc_unprotect_object(item->key);
      lisp_gc_unprotect_object(item->value);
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
    lisp_gc_unprotect_object(pv->key);
    lisp_gc_unprotect_object(pv->value);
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
    lisp_gc_protect_object(src->key);
    lisp_gc_protect_object(src->value);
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
  s->dirty_from = SIZE_MAX;
  s->pending_delta = 0;
  s->highlighted_end = 0;
  s->generation = 1;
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
  s->dirty_from = SIZE_MAX;
  s->pending_delta = 0;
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
// (all positions are in TRUE / virtual coords after delta is applied)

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

// Internal: apply pending delta to spans in [from, upto)
//
// This is the lazy flush. Called when we need true coordinates for a region
// that was dirty. Marks dirty_from forward after applying.

static void flush_delta_upto(TextPropStore *s, size_t upto) {
  if (!s->pending_delta || s->dirty_from == SIZE_MAX || s->dirty_from >= upto)
    return;

  size_t first = lb_start(s, s->dirty_from);
  size_t last = lb_start(s, upto); /* first span with start >= upto */

  int32_t d = s->pending_delta;
  for (size_t i = first; i < last; i++) {
    s->spans[i].start = (size_t)((ssize_t)s->spans[i].start + d);
    s->spans[i].end = (size_t)((ssize_t)s->spans[i].end + d);
  }

  /* Advance dirty_from to upto */
  s->dirty_from = upto;

  /* Check if any dirty spans remain beyond the new dirty_from */
  size_t next_dirty = lb_start(s, s->dirty_from);
  if (next_dirty >= s->count) {
    /* No more spans at or beyond dirty_from — fully clean */
    s->dirty_from = SIZE_MAX;
    s->pending_delta = 0;
  }
  /* else: keep pending_delta as-is, dirty_from stays at upto */
}

/// Viewport tracking

void textprop_set_viewport(Buffer *buf, size_t vis_start, size_t vis_end) {
  TextPropStore *s = &buf->props;

  /* Flush lazy delta for newly visible region */
  if (s->pending_delta && s->dirty_from != SIZE_MAX && vis_end > s->dirty_from)
    flush_delta_upto(s, vis_end);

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

/* Convert a true char position to stored coords.
   Visible/clean spans: stored == true.
   Dirty spans (>= dirty_from): stored = true - pending_delta.
   Call this before writing any .start/.end into the array. */
static inline size_t true_to_stored(const TextPropStore *s, size_t pos) {
  if (s->pending_delta && s->dirty_from != SIZE_MAX && pos >= s->dirty_from)
    return (size_t)((ssize_t)pos - s->pending_delta);
  return pos;
}

/* The inverse of true_to_stored.  Tree-sitter produces positions in the
 * current buffer, while the lazy suffix in the property store deliberately
 * remains in its pre-edit coordinates until it becomes visible. */
static inline size_t stored_to_true(const TextPropStore *s, size_t pos) {
  if (s->pending_delta && s->dirty_from != SIZE_MAX && pos >= s->dirty_from)
    return (size_t)((ssize_t)pos + s->pending_delta);
  return pos;
}

uint64_t textprop_generation(const Buffer *buf) {
  return buf ? buf->props.generation : 0;
}

/// Edit adjustments

void textprop_adjust_insert(Buffer *buf, size_t pos, size_t count) {
  if (!count)
    return;
  TextPropStore *s = &buf->props;
  if (!s->count)
    return;

  /* The compact lazy representation encodes exactly one suffix transform:
   * every stored span at/after dirty_from has the same pending_delta.  Two
   * edits at different positions require a piecewise transform, so never
   * merge them into the scalar delta.  Materialize the prior edit first;
   * the new edit can then become the next lazy suffix transform. */
  if (s->pending_delta && s->dirty_from != SIZE_MAX)
    flush_delta_upto(s, SIZE_MAX);

  /* A zero viewport means rendering has not established a lazy boundary
     yet.  In that state all existing spans must move eagerly; deferring a
     suffix shift makes the first incremental syntax refresh observe mixed
     true/stored coordinates. */
  size_t vis_end = s->visible_end ? s->visible_end : SIZE_MAX;

  /* Step 1: flush any existing pending delta for the visible region FIRST.
     This ensures visible spans are in true coords before we touch them.
     Without this, a second edit would see stale coords. */
  if (s->pending_delta && s->dirty_from != SIZE_MAX && s->dirty_from < vis_end)
    flush_delta_upto(s, vis_end);

  /* Step 2: eagerly shift spans whose START is in [pos, vis_end).
     These are visible and in true coords (just flushed above). */
  size_t first = lb_start(s, pos);

  /* Handle the straddling span: start < pos, end > pos.
     Its start doesn't move, but its end does. Only do this if its
     start < vis_end (guaranteed since start < pos and pos could be anywhere).
   */
  if (first > 0) {
    TextPropSpan *sp = &s->spans[first - 1];
    if (sp->start < vis_end && sp->end > pos)
      sp->end += count;
  }

  /* Shift all spans starting in [pos, vis_end) */
  for (size_t i = first; i < s->count; i++) {
    if (s->spans[i].start >= vis_end)
      break;
    s->spans[i].start += count;
    s->spans[i].end += count;
  }

  /* Step 3: accumulate lazy delta for everything at or beyond vis_end.
     dirty_from = vis_end (if insert was inside viewport) or pos (if outside).
     If there is no old span in the lazy suffix, there is nothing to defer.
     In particular, appending text after the last existing property span must
     not make newly-created properties map through a negative offset. */
  size_t new_dirty = (pos < vis_end) ? vis_end : pos;
  if (lb_start(s, new_dirty) >= s->count) {
    s->dirty_from = SIZE_MAX;
    s->pending_delta = 0;
    return;
  }
  s->pending_delta += (int32_t)count;
  if (s->dirty_from == SIZE_MAX || new_dirty < s->dirty_from)
    s->dirty_from = new_dirty;
}

void textprop_adjust_delete(Buffer *buf, size_t pos, size_t end_pos) {
  if (pos >= end_pos)
    return;
  TextPropStore *s = &buf->props;
  if (!s->count)
    return;

  /* See textprop_adjust_insert: a scalar pending_delta cannot represent
   * multiple edit breakpoints.  Preserve correctness by carrying at most
   * one unmaterialized suffix edit. */
  if (s->pending_delta && s->dirty_from != SIZE_MAX)
    flush_delta_upto(s, SIZE_MAX);

  size_t count = end_pos - pos;
  /* Before first draw, treat the entire buffer as the visible region. */
  size_t vis_end = s->visible_end ? s->visible_end : SIZE_MAX;

  /* Flush existing pending delta for visible region first */
  if (s->pending_delta && s->dirty_from != SIZE_MAX && s->dirty_from < vis_end)
    flush_delta_upto(s, vis_end);

  /* Handle straddling span (start < pos, end > pos) in visible region */
  if (pos < vis_end) {
    size_t si = lb_start(s, pos);
    if (si > 0) {
      TextPropSpan *sp = &s->spans[si - 1];
      if (sp->start < vis_end && sp->end > pos) {
        if (sp->end <= end_pos)
          sp->end = pos;
        else
          sp->end -= count;
      }
    }
  }

  /* Compaction pass over visible spans [pos, vis_end) */
  size_t rd = lb_start(s, pos);
  size_t w = rd;

  for (size_t i = rd; i < s->count; i++) {
    size_t sc = s->spans[i].start;

    if (sc >= vis_end) {
      /* Beyond viewport: keep (lazy delta handles it) */
      if (w != i)
        s->spans[w] = s->spans[i];
      w++;
      continue;
    }

    size_t ec = s->spans[i].end;

    if (sc >= pos && sc < end_pos) {
      /* Starts inside deleted range */
      if (ec > end_pos) {
        s->spans[i].start = pos;
        s->spans[i].end = pos + (ec - end_pos);
        if (w != i)
          s->spans[w] = s->spans[i];
        w++;
      } else {
        prop_free(s->spans[i].props); /* wholly deleted */
      }
    } else if (sc >= end_pos) {
      /* Entirely after deletion — shift back */
      s->spans[i].start = sc - count;
      s->spans[i].end = (ec > count) ? ec - count : 0;
      if (w != i)
        s->spans[w] = s->spans[i];
      w++;
    } else {
      /* Entirely before pos — no change */
      if (w != i)
        s->spans[w] = s->spans[i];
      w++;
    }
  }
  s->count = w;

  /* Accumulate a lazy delta only when there are spans beyond the eager
     region.  With no initialized viewport, vis_end is SIZE_MAX and every
     span was already adjusted above. */
  size_t new_dirty = (pos < vis_end) ? vis_end : pos;
  if (lb_start(s, new_dirty) >= s->count) {
    s->dirty_from = SIZE_MAX;
    s->pending_delta = 0;
    return;
  }
  s->pending_delta -= (int32_t)count;
  if (s->dirty_from == SIZE_MAX || new_dirty < s->dirty_from)
    s->dirty_from = new_dirty;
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

static int textprop_remap_face(Buffer *buf, int face_id) {
  TRACE_SCOPE(TRACE_TEXTPROP_FACE_REMAP);
  TRACE_SCOPE(TRACE_TEXTPROP_FACE_REMAP_LOOKUP);
  Lisp remappings = textprop_face_remapping_value(buf);
  return textprop_remap_face_with_remappings(remappings, face_id);
}

int textprop_get_face(Buffer *buf, size_t pos) {
  TextPropStore *s = &buf->props;
  if (s->hover_valid && pos >= s->hover_start && pos < s->hover_end)
    return s->hover_face;
  if (!s->count) {
    int delimiter_face = treesit_delimiter_face_at(buf, pos);
    return textprop_remap_face(buf, delimiter_face >= 0 ? delimiter_face
                                                        : FACE_DEFAULT);
  }

  /* Flush delta up to pos+1 if needed */
  if (s->pending_delta && pos >= s->dirty_from)
    flush_delta_upto(s, pos + 1);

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
        return textprop_remap_face(buf, id);
    }
    int delimiter_face = treesit_delimiter_face_at(buf, pos);
    if (delimiter_face >= 0)
      return textprop_remap_face(buf, delimiter_face);
    if (s->spans[i].face_id != FACE_DEFAULT)
      return textprop_remap_face(buf, s->spans[i].face_id);
  }
  int delimiter_face = treesit_delimiter_face_at(buf, pos);
  if (delimiter_face >= 0)
    return textprop_remap_face(buf, delimiter_face);
  return textprop_remap_face(buf, FACE_DEFAULT);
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
    return textprop_remap_face_with_remappings(
        remappings, delimiter_face >= 0 ? delimiter_face : FACE_DEFAULT);
  }

  if (s->pending_delta && pos >= s->dirty_from)
    flush_delta_upto(s, limit);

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
  return textprop_remap_face_with_remappings(remappings, result_face);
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
  if (s->pending_delta && s->dirty_from != SIZE_MAX)
    flush_delta_upto(s, SIZE_MAX);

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
  if (buf->props.pending_delta && buf->props.dirty_from != SIZE_MAX)
    flush_delta_upto(&buf->props, SIZE_MAX);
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

  if (s->pending_delta && pos >= s->dirty_from)
    flush_delta_upto(s, pos + 1);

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

size_t textprop_next_change(Buffer *buf, size_t pos) {
  TextPropStore *s = &buf->props;
  size_t buf_len = rope_char_length(buf->rope);
  if (!s->count)
    return buf_len;

  if (s->pending_delta && pos >= s->dirty_from)
    flush_delta_upto(s, buf_len);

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

  if (s->pending_delta && pos > s->dirty_from)
    flush_delta_upto(s, pos);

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
  TextPropStore *s = &buf->props;
  size_t limit = rope_char_length(buf->rope);
  if (!s->count || pos >= limit)
    return limit;
  if (s->pending_delta)
    flush_delta_upto(s, limit);
  size_t nearest = limit;
  /* Only intervals carrying this key can introduce its boundary. */
  for (size_t i = 0; i < s->count; i++) {
    TextPropSpan *span = &s->spans[i];
    if (span->end <= pos || !span->props ||
        lisp_nil_p(prop_get(span->props, prop)))
      continue;
    if (span->start >= nearest)
      break;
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
  if (s->pending_delta)
    flush_delta_upto(s, pos);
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

bool textprop_property_present(Buffer *buf, Lisp prop) {
  if (!buf)
    return false;
  TextPropStore *s = &buf->props;
  for (size_t i = 0; i < s->count; i++) {
    if (s->spans[i].props && !lisp_nil_p(prop_get(s->spans[i].props, prop)))
      return true;
  }
  return false;
}

bool textprop_is_readonly(Buffer *buf, size_t start, size_t end) {
  TextPropStore *s = &buf->props;
  if (!s->count)
    return false;

  if (s->pending_delta && start >= s->dirty_from)
    flush_delta_upto(s, end);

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
 * Flushes pending delta for the range first, then replaces all overlapping
 * spans with new_spans. This is the ONLY mutation treesit calls.
 * Cost: one memmove + one memcpy. No rebalancing.
 */
void textprop_replace_range(Buffer *buf, size_t start, size_t end,
                            const TextPropSpan *new_spans, size_t n) {
  TextPropStore *s = &buf->props;
  textprop_bump_generation(s);

  /*
   * We must NOT flush dirty spans beyond vis_end — that would defeat the
   * entire lazy-shift design.
   *
   * Strategy:
   *   - The range [start, end) may straddle vis_end.
   *   - For the visible part [start, min(end, vis_end)): flush and replace
   * normally.
   *   - For the dirty part [vis_end, end): new_spans that land there must be
   *     stored in PRE-delta coords (i.e. subtract pending_delta) so they're
   *     consistent with other unflushed spans.
   *
   * Since treesitter gives us true char coords, we adjust: stored = true -
   * pending_delta.
   */

  size_t vis_end = s->visible_end;

  /* Flush only the visible portion of the dirty range */
  size_t flush_upto = (end < vis_end) ? end : vis_end;
  if (s->pending_delta && s->dirty_from != SIZE_MAX && start >= s->dirty_from &&
      flush_upto > s->dirty_from)
    flush_delta_upto(s, flush_upto);

  size_t start_stored = true_to_stored(s, start);
  size_t end_stored = true_to_stored(s, end);

  /* Tree-sitter owns the face_id part of a span, but it must not own the
   * whole `face' property.  The latter also contains user/font-lock faces,
   * rainbow delimiters, and transient show-paren faces.  Save those
   * properties before replacing syntax spans, then put them back below.
   *
   * This is intentionally limited to the spans intersecting the changed
   * range.  It keeps incremental highlighting proportional to the visible
   * edit instead of materializing the lazy suffix of the complete buffer. */
  typedef struct PreservedProps {
    size_t start, end;
    PropValue *props;
  } PreservedProps;
  size_t first = lb_start(s, start_stored);
  if (first > 0 && s->spans[first - 1].end > start_stored)
    first--;

  size_t old_last = lb_start(s, end_stored);
  while (old_last < s->count && s->spans[old_last].start < end_stored)
    old_last++;

  size_t preserved_count = 0;
  for (size_t i = first; i < old_last; i++)
    if (s->spans[i].props && s->spans[i].end > start_stored)
      preserved_count++;

  PreservedProps *preserved =
      preserved_count ? calloc(preserved_count, sizeof *preserved) : NULL;
  if (preserved_count && !preserved)
    return;

  size_t preserved_used = 0;
  for (size_t i = first; i < old_last; i++) {
    TextPropSpan *old = &s->spans[i];
    size_t ps = old->start > start_stored ? old->start : start_stored;
    size_t pe = old->end < end_stored ? old->end : end_stored;
    if (!old->props || ps >= pe)
      continue;
    preserved[preserved_used++] = (PreservedProps){
        .start = stored_to_true(s, ps),
        .end = stored_to_true(s, pe),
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

  if (n) {
    memcpy(s->spans + first, new_spans, n * sizeof(TextPropSpan));

    /* Convert both ends independently.  A span can cross the viewport
       boundary, so checking only its start corrupts the lazy suffix. */
    if (s->pending_delta) {
      for (size_t i = 0; i < n; i++) {
        s->spans[first + i].start =
            true_to_stored(s, s->spans[first + i].start);
        s->spans[first + i].end = true_to_stored(s, s->spans[first + i].end);
      }
    }
  }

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

void textprop_put(Buffer *buf, size_t start, size_t end, Lisp prop,
                  Lisp value) {
  if (!buf || start >= end)
    return;
  TextPropStore *s = &buf->props;
  textprop_bump_generation(s);

  size_t vis_end = s->visible_end;
  if (s->pending_delta && s->dirty_from != SIZE_MAX && s->dirty_from < vis_end)
    flush_delta_upto(s, vis_end);

  size_t start_stored = true_to_stored(s, start);
  size_t end_stored = true_to_stored(s, end);

  size_t first = lb_start(s, start_stored);
  if (first > 0 && s->spans[first - 1].end > start_stored)
    first--;
  size_t last = first;
  while (last < s->count && s->spans[last].start < end_stored)
    last++;

  if (first == last) {
    /* No overlapping spans — simple insert */
    if (!store_grow(s, s->count + 1))
      return;
    memmove(s->spans + first + 1, s->spans + first,
            (s->count - first) * sizeof(TextPropSpan));
    s->spans[first] = (TextPropSpan){.start = start_stored,
                                     .end = end_stored,
                                     .props = prop_set(NULL, prop, value),
                                     .face_id = FACE_DEFAULT};
    s->count++;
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
  size_t used = 0, cursor = start_stored;
  for (size_t i = first; i < last; i++) {
    TextPropSpan *span = &s->spans[i];
    if (span->start < start_stored)
      replacement[used++] = (TextPropSpan){
          span->start, start_stored, prop_copy(span->props), span->face_id};
    size_t begin = span->start > start_stored ? span->start : start_stored;
    size_t finish = span->end < end_stored ? span->end : end_stored;
    if (cursor < begin)
      replacement[used++] = (TextPropSpan){
          cursor, begin, prop_set(NULL, prop, value), FACE_DEFAULT};
    if (begin < finish) {
      replacement[used++] = (TextPropSpan){
          begin, finish, prop_set(prop_copy(span->props), prop, value),
          span->face_id};
      cursor = finish;
    }
    if (span->end > end_stored)
      replacement[used++] = (TextPropSpan){
          end_stored, span->end, prop_copy(span->props), span->face_id};
  }
  if (cursor < end_stored)
    replacement[used++] = (TextPropSpan){
        cursor, end_stored, prop_set(NULL, prop, value), FACE_DEFAULT};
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
}

static bool face_value_equal(Lisp a, Lisp b) {
  return lisp_is_eq(a, b) || lisp_is_true(lisp_equal_p(a, b));
}

static bool face_value_contains(Lisp value, Lisp face) {
  if (lisp_is_pair(value)) {
    return face_value_contains(lisp_car(value), face) ||
           face_value_contains(lisp_cdr(value), face);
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
  if (s->pending_delta && s->dirty_from != SIZE_MAX)
    flush_delta_upto(s, SIZE_MAX);

  static Lisp s_face = 0;
  lisp_cached_symbol(&s_face, "face");
  for (size_t i = 0; i < s->count; i++) {
    TextPropSpan *span = &s->spans[i];
    if (span->end <= start || span->start >= end || !span->props)
      continue;
    for (PropValue *p = span->props; p; p = p->next) {
      if (!face_value_equal(p->key, s_face))
        continue;
      bool removed = false;
      Lisp value = face_value_remove(p->value, face, &removed);
      if (removed) {
        if (lisp_is_false(value))
          span->props = prop_remove_key(span->props, s_face);
        else {
          /* `face_value_remove' constructs a fresh list when a
           * face list is shortened.  Keep the same GC ownership
           * invariant as `prop_set': the replacement must be
           * protected before the old value is released. */
          lisp_gc_protect_object(value);
          lisp_gc_unprotect_object(p->value);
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

  size_t vis_end = s->visible_end;
  if (s->pending_delta && s->dirty_from != SIZE_MAX && s->dirty_from < vis_end)
    flush_delta_upto(s, vis_end);

  size_t start_stored = true_to_stored(s, start);
  size_t end_stored = true_to_stored(s, end);

  size_t first = lb_start(s, start_stored);
  if (first > 0 && s->spans[first - 1].end > start_stored)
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
  while (last < s->count && s->spans[last].start < end_stored) {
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

    if (ns < start_stored) {
      size_t ins = lb_start(s, ns);
      if (store_grow(s, s->count + 1)) {
        memmove(s->spans + ins + 1, s->spans + ins,
                (s->count - ins) * sizeof(TextPropSpan));
        s->spans[ins] = (TextPropSpan){.start = ns,
                                       .end = start_stored,
                                       .props = prop_copy(snap),
                                       .face_id = snaps[si].face_id};
        s->count++;
      }
    }
    if (ne > end_stored) {
      size_t ins = lb_start(s, end_stored);
      if (store_grow(s, s->count + 1)) {
        memmove(s->spans + ins + 1, s->spans + ins,
                (s->count - ins) * sizeof(TextPropSpan));
        s->spans[ins] = (TextPropSpan){.start = end_stored,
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

void textprop_remove_property(Buffer *buf, size_t start, size_t end,
                              Lisp prop) {
  if (!buf || start >= end)
    return;
  TextPropStore *fast = &buf->props;
  textprop_bump_generation(fast);
  if (fast->pending_delta && fast->dirty_from != SIZE_MAX)
    flush_delta_upto(fast, SIZE_MAX);

  /* Removing a key does not change any interval boundary, so mutate the
   * property lists in place.  In particular, never model this as a put of
   * a false value over the whole buffer: that would merge all font-lock
   * spans into one giant span and visibly destroy syntax highlighting. */
  for (size_t i = 0; i < fast->count; i++) {
    TextPropSpan *span = &fast->spans[i];
    if (span->end <= start || span->start >= end || !span->props)
      continue;
    span->props = prop_remove_key(span->props, prop);
  }
  return;

  /* The code below is retained as documentation of the old exact-split
   * implementation; the in-place path above is the hot-path contract. */
  TextPropStore *s = fast;

  if (s->pending_delta && s->dirty_from != SIZE_MAX &&
      s->dirty_from < s->visible_end)
    flush_delta_upto(s, s->visible_end);

  size_t start_stored = true_to_stored(s, start);
  size_t end_stored = true_to_stored(s, end);
  size_t first = lb_start(s, start_stored);
  if (first > 0 && s->spans[first - 1].end > start_stored)
    first--;

  typedef struct {
    size_t s, e;
    PropValue *p;
    int face_id;
  } Snap;
  size_t cap = 8, count = 0;
  Snap *snaps = malloc(cap * sizeof *snaps);
  if (!snaps)
    return;

  size_t last = first;
  while (last < s->count && s->spans[last].start < end_stored) {
    if (count == cap) {
      cap *= 2;
      Snap *grown = realloc(snaps, cap * sizeof *snaps);
      if (!grown)
        break;
      snaps = grown;
    }
    snaps[count++] = (Snap){s->spans[last].start, s->spans[last].end,
                            s->spans[last].props, s->spans[last].face_id};
    s->spans[last].props = NULL;
    last++;
  }
  if (last == first) {
    free(snaps);
    return;
  }

  s->count -= last - first;
  memmove(s->spans + first, s->spans + last,
          (s->count - first) * sizeof(TextPropSpan));

  for (size_t si = 0; si < count; si++) {
    size_t ns = snaps[si].s, ne = snaps[si].e;
    PropValue *snap = snaps[si].p;
    size_t center_start = ns > start_stored ? ns : start_stored;
    size_t center_end = ne < end_stored ? ne : end_stored;

    if (ns < start_stored && store_grow(s, s->count + 1)) {
      size_t ins = lb_start(s, ns);
      memmove(s->spans + ins + 1, s->spans + ins,
              (s->count - ins) * sizeof(TextPropSpan));
      s->spans[ins] =
          (TextPropSpan){ns, start_stored, prop_copy(snap), snaps[si].face_id};
      s->count++;
    }

    PropValue *center = prop_copy(snap);
    prop_remove_key(center, prop);
    if (center_start < center_end &&
        (center || snaps[si].face_id != FACE_DEFAULT) &&
        store_grow(s, s->count + 1)) {
      size_t ins = lb_start(s, center_start);
      memmove(s->spans + ins + 1, s->spans + ins,
              (s->count - ins) * sizeof(TextPropSpan));
      s->spans[ins] =
          (TextPropSpan){center_start, center_end, center, snaps[si].face_id};
      s->count++;
    } else {
      prop_free(center);
    }

    if (ne > end_stored && store_grow(s, s->count + 1)) {
      size_t ins = lb_start(s, end_stored);
      memmove(s->spans + ins + 1, s->spans + ins,
              (s->count - ins) * sizeof(TextPropSpan));
      s->spans[ins] =
          (TextPropSpan){end_stored, ne, prop_copy(snap), snaps[si].face_id};
      s->count++;
    }
    prop_free(snap);
  }
  free(snaps);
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
  /* A snapshot is an undo checkpoint, not a draw-path query.  Materialize
   * the one lazy suffix transform so every copied coordinate is canonical. */
  if (s->pending_delta && s->dirty_from != SIZE_MAX)
    flush_delta_upto(s, SIZE_MAX);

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
  if (s->pending_delta && s->dirty_from != SIZE_MAX)
    flush_delta_upto(s, SIZE_MAX);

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

void put_text_property(Buffer *buf, size_t start, size_t end, Lisp prop,
                       Lisp value) {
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
  textprop_remove_property(buf, start, end, prop);
}

void clear_text_properties(Buffer *buf) { textprop_store_clear(&buf->props); }

bool is_range_readonly(Buffer *buf, size_t start, size_t end) {
  return textprop_is_readonly(buf, start, end);
}

/// Lisp

static Lisp lisp_put_text_property(Lisp start, Lisp end, Lisp prop,
                                   Lisp value) {
  if (!lisp_is_integer(start))
    lisp_wrong_type_arg("put-text-property", 1, start);
  if (!lisp_is_integer(end))
    lisp_wrong_type_arg("put-text-property", 2, end);
  if (current_buffer)
    put_text_property(current_buffer, lisp_to_size_t(start),
                      lisp_to_size_t(end), prop, value);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_get_text_property(Lisp pos, Lisp prop) {
  if (!lisp_is_integer(pos))
    lisp_wrong_type_arg("get-text-property", 1, pos);
  if (!current_buffer)
    return LISP_NIL;
  /* textprop_get returns a borrowed value held by the span.  Primitive
   * results cross the embedding ABI as owned references; retain the value
   * before the bridge releases the returned result. */
  Lisp value = get_text_property(current_buffer, lisp_to_size_t(pos), prop);
  return value ? lisp_own(value) : lisp_own(LISP_NIL);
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

static Lisp lisp_remove_text_properties(Lisp start, Lisp end, Lisp props) {
  if (!lisp_is_integer(start))
    lisp_wrong_type_arg("remove-text-properties", 1, start);
  if (!lisp_is_integer(end))
    lisp_wrong_type_arg("remove-text-properties", 2, end);
  if (current_buffer) {
    size_t beg = lisp_to_size_t(start), finish = lisp_to_size_t(end);
    if (lisp_is_null(props)) {
      remove_text_properties(current_buffer, beg, finish);
    } else {
      while (lisp_is_pair(props)) {
        remove_text_property(current_buffer, beg, finish, lisp_car(props));
        props = lisp_cdr(props);
      }
    }
  }
  return LISP_T;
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

static Lisp lisp_next_single_property_change(Lisp prop, Lisp pos_lisp) {
  if (!current_buffer)
    return LISP_NIL;
  size_t pos =
      lisp_is_integer(pos_lisp) ? lisp_to_size_t(pos_lisp) : current_buffer->pt;
  return lisp_from_size_t(
      next_single_property_change(current_buffer, pos, prop));
}

static Lisp lisp_previous_single_property_change(Lisp prop, Lisp pos_lisp) {
  if (!current_buffer)
    return LISP_NIL;
  size_t pos =
      lisp_is_integer(pos_lisp) ? lisp_to_size_t(pos_lisp) : current_buffer->pt;
  return lisp_from_size_t(
      previous_single_property_change(current_buffer, pos, prop));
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
                                        Lisp append) {
  if (!lisp_is_integer(start) || !lisp_is_integer(end))
    lisp_errorf("add-face-text-property", "positions must be integers");
  add_face(current_buffer, lisp_to_size_t(start), lisp_to_size_t(end), face,
           !LISP_UNBOUND_P(append) && lisp_is_true(append));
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

static Lisp lisp_make_text_button(Lisp start, Lisp end, Lisp properties) {
  if (!lisp_is_integer(start) || !lisp_is_integer(end))
    lisp_errorf("make-text-button", "positions must be integers");
  size_t begin = lisp_to_size_t(start), finish = lisp_to_size_t(end);
  if (!current_buffer || begin >= finish ||
      finish > rope_char_length(current_buffer->rope))
    lisp_errorf("make-text-button", "invalid button range");
  /* Validate the plist before mutating the buffer. */
  for (Lisp scan = properties; lisp_is_pair(scan);) {
    Lisp key = lisp_car(scan);
    scan = lisp_cdr(scan);
    if (!lisp_is_symbol(key) || !lisp_is_pair(scan))
      lisp_errorf("make-text-button", "expected property/value pairs");
    scan = lisp_cdr(scan);
    if (!lisp_is_pair(scan) && !lisp_nil_p(scan))
      lisp_errorf("make-text-button", "expected a proper property list");
  }
  Lisp key = lisp_from_utf8_symbol("button");
  put_text_property(current_buffer, begin, finish, key, LISP_T);
  lisp_drop(&key);
  while (lisp_is_pair(properties)) {
    key = lisp_own(lisp_car(properties));
    properties = lisp_cdr(properties);
    Lisp value = lisp_car(properties);
    properties = lisp_cdr(properties);
    if (lisp_is_keyword(key)) {
      Lisp normalized = lisp_keyword_to_symbol(key);
      lisp_drop(&key);
      key = normalized;
    }
    put_text_property(current_buffer, begin, finish, key, value);
    lisp_drop(&key);
  }
  return lisp_from_size_t(begin);
}

static Lisp lisp_button_get(Lisp position, Lisp property) {
  return lisp_get_text_property(position, property);
}

bool textprop_activate_button(Buffer *buffer, size_t position) {
  if (!buffer)
    return false;
  Lisp key = lisp_from_utf8_symbol("button");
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

static Lisp lisp_push_button(Lisp position) {
  size_t pos = lisp_is_integer(position) ? lisp_to_size_t(position)
               : current_buffer          ? current_buffer->pt
                                         : 0;
  return lisp_bool(textprop_activate_button(current_buffer, pos));
}

void init_textprop_bindings(void) {
  lisp_c_define_gsubr("%text-property-hover", 1, 0, 0,
                      lisp_text_property_hover);
  lisp_c_define_gsubr("make-text-button", 2, 0, 1, lisp_make_text_button);
  lisp_c_define_gsubr("button-get", 2, 0, 0, lisp_button_get);
  lisp_c_define_gsubr("push-button", 0, 1, 0, lisp_push_button);
  lisp_c_define_gsubr("font-lock--remove-face-from-text-property", 4, 0, 0,
                      lisp_remove_face_text_property);
  lisp_c_define_gsubr("add-face-text-property", 3, 1, 0,
                      lisp_add_face_text_property);
  lisp_c_define_gsubr("put-text-property", 4, 0, 0, lisp_put_text_property);
  lisp_c_define_gsubr("get-text-property", 2, 0, 0, lisp_get_text_property);
  lisp_c_define_gsubr("face-id-at-position", 1, 0, 0, lisp_face_id_at_position);
  lisp_c_define_gsubr("remove-text-properties", 3, 0, 0,
                      lisp_remove_text_properties);
  lisp_c_define_gsubr("next-property-change", 0, 1, 0,
                      lisp_next_property_change);
  lisp_c_define_gsubr("previous-property-change", 0, 1, 0,
                      lisp_previous_property_change);
  lisp_c_define_gsubr("next-single-property-change", 1, 1, 0,
                      lisp_next_single_property_change);
  lisp_c_define_gsubr("previous-single-property-change", 1, 1, 0,
                      lisp_previous_single_property_change);
}
