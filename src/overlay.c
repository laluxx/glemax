/* Overlays: ranges of a buffer that have properties of their own.
 *
 * Unlike text properties they are not part of the text: copying, undoing and
 * syntax highlighting leave them alone. */
#include "overlay.h"
#include "buffer.h"
#include "faces.h"
#include "marker.h"
#include "narrow.h"
#include "rows.h"
#include "wm.h"
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

struct Overlay {
  Buffer *buffer; // NULL once deleted
  size_t start, end;
  bool front_advance, rear_advance;
  long priority;
  uint64_t serial; // Later ones come first among equals
  PropValue *properties;
  /* The only Lisp object for it.  A buffer keeps those of its overlays. */
  Lisp object;
  Overlay *next_dead;
};

enum { MAX_AT_POSITION = 32 };

static Lisp overlay_type;
static uint64_t last_serial;

/// Known properties

static Lisp known(const char *name, Lisp *cache) {
  return lisp_cached_symbol(cache, name);
}
static Lisp invisible_symbol, display_symbol, face_symbol, priority_symbol,
    evaporate_symbol;

/* Redisplay has to look again after a change to PROPERTY, or to any if NULL. */
static void changed(Buffer *buffer, const Overlay *overlay, Lisp property) {
  if (!buffer)
    return;
  textprop_touch(buffer);
  bool layout = false;
  for (const PropValue *p = overlay->properties; p && !layout; p = p->next)
    layout = (!property || p->key == property) &&
             (p->key == known("invisible", &invisible_symbol) ||
              p->key == known("display", &display_symbol) ||
              (p->key == known("face", &face_symbol) &&
               textprop_face_value_is_tall(p->value)));
  if (layout)
    rows_invalidate(buffer);
}

/// The list of a buffer

static size_t first_from(const OverlayList *list, size_t position) {
  size_t low = 0, high = list->count;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    if (list->items[middle]->start < position)
      low = middle + 1;
    else
      high = middle;
  }
  return low;
}

static bool list_insert(OverlayList *list, Overlay *overlay) {
  if (list->count == list->capacity) {
    size_t capacity = list->capacity ? list->capacity * 2 : 32;
    Overlay **items = realloc(list->items, capacity * sizeof(*items));
    if (items)
      list->items = items;
    size_t *reach = realloc(list->reach, capacity * sizeof(*reach));
    if (reach)
      list->reach = reach;
    if (!items || !reach)
      return false;
    list->capacity = capacity;
  }
  size_t at = first_from(list, overlay->start + 1);
  memmove(list->items + at + 1, list->items + at,
          (list->count - at) * sizeof(*list->items));
  list->items[at] = overlay;
  list->count++;
  if (list->reach_valid > at)
    list->reach_valid = at;
  return true;
}

static void list_remove(OverlayList *list, const Overlay *overlay) {
  size_t at = first_from(list, overlay->start);
  while (at < list->count && list->items[at] != overlay)
    at++;
  if (at == list->count)
    return;
  memmove(list->items + at, list->items + at + 1,
          (list->count - at - 1) * sizeof(*list->items));
  list->count--;
  if (list->reach_valid > at)
    list->reach_valid = at;
}

static void ensure_reach(OverlayList *list) {
  for (size_t i = list->reach_valid; i < list->count; i++) {
    size_t before = i ? list->reach[i - 1] : 0, end = list->items[i]->end;
    list->reach[i] = end > before ? end : before;
  }
  list->reach_valid = list->count;
}

/* Those that cover POSITION, the most important first. */
static size_t overlays_covering(Buffer *buffer, size_t position,
                                Overlay *found[MAX_AT_POSITION]) {
  OverlayList *list = &buffer->overlays;
  if (!list->count)
    return 0;
  ensure_reach(list);
  size_t count = 0;
  for (size_t i = first_from(list, position + 1);
       i-- > 0 && list->reach[i] > position;) {
    Overlay *overlay = list->items[i];
    if (overlay->end <= position || count == MAX_AT_POSITION)
      continue;
    size_t at = count++;
    for (; at > 0 && (found[at - 1]->priority < overlay->priority ||
                      (found[at - 1]->priority == overlay->priority &&
                       (found[at - 1]->start < overlay->start ||
                        (found[at - 1]->start == overlay->start &&
                         found[at - 1]->serial < overlay->serial))));
         at--)
      found[at] = found[at - 1];
    found[at] = overlay;
  }
  return count;
}

static void detach(Overlay *overlay) {
  Buffer *buffer = overlay->buffer;
  if (!buffer)
    return;
  list_remove(&buffer->overlays, overlay);
  overlay->buffer = NULL;
  changed(buffer, overlay, 0);
  Lisp object = overlay->object;
  lisp_drop(&object); // May be the last reference, freeing it later
}

static void attach(Overlay *overlay, Buffer *buffer, size_t start,
                   size_t end) {
  size_t length = rope_char_length(buffer->rope);
  if (start > end) {
    size_t other = start;
    start = end;
    end = other;
  }
  Lisp keep = lisp_own(overlay->object);
  detach(overlay);
  overlay->start = start < length ? start : length;
  overlay->end = end < length ? end : length;
  if (list_insert(&buffer->overlays, overlay)) {
    overlay->buffer = buffer;
    (void)lisp_own(overlay->object);
    changed(buffer, overlay, 0);
  }
  lisp_drop(&keep);
}

/// Life time

static Overlay *dead;
static pthread_mutex_t dead_mutex = PTHREAD_MUTEX_INITIALIZER;

/* This may run on another thread. */
static void finalize_overlay(Lisp object) {
  Overlay *overlay = lisp_foreign_object_ref(object, 0);
  if (!overlay)
    return;
  pthread_mutex_lock(&dead_mutex);
  overlay->next_dead = dead;
  dead = overlay;
  pthread_mutex_unlock(&dead_mutex);
}

static void free_dead(void) {
  pthread_mutex_lock(&dead_mutex);
  Overlay *overlay = dead;
  dead = NULL;
  pthread_mutex_unlock(&dead_mutex);
  while (overlay) {
    Overlay *next = overlay->next_dead;
    textprop_plist_free(overlay->properties);
    free(overlay);
    overlay = next;
  }
}

void overlays_forget_buffer(Buffer *buffer) {
  while (buffer->overlays.count)
    detach(buffer->overlays.items[buffer->overlays.count - 1]);
  free(buffer->overlays.items);
  free(buffer->overlays.reach);
  buffer->overlays = (OverlayList){0};
}

/// Edits

/* Advancing at the front can leave neighbours out of order. */
static void restore_order(OverlayList *list) {
  for (size_t i = 1; i < list->count; i++) {
    Overlay *overlay = list->items[i];
    size_t at = i;
    for (; at > 0 && list->items[at - 1]->start > overlay->start; at--)
      list->items[at] = list->items[at - 1];
    list->items[at] = overlay;
  }
  list->reach_valid = 0;
}

void overlays_adjust_insert(Buffer *buffer, size_t position, size_t count) {
  OverlayList *list = &buffer->overlays;
  if (!list->count || !count)
    return;
  for (size_t i = 0; i < list->count; i++) {
    Overlay *overlay = list->items[i];
    if (overlay->end > position ||
        (overlay->end == position && overlay->rear_advance))
      overlay->end += count;
    if (overlay->start > position ||
        (overlay->start == position && overlay->front_advance))
      overlay->start += count;
    if (overlay->start > overlay->end)
      overlay->start = overlay->end;
  }
  restore_order(list);
}

void overlays_adjust_delete(Buffer *buffer, size_t start, size_t end) {
  OverlayList *list = &buffer->overlays;
  if (!list->count || start >= end)
    return;
  size_t count = end - start;
  bool gone = false;
  for (size_t i = 0; i < list->count; i++) {
    Overlay *overlay = list->items[i];
    overlay->start = overlay->start >= end    ? overlay->start - count
                     : overlay->start > start ? start
                                              : overlay->start;
    overlay->end = overlay->end >= end    ? overlay->end - count
                   : overlay->end > start ? start
                                          : overlay->end;
    gone |= overlay->start == overlay->end;
  }
  list->reach_valid = 0;
  for (size_t i = list->count; gone && i-- > 0;) {
    Overlay *overlay = list->items[i];
    if (overlay->start == overlay->end &&
        lisp_is_true(prop_get(overlay->properties,
                              known("evaporate", &evaporate_symbol))))
      detach(overlay);
  }
}

/// Queries

Lisp overlay_property_at(Buffer *buffer, size_t position, Lisp property) {
  Overlay *found[MAX_AT_POSITION];
  size_t count = overlays_covering(buffer, position, found);
  for (size_t i = 0; i < count; i++) {
    Lisp value = prop_get(found[i]->properties, property);
    if (!lisp_is_false(value))
      return value;
  }
  return LISP_NIL;
}

Lisp char_property_at(Buffer *buffer, size_t position, Lisp property) {
  Lisp value = buffer->overlays.count
                   ? overlay_property_at(buffer, position, property)
                   : LISP_NIL;
  return lisp_is_false(value) ? textprop_get(buffer, position, property)
                              : value;
}

static bool overlays_have(const Buffer *buffer, Lisp property) {
  for (size_t i = 0; i < buffer->overlays.count; i++)
    if (!lisp_is_false(prop_get(buffer->overlays.items[i]->properties,
                                property)))
      return true;
  return false;
}

bool char_property_used(Buffer *buffer, Lisp property) {
  return textprop_property_present(buffer, property) ||
         overlays_have(buffer, property);
}

size_t overlay_next_change(Buffer *buffer, size_t position, size_t limit) {
  OverlayList *list = &buffer->overlays;
  if (!list->count)
    return limit;
  ensure_reach(list);
  size_t after = first_from(list, position + 1);
  if (after < list->count && list->items[after]->start < limit)
    limit = list->items[after]->start;
  for (size_t i = after; i-- > 0 && list->reach[i] > position;) {
    size_t end = list->items[i]->end;
    if (end > position && end < limit)
      limit = end;
  }
  return limit;
}

size_t char_property_next_change(Buffer *buffer, size_t position,
                                 Lisp property, size_t limit) {
  size_t next = textprop_next_change_before(buffer, position, property, limit);
  return overlay_next_change(buffer, position, next);
}

int overlay_face_over(Buffer *buffer, size_t position, int face) {
  Overlay *found[MAX_AT_POSITION];
  size_t count = overlays_covering(buffer, position, found);
  Lisp values[MAX_AT_POSITION];
  size_t faces = 0;
  for (size_t i = 0; i < count; i++) {
    Lisp value = prop_get(found[i]->properties, known("face", &face_symbol));
    if (!lisp_is_false(value))
      values[faces++] = value;
  }
  return faces ? textprop_merge_faces(values, faces, face) : face;
}

void overlays_visit(Buffer *buffer, Lisp property, OverlayVisitor *visit,
                    void *data) {
  for (size_t i = 0; i < buffer->overlays.count; i++) {
    const Overlay *overlay = buffer->overlays.items[i];
    Lisp value = prop_get(overlay->properties, property);
    if (!lisp_is_false(value))
      visit(data, overlay->start, overlay->end, value);
  }
}

/// Lisp

static Overlay *overlay_argument(const char *function, Lisp object) {
  if (!LISP_IS_A_P(object, overlay_type))
    lisp_wrong_type_arg(function, 1, object);
  return lisp_foreign_object_ref(object, 0);
}

static size_t position_argument(const char *function, int index, Lisp value) {
  int64_t position = integer_or_marker(function, index, value);
  return position < 0 ? 0 : (size_t)position;
}

static Buffer *buffer_argument(Lisp value) {
  return LISP_UNBOUND_P(value) || lisp_is_false(value)
             ? current_buffer
             : buffer_from_lisp_checked(value);
}

static bool given(Lisp value) {
  return !LISP_UNBOUND_P(value) && lisp_is_true(value);
}

static Lisp lisp_make_overlay(Lisp start, Lisp end, Lisp buffer, Lisp front,
                              Lisp rear) {
  free_dead();
  Buffer *in = buffer_argument(buffer);
  size_t from = position_argument("make-overlay", 1, start);
  size_t to = position_argument("make-overlay", 2, end);
  Overlay *overlay = calloc(1, sizeof(*overlay));
  if (!overlay)
    lisp_misc_error("make-overlay", "out of memory", LISP_NIL);
  overlay->front_advance = given(front);
  overlay->rear_advance = given(rear);
  overlay->serial = ++last_serial;
  Lisp object = lisp_make_foreign_object_1(overlay_type, overlay);
  overlay->object = object;
  attach(overlay, in, from, to);
  return object;
}

static Lisp lisp_overlayp(Lisp object) {
  return lisp_from_bool(LISP_IS_A_P(object, overlay_type));
}

static Lisp lisp_delete_overlay(Lisp object) {
  detach(overlay_argument("delete-overlay", object));
  return lisp_own(LISP_NIL);
}

static Lisp lisp_move_overlay(Lisp object, Lisp start, Lisp end, Lisp buffer) {
  Overlay *overlay = overlay_argument("move-overlay", object);
  Buffer *in = !LISP_UNBOUND_P(buffer) && lisp_is_true(buffer)
                   ? buffer_from_lisp_checked(buffer)
               : overlay->buffer ? overlay->buffer
                                 : current_buffer;
  attach(overlay, in, position_argument("move-overlay", 2, start),
         position_argument("move-overlay", 3, end));
  return lisp_own(object);
}

static Lisp lisp_overlay_start(Lisp object) {
  Overlay *overlay = overlay_argument("overlay-start", object);
  return overlay->buffer ? lisp_from_size_t(overlay->start)
                         : lisp_own(LISP_NIL);
}

static Lisp lisp_overlay_end(Lisp object) {
  Overlay *overlay = overlay_argument("overlay-end", object);
  return overlay->buffer ? lisp_from_size_t(overlay->end) : lisp_own(LISP_NIL);
}

static Lisp lisp_overlay_buffer(Lisp object) {
  Overlay *overlay = overlay_argument("overlay-buffer", object);
  return overlay->buffer ? get_or_make_buffer_object(overlay->buffer)
                         : lisp_own(LISP_NIL);
}

static Lisp lisp_overlay_get(Lisp object, Lisp property) {
  Overlay *overlay = overlay_argument("overlay-get", object);
  return lisp_own(prop_get(overlay->properties, property));
}

/* What the symbol CATEGORY has as defaults is put on OVERLAY itself, where
 * display and keys look for it. */
static void put_category(Overlay *overlay, Lisp category) {
  static const char *const names[] = {"face",      "mouse-face", "keymap",
                                      "help-echo", "evaporate"};
  for (size_t i = 0; i < sizeof(names) / sizeof(*names); i++) {
    Lisp name = lisp_symbol(names[i]);
    Lisp value = lisp_call_named("get", 2, (Lisp[]){category, name});
    if (lisp_is_true(value) &&
        !lisp_is_true(prop_get(overlay->properties, name)))
      overlay->properties =
          textprop_plist_put(overlay->properties, name, value);
    lisp_drop(&value);
    lisp_drop(&name);
  }
}

static Lisp lisp_overlay_put(Lisp object, Lisp property, Lisp value) {
  Overlay *overlay = overlay_argument("overlay-put", object);
  changed(overlay->buffer, overlay, property); // Without the old value
  overlay->properties =
      textprop_plist_put(overlay->properties, property, value);
  static Lisp category_symbol;
  if (property == known("category", &category_symbol) &&
      lisp_is_symbol(value) && lisp_is_true(value))
    put_category(overlay, value);
  if (property == known("priority", &priority_symbol))
    overlay->priority =
        lisp_is_integer(value) ? (long)lisp_to_ssize_t(value) : 0;
  if (property == known("evaporate", &evaporate_symbol) &&
      lisp_is_true(value) && overlay->start == overlay->end)
    detach(overlay);
  changed(overlay->buffer, overlay, property);
  return lisp_own(value);
}

static Lisp lisp_overlay_properties(Lisp object) {
  Overlay *overlay = overlay_argument("overlay-properties", object);
  Lisp result = lisp_own(LISP_NIL);
  for (PropValue *p = overlay->properties; p; p = p->next) {
    Lisp tail = lisp_cons(p->value, result);
    Lisp list = lisp_cons(p->key, tail);
    lisp_drop(&tail);
    lisp_drop(&result);
    result = list;
  }
  return result;
}

static Lisp cons_overlay(const Overlay *overlay, Lisp list) {
  Lisp longer = lisp_cons(overlay->object, list);
  lisp_drop(&list);
  return longer;
}

static Lisp lisp_overlays_at(Lisp position, Lisp sorted) {
  (void)sorted; // They always are
  Overlay *found[MAX_AT_POSITION];
  size_t count = overlays_covering(
      current_buffer, position_argument("overlays-at", 1, position), found);
  Lisp result = lisp_own(LISP_NIL);
  while (count-- > 0)
    result = cons_overlay(found[count], result);
  return result;
}

static bool overlay_in(const Overlay *overlay, size_t start, size_t end,
                       size_t limit) {
  if (overlay->start == overlay->end)
    return overlay->start >= start &&
           (overlay->start < end || start == end ||
            (overlay->start == limit && end == limit));
  return overlay->start < end && overlay->end > start;
}

static Lisp lisp_overlays_in(Lisp from, Lisp to) {
  size_t start = position_argument("overlays-in", 1, from);
  size_t end = position_argument("overlays-in", 2, to);
  size_t limit = buffer_end(current_buffer);
  OverlayList *list = &current_buffer->overlays;
  ensure_reach(list);
  Lisp result = lisp_own(LISP_NIL);
  for (size_t i = first_from(list, end + 1);
       i-- > 0 && list->reach[i] >= start;)
    if (overlay_in(list->items[i], start, end, limit))
      result = cons_overlay(list->items[i], result);
  return result;
}

/* (remove-overlays &optional BEG END NAME VAL): those that reach beyond the
 * range are cut or split instead. */
static Lisp lisp_remove_overlays(Lisp from, Lisp to, Lisp name, Lisp value) {
  Buffer *buffer = current_buffer;
  size_t start = given(from) || (!LISP_UNBOUND_P(from) && lisp_is_integer(from))
                     ? position_argument("remove-overlays", 1, from)
                     : 0;
  size_t end = !LISP_UNBOUND_P(to) && !lisp_is_false(to)
                   ? position_argument("remove-overlays", 2, to)
                   : rope_char_length(buffer->rope);
  bool named = given(name);
  OverlayList *list = &buffer->overlays;
  size_t limit = rope_char_length(buffer->rope), wanted = 0;
  Overlay **found = malloc((list->count + 1) * sizeof(*found));
  if (!found)
    return lisp_own(LISP_NIL);
  for (size_t i = 0; i < list->count; i++) {
    Overlay *overlay = list->items[i];
    if (overlay_in(overlay, start, end, limit) &&
        (!named ||
         lisp_eq(prop_get(overlay->properties, name),
                 LISP_UNBOUND_P(value) ? LISP_NIL : value)))
      found[wanted++] = overlay;
  }
  for (size_t i = 0; i < wanted; i++) {
    Overlay *overlay = found[i];
    size_t first = overlay->start, last = overlay->end;
    if (first >= start && last <= end) {
      detach(overlay);
      continue;
    }
    if (first < start && last > end) {
      Overlay *tail = calloc(1, sizeof(*tail));
      if (tail) {
        *tail = (Overlay){.front_advance = overlay->front_advance,
                          .rear_advance = overlay->rear_advance,
                          .priority = overlay->priority,
                          .serial = ++last_serial};
        for (PropValue *p = overlay->properties; p; p = p->next)
          tail->properties =
              textprop_plist_put(tail->properties, p->key, p->value);
        Lisp object = lisp_make_foreign_object_1(overlay_type, tail);
        tail->object = object;
        attach(tail, buffer, end, last);
        lisp_drop(&object);
      }
    }
    if (first < start)
      attach(overlay, buffer, first, start);
    else
      attach(overlay, buffer, end, last);
  }
  free(found);
  return lisp_own(LISP_NIL);
}

static Lisp lisp_next_overlay_change(Lisp position) {
  return lisp_from_size_t(overlay_next_change(
      current_buffer, position_argument("next-overlay-change", 1, position),
      buffer_end(current_buffer)));
}

static Lisp lisp_previous_overlay_change(Lisp position) {
  size_t at = position_argument("previous-overlay-change", 1, position);
  size_t best = buffer_begin(current_buffer);
  OverlayList *list = &current_buffer->overlays;
  for (size_t i = 0; i < list->count && list->items[i]->start < at; i++) {
    if (list->items[i]->start > best)
      best = list->items[i]->start;
    if (list->items[i]->end < at && list->items[i]->end > best)
      best = list->items[i]->end;
  }
  return lisp_from_size_t(best);
}

static Lisp lisp_get_char_property(Lisp position, Lisp property, Lisp object) {
  Buffer *buffer = current_buffer;
  if (given(object) && !LISP_IS_A_P(object, overlay_type)) {
    if (lisp_is_string(object))
      return lisp_own(LISP_NIL);
    buffer = buffer_from_lisp_checked(object);
  }
  size_t at = position_argument("get-char-property", 1, position);
  return at < rope_char_length(buffer->rope)
             ? lisp_own(char_property_at(buffer, at, property))
             : lisp_own(LISP_NIL);
}

/* The next position where the value of PROPERTY differs. */
static Lisp lisp_next_single_char_property_change(Lisp position, Lisp property,
                                                  Lisp object, Lisp limit) {
  (void)object;
  size_t end = buffer_end(current_buffer);
  if (!LISP_UNBOUND_P(limit) && !lisp_is_false(limit)) {
    size_t wanted =
        position_argument("next-single-char-property-change", 4, limit);
    end = wanted < end ? wanted : end;
  }
  size_t at =
      position_argument("next-single-char-property-change", 1, position);
  if (at >= end)
    return lisp_from_size_t(end);
  Lisp value = char_property_at(current_buffer, at, property);
  while (at < end) {
    size_t next = char_property_next_change(current_buffer, at, property, SIZE_MAX);
    at = next > at ? next : at + 1;
    if (at >= end)
      break;
    if (!lisp_eq(char_property_at(current_buffer, at, property), value))
      return lisp_from_size_t(at);
  }
  return lisp_from_size_t(end);
}

static Lisp lisp_previous_single_char_property_change(Lisp position,
                                                      Lisp property,
                                                      Lisp object,
                                                      Lisp limit) {
  (void)object;
  size_t begin = buffer_begin(current_buffer);
  if (!LISP_UNBOUND_P(limit) && !lisp_is_false(limit))
    begin = position_argument("previous-single-char-property-change", 4, limit);
  size_t at =
      position_argument("previous-single-char-property-change", 1, position);
  if (at <= begin)
    return lisp_from_size_t(begin);
  Lisp value = char_property_at(current_buffer, at - 1, property);
  while (at > begin &&
         lisp_eq(char_property_at(current_buffer, at - 1, property), value))
    at--;
  return lisp_from_size_t(at);
}

/// Invisible text

static Lisp lisp_invisible_p(Lisp value) {
  if (lisp_is_integer(value) || lisp_is_marker(value)) {
    size_t at = position_argument("invisible-p", 1, value);
    if (at >= rope_char_length(current_buffer->rope))
      return lisp_own(LISP_NIL);
    value = char_property_at(current_buffer, at,
                             known("invisible", &invisible_symbol));
  }
  bool ellipsis;
  Visibility visibility = visibility_of(current_buffer);
  bool hidden = visibility_hides(&visibility, value, &ellipsis);
  return !hidden    ? lisp_own(LISP_NIL)
         : ellipsis ? lisp_from_int(1)
                    : lisp_own(LISP_T);
}

void init_overlay_bindings(void) {
  Lisp name = lisp_from_utf8_symbol("overlay");
  Lisp slot = lisp_from_utf8_symbol("data");
  Lisp slots = lisp_list_1(slot);
  overlay_type = lisp_make_foreign_object_type(name, slots, finalize_overlay);
  lisp_c_define_gsubr("make-overlay", 2, 3, 0, lisp_make_overlay);
  lisp_c_define_gsubr("overlayp", 1, 0, 0, lisp_overlayp);
  lisp_c_define_gsubr("delete-overlay", 1, 0, 0, lisp_delete_overlay);
  lisp_c_define_gsubr("move-overlay", 3, 1, 0, lisp_move_overlay);
  lisp_c_define_gsubr("overlay-start", 1, 0, 0, lisp_overlay_start);
  lisp_c_define_gsubr("overlay-end", 1, 0, 0, lisp_overlay_end);
  lisp_c_define_gsubr("overlay-buffer", 1, 0, 0, lisp_overlay_buffer);
  lisp_c_define_gsubr("overlay-get", 2, 0, 0, lisp_overlay_get);
  lisp_c_define_gsubr("overlay-put", 3, 0, 0, lisp_overlay_put);
  lisp_c_define_gsubr("overlay-properties", 1, 0, 0, lisp_overlay_properties);
  lisp_c_define_gsubr("overlays-at", 1, 1, 0, lisp_overlays_at);
  lisp_c_define_gsubr("overlays-in", 2, 0, 0, lisp_overlays_in);
  lisp_c_define_gsubr("remove-overlays", 0, 4, 0, lisp_remove_overlays);
  lisp_c_define_gsubr("next-overlay-change", 1, 0, 0,
                      lisp_next_overlay_change);
  lisp_c_define_gsubr("previous-overlay-change", 1, 0, 0,
                      lisp_previous_overlay_change);
  lisp_c_define_gsubr("get-char-property", 2, 1, 0, lisp_get_char_property);
  lisp_c_define_gsubr("next-single-char-property-change", 2, 2, 0,
                      lisp_next_single_char_property_change);
  lisp_c_define_gsubr("previous-single-char-property-change", 2, 2, 0,
                      lisp_previous_single_char_property_change);
  lisp_c_define_gsubr("invisible-p", 1, 0, 0, lisp_invisible_p);
}
