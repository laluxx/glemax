/* Undo as Emacs does it: src/undo.c for what is recorded, and lisp/simple.el
 * for the commands.  Names of its functions are given where this does the same.
 * `buffer-undo-list' is a list of C records that Lisp sees as a list. */
#define _GNU_SOURCE
#include "undo.h"
#include "monad_image.h"
#include "buffer.h"
#include "buffer_edit.h"
#include "edit.h"
#include "lisp.h"
#include "glemax.h"
#include "condition.h"
#include "frame.h"
#include "lisp_internal.h"
#include "marker.h"
#include "minibuf.h"
#include "wm.h"
#include "marks.h"
#include "narrow.h"
#include "rope.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

enum { RECORDS_IN_POOL = 128 };

struct UndoRecordPool {
  struct UndoRecordPool *next;
  size_t used;
  UndoRecord records[RECORDS_IN_POOL];
};

static uint64_t pool_allocations;
void undo_reset_hotpath_profile(void) { pool_allocations = 0; }
uint64_t undo_record_pool_allocations(void) { return pool_allocations; }

/* `pending-undo-list', of the last buffer in which a command undid something */
static UndoMark pending;
static Buffer *pending_buffer;
static bool in_region; /* `undo-in-region' */
static UndoRecord *selection; /* The records made for that */
static UndoState *selection_owner;

/* What a command loop knows.  The minibuffer has one of its own, inside of the
 * command that reads there. */
enum { LOOPS = 16 };
static struct CommandLoop {
  bool this_was_undo, last_was_undo;
  bool same_command, amalgamating;
  char command[128];
} loops[LOOPS + 1], *loop = loops;

/* `point_before_last_command_or_undo' */
static size_t point_before;
static const Buffer *buffer_before;

/* The lists that the image has seen last, by whose they are.  They are kept in
 * `undo--published-lists' there, so that only what is new has to be made. */
enum { PUBLISHED = 8 };
static struct {
  const UndoState *state;
  size_t length;
  uint64_t used;
} published[PUBLISHED];

static void forget_published(const UndoState *state) {
  for (size_t i = 0; i < PUBLISHED; i++)
    if (published[i].state == state)
      published[i].state = NULL;
}

/// Records

static UndoRecord *new_record(UndoState *state, UndoType type) {
  UndoRecord *record = state->free_records;
  if (record) {
    state->free_records = record->next;
  } else {
    UndoRecordPool *pool = state->record_pools;
    if (!pool || pool->used == RECORDS_IN_POOL) {
      pool = calloc(1, sizeof(*pool));
      if (!pool)
        abort();
      pool->next = state->record_pools;
      state->record_pools = pool;
      pool_allocations++;
    }
    record = &pool->records[pool->used++];
  }
  *record = (UndoRecord){.type = type};
  return record;
}

static void drop_list(UndoRecord *record) {
  if (record->list)
    lisp_drop(&record->list);
  record->list = NULL;
  record->published = 0;
}

static void free_record(UndoState *state, UndoRecord *record) {
  drop_list(record);
  switch (record->type) {
  case UNDO_DELETE:
    free(record->del.text);
    textprop_snapshot_free(&record->del.properties);
    break;
  case UNDO_PROPERTY:
    lisp_drop(&record->property.property);
    lisp_drop(&record->property.value);
    break;
  case UNDO_APPLY:
  case UNDO_APPLY_SEL:
    lisp_drop(&record->apply.function);
    lisp_drop(&record->apply.arguments);
    break;
  case UNDO_MARKER:
    lisp_drop(&record->marker.marker);
    break;
  default:
    break;
  }
  record->next = state->free_records;
  state->free_records = record;
}

/* Free the records from FIRST up to END, and what refers to them. */
static void free_records(UndoState *state, UndoRecord *first,
                         const UndoRecord *end) {
  if (!first || first == end)
    return;
  enum { FREED = 0xFF };
  bool all = !state->list;
  for (UndoRecord *at = first; at && at != end; at = at->next)
    at->redone.kind = FREED;
  for (UndoRecord *at = all ? NULL : state->list; at; at = at->next)
    if (at->redone.kind == UNDO_LIST && at->redone.record->redone.kind == FREED)
      at->redone = (UndoMark){0};
  if (pending.kind == UNDO_LIST && pending.record->redone.kind == FREED)
    pending = (UndoMark){0};
  while (first && first != end) {
    UndoRecord *next = first->next;
    free_record(state, first);
    first = next;
  }
}

static void free_selection(void) {
  if (pending.kind == UNDO_LIST && pending.record->selected)
    pending = (UndoMark){0};
  while (selection && selection->selected) {
    UndoRecord *next = selection->next;
    free_record(selection_owner, selection);
    selection = next;
  }
  selection = NULL;
}

static size_t record_size(const UndoRecord *record) { /* What Emacs needs */
  return 16 + (record->type == UNDO_BOUNDARY || record->type == UNDO_POSITION
                   ? 0
                   : 16) +
         (record->type == UNDO_DELETE ? 31 + record->del.characters : 0);
}

static void prepend(Buffer *buffer, UndoRecord *record) {
  UndoState *state = buffer->undo_state;
  record->next = state->list;
  state->list = record;
  state->serial++;
  state->new_bytes += record_size(record);
}

void undo_init(Buffer *buffer) {
  buffer->undo_state = calloc(1, sizeof(UndoState));
  if (!buffer->undo_state)
    abort();
  buffer->undo_state->enabled = !buffer->name || buffer->name[0] != ' ';
}

void undo_cleanup(UndoState *state) {
  if (!state)
    return;
  if (selection_owner == state) {
    free_selection();
    selection_owner = NULL;
  }
  if (pending_buffer && pending_buffer->undo_state == state) {
    pending = (UndoMark){0};
    pending_buffer = NULL;
  }
  for (UndoRecord *at = state->list, *next; at; at = next) {
    next = at->next;
    free_record(state, at);
  }
  for (UndoRecordPool *pool = state->record_pools, *next; pool; pool = next) {
    next = pool->next;
    free(pool);
  }
  forget_published(state);
  free(state);
}

void undo_clear(Buffer *buffer) {
  UndoState *state = buffer ? buffer->undo_state : NULL;
  if (!state || !state->list)
    return;
  UndoRecord *old = state->list;
  state->list = NULL;
  state->serial++;
  free_records(state, old, NULL);
}

bool undo_enabled(const Buffer *buffer) {
  return buffer && buffer->undo_state && buffer->undo_state->enabled;
}
/* The list stays: `let' may only bind `buffer-undo-list' to t for a while. */
void undo_disable(Buffer *buffer) {
  if (undo_enabled(buffer)) {
    buffer->undo_state->enabled = false;
    buffer->undo_state->serial++;
  }
}
void undo_enable(Buffer *buffer) {
  if (buffer && buffer->undo_state && !buffer->undo_state->enabled) {
    buffer->undo_state->enabled = true;
    buffer->undo_state->serial++;
  }
}

/// Recording

static bool end_units(UndoCause cause);

static double unit_due = INFINITY;

/* `undo-auto--undoable-change': without a command that ends it, a unit ends
 * after 10 seconds. */
static void note_change(UndoState *state) {
  state->changed = true;
  if (unit_due == INFINITY && !batch_mode)
    unit_due = getTime() + 10.0;
}

void undo_timer_tick(void) {
  if (unit_due == INFINITY || getTime() < unit_due)
    return;
  unit_due = INFINITY;
  end_units(UNDO_CAUSE_TIMER);
}

/* `record_first_change' */
static void record_first_change(Buffer *buffer) {
  if (buffer->modified)
    return;
  UndoRecord *record = new_record(buffer->undo_state, UNDO_MODTIME);
  record->modtime = buffer->file_time;
  prepend(buffer, record);
}

/* `record_point': where point was before the command, unless undoing the change
 * at BEG will lead there anyway */
static void record_point(Buffer *buffer, size_t beg) {
  const UndoRecord *last = buffer->undo_state->list;
  bool at_boundary = !last || last->type == UNDO_BOUNDARY;
  record_first_change(buffer);
  if (!at_boundary || point_before == beg || buffer_before != buffer)
    return;
  UndoRecord *record = new_record(buffer->undo_state, UNDO_POSITION);
  record->position = point_before;
  prepend(buffer, record);
}

void undo_record_insert(Buffer *buffer, size_t beg, size_t end) {
  if (!undo_enabled(buffer))
    return;
  UndoState *state = buffer->undo_state;
  note_change(state);
  record_point(buffer, beg);
  UndoRecord *last = state->list;
  if (last && last->type == UNDO_INSERT && last->insert.end == beg) {
    last->insert.end = end;
    drop_list(last);
    state->serial++;
    return;
  }
  UndoRecord *record = new_record(state, UNDO_INSERT);
  record->insert.beg = beg;
  record->insert.end = end;
  prepend(buffer, record);
}

/* `record_marker_adjustments': those that inserting the text again would leave
 * at its other end */
static void record_markers(Buffer *buffer, size_t from, size_t to) {
  for (Marker *marker = buffer->markers; marker; marker = marker->next) {
    size_t at = marker->position;
    if (at < from || at > to || atomic_load(&marker->finalizer_pending))
      continue;
    ssize_t adjustment =
        (ssize_t)(marker->insertion_type ? to : from) - (ssize_t)at;
    if (!adjustment)
      continue;
    UndoRecord *record = new_record(buffer->undo_state, UNDO_MARKER);
    record->marker.marker = get_or_make_marker_object(marker);
    record->marker.adjustment = adjustment;
    prepend(buffer, record);
  }
}

void undo_record_delete(Buffer *buffer, char *text, size_t length,
                        size_t characters, size_t position) {
  if (!undo_enabled(buffer)) {
    free(text);
    return;
  }
  note_change(buffer->undo_state);
  record_point(buffer, position);
  record_markers(buffer, position, position + characters);
  UndoRecord *record = new_record(buffer->undo_state, UNDO_DELETE);
  record->del.text = text;
  record->del.length = length;
  record->del.characters = characters;
  record->del.position = position;
  record->del.point_after = buffer->pt == position + characters;
  textprop_snapshot_init(&record->del.properties);
  (void)textprop_snapshot_range(buffer, position, position + characters,
                                &record->del.properties);
  prepend(buffer, record);
}

/* `record_property_change', for each stretch with one value */
void undo_record_property(Buffer *buffer, size_t beg, size_t end,
                          Lisp property) {
  if (!undo_enabled(buffer) || !buffer->rope)
    return;
  size_t limit = rope_char_length(buffer->rope);
  if (end > limit)
    end = limit;
  while (beg < end) {
    size_t next = textprop_next_single_change(buffer, beg, property);
    if (next <= beg || next > end)
      next = end;
    Lisp value = textprop_get(buffer, beg, property);
    note_change(buffer->undo_state);
    record_first_change(buffer);
    UndoRecord *record = new_record(buffer->undo_state, UNDO_PROPERTY);
    record->property.property = lisp_own(property);
    record->property.value = lisp_own(value ? value : LISP_NIL);
    record->property.beg = beg;
    record->property.end = next;
    prepend(buffer, record);
    beg = next;
  }
}

/// Boundaries

static void add_boundary(Buffer *buffer) {
  UndoState *state = buffer->undo_state;
  if (state->list && state->list->type != UNDO_BOUNDARY)
    prepend(buffer, new_record(state, UNDO_BOUNDARY));
}

/* `undo-boundary' */
void undo_boundary(Buffer *buffer) {
  if (!undo_enabled(buffer))
    return;
  add_boundary(buffer);
  buffer->undo_state->cause = UNDO_CAUSE_EXPLICIT;
  buffer->undo_state->amalgamating = false;
  point_before = current_buffer->pt;
  buffer_before = current_buffer;
}

static void warn_about_limit(Buffer *buffer, size_t size) {
  message("Buffer `%s' undo info was %zu bytes long.  It was discarded because "
          "it exceeded `undo-outer-limit'.",
          buffer->name, size);
}

/* `truncate_undo_list': Emacs does this when it collects garbage. */
static void truncate_list(Buffer *buffer) {
  UndoState *state = buffer->undo_state;
  size_t limit = lisp_get_size_t("undo-limit", 160000);
  if (state->new_bytes < limit / 4)
    return;
  state->new_bytes = 0;
  size_t strong = lisp_get_size_t("undo-strong-limit", 240000);
  size_t size = 0;
  UndoRecord *previous = NULL, *next = state->list, *last_boundary = NULL;
  if (next && next->type == UNDO_BOUNDARY) {
    size += record_size(next);
    previous = next;
    next = next->next;
  }
  /* The last command stays, unless it is really horribly big. */
  for (; next && next->type != UNDO_BOUNDARY; next = next->next) {
    size += record_size(next);
    previous = next;
  }
  if (size > lisp_get_size_t("undo-outer-limit", 24000000)) {
    warn_about_limit(buffer, size);
    undo_clear(buffer);
    return;
  }
  if (next)
    last_boundary = previous;
  for (; next; next = next->next) {
    if (next->type == UNDO_BOUNDARY) {
      if (size > strong)
        break;
      last_boundary = previous;
      if (size > limit)
        break;
    }
    size += record_size(next);
    previous = next;
  }
  if (!next)
    return;
  UndoRecord *rest = last_boundary->next;
  last_boundary->next = NULL;
  for (UndoRecord *at = state->list; at; at = at->next)
    drop_list(at);
  state->serial++;
  free_records(state, rest, NULL);
}

/* `undo-auto--boundaries': `undo-auto--ensure-boundary' for each buffer that
 * was changed, and for this one.  Returns whether there was one. */
static bool end_units(UndoCause cause) {
  bool any = false;
  Buffer *buffer = all_buffers;
  if (!buffer)
    return false;
  do {
    UndoState *state = buffer->undo_state;
    bool mine = state && (state->changed || (cause == UNDO_CAUSE_COMMAND &&
                                             buffer == current_buffer));
    if (mine && state->enabled && state->list &&
        state->list->type != UNDO_BOUNDARY) {
      add_boundary(buffer);
      any = true;
      if (cause == UNDO_CAUSE_AMALGAMATE) {
        state->amalgamated =
            state->cause == UNDO_CAUSE_AMALGAMATE ? state->amalgamated + 1 : 0;
      }
      state->amalgamating = cause == UNDO_CAUSE_AMALGAMATE;
      state->cause = cause;
    }
    if (state)
      state->changed = false;
    buffer = buffer->next;
  } while (buffer && buffer != all_buffers);
  return any;
}

void undo_before_command(const char *name, size_t depth) {
  name = name ? name : "";
  end_units(UNDO_CAUSE_COMMAND); // What a timer or a process has changed
  loop = &loops[depth < LOOPS ? depth : LOOPS];
  if (depth < LOOPS)
    loop[1] = (struct CommandLoop){0};
  loop->same_command = strcmp(loop->command, name) == 0;
  snprintf(loop->command, sizeof(loop->command), "%s", name);
  loop->this_was_undo = false;
  loop->amalgamating = false;
  point_before = current_buffer->pt;
  buffer_before = current_buffer;
}

void undo_after_command(size_t depth) {
  loop = &loops[depth < LOOPS ? depth : LOOPS];
  loop->last_was_undo = loop->this_was_undo;
  end_units(loop->amalgamating ? UNDO_CAUSE_AMALGAMATE : UNDO_CAUSE_COMMAND);
  if (!loop->last_was_undo && undo_enabled(current_buffer))
    truncate_list(current_buffer);
  point_before = current_buffer->pt;
  buffer_before = current_buffer;
  if (loop > loops)
    loop--;
}

static void remove_first(Buffer *buffer) {
  UndoState *state = buffer->undo_state;
  UndoRecord *first = state->list;
  state->list = first->next;
  state->serial++;
  free_records(state, first, first->next);
}

/* `undo-auto-amalgamate': up to `amalgamating-undo-limit' runs of a command */
void undo_amalgamate(void) {
  loop->amalgamating = true;
  UndoState *own = current_buffer->undo_state;
  if (!own || own->cause != UNDO_CAUSE_AMALGAMATE)
    return;
  if (!loop->same_command ||
      (size_t)own->amalgamated >=
          lisp_get_size_t("amalgamating-undo-limit", 20)) {
    own->cause = UNDO_CAUSE_NONE;
    return;
  }
  Buffer *buffer = all_buffers;
  do {
    UndoState *state = buffer->undo_state;
    if (state && state->amalgamating && state->enabled && state->list &&
        state->list->type == UNDO_BOUNDARY)
      remove_first(buffer);
    buffer = buffer->next;
  } while (buffer && buffer != all_buffers);
}

/// As Lisp

static Lisp time_value(struct timespec time) {
  if (!time.tv_sec && !time.tv_nsec)
    return lisp_from_int(0);
  Lisp ticks = lisp_from_int((int64_t)time.tv_sec * 1000000000 + time.tv_nsec);
  Lisp rate = lisp_from_int(1000000000);
  Lisp value = lisp_cons(ticks, rate);
  lisp_drop(&ticks);
  lisp_drop(&rate);
  return value;
}

/* (A . B), of which this owns both */
static Lisp pair(Lisp a, Lisp b) {
  Lisp value = lisp_cons(a, b);
  lisp_drop(&a);
  lisp_drop(&b);
  return value;
}

static Lisp range(size_t beg, size_t end) {
  return pair(lisp_from_size_t(beg), lisp_from_size_t(end));
}

static Lisp record_value(const UndoRecord *record) {
  switch (record->type) {
  case UNDO_BOUNDARY:
    return lisp_own(LISP_NIL);
  case UNDO_POSITION:
    return lisp_from_size_t(record->position);
  case UNDO_INSERT:
    return range(record->insert.beg, record->insert.end);
  case UNDO_DELETE: {
    int64_t position = (int64_t)record->del.position;
    return pair(lisp_string_n(record->del.text, record->del.length),
                lisp_from_int(record->del.point_after ? -position : position));
  }
  case UNDO_MODTIME:
    return pair(lisp_own(LISP_T), time_value(record->modtime));
  case UNDO_PROPERTY:
    return pair(lisp_own(LISP_NIL),
                pair(lisp_own(record->property.property),
                     pair(lisp_own(record->property.value),
                          range(record->property.beg, record->property.end))));
  case UNDO_APPLY:
  case UNDO_APPLY_SEL: {
    Lisp call = pair(lisp_own(record->apply.function),
                     lisp_own(record->apply.arguments));
    if (record->type == UNDO_APPLY_SEL)
      call = pair(lisp_from_int(record->apply.delta),
                  pair(lisp_from_size_t(record->apply.beg),
                       pair(lisp_from_size_t(record->apply.end), call)));
    return pair(lisp_symbol("apply"), call);
  }
  case UNDO_MARKER:
    return pair(lisp_own(record->marker.marker),
                lisp_from_int(record->marker.adjustment));
  }
  return lisp_own(LISP_NIL);
}

/* The list from FIRST on.  Records remember theirs, so that lists share what
 * they have in common, and only what is new has to be made. */
static Lisp list_value(UndoRecord *first) {
  size_t count = 0;
  UndoRecord *known = first;
  for (; known && !known->list; known = known->next)
    count++;
  UndoRecord **records = malloc((count + 1) * sizeof(*records));
  if (!records)
    abort();
  size_t used = 0;
  for (UndoRecord *at = first; at != known; at = at->next)
    records[used++] = at;
  Lisp rest = known ? known->list : LISP_NIL;
  while (used--) {
    Lisp value = record_value(records[used]);
    records[used]->list = lisp_cons(value, rest);
    lisp_drop(&value);
    rest = records[used]->list;
  }
  free(records);
  return lisp_own(rest);
}

Lisp undo_list_value(const Buffer *buffer) {
  if (!undo_enabled(buffer))
    return lisp_own(LISP_T);
  return list_value(buffer->undo_state->list);
}

void undo_list_publish(const Buffer *buffer) {
  GlemaxMonadImage *image = lisp_monad_image();
  if (!undo_enabled(buffer)) {
    glemax_monad_image_cell_set(image, "buffer-undo-list", LISP_T);
    return;
  }
  static uint64_t clock;
  const UndoState *state = buffer->undo_state;
  size_t slot = 0;
  for (size_t i = 0; i < PUBLISHED; i++) {
    if (published[i].state == state) {
      slot = i;
      break;
    }
    if (published[i].used < published[slot].used)
      slot = i;
  }
  bool known_state = published[slot].state == state;
  size_t count = 0;
  UndoRecord *known = state->list;
  for (; known && !(known_state && known->published &&
                    known->published <= published[slot].length);
       known = known->next)
    count++;
  size_t kept = known ? known->published : 0;
  Lisp *items = malloc((count + 1) * sizeof(*items));
  if (!items)
    abort();
  UndoRecord *at = state->list;
  for (size_t i = 0; i < count; i++, at = at->next) {
    items[i] = record_value(at);
    at->published = kept + count - i;
  }
  glemax_monad_image_extend_list(image, "buffer-undo-list",
                                 "undo--published-lists", slot, PUBLISHED,
                                 known ? published[slot].length - kept
                                       : SIZE_MAX,
                                 items, count);
  for (size_t i = 0; i < count; i++)
    lisp_drop(&items[i]);
  free(items);
  published[slot].state = state;
  published[slot].length = kept + count;
  published[slot].used = ++clock;
}

static int64_t whole_number(Lisp value) {
  Marker *marker = marker_of(value);
  return marker            ? (int64_t)marker->position
         : lisp_is_int(value) ? lisp_c_int(value)
                              : 0;
}

/* The element VALUE as a record, or NULL if it means nothing */
static UndoRecord *value_record(UndoState *state, Lisp value) {
  if (lisp_nil_p(value))
    return new_record(state, UNDO_BOUNDARY);
  UndoRecord *record;
  if (lisp_is_int(value)) {
    record = new_record(state, UNDO_POSITION);
    record->position = (size_t)lisp_c_int(value);
    return record;
  }
  if (!lisp_is_cons(value))
    return NULL;
  Lisp first = lisp_car_borrowed(value), rest = lisp_cdr_borrowed(value);
  if (lisp_is_int(first) && lisp_is_int(rest)) {
    record = new_record(state, UNDO_INSERT);
    record->insert.beg = (size_t)lisp_c_int(first);
    record->insert.end = (size_t)lisp_c_int(rest);
  } else if (lisp_is_string(first) && lisp_is_int(rest)) {
    int64_t position = lisp_c_int(rest);
    size_t length = lisp_string_length(first);
    record = new_record(state, UNDO_DELETE);
    record->del.text = strndup(lisp_c_string(first), length);
    record->del.length = length;
    record->del.characters =
        lisp_string_characters(record->del.text, length);
    record->del.position = (size_t)(position < 0 ? -position : position);
    record->del.point_after = position < 0;
    textprop_snapshot_init(&record->del.properties);
  } else if (marker_of(first) && lisp_is_int(rest)) {
    record = new_record(state, UNDO_MARKER);
    record->marker.marker = lisp_own(first);
    record->marker.adjustment = (ssize_t)lisp_c_int(rest);
  } else if (first == LISP_T || lisp_is_eq(first, LISP_T)) {
    record = new_record(state, UNDO_MODTIME);
    if (lisp_is_cons(rest)) {
      int64_t ticks = whole_number(lisp_car_borrowed(rest));
      record->modtime = (struct timespec){.tv_sec = ticks / 1000000000,
                                          .tv_nsec = ticks % 1000000000};
    }
  } else if (lisp_nil_p(first) && lisp_is_cons(rest) &&
             lisp_is_cons(lisp_cdr_borrowed(rest)) &&
             lisp_is_cons(
                 lisp_cdr_borrowed(lisp_cdr_borrowed(rest)))) {
    Lisp after = lisp_cdr_borrowed(rest);
    Lisp where = lisp_cdr_borrowed(after);
    record = new_record(state, UNDO_PROPERTY);
    record->property.property = lisp_own(lisp_car_borrowed(rest));
    record->property.value = lisp_own(lisp_car_borrowed(after));
    record->property.beg = (size_t)whole_number(lisp_car_borrowed(where));
    record->property.end = (size_t)whole_number(lisp_cdr_borrowed(where));
  } else if (lisp_is_symbol(first) &&
             strcmp(lisp_symbol_name(first), "apply") == 0 &&
             lisp_is_cons(rest)) {
    bool selective = lisp_is_int(lisp_car_borrowed(rest));
    int64_t numbers[3] = {0};
    for (int i = 0; selective && i < 3 && lisp_is_cons(rest); i++) {
      numbers[i] = whole_number(lisp_car_borrowed(rest));
      rest = lisp_cdr_borrowed(rest);
    }
    if (!lisp_is_cons(rest))
      return NULL;
    record = new_record(state, selective ? UNDO_APPLY_SEL : UNDO_APPLY);
    record->apply.delta = (ssize_t)numbers[0];
    record->apply.beg = (size_t)numbers[1];
    record->apply.end = (size_t)numbers[2];
    record->apply.function = lisp_own(lisp_car_borrowed(rest));
    record->apply.arguments = lisp_own(lisp_cdr_borrowed(rest));
  } else {
    return NULL;
  }
  return record;
}

/* The record among those of STATE whose list is VALUE, or NULL */
static UndoRecord *known_list(const UndoState *state, Lisp value) {
  for (UndoRecord *at = state->list; at && at->list; at = at->next)
    if (at->list == value)
      return at;
  return NULL;
}

/* The records that the list VALUE stands for.  At its end they may be some that
 * STATE already has: that one is stored in *KNOWN. */
static UndoRecord *value_records(UndoState *state, Lisp value,
                                 UndoRecord **known) {
  UndoRecord *first = NULL, **end = &first;
  *known = NULL;
  for (; lisp_is_cons(value) && !*known; value = lisp_cdr_borrowed(value)) {
    if ((*known = known_list(state, value))) {
      *end = *known;
      break;
    }
    UndoRecord *record = value_record(state, lisp_car_borrowed(value));
    if (!record)
      continue;
    record->list = lisp_own(value);
    *end = record;
    end = &record->next;
  }
  return first;
}

void undo_list_set(Buffer *buffer, Lisp value) {
  UndoState *state = buffer->undo_state;
  if (!lisp_nil_p(value) && !lisp_is_cons(value)) {
    undo_disable(buffer);
    return;
  }
  undo_enable(buffer);
  if (lisp_nil_p(value)) {
    undo_clear(buffer);
    return;
  }
  UndoRecord *known, *old = state->list;
  UndoRecord *records = value_records(state, value, &known);
  if (records == old)
    return;
  state->list = records;
  state->serial++;
  free_records(state, old, known);
}

/// Undoing

static bool is_visible(size_t beg, size_t end) {
  return !narrowing_hides(current_buffer, beg, end) &&
         end <= rope_char_length(current_buffer->rope);
}

static void need_visible(size_t beg, size_t end) {
  if (!is_visible(beg, end))
    lisp_errorf("primitive-undo",
                "Changes to be undone are outside visible portion of buffer");
}

/* Unlike what the user does this is allowed in read-only text. */
enum { UNDO_FLAGS = BUFFER_EDIT_RECORD_UNDO | BUFFER_EDIT_VISUAL_EVENT };

static void undo_deletion(const UndoRecord *record, UndoRecord **rest) {
  size_t position = record->del.position;
  need_visible(position, position);
  /* The markers that are still where the deletion has left them */
  UndoRecord *markers = *rest, *end = markers;
  size_t count = 0;
  for (; end && end->type == UNDO_MARKER; end = end->next)
    count++;
  bool *valid = calloc(count + 1, sizeof(*valid));
  if (!valid)
    abort();
  size_t i = 0;
  for (UndoRecord *at = markers; at != end; at = at->next, i++) {
    Marker *marker = marker_of(at->marker.marker);
    valid[i] = marker && marker->buffer == current_buffer &&
               marker->position == position;
  }
  *rest = end;
  size_t inserted = 0;
  set_point(position);
  (void)buffer_edit_replace(current_buffer, position, 0, record->del.text,
                            record->del.length, UNDO_FLAGS,
                            &record->del.properties, &inserted);
  set_point(record->del.point_after ? position + inserted : position);
  i = 0;
  for (UndoRecord *at = markers; at != end; at = at->next, i++) {
    Marker *marker = marker_of(at->marker.marker);
    if (valid[i] && marker && marker->buffer)
      marker_set(marker, marker->buffer,
                 (size_t)((ssize_t)marker->position - at->marker.adjustment));
  }
  free(valid);
}

static void undo_with_function(const UndoRecord *record) {
  Buffer *buffer = current_buffer;
  size_t beg = record->apply.beg, end = record->apply.end;
  bool selective = record->type == UNDO_APPLY_SEL;
  size_t before = rope_char_length(buffer->rope);
  if (selective)
    need_visible(beg, end);
  Lisp function = lisp_own(record->apply.function);
  Lisp arguments = lisp_own(record->apply.arguments);
  const Lisp call[] = {function, arguments};
  Lisp value = lisp_call_named("apply", 2, call);
  lisp_drop(&value);
  lisp_drop(&function);
  lisp_drop(&arguments);
  if (current_buffer != buffer)
    lisp_errorf("primitive-undo", "Undo function switched buffer");
  if (selective && (ssize_t)rope_char_length(buffer->rope) !=
                       (ssize_t)before + record->apply.delta)
    lisp_errorf("primitive-undo",
                "Changes undone by function are different from the announced "
                "ones");
}

static bool same_time(struct timespec a, struct timespec b) {
  return a.tv_sec == b.tv_sec && a.tv_nsec == b.tv_nsec;
}

/* `primitive-undo': undo COUNT units from FIRST on; what is left. */
static UndoRecord *undo_units(int count, UndoRecord *first) {
  Buffer *buffer = current_buffer;
  uint64_t serial = buffer->undo_state->serial;
  bool applied = false;
  for (; count > 0; count--) {
    while (first) {
      UndoRecord *record = first;
      first = first->next;
      if (record->type == UNDO_BOUNDARY)
        break;
      switch (record->type) {
      case UNDO_POSITION:
        set_point(record->position < buffer_end(buffer) ? record->position
                                                        : buffer_end(buffer));
        break;
      case UNDO_MODTIME:
        if (same_time(record->modtime, buffer->file_time))
          buffer->modified = false;
        break;
      case UNDO_INSERT:
        need_visible(record->insert.beg, record->insert.end);
        set_point(record->insert.beg);
        (void)buffer_edit_delete(buffer, record->insert.beg,
                                 record->insert.end - record->insert.beg,
                                 UNDO_FLAGS);
        break;
      case UNDO_DELETE:
        undo_deletion(record, &first);
        break;
      case UNDO_PROPERTY:
        need_visible(record->property.beg, record->property.end);
        put_text_property(buffer, record->property.beg, record->property.end,
                          record->property.property, record->property.value);
        break;
      case UNDO_APPLY:
      case UNDO_APPLY_SEL:
        undo_with_function(record);
        applied = true;
        break;
      case UNDO_MARKER: { /* Without its deletion */
        Marker *marker = marker_of(record->marker.marker);
        if (marker && marker->buffer)
          marker_set(marker, marker->buffer,
                     (size_t)((ssize_t)marker->position -
                              record->marker.adjustment));
        break;
      }
      case UNDO_BOUNDARY:
        break;
      }
    }
  }
  /* Something must be there for a redo. */
  if (applied && serial == buffer->undo_state->serial) {
    UndoRecord *record = new_record(buffer->undo_state, UNDO_APPLY);
    record->apply.function = lisp_symbol("cdr");
    record->apply.arguments = lisp_list1(LISP_NIL);
    prepend(buffer, record);
  }
  return first;
}

/// In the region

typedef struct {
  size_t position;
  ssize_t delta;
} Delta;

typedef struct {
  Delta *items;
  size_t count, capacity;
} Deltas;

/* `undo-delta' */
static Delta record_delta(const UndoRecord *record) {
  switch (record->type) {
  case UNDO_DELETE:
    return (Delta){record->del.position, (ssize_t)record->del.characters};
  case UNDO_INSERT:
    return (Delta){record->insert.beg, (ssize_t)record->insert.beg -
                                           (ssize_t)record->insert.end};
  case UNDO_APPLY_SEL:
    return (Delta){record->apply.beg, record->apply.delta};
  default:
    return (Delta){0, 0};
  }
}

/* `undo-adjust-pos' */
static size_t adjust(size_t position, const Deltas *deltas, bool strictly) {
  for (size_t i = deltas->count; i-- > 0;) { /* The last one first */
    Delta delta = deltas->items[i];
    if (strictly ? delta.position < position : delta.position <= position) {
      ssize_t moved = (ssize_t)position - delta.delta;
      position = moved > (ssize_t)delta.position ? (size_t)moved
                                                 : delta.position;
    }
  }
  return position;
}

static void adjust_range(size_t *beg, size_t *end, const Deltas *deltas) {
  *beg = adjust(*beg, deltas, false);
  *end = adjust(*end, deltas, true);
  if (*end < *beg)
    *end = *beg;
}

static bool within(size_t position, size_t start, size_t end) {
  return start <= position && position <= end;
}

/* `undo-elt-in-region' */
static bool in_range(const UndoRecord *record, size_t start, size_t end) {
  switch (record->type) {
  case UNDO_POSITION:
    return within(record->position, start, end);
  case UNDO_DELETE:
    return within(record->del.position, start, end);
  case UNDO_PROPERTY:
    return record->property.beg >= start && record->property.end <= end;
  case UNDO_INSERT:
    return record->insert.beg >= start && record->insert.end <= end;
  default:
    return false;
  }
}

/* `undo-adjust-elt': a copy of RECORD for the text as it is now */
static UndoRecord *adjusted(UndoState *state, const UndoRecord *record,
                            const Deltas *deltas) {
  UndoRecord *copy = new_record(state, record->type);
  copy->selected = true;
  switch (record->type) {
  case UNDO_POSITION:
    copy->position = adjust(record->position, deltas, false);
    break;
  case UNDO_INSERT:
    copy->insert = record->insert;
    adjust_range(&copy->insert.beg, &copy->insert.end, deltas);
    break;
  case UNDO_DELETE:
    copy->del = record->del;
    copy->del.text = strndup(record->del.text, record->del.length);
    copy->del.position = adjust(record->del.position, deltas, false);
    textprop_snapshot_init(&copy->del.properties);
    (void)textprop_snapshot_append(&copy->del.properties,
                                   &record->del.properties);
    break;
  case UNDO_PROPERTY:
    copy->property = record->property;
    lisp_own(copy->property.property);
    lisp_own(copy->property.value);
    adjust_range(&copy->property.beg, &copy->property.end, deltas);
    break;
  case UNDO_MODTIME:
    copy->modtime = record->modtime;
    break;
  case UNDO_APPLY:
  case UNDO_APPLY_SEL:
    copy->apply = record->apply;
    lisp_own(copy->apply.function);
    lisp_own(copy->apply.arguments);
    break;
  case UNDO_MARKER:
    copy->marker = record->marker;
    lisp_own(copy->marker.marker);
    break;
  case UNDO_BOUNDARY:
    break;
  }
  return copy;
}

static bool no_redo(void) { return lisp_get_bool("undo-no-redo", false); }

/* `undo-make-selective-list': the changes between START and END, as if those
 * elsewhere had not been made */
static UndoRecord *select_changes(Buffer *buffer, size_t start, size_t end,
                                  bool skip_redone) {
  UndoState *state = buffer->undo_state;
  UndoRecord *first = NULL, *last = NULL;
  Deltas deltas = {0};
#define ADD(record)                                                            \
  do {                                                                         \
    UndoRecord *added = record;                                                \
    if (last)                                                                  \
      last->next = added;                                                      \
    else                                                                       \
      first = added;                                                           \
    last = added;                                                              \
  } while (0)
  /* The list starts with a boundary, even if it is the only one. */
  for (UndoRecord *at = state->list; at; at = at->next) {
    while (skip_redone && at->redone.kind == UNDO_LIST)
      at = at->redone.record;
    if (at->type == UNDO_BOUNDARY) {
      if (last && last->type != UNDO_BOUNDARY)
        ADD(adjusted(state, at, &deltas));
      continue;
    }
    if (at->type == UNDO_MODTIME) {
      if (!deltas.count) /* Else the buffer will still be modified. */
        ADD(adjusted(state, at, &deltas));
      continue;
    }
    if (at->type == UNDO_MARKER)
      continue; /* With its deletion */
    UndoRecord *copy = adjusted(state, at, &deltas);
    if (in_range(copy, start, end)) {
      end = (size_t)((ssize_t)end + record_delta(copy).delta);
      ADD(copy);
      if (at->type == UNDO_DELETE)
        for (UndoRecord *marker = at->next;
             marker && marker->type == UNDO_MARKER; marker = marker->next)
          ADD(adjusted(state, marker, &deltas));
      continue;
    }
    free_record(state, copy);
    Delta delta = record_delta(at);
    if (!delta.delta)
      continue;
    if (deltas.count == deltas.capacity) {
      deltas.capacity = deltas.capacity ? deltas.capacity * 2 : 32;
      deltas.items =
          realloc(deltas.items, deltas.capacity * sizeof(*deltas.items));
      if (!deltas.items)
        abort();
    }
    deltas.items[deltas.count++] = delta;
  }
#undef ADD
  free(deltas.items);
  return first;
}

/// Commands

static _Noreturn void user_error(const char *text) {
  Lisp data = lisp_list1(lisp_string(text));
  lisp_throw_with_message("user-error", data, strdup(text));
  abort();
}

static UndoMark list_mark(UndoRecord *record) {
  return record ? (UndoMark){UNDO_LIST, record} : (UndoMark){UNDO_ALL, NULL};
}

/* `undo-start' */
static void start(Buffer *buffer, bool region, size_t beg, size_t end,
                  bool skip_redone) {
  if (!undo_enabled(buffer))
    user_error("No undo information in this buffer");
  free_selection();
  pending_buffer = buffer;
  UndoRecord *list = buffer->undo_state->list;
  if (region && beg != end) {
    list = select_changes(buffer, beg < end ? beg : end, beg < end ? end : beg,
                          skip_redone);
    selection = list;
    selection_owner = buffer->undo_state;
    /* The one that `undo-more' is to skip */
    UndoRecord *boundary = new_record(buffer->undo_state, UNDO_BOUNDARY);
    boundary->selected = true;
    boundary->next = list;
    selection = list = boundary;
  }
  pending = (UndoMark){UNDO_LIST, list};
}

static void set_in_progress(bool on) {
  lisp_c_define("undo-in-progress", on ? LISP_T : LISP_NIL);
}

/* `undo-more' */
static void more(int count) {
  if (pending.kind != UNDO_LIST || pending_buffer != current_buffer)
    user_error(in_region ? "No further undo information for region"
                                    : "No further undo information");
  char *error = NULL;
  UndoRecord *volatile rest = pending.record;
  set_in_progress(true);
  LISP_PROTECT(
      frame, { rest = undo_units(count, rest); },
      { error = lisp_take_error(); });
  set_in_progress(false);
  if (error) {
    char text[512];
    snprintf(text, sizeof(text), "%s", error);
    free(error);
    lisp_errorf("undo", "%s", text);
  }
  pending = list_mark(rest);
}

static UndoRecord *without_boundaries(UndoRecord *list) {
  while (list && list->type == UNDO_BOUNDARY)
    list = list->next;
  return list;
}

/* `undo--last-change-was-undo-p' */
static UndoMark last_undo(UndoRecord *list) {
  list = without_boundaries(list);
  return list ? list->redone : (UndoMark){0};
}

/* Point moves to the change.  To record where it was would only lead back. */
static void forget_position(Buffer *buffer) {
  UndoState *state = buffer->undo_state;
  UndoRecord **at = &state->list;
  while (*at && (*at)->type != UNDO_BOUNDARY && (*at)->type != UNDO_POSITION)
    at = &(*at)->next;
  if (!*at || (*at)->type != UNDO_POSITION)
    return;
  size_t position = (*at)->position;
  for (UndoRecord *above = state->list; above != *at; above = above->next)
    drop_list(above);
  while (*at && (*at)->type != UNDO_BOUNDARY) {
    UndoRecord *record = *at;
    if (record->type == UNDO_POSITION && record->position == position) {
      *at = record->next;
      free_records(state, record, record->next);
    } else {
      drop_list(record);
      at = &record->next;
    }
  }
  state->serial++;
}

/* `undo': ARGUMENT is the raw prefix argument. */
static void undo_changes(Lisp argument, bool skip_redone) {
  Buffer *buffer = current_buffer;
  bool number = lisp_is_int(argument);
  loop->this_was_undo = false;
  bool continued = loop->last_was_undo && pending_buffer == buffer &&
                   undo_enabled(buffer) &&
                   (pending.kind == UNDO_ALL ||
                    last_undo(buffer->undo_state->list).kind != UNDO_NO_LIST);
  if (!continued) {
    in_region = (buffer->region.active && buffer->region.mark >= 0) ||
                (!number && lisp_is_true(argument) && buffer->region.mark >= 0);
    start(buffer, in_region, in_region ? (size_t)buffer->region.mark : 0,
          buffer->pt, skip_redone);
    more(1); /* To the boundary at the end of the last command */
  }
  loop->this_was_undo = true;
  UndoMark redone = pending.kind == UNDO_LIST ? pending.record->redone
                                              : (UndoMark){0};
  bool redo = redone.kind != UNDO_NO_LIST && !skip_redone;
  if (skip_redone && redone.kind == UNDO_LIST) {
    /* After undo, redo, undo, redo, that is only the last one. */
    while (redone.kind == UNDO_LIST &&
           redone.record->redone.kind != UNDO_NO_LIST)
      redone = redone.record->redone;
    pending = redone.kind == UNDO_LIST ? redone : (UndoMark){.kind = UNDO_ALL};
  }
  int count = number ? (int)lisp_c_int(argument) : 1;
  more(count); /* If this fails, another undo does as well. */
  UndoRecord *list = without_boundaries(buffer->undo_state->list);
  if (list) {
    if (in_region)
      list->redone = (UndoMark){.kind = UNDO_IN_REGION};
    else if (pending.kind == UNDO_LIST && pending.record == list)
      list->redone = list->redone.kind != UNDO_NO_LIST
                         ? list->redone
                         : (UndoMark){.kind = UNDO_EMPTY};
    else
      list->redone = pending;
  }
  forget_position(buffer);
  if (buffer->region.active) /* As after any change */
    deactivate_mark();
  if (selected_frame && !selected_frame->wm.selected->is_minibuffer)
    message("%s%s", redo ? "Redo" : "Undo", in_region ? " in region" : "");
}

static Lisp undo(Lisp argument) {
  undo_changes(argument, no_redo());
  return lisp_own(LISP_NIL);
}
static Lisp undo_only(Lisp argument) {
  undo_changes(argument, true);
  return lisp_own(LISP_NIL);
}

/* `undo-redo' */
static Lisp undo_redo(Lisp argument) {
  Buffer *buffer = current_buffer;
  if (!undo_enabled(buffer) ||
      last_undo(buffer->undo_state->list).kind == UNDO_NO_LIST)
    user_error("No undone changes to redo");
  UndoState *state = buffer->undo_state;
  int count = lisp_is_int(argument) ? (int)lisp_c_int(argument) : 1;
  UndoRecord *first = without_boundaries(state->list);
  bool region = in_region;
  pending = (UndoMark){UNDO_LIST, first};
  pending_buffer = buffer;
  more(count);
  UndoRecord *rest = pending.kind == UNDO_LIST ? pending.record : NULL;
  /* As if neither the undo nor this had ever happened */
  UndoRecord *old = state->list;
  state->list = rest;
  state->serial++;
  pending = last_undo(rest);
  if (pending.kind != UNDO_LIST && pending.kind != UNDO_NO_LIST)
    pending = (UndoMark){.kind = UNDO_ALL};
  free_records(state, old, rest);
  if (buffer->region.active)
    deactivate_mark();
  message("Redo%s", region ? " in region" : "");
  loop->this_was_undo = true;
  return lisp_own(LISP_NIL);
}

/// Lisp

static Lisp lisp_undo_boundary(void) {
  undo_boundary(current_buffer);
  return lisp_own(LISP_NIL);
}

static Lisp lisp_undo_start(Lisp beg, Lisp end) {
  bool region = beg && end && lisp_is_true(beg) && lisp_is_true(end);
  start(current_buffer, region,
        region ? (size_t)integer_or_marker("undo-start", 1, beg) : 0,
        region ? (size_t)integer_or_marker("undo-start", 2, end) : 0,
        no_redo());
  return lisp_own(LISP_NIL);
}

static Lisp lisp_undo_more(Lisp count) {
  more(lisp_to_int(count));
  return lisp_own(pending.kind == UNDO_LIST ? LISP_NIL : LISP_T);
}

/* (primitive-undo N LIST) */
static Lisp primitive_undo(Lisp count, Lisp list) {
  UndoState *state = current_buffer->undo_state;
  UndoRecord *known;
  UndoRecord *first = value_records(state, list, &known);
  UndoRecord *rest = undo_units(lisp_to_int(count), first);
  Lisp value = list_value(rest);
  while (first && first != known) {
    UndoRecord *next = first->next;
    free_record(state, first);
    first = next;
  }
  return value;
}

static Lisp amalgamate(void) {
  undo_amalgamate();
  return lisp_own(LISP_NIL);
}

static Lisp add_boundaries(void) {
  end_units(loop->amalgamating ? UNDO_CAUSE_AMALGAMATE : UNDO_CAUSE_COMMAND);
  loop->amalgamating = false;
  return lisp_own(LISP_NIL);
}

/* What ran for longer than a command ends a unit as well. */
static Lisp timer_boundaries(void) {
  return lisp_bool(end_units(UNDO_CAUSE_TIMER));
}

static Lisp set_undo_list(Lisp list) {
  undo_list_set(current_buffer, list);
  return lisp_own(list);
}

/* (undo--silently FUNCTION): its changes are none of the user, such as those
 * of highlighting. */
Lisp undo_silently(Lisp function, size_t count, const Lisp *arguments) {
  Buffer *buffer = current_buffer;
  bool was = undo_enabled(buffer);
  undo_disable(buffer);
  Lisp value = NULL;
  char *error = lisp_call_protected(function, count, arguments, &value);
  if (was)
    undo_enable(buffer);
  if (error) {
    char text[512];
    snprintf(text, sizeof(text), "%s", error);
    free(error);
    lisp_errorf("undo--silently", "%s", text);
  }
  return value;
}

static Lisp silently(Lisp function) {
  return undo_silently(function, 0, NULL);
}

/* (undo--join-since LIST): remove the boundaries that are newer than LIST. */
static Lisp join_since(Lisp list) {
  UndoState *state = current_buffer->undo_state;
  if (!state->enabled || !state->list)
    return lisp_own(LISP_NIL);
  UndoRecord *end = lisp_is_cons(list) ? known_list(state, list) : NULL;
  if (!end && lisp_is_cons(list))
    return lisp_own(LISP_NIL); /* It was cut off. */
  UndoRecord **at = &state->list;
  if ((*at)->type == UNDO_BOUNDARY && *at != end)
    at = &(*at)->next; /* The one that ends the last unit */
  while (*at && *at != end) {
    UndoRecord *record = *at;
    drop_list(record);
    if (record->type == UNDO_BOUNDARY) {
      *at = record->next;
      free_records(state, record, record->next);
    } else {
      at = &record->next;
    }
  }
  if (state->list)
    drop_list(state->list);
  state->serial++;
  return lisp_own(LISP_NIL);
}

/* (undo--back-to LIST): undo all that is newer than LIST, and forget it. */
static Lisp back_to(Lisp list) {
  UndoState *state = current_buffer->undo_state;
  UndoRecord *end = lisp_is_cons(list) ? known_list(state, list) : NULL;
  if (!state->enabled || (!end && lisp_is_cons(list)))
    lisp_errorf("cancel-change-group", "The change group cannot be undone");
  UndoRecord *first = state->list;
  while (first && first != end) {
    /* One unit at a time, but never past END */
    UndoRecord *stop = first;
    while (stop->type != UNDO_BOUNDARY && stop->next && stop->next != end)
      stop = stop->next;
    UndoRecord *after = stop->next;
    stop->next = NULL;
    undo_units(1, first);
    stop->next = after;
    first = after;
  }
  UndoRecord *old = state->list;
  state->list = end;
  state->serial++;
  free_records(state, old, end);
  return lisp_own(LISP_NIL);
}

void init_undo_bindings(void) {
  lisp_c_define_gsubr("undo-boundary", 0, 0, 0, lisp_undo_boundary);
  lisp_c_define_gsubr("undo-start", 0, 2, 0, lisp_undo_start);
  lisp_c_define_gsubr("undo-more", 1, 0, 0, lisp_undo_more);
  lisp_c_define_gsubr("primitive-undo", 2, 0, 0, primitive_undo);
  lisp_c_define_gsubr("undo-auto-amalgamate", 0, 0, 0, amalgamate);
  lisp_c_define_gsubr("undo-auto--add-boundary", 0, 0, 0, add_boundaries);
  lisp_c_define_gsubr("undo-auto--boundary-timer", 0, 0, 0, timer_boundaries);
  lisp_c_define_gsubr("undo--silently", 1, 0, 0, silently);
  lisp_c_define_gsubr("undo--join-since", 1, 0, 0, join_since);
  lisp_c_define_gsubr("undo--back-to", 1, 0, 0, back_to);
  lisp_c_define_gsubr("set-buffer-undo-list!", 1, 0, 0, set_undo_list);
  lisp_c_define_gsubr("undo", 0, 1, 0, undo);
  lisp_c_define_gsubr("undo-redo", 0, 1, 0, undo_redo);
  lisp_c_define_gsubr("undo-only", 0, 1, 0, undo_only);
  finish_command(
      "undo", "*P",
      "Undo some previous changes.\n"
      "Repeat this command to undo more changes.\n"
      "A numeric ARG serves as a repeat count.\n\n"
      "In Transient Mark mode when the mark is active, undo changes only "
      "within\nthe current region.  Similarly, when not in Transient Mark "
      "mode, just \\[universal-argument]\nas an argument limits undo to "
      "changes within the current region.");
  finish_command(
      "undo-redo", "*p",
      "Undo the last ARG undos, i.e., redo the last ARG changes.\n"
      "Interactively, ARG is the prefix numeric argument and defaults to 1.");
  finish_command(
      "undo-only", "*p",
      "Undo some previous changes.\n"
      "Repeat this command to undo more changes.\n"
      "A numeric ARG serves as a repeat count.\n"
      "Contrary to `undo', this will not redo a previous undo.");
}
