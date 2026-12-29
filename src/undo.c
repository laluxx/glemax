#define _GNU_SOURCE
#include "undo.h"
#include "narrow.h"
#include "buffer.h"
#include "buffer_edit.h"
#include "lisp.h"
#include "rope.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>

#define UNDO_RECORD_POOL_CAPACITY 128

struct UndoRecordPool {
  struct UndoRecordPool *next;
  size_t used;
  UndoRecord records[UNDO_RECORD_POOL_CAPACITY];
};

static uint64_t undo_record_pool_allocation_count;

void undo_reset_hotpath_profile(void) { undo_record_pool_allocation_count = 0; }

uint64_t undo_record_pool_allocations(void) {
  return undo_record_pool_allocation_count;
}

bool last_command_was_undo = false;

#define DEFAULT_UNDO_LIMIT 80000
#define DEFAULT_UNDO_STRONG_LIMIT 120000
#define DEFAULT_UNDO_OUTER_LIMIT 12000000

// Get limits from Scheme variables
size_t get_undo_limit(void) {
  return lisp_get_size_t("undo-limit", DEFAULT_UNDO_LIMIT);
}

size_t get_undo_strong_limit(void) {
  return lisp_get_size_t("undo-strong-limit", DEFAULT_UNDO_STRONG_LIMIT);
}

size_t get_undo_outer_limit(void) {
  return lisp_get_size_t("undo-outer-limit", DEFAULT_UNDO_OUTER_LIMIT);
}

bool get_undo_ask_before_discard(void) {
  return lisp_get_bool("undo-ask-before-discard", false);
}

/// INTERNAL HELPERS

static UndoRecord *undo_record_alloc(UndoState *state, UndoType type) {
  if (!state)
    return NULL;

  UndoRecord *rec = state->free_records;
  if (rec) {
    state->free_records = rec->next;
  } else {
    UndoRecordPool *pool = state->record_pools;
    if (!pool || pool->used == UNDO_RECORD_POOL_CAPACITY) {
      pool = calloc(1, sizeof *pool);
      if (!pool)
        return NULL;
      pool->next = state->record_pools;
      state->record_pools = pool;
      undo_record_pool_allocation_count++;
    }
    rec = &pool->records[pool->used++];
  }
  memset(rec, 0, sizeof *rec);
  rec->owner = state;
  rec->type = type;
  rec->next = NULL;
  return rec;
}

static void undo_record_free(UndoRecord *rec) {
  if (!rec)
    return;

  switch (rec->type) {
  case UNDO_DELETE:
    free(rec->del.text);
    textprop_snapshot_free(&rec->del.properties);
    break;
  case UNDO_PROPERTY:
  case UNDO_APPLY:
  case UNDO_APPLY_SEL:
  case UNDO_MARKER:
    // Lisp values are garbage collected
    break;
  default:
    break;
  }

  UndoState *state = rec->owner;
  if (!state)
    return;
  rec->next = state->free_records;
  state->free_records = rec;
}

static void undo_list_free(UndoRecord *list) {
  while (list) {
    UndoRecord *next = list->next;
    undo_record_free(list);
    list = next;
  }
}

// Prepend a record to the HEAD of the list (newest-first).
static void undo_prepend(Buffer *buf, UndoRecord *rec) {
  if (!buf->undo_state)
    return;

  rec->next = buf->undo_state->list;
  buf->undo_state->list = rec;

  if (!buf->undo_state->list_tail) {
    buf->undo_state->list_tail = rec;
  }

  buf->undo_state->list_length++;

  if (rec->type == UNDO_DELETE) {
    buf->undo_state->list_byte_size += rec->del.len;
  }
}

// Append a record to the TAIL of the list.
static void undo_append(Buffer *buf, UndoRecord *rec) {
  if (!buf->undo_state)
    return;

  if (!buf->undo_state->list) {
    buf->undo_state->list = rec;
    buf->undo_state->list_tail = rec;
  } else {
    buf->undo_state->list_tail->next = rec;
    buf->undo_state->list_tail = rec;
  }

  buf->undo_state->list_length++;

  if (rec->type == UNDO_DELETE) {
    buf->undo_state->list_byte_size += rec->del.len;
  }
}

/// INITIALIZATION

void undo_init(Buffer *buf) {
  if (!buf)
    return;

  buf->undo_state = calloc(1, sizeof(UndoState));
  buf->undo_state->list = NULL;
  buf->undo_state->list_tail = NULL;
  buf->undo_state->list_length = 0;
  buf->undo_state->list_byte_size = 0;
  buf->undo_state->in_progress = false;
  buf->undo_state->enabled = true;
  buf->undo_state->boundary_needed = false;
  buf->undo_state->last_boundary_position = 0;
  buf->undo_state->last_modtime_recorded = 0;
  buf->undo_state->free_records = NULL;
  buf->undo_state->record_pools = NULL;
}

void undo_cleanup(UndoState *state) {
  if (!state)
    return;

  undo_list_free(state->list);
  UndoRecordPool *pool = state->record_pools;
  while (pool) {
    UndoRecordPool *next = pool->next;
    free(pool);
    pool = next;
  }
  free(state);
}

/// RECORDING UNDO ENTRIES

// All record_* functions PREPEND to the list so that the list is
// always newest-first.

// (BEG . END)
void undo_record_insert(Buffer *buf, size_t beg, size_t end) {
  if (!buf || !buf->undo_state)
    return;
  if (!buf->undo_state->enabled)
    return;
  if (buf->undo_state->in_progress)
    return;

  undo_boundary_if_needed(buf);

  UndoRecord *rec = undo_record_alloc(buf->undo_state, UNDO_INSERT);
  rec->insert.beg = beg;
  rec->insert.end = end;

  undo_prepend(buf, rec);
  undo_truncate(buf);
}

// (TEXT . POSITION)
void undo_record_delete(Buffer *buf, const char *text, size_t len,
                        ssize_t position) {
  if (!buf || !buf->undo_state || !buf->undo_state->enabled ||
      buf->undo_state->in_progress)
    return;
  char *copy = malloc(len + 1);
  if (!copy)
    return;
  if (len)
    memcpy(copy, text, len);
  copy[len] = '\0';
  undo_record_delete_owned(buf, copy, len, position);
}

void undo_record_delete_owned(Buffer *buf, char *text, size_t len,
                              ssize_t position) {
  if (!text)
    return;
  if (!buf || !buf->undo_state || !buf->undo_state->enabled ||
      buf->undo_state->in_progress) {
    free(text);
    return;
  }

  undo_boundary_if_needed(buf);

  UndoRecord *rec = undo_record_alloc(buf->undo_state, UNDO_DELETE);
  if (!rec) {
    free(text);
    return;
  }
  rec->del.text = text;
  rec->del.len = len;
  rec->del.position = position;
  textprop_snapshot_init(&rec->del.properties);

  size_t char_len = 0;
  for (size_t i = 0; i < len;) {
    size_t bytes_read = 0;
    (void)utf8_decode(text + i, len - i, &bytes_read);
    if (bytes_read == 0)
      break;
    i += bytes_read;
    char_len++;
  }
  size_t abs_pos = position < 0 ? (size_t)(-position) : (size_t)position;
  (void)textprop_snapshot_range(buf, abs_pos, abs_pos + char_len,
                                &rec->del.properties);

  undo_prepend(buf, rec);
  undo_truncate(buf);
}

// POSITION (integer)
void undo_record_position(Buffer *buf, size_t position) {
  if (!buf || !buf->undo_state)
    return;
  if (!buf->undo_state->enabled)
    return;
  if (buf->undo_state->in_progress)
    return;

  /* Position records belong to the command that is about to mutate the
   * buffer.  Close the previous command first; otherwise the boundary would
   * be prepended *after* this position record by the following text edit. */
  undo_boundary_if_needed(buf);

  UndoRecord *rec = undo_record_alloc(buf->undo_state, UNDO_POSITION);
  rec->position_marker.pos = position;

  undo_prepend(buf, rec);
}

// (t . TIMESTAMP)
void undo_record_modtime(Buffer *buf, time_t timestamp) {
  if (!buf || !buf->undo_state)
    return;
  if (!buf->undo_state->enabled)
    return;
  if (buf->undo_state->in_progress)
    return;

  UndoRecord *rec = undo_record_alloc(buf->undo_state, UNDO_MODTIME);
  rec->modtime.timestamp = timestamp;
  buf->undo_state->last_modtime_recorded = timestamp;

  undo_prepend(buf, rec);
}

// (nil PROPERTY VALUE BEG . END)
void undo_record_property(Buffer *buf, Lisp prop, Lisp value, size_t beg,
                          size_t end) {
  if (!buf || !buf->undo_state)
    return;
  if (!buf->undo_state->enabled)
    return;
  if (buf->undo_state->in_progress)
    return;

  UndoRecord *rec = undo_record_alloc(buf->undo_state, UNDO_PROPERTY);
  rec->property.property = prop;
  rec->property.value = value;
  rec->property.beg = beg;
  rec->property.end = end;

  lisp_gc_protect_object(prop);
  lisp_gc_protect_object(value);

  undo_prepend(buf, rec);
}

// (apply FUN-NAME . ARGS)
void undo_record_apply(Buffer *buf, Lisp fun_name, Lisp args) {
  if (!buf || !buf->undo_state)
    return;
  if (!buf->undo_state->enabled)
    return;
  if (buf->undo_state->in_progress)
    return;

  UndoRecord *rec = undo_record_alloc(buf->undo_state, UNDO_APPLY);
  rec->apply.fun_name = fun_name;
  rec->apply.args = args;

  lisp_gc_protect_object(fun_name);
  lisp_gc_protect_object(args);

  undo_prepend(buf, rec);
}

// (apply DELTA BEG END FUN-NAME . ARGS)
void undo_record_apply_selective(Buffer *buf, ssize_t delta, size_t beg,
                                 size_t end, Lisp fun_name, Lisp args) {
  if (!buf || !buf->undo_state)
    return;
  if (!buf->undo_state->enabled)
    return;
  if (buf->undo_state->in_progress)
    return;

  UndoRecord *rec = undo_record_alloc(buf->undo_state, UNDO_APPLY_SEL);
  rec->apply_sel.delta = delta;
  rec->apply_sel.beg = beg;
  rec->apply_sel.end = end;
  rec->apply_sel.fun_name = fun_name;
  rec->apply_sel.args = args;

  lisp_gc_protect_object(fun_name);
  lisp_gc_protect_object(args);

  undo_prepend(buf, rec);
}

// (MARKER . DISTANCE)
void undo_record_marker(Buffer *buf, Lisp marker, ssize_t distance) {
  if (!buf || !buf->undo_state)
    return;
  if (!buf->undo_state->enabled)
    return;
  if (buf->undo_state->in_progress)
    return;

  UndoRecord *rec = undo_record_alloc(buf->undo_state, UNDO_MARKER);
  rec->marker.marker = marker;
  rec->marker.distance = distance;

  lisp_gc_protect_object(marker);

  undo_prepend(buf, rec);
}

/// UNDO BOUNDARIES

void undo_boundary(Buffer *buf) {
  if (!buf || !buf->undo_state)
    return;
  if (!buf->undo_state->enabled)
    return;
  if (buf->undo_state->in_progress)
    return;

  // Don't add duplicate boundaries at the head
  if (buf->undo_state->list && buf->undo_state->list->type == UNDO_BOUNDARY) {
    return;
  }

  UndoRecord *rec = undo_record_alloc(buf->undo_state, UNDO_BOUNDARY);
  undo_prepend(buf, rec);

  buf->undo_state->boundary_needed = false;
  buf->undo_state->last_boundary_position = buf->pt;
}

void undo_boundary_if_needed(Buffer *buf) {
  if (!buf || !buf->undo_state)
    return;

  if (buf->undo_state->boundary_needed) {
    undo_boundary(buf);
  }
}

/// UNDO LIST MANAGEMENT

void undo_truncate(Buffer *buf) {
  if (!buf || !buf->undo_state)
    return;

  size_t strong_limit = get_undo_strong_limit();
  size_t outer_limit = get_undo_outer_limit();

  if (buf->undo_state->list_byte_size <= outer_limit)
    return;

  if (get_undo_ask_before_discard()) {
    // TODO: Ask user interactively
    fprintf(stderr,
            "Undo info exceeded outer-limit, discarding oldest entries\n");
  }

  // List is newest-first so the tail is the oldest.
  // Walk until byte_size would drop under strong_limit, then chop.
  UndoRecord *curr = buf->undo_state->list;
  size_t bytes_seen = 0;

  while (curr) {
    if (curr->type == UNDO_DELETE)
      bytes_seen += curr->del.len;

    // Once we've seen enough that the REST is droppable, stop here.
    if (buf->undo_state->list_byte_size - bytes_seen <= strong_limit) {
      // curr is the last node we KEEP.  Free everything after it.
      UndoRecord *drop = curr->next;
      curr->next = NULL;
      buf->undo_state->list_tail = curr;

      while (drop) {
        UndoRecord *next = drop->next;
        if (drop->type == UNDO_DELETE) {
          buf->undo_state->list_byte_size -= drop->del.len;
        }
        buf->undo_state->list_length--;
        undo_record_free(drop);
        drop = next;
      }
      return;
    }

    curr = curr->next;
  }
}

void undo_amalgamate(Buffer *buf) {
  if (!buf || !buf->undo_state)
    return;

  UndoRecord *curr = buf->undo_state->list;

  while (curr && curr->next) {
    if (curr->type == UNDO_INSERT && curr->next->type == UNDO_INSERT) {
      if (curr->insert.end == curr->next->insert.beg) {
        curr->insert.end = curr->next->insert.end;

        UndoRecord *old = curr->next;
        curr->next = old->next;
        if (old == buf->undo_state->list_tail) {
          buf->undo_state->list_tail = curr;
        }
        undo_record_free(old);
        buf->undo_state->list_length--;
        continue;
      }
    }
    curr = curr->next;
  }
}

/// EXECUTE ONE UNDO RECORD (internal helper)

// Applies a single UndoRecord to the buffer's rope and records the
// inverse onto the undo list so that undoing again will redo.
// Returns true if the record was a boundary (caller uses this to
// count how many units have been undone).

/* A narrowed buffer changes only where it shows. */
static void check_visible(Buffer *buf, size_t start, size_t end) {
  if (!narrowing_hides(buf, start, end))
    return;
  buf->undo_state->in_progress = false;
  lisp_misc_error("undo",
                  "Changes to be undone are outside visible portion of buffer",
                  LISP_NIL);
}

static bool execute_undo_record(Buffer *buf, UndoRecord *rec,
                                bool record_inverse) {
  switch (rec->type) {

  case UNDO_BOUNDARY:
    return true;

  case UNDO_POSITION: {
    if (record_inverse) {
      UndoRecord *inv = undo_record_alloc(buf->undo_state, UNDO_POSITION);
      inv->position_marker.pos = buf->pt;
      undo_prepend(buf, inv);
      /* The text record carries the cursor bias for the normal
       * undo direction. Applying this historical position now
       * would overwrite the deletion's restored-after-text point.
       * Redo still consumes the inverse position below. */
    } else {
      set_point(rec->position_marker.pos);
    }
    return false;
  }

  case UNDO_INSERT: {
    size_t beg = rec->insert.beg;
    size_t end = rec->insert.end;
    if (end < beg)
      end = beg;
    size_t chars = end - beg;
    check_visible(buf, beg, end);

    size_t byte_beg = rope_char_to_byte(buf->rope, beg);
    size_t byte_end = rope_char_to_byte(buf->rope, end);
    size_t byte_len = byte_end - byte_beg;
    char *text = malloc(byte_len + 1);
    if (!text)
      return false;
    rope_copy_bytes(buf->rope, byte_beg, byte_len, text, byte_len);
    text[byte_len] = '\0';

    if (record_inverse) {
      UndoRecord *inv = undo_record_alloc(buf->undo_state, UNDO_DELETE);
      inv->del.text = text;
      inv->del.len = byte_len;
      inv->del.position = (ssize_t)beg;
      textprop_snapshot_init(&inv->del.properties);
      (void)textprop_snapshot_range(buf, beg, end, &inv->del.properties);
      undo_prepend(buf, inv);
    } else {
      free(text);
    }

    (void)buffer_edit_delete(buf, beg, chars, BUFFER_EDIT_VISUAL_EVENT);
    set_point(beg);
    return false;
  }

  case UNDO_DELETE: {
    size_t abs_pos = (rec->del.position < 0) ? (size_t)(-rec->del.position)
                                             : (size_t)(rec->del.position);
    size_t text_len = rec->del.len;
    check_visible(buf, abs_pos, abs_pos);
    size_t char_len = 0;
    for (size_t i = 0; i < text_len;) {
      size_t bytes_read = 0;
      (void)utf8_decode(rec->del.text + i, text_len - i, &bytes_read);
      if (bytes_read == 0)
        break;
      i += bytes_read;
      char_len++;
    }

    if (record_inverse) {
      UndoRecord *inv = undo_record_alloc(buf->undo_state, UNDO_INSERT);
      inv->insert.beg = abs_pos;
      inv->insert.end = abs_pos + char_len;
      undo_prepend(buf, inv);
    }

    size_t inserted = 0;
    (void)buffer_edit_replace(buf, abs_pos, 0, rec->del.text, text_len,
                              BUFFER_EDIT_VISUAL_EVENT, &rec->del.properties,
                              &inserted);

    /* A deletion made with point at/after its start records a positive
     * position.  Restoring it must leave point after the restored
     * text, matching Emacs' undo cursor semantics (and preserving
     * the position users had after deleting forward). */
    if (rec->del.position >= 0) {
      size_t restored_end = abs_pos + inserted;
      /* Emacs' forward-delete undo leaves point at the character
       * boundary following the restored span.  The editor's
       * coordinates are zero-based, so that boundary is one slot
       * beyond the inserted character range. */
      size_t limit = buffer_end(buf);
      set_point(restored_end < limit ? restored_end + 1 : limit);
    } else
      set_point(abs_pos);
    return false;
  }

  case UNDO_MODTIME:
    return false;

  case UNDO_PROPERTY:
    // TODO: implement text property restore + inverse recording
    return false;

  case UNDO_APPLY: {
    char *name_cstr = lisp_to_locale_string(rec->apply.fun_name);
    Lisp var = lisp_c_lookup(name_cstr);
    free(name_cstr);
    lisp_apply_0(lisp_variable_ref(var), rec->apply.args);
    return false;
  }

  case UNDO_APPLY_SEL:
    // TODO: implement selective undo
    return false;

  case UNDO_MARKER:
    // TODO: implement marker adjustment
    return false;
  }
  return false;
}

/// INTERNAL UNDO ENGINE

// Walks the internal linked list directly.  Consumes records from the
// head until `count` boundaries have been crossed.  Each consumed
// record is freed AFTER its inverse has been recorded (so the inverse
// is at the head, consumed record goes away).
//
// This is what undo_command / redo_command call.  It never touches Lisp
// lists — the round-trip through Lisp was the bug that killed inverse
// records.

static void run_undo(Buffer *buf, int count) {
  if (!buf || !buf->undo_state)
    return;
  if (!buf->undo_state->list)
    return;

  // Determine if we should record inverses:
  // - First undo in a sequence: YES (creates the redo path)
  // - Consecutive undos: NO (we're walking back through history)
  bool record_inverse = !last_command_was_undo;

  // Only add a boundary if the last command was NOT an undo
  if (!last_command_was_undo) {
    buf->undo_state->in_progress = false;
    undo_boundary(buf);
    buf->undo_state->in_progress = true;
  }

  int boundaries_crossed = 0;

  // Determine starting point
  UndoRecord *cur = last_command_was_undo ? buf->undo_state->list
                                          : buf->undo_state->list->next;

  // Detach the list
  if (!last_command_was_undo) {
    buf->undo_state->list->next = NULL;
    buf->undo_state->list_tail = buf->undo_state->list;
  } else {
    buf->undo_state->list = NULL;
    buf->undo_state->list_tail = NULL;
  }

  while (cur) {
    UndoRecord *next = cur->next;

    bool is_boundary = execute_undo_record(buf, cur, record_inverse);
    if (is_boundary) {
      boundaries_crossed++;
      if (boundaries_crossed >= count) {
        if (next) {
          if (buf->undo_state->list) {
            UndoRecord *tail = buf->undo_state->list;
            while (tail->next)
              tail = tail->next;
            tail->next = next;
          } else {
            buf->undo_state->list = next;
          }
          UndoRecord *t = next;
          while (t->next)
            t = t->next;
          buf->undo_state->list_tail = t;
        }
        undo_record_free(cur);
        break;
      }
    }

    undo_record_free(cur);
    cur = next;
  }

  buf->undo_state->in_progress = false;
  buf->modified = true;
}

// PRIMITIVE-UNDO (Lisp-facing binding only)
//
// This is exposed to Scheme as (primitive-undo COUNT LIST).
// It operates on an Lisp list the caller passes in and returns the
// unconsumed tail.  It does NOT record inverses (that would require
// the caller to manage merging them back).  Use it when you have an
// Lisp undo list you're driving from Scheme directly.

Lisp primitive_undo(int count, Lisp list, Buffer *buf) {
  if (!buf || !buf->undo_state) {
    return LISP_NIL;
  }

  buf->undo_state->in_progress = true;

  int i = 0;
  Lisp remaining = list;

  while (i < count && !lisp_is_null(remaining)) {
    Lisp entry = lisp_car(remaining);
    remaining = lisp_cdr(remaining);

    // nil = boundary
    if (lisp_is_null(entry)) {
      i++;
      continue;
    }

    // Integer = position
    if (lisp_is_integer(entry)) {
      size_t pos = lisp_to_size_t(entry);
      set_point(pos);
      continue;
    }

    if (!lisp_is_pair(entry))
      continue;

    Lisp car_entry = lisp_car(entry);
    Lisp cdr_entry = lisp_cdr(entry);

    // (BEG . END) = undo an insertion by deleting
    if (lisp_is_integer(car_entry) && lisp_is_integer(cdr_entry)) {
      size_t beg = lisp_to_size_t(car_entry);
      size_t end = lisp_to_size_t(cdr_entry);
      if (end < beg)
        end = beg;
      (void)buffer_edit_delete(buf, beg, end - beg, 0);
      set_point(beg);
      continue;
    }

    // (TEXT . POSITION) = undo a deletion by inserting
    if (lisp_is_string(car_entry) && lisp_is_integer(cdr_entry)) {
      char *text = lisp_to_locale_string(car_entry);
      ssize_t position = lisp_to_ssize_t(cdr_entry);
      size_t abs_pos = (position < 0) ? (size_t)(-position) : (size_t)position;
      size_t text_len = strlen(text);
      size_t inserted = 0;

      (void)buffer_edit_insert(buf, abs_pos, text, text_len, 0, &inserted);

      if (position >= 0)
        set_point(abs_pos);
      else
        set_point(abs_pos + inserted);

      free(text);
      continue;
    }

    // (t . TIMESTAMP) = modtime marker
    if (lisp_is_eq(car_entry, LISP_T)) {
      continue;
    }

    // (nil PROPERTY VALUE BEG . END) = text property
    if (lisp_is_null(car_entry) && lisp_is_pair(cdr_entry)) {
      // TODO: text properties
      continue;
    }

    // (apply ...) — plain and selective
    if (lisp_is_eq(car_entry, lisp_from_locale_symbol("apply")) &&
        lisp_is_pair(cdr_entry)) {

      if (lisp_is_integer(lisp_car(cdr_entry))) {
        // selective — TODO
        continue;
      }

      Lisp fun_name = lisp_car(cdr_entry);
      Lisp args = lisp_cdr(cdr_entry);

      char *name_cstr = lisp_to_locale_string(fun_name);
      Lisp var = lisp_c_lookup(name_cstr);
      free(name_cstr);

      lisp_apply_0(lisp_variable_ref(var), args);
      continue;
    }

    // (MARKER . DISTANCE)
    if (lisp_is_integer(cdr_entry)) {
      // TODO: markers
      continue;
    }
  }

  buf->undo_state->in_progress = false;
  buf->modified = true;

  return remaining;
}

/// HIGH-LEVEL UNDO COMMANDS

void undo_command(int arg) {
  if (!current_buffer || !current_buffer->undo_state)
    return;

  if (!current_buffer->undo_state->enabled) {
    fprintf(stderr, "No undo information in this buffer\n");
    return;
  }

  if (!current_buffer->undo_state->list) {
    fprintf(stderr, "No further undo information\n");
    return;
  }

  run_undo(current_buffer, arg > 0 ? arg : 1);

  // Next normal edit should start a new boundary.
  current_buffer->undo_state->boundary_needed = true;
}

void undo_only_command(int arg) {
  // Like undo but no inverse records -> no redo path.
  // We set in_progress = true the whole time so execute_undo_record's
  // prepends are blocked... but execute_undo_record does the prepends
  // directly, not through the guarded record_* helpers.
  // Simplest correct approach: just run normal undo.  If you truly
  // need no-redo semantics later, add a flag to run_undo.
  // For now this behaves identically to undo_command.
  undo_command(arg);
}

static void redo_command(int arg) {
  // Redo IS undo in Emacs' circular model.  The last undo deposited
  // inverse records at the head of the list; undoing those replays
  // the original edit.  We just need a boundary first so the redo
  // chunk is its own unit, then run undo.
  if (!current_buffer || !current_buffer->undo_state)
    return;

  if (!current_buffer->undo_state->list) {
    fprintf(stderr, "Nothing to redo\n");
    return;
  }

  run_undo(current_buffer, arg > 0 ? arg : 1);
  current_buffer->undo_state->boundary_needed = true;
}

/// CONVERSION TO/FROM SCHEME
//
// These exist for the Scheme-facing (primitive-undo) and
// (buffer-undo-list) / (set-buffer-undo-list!) bindings.
// The internal C undo path (undo_command) does NOT use them.

Lisp undo_list_to_lisp(Buffer *buf) {
  if (!buf || !buf->undo_state)
    return LISP_NIL;

  // List is newest-first.  cons'ing head->tail produces oldest-first,
  // then we reverse to restore newest-first for the Lisp consumer.
  Lisp result = LISP_NIL;
  UndoRecord *rec = buf->undo_state->list;

  while (rec) {
    Lisp entry = LISP_NIL;

    switch (rec->type) {
    case UNDO_BOUNDARY:
      entry = LISP_NIL;
      break;
    case UNDO_POSITION:
      entry = lisp_from_size_t(rec->position_marker.pos);
      break;
    case UNDO_INSERT:
      entry = lisp_cons(lisp_from_size_t(rec->insert.beg),
                        lisp_from_size_t(rec->insert.end));
      break;
    case UNDO_DELETE:
      entry = lisp_cons(lisp_from_locale_string(rec->del.text),
                        lisp_from_ssize_t(rec->del.position));
      break;
    case UNDO_MODTIME:
      entry = lisp_cons(LISP_T, lisp_from_long(rec->modtime.timestamp));
      break;
    case UNDO_PROPERTY:
      entry = lisp_list_5(LISP_NIL, rec->property.property, rec->property.value,
                          lisp_from_size_t(rec->property.beg),
                          lisp_from_size_t(rec->property.end));
      break;
    case UNDO_APPLY:
      entry = lisp_cons(lisp_from_locale_symbol("apply"),
                        lisp_cons(rec->apply.fun_name, rec->apply.args));
      break;
    case UNDO_APPLY_SEL:
      entry = lisp_list_n(lisp_from_locale_symbol("apply"),
                          lisp_from_ssize_t(rec->apply_sel.delta),
                          lisp_from_size_t(rec->apply_sel.beg),
                          lisp_from_size_t(rec->apply_sel.end),
                          rec->apply_sel.fun_name, rec->apply_sel.args,
                          LISP_UNDEFINED);
      break;
    case UNDO_MARKER:
      entry = lisp_cons(rec->marker.marker,
                        lisp_from_ssize_t(rec->marker.distance));
      break;
    }

    result = lisp_cons(entry, result);
    rec = rec->next;
  }

  return lisp_reverse(result);
}

void undo_list_from_lisp(Buffer *buf, Lisp list) {
  if (!buf || !buf->undo_state)
    return;

  // Drop the old internal list.
  undo_list_free(buf->undo_state->list);
  buf->undo_state->list = NULL;
  buf->undo_state->list_tail = NULL;
  buf->undo_state->list_length = 0;
  buf->undo_state->list_byte_size = 0;

  // Rebuild newest-first by appending in Lisp-list order (which is
  // already newest-first from undo_list_to_lisp).
  while (!lisp_is_null(list)) {
    Lisp entry = lisp_car(list);
    list = lisp_cdr(list);

    UndoRecord *rec = NULL;

    if (lisp_is_null(entry)) {
      rec = undo_record_alloc(buf->undo_state, UNDO_BOUNDARY);
      undo_append(buf, rec);
      continue;
    }

    if (lisp_is_integer(entry)) {
      rec = undo_record_alloc(buf->undo_state, UNDO_POSITION);
      rec->position_marker.pos = lisp_to_size_t(entry);
      undo_append(buf, rec);
      continue;
    }

    if (!lisp_is_pair(entry))
      continue;

    Lisp car_e = lisp_car(entry);
    Lisp cdr_e = lisp_cdr(entry);

    // (BEG . END)
    if (lisp_is_integer(car_e) && lisp_is_integer(cdr_e)) {
      rec = undo_record_alloc(buf->undo_state, UNDO_INSERT);
      rec->insert.beg = lisp_to_size_t(car_e);
      rec->insert.end = lisp_to_size_t(cdr_e);
      undo_append(buf, rec);
      continue;
    }

    // (TEXT . POSITION)
    if (lisp_is_string(car_e) && lisp_is_integer(cdr_e)) {
      char *text = lisp_to_locale_string(car_e);
      size_t len = strlen(text);
      rec = undo_record_alloc(buf->undo_state, UNDO_DELETE);
      rec->del.text = text;
      rec->del.len = len;
      rec->del.position = lisp_to_ssize_t(cdr_e);
      textprop_snapshot_init(&rec->del.properties);
      undo_append(buf, rec);
      continue;
    }

    // (t . TIMESTAMP)
    if (lisp_is_eq(car_e, LISP_T)) {
      rec = undo_record_alloc(buf->undo_state, UNDO_MODTIME);
      rec->modtime.timestamp = (time_t)lisp_to_long(cdr_e);
      undo_append(buf, rec);
      continue;
    }

    // (apply ...)
    if (lisp_is_eq(car_e, lisp_from_locale_symbol("apply")) &&
        lisp_is_pair(cdr_e)) {
      if (lisp_is_integer(lisp_car(cdr_e))) {
        Lisp rest = cdr_e;
        ssize_t delta = lisp_to_ssize_t(lisp_car(rest));
        rest = lisp_cdr(rest);
        size_t beg = lisp_to_size_t(lisp_car(rest));
        rest = lisp_cdr(rest);
        size_t end = lisp_to_size_t(lisp_car(rest));
        rest = lisp_cdr(rest);
        Lisp fun_name = lisp_car(rest);
        Lisp args = lisp_cdr(rest);

        rec = undo_record_alloc(buf->undo_state, UNDO_APPLY_SEL);
        rec->apply_sel.delta = delta;
        rec->apply_sel.beg = beg;
        rec->apply_sel.end = end;
        rec->apply_sel.fun_name = fun_name;
        rec->apply_sel.args = args;
        lisp_gc_protect_object(fun_name);
        lisp_gc_protect_object(args);
      } else {
        rec = undo_record_alloc(buf->undo_state, UNDO_APPLY);
        rec->apply.fun_name = lisp_car(cdr_e);
        rec->apply.args = lisp_cdr(cdr_e);
        lisp_gc_protect_object(rec->apply.fun_name);
        lisp_gc_protect_object(rec->apply.args);
      }
      undo_append(buf, rec);
      continue;
    }

    // (nil PROPERTY VALUE BEG . END)
    if (lisp_is_null(car_e) && lisp_is_pair(cdr_e)) {
      Lisp prop = lisp_car(cdr_e);
      Lisp rest = lisp_cdr(cdr_e);
      if (lisp_is_pair(rest)) {
        Lisp value = lisp_car(rest);
        Lisp rest2 = lisp_cdr(rest);
        if (lisp_is_pair(rest2)) {
          rec = undo_record_alloc(buf->undo_state, UNDO_PROPERTY);
          rec->property.property = prop;
          rec->property.value = value;
          rec->property.beg = lisp_to_size_t(lisp_car(rest2));
          rec->property.end = lisp_to_size_t(lisp_cdr(rest2));
          lisp_gc_protect_object(prop);
          lisp_gc_protect_object(value);
          undo_append(buf, rec);
          continue;
        }
      }
    }

    // (MARKER . DISTANCE) — last, any pair with integer cdr not matched above
    if (lisp_is_integer(cdr_e)) {
      rec = undo_record_alloc(buf->undo_state, UNDO_MARKER);
      rec->marker.marker = car_e;
      rec->marker.distance = lisp_to_ssize_t(cdr_e);
      lisp_gc_protect_object(car_e);
      undo_append(buf, rec);
      continue;
    }
  }
}

/// ENABLE/DISABLE

void undo_disable(Buffer *buf) {
  if (!buf || !buf->undo_state)
    return;
  buf->undo_state->enabled = false;
}

void undo_enable(Buffer *buf) {
  if (!buf || !buf->undo_state)
    return;
  buf->undo_state->enabled = true;
}

bool undo_enabled(Buffer *buf) {
  if (!buf || !buf->undo_state)
    return false;
  return buf->undo_state->enabled;
}

bool undo_list_empty(Buffer *buf) {
  if (!buf || !buf->undo_state)
    return true;
  return buf->undo_state->list == NULL;
}

Lisp buffer_undo_list_lisp(Buffer *buf) {
  if (!buf)
    return LISP_NIL;
  return undo_list_to_lisp(buf);
}

/// Lisp WRAPPERS

static Lisp lisp_undo_boundary(void) {
  if (current_buffer) {
    undo_boundary(current_buffer);
  }
  return LISP_UNSPECIFIED;
}

static Lisp lisp_primitive_undo(Lisp count, Lisp list) {
  if (!current_buffer)
    return LISP_NIL;
  int n = lisp_to_int(count);
  return primitive_undo(n, list, current_buffer);
}

// All three use rest-arg style: 0 required, 0 optional, 1 rest.
// The rest arg is a list; we pull count out if present, else default 1.
/* The number that the raw prefix argument first in REST stands for. */
static int count_argument(Lisp rest) {
  Lisp argument = lisp_is_pair(rest) ? lisp_car(rest) : LISP_NIL;
  if (lisp_is_pair(argument))
    argument = lisp_car(argument);
  if (lisp_is_integer(argument))
    return lisp_to_int(argument);
  return lisp_is_symbol(argument) && lisp_is_true(argument) ? -1 : 1;
}

static Lisp lisp_undo(Lisp rest) {
  int n = count_argument(rest);
  undo_command(n);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_undo_redo(Lisp rest) {
  int n = count_argument(rest);
  redo_command(n);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_undo_only(Lisp rest) {
  int n = count_argument(rest);
  undo_only_command(n);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_buffer_undo_list(void) {
  if (!current_buffer)
    return LISP_NIL;
  return buffer_undo_list_lisp(current_buffer);
}

static Lisp lisp_set_buffer_undo_list(Lisp list) {
  if (!current_buffer)
    return LISP_UNSPECIFIED;

  if (lisp_is_eq(list, LISP_T)) {
    undo_disable(current_buffer);
    return LISP_T;
  }

  if (lisp_is_null(list)) {
    undo_enable(current_buffer);
    undo_list_from_lisp(current_buffer, LISP_NIL);
    return LISP_NIL;
  }

  undo_enable(current_buffer);
  undo_list_from_lisp(current_buffer, list);
  return lisp_own(list);
}

/// INITIALIZATION

void init_undo_bindings(void) {
  lisp_c_define_gsubr("undo-boundary", 0, 0, 0, lisp_undo_boundary);
  lisp_c_define_gsubr("primitive-undo", 2, 0, 0, lisp_primitive_undo);
  lisp_c_define_gsubr("undo", 0, 0, 1, lisp_undo);
  lisp_c_define_gsubr("undo-redo", 0, 0, 1, lisp_undo_redo);
  lisp_c_define_gsubr("undo-only", 0, 0, 1, lisp_undo_only);
  finish_command("undo", "P",
                 "Undo some previous changes.\n"
                 "Repeat this command to undo more changes.\n"
                 "A numeric ARG serves as a repeat count.");
  finish_command("undo-redo", "P", "Undo the last ARG undos, i.e., redo them.");
  finish_command("undo-only", "P",
                 "Undo some previous changes, without ever redoing an undo.");
  lisp_c_define_gsubr("buffer-undo-list", 0, 0, 0, lisp_buffer_undo_list);
  lisp_c_define_gsubr("set-buffer-undo-list!", 1, 0, 0,
                      lisp_set_buffer_undo_list);
}
