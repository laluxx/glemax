#include "fontify.h"
#include "hooks.h"
#include "monad_image.h"
#include "buffer_edit.h"
#include "narrow.h"
#include "buffer.h"
#include "faces.h"
#include "frame.h"
#include "lisp.h"
#include "marker.h"
#include "minibuf.h"
#include "rope.h"
#include "textprop.h"
#include "trace.h"
#include "treesit.h"
#include "undo.h"
#include "wm.h"
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

void buffer_fragment_init(BufferFragment *fragment) {
  if (!fragment)
    return;
  fragment->text = NULL;
  fragment->bytes = 0;
  fragment->chars = 0;
  textprop_snapshot_init(&fragment->properties);
}

void buffer_fragment_free(BufferFragment *fragment) {
  if (!fragment)
    return;
  free(fragment->text);
  textprop_snapshot_free(&fragment->properties);
  buffer_fragment_init(fragment);
}

bool buffer_fragment_append(BufferFragment *dst, const BufferFragment *tail) {
  if (!dst || !tail)
    return false;
  if (tail->bytes > SIZE_MAX - dst->bytes ||
      tail->chars > SIZE_MAX - dst->chars)
    return false;

  size_t new_bytes = dst->bytes + tail->bytes;
  char *new_text = NULL;
  if (new_bytes) {
    new_text = malloc(new_bytes + 1);
    if (!new_text)
      return false;
    if (dst->bytes)
      memcpy(new_text, dst->text, dst->bytes);
    if (tail->bytes)
      memcpy(new_text + dst->bytes, tail->text, tail->bytes);
    new_text[new_bytes] = '\0';
  }

  TextPropSnapshot merged;
  textprop_snapshot_init(&merged);
  if (!textprop_snapshot_append(&merged, &dst->properties) ||
      !textprop_snapshot_append(&merged, &tail->properties)) {
    free(new_text);
    textprop_snapshot_free(&merged);
    return false;
  }

  free(dst->text);
  textprop_snapshot_free(&dst->properties);
  dst->text = new_text;
  dst->bytes = new_bytes;
  dst->chars += tail->chars;
  dst->properties = merged;
  return true;
}

bool buffer_fragment_capture(Buffer *buffer, size_t start, size_t count,
                             BufferFragment *fragment) {
  if (!buffer || !fragment)
    return false;
  buffer_fragment_free(fragment);

  size_t text_len = rope_char_length(buffer->rope);
  if (start > text_len)
    return false;
  if (count > text_len - start)
    count = text_len - start;

  size_t byte_start = rope_char_to_byte(buffer->rope, start);
  size_t byte_end = rope_char_to_byte(buffer->rope, start + count);
  size_t bytes = byte_end - byte_start;

  if (bytes) {
    fragment->text = malloc(bytes + 1);
    if (!fragment->text)
      return false;
    size_t copied =
        rope_copy_bytes(buffer->rope, byte_start, bytes, fragment->text, bytes);
    if (copied != bytes) {
      buffer_fragment_free(fragment);
      return false;
    }
    fragment->text[bytes] = '\0';
  }

  fragment->bytes = bytes;
  fragment->chars = count;
  if (!textprop_snapshot_range(buffer, start, start + count,
                               &fragment->properties)) {
    buffer_fragment_free(fragment);
    return false;
  }
  return true;
}

#define FACE_SHADER_EVENT_GLYPH_LIMIT 512
static uint32_t next_face_shader_event_serial = 1;

static size_t utf8_char_count_in(const char *text, size_t bytes) {
  size_t chars = 0;
  for (size_t i = 0; i < bytes;) {
    size_t width = 0;
    (void)utf8_decode(text + i, bytes - i, &width);
    if (!width)
      break;
    i += width;
    chars++;
  }
  return chars;
}

static TSPoint point_after_utf8(TSPoint point, const char *text, size_t bytes) {
  for (size_t i = 0; i < bytes;) {
    size_t width = 0;
    uint32_t cp = utf8_decode(text + i, bytes - i, &width);
    if (!width)
      break;
    i += width;
    if (cp == '\n') {
      point.row++;
      point.column = 0;
    } else {
      point.column += (uint32_t)width;
    }
  }
  return point;
}

static uint32_t next_shader_serial(void) {
  uint32_t serial = next_face_shader_event_serial++;
  if (next_face_shader_event_serial == 0)
    next_face_shader_event_serial = 1;
  return serial ? serial : next_shader_serial();
}

static void record_shader_insert_event(Buffer *buffer, size_t start,
                                       size_t count) {
  FaceShaderEditEvent *event = buffer->shader_insert_event;
  if (event) {
    /* Insert events contain no variable-sized payload.  Keep the event
     * object alive while typing and overwrite its scalar fields instead
     * of malloc/free'ing it for every character. */
    memset(event, 0, sizeof *event);
    buffer_note_shader_insert_event_reuse();
  } else {
    event = calloc(1, sizeof *event);
    if (!event)
      return;
  }
  event->start = start;
  event->count = count;
  event->serial = next_shader_serial();
  event->time = getTime();
  buffer->shader_insert_event = event;
}

static void record_shader_delete_event(Buffer *buffer, size_t start,
                                       size_t count) {
  size_t glyph_count = count < FACE_SHADER_EVENT_GLYPH_LIMIT
                           ? count
                           : FACE_SHADER_EVENT_GLYPH_LIMIT;
  FaceShaderEditEvent *event = buffer->shader_delete_event;
  bool new_event = event == NULL;
  if (new_event)
    event = calloc(1, sizeof *event);
  if (!event)
    return;
  if (glyph_count > event->glyph_capacity) {
    uint32_t *codepoints =
        realloc(event->codepoints, glyph_count * sizeof *event->codepoints);
    if (!codepoints) {
      if (new_event)
        buffer_shader_event_clear(&event);
      return;
    }
    event->codepoints = codepoints;
    int *face_ids =
        realloc(event->face_ids, glyph_count * sizeof *event->face_ids);
    if (!face_ids) {
      event->glyph_count = 0;
      if (new_event)
        buffer_shader_event_clear(&event);
      else
        buffer->shader_delete_event = event;
      return;
    }
    event->face_ids = face_ids;
    event->glyph_capacity = glyph_count;
  }
  if (glyph_count && (!event->codepoints || !event->face_ids)) {
    event->glyph_count = 0;
    if (new_event)
      buffer_shader_event_clear(&event);
    return;
  }
  event->glyph_count = 0;
  event->start = start;
  event->count = count;
  event->glyph_count = glyph_count;
  event->serial = next_shader_serial();
  event->time = getTime();
  Lisp remappings = textprop_face_remapping_value(buffer);
  size_t face_run_end = start;
  int face_id = FACE_DEFAULT;
  rope_iter_t iter = {0};
  rope_iter_init(&iter, buffer->rope, start);
  for (size_t i = 0; i < glyph_count; i++) {
    size_t pos = start + i;
    if (pos >= face_run_end) {
      face_id = textprop_get_face_and_next_change_with_remappings(
          buffer, pos, start + glyph_count, &face_run_end, remappings);
      if (face_run_end <= pos)
        face_run_end = pos + 1;
    }
    if (!rope_iter_next_char(&iter, &event->codepoints[i])) {
      event->glyph_count = i;
      break;
    }
    event->face_ids[i] = face_id;
  }
  rope_iter_destroy(&iter);
  buffer->shader_delete_event = event;
}

static void adjust_position_delete(size_t *position, size_t start, size_t end) {
  if (*position >= end)
    *position -= end - start;
  else if (*position > start)
    *position = start;
}

static void adjust_position_insert(size_t *position, size_t pos, size_t count,
                                   bool insertion_type) {
  if (*position > pos || (*position == pos && insertion_type))
    *position += count;
}

static void adjust_window_points(Buffer *buffer, size_t pos, ptrdiff_t delta) {
  Frame *head = frame_ring_head();
  if (!head || !delta)
    return;
  Frame *frame = head;
  do {
    Window *leaves[MAX_LEAF_WINDOWS];
    int count = collect_leaf_windows(frame->wm.root, leaves, MAX_LEAF_WINDOWS);
    for (int i = 0; i < count; i++) {
      Window *win = leaves[i];
      if (win->buffer != buffer)
        continue;
      if (frame == selected_frame && win == selected_frame->wm.selected &&
          buffer == current_buffer)
        continue;
      if (delta > 0) {
        adjust_position_insert(&win->point, pos, (size_t)delta, false);
      } else {
        adjust_position_delete(&win->point, pos, pos + (size_t)(-delta));
      }
    }
    frame = frame_next(frame);
  } while (frame && frame != head);
}

/* OLD_LENGTH is SIZE_MAX if there is no such argument. */
static void run_change_hook(const char *hook, size_t start, size_t end,
                            size_t old_length) {
  if (glemax_monad_image_binding_is_nil(lisp_monad_image(), hook))
    return;
  Lisp from = lisp_from_size_t(start), to = lisp_from_size_t(end);
  if (old_length == SIZE_MAX) {
    run_hook2(hook, from, to);
  } else {
    Lisp length = lisp_from_size_t(old_length);
    run_hook3(hook, from, to, length);
    lisp_drop(&length);
  }
  lisp_drop(&from);
  lisp_drop(&to);
}

/* Text goes in after a character that is read-only only if it is
 * `rear-nonsticky', and before one unless it is `front-sticky'.  The prompt of
 * the minibuffer has neither: there it may not go before one. */
static bool insertion_is_read_only(Buffer *buffer, size_t pos,
                                   Lisp read_only) {
  static Lisp s_rear, s_front;
  bool after = lisp_is_true(get_text_property(buffer, pos, read_only));
  Window *mini = selected_frame ? selected_frame->wm.minibuffer_window : NULL;
  if (mini && mini->buffer == buffer)
    return after;
  if (pos > 0 &&
      lisp_is_true(get_text_property(buffer, pos - 1, read_only)) &&
      !lisp_is_true(get_text_property(
          buffer, pos - 1, lisp_cached_symbol(&s_rear, "rear-nonsticky"))))
    return true;
  return after && lisp_is_true(get_text_property(
                      buffer, pos, lisp_cached_symbol(&s_front, "front-sticky")));
}

static bool edit_is_read_only(Buffer *buffer, size_t pos, size_t delete_chars,
                              size_t insert_chars) {
  static Lisp s_readonly;
  lisp_cached_symbol(&s_readonly, "read-only");
  bool text =
      (delete_chars && is_range_readonly(buffer, pos, pos + delete_chars)) ||
      (insert_chars && insertion_is_read_only(buffer, pos, s_readonly));
  if ((!buffer->read_only && !text) ||
      lisp_get_bool("inhibit-read-only", false))
    return false;
  if (buffer->read_only)
    message("Buffer is read-only: #<buffer %s>", buffer->name);
  else
    message("Text is read-only");
  return true;
}

void buffer_edit_transaction_begin(Buffer *buffer) {
  if (!buffer)
    return;
  if (buffer->edit_transaction_depth++ == 0)
    buffer->edit_transaction_changed = false;
}

void buffer_edit_transaction_end(Buffer *buffer) {
  if (!buffer || !buffer->edit_transaction_depth)
    return;
  if (--buffer->edit_transaction_depth == 0) {
    if (buffer->edit_transaction_changed && buffer->undo_state)
      buffer->undo_state->boundary_needed = true;
    buffer->edit_transaction_changed = false;
  }
}

bool buffer_edit_replace(Buffer *buffer, size_t pos, size_t delete_chars,
                         const char *insert_text, size_t insert_bytes,
                         unsigned flags,
                         const TextPropSnapshot *restore_properties,
                         size_t *inserted_chars_out) {
  TRACE_SCOPE(TRACE_BUFFER_EDIT);
  if (inserted_chars_out)
    *inserted_chars_out = 0;
  marker_reap_finalized();
  if (!buffer)
    return false;

  size_t text_len;
  size_t insert_chars;
  {
    TRACE_SCOPE(TRACE_EDIT_VALIDATE);
    text_len = rope_char_length(buffer->rope);
    if (pos > text_len)
      return false;
    if (delete_chars > text_len - pos)
      delete_chars = text_len - pos;
    if (buffer_narrowed(buffer) && (flags & BUFFER_EDIT_CHECK_READ_ONLY)) {
      /* Commands change nothing they can't see. */
      size_t stop = pos + delete_chars;
      size_t begin = buffer_begin(buffer), end = buffer_end(buffer);
      pos = pos < begin ? begin : pos > end ? end : pos;
      stop = stop < pos ? pos : stop > end ? end : stop;
      delete_chars = stop - pos;
    }
    if (!insert_text)
      insert_bytes = 0;
    insert_chars =
        insert_bytes ? utf8_char_count_in(insert_text, insert_bytes) : 0;
    if ((flags & BUFFER_EDIT_CHECK_READ_ONLY) &&
        edit_is_read_only(buffer, pos, delete_chars, insert_chars))
      return false;
    if (buffer == current_buffer && (delete_chars || insert_chars))
      run_change_hook("before-change-functions", pos, pos + delete_chars,
                      SIZE_MAX);
    if (buffer_narrowed(buffer))
      narrow_apply_edit(buffer, pos, delete_chars, insert_chars);
  }
  if (!delete_chars && !insert_chars)
    return true;

  size_t delete_end = pos + delete_chars;

  TextPropSnapshot preserved_properties;
  textprop_snapshot_init(&preserved_properties);
  const TextPropSnapshot *properties_to_restore = restore_properties;
  {
    TRACE_SCOPE(TRACE_EDIT_PROPERTIES);
    if ((flags & BUFFER_EDIT_PRESERVE_PROPERTIES) && delete_chars) {
      if (textprop_snapshot_range(buffer, pos, delete_end,
                                  &preserved_properties))
        properties_to_restore = &preserved_properties;
    }
  }

  size_t delete_byte_start;
  size_t delete_byte_end;
  size_t delete_bytes;
  char *deleted_text = NULL;
  bool record_undo_delete = (flags & BUFFER_EDIT_RECORD_UNDO) && delete_chars &&
                            buffer->undo_state && buffer->undo_state->enabled &&
                            !buffer->undo_state->in_progress;
  bool has_treesit = buffer->ts_state && buffer->ts_state->tree;
  delete_byte_start = 0;
  delete_byte_end = 0;
  delete_bytes = 0;
  {
    TRACE_SCOPE(TRACE_EDIT_DELETE_CAPTURE);
    if (delete_chars || has_treesit) {
      TRACE_SCOPE(TRACE_EDIT_DELETE_CONVERT);
      delete_byte_start = rope_char_to_byte(buffer->rope, pos);
      delete_byte_end = delete_chars
                            ? rope_char_to_byte(buffer->rope, delete_end)
                            : delete_byte_start;
    }
    delete_bytes = delete_byte_end - delete_byte_start;
    if (delete_bytes && record_undo_delete) {
      {
        TRACE_SCOPE(TRACE_EDIT_DELETE_ALLOC);
        deleted_text = malloc(delete_bytes + 1);
      }
      if (!deleted_text) {
        textprop_snapshot_free(&preserved_properties);
        return false;
      }
      {
        TRACE_SCOPE(TRACE_EDIT_DELETE_COPY);
        rope_copy_bytes(buffer->rope, delete_byte_start, delete_bytes,
                        deleted_text, delete_bytes);
      }
      deleted_text[delete_bytes] = '\0';
    }
  }

  if (flags & BUFFER_EDIT_RECORD_UNDO) {
    TRACE_SCOPE(TRACE_EDIT_UNDO);
    /* The transaction keeps boundary_needed false until its outermost
     * end.  Outside a transaction this closes the previous command's
     * undo unit before recording the new edit. */
    undo_boundary_if_needed(buffer);
    if (record_undo_delete) {
      ssize_t undo_pos =
          (buffer->pt >= delete_end) ? -(ssize_t)pos : (ssize_t)pos;
      undo_record_delete_owned(buffer, deleted_text, delete_bytes, undo_pos);
      deleted_text = NULL;
    }
    if (insert_chars)
      undo_record_insert(buffer, pos, pos + insert_chars);
  }

  size_t start_byte = 0, old_end_byte = 0;
  TSPoint start_point = {0, 0}, old_end_point = {0, 0}, new_end_point = {0, 0};
  if (has_treesit) {
    TRACE_SCOPE(TRACE_TREESIT_EDIT);
    start_byte = delete_byte_start;
    old_end_byte = delete_byte_end;
    size_t new_end_byte = start_byte + insert_bytes;
    if (!treesit_edit_should_drop_tree(buffer, start_byte, old_end_byte,
                                       new_end_byte)) {
      start_point = treesit_char_to_point(buffer, pos);
      old_end_point = treesit_char_to_point(buffer, delete_end);
      new_end_point = point_after_utf8(
          start_point, insert_text ? insert_text : "", insert_bytes);
    }
  }

  if ((flags & BUFFER_EDIT_VISUAL_EVENT) && delete_chars) {
    TRACE_SCOPE(TRACE_EDIT_DELETE_SHADER_CAPTURE);
    record_shader_delete_event(buffer, pos, delete_chars);
  }

  {
    TRACE_SCOPE(TRACE_EDIT_POSITIONS);
    if (buffer->region.mark >= 0) {
      size_t mark = (size_t)buffer->region.mark;
      if (delete_chars && insert_chars && mark >= delete_end)
        mark = mark - delete_chars + insert_chars;
      else if (delete_chars && insert_chars)
        mark = mark > pos ? pos : mark;
      else if (delete_chars)
        adjust_position_delete(&mark, pos, delete_end);
      else
        adjust_position_insert(&mark, pos, insert_chars, false);
      buffer->region.mark = (ssize_t)mark;
    }
  }
  {
    TRACE_SCOPE(TRACE_EDIT_MARKERS);
    if (delete_chars && insert_chars)
      marker_adjust_replace(buffer, pos, delete_end, insert_chars);
    else if (delete_chars)
      marker_adjust_delete(buffer, pos, delete_end);
    else
      marker_adjust_insert(buffer, pos, insert_chars);
  }

  {
    TRACE_SCOPE(TRACE_EDIT_ROPE);
    if (delete_chars) {
      TRACE_SCOPE(TRACE_EDIT_ROPE_DELETE);
      buffer->rope = rope_delete_chars_by_bytes(buffer->rope, delete_byte_start,
                                                delete_bytes, delete_chars);
    }
    if (insert_chars) {
      TRACE_SCOPE(TRACE_EDIT_ROPE_INSERT);
      buffer->rope =
          rope_insert_chars(buffer->rope, pos, insert_text, insert_bytes);
    }
  }

  {
    TRACE_SCOPE(TRACE_EDIT_PROPERTIES);
    if (delete_chars)
      textprop_adjust_delete(buffer, pos, delete_end);
    if (insert_chars)
      textprop_adjust_insert(buffer, pos, insert_chars);
    if (buffer->overlays.count) {
      overlays_adjust_delete(buffer, pos, delete_end);
      overlays_adjust_insert(buffer, pos, insert_chars);
    }
    if (properties_to_restore && insert_chars)
      textprop_snapshot_restore(buffer, pos, properties_to_restore);
  }

  if (has_treesit) {
    treesit_rebase_point_cache(buffer, pos + insert_chars, new_end_point);
    treesit_update_tree(buffer, start_byte, old_end_byte,
                        start_byte + insert_bytes, start_point, old_end_point,
                        new_end_point);
  }

  {
    TRACE_SCOPE(TRACE_EDIT_POSITIONS);
    if (delete_chars)
      adjust_window_points(buffer, pos, -(ptrdiff_t)delete_chars);
    if (insert_chars)
      adjust_window_points(buffer, pos, (ptrdiff_t)insert_chars);

    if (buffer != current_buffer) {
      if (delete_chars)
        adjust_position_delete(&buffer->pt, pos, delete_end);
      if (insert_chars)
        adjust_position_insert(&buffer->pt, pos, insert_chars, false);
    }
  }

  if ((flags & BUFFER_EDIT_VISUAL_EVENT) && insert_chars)
    record_shader_insert_event(buffer, pos, insert_chars);

  buffer->edit_serial++; // What the caches below are for
  {
    TRACE_SCOPE(TRACE_EDIT_CACHE);
    newline_cache_apply_edit(buffer, pos, delete_chars, insert_text,
                             insert_bytes, insert_chars);
    wrap_cache_apply_edit(buffer, pos, delete_chars, insert_chars);
    fontify_note_edit(buffer, pos, delete_chars, insert_chars);
  }
  {
    TRACE_SCOPE(TRACE_EDIT_STATE);
    buffer->last_edit_pos = pos;
    buffer->last_edit_insert_chars = insert_chars;
    buffer->last_edit_delete_chars = delete_chars;
    buffer->modified = true;
    if (buffer->undo_state && (flags & BUFFER_EDIT_RECORD_UNDO)) {
      if (buffer->edit_transaction_depth)
        buffer->edit_transaction_changed = true;
      else
        buffer->undo_state->boundary_needed = true;
    }
  }
  {
    TRACE_SCOPE(TRACE_EDIT_CURSOR_BLINK);
    reset_cursor_blink(buffer);
  }

  if (buffer == current_buffer) {
    TRACE_SCOPE(TRACE_EDIT_HOOK);
    run_change_hook("after-change-functions", pos, pos + insert_chars,
                    delete_chars);
  }

  textprop_snapshot_free(&preserved_properties);
  free(deleted_text);
  if (inserted_chars_out)
    *inserted_chars_out = insert_chars;
  return true;
}

bool buffer_edit_insert(Buffer *buffer, size_t pos, const char *text,
                        size_t bytes, unsigned flags,
                        size_t *inserted_chars_out) {
  return buffer_edit_replace(buffer, pos, 0, text, bytes, flags, NULL,
                             inserted_chars_out);
}

bool buffer_edit_delete(Buffer *buffer, size_t pos, size_t count,
                        unsigned flags) {
  return buffer_edit_replace(buffer, pos, count, NULL, 0, flags, NULL, NULL);
}

bool buffer_edit_replace_fragment(Buffer *buffer, size_t pos,
                                  size_t delete_chars,
                                  const BufferFragment *fragment,
                                  unsigned flags) {
  if (!fragment)
    return false;
  size_t inserted = 0;
  bool ok = buffer_edit_replace(buffer, pos, delete_chars, fragment->text,
                                fragment->bytes, flags, &fragment->properties,
                                &inserted);
  return ok && inserted == fragment->chars;
}

bool buffer_edit_insert_fragment(Buffer *buffer, size_t pos,
                                 const BufferFragment *fragment,
                                 unsigned flags) {
  return buffer_edit_replace_fragment(buffer, pos, 0, fragment, flags);
}
