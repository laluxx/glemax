#include "host_vars.h"
#include "buffer.h"
#include "marks.h"
#include "monad_image.h"
#include "undo.h"
#include <stdlib.h>
#include <string.h>

static Lisp get_read_only(const Buffer *buffer) {
  return lisp_bool(buffer->read_only);
}
static void set_read_only(Buffer *buffer, Lisp value) {
  buffer->read_only = lisp_is_true(value);
}

static Lisp get_file_name(const Buffer *buffer) {
  return buffer->filename ? lisp_string(buffer->filename)
                          : lisp_own(LISP_NIL);
}
static void set_file_name(Buffer *buffer, Lisp value) {
  const char *name = lisp_is_string(value) ? lisp_c_string(value) : NULL;
  if (name && buffer->filename && strcmp(name, buffer->filename) == 0)
    return;
  char *copy = name ? strdup(name) : NULL;
  free(buffer->filename);
  buffer->filename = copy;
  buffer->file_time = (struct timespec){0};
}

static Lisp get_mark_active(const Buffer *buffer) {
  return lisp_bool(buffer->region.active);
}
static void set_mark_active(Buffer *buffer, Lisp value) {
  buffer->region.active = lisp_is_true(value);
}

static Lisp get_undo_list(const Buffer *buffer) {
  return undo_list_value(buffer);
}

static struct HostVariable {
  const char *name;
  Lisp (*get)(const Buffer *buffer);
  void (*set)(Buffer *buffer, Lisp value);
  const void *const *cell; /* NULL while the image has no such variable */
  const void *seen;        /* What was in the cell when it was last right */
} variables[] = {
    {"buffer-read-only", get_read_only, set_read_only, NULL, NULL},
    {"buffer-file-name", get_file_name, set_file_name, NULL, NULL},
    {"buffer-undo-list", get_undo_list, undo_list_set, NULL, NULL},
    {"mark-active", get_mark_active, set_mark_active, NULL, NULL},
};
enum { COUNT = sizeof(variables) / sizeof(*variables) };

/* What the cells show. */
static struct Shown {
  Buffer *buffer;
  bool valid, read_only, mark_active;
  uint64_t undo;
  char *file_name;
} shown;

static struct HostVariable *find(const char *name) {
  for (int i = 0; i < COUNT; i++)
    if (strcmp(variables[i].name, name) == 0)
      return &variables[i];
  return NULL;
}

bool is_host_variable(const char *name) { return find(name); }

static bool find_cells(void) {
  GlemaxMonadImage *image = lisp_monad_image();
  if (!glemax_monad_image_is_started(image))
    return false;
  if (variables[COUNT - 1].cell)
    return true;
  for (int i = 0; i < COUNT; i++)
    variables[i].cell = glemax_monad_image_cell(image, variables[i].name);
  return variables[COUNT - 1].cell;
}

static bool up_to_date(const Buffer *buffer) {
  return shown.valid && shown.buffer == buffer &&
         shown.read_only == buffer->read_only &&
         shown.mark_active == buffer->region.active &&
         shown.undo == buffer->undo_state->serial &&
         (shown.file_name == buffer->filename ||
          (shown.file_name && buffer->filename &&
           strcmp(shown.file_name, buffer->filename) == 0));
}

void host_variables_publish(void) {
  Buffer *buffer = current_buffer;
  if (!buffer || !find_cells() || up_to_date(buffer))
    return;
  bool undo_shown = shown.valid && shown.buffer == buffer &&
                    shown.undo == buffer->undo_state->serial;
  for (int i = 0; i < COUNT; i++) {
    struct HostVariable *variable = &variables[i];
    if (!variable->cell)
      continue;
    if (variable->get == get_undo_list) {
      if (!undo_shown)
        undo_list_publish(buffer);
    } else {
      Lisp value = variable->get(buffer);
      glemax_monad_image_cell_set(lisp_monad_image(), variable->name, value);
      lisp_drop(&value);
    }
    variable->seen = *variable->cell;
  }
  free(shown.file_name);
  shown = (struct Shown){.buffer = buffer,
                         .valid = true,
                         .read_only = buffer->read_only,
                         .mark_active = buffer->region.active,
                         .undo = buffer->undo_state->serial,
                         .file_name = buffer->filename
                                          ? strdup(buffer->filename)
                                          : NULL};
}

static bool is_live(const Buffer *wanted) {
  Buffer *buffer = all_buffers;
  do {
    if (buffer == wanted)
      return true;
    buffer = buffer ? buffer->next : NULL;
  } while (buffer && buffer != all_buffers);
  return false;
}

void host_variables_collect(void) {
  if (!shown.valid)
    return;
  for (int i = 0; i < COUNT; i++) {
    struct HostVariable *variable = &variables[i];
    if (!variable->cell || *variable->cell == variable->seen)
      continue;
    variable->seen = *variable->cell;
    Lisp value = glemax_monad_image_cell_value(lisp_monad_image(),
                                               variable->name);
    if (is_live(shown.buffer))
      variable->set(shown.buffer, value);
    lisp_drop(&value);
    shown.valid = false; /* The others may have changed in C since */
  }
}

Lisp host_variable_value(const char *name, const Buffer *buffer) {
  const struct HostVariable *variable = find(name);
  if (!variable)
    return NULL;
  host_variables_collect();
  return variable->get(buffer);
}

bool host_variable_set(const char *name, Buffer *buffer, Lisp value) {
  struct HostVariable *variable = find(name);
  if (!variable)
    return false;
  host_variables_collect();
  variable->set(buffer, value);
  host_variables_publish();
  return true;
}
