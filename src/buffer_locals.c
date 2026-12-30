#include "host_vars.h"
#include "interpret.h"
#include "buffer.h"
#include "lisp_internal.h"
#include "monad_image.h"

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* Lisp code reads and writes a variable through one cell, whichever buffer is
 * current.  As in Emacs, the cell of a buffer-local variable therefore holds
 * the value of the buffer Lisp last ran in, CELLS_BUFFER, and is exchanged
 * when Lisp is about to run in another.  The values of all other buffers are
 * in their `local_var_alist'. */
/* What the cell held after VALUE was assigned to it for BUFFER.  Assigning
 * copies the value for good, so that is done once. */
typedef struct CellImage {
  const Buffer *buffer; // NULL for the default
  Lisp value;
  const void *contents;
  struct CellImage *next;
} CellImage;

typedef struct LocalVariable {
  Lisp symbol;
  char *name;
  bool automatic;    // Setting it makes it local
  bool loaded;       // The cell holds a buffer's own value
  Lisp default_value;
  const void *seen; // The contents of the cell when last examined
  CellImage *images;
  struct LocalVariable *next;
} LocalVariable;

static LocalVariable *local_variables;
static Buffer *cells_buffer;
static bool exchanging;

/* Defaults of variables that have no cell. */
static Lisp buffer_local_defaults = NULL;

void init_buffer_locals(void) {
  if (lisp_is_false(buffer_local_defaults)) {
    buffer_local_defaults = LISP_NIL;
    lisp_gc_protect_object(buffer_local_defaults);
  }
}

static void alist_set(Lisp *alist_ptr, Lisp symbol, Lisp value) {
  /* Monad cons cells are persistent/immutable.  The old Scheme adapter
   * updated an alist pair in place through set-cdr!, which silently did
   * nothing on the live-image object space.  Rebuild the shallow alist and
   * replace the protected root instead. */
  Lisp old = *alist_ptr;
  Lisp rebuilt = lisp_own(LISP_NIL);
  bool replaced = false;
  for (Lisp cursor = lisp_own(old); lisp_is_cons(cursor);) {
    Lisp pair = lisp_car(cursor);
    Lisp next = lisp_cdr(cursor);
    if (lisp_is_cons(pair)) {
      Lisp key = lisp_car(pair);
      Lisp old_value = lisp_cdr(pair);
      Lisp chosen = lisp_eq(symbol, key) ? value : old_value;
      Lisp cell = lisp_acons(key, chosen, rebuilt);
      lisp_drop(&rebuilt);
      rebuilt = cell;
      replaced = replaced || lisp_eq(symbol, key);
      lisp_drop(&key);
      lisp_drop(&old_value);
    }
    lisp_drop(&pair);
    lisp_drop(&cursor);
    cursor = next;
  }
  if (!replaced) {
    Lisp cell = lisp_acons(symbol, value, rebuilt);
    lisp_drop(&rebuilt);
    rebuilt = cell;
  }
  Lisp result = lisp_reverse(rebuilt);
  lisp_drop(&rebuilt);
  lisp_gc_unprotect_object(old);
  *alist_ptr = result;
  lisp_gc_protect_object(result);
}

static LocalVariable *local_variable(Lisp symbol) {
  if (!lisp_is_symbol(symbol))
    return NULL;
  const char *name = lisp_symbol_name(symbol);
  for (LocalVariable *variable = local_variables; variable;
       variable = variable->next)
    if (strcmp(variable->name, name) == 0)
      return variable;
  return NULL;
}

/// Cells

/* A variable that interpreted code has defined has its value in the host, which
 * cannot tell whether it was assigned: it always looks new. */

static const void *cell_contents(const LocalVariable *variable) {
  if (interpreted_variable(variable->name)) {
    static uintptr_t count;
    return (const void *)++count;
  }
  return glemax_monad_image_binding_identity(lisp_monad_image(),
                                             variable->name);
}

static bool cell_read(const LocalVariable *variable, Lisp *value) {
  if (interpreted_variable(variable->name)) {
    *value = lisp_lookup(variable->name, NULL);
    return true;
  }
  return glemax_monad_image_binding_value(lisp_monad_image(), variable->name,
                                          value);
}

static void cell_write(LocalVariable *variable, const Buffer *buffer,
                       Lisp value) {
  if (interpreted_variable(variable->name)) {
    lisp_c_define(variable->name, lisp_own(value));
    variable->seen = cell_contents(variable);
    return;
  }
  CellImage *image = variable->images;
  while (image && image->buffer != buffer)
    image = image->next;
  if (image && image->value == value &&
      glemax_monad_image_binding_restore(lisp_monad_image(), variable->name,
                                         image->contents)) {
    variable->seen = image->contents;
    return;
  }
  glemax_monad_image_binding_set(lisp_monad_image(), variable->name, value);
  variable->seen = cell_contents(variable);
  if (!image) {
    image = calloc(1, sizeof(*image));
    if (!image)
      abort();
    image->buffer = buffer;
    image->next = variable->images;
    variable->images = image;
  }
  Lisp previous = image->value;
  image->value = lisp_own(value);
  image->contents = variable->seen;
  if (previous)
    lisp_drop(&previous);
}

static void forget_cell_image(LocalVariable *variable, const Buffer *buffer) {
  for (CellImage **at = &variable->images; *at; at = &(*at)->next)
    if ((*at)->buffer == buffer) {
      CellImage *image = *at;
      *at = image->next;
      lisp_drop(&image->value);
      free(image);
      return;
    }
}

/* Set *VALUE, borrowed, to what BUFFER has of its own. */
static bool own_value(const LocalVariable *variable, const Buffer *buffer,
                      Lisp *value) {
  for (Lisp at = buffer->local_var_alist; lisp_is_cons(at);
       at = lisp_cdr_borrowed(at)) {
    Lisp pair = lisp_car_borrowed(at);
    if (lisp_is_cons(pair) &&
        strcmp(lisp_symbol_name(lisp_car_borrowed(pair)), variable->name) ==
            0) {
      *value = lisp_cdr_borrowed(pair);
      return true;
    }
  }
  return false;
}

static void set_variable_default(LocalVariable *variable, Lisp value) {
  Lisp previous = variable->default_value;
  variable->default_value = lisp_own(value);
  if (previous)
    lisp_drop(&previous);
}

static void load_variable(LocalVariable *variable);

/* Account for what Lisp has assigned to the cell since it was last seen. */
static void flush_variable(LocalVariable *variable) {
  const void *contents = cell_contents(variable);
  if (!contents || contents == variable->seen)
    return;
  Lisp value;
  if (!cell_read(variable, &value))
    return;
  Lisp own;
  bool local =
      cells_buffer && variable->loaded && own_value(variable, cells_buffer, &own);
  Lisp expected = local ? own : variable->default_value;
  /* Collection moves values, so different contents may be the same value. */
  if (!expected || !lisp_equal(value, expected)) {
    if (local || (variable->automatic && cells_buffer && expected)) {
      alist_set(&cells_buffer->local_var_alist, variable->symbol, value);
      variable->loaded = true;
    } else {
      set_variable_default(variable, value);
    }
  }
  bool new_cell = !variable->seen;
  variable->seen = contents;
  lisp_drop(&value);
  if (new_cell)
    load_variable(variable); // CELLS_BUFFER may have had a value already
}

/* Give the cell the value VARIABLE has in CELLS_BUFFER. */
static void load_variable(LocalVariable *variable) {
  if (!variable->seen)
    return;
  Lisp value;
  if (cells_buffer && own_value(variable, cells_buffer, &value)) {
    variable->loaded = true;
    cell_write(variable, cells_buffer, value);
  } else if (variable->loaded) {
    variable->loaded = false;
    if (variable->default_value)
      cell_write(variable, NULL, variable->default_value);
  }
}

static void exchange_cells(Buffer *buffer) {
  exchanging = true;
  for (LocalVariable *variable = local_variables; variable;
       variable = variable->next)
    flush_variable(variable);
  cells_buffer = buffer;
  for (LocalVariable *variable = local_variables; variable;
       variable = variable->next)
    load_variable(variable);
  exchanging = false;
}

void buffer_locals_enter(void) {
  if (exchanging)
    return;
  if (cells_buffer != current_buffer && current_buffer)
    exchange_cells(current_buffer);
  host_variables_publish();
}

void buffer_locals_refresh(void) {
  if (current_buffer && !exchanging)
    exchange_cells(current_buffer);
}

void buffer_locals_unload(void) {
  if (cells_buffer && !exchanging)
    exchange_cells(NULL);
}

void buffer_locals_forget(const Buffer *buffer) {
  if (buffer == cells_buffer)
    buffer_locals_unload();
  for (LocalVariable *variable = local_variables; variable;
       variable = variable->next)
    forget_cell_image(variable, buffer);
}

/* What is recorded of VARIABLE, which may be NULL, is up to date after this. */
static void examine(LocalVariable *variable) {
  if (!variable || exchanging)
    return;
  exchanging = true;
  flush_variable(variable);
  exchanging = false;
}

static LocalVariable *track_variable(Lisp symbol) {
  LocalVariable *variable = local_variable(symbol);
  if (variable)
    return variable;
  variable = calloc(1, sizeof(*variable));
  if (!variable)
    abort();
  variable->name = strdup(lisp_symbol_name(symbol));
  variable->symbol = lisp_from_utf8_symbol(variable->name);
  lisp_gc_protect_object(variable->symbol);
  variable->next = local_variables;
  local_variables = variable;
  examine(variable);
  return variable;
}

/// Automatically local variables

bool is_automatically_buffer_local(Lisp symbol) {
  const LocalVariable *variable = local_variable(symbol);
  return variable && variable->automatic;
}

void mark_automatically_buffer_local(Lisp symbol) {
  track_variable(symbol)->automatic = true;
}

/// Defaults

void set_default(Lisp symbol, Lisp value) {
  const char *name = lisp_is_symbol(symbol) ? lisp_symbol_name(symbol) : NULL;
  LocalVariable *variable = local_variable(symbol);
  examine(variable);
  if (variable && cell_contents(variable)) {
    Lisp own = glemax_monad_image_rehome_value(lisp_monad_image(), value);
    set_variable_default(variable, own ? own : value);
    if (own)
      lisp_drop(&own);
    if (!variable->loaded) {
      lisp_hot_scalar_update(name, value);
      cell_write(variable, NULL, variable->default_value);
    }
    return;
  }
  if (name &&
      (interpreted_variable(name) ||
       glemax_monad_image_binding_is_bound_fast(lisp_monad_image(), name))) {
    lisp_hot_scalar_update(name, value);
    lisp_set_value(symbol, lisp_own(value));
    return;
  }
  init_buffer_locals();
  alist_set(&buffer_local_defaults, symbol, value);
}

Lisp default_value(Lisp symbol) {
  const char *name = lisp_is_symbol(symbol) ? lisp_symbol_name(symbol) : NULL;
  LocalVariable *variable = local_variable(symbol);
  if (variable)
    buffer_locals_enter(); // The cell may still be that of another buffer
  examine(variable);
  if (variable && variable->loaded && variable->default_value)
    return lisp_own(variable->default_value);
  if (name && interpreted_variable(name))
    return lisp_lookup(name, NULL);
  if (name && lisp_monad_image()) {
    Lisp value = NULL;
    if (glemax_monad_image_binding_value(lisp_monad_image(), name, &value))
      return value;
  }
  if (lisp_is_false(buffer_local_defaults)) {
    return LISP_NIL;
  }
  Lisp entry = lisp_assq(symbol, buffer_local_defaults);
  return lisp_is_true(entry) ? lisp_cdr(entry) : LISP_NIL;
}

bool default_variable_p(Lisp symbol) {
  return !lisp_is_false(buffer_local_defaults) &&
         lisp_is_true(lisp_assq(symbol, buffer_local_defaults));
}

Lisp buffer_default_variables(void) {
  if (lisp_is_false(buffer_local_defaults))
    return LISP_NIL;
  Lisp result = LISP_NIL;
  for (Lisp tail = buffer_local_defaults; lisp_is_pair(tail);
       tail = lisp_cdr(tail))
    result = lisp_cons(lisp_caar(tail), result);
  return result;
}

Lisp buffer_local_value(Lisp variable, Buffer *buf) {
  if (!buf)
    return LISP_NIL;

  const char *name =
      lisp_is_symbol(variable) ? lisp_symbol_name(variable) : NULL;
  Lisp field = name ? host_variable_value(name, buf) : NULL;
  if (field)
    return field;
  if (name && strcmp(name, "temporary-goal-column") == 0 &&
      buf->temporary_goal_column_valid)
    return lisp_from_size_t(buf->temporary_goal_column);
  if (name && strcmp(name, "line-move-visual-goal-x") == 0 &&
      buf->line_move_visual_goal_x_host_override)
    return buf->line_move_visual_goal_x_valid
               ? lisp_float(buf->line_move_visual_goal_x)
               : lisp_own(LISP_NIL);

  if (buf == cells_buffer)
    examine(local_variable(variable));
  Lisp entry = lisp_assq(variable, buf->local_var_alist);
  if (lisp_is_true(entry)) {
    return lisp_cdr(entry);
  }

  return default_value(variable);
}

Lisp buffer_set(Lisp symbol, Lisp newval, Buffer *buf) {
  if (!buf)
    return newval;

  const char *name = lisp_is_symbol(symbol) ? lisp_symbol_name(symbol) : NULL;
  if (name && host_variable_set(name, buf, newval))
    return newval;
  /* Values produced by a live Monad image belong to that image's object
   * space.  Buffer-local variables are retained in the editor's C-owned
   * alist, whose cons cells require both key and value to share the C
   * space.  Rehome migrated variables before alist_set; without this,
   * ordinary commands such as dired and isearch fail with the rather
   * opaque "same-space value" error. */
  if (name && lisp_monad_image() &&
      (interpreted_variable(name) ||
       glemax_monad_image_binding_is_bound_fast(lisp_monad_image(), name))) {
    /* `symbol` arrives from the live image along with `newval`.  The
     * local-variable alist is rooted by the editor's object space, so
     * both halves of its key/value pair must be copied into that space.
     * Rehoming only the value left a foreign symbol retained by the
     * alist; subsequent local-variable lookups compared against a dead
     * image object and could crash while reading its name. */
    Lisp rehomed = glemax_monad_image_rehome_value(lisp_monad_image(), newval);
    if (rehomed)
      newval = rehomed;
  }
  if (name && strcmp(name, "temporary-goal-column") == 0 &&
      lisp_is_integer(newval)) {
    buf->temporary_goal_column = lisp_to_size_t(newval);
    buf->temporary_goal_column_valid = true;
  } else if (name && strcmp(name, "temporary-goal-column") == 0) {
    buf->temporary_goal_column_valid = false;
  } else if (name && strcmp(name, "line-move-visual-goal-x") == 0) {
    buf->line_move_visual_goal_x_host_override = true;
    if (lisp_is_number(newval)) {
      buf->line_move_visual_goal_x = lisp_to_double(newval);
      buf->line_move_visual_goal_x_valid = true;
    } else if (lisp_nil_p(newval)) {
      buf->line_move_visual_goal_x_valid = false;
    }
  }

  if (!lisp_is_symbol(symbol)) {
    alist_set(&buf->local_var_alist, symbol, newval);
    return newval;
  }
  LocalVariable *variable = track_variable(symbol);
  examine(variable);
  alist_set(&buf->local_var_alist, symbol, newval);
  if (buf == cells_buffer)
    load_variable(variable);
  return newval;
}

bool local_variable_p(Lisp symbol, Buffer *buf) {
  if (!buf)
    return false;

  if (lisp_is_symbol(symbol) && is_host_variable(lisp_symbol_name(symbol)))
    return true;
  if (buf == cells_buffer)
    examine(local_variable(symbol));
  Lisp entry = lisp_assq(symbol, buf->local_var_alist);
  return lisp_is_true(entry);
}

bool local_variable_if_set_p(Lisp symbol, Buffer *buf) {
  // Check if it's already local OR if it's automatically buffer-local
  return local_variable_p(symbol, buf) || is_automatically_buffer_local(symbol);
}

Lisp kill_local_variable(Lisp symbol, Buffer *buf) {
  if (!buf)
    return symbol;
  if (buf == cells_buffer)
    examine(local_variable(symbol));

  const char *name = lisp_is_symbol(symbol) ? lisp_symbol_name(symbol) : NULL;
  if (name && strcmp(name, "temporary-goal-column") == 0) {
    buf->temporary_goal_column = 0;
    buf->temporary_goal_column_valid = false;
  } else if (name && strcmp(name, "line-move-visual-goal-x") == 0) {
    buf->line_move_visual_goal_x_valid = false;
    buf->line_move_visual_goal_x_host_override = false;
  }

  lisp_gc_unprotect_object(buf->local_var_alist);
  buf->local_var_alist = lisp_assq_remove_x(buf->local_var_alist, symbol);
  lisp_gc_protect_object(buf->local_var_alist);
  LocalVariable *variable = local_variable(symbol);
  if (variable && buf == cells_buffer)
    load_variable(variable);

  return symbol;
}

/* These belong to the buffer rather than to its mode. */
static bool permanent_local_p(const LocalVariable *variable) {
  return strcmp(variable->name, "default-directory") == 0 ||
         strcmp(variable->name, "vc-mode") == 0 ||
         strcmp(variable->name, "truncate-lines") == 0;
}

void kill_all_local_variables(Buffer *buf) {
  if (!buf)
    return;
  if (buf == cells_buffer)
    exchange_cells(buf);

  buf->temporary_goal_column = 0;
  buf->temporary_goal_column_valid = false;
  buf->line_move_visual_goal_x_valid = false;
  buf->line_move_visual_goal_x_host_override = false;

  Lisp kept = LISP_NIL, value;
  for (LocalVariable *variable = local_variables; variable;
       variable = variable->next)
    if (permanent_local_p(variable) && own_value(variable, buf, &value))
      kept = lisp_acons(variable->symbol, value, kept);
  lisp_gc_unprotect_object(buf->local_var_alist);
  buf->local_var_alist = kept;
  lisp_gc_protect_object(buf->local_var_alist);
  if (buf == cells_buffer)
    for (LocalVariable *variable = local_variables; variable;
         variable = variable->next)
      load_variable(variable);
}

Lisp buffer_local_variables(Buffer *buf) {
  if (!buf)
    return LISP_NIL;

  if (buf == cells_buffer)
    exchange_cells(buf);
  // Return a copy of the alist
  return lisp_list_copy(buf->local_var_alist);
}
