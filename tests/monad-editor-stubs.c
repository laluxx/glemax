#include "buffer.h"
#include "condition.h"
#include "elisp.h"
#include "elisp_cache.h"
#include "lisp_internal.h"
#include "string_props.h"
#include "tables.h"
#include "textprop.h"
#include <string.h>

const char *test_last_runtime_callback_error;

void lisp_report_runtime_callback_error(const char *callback_name,
                                       const char *message) {
    (void)callback_name;
    test_last_runtime_callback_error = message;
}

void lisp_hot_scalar_update(const char *name, Lisp value) {
    (void)name;
    (void)value;
}

/* The focused Monad editor test does not construct the graphical keymap or
 * run the full binding bootstrap. Keep those production-only seams explicit
 * instead of dragging the entire editor into the small test link. */
void lisp_init_bindings(void) {}

bool lisp_keymap_bind_monad_value(const char *notation, monad_value_t *proc) {
    (void)notation;
    (void)proc;
    return false;
}

Lisp lisp_custom_theme_set_faces_values(size_t argc, const Lisp *argv) {
    (void)argc;
    (void)argv;
    return lisp_own(LISP_NIL);
}

void message_with_text_property(const char *text, Lisp prop, Lisp value) {
    (void)text;
    (void)prop;
    (void)value;
}

/* There are no buffers and no control structures here. */
void buffer_locals_enter(void) {}
void buffer_locals_refresh(void) {}
void buffer_locals_unload(void) {}

ImagePrimitive condition_primitive(const char *name) {
    (void)name;
    return NULL;
}

char *condition_take_host_error(void) { return lisp_take_error(); }

bool is_host_variable(const char *name) {
    (void)name;
    return false;
}

void host_variables_collect(void) {}
void lisp_forget_hot_scalars(void) {}
void condition_signal_message(const char *message) {
    lisp_throw_with_message("error", lisp_own(LISP_NIL), strdup(message));
}

/* No Emacs Lisp files, vectors or strings with properties here. */
bool path_is_elisp(const char *path) {
  (void)path;
  return false;
}
char *elisp_expand_recording(const char *source, char **error, char **ran) {
  (void)source;
  *error = strdup("Emacs Lisp is not available");
  *ran = NULL;
  return NULL;
}
void elisp_run_again(const char *ran) { (void)ran; }
void elisp_cache_open(const char *path, const char *host) {
  (void)path, (void)host;
}
bool elisp_cache_write(const char *path, const char *host) {
  (void)path, (void)host;
  return true;
}
void elisp_cache_add(const char *name, const char *source, const char *plain,
                     const char *ran) {
  (void)name, (void)source, (void)plain, (void)ran;
}
const char *elisp_cache_find(const char *name, const char *source,
                             const char **ran) {
  (void)name, (void)source, (void)ran;
  return NULL;
}
bool string_props_any(Lisp string) {
  (void)string;
  return false;
}
Buffer *string_props_open(Lisp string, bool create) {
  (void)string, (void)create;
  return NULL;
}
void string_props_close(void) {}
void string_props_copy(Lisp from, size_t start, size_t end, Lisp to,
                       size_t at) {
  (void)from, (void)start, (void)end, (void)to, (void)at;
}
void string_props_share(const char *from, const char *to) {
  (void)from, (void)to;
}
Lisp textprop_list_at(Buffer *buffer, size_t position) {
  (void)buffer, (void)position;
  return lisp_own(LISP_NIL);
}
size_t textprop_next_change(Buffer *buffer, size_t position) {
  (void)buffer;
  return position + 1;
}
Lisp vector_create(size_t count, Lisp const *items) {
  (void)count, (void)items;
  return lisp_own(LISP_NIL);
}
bool vector_equal(Lisp a, Lisp b) { return a == b; }
struct Marker *marker_of(Lisp object) { (void)object; return NULL; }
