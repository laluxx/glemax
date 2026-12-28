#include "buffer.h"
#include "condition.h"
#include "lisp_internal.h"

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
