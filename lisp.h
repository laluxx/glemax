#pragma once

#include <libguile.h>
#include "wm.h"

/* The ubiquitous max and min macros.  */
#undef min
#undef max
#define max(a, b) ((a) > (b) ? (a) : (b))
#define min(a, b) ((a) < (b) ? (a) : (b))

SCM error_handler(void *data, SCM key, SCM args);
SCM eval_string_body(void *data);


SCM get_or_make_buffer_object(Buffer *buf);


int clip_to_bounds(int lower, int num, int upper);

void lisp_init();

// Interpret every file in ./etc/themes (deftheme registrations).  Idempotent
// and lazy: runs on the first load-theme call, not at startup.
void preload_themes(void);
extern bool glemax_themes_preloaded;

void lisp_cleanup();
void lisp_interrupt();

void eval_last_sexp();
void eval_region();
void eval_buffer();

// Evaluate a command-line expression and print its value (--eval support).
void scm_eval_and_print(const char *expr);


const char* scm_proc_name(SCM proc);
bool is_scm_proc(SCM proc, const char *name);


bool scm_get_bool(const char *name, bool default_value);
size_t scm_get_size_t(const char *name, size_t default_value);
int scm_get_int(const char *name, int default_value);
float scm_get_float(const char *name, float default_value);
char* scm_get_string(const char *name, const char *default_value);


SCM get_or_make_window_object(Window *win);
SCM scm_setq_impl(SCM symbol, SCM value);

/* Interned symbol, cached in the caller-provided static slot and GC-protected
 * on first use. Replaces the repeated
 *   static SCM s = 0; if (!s) { s = scm_from_utf8_symbol(..); scm_gc_protect_object(s); }
 * pattern at hot call sites. */
SCM scm_cached_symbol(SCM *slot, const char *name);

/// Arg

SCM call_interactively(SCM proc);
void init_interactive_system(void);


/// Faces

SCM get_or_make_face_object(int face_id);


/// Keymap

SCM keymap_to_scm(KeyChordMap *map);
KeyChordMap* scm_to_keymap(SCM obj);
