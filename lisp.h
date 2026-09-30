#pragma once

#include <libguile.h>
#include "wm.h"
#include "frame.h"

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

/* Unwrap a window foreign object, defaulting to the selected window. */
Window *window_arg(const char *subr, int argno, SCM obj);

/* ── Foreign object boilerplate ────────────────────────────────────────────
 *
 * Every C object exposed to Scheme (buffer, window, frame) needs the same
 * five pieces: a type, a pointer-keyed hash cache so the same C pointer
 * always wraps to the same SCM object (this is what makes
 * (eq? (current-buffer) (current-buffer)) => #t), a wrap function, an
 * unwrap function with a type assert, and a predicate.  This macro expands
 * to all of them; call init_<prefix>_type() once from lisp_init().
 *
 *   DEFINE_FOREIGN_OBJECT(buffer, Buffer, get_or_make_buffer_object, NULL)
 *   DEFINE_FOREIGN_OBJECT(window, Window, get_or_make_window_object, NULL)
 */
#define DEFINE_FOREIGN_OBJECT(prefix, ctype, wrapname, finalizer)             \
    static SCM prefix##_type;                                                 \
    static SCM prefix##_object_cache;                                         \
    SCM wrapname(ctype *ptr) {                                                \
        if (!ptr) return SCM_BOOL_F;                                          \
        SCM key = scm_from_uintptr_t((uintptr_t)ptr);                         \
        SCM cached = scm_hashq_ref(prefix##_object_cache, key, SCM_BOOL_F);   \
        if (scm_is_true(cached)) return cached;                               \
        SCM obj = scm_make_foreign_object_1(prefix##_type, ptr);              \
        scm_hashq_set_x(prefix##_object_cache, key, obj);                     \
        return obj;                                                           \
    }                                                                         \
    static ctype *scm_to_##prefix(SCM obj) {                                  \
        scm_assert_foreign_object_type(prefix##_type, obj);                   \
        return scm_foreign_object_ref(obj, 0);                                \
    }                                                                         \
    static SCM prefix##_p(SCM obj) {                                          \
        return scm_from_bool(SCM_IS_A_P(obj, prefix##_type));                 \
    }                                                                         \
    void forget_##prefix##_object(ctype *ptr) {                               \
        if (!ptr) return;                                                     \
        /* Tombstone the cache entry: the C object is gone, and leaving a     \
         * live pointer behind would hand a stale wrapper to the next malloc  \
         * that reuses the address.  #f reads as a cache miss. */             \
        scm_hashq_set_x(prefix##_object_cache,                                \
                        scm_from_uintptr_t((uintptr_t)ptr), SCM_BOOL_F);      \
    }                                                                         \
    void init_##prefix##_type(const char *scm_name) {                         \
        SCM name = scm_from_utf8_symbol(scm_name);                            \
        SCM slots = scm_list_1(scm_from_utf8_symbol("data"));                 \
        prefix##_type = scm_make_foreign_object_type(name, slots, finalizer); \
        prefix##_object_cache = scm_make_hash_table(scm_from_int(16));        \
        scm_gc_protect_object(prefix##_object_cache);                         \
    }

/* Drop the identity-cache entry for a C object being destroyed, so the next
 * malloc that reuses its address cannot be handed the stale wrapper. */
void forget_buffer_object(Buffer *buf);
void forget_window_object(Window *win);
void forget_frame_object(Frame *frame);

/* Run a Scheme hook variable (a list of procedures), e.g. "find-file-hook".
 * Tolerant by design: a missing or unbound hook variable runs nothing —
 * before this, the C hook call sites each had their own guard style, and
 * the scm_c_lookup() variant would throw if a hook had never been created
 * by add-hook. */
void run_scheme_hook(const char *name);

/* Run a hook whose procedures take one argument (e.g. Emacs's
 * after-make-frame-functions receive the frame). */
void run_scheme_hook1(const char *name, SCM arg);

/* Attach an interactive spec and documentation to an already-defined gsubr,
 * making it a first-class command: listed by M-x and honored by
 * call_interactively.  Use this when the procedure's argument shape does not
 * fit DEFINE_SCM_COMMAND's prefix-argument wrapper. */
void finish_command(const char *name, const char *spec, const char *doc);

/* Call a single named procedure (e.g. "timer-event-handler") if it is bound
 * to a procedure; otherwise do nothing. */
void call_scheme_procedure(const char *name);

/* Extract the human-readable message from Guile throw args.  Scheme `error'
 * throws (message . rest); C scm_error throws (subr message fmt-args data).
 * Returns the formatted message, or NULL when the shape is unrecognized.
 * Callers keep their own display policy — the batch error handler and the
 * interactive eval handler differ deliberately. */
char *scm_error_message(SCM args);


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
