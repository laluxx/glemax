/* lisp_internal.h — private substrate shared by the editor host adapters.
 * Not part of the public editor API. */
#ifndef GLEMAX_LISP_INTERNAL_H
#define GLEMAX_LISP_INTERNAL_H

#include "lisp.h"

#include <setjmp.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdio.h>

/* ── Protected regions ─────────────────────────────────────────────────── */

int glemax_profile_depth(void);

typedef struct ProtectedFrame {
    jmp_buf target;
    struct ProtectedFrame *previous;
    int calls; /* What glemax_profile_depth said */
} ProtectedFrame;

extern ProtectedFrame *lisp_protected_top;

/* Details for the innermost failed callable arity check. Interactive error
 * reporting consumes this before presenting its diagnostic buffer. */
void lisp_clear_call_arity_diagnostic(void);
bool lisp_take_call_arity_diagnostic(size_t *actual, size_t *minimum,
                                    size_t *maximum);

/* Run BODY (a statement) inside a protected region.  On a Lisp throw the
 * handler runs with the throw state intact (see lisp_throw_key/lisp_throw_data); the
 * handler must consume or drop lisp_throw_data. */
#define LISP_PROTECT(frame_var, body, handler)                              \
    do {                                                                    \
        ProtectedFrame frame_var;                                           \
        frame_var.previous = lisp_protected_top;                                 \
        frame_var.calls = glemax_profile_depth();                           \
        lisp_protected_top = &frame_var;                                         \
        if (setjmp(frame_var.target)) {                                     \
            lisp_protected_top = frame_var.previous;                             \
            handler;                                                        \
        } else {                                                            \
            body;                                                           \
            lisp_protected_top = frame_var.previous;                             \
        }                                                                   \
    } while (0)

/* ── Throw state (valid inside a protected handler) ────────────────────── */

extern const char *lisp_throw_key;
extern char *lisp_throw_message;   /* preformatted, malloc'd, may be NULL */
extern Lisp lisp_throw_data;       /* owned by the throw state */

/* Consume the current throw: returns a malloc'd message and clears state. */
char *lisp_take_error(void);

/* `lisp_throw_with_message' for an error on its way out. */
void lisp_throw_again(const char *key, Lisp data, char *message);

/* What to call for FUNCTION, a procedure or the name of one; owned. */
Lisp lisp_called_function(const char *caller, Lisp function);

void lisp_format_float(double value, char text[40]);
void init_fns(void);

/* Keymaps */
Lisp keymap_p(Lisp obj);
Lisp lisp_make_sparse_keymap(Lisp prompt);
Lisp lisp_use_local_map(Lisp keymap_lisp);
Lisp lisp_define_key(Lisp keymap_lisp, Lisp key_lisp, Lisp def_lisp);
Lisp lisp_keymap_global_set(Lisp notation_lisp, Lisp action_lisp);

/* ── Growable C vector of owned Lisp references ────────────────────────── */

typedef struct LispVec {
    Lisp *items;
    size_t count;
    size_t capacity;
} LispVec;

void lisp_vec_push(LispVec *vec, Lisp owned_item);
void lisp_vec_free(LispVec *vec);      /* releases every reference */
/* Build a list from the vector (front-to-back order), releasing refs. */
Lisp lisp_vec_to_list(LispVec *vec);
/* Build a list with an extra owned tail as the final cdr. */
Lisp lisp_vec_to_list_tail(LispVec *vec, Lisp tail);

/* ── Printing ──────────────────────────────────────────────────────────── */

typedef struct StrBuf {
    char *data;
    size_t length;
    size_t capacity;
} StrBuf;

void lisp_sb_init(StrBuf *sb);
void lisp_sb_append_n(StrBuf *sb, const char *bytes, size_t n);
void lisp_sb_append(StrBuf *sb, const char *text);
void lisp_sb_printf(StrBuf *sb, const char *fmt, ...);
void lisp_sb_free(StrBuf *sb);
void lisp_write_repr(Lisp v, StrBuf *sb, bool display, int depth);

/* ── Ports ─────────────────────────────────────────────────────────────── */

typedef enum {
    PORT_FILE,          /* FILE* input or output */
    PORT_STRING_IN,
    PORT_STRING_OUT,
} PortKind;

typedef struct LispPort {
    PortKind kind;
    bool input;
    FILE *file;
    bool owns_file;
    bool pipe_process;
    char *buffer;       /* string ports */
    size_t length;
    size_t capacity;
    size_t position;    /* string-input position */
    bool closed;
    struct LispPort *next;
} LispPort;

Lisp lisp_wrap_port(LispPort *port);
LispPort *lisp_port_from_lisp(Lisp v);
void lisp_port_write(LispPort *port, const char *bytes, size_t n);
LispPort *lisp_current_output_port(void);
bool lisp_output_redirected(void); /* to a file or string, not stdout */
void lisp_set_current_output_port(LispPort *port);
LispPort *lisp_current_input_port(void);
void lisp_set_current_input_port(LispPort *port);
void lisp_ports_bootstrap(void);
Lisp lisp_open_input_string_port(Lisp source);
Lisp lisp_open_output_string_port(void);
Lisp lisp_open_output_file_port(const char *path);
Lisp lisp_open_input_file_port(const char *path);
Lisp lisp_open_input_pipe_port(const char *command);
bool lisp_input_port_p(Lisp value);
Lisp lisp_read_char_from_port(Lisp value, bool *eof);
Lisp lisp_read_datum_from_port(Lisp value, bool *eof);
Lisp lisp_read_line_from_port(Lisp value, bool *eof);

/* Whether NAME is a function defined in C. */
bool lisp_is_host_primitive(const char *name);
/* The procedure registered as NAME from C, owned, or NULL. */
Lisp lisp_host_primitive(const char *name);

/* ── Reader ────────────────────────────────────────────────────────────── */

typedef struct Reader {
    const char *text;   /* string source when port is NULL */
    size_t position;
    LispPort *port;
    int unget[8];       /* small pushback stack */
    int unget_count;
    bool vectors;      /* [a b] is a vector, not a list */
} Reader;

void reader_init_string(Reader *r, const char *text);
void reader_init_port(Reader *r, LispPort *port);
/* Read one datum (owned).  Returns LISP_NIL on EOF with *eof set. */
Lisp reader_read(Reader *r, bool *eof);
/* Read every datum in the source into a fresh list (owned). */
Lisp lisp_read_all(const char *text);
/* The first datum in TEXT (owned), and in *END the byte after it. */
Lisp lisp_read_first(const char *text, size_t *end);
/* How an object of the editor prints (malloced), or NULL. */
extern char *(*lisp_describe_host_ref)(Lisp value, bool display);
bool lisp_reader_at_eof(Reader *r);

/* ── Shared object-space substrate ─────────────────────────────────────── */

Lisp lisp_list1(Lisp a);
void lisp_record_definition(const char *name, monad_dynamic_binding_t *binding,
                            Lisp procedure);
void lisp_define_global_procedure_value(const char *name, Lisp proc);
void lisp_core_boot(bool batch);
void lisp_core_shutdown(void);
/* Drop converted values borrowed from the live Monad image.  Image eval and
 * image binding writes call this because a converted Lisp value is a snapshot
 * of the compiler-owned cell, not an alias to it. */
void lisp_image_lookup_cache_clear(void);
/* O(1) invalidation for ordinary host writes; stale entries are reclaimed
 * lazily or by the full clear above. */
void lisp_image_lookup_cache_invalidate(void);


/* Materialize a list into a vector of owned references (safe iteration);
 * release with lisp_vec_free. */
void lisp_list_to_vec(Lisp list, LispVec *out);

#endif
