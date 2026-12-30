#pragma once

/* The editor's dynamic Lisp layer, built directly on the Monad embedding's
 * object space (see ../monadc/src/embed).  A Lisp value is a reference-counted
 * monad_value_t.  Ownership rules, which every consumer must follow:
 *
 *   - Constructors (lisp_int, lisp_string, lisp_cons, lisp_car, ...) hand the
 *     caller one owned reference.  Drop it with lisp_drop or store it for
 *     keeps with lisp_ref.
 *   - Arguments passed into any lisp_* call are borrowed unless the function
 *     documents that it takes ownership (lisp_ref, lisp_set_value,
 *     lisp_set_property, lisp_define_variable).
 *   - Primitive procedures receive borrowed argv and must leave an owned
 *     reference in *result.
 *
 * There is no garbage collector: the object space is reference counted, and
 * C-side mutable state (hash tables, timers, ports, buffers) lives behind
 * host references owned by this layer.
 */

#include <monad/monad.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

typedef monad_value_t *Lisp;
typedef monad_object_space_t LispSpace;
typedef struct GlemaxMonadImage GlemaxMonadImage;

/* max/min, the usual. */
#undef min
#undef max
#define max(a, b) ((a) > (b) ? (a) : (b))
#define min(a, b) ((a) < (b) ? (a) : (b))

/* All embedded source is Monad source.  Keep the suffix in one place so
 * loaders and diagnostics cannot drift back to the retired extension. */
#define SCRIPT_EXT ".mon"

typedef struct Window Window; /* wm.h */
typedef struct Buffer Buffer; /* buffer.h */
typedef void (*LispNativeCommandAction)(void);

/* Host-side idle activity clock. */
void lisp_note_activity(void);
double lisp_last_activity_time(void);
double lisp_idle_seconds(void);

/* ── Runtime lifecycle ─────────────────────────────────────────────────── */

/* Boot the Monad facade, create the object space, register the core
 * environment (primitives + variables), then load the shipped script
 * libraries and the user init file.  Never returns on boot failure. */
void lisp_init(void);
void lisp_set_no_init_file(bool no_init_file);
void lisp_shutdown(void);
void lisp_core_boot(bool batch);
/* Make the next boot log its evaluations for `--dump-image'. */
void lisp_core_record_image(void);
bool lisp_core_recording_image(void);
void lisp_core_shutdown(void);
bool lisp_core_is_booted(void);
/* True when startup is using the native-only fallback without Monad core or
 * shipped Monad libraries. Set GLEMAX_DISABLE_MONAD_CORE=1 to opt out. */
bool lisp_monad_core_disabled(void);
void lisp_set_monad_core_disabled(bool disabled);
void lisp_init_bindings(void);
void lisp_install_default_keybindings(void);

monad_t *lisp_runtime(void);
LispSpace *lisp_space(void);
bool lisp_batch_mode(void);
GlemaxMonadImage *lisp_monad_image(void);

/* ── Singletons ────────────────────────────────────────────────────────── */

extern Lisp LISP_NIL;
extern Lisp LISP_T;
#define LISP_UNSPECIFIED LISP_NIL
/* C primitive adapters need to distinguish an omitted optional argument from
 * Monad's ordinary false/nil value.  There is no user-visible "undefined"
 * object in Monad, so NULL is the non-object sentinel at this ABI boundary. */
#define LISP_UNDEFINED NULL
#define LISP_UNBOUND_P(value) ((value) == NULL)
#define LISP_NIMP(value) ((value) != NULL)
#define LISP_ARG1 1
#define LISP_ARG2 2
#define LISP_ARG3 3
#define LISP_ASSERT_TYPE(condition, value, argno, subr, type_name)             \
  do {                                                                         \
    if (!(condition))                                                          \
      lisp_wrong_type_arg((subr), (argno), (value));                           \
  } while (0)
Lisp lisp_bool(int truth);

/* ── Constructors: each result is an owned reference ───────────────────── */

Lisp lisp_int(int64_t n);
Lisp lisp_float(double x);
Lisp lisp_string(const char *utf8); /* NUL-terminated */
Lisp lisp_string_n(const char *bytes, size_t n);
Lisp lisp_symbol(const char *name);
Lisp lisp_keyword(const char *name); /* interns ":name" */
Lisp lisp_cons(Lisp car, Lisp cdr);
Lisp lisp_list2(Lisp a, Lisp b);
Lisp lisp_list3(Lisp a, Lisp b, Lisp c);
Lisp lisp_list1(Lisp a);
Lisp lisp_list4(Lisp a, Lisp b, Lisp c, Lisp d);
Lisp lisp_list5(Lisp a, Lisp b, Lisp c, Lisp d, Lisp e);
Lisp lisp_list_n(Lisp first, ...); /* terminated by a NULL sentinel */
#define lisp_list_1 lisp_list1
#define lisp_list_2 lisp_list2
#define lisp_list_3 lisp_list3
#define lisp_list_4 lisp_list4
#define lisp_list_5 lisp_list5
Lisp lisp_intern_host_ref(const char *type_name, void *pointer,
                          uint64_t generation);

/* ── Predicates and accessors ──────────────────────────────────────────── */

bool lisp_true_p(Lisp v);
bool lisp_nil_p(Lisp v);
bool lisp_is_int(Lisp v);
bool lisp_is_float(Lisp v);
bool lisp_is_number(Lisp v);
bool lisp_is_string(Lisp v);
bool lisp_is_symbol(Lisp v);
bool lisp_is_cons(Lisp v);
bool lisp_is_procedure(Lisp v);
bool lisp_is_host_ref(Lisp v, const char *type_name);
bool lisp_is_keyword(Lisp v);
bool lisp_is_vector(Lisp v);
bool lisp_is_unsigned_integer(Lisp v, uint64_t minimum, uint64_t maximum);

/* Compatibility spellings used by the editor modules while they migrate to
 * the object-space API.  They are real Monad operations, not an alternate
 * runtime. */
#define lisp_is_true lisp_true_p
#define lisp_is_false(v) (!lisp_true_p(v))
#define lisp_is_null lisp_nil_p
#define lisp_is_pair lisp_is_cons
#define lisp_is_integer lisp_is_int
#define lisp_is_real lisp_is_float
#define lisp_is_inexact lisp_is_float
#define lisp_is_eq lisp_eq
#define lisp_is_number lisp_is_number
#define lisp_is_bool(v) (lisp_nil_p(v) || lisp_is_eq((v), LISP_T))

Lisp lisp_car(Lisp v);                       /* owned; throws on non-pair */
Lisp lisp_cdr(Lisp v);                       /* owned; throws on non-pair */
Lisp lisp_car_borrowed(Lisp v);              /* borrowed; parent must live */
Lisp lisp_cdr_borrowed(Lisp v);              /* borrowed; parent must live */
Lisp lisp_list_nth(Lisp list, size_t index); /* owned; NIL when short */

int64_t lisp_c_int(Lisp v);           /* throws wrong-type-arg */
double lisp_c_double(Lisp v);         /* accepts ints too */
const char *lisp_c_string(Lisp v);    /* borrowed bytes */
const char *lisp_symbol_name(Lisp v); /* borrowed */
size_t lisp_string_length(Lisp v);
size_t lisp_c_string_length(Lisp v);
Lisp lisp_c_string_ref(Lisp v, size_t index);
size_t lisp_c_vector_length(Lisp v);
Lisp lisp_c_vector_ref(Lisp v, size_t index);

bool lisp_eq(Lisp a, Lisp b);    /* identity + numeric */
bool lisp_equal(Lisp a, Lisp b); /* structural */
Lisp lisp_equal_p(Lisp a, Lisp b);
Lisp lisp_procedure_p(Lisp v);
Lisp lisp_integer_p(Lisp v);
Lisp lisp_real_p(Lisp v);
Lisp lisp_list_p(Lisp v);
Lisp lisp_symbol_to_string(Lisp symbol);
Lisp lisp_keyword_to_symbol(Lisp keyword);
Lisp lisp_car(Lisp v);
Lisp lisp_cdr(Lisp v);
Lisp lisp_caar(Lisp v);
Lisp lisp_cadr(Lisp v);
Lisp lisp_caddr(Lisp v);
Lisp lisp_cddr(Lisp v);
size_t lisp_length(Lisp list);
Lisp lisp_list_copy(Lisp list);
Lisp lisp_append(Lisp lists); /* append a list of lists */
Lisp lisp_reverse(Lisp list);
Lisp lisp_memq(Lisp item, Lisp list);
Lisp lisp_member(Lisp item, Lisp list);
Lisp lisp_assq(Lisp key, Lisp alist);
Lisp lisp_acons(Lisp key, Lisp value, Lisp alist);
Lisp lisp_assq_remove_x(Lisp alist, Lisp key);
Lisp lisp_delq(Lisp item, Lisp list);
Lisp lisp_delete(Lisp item, Lisp list);
void lisp_set_cdr_x(Lisp pair, Lisp cdr);

Lisp lisp_from_bool(bool value);
Lisp lisp_from_int(int value);
Lisp lisp_from_long(long value);
Lisp lisp_from_size_t(size_t value);
Lisp lisp_from_ssize_t(int64_t value);
Lisp lisp_from_uint32(uint32_t value);
Lisp lisp_from_uint64(uint64_t value);
Lisp lisp_from_double(double value);
Lisp lisp_from_char(int value);
Lisp lisp_from_locale_string(const char *value);
Lisp lisp_from_utf8_string(const char *value);
Lisp lisp_from_locale_symbol(const char *value);
Lisp lisp_from_utf8_symbol(const char *value);
Lisp lisp_from_symbol(const char *value);
int lisp_to_int(Lisp value);
long lisp_to_long(Lisp value);
size_t lisp_to_size_t(Lisp value);
int64_t lisp_to_ssize_t(Lisp value);
uint32_t lisp_to_uint32(Lisp value);
uint64_t lisp_to_uint64(Lisp value);
bool lisp_to_bool(Lisp value);
double lisp_to_double(Lisp value);
char *lisp_to_locale_string(Lisp value); /* caller frees */
char *lisp_to_utf8_string(Lisp value);   /* caller frees */
Lisp lisp_substring(Lisp value, Lisp start, Lisp end);
/* How many characters BYTES bytes of TEXT hold, and where one of them is. */
size_t lisp_string_characters(const char *text, size_t bytes);
size_t lisp_string_byte_offset(const char *text, size_t bytes,
                               size_t character);

/* ── Reference management for long-lived C slots ───────────────────────── */

void lisp_ref(Lisp *slot, Lisp v); /* retain v, release old, assign */
void lisp_unref(Lisp *slot);       /* release and clear */
Lisp lisp_own(Lisp v);             /* +1 */
void lisp_drop(Lisp *v);           /* release, clear the caller's slot */

/* ── Error protocol ────────────────────────────────────────────────────── */

/* Throw to the innermost protected region.  Same keys the Monad-era code
 * matched: unbound-variable, wrong-type-arg, wrong-number-of-args,
 * misc-error, out-of-range, system-error, void-function, file-missing,
 * end-of-file.  Takes ownership of `data` (usually a list). */
void lisp_throw(const char *key, Lisp data);
/* The same with a message, which is owned by the error from now on. */
void lisp_throw_with_message(const char *key, Lisp data, char *message);

/* Formatted misc-error throw; never returns. */
void lisp_errorf(const char *subr, const char *fmt, ...);
void lisp_wrong_type_arg(const char *subr, int argno, Lisp value);
void lisp_misc_error(const char *subr, const char *message, Lisp irritants);
void lisp_error(Lisp key, const char *subr, const char *message, Lisp irritants,
                ...);
void lisp_throw_value(Lisp key, Lisp data);
void lisp_out_of_range(const char *subr, Lisp value);

/* The innermost protected region formats the active throw into a malloc'd
 * message (caller frees); lisp_error_message() renders the current throw. */
char *lisp_error_message(void);

/* Evaluate SCRIPT with error containment.  On success stores the value of the
 * last form (owned) and returns NULL.  On a Lisp error returns a malloc'd
 * message (caller frees) and stores NIL. */
char *lisp_eval_string_protected(const char *script, Lisp *result);

/* Call a procedure value with containment, same contract as above. */
char *lisp_call_protected(Lisp proc, size_t argc, const Lisp *argv,
                          Lisp *result);

/* Present a recoverable host/image callback failure through the editor's
 * normal *Backtrace* diagnostic path. */
void lisp_report_runtime_callback_error(const char *callback_name,
                                        const char *message);

/* ── Global environment ────────────────────────────────────────────────── */

typedef monad_status_t (*LispPrimitive)(LispSpace *space, size_t argc,
                                        Lisp const *argv, Lisp *result,
                                        void *context, monad_error_t *error);

/* Register a native procedure and bind it in the global environment.  Also
 * recorded in the definition index (M-x, describe-*). */
/* An unbound function; NAME may be NULL. */
Lisp lisp_make_function(const char *name, size_t min_arity, size_t max_arity,
                        LispPrimitive fn, void *context);
/* The host no longer defines NAME; the image may. */
void lisp_forget_definition(const char *name);
void lisp_define_procedure(const char *name, size_t min_arity, size_t max_arity,
                           LispPrimitive fn, void *context, const char *doc);

/* Define a global variable; takes ownership of `value`. */
typedef struct LispBindingCache {
  const char *name;
  monad_dynamic_binding_t *binding;
} LispBindingCache;

void lisp_define_variable(const char *name, Lisp value, const char *doc);
void lisp_define_variable_cached(LispBindingCache *cache, const char *name,
                                 Lisp value, const char *doc);
void lisp_c_define(const char *name, Lisp value);
void lisp_c_define_cached(LispBindingCache *cache, const char *name,
                          Lisp value);
Lisp lisp_c_lookup(const char *name);
Lisp lisp_variable_ref(Lisp variable);
Lisp lisp_variable_bound_p(Lisp variable);
void lisp_variable_set_x(Lisp variable, Lisp value);

void lisp_c_define_gsubr_raw(const char *name, int required, int optional,
                             int rest, void *procedure);
void lisp_c_define_gsubr_with_source(const char *name, int required,
                                     int optional, int rest, void *procedure,
                                     const char *procedure_name,
                                     const char *source_file, int source_line);
Lisp lisp_call_c_primitive(void *procedure, int required, int optional,
                           int rest, size_t argc, const Lisp *argv);
#define lisp_c_define_gsubr(name, required, optional, rest, procedure)         \
  lisp_c_define_gsubr_with_source((name), (required), (optional), (rest),      \
                                  (void *)(uintptr_t)(procedure), #procedure,  \
                                  __FILE__, __LINE__)

/* Value-cell access.  lisp_lookup returns an owned ref; *found false when
 * unbound.  lisp_set_value implements setq: defines when unbound; takes
 * ownership of `value`. */
Lisp lisp_lookup(const char *name, bool *found);
Lisp lisp_symbol_value(Lisp sym, bool *found);
void lisp_set_value(Lisp sym, Lisp value);

/* Call helpers.  Results are owned; errors throw. */
Lisp lisp_call(Lisp proc, size_t argc, const Lisp *argv);
Lisp lisp_call_named(const char *name, size_t argc, const Lisp *argv);
/* The same, or nothing while no library has defined it yet. */
void lisp_call_if_defined(const char *name, size_t argc, const Lisp *argv);

/* Run the hook variable NAME (a list of procedures or symbols).  Tolerant by
 * design: an unbound hook or a non-list value runs nothing. */
Lisp lisp_call_0(Lisp proc);
Lisp lisp_call_1(Lisp proc, Lisp a);
Lisp lisp_call_3(Lisp proc, Lisp a, Lisp b, Lisp c);
Lisp lisp_apply_0(Lisp proc, Lisp args);
Lisp lisp_hash_map_to_list(Lisp procedure, Lisp table);

/* ── Definition index (M-x completion, describe-*) ─────────────────────── */

/* Every global definition (C primitive, variable, or script defun) is
 * recorded here.  A definition becomes a command when it carries an
 * interactive-spec property.  Strings are owned by the index. */
size_t lisp_definition_count(void);
const char *lisp_definition_name(size_t index);
uint64_t lisp_definition_generation(void);
bool lisp_definition_is_function_name(const char *name);
bool lisp_definition_is_command(size_t index);
void lisp_mark_interactive_procedure(Lisp procedure, const char *name);
bool lisp_lookup_definition_is_command(const char *name);
/* Return the retained editor-owned command object, when one is indexed. */
Lisp lisp_lookup_canonical_command(const char *name, bool *found);
/* Return an owned proper list of symbols for all registered commands. */
Lisp lisp_command_names(void);

/* ── Properties (procedure/object property lists) ──────────────────────── */

/* Keyed by value identity; the registry holds references, so property-carrying
 * values live as long as the registry entry.  lisp_set_property takes
 * ownership of `value`. */
void lisp_set_property(Lisp obj, const char *key, Lisp value);
Lisp lisp_property(Lisp obj, const char *key, bool *found);
void lisp_forget_properties(Lisp obj);

/* ── Printing ──────────────────────────────────────────────────────────── */

char *lisp_write_to_string(Lisp v);   /* readable (strings quoted) */
char *lisp_display_to_string(Lisp v); /* human (strings raw) */

/* ── Eval and load ─────────────────────────────────────────────────────── */

/* ── Config readers (the old variable-read API) ────────────────────────── */

bool lisp_get_bool(const char *name, bool default_value);
typedef enum {
  LISP_HOT_BOOL_DELETE_SELECTION_MODE,
  LISP_HOT_BOOL_ELECTRIC_PAIR_MODE,
  LISP_HOT_BOOL_MAKE_POINTER_INVISIBLE,
  LISP_HOT_BOOL_POINTER_VISIBLE,
  LISP_HOT_BOOL_POINTER_POLICY,
  LISP_HOT_BOOL_BLINK_CURSOR_MODE
} LispHotBool;
bool lisp_hot_bool(LispHotBool name);
size_t lisp_get_size_t(const char *name, size_t default_value);
int lisp_get_int(const char *name, int default_value);
void lisp_prime_hot_scalar_cache(void);
void lisp_forget_hot_scalars(void);
void lisp_hot_scalar_update(const char *name, Lisp value);
void lisp_reset_scalar_read_profile(void);
uint64_t lisp_scalar_reflection_reads(void);
float lisp_get_float(const char *name, float default_value);
char *lisp_get_string(const char *name,
                      const char *default_value); /* malloc'd */

/* ── Host references (buffer/window/frame/marker/face wrappers) ────────── */

/* The editor registers every heap object handed to Lisp with a generation so
 * stale wrappers are rejected before their pointer is dereferenced. */
uint64_t foreign_lifetime_register(void *ptr);
void foreign_lifetime_unregister(void *ptr, uint64_t generation);
bool foreign_lifetime_is_live(const void *ptr, uint64_t generation);

/* Unwrap a host reference, throwing wrong-type-arg on mismatch.  The caller
 * performs the liveness check for its own type. */
void *lisp_unwrap_host(const char *type_name, Lisp v);

/* ── Interactive command system ────────────────────────────────────────── */

/* Signature registered with the engine (register_call_interactively). */
Lisp lisp_commandp(Lisp obj);
Lisp call_interactively(Lisp proc);
void call_interactively_monad(monad_value_t *proc);
void call_interactively_monad_named(monad_value_t *proc,
                                    const char *command_name);
void init_interactive_system(void);

/* Bind a procedure adapter created for a live Monad closure.  The keymap
 * retains the object-space procedure, so callers may release their reference
 * after this function returns. */
bool lisp_keymap_bind_monad_value(const char *notation, monad_value_t *proc);
void lisp_register_native_command(const char *name,
                                  LispNativeCommandAction action);
bool lisp_native_command_action(const char *name,
                                LispNativeCommandAction *action);
void lisp_run_native_command(LispNativeCommandAction action);
/* Call ACTION with DATA for an event of the mouse.  An error in it is shown as
 * that of a command; false then. */
bool lisp_run_event(void (*action)(void *data), void *data);

/* Attach an interactive spec + documentation to an already-defined procedure,
 * making it a command: listed by M-x and honored by call_interactively. */
void finish_command(const char *name, const char *spec, const char *doc);

char *lisp_proc_name(Lisp proc); /* malloc'd or NULL; free it */
bool lisp_is_proc_named(Lisp proc, const char *name);
monad_value_t *monad_value_for_scheme_proc(Lisp proc);
Lisp scheme_proc_for_monad_value(monad_value_t *value);
void call_scheme_procedure(const char *name);
void lisp_reset_interactive_hotpath_profile(void);
uint64_t lisp_interactive_proc_fast_writes(void);
uint64_t lisp_interactive_dispatch_name_cache_hits(void);
Lisp lisp_setq_impl(Lisp symbol, Lisp value);

/* Cached interned symbol in a caller-owned static slot. */
Lisp lisp_cached_symbol(Lisp *slot, const char *name);

/* ── Misc editor helpers that used to live here ────────────────────────── */

int clip_to_bounds(int lower, int num, int upper);
/* Set BUFFER's `vc-mode' from the state of its file. */
void update_vc_mode(Buffer *buffer);
Lisp lisp_load_path(void); /* borrowed list of directories */
/* How many `load' calls have reported a file they could not finish. */
size_t lisp_failed_load_count(void);

void eval_last_sexp(void);
void lisp_eval_and_print(const char *expr); /* --eval backend */

/* Evaluate source in the persistent embedded Monad image.  The image owns
 * the evaluator state, so definitions remain available to later evaluations
 * and to loaded .mon libraries. */
bool lisp_monad_eval(const char *source);
void lisp_eval_monad_expression(const char *source);
bool lisp_monad_eval_quiet(const char *source);
/* PATH, relative to the source tree, as a name to open; to be freed. */
char *project_source_path(const char *path);
bool lisp_load_monad_file(const char *path);
const char *lisp_current_loading_source(void);
const char *lisp_loaded_module_source(const char *library);
/* Explicit user loads must evaluate again; startup dependency loads stay
 * once-only through lisp_load_monad_file. */
bool lisp_reload_monad_file(const char *path);

/* Unwrap a window foreign object, defaulting to the selected window. */
Window *window_arg(const char *subr, int argno, Lisp obj);
Lisp get_or_make_buffer_object(Buffer *buffer);
Lisp buffer_p(Lisp object);
Buffer *lisp_to_buffer(Lisp object);
Buffer *buffer_from_lisp_checked(Lisp object);
bool buffer_live_object_p(Lisp object);
void init_buffer_type(const char *name);
void forget_buffer_object(Buffer *buffer);
Lisp get_or_make_window_object(Window *window);
Lisp window_p(Lisp object);
Lisp frame_p(Lisp object);
Window *lisp_to_window(Lisp object);
bool window_live_object_p(Lisp object);
void init_window_type(const char *name);
void forget_window_object(Window *window);

/* Host-object compatibility used by the editor's foreign-object wrappers. */
Lisp lisp_make_foreign_object_type(Lisp name, Lisp slots,
                                   void (*finalizer)(Lisp));
Lisp lisp_make_foreign_object_1(Lisp type, void *slot0);
Lisp lisp_make_foreign_object_2(Lisp type, void *slot0, void *slot1);
void *lisp_foreign_object_ref(Lisp object, size_t slot);
bool lisp_foreign_object_is_type(Lisp object, Lisp type);
void lisp_assert_foreign_object_type(Lisp type, Lisp object);
#define LISP_IS_A_P(object, type) lisp_foreign_object_is_type((object), (type))

void lisp_gc_protect_object(Lisp object);
void lisp_gc_unprotect_object(Lisp object);

Lisp lisp_current_module(void);
Lisp lisp_module_variable(Lisp module, Lisp symbol);
void lisp_c_module_define(Lisp module, const char *name, Lisp value);
Lisp lisp_object_property(Lisp object, Lisp property);
Lisp lisp_procedure_property(Lisp procedure, Lisp property);
Lisp lisp_procedure_name(Lisp procedure);

Lisp lisp_open_output_string(void);
Lisp lisp_get_output_string(Lisp port);
void lisp_close_port(Lisp port);
void lisp_display(Lisp value, Lisp port);
void lisp_write(Lisp value, Lisp port);
Lisp lisp_simple_format(Lisp port, Lisp format, Lisp args);

/* Evaluate an object-valued form through the active Monad image.  This is
 * the compatibility entry point for editor consumers that hold a Lisp form
 * rather than source text. */
Lisp lisp_eval_value(Lisp expression);
Lisp lisp_c_eval_string(const char *source);
Lisp lisp_c_primitive_load(Lisp path);
Lisp lisp_object_to_string(Lisp value, Lisp ignored);
Lisp lisp_c_public_ref(const char *module, const char *name);
Lisp lisp_procedure_documentation(Lisp procedure);
void lisp_set_procedure_property_x(Lisp procedure, Lisp property, Lisp value);
Lisp lisp_make_hash_table(Lisp size);
Lisp lisp_hashq_ref(Lisp table, Lisp key, Lisp fallback);
void lisp_hashq_set_x(Lisp table, Lisp key, Lisp value);
Lisp lisp_from_uintptr_t(uintptr_t value);
Lisp lisp_gc_stats(void);
void lisp_gc(void);
void lisp_c_hook_add(void *hook, void *body, void *data, int flags);
Lisp lisp_c_catch(Lisp tag, Lisp (*body)(void *), void *data, ...);
Lisp lisp_internal_catch(Lisp tag, Lisp (*body)(void *), void *data, ...);
Lisp eval_string_body(void *data);
Lisp error_handler(void *data, Lisp key, Lisp args);
