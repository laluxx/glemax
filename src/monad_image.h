#ifndef GLEMAX_MONAD_IMAGE_H
#define GLEMAX_MONAD_IMAGE_H

#include "lisp.h"
#include <monad/compiler.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

typedef struct GlemaxMonadImage GlemaxMonadImage;

typedef struct GlemaxMonadPrimitiveArityError {
  char name[128];
  size_t actual;
  size_t minimum;
  size_t maximum;
  bool has_maximum;
} GlemaxMonadPrimitiveArityError;

typedef struct GlemaxMonadDefinitionInfo {
  bool found;
  bool has_source;
  bool has_signature;
  char source_name[1024];
  uint32_t line;
  uint32_t column;
  char signature[512];
  char type_signature[512];
} GlemaxMonadDefinitionInfo;

/* New code is interpreted now: the image is baked and startup is over. */
bool glemax_monad_image_interprets(const GlemaxMonadImage *image);

/* Something was defined without the image: caches of names are outdated. */
void glemax_monad_image_defined(GlemaxMonadImage *image);

const monad_compiler_diagnostic_t *
glemax_monad_image_diagnostic(const GlemaxMonadImage *image);
const char *glemax_monad_image_diagnostic_output(const GlemaxMonadImage *image);
/* Closed nullary Int queries enter generated code with their actual C ABI.
 * The caller supplies a session-long function; publication is cold, repeated
 * compiled calls use no RuntimeValue, object-space box, or adapter frame. */
bool glemax_monad_image_publish_i64_query(GlemaxMonadImage *image,
                                          const char *name,
                                          int64_t (*query)(void));
bool glemax_monad_image_publish_f64_query(GlemaxMonadImage *image,
                                          const char *name,
                                          double (*query)(void));
void glemax_monad_image_reset_primitive_call_count(GlemaxMonadImage *image);
uint64_t glemax_monad_image_primitive_call_count(const GlemaxMonadImage *image);

/* One persistent Monad image owns the evaluator state for the editor
 * session. Definitions made by one evaluation are visible to the next one,
 * just as definitions in an Emacs Lisp image survive successive evals. */
typedef enum GlemaxMonadImageMode {
  GLEMAX_MONAD_IMAGE_USE,      /* start from the baked image when it is current */
  GLEMAX_MONAD_IMAGE_COMPILE,  /* ignore any baked image */
  GLEMAX_MONAD_IMAGE_RECORD,   /* compile, and log everything for baking */
} GlemaxMonadImageMode;

/* Default location of the baked image: beside the executable. */
bool glemax_monad_image_default_path(char *path, size_t capacity);
/* PATH may be NULL for the default location. */
GlemaxMonadImage *glemax_monad_image_open(GlemaxMonadImageMode mode,
                                          const char *path);
/* Bake everything evaluated since a RECORD open into PATH. */
bool glemax_monad_image_write(GlemaxMonadImage *image, const char *path);
/* True while the baked image serves evaluation without a compiler. */
/* Startup is over: what is evaluated from here on is not in the baked image. */
void glemax_monad_image_started(GlemaxMonadImage *image);
bool glemax_monad_image_is_native(const GlemaxMonadImage *image);
/* Start the compiler now, ahead of an evaluation that will need it. */
void glemax_monad_image_prepare_compiler(GlemaxMonadImage *image);
void glemax_monad_image_close(GlemaxMonadImage *image);
bool glemax_monad_image_eval(GlemaxMonadImage *image, const char *source);
bool glemax_monad_image_eval_quiet(GlemaxMonadImage *image, const char *source);
const char *glemax_monad_image_last_diagnostic(const GlemaxMonadImage *image);
/* Whether two procedure values were made for the same Monad function. */
struct monad_value;
bool monad_image_same_procedure(struct monad_value *a, struct monad_value *b);
/* Evaluate all forms of SOURCE; NAME stands for its file in diagnostics. */
bool glemax_monad_image_eval_source(GlemaxMonadImage *image, const char *name,
                                    const char *source);
bool glemax_monad_image_load_file(GlemaxMonadImage *image, const char *path);
bool glemax_monad_image_binding_value(GlemaxMonadImage *image, const char *name,
                                      Lisp *value);
bool glemax_monad_image_binding_set(GlemaxMonadImage *image, const char *name,
                                    Lisp value);
/* Copy a value returned by the live image into the editor's object space.
 * Monad values are space-affine; this is the explicit bridge needed before an
 * image-owned value is stored in a legacy C-owned alist (for example a
 * buffer-local variable).  Returns an owned value in lisp_space(). */
Lisp glemax_monad_image_rehome_value(GlemaxMonadImage *image, Lisp value);
bool glemax_monad_image_binding_scalar(GlemaxMonadImage *image,
                                       const char *name, const void **address,
                                       size_t *size, int *kind);
/* An address that changes whenever the variable NAME is assigned; NULL when
 * the image has no such variable. */
bool glemax_monad_image_is_started(const GlemaxMonadImage *image);
/* The cell of a variable that can hold anything, or NULL. */
const void *const *glemax_monad_image_cell(GlemaxMonadImage *image,
                                           const char *name);
/* Its value, passing by buffers and fields. */
void glemax_monad_image_cell_set(GlemaxMonadImage *image, const char *name,
                                 Lisp value);
/* Give the variable NAME a list of the COUNT ITEMS, followed by the list that is
 * number SLOT of the SLOTS in the variable STORE, without its first SKIP
 * elements; SIZE_MAX is for all of them.  The result takes its place there. */
void glemax_monad_image_extend_list(GlemaxMonadImage *image, const char *name,
                                    const char *store, size_t slot,
                                    size_t slots, size_t skip,
                                    const Lisp *items, size_t count);
Lisp glemax_monad_image_cell_value(GlemaxMonadImage *image, const char *name);
bool glemax_monad_image_binding_is_nil(GlemaxMonadImage *image,
                                       const char *name);
const void *glemax_monad_image_binding_identity(GlemaxMonadImage *image,
                                                const char *name);
/* Make NAME, a variable that holds values, refer again to one that
 * `glemax_monad_image_binding_identity' returned after an assignment by
 * `glemax_monad_image_binding_set'. */
bool glemax_monad_image_binding_restore(GlemaxMonadImage *image,
                                        const char *name,
                                        const void *identity);
/* Read the cell at ADDRESS, of the kind that
 * `glemax_monad_image_binding_scalar' reports.  NUMBER is unset unless the
 * value is one. */
bool glemax_monad_image_cell_number(const void *address, size_t size, int kind,
                                    double *number);
bool glemax_monad_image_cell_true(const void *address, size_t size, int kind);
bool glemax_monad_image_binding_exists(GlemaxMonadImage *image,
                                       const char *name);
/* Indexed probe for hot paths.  Unlike binding_exists(), this does not
 * enumerate the image's complete reflection table. */
bool glemax_monad_image_binding_is_bound_fast(GlemaxMonadImage *image,
                                              const char *name);
void glemax_monad_image_reset_binding_enumeration_count(void);
uint64_t glemax_monad_image_binding_enumeration_count(void);
const char *glemax_monad_image_documentation(const GlemaxMonadImage *image,
                                             const char *name);
size_t glemax_monad_image_documentation_count(const GlemaxMonadImage *image);
uint64_t
glemax_monad_image_documentation_generation(const GlemaxMonadImage *image);
const char *glemax_monad_image_documentation_name(const GlemaxMonadImage *image,
                                                  size_t index);
/* Function names are sorted by bytewise strcmp for indexed membership tests. */
size_t glemax_monad_image_function_count(const GlemaxMonadImage *image);
const char *glemax_monad_image_function_name(const GlemaxMonadImage *image,
                                             size_t index);
size_t glemax_monad_image_variable_count(const GlemaxMonadImage *image);
const char *glemax_monad_image_variable_name(const GlemaxMonadImage *image,
                                             size_t index);
size_t glemax_monad_image_type_name_count(const GlemaxMonadImage *image);
const char *glemax_monad_image_type_name(const GlemaxMonadImage *image,
                                         size_t index);
bool glemax_monad_image_definition_info(GlemaxMonadImage *image,
                                        const char *name,
                                        GlemaxMonadDefinitionInfo *info);
bool glemax_monad_image_publish_primitive(GlemaxMonadImage *image,
                                          const char *name, int required,
                                          int optional, int rest,
                                          void *procedure);
/* Compiled-image callbacks cannot unwind a C condition through the Monad
 * runtime trampoline. Preserve primitive arity failures in a thread-local
 * slot so the editor's catch boundary can re-raise them in its own domain. */
bool glemax_monad_image_take_primitive_arity_error(
    GlemaxMonadPrimitiveArityError *error);

/* The profiler sees calls between these as made by NAME, which must stay valid.
 * The first returns what the other wants. */
int glemax_profile_enter(const char *name);
int glemax_profile_enter_procedure(monad_value_t *procedure);
void glemax_profile_leave(int depth);
int glemax_profile_depth(void);

/* The calls that led to the last error, innermost first, as (NAME FILE LINE).
 * They are known after `(debugger-keep-calls t)'. */
void init_call_stack_bindings(void);
void glemax_note_error(void);
void glemax_forget_error(void);
monad_value_t *glemax_error_calls(void);

/* Have COPIED told of each string that compiled code boxes. */
void glemax_monad_image_watch_strings(void (*copied)(const char *from,
                                                     const char *to));

#endif
