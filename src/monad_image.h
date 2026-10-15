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

const monad_compiler_diagnostic_t *
glemax_monad_image_diagnostic(const GlemaxMonadImage *image);
const char *glemax_monad_image_diagnostic_output(const GlemaxMonadImage *image);
/* Closed nullary Int queries enter generated code with their actual C ABI.
 * The caller supplies a session-long function; publication is cold, repeated
 * compiled calls use no RuntimeValue, object-space box, or adapter frame. */
bool glemax_monad_image_publish_i64_query(GlemaxMonadImage *image,
                                          const char *name,
                                          int64_t (*query)(void));
void glemax_monad_image_reset_primitive_call_count(GlemaxMonadImage *image);
uint64_t glemax_monad_image_primitive_call_count(const GlemaxMonadImage *image);

/* One persistent Monad image owns the evaluator state for the editor
 * session. Definitions made by one evaluation are visible to the next one,
 * just as definitions in an Emacs Lisp image survive successive evals. */
GlemaxMonadImage *glemax_monad_image_open(void);
void glemax_monad_image_close(GlemaxMonadImage *image);
bool glemax_monad_image_eval(GlemaxMonadImage *image, const char *source);
bool glemax_monad_image_eval_quiet(GlemaxMonadImage *image, const char *source);
const char *glemax_monad_image_last_diagnostic(const GlemaxMonadImage *image);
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

#endif
