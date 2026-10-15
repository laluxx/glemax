#include "monad_image.h"

#include "lisp_internal.h"
#include "live_eval.h"
#include "minibuf.h"
#include "qtt/type_identity.h"
#include "runtime.h"
#include "theme.h"

#include "lisp.h"
#include <ctype.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

typedef struct PublishedPrimitive PublishedPrimitive;

typedef struct MonadDocumentation MonadDocumentation;
typedef struct MonadImageValue MonadImageValue;

struct MonadDocumentation {
  char *name;
  char *text;
  MonadDocumentation *next;
};

struct MonadImageValue {
  Lisp value;
  MonadImageValue *next;
};

struct PublishedPrimitive {
  char *name;
  void *procedure;
  int required;
  int optional;
  int rest;
  PublishedPrimitive *next;
};

struct GlemaxMonadImage {
  MonadLiveEvaluator *evaluator;
  PublishedPrimitive *primitives;
  MonadDocumentation *documentation;
  const char **documentation_names;
  size_t documentation_count;
  char **function_names;
  size_t function_count;
  char **variable_names;
  size_t variable_count;
  char **type_names;
  size_t type_name_count;
  uint64_t documentation_generation;
  MonadImageValue *values;
  unsigned long sequence;
  uint64_t primitive_call_count;
  /* Reflection is demand-driven.  Rebuilding the complete compiler-owned
   * binding table during startup is unnecessary while modules are still
   * being loaded; mark it stale and refresh on the first docs/completion
   * query instead. */
  bool documentation_dirty;
};

static GlemaxMonadImage *active_image;
static _Thread_local GlemaxMonadPrimitiveArityError pending_primitive_arity;
static _Thread_local bool has_pending_primitive_arity;

bool glemax_monad_image_take_primitive_arity_error(
    GlemaxMonadPrimitiveArityError *error) {
  if (!has_pending_primitive_arity)
    return false;
  if (error)
    *error = pending_primitive_arity;
  pending_primitive_arity = (GlemaxMonadPrimitiveArityError){0};
  has_pending_primitive_arity = false;
  return true;
}

static void remember_primitive_arity_error(const char *name, size_t actual,
                                           size_t minimum, size_t maximum,
                                           bool has_maximum) {
  pending_primitive_arity = (GlemaxMonadPrimitiveArityError){
      .actual = actual,
      .minimum = minimum,
      .maximum = maximum,
      .has_maximum = has_maximum,
  };
  snprintf(pending_primitive_arity.name, sizeof(pending_primitive_arity.name),
           "%s", name && *name ? name : "<procedure>");
  has_pending_primitive_arity = true;
}
static uint64_t binding_enumeration_count;

/* Each crossing from a runtime closure back into the editor can add several
 * C frames. Bound this specific bridge recursion well before exhausting the
 * GUI thread stack; report once per unwinding callback chain. */
#define IMAGE_CALLBACK_MAX_DEPTH 32u
static _Thread_local unsigned image_callback_depth;
static _Thread_local bool image_callback_reporting;
static _Thread_local RuntimeValue
    *image_callback_stack[IMAGE_CALLBACK_MAX_DEPTH];
static _Thread_local void *image_quarantined_callback_fn;
static _Thread_local monad_value_t *image_quarantined_lisp_callback;

static bool image_callback_is_quarantined(RuntimeValue *closure) {
  return closure && closure->type == RT_CLOSURE && closure->data.closure_val &&
         closure->data.closure_val->fn_ptr &&
         closure->data.closure_val->fn_ptr == image_quarantined_callback_fn;
}

static void image_report_callback_recursion(RuntimeValue *closure) {
  image_quarantined_callback_fn =
      closure && closure->type == RT_CLOSURE && closure->data.closure_val
          ? closure->data.closure_val->fn_ptr
          : NULL;
  char detail[1024];
  size_t used = (size_t)snprintf(
      detail, sizeof(detail),
      "callback recursion exceeded %u Monad/C bridge crossings; "
      "disabled the repeating callback to preserve the editor.\n"
      "Callback chain (outermost first):",
      IMAGE_CALLBACK_MAX_DEPTH);
  for (unsigned i = 0; i < image_callback_depth && used < sizeof(detail); ++i) {
    RuntimeValue *frame = image_callback_stack[i];
    const char *name = frame && frame->type == RT_CLOSURE &&
                               frame->data.closure_val &&
                               frame->data.closure_val->name
                           ? frame->data.closure_val->name
                           : "<anonymous closure>";
    int written =
        snprintf(detail + used, sizeof(detail) - used, "\n  %u  %s", i, name);
    if (written < 0)
      break;
    used += (size_t)written < sizeof(detail) - used ? (size_t)written
                                                    : sizeof(detail) - used;
  }
  lisp_report_runtime_callback_error("Monad closure callback", detail);
}

static void image_mark_documentation_dirty(GlemaxMonadImage *image) {
  if (!image)
    return;
  image->documentation_dirty = true;
  image->documentation_generation++;
}

static void image_free_documentation(GlemaxMonadImage *image) {
  free(image ? image->documentation_names : NULL);
  if (image) {
    for (size_t i = 0; i < image->function_count; i++)
      free(image->function_names[i]);
    free(image->function_names);
    image->function_names = NULL;
    image->function_count = 0;
    for (size_t i = 0; i < image->variable_count; i++)
      free(image->variable_names[i]);
    free(image->variable_names);
    image->variable_names = NULL;
    image->variable_count = 0;
    for (size_t i = 0; i < image->type_name_count; i++)
      free(image->type_names[i]);
    free(image->type_names);
    image->type_names = NULL;
    image->type_name_count = 0;
    image->documentation_names = NULL;
    image->documentation_count = 0;
  }
  while (image && image->documentation) {
    MonadDocumentation *entry = image->documentation;
    image->documentation = entry->next;
    free(entry->name);
    free(entry->text);
    free(entry);
  }
}

static MonadDocumentation *
image_find_documentation(const GlemaxMonadImage *image, const char *name) {
  if (!image || !name)
    return NULL;
  for (MonadDocumentation *entry = image->documentation; entry;
       entry = entry->next)
    if (strcmp(entry->name, name) == 0)
      return entry;
  return NULL;
}

static MonadImageValue *image_keep_value(GlemaxMonadImage *image, Lisp value) {
  if (!image || !value)
    return NULL;
  /* Keep one stable host-side owner for a procedure that crosses the live
   * image boundary repeatedly (for example a timer callback assigned by
   * setq).  Besides avoiding needless allocations this gives the runtime
   * closure bridge below a context whose lifetime is the image itself. */
  for (MonadImageValue *existing = image->values; existing;
       existing = existing->next)
    if (existing->value == value) {
      /* The caller still owns the Lisp value it is converting and may
       * drop that reference immediately after the conversion.  Retain
       * one temporary reference for this returned bridge object; the
       * original image owner remains in `existing`. */
      lisp_own(existing->value);
      return existing;
    }
  MonadImageValue *kept = calloc(1, sizeof(*kept));
  if (!kept)
    return NULL;
  kept->value = lisp_own(value);
  kept->next = image->values;
  image->values = kept;
  return kept;
}

static int image_type_name_compare(const void *left, const void *right) {
  const char *const *a = left;
  const char *const *b = right;
  return strcmp(*a, *b);
}

static bool image_type_name_add(char ***names, size_t *count, size_t *capacity,
                                const char *name, size_t length) {
  if (!name || !length || !isupper((unsigned char)name[0]))
    return true;
  if (*count == *capacity) {
    size_t next = *capacity ? *capacity * 2 : 32;
    char **grown = realloc(*names, next * sizeof(*grown));
    if (!grown)
      return false;
    *names = grown;
    *capacity = next;
  }
  char *copy = strndup(name, length);
  if (!copy)
    return false;
  (*names)[(*count)++] = copy;
  return true;
}

static bool image_type_names_add_signature(char ***names, size_t *count,
                                           size_t *capacity,
                                           const char *signature) {
  if (!signature)
    return true;
  const char *cursor = signature;
  while (*cursor) {
    if (!isalpha((unsigned char)*cursor) && *cursor != '_') {
      cursor++;
      continue;
    }
    const char *start = cursor++;
    while (isalnum((unsigned char)*cursor) || *cursor == '_' || *cursor == '\'')
      cursor++;
    if (isupper((unsigned char)*start) &&
        !image_type_name_add(names, count, capacity, start,
                             (size_t)(cursor - start)))
      return false;
  }
  return true;
}

static Lisp image_value_for_opaque(void *opaque) {
  for (MonadImageValue *kept = active_image ? active_image->values : NULL; kept;
       kept = kept->next)
    if (kept == opaque)
      return lisp_own(kept->value);
  return NULL;
}

/* Documentation is compiler-owned binding metadata.  Glemax keeps only a
 * small presentation cache so the existing marginalia/object-space code can
 * query it without learning MonadC's internal environment representation. */
static bool image_sync_documentation(GlemaxMonadImage *image) {
  if (!image || !image->evaluator)
    return false;
  MonadControlBinding *records =
      calloc(MONAD_CONTROL_BINDING_MAX, sizeof(*records));
  if (!records)
    return false;
  uint32_t count = 0;
  bool truncated = false;
  char **type_names = NULL;
  size_t type_name_count = 0, type_name_capacity = 0;
  bool ok = monad_live_evaluator_bindings(
      image->evaluator, records, MONAD_CONTROL_BINDING_MAX, &count, &truncated);
  if (ok) {
    image_free_documentation(image);
    for (uint32_t i = 0; i < count; ++i) {
      if (!records[i].doc[0])
        continue;
      MonadDocumentation *entry = calloc(1, sizeof(*entry));
      if (!entry) {
        ok = false;
        break;
      }
      entry->name = strdup(records[i].name);
      entry->text = strdup(records[i].doc);
      if (!entry->name || !entry->text) {
        free(entry->name);
        free(entry->text);
        free(entry);
        ok = false;
        break;
      }
      entry->next = image->documentation;
      image->documentation = entry;
    }
    if (truncated)
      ok = false;
    else {
      for (MonadDocumentation *entry = image->documentation; entry;
           entry = entry->next)
        image->documentation_count++;
      image->documentation_names =
          image->documentation_count
              ? calloc(image->documentation_count,
                       sizeof(*image->documentation_names))
              : NULL;
      if (image->documentation_count && !image->documentation_names)
        ok = false;
      else {
        size_t index = 0;
        for (MonadDocumentation *entry = image->documentation; entry;
             entry = entry->next)
          image->documentation_names[index++] = entry->name;
        size_t function_count = 0;
        for (uint32_t i = 0; i < count; i++)
          if (records[i].kind == MONAD_CONTROL_BINDING_FUNCTION &&
              !(records[i].name[0] == '_' && records[i].name[1] == '_'))
            function_count++;
        image->function_names =
            function_count
                ? calloc(function_count, sizeof(*image->function_names))
                : NULL;
        if (function_count && !image->function_names)
          ok = false;
        else {
          for (uint32_t i = 0; i < count; i++) {
            if (records[i].kind != MONAD_CONTROL_BINDING_FUNCTION ||
                (records[i].name[0] == '_' && records[i].name[1] == '_'))
              continue;
            char *name = strdup(records[i].name);
            if (!name) {
              ok = false;
              break;
            }
            image->function_names[image->function_count++] = name;
          }
          if (ok && image->function_count > 1)
            qsort(image->function_names, image->function_count,
                  sizeof(*image->function_names), image_type_name_compare);
          size_t variable_count = 0;
          for (uint32_t i = 0; i < count; i++)
            if (records[i].kind == MONAD_CONTROL_BINDING_VAR &&
                !(records[i].name[0] == '_' && records[i].name[1] == '_'))
              variable_count++;
          image->variable_names =
              variable_count
                  ? calloc(variable_count, sizeof(*image->variable_names))
                  : NULL;
          if (variable_count && !image->variable_names)
            ok = false;
          for (uint32_t i = 0; ok && i < count; i++) {
            if (records[i].kind != MONAD_CONTROL_BINDING_VAR ||
                (records[i].name[0] == '_' && records[i].name[1] == '_'))
              continue;
            char *name = strdup(records[i].name);
            if (!name) {
              ok = false;
              break;
            }
            image->variable_names[image->variable_count++] = name;
          }
          for (uint32_t i = 0; ok && i < count; i++) {
            if ((records[i].kind == MONAD_CONTROL_BINDING_TYPE ||
                 records[i].kind == MONAD_CONTROL_BINDING_CONSTRUCTOR) &&
                !image_type_name_add(&type_names, &type_name_count,
                                     &type_name_capacity, records[i].name,
                                     strlen(records[i].name))) {
              ok = false;
              break;
            }
            if (!image_type_names_add_signature(&type_names, &type_name_count,
                                                &type_name_capacity,
                                                records[i].type)) {
              ok = false;
              break;
            }
          }
          if (ok) {
            if (type_name_count > 1)
              qsort(type_names, type_name_count, sizeof(*type_names),
                    image_type_name_compare);
            size_t unique = 0;
            for (size_t i = 0; i < type_name_count; i++) {
              if (unique &&
                  strcmp(type_names[unique - 1], type_names[i]) == 0) {
                free(type_names[i]);
                continue;
              }
              type_names[unique++] = type_names[i];
            }
            image->type_names = type_names;
            image->type_name_count = unique;
            type_names = NULL;
            image->documentation_dirty = false;
            image->documentation_generation++;
          }
        }
      }
    }
  }
  if (type_names) {
    for (size_t i = 0; i < type_name_count; i++)
      free(type_names[i]);
    free(type_names);
  }
  free(records);
  return ok;
}

static bool image_ensure_documentation(const GlemaxMonadImage *image) {
  if (!image || !image->documentation_dirty)
    return true;
  return image_sync_documentation((GlemaxMonadImage *)image);
}

/* The live evaluator invokes imported closure-ABI functions with a null
 * environment.  The runtime's call identity lets us recover the published
 * primitive here without allocating one native trampoline per command. */
static monad_value_t *wrap_runtime_closure(RuntimeValue *closure);
static RuntimeValue *lisp_to_runtime(Lisp value, unsigned depth);

static Lisp runtime_to_lisp(RuntimeValue *value, unsigned depth) {
  if (!value || depth > 128)
    return lisp_own(LISP_NIL);
  switch (value->type) {
  case RT_NIL:
    return lisp_own(LISP_NIL);
  case RT_INT:
    return lisp_int(value->data.int_val);
  case RT_BOOL:
    return lisp_bool(value->data.int_val != 0);
  case RT_FLOAT:
    return lisp_float(value->data.float_val);
  case RT_CHAR:
    return lisp_from_char((unsigned char)value->data.char_val);
  case RT_STRING:
    return lisp_string(value->data.string_val);
  case RT_SYMBOL:
    return lisp_symbol(value->data.symbol_val);
  case RT_KEYWORD:
    return lisp_keyword(value->data.keyword_val);
  case RT_LIST: {
    Lisp *items = NULL;
    size_t count = 0, capacity = 0;
    RuntimeValue *cursor = value;
    while (cursor && cursor->type == RT_LIST &&
           !rt_list_is_empty_list(cursor->data.list_val)) {
      if (count == capacity) {
        size_t next_capacity = capacity ? capacity * 2 : 16;
        Lisp *next = realloc(items, next_capacity * sizeof(*items));
        if (!next) {
          for (size_t i = 0; i < count; ++i)
            lisp_drop(&items[i]);
          free(items);
          return lisp_own(LISP_NIL);
        }
        items = next;
        capacity = next_capacity;
      }
      RuntimeList *list = cursor->data.list_val;
      items[count++] = runtime_to_lisp(rt_list_car(list), depth + 1);
      cursor = rt_list_cdr_value(list);
    }
    Lisp result = runtime_to_lisp(cursor, depth + 1);
    for (size_t i = count; i > 0; --i) {
      Lisp pair = lisp_cons(items[i - 1], result);
      lisp_drop(&items[i - 1]);
      lisp_drop(&result);
      result = pair;
    }
    free(items);
    return result;
  }
  case RT_ARRAY: {
    Lisp result = lisp_own(LISP_NIL);
    for (size_t i = value->data.array_val.length; i > 0; --i) {
      Lisp item =
          runtime_to_lisp(value->data.array_val.elements[i - 1], depth + 1);
      Lisp cell = lisp_cons(item, result);
      lisp_drop(&item);
      lisp_drop(&result);
      result = cell;
    }
    return result;
  }
  case RT_OPAQUE: {
    Lisp kept = image_value_for_opaque(value->data.opaque_val);
    if (kept)
      return kept;
    return lisp_intern_host_ref("monad-runtime-opaque", value->data.opaque_val,
                                1);
  }
  case RT_CLOSURE: {
    monad_value_t *procedure = wrap_runtime_closure(value);
    return procedure ? procedure : lisp_own(LISP_NIL);
  }
  default:
    return lisp_own(LISP_NIL);
  }
}

/* A Lisp procedure which comes from a RuntimeValue closure must remain
 * callable when it is assigned through the object-space compatibility API.
 * Converting it to the old truthy fallback (integer 1) loses the callable
 * value and is especially visible in `(setq timer callback)`.  Keep the
 * procedure in image-owned storage and expose a normal RuntimeValue closure
 * whose ABI converts arguments/results at the one host boundary. */
static RuntimeValue *call_lisp_procedure(void *environment, int argc,
                                         RuntimeValue **argv) {
  MonadImageValue *kept = (MonadImageValue *)environment;
  if (!kept || !kept->value || argc < 0)
    return rt_value_nil();
  if (kept->value == image_quarantined_lisp_callback)
    return rt_value_nil();
  if (image_callback_depth >= IMAGE_CALLBACK_MAX_DEPTH) {
    if (!image_callback_reporting) {
      image_callback_reporting = true;
      image_quarantined_lisp_callback = kept->value;
      const char *name = NULL;
      size_t minimum = 0, maximum = 0;
      monad_error_t info_error = {0};
      (void)monad_value_procedure_info(kept->value, &name, &minimum, &maximum,
                                       &info_error);
      char detail[384];
      snprintf(detail, sizeof(detail),
               "callback recursion exceeded 32 Monad/C bridge crossings; "
               "disabled repeating procedure %s",
               name && *name ? name : "<anonymous>");
      lisp_report_runtime_callback_error("Monad host callback", detail);
    }
    return rt_value_nil();
  }
  image_callback_depth++;
  Lisp *arguments = argc ? calloc((size_t)argc, sizeof(*arguments)) : NULL;
  if (argc && !arguments) {
    image_callback_depth--;
    if (image_callback_depth == 0)
      image_callback_reporting = false;
    lisp_report_runtime_callback_error(
        "Monad host callback",
        "out of memory while converting callback arguments");
    return rt_value_nil();
  }
  for (int i = 0; i < argc; ++i)
    arguments[i] = runtime_to_lisp(argv[i], 0);
  Lisp result = LISP_NIL;
  char *call_error = lisp_call_protected(kept->value, (size_t)argc,
                                         (const Lisp *)arguments, &result);
  for (int i = 0; i < argc; ++i)
    lisp_drop(&arguments[i]);
  free(arguments);
  if (call_error) {
    size_t actual = 0, minimum = 0, maximum = 0;
    if (lisp_take_call_arity_diagnostic(&actual, &minimum, &maximum)) {
      const char *name = NULL;
      size_t declared_minimum = 0, declared_maximum = 0;
      monad_error_t info_error = {0};
      (void)monad_value_procedure_info(kept->value, &name, &declared_minimum,
                                       &declared_maximum, &info_error);
      remember_primitive_arity_error(name, actual, minimum, maximum,
                                     maximum != SIZE_MAX);
    } else {
      lisp_report_runtime_callback_error("Monad host callback", call_error);
    }
    free(call_error);
    lisp_drop(&result);
    result = lisp_own(LISP_NIL);
  }
  RuntimeValue *returned = lisp_to_runtime(result, 0);
  lisp_drop(&result);
  image_callback_depth--;
  if (image_callback_depth == 0)
    image_callback_reporting = false;
  return returned ? returned : rt_value_nil();
}

static RuntimeValue *lisp_to_runtime(Lisp value, unsigned depth) {
  if (!value || depth > 128 || lisp_nil_p(value))
    return rt_value_nil();
  if (monad_value_kind(value) == MONAD_VALUE_BOOL)
    return rt_value_bool(monad_value_is_true(value));
  if (lisp_is_int(value))
    return rt_value_int(lisp_c_int(value));
  if (lisp_is_float(value))
    return rt_value_float(lisp_c_double(value));
  if (lisp_is_string(value))
    return rt_value_string(lisp_c_string(value));
  if (lisp_is_symbol(value))
    return rt_value_symbol(lisp_symbol_name(value));
  if (lisp_is_procedure(value)) {
    MonadImageValue *kept = image_keep_value(active_image, value);
    if (!kept)
      return rt_value_nil();
    const char *name = NULL;
    size_t minimum = 0, maximum = 0;
    monad_error_t error = {0};
    (void)monad_value_procedure_info(value, &name, &minimum, &maximum, &error);
    int arity = maximum != SIZE_MAX ? (int)maximum : (int)minimum;
    return rt_value_closure_with_context_named(
        (void *)call_lisp_procedure, kept, arity,
        name && *name ? name : "<lisp-procedure>");
  }
  if (lisp_is_cons(value)) {
    Lisp *cars = NULL;
    size_t count = 0, capacity = 0;
    Lisp cursor = lisp_own(value);
    while (lisp_is_cons(cursor)) {
      Lisp car = lisp_car(cursor);
      if (count == capacity) {
        size_t next_capacity = capacity ? capacity * 2 : 8;
        Lisp *next = realloc(cars, next_capacity * sizeof(*cars));
        if (!next) {
          lisp_drop(&car);
          for (size_t i = 0; i < count; ++i)
            lisp_drop(&cars[i]);
          free(cars);
          lisp_drop(&cursor);
          return rt_value_nil();
        }
        cars = next;
        capacity = next_capacity;
      }
      cars[count++] = car;
      Lisp next = lisp_cdr(cursor);
      lisp_drop(&cursor);
      cursor = next;
    }
    RuntimeValue *tail = lisp_to_runtime(cursor, depth + 1);
    lisp_drop(&cursor);
    while (count) {
      Lisp car = cars[--count];
      RuntimeValue *head = lisp_to_runtime(car, depth + 1);
      tail = rt_value_cons(head, tail);
      lisp_drop(&car);
    }
    free(cars);
    return tail;
  }
  if (lisp_is_host_ref(value, NULL)) {
    MonadImageValue *kept = image_keep_value(active_image, value);
    return kept ? rt_value_opaque(kept) : rt_value_nil();
  }
  /* Unknown truthy dynamic objects remain an integer truth value only at
   * this final compatibility fallback; canonical booleans took RT_BOOL
   * above, preserving integer 0/1 as integers. */
  return rt_value_int(lisp_true_p(value) ? 1 : 0);
}

bool glemax_monad_image_binding_value(GlemaxMonadImage *image, const char *name,
                                      Lisp *value) {
  if (!image || !image->evaluator || !name || !*name || !value)
    return false;
  RuntimeValue *runtime_value = NULL;
  if (!monad_live_evaluator_binding_value(image->evaluator, name,
                                          &runtime_value) ||
      !runtime_value)
    return false;
  Lisp converted = runtime_to_lisp(runtime_value, 0);
  if (!converted)
    return false;
  *value = converted;
  return true;
}

bool glemax_monad_image_binding_set(GlemaxMonadImage *image, const char *name,
                                    Lisp value) {
  if (!image || !image->evaluator || !name || !*name || !value)
    return false;
  RuntimeValue *runtime_value = lisp_to_runtime(value, 0);
  if (!runtime_value)
    return false;
  if (monad_live_evaluator_binding_set(image->evaluator, name, runtime_value))
    return true;
  /* Runtime values are arena-owned for the normal live image; releasing a
   * failed conversion is still the correct API hygiene for heap payloads. */
  rt_value_free(runtime_value);
  return false;
}

Lisp glemax_monad_image_rehome_value(GlemaxMonadImage *image, Lisp value) {
  if (!image || !value)
    return NULL;
  /* Route the copy through the same runtime bridge used for image
   * bindings.  runtime_to_lisp constructs the result in the editor's
   * current object space, making it safe for C-owned alists. */
  RuntimeValue *runtime_value = lisp_to_runtime(value, 0);
  if (!runtime_value)
    return NULL;
  return runtime_to_lisp(runtime_value, 0);
}

bool glemax_monad_image_binding_scalar(GlemaxMonadImage *image,
                                       const char *name, const void **address,
                                       size_t *size, int *kind) {
  if (!image || !image->evaluator || !name || !address || !size || !kind)
    return false;
  MonadLiveScalarKind scalar_kind = MONAD_LIVE_SCALAR_NONE;
  bool ok = monad_live_evaluator_binding_scalar(image->evaluator, name, address,
                                                size, &scalar_kind);
  if (ok)
    *kind = (int)scalar_kind;
  return ok;
}

bool glemax_monad_image_binding_exists(GlemaxMonadImage *image,
                                       const char *name) {
  if (!image || !image->evaluator || !name || !*name)
    return false;
  binding_enumeration_count++;
  MonadControlBinding *records =
      calloc(MONAD_CONTROL_BINDING_MAX, sizeof(*records));
  if (!records)
    return false;
  uint32_t count = 0;
  bool truncated = false;
  bool ok = monad_live_evaluator_bindings(
      image->evaluator, records, MONAD_CONTROL_BINDING_MAX, &count, &truncated);
  bool found = false;
  if (ok) {
    for (uint32_t i = 0; i < count; ++i) {
      if (strcmp(records[i].name, name) == 0) {
        found = true;
        break;
      }
    }
  }
  free(records);
  return found;
}

bool glemax_monad_image_binding_is_bound_fast(GlemaxMonadImage *image,
                                              const char *name) {
  if (!image || !image->evaluator || !name || !*name)
    return false;
  RuntimeValue *value = NULL;
  return monad_live_evaluator_binding_value(image->evaluator, name, &value) &&
         value != NULL;
}

void glemax_monad_image_reset_binding_enumeration_count(void) {
  binding_enumeration_count = 0;
}

uint64_t glemax_monad_image_binding_enumeration_count(void) {
  return binding_enumeration_count;
}

/* A live Monad closure is a runtime value, not an object-space procedure.
 * Wrap it at the boundary so the rest of the editor — especially Obsidian's
 * keymap — only ever stores the stable embeddable procedure type. */
static monad_status_t
call_runtime_closure(monad_object_space_t *space, size_t argc,
                     monad_value_t *const *argv, monad_value_t **result,
                     void *context, monad_error_t *error) {
  RuntimeValue *closure = context;
  if (!closure || closure->type != RT_CLOSURE || !result)
    return MONAD_ERROR_INVALID_ARGUMENT;

  if (image_callback_is_quarantined(closure)) {
    *result = lisp_own(LISP_NIL);
    if (error) {
      error->status = MONAD_OK;
      error->message = NULL;
    }
    return MONAD_OK;
  }

  /* Dynamic procedures that call an imported host primitive can re-enter
   * this exact closure callback without passing through call_lisp_procedure
   * (the compiler may recurse directly on its RuntimeValue closure). */
  if (image_callback_depth >= IMAGE_CALLBACK_MAX_DEPTH) {
    if (!image_callback_reporting) {
      image_callback_reporting = true;
      image_report_callback_recursion(closure);
    }
    *result = lisp_own(LISP_NIL);
    if (error) {
      error->status = MONAD_OK;
      error->message = NULL;
    }
    return MONAD_OK;
  }
  image_callback_stack[image_callback_depth] = closure;
  image_callback_depth++;

  RuntimeValue **runtime_args =
      argc ? calloc(argc, sizeof(*runtime_args)) : NULL;
  if (argc && !runtime_args) {
    image_callback_stack[image_callback_depth - 1] = NULL;
    image_callback_depth--;
    if (image_callback_depth == 0)
      image_callback_reporting = false;
    return MONAD_ERROR_OUT_OF_MEMORY;
  }
  for (size_t i = 0; i < argc; ++i)
    runtime_args[i] = lisp_to_runtime(argv[i], 0);

  RuntimeValue *returned = NULL;
  if (!monad_live_evaluator_call_closure_guarded(active_image->evaluator,
                                                 closure, (int)argc,
                                                 runtime_args, &returned)) {
    free(runtime_args);
    image_callback_stack[image_callback_depth - 1] = NULL;
    image_callback_depth--;
    if (image_callback_depth == 0)
      image_callback_reporting = false;
    if (error) {
      error->status = MONAD_ERROR_INTERNAL;
      error->message =
          monad_live_evaluator_last_diagnostic(active_image->evaluator);
    }
    return MONAD_ERROR_INTERNAL;
  }
  Lisp converted = runtime_to_lisp(returned, 0);
  free(runtime_args);
  if (!converted) {
    image_callback_stack[image_callback_depth - 1] = NULL;
    image_callback_depth--;
    if (image_callback_depth == 0)
      image_callback_reporting = false;
    if (error) {
      error->status = MONAD_ERROR_OUT_OF_MEMORY;
      error->message = "could not convert Monad closure result";
    }
    return MONAD_ERROR_OUT_OF_MEMORY;
  }
  *result = converted;
  image_callback_stack[image_callback_depth - 1] = NULL;
  image_callback_depth--;
  if (image_callback_depth == 0)
    image_callback_reporting = false;
  (void)space;
  return MONAD_OK;
}

static monad_value_t *wrap_runtime_closure(RuntimeValue *closure) {
  if (!closure || closure->type != RT_CLOSURE || !closure->data.closure_val)
    return NULL;
  monad_dynamic_procedure_descriptor_t descriptor;
  monad_dynamic_procedure_descriptor_init(&descriptor);
  descriptor.name = closure->data.closure_val->name
                        ? closure->data.closure_val->name
                        : "<monad-closure>";
  descriptor.minimum_arity = (size_t)closure->data.closure_val->arity;
  descriptor.maximum_arity = (size_t)closure->data.closure_val->arity;
  descriptor.function = call_runtime_closure;
  descriptor.context = closure;
  monad_value_t *procedure = NULL;
  monad_error_t error = {0};
  if (monad_value_make_procedure(lisp_space(), &descriptor, &procedure,
                                 &error) != MONAD_OK) {
    return NULL;
  }
  return procedure;
}

static RuntimeValue *published_primitive_call(void *environment, int argc,
                                              RuntimeValue **argv) {
  if (active_image)
    ++active_image->primitive_call_count;
  PublishedPrimitive *primitive = environment;
  if (!primitive && active_image) {
    RuntimeValue *closure = rt_current_call_closure();
    const char *name =
        closure && closure->type == RT_CLOSURE && closure->data.closure_val
            ? closure->data.closure_val->name
            : NULL;
    for (PublishedPrimitive *candidate = active_image->primitives; candidate;
         candidate = candidate->next) {
      if (name && strcmp(candidate->name, name) == 0) {
        primitive = candidate;
        break;
      }
    }
  }
  if (!primitive)
    return rt_value_nil();
  if (argc < primitive->required ||
      (!primitive->rest && argc > primitive->required + primitive->optional)) {
    remember_primitive_arity_error(
        primitive->name, argc < 0 ? 0 : (size_t)argc,
        (size_t)primitive->required,
        primitive->rest ? 0
                        : (size_t)(primitive->required + primitive->optional),
        !primitive->rest);
    return rt_value_nil();
  }

  /* keymap-global-set is the crossing point between the persistent Monad
   * image and Obsidian.  Preserve a live Monad closure instead of reducing
   * it to the generic truth-value fallback used by ordinary C primitives. */
  if (strcmp(primitive->name, "keymap-global-set") == 0 && argc == 2 &&
      argv[0] && argv[0]->type == RT_STRING && argv[1] &&
      argv[1]->type == RT_CLOSURE) {
    /* A Monad image reference to an editor primitive is a live closure,
     * but wrapping that closure using its runtime arity loses the
     * primitive's optional prefix argument.  Recover the object-space
     * procedure already registered by the C bootstrap when the closure
     * name names one of those primitives. */
    monad_value_t *procedure = NULL;
    const char *closure_name =
        argv[1]->data.closure_val ? argv[1]->data.closure_val->name : NULL;
    if (closure_name && *closure_name) {
      bool found = false;
      Lisp native = lisp_lookup(closure_name, &found);
      if (found && lisp_is_procedure(native))
        procedure = native;
      else
        lisp_drop(&native);
    }
    if (!procedure)
      procedure = wrap_runtime_closure(argv[1]);
    bool bound = false;
    if (procedure) {
      bound = lisp_keymap_bind_monad_value(argv[0]->data.string_val, procedure);
      monad_value_release(procedure);
    }
    return rt_value_int(bound ? 1 : 0);
  }

  /* Host objects must survive a round trip through the persistent live
   * image.  The generic primitive adapter intentionally erases unknown
   * return values, which turns a keymap/hash-table foreign object into an
   * integer or nil when a later form reads the global.  Keep the object in
   * the image-owned table and publish an opaque token for these constructors
   * so runtime_to_lisp can recover the original foreign value exactly. */
  if (argc == 0 && (strcmp(primitive->name, "make-sparse-keymap") == 0 ||
                    strcmp(primitive->name, "make-hash-table") == 0)) {
    Lisp result =
        lisp_call_c_primitive(primitive->procedure, primitive->required,
                              primitive->optional, primitive->rest, 0, NULL);
    MonadImageValue *kept = image_keep_value(active_image, result);
    lisp_drop(&result);
    return kept ? rt_value_opaque(kept) : rt_value_nil();
  }

  size_t count = argc > 0 ? (size_t)argc : 0;
  Lisp *arguments = count ? calloc(count, sizeof(*arguments)) : NULL;
  if (count && !arguments)
    return rt_value_nil();
  for (size_t i = 0; i < count; ++i)
    arguments[i] = runtime_to_lisp(argv[i], 0);

  /* Monad represents a variadic foreign procedure with one typed list
   * parameter for its rest arguments.  The editor's compatibility
   * callbacks, however, use the traditional `(required ...rest)` ABI and
   * expect the plist/items to be individual arguments.  Normalize that
   * representation once at the image boundary so every variadic C
   * primitive gets the same Scheme calling convention. */
  size_t argument_count = count;
  /* The compiler currently materializes omitted optional arguments as nil
   * in the closure ABI.  Preserve the legacy primitive contract for the
   * one optional argument of set-marker: nil here means "omitted" (the
   * explicit detach operation is represented by a false marker position). */
  if (strcmp(primitive->name, "set-marker") == 0 &&
      argument_count == (size_t)primitive->required + 1 &&
      arguments[primitive->required] &&
      lisp_nil_p(arguments[primitive->required]))
    argument_count = (size_t)primitive->required;
  /* A typed rest parameter is normally one RuntimeList value, but a
   * one-argument call such as `(run-hooks 'post-command-hook)' arrives as
   * the atom itself.  Only flatten an actual list; preserving atoms here is
   * what lets zero-required variadic editor primitives see their first
   * argument instead of silently receiving an empty rest list. */
  if (primitive->rest && count == (size_t)primitive->required + 1 &&
      lisp_is_cons(arguments[primitive->required])) {
    LispVec rest = {0};
    lisp_list_to_vec(arguments[primitive->required], &rest);
    lisp_drop(&arguments[primitive->required]);

    size_t flattened_count = (size_t)primitive->required + rest.count;
    Lisp *flattened =
        flattened_count ? calloc(flattened_count, sizeof(*flattened)) : NULL;
    if (flattened_count && !flattened) {
      lisp_vec_free(&rest);
      for (size_t i = 0; i < count; ++i)
        lisp_drop(&arguments[i]);
      free(arguments);
      return rt_value_nil();
    }
    for (size_t i = 0; i < (size_t)primitive->required; ++i) {
      flattened[i] = arguments[i];
      arguments[i] = NULL;
    }
    for (size_t i = 0; i < rest.count; ++i) {
      flattened[(size_t)primitive->required + i] = rest.items[i];
      rest.items[i] = NULL;
    }
    lisp_vec_free(&rest);
    free(arguments);
    arguments = flattened;
    argument_count = flattened_count;
  }

  Lisp result = LISP_NIL;
  char *failure = NULL;
  LISP_PROTECT(
      primitive_frame,
      {
        if (strcmp(primitive->name, "custom-theme-set-faces") == 0)
          result = lisp_custom_theme_set_faces_values(argument_count,
                                                      (const Lisp *)arguments);
        else
          result = lisp_call_c_primitive(
              primitive->procedure, primitive->required, primitive->optional,
              primitive->rest, argument_count, (const Lisp *)arguments);
      },
      { failure = lisp_take_error(); });
  RuntimeValue *returned = failure ? NULL : lisp_to_runtime(result, 0);
  lisp_drop(&result);
  for (size_t i = 0; i < argument_count; ++i)
    lisp_drop(&arguments[i]);
  free(arguments);
  if (failure) {
    /* Release every owned host argument before entering the compiler's
     * language-error guard. A host longjmp must not skip its scope. */
    char diagnostic[4096];
    snprintf(diagnostic, sizeof(diagnostic), "%s", failure);
    free(failure);
    monad_live_evaluator_raise_language_error(diagnostic);
    return rt_value_nil();
  }
  return returned;
}

static bool primitive_returns_int(const char *name) {
  static const char *const names[] = {"buffer-size-current",
                                      "buffer-size",
                                      "point",
                                      "point-min",
                                      "point-max",
                                      "mark",
                                      "current-column",
                                      "line-beginning-position",
                                      "line-end-position",
                                      "string-length",
                                      "list-length",
                                      "string-index",
                                      "string-rindex",
                                      "string-position",
                                      "face-id-from-name",
                                      "face-id-at-position",
                                      NULL};
  for (size_t i = 0; names[i]; ++i)
    if (strcmp(name, names[i]) == 0)
      return true;
  return false;
}

static bool primitive_returns_char(const char *name) {
  return name && strcmp(name, "string-ref") == 0;
}

static bool primitive_returns_float(const char *name) {
  return name && (strcmp(name, "monotonic-time") == 0 ||
                  strcmp(name, "timer-last-activity-time") == 0);
}

static bool primitive_returns_bool(const char *name) {
  static const char *const names[] = {"Boolean?",
                                      "Char?",
                                      "Number?",
                                      "String?",
                                      "buffer-live-p",
                                      "buffer?",
                                      "commandp",
                                      "eof-object?",
                                      "file-directory?",
                                      "file-exists?",
                                      "input-port?",
                                      "keymap?",
                                      "local-variable-if-set?",
                                      "local-variable?",
                                      "mark-active?",
                                      "minibuffer-window?",
                                      "minor-mode-active?",
                                      "nil?",
                                      "pair?",
                                      "procedure?",
                                      "symbol?",
                                      "treesit-available?",
                                      "treesit-language-available?",
                                      "variable-bound?",
                                      "window-live-p",
                                      "window?",
                                      "eob?",
                                      "bob?",
                                      "string-ci=?",
                                      "string-prefix?",
                                      "string-prefix-ci?",
                                      "string-suffix?",
                                      "string=?",
                                      "string<?",
                                      "char-or-string?",
                                      "char-ci=?",
                                      "char<?",
                                      "char=?",
                                      "defined?",
                                      "keymap-overriding-binding-seen?",
                                      NULL};
  for (size_t i = 0; names[i]; ++i)
    if (strcmp(name, names[i]) == 0)
      return true;
  return false;
}

static char *serialize_host_scheme(Type *type, int quantified_count) {
  char *body = qtt_type_serialize(type);
  if (!body)
    return NULL;
  uint64_t fingerprint = UINT64_C(1469598103934665603);
  for (const unsigned char *p = (const unsigned char *)body; *p; ++p) {
    fingerprint ^= *p;
    fingerprint *= UINT64_C(1099511628211);
  }
  if (!fingerprint)
    fingerprint = 1;
  size_t size = strlen(body) + 96;
  char *serialized = malloc(size);
  if (serialized)
    snprintf(serialized, size, "monad-hm-scheme-v1|%016llx|%d|%s",
             (unsigned long long)fingerprint, quantified_count, body);
  free(body);
  return serialized;
}

static char *primitive_scheme(const char *name, int required, int optional,
                              int rest) {
  Type *type = type_fn_builtin(required, optional, rest != 0);
  if (!type)
    return NULL;
  int parameter_count = type->param_count;
  for (int i = 0; i < parameter_count; ++i) {
    type_free(type->params[i].type);
    type->params[i].type = type_var(i);
  }
  type_free(type->return_type);
  type->return_type = NULL;
  if (required == 1 && optional == 0 && !rest &&
      strcmp(name, "string->symbol") == 0) {
    type_free(type->params[0].type);
    type->params[0].type = type_string();
    type->return_type = type_symbol();
  } else if (required == 1 && optional == 0 && !rest &&
             strcmp(name, "symbol->string") == 0) {
    type_free(type->params[0].type);
    type->params[0].type = type_symbol();
    type->return_type = type_string();
  } else {
    type->return_type = primitive_returns_int(name)     ? type_int()
                        : primitive_returns_char(name)  ? type_char()
                        : primitive_returns_float(name) ? type_float()
                        : primitive_returns_bool(name)
                            ? type_bool()
                            : type_var(parameter_count);
  }
  char *scheme = serialize_host_scheme(type, parameter_count + 1);
  type_free(type);
  return scheme;
}

bool glemax_monad_image_publish_i64_query(GlemaxMonadImage *image,
                                          const char *name,
                                          int64_t (*query)(void)) {
  if (!image || !image->evaluator || !name || !*name || !query)
    return false;
  Type *type = type_fn_builtin(0, 0, false);
  if (!type)
    return false;
  type_free(type->return_type);
  type->return_type = type_int();
  char *scheme = serialize_host_scheme(type, 0);
  type_free(type);
  if (!scheme)
    return false;
  char symbol[96];
  snprintf(symbol, sizeof(symbol), "__glemax_native_query_%lu",
           ++image->sequence);
  bool ok = monad_live_evaluator_function(image->evaluator, name, symbol,
                                          scheme, (void *)query, false);
  free(scheme);
  if (ok)
    image_mark_documentation_dirty(image);
  return ok;
}

void glemax_monad_image_reset_primitive_call_count(GlemaxMonadImage *image) {
  if (image)
    image->primitive_call_count = 0;
}

uint64_t
glemax_monad_image_primitive_call_count(const GlemaxMonadImage *image) {
  return image ? image->primitive_call_count : 0;
}

GlemaxMonadImage *glemax_monad_image_open(void) {
  GlemaxMonadImage *image = calloc(1, sizeof(*image));
  if (!image)
    return NULL;
  image->evaluator = monad_live_evaluator_create();
  if (!image->evaluator) {
    free(image);
    return NULL;
  }
  image_callback_depth = 0;
  image_callback_reporting = false;
  memset(image_callback_stack, 0, sizeof(image_callback_stack));
  image_quarantined_callback_fn = NULL;
  image_quarantined_lisp_callback = NULL;
  active_image = image;
  return image;
}

void glemax_monad_image_close(GlemaxMonadImage *image) {
  if (!image)
    return;
  if (active_image == image)
    active_image = NULL;
  image_callback_depth = 0;
  image_callback_reporting = false;
  memset(image_callback_stack, 0, sizeof(image_callback_stack));
  image_quarantined_callback_fn = NULL;
  image_quarantined_lisp_callback = NULL;
  monad_live_evaluator_destroy(image->evaluator);
  while (image->values) {
    MonadImageValue *kept = image->values;
    image->values = kept->next;
    lisp_drop(&kept->value);
    free(kept);
  }
  while (image->primitives) {
    PublishedPrimitive *primitive = image->primitives;
    image->primitives = primitive->next;
    free(primitive->name);
    free(primitive);
  }
  image_free_documentation(image);
  free(image);
}

const char *glemax_monad_image_documentation(const GlemaxMonadImage *image,
                                             const char *name) {
  (void)image_ensure_documentation(image);
  MonadDocumentation *entry = image_find_documentation(image, name);
  return entry ? entry->text : NULL;
}

size_t glemax_monad_image_documentation_count(const GlemaxMonadImage *image) {
  (void)image_ensure_documentation(image);
  return image ? image->documentation_count : 0;
}

uint64_t
glemax_monad_image_documentation_generation(const GlemaxMonadImage *image) {
  (void)image_ensure_documentation(image);
  return image ? image->documentation_generation : 0;
}

const char *glemax_monad_image_documentation_name(const GlemaxMonadImage *image,
                                                  size_t index) {
  (void)image_ensure_documentation(image);
  return image && index < image->documentation_count
             ? image->documentation_names[index]
             : NULL;
}

size_t glemax_monad_image_function_count(const GlemaxMonadImage *image) {
  (void)image_ensure_documentation(image);
  return image ? image->function_count : 0;
}

const char *glemax_monad_image_function_name(const GlemaxMonadImage *image,
                                             size_t index) {
  (void)image_ensure_documentation(image);
  return image && index < image->function_count ? image->function_names[index]
                                                : NULL;
}

size_t glemax_monad_image_variable_count(const GlemaxMonadImage *image) {
  (void)image_ensure_documentation(image);
  return image ? image->variable_count : 0;
}

const char *glemax_monad_image_variable_name(const GlemaxMonadImage *image,
                                             size_t index) {
  (void)image_ensure_documentation(image);
  return image && index < image->variable_count ? image->variable_names[index]
                                                : NULL;
}

size_t glemax_monad_image_type_name_count(const GlemaxMonadImage *image) {
  (void)image_ensure_documentation(image);
  return image ? image->type_name_count : 0;
}

const char *glemax_monad_image_type_name(const GlemaxMonadImage *image,
                                         size_t index) {
  (void)image_ensure_documentation(image);
  return image && index < image->type_name_count ? image->type_names[index]
                                                 : NULL;
}

bool glemax_monad_image_definition_info(GlemaxMonadImage *image,
                                        const char *name,
                                        GlemaxMonadDefinitionInfo *info) {
  if (info)
    *info = (GlemaxMonadDefinitionInfo){0};
  if (!image || !name || !info)
    return false;
  MonadLiveDefinitionInfo live = {0};
  if (!monad_live_evaluator_definition_info(image->evaluator, name, &live))
    return false;
  info->found = true;
  snprintf(info->type_signature, sizeof(info->type_signature), "%s",
           live.type_signature);
  if (live.source_name && *live.source_name && live.line > 0) {
    snprintf(info->source_name, sizeof(info->source_name), "%s",
             live.source_name);
    info->line = live.line;
    info->column = live.column;
    info->has_source = info->source_name[0] != '\0';
  }

  size_t used =
      (size_t)snprintf(info->signature, sizeof(info->signature), "(%s", name);
  if (used >= sizeof(info->signature))
    used = sizeof(info->signature) - 1;
  size_t count = live.parameter_count;
  bool has_named_rest = false;
  for (size_t i = 0; i < count && used + 2 < sizeof(info->signature); ++i) {
    bool is_rest = live.parameter_is_rest[i];
    if (!is_rest && live.minimum_arity >= 0 &&
        i == (size_t)live.minimum_arity && i < count) {
      int n = snprintf(info->signature + used, sizeof(info->signature) - used,
                       " &optional");
      if (n < 0 || (size_t)n >= sizeof(info->signature) - used)
        break;
      used += (size_t)n;
    }
    const char *parameter = live.parameter_names[i];
    if (!parameter || !*parameter)
      parameter = "ARG";
    int n = snprintf(info->signature + used, sizeof(info->signature) - used,
                     is_rest ? " &rest %s" : " %s", parameter);
    if (n < 0 || (size_t)n >= sizeof(info->signature) - used)
      break;
    used += (size_t)n;
    has_named_rest = has_named_rest || is_rest;
  }
  if (live.maximum_arity < 0 && !has_named_rest &&
      used + 13 < sizeof(info->signature)) {
    int n = snprintf(info->signature + used, sizeof(info->signature) - used,
                     " &rest ARGS");
    if (n > 0 && (size_t)n < sizeof(info->signature) - used)
      used += (size_t)n;
  }
  if (used + 2 < sizeof(info->signature)) {
    info->signature[used++] = ')';
    info->signature[used] = '\0';
    info->has_signature = live.parameter_count > 0 ||
                          (live.minimum_arity == 0 && live.maximum_arity == 0);
  }
  return image;
}

bool glemax_monad_image_eval(GlemaxMonadImage *image, const char *source) {
  if (!image || !image->evaluator || !source)
    return false;
  bool ok = monad_live_evaluator_run(image->evaluator, source);
  if (ok)
    image_mark_documentation_dirty(image);
  return ok;
}

bool glemax_monad_image_eval_quiet(GlemaxMonadImage *image,
                                   const char *source) {
  if (!image || !image->evaluator || !source)
    return false;
  bool ok = monad_live_evaluator_run_quiet(image->evaluator, source);
  if (ok)
    image_mark_documentation_dirty(image);
  return ok;
}

const char *glemax_monad_image_last_diagnostic(const GlemaxMonadImage *image) {
  return image && image->evaluator
             ? monad_live_evaluator_last_diagnostic(image->evaluator)
             : NULL;
}

const monad_compiler_diagnostic_t *
glemax_monad_image_diagnostic(const GlemaxMonadImage *image) {
  return image ? monad_live_evaluator_diagnostic(image->evaluator) : NULL;
}
const char *
glemax_monad_image_diagnostic_output(const GlemaxMonadImage *image) {
  return image ? monad_live_evaluator_diagnostic_output(image->evaluator)
               : NULL;
}

static void image_report_failure(const char *path, const char *form,
                                 const char *detail) {
  char name[128] = "anonymous form";
  char form_line[2048];
  if (form && sscanf(form, "(define (%127[^ \t()]", name) == 1)
    snprintf(form_line, sizeof(form_line), "definition `%s`", name);
  else
    snprintf(form_line, sizeof(form_line), "%s", form ? form : name);

  size_t needed = (size_t)snprintf(
      NULL, 0,
      "Monad module load failed\n"
      "  file: %s\n"
      "  form: %s\n"
      "  status: failed\n"
      "  detail: %s\n"
      "  hint: resolve the first diagnostic before loading this module",
      path ? path : "<image>", form_line,
      detail ? detail : "Monad compiler or runtime rejected the form");
  char *report = malloc(needed + 1);
  if (!report)
    return;
  snprintf(report, needed + 1,
           "Monad module load failed\n"
           "  file: %s\n"
           "  form: %s\n"
           "  status: failed\n"
           "  detail: %s\n"
           "  hint: resolve the first diagnostic before loading this module",
           path ? path : "<image>", form_line,
           detail ? detail : "Monad compiler or runtime rejected the form");

  /* The built-in `error' face is available during startup, before migrated
   * .mon libraries have had a chance to define their presentation faces.
   * message_with_text_property writes the same styled entry to the echo
   * area and *Messages*, and in batch mode mirrors it to stderr. */
  if (lisp_core_is_booted()) {
    message_with_text_property(report, lisp_from_utf8_symbol("face"),
                               lisp_from_utf8_symbol("error"));
  } else {
    fprintf(stderr, "%s\n", report);
  }
  free(report);
}

static bool eval_monad_file_form(GlemaxMonadImage *image, const char *path,
                                 const char *source, const char *begin,
                                 const char *end) {
  while (begin < end &&
         (*begin == ' ' || *begin == '\t' || *begin == '\r' || *begin == '\n'))
    begin++;
  while (end > begin && (end[-1] == ' ' || end[-1] == '\t' || end[-1] == '\r' ||
                         end[-1] == '\n'))
    end--;
  if (begin == end)
    return true;

  /* The compiler owns source locations. Submit the real line/column
   * origin as whitespace so its parser records file coordinates, rather
   * than patching reflected locations in the editor after compilation. */
  size_t lines = 0, column = 0;
  for (const char *scan = source; scan < begin; scan++) {
    if (*scan == '\n') {
      lines++;
      column = 0;
    } else
      column++;
  }
  size_t prefix = lines + column;
  size_t length = (size_t)(end - begin);
  if (prefix > SIZE_MAX - length - 1)
    return false;
  char *form = malloc(prefix + length + 1);
  if (!form)
    return false;
  /* Preserve the exact source span.  In particular, replacing newlines
   * with spaces changes `;;` from a line comment into a comment covering
   * the remainder of a multiline form. */
  memset(form, '\n', lines);
  memset(form + lines, ' ', column);
  memcpy(form + prefix, begin, length);
  form[prefix + length] = '\0';
  bool profile_form = getenv("GLEMAX_MODULE_FORM_TIMINGS") != NULL;
  struct timespec started = {0};
  if (profile_form) {
    clock_gettime(CLOCK_MONOTONIC, &started);
    fprintf(stderr, "[glemax-form] begin %s:%zu\n", path ? path : "<image>",
            lines + 1);
  }
  bool ok = monad_live_evaluator_run_named_quiet(image->evaluator, form,
                                                 path ? path : "<image>");
  if (profile_form) {
    struct timespec ended;
    clock_gettime(CLOCK_MONOTONIC, &ended);
    double elapsed = (double)(ended.tv_sec - started.tv_sec) +
                     (double)(ended.tv_nsec - started.tv_nsec) / 1e9;
    fprintf(stderr, "[glemax-form] end %s:%zu elapsed=%.3fs %s\n",
            path ? path : "<image>", lines + 1, elapsed, ok ? "ok" : "failed");
  }
  if (!ok) {
    const char *detail = monad_live_evaluator_last_diagnostic(image->evaluator);
    image_report_failure(path, form, detail);
    lisp_report_runtime_callback_error(path, detail);
  }
  free(form);
  return ok;
}

/* Monad's interactive reader accepts one complete form per REPL submission.
 * Files, however, are images and may contain several forms.  Split ordinary
 * parenthesized forms by balanced delimiters and Wisp-style declaration
 * forms at blank lines.  This lets native theme files retain their pleasant
 * top-level layout instead of requiring an artificial (begin ...). */
static bool eval_monad_file_source(GlemaxMonadImage *image, const char *path,
                                   const char *source) {
  bool use_batch = !getenv("GLEMAX_BATCH_MODULES") ||
                   strcmp(getenv("GLEMAX_BATCH_MODULES"), "0") != 0;
  bool batch = use_batch && monad_live_evaluator_batch_begin(image->evaluator);
  const char *form_begin = NULL;
  const char *line = source;
  size_t depth = 0;
  bool parenthesized = false;
  bool in_string = false;
  bool escaped = false;

  for (;;) {
    const char *line_end = strchr(line, '\n');
    if (!line_end)
      line_end = line + strlen(line);
    const char *first = line;
    while (first < line_end &&
           (*first == ' ' || *first == '\t' || *first == '\r'))
      first++;
    bool blank = first == line_end || *first == ';';

    if (!form_begin) {
      if (!blank) {
        form_begin = line;
        parenthesized = *first == '(';
        depth = 0;
        in_string = false;
        escaped = false;
      }
    } else if (!parenthesized && blank) {
      if (!eval_monad_file_form(image, path, source, form_begin, line)) {
        if (batch)
          (void)monad_live_evaluator_batch_end(image->evaluator, false);
        return false;
      }
      form_begin = NULL;
    }

    if (form_begin && parenthesized) {
      for (const char *p = line; p < line_end; p++) {
        if (in_string) {
          if (escaped)
            escaped = false;
          else if (*p == '\\')
            escaped = true;
          else if (*p == '"')
            in_string = false;
          continue;
        }
        if (*p == ';')
          break;
        if (*p == '"')
          in_string = true;
        else if (*p == '(')
          depth++;
        else if (*p == ')' && depth > 0)
          depth--;
      }
      if (depth == 0 && !in_string) {
        if (!eval_monad_file_form(image, path, source, form_begin, line_end)) {
          if (batch)
            (void)monad_live_evaluator_batch_end(image->evaluator, false);
          return false;
        }
        form_begin = NULL;
      }
    }

    if (*line_end == '\0')
      break;
    line = line_end + 1;
  }

  bool ok = !form_begin ||
            eval_monad_file_form(image, path, source, form_begin, line);
  if (!ok && batch)
    (void)monad_live_evaluator_batch_end(image->evaluator, false);
  else if (batch)
    ok = monad_live_evaluator_batch_end(image->evaluator, true);
  /* Documentation is a property of the completed live image, not of each
   * individual top-level form.  Synchronising the complete binding table
   * after every form made startup quadratic in the number of definitions:
   * each form allocated and copied the whole table again.  A module is the
   * atomic loading unit for Glemax, so publish its reflection metadata once
   * after the final form.  Failed modules still retain the previous image
   * metadata and continue through the normal diagnostic path. */
  if (ok)
    image_mark_documentation_dirty(image);
  return ok;
}

bool glemax_monad_image_load_file(GlemaxMonadImage *image, const char *path) {
  if (!image || !path)
    return false;

  FILE *file = fopen(path, "rb");
  if (!file) {
    image_report_failure(path, NULL, "could not open the module file");
    return false;
  }
  if (fseek(file, 0, SEEK_END) != 0) {
    fclose(file);
    image_report_failure(path, NULL, "could not seek the module file");
    return false;
  }
  long size = ftell(file);
  if (size < 0 || fseek(file, 0, SEEK_SET) != 0) {
    fclose(file);
    image_report_failure(path, NULL, "could not determine module size");
    return false;
  }
  char *source = malloc((size_t)size + 1);
  if (!source) {
    fclose(file);
    image_report_failure(path, NULL, "out of memory while reading module");
    return false;
  }
  size_t read_count = fread(source, 1, (size_t)size, file);
  bool ok = read_count == (size_t)size && fclose(file) == 0;
  if (ok) {
    source[size] = '\0';
    ok = eval_monad_file_source(image, path, source);
  } else {
    image_report_failure(path, NULL, "could not read the module file");
  }
  free(source);
  return ok;
}

bool glemax_monad_image_publish_primitive(GlemaxMonadImage *image,
                                          const char *name, int required,
                                          int optional, int rest,
                                          void *procedure) {
  if (!image || !image->evaluator || !name || !*name || !procedure ||
      required < 0 || optional < 0 || rest < 0)
    return false;
  PublishedPrimitive *primitive = calloc(1, sizeof(*primitive));
  if (!primitive)
    return false;
  primitive->name = strdup(name);
  primitive->procedure = procedure;
  primitive->required = required;
  primitive->optional = optional;
  primitive->rest = rest;
  if (!primitive->name) {
    free(primitive);
    return false;
  }
  char symbol[96];
  snprintf(symbol, sizeof(symbol), "__glemax_primitive_%lu", ++image->sequence);
  char *scheme = primitive_scheme(name, required, optional, rest);
  bool ok = scheme && monad_live_evaluator_function_with_context(
                          image->evaluator, name, symbol, scheme,
                          (void *)published_primitive_call, primitive, true);
  if (!ok)
    fprintf(stderr, "Monad image publish failed for %s (scheme=%s)\n", name,
            scheme ? scheme : "<none>");
  free(scheme);
  if (!ok) {
    free(primitive->name);
    free(primitive);
    return false;
  }
  primitive->next = image->primitives;
  image->primitives = primitive;
  return true;
}
