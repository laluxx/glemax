/* dl_iterate_phdr */
#define _GNU_SOURCE

#include "elisp.h"
#include "elisp_cache.h"
#include "mode_syntax.h"
#include "host_vars.h"
#include "monad_image.h"
#include "marker.h"
#include "profiler_native.h"
#include "condition.h"
#include "interpret.h"

#include "lisp_internal.h"
#include "live_eval.h"
#include "minibuf.h"
#include "qtt/type_identity.h"
#include "runtime.h"
#include "theme.h"

#include "lisp.h"
#include "string_props.h"
#include <ctype.h>
#include <elf.h>
#include <link.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

typedef struct PublishedPrimitive PublishedPrimitive;

typedef struct MonadDocumentation MonadDocumentation;
typedef struct MonadImageValue MonadImageValue;

struct MonadDocumentation {
  char *name;
  char *text;
  MonadDocumentation *next;
};

/* Pointers to values, with open addressing. */
typedef struct KeptTable {
  struct KeptEntry {
    const void *key;
    MonadImageValue *value;
  } *entries;
  size_t count, capacity; // A power of 2
} KeptTable;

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
  ImagePrimitive direct; // Works on runtime values, if not NULL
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
  KeptTable kept_by_value; // To find them by the Lisp value
  KeptTable kept;          // and by themselves
  unsigned long sequence;
  uint64_t primitive_call_count;
  /* Reflection is demand-driven.  Rebuilding the complete compiler-owned
   * binding table during startup is unnecessary while modules are still
   * being loaded; mark it stale and refresh on the first docs/completion
   * query instead. */
  bool documentation_dirty;
  bool started; /* the baked operations have all been replayed */
  char *interpreter_error;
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

void glemax_monad_image_defined(GlemaxMonadImage *image) {
  image_mark_documentation_dirty(image);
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

/* The slot of KEY, or the free one where it belongs. */
static size_t kept_slot(const KeptTable *table, const void *key) {
  size_t mask = table->capacity - 1;
  size_t slot = (size_t)(((uintptr_t)key >> 4) * 0x9E3779B97F4A7C15u >> 20);
  while (table->entries[slot & mask].key &&
         table->entries[slot & mask].key != key)
    slot++;
  return slot & mask;
}

static MonadImageValue *kept_find(const KeptTable *table, const void *key) {
  return table->capacity && key ? table->entries[kept_slot(table, key)].value
                                : NULL;
}

static void kept_add(KeptTable *table, const void *key,
                     MonadImageValue *value) {
  if (2 * table->count >= table->capacity) {
    KeptTable grown = {.capacity = table->capacity ? table->capacity * 2 : 256};
    grown.entries = calloc(grown.capacity, sizeof(*grown.entries));
    if (!grown.entries)
      abort();
    for (size_t i = 0; i < table->capacity; i++)
      if (table->entries[i].key)
        grown.entries[kept_slot(&grown, table->entries[i].key)] =
            table->entries[i];
    grown.count = table->count;
    free(table->entries);
    *table = grown;
  }
  table->entries[kept_slot(table, key)] =
      (struct KeptEntry){.key = key, .value = value};
  table->count++;
}

static MonadImageValue *image_keep_value(GlemaxMonadImage *image, Lisp value) {
  if (!image || !value)
    return NULL;
  /* Keep one stable host-side owner for a procedure that crosses the live
   * image boundary repeatedly (for example a timer callback assigned by
   * setq).  Besides avoiding needless allocations this gives the runtime
   * closure bridge below a context whose lifetime is the image itself. */
  MonadImageValue *existing = kept_find(&image->kept_by_value, value);
  if (existing) {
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
  kept_add(&image->kept_by_value, value, kept);
  kept_add(&image->kept, kept, kept);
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
  MonadImageValue *kept =
      active_image ? kept_find(&active_image->kept, opaque) : NULL;
  return kept ? lisp_own(kept->value) : NULL;
}

static MonadControlBinding *
image_binding_snapshot(MonadLiveEvaluator *evaluator, uint32_t *count) {
  if (!evaluator || !count)
    return NULL;
  binding_enumeration_count++;
  *count = 0;
  uint32_t capacity = MONAD_CONTROL_BINDING_MAX;
  MonadControlBinding *records = NULL;
  for (;;) {
    size_t bytes = (size_t)capacity * sizeof(*records);
    if (capacity && bytes / sizeof(*records) != (size_t)capacity) {
      free(records);
      return NULL;
    }
    MonadControlBinding *grown = realloc(records, bytes);
    if (!grown) {
      free(records);
      return NULL;
    }
    records = grown;
    uint32_t snapshot_count = 0;
    bool truncated = false;
    if (!monad_live_evaluator_bindings(evaluator, records, capacity,
                                       &snapshot_count, &truncated)) {
      free(records);
      return NULL;
    }
    if (!truncated) {
      *count = snapshot_count;
      return records;
    }
    if (capacity > UINT32_MAX / 2) {
      free(records);
      return NULL;
    }
    capacity *= 2;
  }
}

/* Documentation is compiler-owned binding metadata.  Glemax keeps only a
 * small presentation cache so the existing marginalia/object-space code can
 * query it without learning MonadC's internal environment representation. */
static bool image_sync_documentation(GlemaxMonadImage *image) {
  if (!image || !image->evaluator)
    return false;
  uint32_t count = 0;
  MonadControlBinding *records =
      image_binding_snapshot(image->evaluator, &count);
  if (!records)
    return false;
  char **type_names = NULL;
  size_t type_name_count = 0, type_name_capacity = 0;
  bool ok = true;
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
  if (ok) {
    for (MonadDocumentation *entry = image->documentation; entry;
         entry = entry->next)
      image->documentation_count++;
    image->documentation_names =
        image->documentation_count ? calloc(image->documentation_count,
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
            if (unique && strcmp(type_names[unique - 1], type_names[i]) == 0) {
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
static monad_status_t
call_runtime_closure(monad_object_space_t *space, size_t argc,
                     monad_value_t *const *argv, monad_value_t **result,
                     void *context, monad_error_t *error);
static monad_value_t *wrap_runtime_closure(RuntimeValue *closure);
static RuntimeValue *published_primitive_call(void *environment, int argc,
                                              RuntimeValue **argv);
static RuntimeValue *call_primitive_named(const char *name, int argc,
                                          RuntimeValue **argv);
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
    {
      Lisp string = lisp_string(value->data.string_val);
      string_props_share(value->data.string_val, lisp_c_string(string));
      return string;
    }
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

/* Signal an error in compiled code.  FAILURE is released. */
static void raise_host_error(char *failure) {
  char diagnostic[4096];
  snprintf(diagnostic, sizeof(diagnostic), "%s", failure);
  free(failure);
  monad_live_evaluator_raise_language_error(diagnostic);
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
  if (interpreted_procedure(kept->value)) {
    /* As good as compiled: its errors reach the caller. */
    Lisp volatile value = NULL;
    char *volatile failure = NULL;
    LISP_PROTECT(
        frame,
        {
          value = lisp_call(kept->value, (size_t)argc,
                            (const Lisp *)arguments);
        },
        { failure = condition_take_host_error(); });
    for (int i = 0; i < argc; ++i)
      lisp_drop(&arguments[i]);
    free(arguments);
    image_callback_depth--;
    if (failure)
      raise_host_error(failure);
    Lisp owned = value;
    RuntimeValue *returned = lisp_to_runtime(owned, 0);
    lisp_drop(&owned);
    return returned;
  }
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

Lisp image_value_procedure(const RuntimeValue *value) {
  const RuntimeClosure *closure =
      value && value->type == RT_CLOSURE ? value->data.closure_val : NULL;
  if (!closure || closure->fn_ptr != (void *)call_lisp_procedure)
    return NULL;
  return ((MonadImageValue *)closure->opaque_env)->value;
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
  if (lisp_is_keyword(value)) {
    const char *name = lisp_symbol_name(value);
    return rt_value_keyword(name && name[0] == ':' ? name + 1 : name);
  }
  if (lisp_is_symbol(value))
    return rt_value_symbol(lisp_symbol_name(value));
  if (lisp_is_procedure(value)) {
    monad_error_t error = {0};
    monad_dynamic_native_fn function;
    void *context;
    if (monad_value_procedure_target(value, &function, &context, &error) ==
            MONAD_OK &&
        function == call_runtime_closure)
      return context; // A Monad function comes back as itself
    MonadImageValue *kept = image_keep_value(active_image, value);
    if (!kept)
      return rt_value_nil();
    const char *name = NULL;
    size_t minimum = 0, maximum = 0;
    (void)monad_value_procedure_info(value, &name, &minimum, &maximum, &error);
    int arity = maximum != SIZE_MAX ? (int)maximum : -(int)minimum - 1;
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
  buffer_locals_enter();
  RuntimeValue *runtime_value = NULL;
  if (!monad_live_evaluator_binding_value(image->evaluator, name,
                                          &runtime_value))
    return false;
  if (!runtime_value) { // A cell holds nil as a null pointer
    *value = lisp_own(LISP_NIL);
    return true;
  }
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
  if (monad_live_evaluator_binding_set(image->evaluator, name, runtime_value)) {
    host_variables_collect();
    return true;
  }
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

bool glemax_monad_image_is_started(const GlemaxMonadImage *image) {
  return image && image->started;
}

const void *const *glemax_monad_image_cell(GlemaxMonadImage *image,
                                           const char *name) {
  const void *address = NULL;
  size_t size = 0;
  int kind = 0;
  return glemax_monad_image_binding_scalar(image, name, &address, &size,
                                           &kind) &&
                 kind == MONAD_LIVE_SCALAR_BOXED && size == sizeof(void *)
             ? address
             : NULL;
}

void glemax_monad_image_cell_set(GlemaxMonadImage *image, const char *name,
                                 Lisp value) {
  RuntimeValue *converted = lisp_to_runtime(value, 0);
  if (converted)
    monad_live_evaluator_binding_set(image->evaluator, name, converted);
}

static RuntimeValue *runtime_rest(RuntimeValue *list) {
  return list && list->type == RT_LIST &&
                 !rt_list_is_empty_list(list->data.list_val)
             ? rt_list_cdr_value(list->data.list_val)
             : NULL;
}

static RuntimeValue *runtime_first(RuntimeValue *list) {
  return list && list->type == RT_LIST &&
                 !rt_list_is_empty_list(list->data.list_val)
             ? rt_list_car(list->data.list_val)
             : NULL;
}

void glemax_monad_image_extend_list(GlemaxMonadImage *image, const char *name,
                                    const char *store, size_t slot,
                                    size_t slots, size_t skip,
                                    const Lisp *items, size_t count) {
  RuntimeValue *stored = NULL;
  monad_live_evaluator_binding_value(image->evaluator, store, &stored);
  RuntimeValue *lists[16] = {NULL};
  for (size_t i = 0; i < slots && i < 16; i++, stored = runtime_rest(stored))
    lists[i] = runtime_first(stored);
  RuntimeValue *list = skip == SIZE_MAX ? NULL : lists[slot];
  for (; list && skip && skip != SIZE_MAX; skip--)
    list = runtime_rest(list);
  if (!list)
    list = rt_value_nil();
  while (count--)
    list = rt_value_cons(lisp_to_runtime(items[count], 1), list);
  lists[slot] = list;
  RuntimeValue *all = rt_value_nil();
  for (size_t i = slots; i--;)
    all = rt_value_cons(lists[i] ? lists[i] : rt_value_nil(), all);
  monad_live_evaluator_binding_set(image->evaluator, store, all);
  monad_live_evaluator_binding_set(image->evaluator, name, list);
}

Lisp glemax_monad_image_cell_value(GlemaxMonadImage *image, const char *name) {
  RuntimeValue *value = NULL;
  monad_live_evaluator_binding_value(image->evaluator, name, &value);
  return runtime_to_lisp(value, 0);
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

/* The contents of a cell holding nil, which is a null pointer there. */
static const char nil_identity;

const void *glemax_monad_image_binding_identity(GlemaxMonadImage *image,
                                                const char *name) {
  RuntimeValue *value = NULL;
  return image && image->evaluator &&
                 monad_live_evaluator_binding_value(image->evaluator, name,
                                                    &value)
             ? value ? (const void *)value : &nil_identity
             : NULL;
}

bool glemax_monad_image_binding_is_nil(GlemaxMonadImage *image,
                                       const char *name) {
  buffer_locals_enter();
  return glemax_monad_image_binding_identity(image, name) == &nil_identity;
}

bool glemax_monad_image_binding_restore(GlemaxMonadImage *image,
                                        const char *name,
                                        const void *identity) {
  const void *address = NULL;
  size_t size = 0;
  int kind = 0;
  if (!identity ||
      !glemax_monad_image_binding_scalar(image, name, &address, &size, &kind) ||
      kind != MONAD_LIVE_SCALAR_BOXED || size != sizeof(identity))
    return false;
  if (identity == &nil_identity)
    identity = NULL;
  memcpy((void *)(uintptr_t)address, &identity, sizeof(identity));
  return true;
}

bool glemax_monad_image_cell_number(const void *address, size_t size, int kind,
                                    double *number) {
  union {
    int64_t integer;
    uint64_t natural;
    float single;
    double real;
    RuntimeValue *value;
  } cell = {0};
  if (!address || size > sizeof(cell))
    return false;
  memcpy(&cell, address, size);
  switch (kind) {
  case MONAD_LIVE_SCALAR_SIGNED:
    *number = (double)cell.integer;
    return size == sizeof(cell.integer);
  case MONAD_LIVE_SCALAR_UNSIGNED:
    *number = (double)cell.natural;
    return size == sizeof(cell.natural);
  case MONAD_LIVE_SCALAR_F32:
    *number = cell.single;
    return true;
  case MONAD_LIVE_SCALAR_F64:
    *number = cell.real;
    return true;
  case MONAD_LIVE_SCALAR_BOXED:
    if (cell.natural < 0x10000) { // A small integer stands for itself
      *number = (double)cell.natural;
      return cell.value != NULL;
    }
    if (cell.value->type == RT_INT)
      *number = (double)cell.value->data.int_val;
    else if (cell.value->type == RT_FLOAT)
      *number = cell.value->data.float_val;
    else
      return false;
    return true;
  default:
    return false;
  }
}

bool glemax_monad_image_cell_true(const void *address, size_t size, int kind) {
  if (!address)
    return false;
  if (kind == MONAD_LIVE_SCALAR_BOXED && size == sizeof(RuntimeValue *)) {
    RuntimeValue *value;
    memcpy(&value, address, sizeof(value));
    return value && rt_value_lisp_truthy(value);
  }
  return kind != MONAD_LIVE_SCALAR_BOOL || *(const unsigned char *)address != 0;
}

bool glemax_monad_image_binding_exists(GlemaxMonadImage *image,
                                       const char *name) {
  if (!image || !image->evaluator || !name || !*name)
    return false;
  return monad_live_evaluator_has_binding(image->evaluator, name);
}

bool glemax_monad_image_binding_is_bound_fast(GlemaxMonadImage *image,
                                              const char *name) {
  if (!image || !image->evaluator || !name || !*name)
    return false;
  RuntimeValue *value = NULL;
  return monad_live_evaluator_binding_value(image->evaluator, name, &value);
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

  buffer_locals_enter();
  RuntimeValue *returned = NULL;
  if (!image_call(closure, (int)argc, runtime_args, &returned)) {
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
  /* A host procedure that went through the image comes back as itself, with
   * its optional arguments. */
  const RuntimeClosure *function = closure->data.closure_val;
  if (function->fn_ptr == (void *)call_lisp_procedure && function->opaque_env)
    return lisp_own(((MonadImageValue *)function->opaque_env)->value);
  if (function->fn_ptr == (void *)published_primitive_call && function->name) {
    Lisp primitive = lisp_host_primitive(function->name);
    if (primitive)
      return primitive;
  }
  rt_closure_retain(closure);
  monad_dynamic_procedure_descriptor_t descriptor;
  monad_dynamic_procedure_descriptor_init(&descriptor);
  /* An anonymous function has no name: commands are looked up by name, so a
   * shared placeholder would make every anonymous binding run the same one. */
  descriptor.name =
      closure->data.closure_val->name ? closure->data.closure_val->name : "";
  bool rest = function->arity < 0;
  descriptor.minimum_arity =
      rest ? (size_t)(-function->arity - 1) : (size_t)function->arity;
  descriptor.maximum_arity = rest ? SIZE_MAX : (size_t)function->arity;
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

bool monad_image_same_procedure(Lisp a, Lisp b) {
  monad_dynamic_native_fn left, right;
  void *left_context, *right_context;
  monad_error_t error = {0};
  return monad_value_procedure_target(a, &left, &left_context, &error) ==
             MONAD_OK &&
         monad_value_procedure_target(b, &right, &right_context, &error) ==
             MONAD_OK &&
         left == call_runtime_closure && right == left &&
         rt_lisp_equal_p(left_context, right_context);
}

bool image_call(RuntimeValue *closure, int argc, RuntimeValue **argv,
                RuntimeValue **result) {
  bool ok = active_image && monad_live_evaluator_call_closure_guarded(
                                active_image->evaluator, closure, argc, argv,
                                result);
  host_variables_collect();
  return ok;
}

Lisp image_value_to_lisp(RuntimeValue *value) {
  return runtime_to_lisp(value, 0);
}

RuntimeValue *image_value_from_lisp(Lisp value) {
  return lisp_to_runtime(value, 0);
}

static RuntimeValue *call_published_primitive(void *environment, int argc,
                                              RuntimeValue **argv) {
  host_variables_collect();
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

  (void)glemax_profile_enter(primitive->name);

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
  if (strcmp(primitive->name, "make-sparse-keymap") == 0 ||
      (argc == 0 && strcmp(primitive->name, "make-hash-table") == 0)) {
    Lisp result =
        lisp_call_c_primitive(primitive->procedure, primitive->required,
                              primitive->optional, primitive->rest, 0, NULL);
    MonadImageValue *kept = image_keep_value(active_image, result);
    lisp_drop(&result);
    return kept ? rt_value_opaque(kept) : rt_value_nil();
  }

  if (primitive->direct) {
    RuntimeValue *volatile value = NULL;
    char *volatile message = NULL;
    LISP_PROTECT(
        frame, { value = primitive->direct(argc, argv); },
        { message = condition_take_host_error(); });
    if (message)
      raise_host_error(message);
    return value;
  }

  size_t count = argc > 0 ? (size_t)argc : 0;
  Lisp *arguments = count ? calloc(count, sizeof(*arguments)) : NULL;
  if (count && !arguments)
    return rt_value_nil();
  for (size_t i = 0; i < count; ++i)
    arguments[i] = runtime_to_lisp(argv[i], 0);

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
      { failure = condition_take_host_error(); });
  RuntimeValue *returned = failure ? NULL : lisp_to_runtime(result, 0);
  lisp_drop(&result);
  for (size_t i = 0; i < argument_count; ++i)
    lisp_drop(&arguments[i]);
  free(arguments);
  if (failure) {
    /* Every owned host argument has been released: this does not return. */
    raise_host_error(failure);
    return rt_value_nil();
  }
  return returned;
}

static RuntimeValue *published_primitive_call(void *environment, int argc,
                                              RuntimeValue **argv) {
  int depth = rt_profile_call_stack_enabled ? rt_profile_call_depth() : -1;
  RuntimeValue *result = call_published_primitive(environment, argc, argv);
  glemax_profile_leave(depth);
  buffer_locals_enter(); // The primitive may have changed buffers
  return result;
}

/* In arithmetic a marker is its position. */
static int64_t object_number(RuntimeValue *object) {
  Lisp value = image_value_for_opaque(object->data.opaque_val);
  Marker *marker = value ? marker_of(value) : NULL;
  return marker ? (int64_t)marker->position : 0;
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
                  strcmp(name, "float-time") == 0 ||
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
                                      "fboundp",
                                      "file-directory?",
                                      "file-exists?",
                                      "input-port?",
                                      "keymap?",
                                      "local-variable-if-set?",
                                      "local-variable?", "local-variable-p", "local-variable-if-set-p",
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

bool glemax_monad_image_publish_f64_query(GlemaxMonadImage *image,
                                          const char *name,
                                          double (*query)(void)) {
  if (!image || !image->evaluator || !name || !*name || !query)
    return false;
  Type *type = type_fn_builtin(0, 0, false);
  if (!type)
    return false;
  type_free(type->return_type);
  type->return_type = type_float();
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

/* The baked image holds addresses and layouts of one particular executable.
 * The linker's build ID names that executable by content. */
static int image_find_build_id(struct dl_phdr_info *info, size_t size,
                               void *result) {
  (void)size;
  char *text = result;
  for (int i = 0; i < info->dlpi_phnum; ++i) {
    const ElfW(Phdr) *segment = &info->dlpi_phdr[i];
    if (segment->p_type != PT_NOTE)
      continue;
    const char *cursor = (const char *)(info->dlpi_addr + segment->p_vaddr);
    const char *end = cursor + segment->p_memsz;
    while (cursor + sizeof(ElfW(Nhdr)) <= end) {
      ElfW(Nhdr) note;
      memcpy(&note, cursor, sizeof(note));
      const char *name = cursor + sizeof(note);
      const unsigned char *value =
          (const unsigned char *)name + ((note.n_namesz + 3u) & ~3u);
      if (note.n_type == NT_GNU_BUILD_ID && note.n_namesz == 4 &&
          memcmp(name, "GNU", 4) == 0 && note.n_descsz <= 32) {
        for (size_t j = 0; j < note.n_descsz; ++j)
          snprintf(text + j * 2, 3, "%02x", value[j]);
        return 1;
      }
      cursor = (const char *)value + ((note.n_descsz + 3u) & ~3u);
    }
  }
  return 1; /* only the executable, which comes first, matters */
}

static const char *image_host_id(void) {
  static char text[65];
  if (!text[0])
    dl_iterate_phdr(image_find_build_id, text);
  return text;
}

bool glemax_monad_image_default_path(char *path, size_t capacity) {
  const char *configured = getenv("GLEMAX_IMAGE");
  if (configured && *configured)
    return (size_t)snprintf(path, capacity, "%s", configured) < capacity;
  char executable[4096];
  ssize_t length =
      readlink("/proc/self/exe", executable, sizeof(executable) - 1);
  if (length <= 0)
    return false;
  executable[length] = '\0';
  return (size_t)snprintf(path, capacity, "%s.img", executable) < capacity;
}

bool glemax_monad_image_write(GlemaxMonadImage *image, const char *path) {
  char default_path[4096];
  if (!image || !*image_host_id())
    return false;
  if (!path) {
    if (!glemax_monad_image_default_path(default_path, sizeof(default_path)))
      return false;
    path = default_path;
  }
  buffer_locals_unload();
  return elisp_cache_write(path, image_host_id()) &&
         monad_live_evaluator_write_image(image->evaluator, path,
                                          image_host_id());
}

bool glemax_monad_image_is_native(const GlemaxMonadImage *image) {
  return image && monad_live_evaluator_is_native(image->evaluator);
}

void glemax_monad_image_prepare_compiler(GlemaxMonadImage *image) {
  if (image)
    monad_live_evaluator_prepare_compiler(image->evaluator);
}

static MonadLiveEvaluator *image_create_evaluator(GlemaxMonadImageMode mode,
                                                  const char *path) {
  if (lisp_monad_core_disabled())
    return monad_live_evaluator_create_without_core();
  if (mode == GLEMAX_MONAD_IMAGE_RECORD)
    return monad_live_evaluator_create_recording();
  char default_path[4096];
  if (!path && glemax_monad_image_default_path(default_path,
                                               sizeof(default_path)))
    path = default_path;
  MonadLiveEvaluator *evaluator =
      mode == GLEMAX_MONAD_IMAGE_USE && path && *image_host_id()
          ? monad_live_evaluator_create_from_image(path, image_host_id())
          : NULL;
  if (evaluator)
    elisp_cache_open(path, image_host_id());
  return evaluator ? evaluator : monad_live_evaluator_create();
}

GlemaxMonadImage *glemax_monad_image_open(GlemaxMonadImageMode mode,
                                          const char *path) {
  GlemaxMonadImage *image = calloc(1, sizeof(*image));
  if (!image)
    return NULL;
  image->evaluator = image_create_evaluator(mode, path);
  if (!image->evaluator && !lisp_monad_core_disabled()) {
    lisp_set_monad_core_disabled(true);
    fprintf(stderr,
            "glemax: Monad core initialization failed; starting without "
            "Monad core modules\n");
    image->evaluator = monad_live_evaluator_create_without_core();
  }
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
  rt_lisp_call_primitive = call_primitive_named;
  rt_lisp_object_number = object_number;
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
  free(image->kept.entries);
  free(image->kept_by_value.entries);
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
  if (interpreted_definition_info(name, info))
    return true;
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

void glemax_monad_image_started(GlemaxMonadImage *image) {
  if (image)
    image->started = true;
}

bool glemax_monad_image_interprets(const GlemaxMonadImage *image) {
  const char *compile = getenv("GLEMAX_COMPILE"); /* To compare the two */
  return image && image->started && glemax_monad_image_is_native(image) &&
         !(compile && *compile);
}

/* Evaluate SOURCE without the compiler while that would have to be rebuilt
 * from the baked image. */
static bool compile_interpreted(void *image, const char *source,
                                const char *file, int line);
static InterpretStatus image_interpret(GlemaxMonadImage *image,
                                       const char *file, const char *source,
                                       bool print) {
  free(image->interpreter_error);
  image->interpreter_error = NULL;
  if (!glemax_monad_image_interprets(image))
    return INTERPRET_UNSUPPORTED;
  InterpretStatus status =
      interpret_source(image, file, source, print, &image->interpreter_error);
  char *reason = interpret_take_reason();
  if (status == INTERPRET_UNSUPPORTED) {
    /* The first time takes seconds, and the user should know why. */
    static bool compiled;
    if (!compiled || getenv("GLEMAX_TRACE_COMPILER"))
      fprintf(stderr, "Starting the compiler for %s: %.300s\n",
              file ? file : "an expression", reason ? reason : source);
    compiled = true;
    interpret_hand_over(image, compile_interpreted);
  }
  free(reason);
  if (status == INTERPRET_FAILED)
    fprintf(stderr, "%s\n", image->interpreter_error);
  return status;
}

/* Text of the expressions inside a top-level sequence. */
typedef struct TopLevelSequence {
  const char *at;
  const char *source;
  const char *end;
  bool elisp;
} TopLevelSequence;

static bool top_level_sequence_open(TopLevelSequence *sequence,
                                    const char *source, const char *form,
                                    const char *end, bool elisp);
static bool top_level_sequence_next(TopLevelSequence *sequence,
                                    const char **begin, const char **end);

static char *command_registration(const char *form, bool elisp);

/* Record how the command defined by FORM, if it is one, reads arguments. */
static bool register_command(GlemaxMonadImage *image, const char *path,
                             const char *form, bool elisp) {
  char *registration = command_registration(form, elisp);
  bool ok = !registration ||
            monad_live_evaluator_run_named_quiet(image->evaluator,
                                                 registration, path);
  free(registration);
  return ok;
}

static const char *skip_blank(const char *at, const char *end);
static bool define_setq_targets(GlemaxMonadImage *image, const char *file,
                                const char *form, const char *end, bool elisp);

static bool image_eval_source(GlemaxMonadImage *image, const char *source,
                              bool quiet);
static bool compile_interpreted(void *image, const char *source,
                                const char *file, int line) {
  if (!file)
    return image_eval_source(image, source, true);
  size_t above = line > 1 ? (size_t)line - 1 : 0;
  char *placed = malloc(above + strlen(source) + 1);
  if (!placed)
    return false;
  memset(placed, '\n', above);
  strcpy(placed + above, source);
  GlemaxMonadImage *live = image;
  bool ok = monad_live_evaluator_run_named_quiet(live->evaluator, placed,
                                                 file) &&
            register_command(live, file, source, false);
  free(placed);
  return ok;
}

/* Evaluate SOURCE, whose last expression shows its value unless QUIET. */
static bool image_eval_source(GlemaxMonadImage *image, const char *source,
                              bool quiet) {
  buffer_locals_refresh();
  TopLevelSequence sequence;
  if (!top_level_sequence_open(&sequence, source, source,
                               source + strlen(source), false))
    return define_setq_targets(image, NULL, skip_blank(source, source + strlen(source)),
                               source + strlen(source), false) &&
           (quiet ? monad_live_evaluator_run_quiet(image->evaluator, source)
                  : monad_live_evaluator_run(image->evaluator, source)) &&
           register_command(image, "<input>", source, false);
  const char *begin, *end;
  bool more = top_level_sequence_next(&sequence, &begin, &end);
  while (more) {
    char *form = strndup(begin, (size_t)(end - begin));
    more = top_level_sequence_next(&sequence, &begin, &end);
    bool ok = form && image_eval_source(image, form, quiet || more);
    free(form);
    if (!ok)
      return false;
  }
  return true;
}

static bool eval_expanded(GlemaxMonadImage *image, const char *source) {
  if (!image || !image->evaluator || !source)
    return false;
  InterpretStatus status = image_interpret(image, NULL, source, true);
  if (status != INTERPRET_UNSUPPORTED)
    return status == INTERPRET_OK;
  bool ok = image_eval_source(image, source, false);
  host_variables_collect();
  if (ok)
    image_mark_documentation_dirty(image);
  return ok;
}

bool glemax_monad_image_eval(GlemaxMonadImage *image, const char *source) {
  char *expanded = source ? expand_mode_definitions(source) : NULL;
  bool ok = eval_expanded(image, expanded ? expanded : source);
  free(expanded);
  return ok;
}

static bool eval_expanded_quiet(GlemaxMonadImage *image,
                                   const char *source) {
  if (!image || !image->evaluator || !source)
    return false;
  InterpretStatus status = image_interpret(image, NULL, source, false);
  if (status != INTERPRET_UNSUPPORTED)
    return status == INTERPRET_OK;
  bool ok = image_eval_source(image, source, true);
  host_variables_collect();
  if (ok)
    image_mark_documentation_dirty(image);
  return ok;
}

bool glemax_monad_image_eval_quiet(GlemaxMonadImage *image,
                                   const char *source) {
  char *expanded = source ? expand_mode_definitions(source) : NULL;
  bool ok = eval_expanded_quiet(image, expanded ? expanded : source);
  free(expanded);
  return ok;
}

const char *glemax_monad_image_last_diagnostic(const GlemaxMonadImage *image) {
  if (image && image->interpreter_error)
    return image->interpreter_error;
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
      "Monad diagnostic: module load failed\n"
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
           "Monad diagnostic: module load failed\n"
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

/// Elisp character literals

/* Emacs modifier bits of a character: ?\\M-x is an integer above Unicode. */
enum {
  ELISP_META = 1 << 27,
  ELISP_CONTROL = 1 << 26,
  ELISP_SHIFT = 1 << 25,
  ELISP_HYPER = 1 << 24,
  ELISP_SUPER = 1 << 23,
  ELISP_ALT = 1 << 22,
};

static long elisp_control_character(long character) {
  long modifiers = character & ~0x3fffffL, base = character & 0x3fffffL;
  if (base == '?')
    return modifiers | 127;
  if ((base >= '@' && base <= '_') || (base >= 'a' && base <= 'z'))
    return modifiers | (base & 31);
  return character | ELISP_CONTROL;
}

static const char *decode_utf8(const char *at, const char *end, long *out) {
  unsigned char lead = (unsigned char)*at;
  int extra = lead >= 0xf0 ? 3 : lead >= 0xe0 ? 2 : lead >= 0xc0 ? 1 : 0;
  long value = extra ? lead & (0x3f >> extra) : lead;
  for (at++; extra > 0 && at < end && ((unsigned char)*at & 0xc0) == 0x80;
       extra--, at++)
    value = value << 6 | ((unsigned char)*at & 0x3f);
  *out = value;
  return at;
}

static int digit_value(char c) {
  return c >= '0' && c <= '9'   ? c - '0'
         : c >= 'a' && c <= 'f' ? c - 'a' + 10
         : c >= 'A' && c <= 'F' ? c - 'A' + 10
                                : 99;
}

/* Read the character after `?' at AT, as `read' does.  Returns its end, or
 * NULL when the escape is incomplete. */
const char *read_elisp_character(const char *at, const char *end,
                                 long *out) {
  if (at >= end)
    return NULL;
  if (*at != '\\')
    return decode_utf8(at, end, out);
  if (++at >= end)
    return NULL;
  char escape = *at;
  static const struct {
    char name;
    long bit;
  } modifiers[] = {{'M', ELISP_META},  {'S', ELISP_SHIFT}, {'H', ELISP_HYPER},
                   {'s', ELISP_SUPER}, {'A', ELISP_ALT},   {'C', 0}};
  if (at + 1 < end && at[1] == '-')
    for (size_t i = 0; i < sizeof(modifiers) / sizeof(*modifiers); i++)
      if (escape == modifiers[i].name) {
        const char *after = read_elisp_character(at + 2, end, out);
        if (after)
          *out = modifiers[i].bit ? *out | modifiers[i].bit
                                  : elisp_control_character(*out);
        return after;
      }
  if (escape == '^') {
    const char *after = read_elisp_character(at + 1, end, out);
    if (after)
      *out = elisp_control_character(*out);
    return after;
  }
  int base = escape == 'x' || escape == 'u' || escape == 'U' ? 16
             : escape >= '0' && escape <= '7'                ? 8
                                                             : 0;
  if (base) {
    int limit = base == 8 ? 3 : escape == 'u' ? 4 : escape == 'U' ? 8 : 16;
    if (base == 16)
      at++;
    const char *digits = at;
    long value = 0;
    while (at < end && at - digits < limit && digit_value(*at) < base)
      value = value * base + digit_value(*at++);
    *out = value;
    return at == digits ? NULL : at;
  }
  static const char names[] = "abtnvfres d";
  static const char values[] = {7, 8, 9, 10, 11, 12, 13, 27, 32, 32, 127};
  const char *name = strchr(names, escape);
  if (name && *name) {
    *out = values[name - names];
    return at + 1;
  }
  return decode_utf8(at, end, out);
}

static bool elisp_character_starts_at(const char *at, const char *source,
                                      const char *end) {
  return *at == '?' && at + 1 < end && !isspace((unsigned char)at[1]) &&
         (at == source || isspace((unsigned char)at[-1]) ||
          strchr("([,'`)\"", at[-1]));
}

/* Copy of an Elisp form with its character literals written as the integers
 * they denote.  Number and literal occupy the same columns where they fit. */
static char *expand_elisp_characters(const char *form) {
  const char *end = form + strlen(form);
  char *expanded = malloc((size_t)(end - form) * 6 + 1), *to = expanded;
  if (!expanded)
    return NULL;
  bool in_string = false;
  for (const char *at = form; at < end;) {
    long character;
    const char *after;
    if (in_string) {
      if (*at == '\\' && at + 1 < end)
        *to++ = *at++;
      else if (*at == '"')
        in_string = false;
      *to++ = *at++;
    } else if (*at == ';') {
      while (at < end && *at != '\n')
        *to++ = *at++;
    } else if (elisp_character_starts_at(at, form, end) &&
               (after = read_elisp_character(at + 1, end, &character))) {
      to += sprintf(to, "%-*ld", (int)(after - at), character);
      if (after < end && !isspace((unsigned char)*after) && *after != ')')
        *to++ = ' ';
      at = after;
    } else {
      in_string = *at == '"';
      *to++ = *at++;
    }
  }
  *to = '\0';
  return expanded;
}

static RuntimeValue *call_primitive_named(const char *name, int argc,
                                          RuntimeValue **argv) {
  for (PublishedPrimitive *primitive = active_image ? active_image->primitives
                                                    : NULL;
       primitive; primitive = primitive->next)
    if (strcmp(primitive->name, name) == 0)
      return published_primitive_call(primitive, argc, argv);
  return rt_value_nil();
}

/* Position of the scanner in a module file. */
typedef struct SourcePosition {
  const char *start;
  const char *at;
  size_t line;
  size_t column;
} SourcePosition;

static void source_position_advance(SourcePosition *position, const char *to) {
  for (; position->at < to; ++position->at) {
    if (*position->at == '\n') {
      position->line++;
      position->column = 0;
    } else {
      position->column++;
    }
  }
}

/* Is the text a `defvar' of a variable that has a value already, and so keeps
 * it?  An image defines all anew, when it is made and when it is loaded. */
static bool defvar_of_bound_variable(const GlemaxMonadImage *image,
                                     const char *begin, const char *end) {
  static const char head[] = "(defvar ";
  size_t skip = sizeof(head) - 1;
  if (lisp_core_recording_image() ||
      monad_live_evaluator_follows_image(image->evaluator) ||
      (size_t)(end - begin) <= skip ||
      strncmp(begin, head, skip) != 0)
    return false;
  const char *name = skip_blank(begin + skip, end);
  size_t length = strcspn(name, " \t\r\n()\"';");
  char copy[201];
  if (!length || length >= sizeof(copy) || name + length >= end)
    return false;
  memcpy(copy, name, length);
  copy[length] = '\0';
  return interpret_variable_bound(copy);
}

static bool eval_monad_file_form(GlemaxMonadImage *image, const char *path,
                                 SourcePosition *position, const char *begin,
                                 const char *end, bool report) {
  while (begin < end &&
         (*begin == ' ' || *begin == '\t' || *begin == '\r' || *begin == '\n'))
    begin++;
  while (end > begin && (end[-1] == ' ' || end[-1] == '\t' || end[-1] == '\r' ||
                         end[-1] == '\n'))
    end--;
  if (begin == end)
    return true;

  TopLevelSequence sequence;
  if (top_level_sequence_open(&sequence, begin, begin, end,
                              path_is_elisp(path))) {
    const char *inner, *inner_end;
    while (top_level_sequence_next(&sequence, &inner, &inner_end))
      if (!eval_monad_file_form(image, path, position, inner, inner_end,
                                report))
        return false;
    return true;
  }

  if (defvar_of_bound_variable(image, begin, end))
    return true;
  if (!define_setq_targets(image, position->start, begin, end,
                           path_is_elisp(path)))
    return false;
  /* The compiler owns source locations.  Submit the form's real line and
   * column as leading whitespace, so its parser records file coordinates. */
  source_position_advance(position, begin);
  size_t lines = position->line, column = position->column;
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
  if (path_is_elisp(path)) {
    char *expanded = expand_elisp_characters(form);
    free(form);
    if (!expanded)
      return false;
    form = expanded;
  }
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
  ok = ok && register_command(image, path ? path : "<image>", form,
                              path_is_elisp(path));
  if (!ok && report) {
    const char *detail = monad_live_evaluator_last_diagnostic(image->evaluator);
    image_report_failure(path, form, detail);
    lisp_report_runtime_callback_error(path, detail);
  }
  free(form);
  return ok;
}

/* Skip a character literal starting at AT, so that a delimiter or quote it
 * names is not taken for structure: '(' and '\\'' in Monad, #\( in Scheme,
 * ?( and ?\( in Elisp.  Returns AT when no literal starts there. */
static const char *skip_character_literal(const char *at, const char *source,
                                          const char *end, bool elisp) {
  if (*at == '\'') {
    if (at + 3 < end && at[1] == '\\' && at[3] == '\'')
      return at + 4;
    if (at + 2 < end && at[1] != '\\' && at[1] != '\'' && at[2] == '\'')
      return at + 3;
  } else if (*at == '#' && at + 2 < end && at[1] == '\\') {
    return at + 3;
  } else if ((elisp || (*at == '?' && at + 1 < end && at[1] == '\\')) &&
             elisp_character_starts_at(at, source, end)) {
    long character;
    const char *after = read_elisp_character(at + 1, end, &character);
    return after ? after : at;
  }
  return at;
}

/* End of the balanced form opening at BEGIN, or NULL when it is unclosed. */
static const char *skip_parenthesized_form(const char *begin,
                                           const char *source, const char *end,
                                           bool elisp) {
  size_t depth = 0;
  for (const char *at = begin; at < end;) {
    const char *after = skip_character_literal(at, source, end, elisp);
    if (after != at) {
      at = after;
    } else if (*at == ';') {
      while (at < end && *at != '\n')
        at++;
    } else if (*at == '"') {
      for (at++; at < end && *at != '"'; at++)
        if (*at == '\\' && at + 1 < end)
          at++;
      if (at < end)
        at++;
    } else {
      if (*at == '(')
        depth++;
      else if (*at == ')' && depth > 0 && --depth == 0)
        return at + 1;
      at++;
    }
  }
  return NULL;
}

/* First significant character at or after AT. */
static const char *skip_blank(const char *at, const char *end) {
  while (at < end) {
    if (isspace((unsigned char)*at)) {
      at++;
    } else if (*at == ';') {
      while (at < end && *at != '\n')
        at++;
    } else {
      break;
    }
  }
  return at;
}

/* End of the expression at BEGIN, or NULL when its syntax is not one that can
 * be delimited without the reader. */
static const char *expression_end(const char *begin, const char *source,
                                  const char *end, bool elisp) {
  const char *at = skip_character_literal(begin, source, end, elisp);
  if (at != begin)
    return at;
  while (at < end && strchr("'`,@#", *at))
    at++;
  if (at == end)
    return NULL;
  if (*at == '(')
    return skip_parenthesized_form(at, source, end, elisp);
  if (*at == '"') {
    for (at++; at < end && *at != '"'; at++)
      if (*at == '\\' && at + 1 < end)
        at++;
    return at < end ? at + 1 : NULL;
  }
  const char *atom = at;
  while (at < end && !isspace((unsigned char)*at) && !strchr("()[]{}\";", *at))
    at++;
  return at == atom || (at < end && strchr("[{", *at)) ? NULL : at;
}

static bool top_level_sequence_next(TopLevelSequence *sequence,
                                    const char **begin, const char **end) {
  const char *at = skip_blank(sequence->at, sequence->end);
  if (at == sequence->end)
    return false;
  const char *after =
      expression_end(at, sequence->source, sequence->end, sequence->elisp);
  if (!after)
    return false;
  *begin = at;
  *end = sequence->at = after;
  return true;
}

/* As in Emacs, the forms of a top-level `progn' are themselves top-level.
 * That matters when it holds definitions: compiled as one expression they
 * would be local to it.  Succeeds only for such a sequence. */
static bool top_level_sequence_open(TopLevelSequence *sequence,
                                    const char *source, const char *form,
                                    const char *end, bool elisp) {
  form = skip_blank(form, end);
  if (form == end || *form != '(')
    return false;
  const char *close = skip_parenthesized_form(form, source, end, elisp);
  if (!close || skip_blank(close, end) != end)
    return false;
  const char *head = form + 1, *body = head;
  while (body < close && (isalpha((unsigned char)*body)))
    body++;
  size_t length = (size_t)(body - head);
  if (length != 5 || !isspace((unsigned char)*body) ||
      (strncmp(head, "begin", 5) != 0 && strncmp(head, "progn", 5) != 0))
    return false;

  *sequence = (TopLevelSequence){
      .at = body, .source = source, .end = close - 1, .elisp = elisp};
  bool defines = false;
  TopLevelSequence scan = *sequence, nested;
  const char *begin, *after;
  while (top_level_sequence_next(&scan, &begin, &after))
    defines = defines || strncmp(begin, "(def", 4) == 0 ||
              strncmp(begin, "(setq ", 6) == 0 ||
              (*begin == '(' && top_level_sequence_open(&nested, source, begin,
                                                        after, elisp));
  return defines && skip_blank(scan.at, scan.end) == scan.end;
}

/* Whether an earlier form of the FILE that FORM is in defines NAME.  A file is
 * compiled as a whole, so the image may not know about it yet. */
static bool defined_before(const char *file, const char *form,
                           const char *name) {
  size_t length = strlen(name);
  for (const char *at = file; (at = strstr(at, name)) && at < form;
       at += length) {
    const char *line = at;
    while (line > file && line[-1] != '\n' && line[-1] != '(')
      line--;
    bool whole = isspace((unsigned char)at[length]) || at[length] == ')';
    if (whole && line > file && line[-1] == '(' &&
        (strncmp(line, "def", 3) == 0 || strncmp(line, "setq ", 5) == 0) &&
        strcspn(line, " \t") + strspn(line + strcspn(line, " \t"), " \t") ==
            (size_t)(at - line))
      return true;
  }
  return false;
}

/* A top-level (setq NAME VALUE ...) makes the variables that don't exist yet:
 * code compiled later has to find them. */
static bool define_setq_targets(GlemaxMonadImage *image, const char *file,
                                const char *form, const char *end, bool elisp) {
  if (end - form < 6 || strncmp(form, "(setq", 5) != 0 ||
      !isspace((unsigned char)form[5]))
    return true;
  const char *close = expression_end(form, form, end, elisp);
  for (const char *at = form + 5; close && at;) {
    at = skip_blank(at, close);
    size_t length = strcspn(at, " \t\r\n()\"';");
    if (!length || length > 200 || at + length >= close)
      break;
    char name[201], definition[240];
    memcpy(name, at, length);
    name[length] = '\0';
    if (!glemax_monad_image_binding_exists(image, name) &&
        !(file && defined_before(file, form, name))) {
      snprintf(definition, sizeof(definition), "(define %s nil)", name);
      if (!monad_live_evaluator_run_quiet(image->evaluator, definition))
        return false;
    }
    at = expression_end(skip_blank(at + length, close), form, close, elisp);
  }
  return true;
}

/* The form that records the `interactive' clause of the definition FORM, or
 * NULL when it has none.  An expression there computes the arguments, and only
 * for an interactive call, so it is recorded as a procedure. */
static char *command_registration(const char *form, bool elisp) {
  const char *end = form + strlen(form);
  const char *at = skip_blank(form, end);
  bool defun = strncmp(at, "(defun ", 7) == 0;
  if (!defun && strncmp(at, "(define (", 9) != 0)
    return NULL;
  const char *name = skip_blank(at + (defun ? 7 : 9), end);
  size_t name_length = strcspn(name, " \t\n()");
  const char *signature =
      defun ? skip_blank(name + name_length, end) : strchr(at + 1, '(');
  if (!name_length || !signature || *signature != '(')
    return NULL;
  at = skip_parenthesized_form(signature, form, end, elisp);
  for (; at; at = expression_end(at, form, end, elisp)) {
    at = skip_blank(at, end);
    if (strncmp(at, "(interactive", 12) == 0 &&
        (at[12] == ')' || isspace((unsigned char)at[12])))
      break;
    if (*at != '"' && strncmp(at, "(declare ", 9) != 0)
      return NULL;
  }
  const char *close = at ? expression_end(at, form, end, elisp) : NULL;
  if (!close)
    return NULL;
  const char *spec = skip_blank(at + 12, close), *spec_end = close - 1;
  bool literal = spec == spec_end || *spec == '"';
  char *registration = NULL;
  if (asprintf(&registration, "(set-procedure-property! %.*s "
                              "'interactive-spec %s%.*s%s)",
               (int)name_length, name, literal ? "" : "(lambda () ",
               spec == spec_end ? 2 : (int)(spec_end - spec),
               spec == spec_end ? "\"\"" : spec, literal ? "" : ")") < 0)
    return NULL;
  return registration;
}

/* End of the top-level form at BEGIN, its first significant character.
 *
 * A parenthesized form ends at its closing delimiter, so any number of them
 * may share a line.  Text after it that opens no new form continues the
 * expression in infix notation, up to the end of the line.  A Wisp form has no
 * delimiters and extends to the next blank line. */
static const char *top_level_form_end(const char *begin, const char *source,
                                      const char *end, bool elisp) {
  if (*begin == '(') {
    const char *close = skip_parenthesized_form(begin, source, end, elisp);
    if (!close)
      return end;
    const char *next = close;
    while (next < end && (*next == ' ' || *next == '\t' || *next == '\r'))
      next++;
    if (next == end || *next == '\n' || *next == ';' ||
        (*next == '(' && (elisp || next != close)))
      return close;
    const char *line_end = memchr(next, '\n', (size_t)(end - next));
    return line_end ? line_end : end;
  }
  for (const char *line = begin;;) {
    const char *line_end = memchr(line, '\n', (size_t)(end - line));
    if (!line_end)
      return end;
    line = line_end + 1;
    const char *first = line;
    while (first < end && (*first == ' ' || *first == '\t' || *first == '\r'))
      first++;
    if (first == end || *first == '\n' || *first == ';')
      return line;
  }
}

/* The evaluator accepts one complete form per submission; a module file holds
 * any number of them. */
static bool eval_monad_file_forms(GlemaxMonadImage *image, const char *path,
                                  const char *source, bool report) {
  SourcePosition position = {.start = source, .at = source};
  const char *end = source + strlen(source);
  bool elisp = path_is_elisp(path), ok = true;

  for (const char *at = source; at < end;) {
    if (isspace((unsigned char)*at)) {
      at++;
    } else if (*at == ';') {
      while (at < end && *at != '\n')
        at++;
    } else {
      const char *form_end = top_level_form_end(at, source, end, elisp);
      if (!eval_monad_file_form(image, path, &position, at, form_end, report)) {
        /* One form that cannot be compiled does not cost the rest of a file. */
        if (!elisp || !report)
          return false;
        ok = false;
      }
      at = form_end;
    }
  }
  return ok;
}

/* Compiling a file as one unit is much faster, but nothing in it runs until
 * all of it compiles.  Loading must behave as if each form were evaluated
 * before the next is read, so when that attempt fails without having run,
 * the forms are evaluated one by one. */
static bool eval_monad_file_batch(GlemaxMonadImage *image, const char *path,
                                  const char *source, bool *finished) {
  MonadLiveEvaluator *evaluator = image->evaluator;
  const char *setting = getenv("GLEMAX_BATCH_MODULES");
  *finished = false;
  if ((setting && strcmp(setting, "0") == 0) ||
      !monad_live_evaluator_batch_begin(evaluator))
    return false;
  monad_live_evaluator_hold_diagnostics(evaluator);
  bool compiled = eval_monad_file_forms(image, path, source, false);
  image_mark_documentation_dirty(image); // The forms may ask what is defined
  bool ok = monad_live_evaluator_batch_end(evaluator, compiled);
  *finished = ok || (compiled && monad_live_evaluator_batch_ran(evaluator));
  monad_live_evaluator_release_diagnostics(evaluator, *finished);
  if (!*finished && getenv("GLEMAX_TRACE_COMPILER"))
    fprintf(stderr, "%s cannot be one batch: %.600s\n", path,
            glemax_monad_image_last_diagnostic(image)
                ? glemax_monad_image_last_diagnostic(image)
                : "no reason");
  return ok;
}

/* The Emacs Lisp being evaluated, and what it was expanded to. */
static const char *elisp_source, *elisp_expansion;

static char *expand_with_late_calls(const GlemaxMonadImage *image,
                                    const char *path, const char *source) {
  if (source != elisp_expansion || !elisp_source)
    return NULL;
  char *name = NULL, *error = NULL, *ran = NULL;
  if (asprintf(&name, "%s (late)", path) < 0)
    return NULL;
  const char *ran_then = NULL;
  const char *baked = image->started
                          ? NULL
                          : elisp_cache_find(name, elisp_source, &ran_then);
  if (baked)
    elisp_run_again(ran_then);
  char *plain;
  if (baked) {
    plain = strdup(baked);
  } else {
    elisp_call_late(true);
    plain = elisp_expand_recording(elisp_source, &error, &ran);
    elisp_call_late(false);
    if (plain && lisp_core_recording_image())
      elisp_cache_add(name, elisp_source, plain, ran ? ran : "");
  }
  free(name);
  free(error);
  free(ran);
  char *expanded = plain ? expand_mode_definitions(plain) : NULL;
  if (!expanded)
    return plain;
  free(plain);
  return expanded;
}

static bool eval_monad_file_source(GlemaxMonadImage *image, const char *path,
                                   const char *source) {
  bool finished;
  bool ok = eval_monad_file_batch(image, path, source, &finished);
  if (!finished) {
    char *late = path_is_elisp(path)
                     ? expand_with_late_calls(image, path, source)
                     : NULL;
    ok = eval_monad_file_forms(image, path, late ? late : source, true);
    free(late);
  }
  /* Reflection metadata is published once per module: copying the binding
   * table after every form would be quadratic.  A module that failed may have
   * defined something before that. */
  image_mark_documentation_dirty(image);
  host_variables_collect();
  return ok;
}

static bool eval_expanded_source(GlemaxMonadImage *image, const char *name,
                                    const char *source) {
  InterpretStatus status = image_interpret(image, name, source, false);
  if (status == INTERPRET_FAILED)
    image_report_failure(name, NULL, image->interpreter_error);
  return status == INTERPRET_UNSUPPORTED
             ? eval_monad_file_source(image, name, source)
             : status == INTERPRET_OK;
}

bool glemax_monad_image_eval_source(GlemaxMonadImage *image, const char *name,
                                    const char *source) {
  char *plain = NULL;
  const char *outer_source = elisp_source, *outer_expansion = elisp_expansion;
  elisp_source = NULL;
  if (source && path_is_elisp(name)) {
    elisp_source = source;
    char *error = NULL;
    const char *ran = NULL;
    char *evaluated = NULL;
    const char *baked =
        image->started ? NULL : elisp_cache_find(name, source, &ran);
    if (baked)
      elisp_run_again(ran);
    plain = baked ? strdup(baked)
                  : elisp_expand_recording(source, &error, &evaluated);
    if (!plain) {
      free(evaluated);
      image_report_failure(name, NULL, error);
      free(error);
      return false;
    }
    if (lisp_core_recording_image())
      elisp_cache_add(name, source, plain, evaluated ? evaluated : "");
    free(evaluated);
    source = plain;
    if (image->started && getenv("GLEMAX_TRACE_ELISP"))
      fprintf(stderr, "%s\n", plain);
  }
  char *expanded = source ? expand_mode_definitions(source) : NULL;
  elisp_expansion = expanded ? expanded : source;
  bool ok = eval_expanded_source(image, name, elisp_expansion);
  elisp_source = outer_source;
  elisp_expansion = outer_expansion;
  free(expanded);
  free(plain);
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
    ok = glemax_monad_image_eval_source(image, path, source);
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
  primitive->direct = condition_primitive(name);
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

void glemax_monad_image_watch_strings(void (*copied)(const char *from,
                                                     const char *to)) {
  rt_string_copied = copied;
}

int glemax_profile_enter(const char *name) {
  if (!rt_profile_call_stack_enabled)
    return -1;
  int depth = rt_profile_call_depth();
  /* `list' is `builtin-list' where the compiler has one of its own. */
  rt_profile_call_enter(strncmp(name, "builtin-", 8) == 0 ? name + 8 : name);
  return depth;
}

void glemax_profile_leave(int depth) { rt_profile_call_restore(depth); }

/* The same for a call of PROCEDURE, unless its compiled code does it. */
int glemax_profile_enter_procedure(Lisp procedure) {
  if (!rt_profile_call_stack_enabled)
    return -1;
  monad_error_t error = {0};
  monad_dynamic_native_fn function;
  void *context;
  if (monad_value_procedure_target(procedure, &function, &context, &error) ==
          MONAD_OK &&
      function == call_runtime_closure)
    return -1;
  const char *name = NULL;
  size_t minimum = 0, maximum = 0;
  if (monad_value_procedure_info(procedure, &name, &minimum, &maximum,
                                 &error) != MONAD_OK ||
      !name || !*name)
    name = "<anonymous>";
  return glemax_profile_enter(name);
}

int glemax_profile_depth(void) {
  return rt_profile_call_stack_enabled ? rt_profile_call_depth() : -1;
}

static Lisp keep_call_stack(Lisp keep) {
  profiler_keep_call_stack(lisp_is_true(keep));
  return lisp_own(keep);
}

void init_call_stack_bindings(void) {
  lisp_c_define_gsubr("debugger-keep-calls", 1, 0, 0, keep_call_stack);
}
void glemax_note_error(void) { rt_profile_note_error(); }
void glemax_forget_error(void) { rt_profile_forget_error(); }

Lisp glemax_error_calls(void) {
  const char(*calls)[64];
  size_t count = rt_profile_error_calls(&calls);
  Lisp list = lisp_own(LISP_NIL);
  while (count--) {
    const char *name = calls[count];
    Lisp call = lisp_own(LISP_NIL);
    GlemaxMonadDefinitionInfo info = {0};
    if (glemax_monad_image_definition_info(active_image, name, &info) &&
        info.has_source) {
      Lisp line = lisp_int(info.line);
      Lisp file = lisp_string(info.source_name);
      Lisp tail = lisp_cons(line, call);
      lisp_drop(&call);
      call = lisp_cons(file, tail);
      lisp_drop(&tail);
      lisp_drop(&line);
      lisp_drop(&file);
    }
    if (strncmp(name, "__anon", 6) == 0)
      name = "lambda";
    static const char renamed[] = "elisp--"; // To let Monad have the name
    if (strncmp(name, renamed, sizeof(renamed) - 1) == 0 && !info.has_source)
      name += sizeof(renamed) - 1;
    Lisp first = lisp_string(name);
    Lisp whole = lisp_cons(first, call);
    Lisp longer = lisp_cons(whole, list);
    lisp_drop(&first);
    lisp_drop(&call);
    lisp_drop(&whole);
    lisp_drop(&list);
    list = longer;
  }
  return list;
}
