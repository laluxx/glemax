/* lispcore.c — the dynamic Lisp layer's substrate: object-space boot,
 * value helpers, global environment, definition index, property registry,
 * the error protocol, printing, and the reader. */

#include "util.h"
#include "string_props.h"
#include "marker.h"
#include "buffer.h"
#include "condition.h"
#include "lisp_internal.h"
#include "tables.h"

#include <stdarg.h>
#include <stdio.h>
#include <math.h>
#include <stdlib.h>
#include <unistd.h>
#include <string.h>
#include <time.h>

/* POSIX pipe helpers are hidden by strict C23 feature profiles in the small
 * embedding test binaries; keep the host ABI explicit here. */
extern FILE *popen(const char *command, const char *mode);
extern int pclose(FILE *stream);
extern char *realpath(const char *restrict path, char *restrict resolved_path);

#include "monad_host.h"
#include "monad_image.h"

/* ── Runtime state ─────────────────────────────────────────────────────── */

GlemaxMonadHost editor_monad_host;
static bool batch_mode;
static bool monad_core_disabled;
static GlemaxMonadImage *editor_monad_image;
static const char *current_loading_source;

/* The files that are being loaded, innermost first.  One that needs itself
 * through another, as `project' and `xref' do, is not started again. */
typedef struct LoadingFile {
  const char *path;
  const struct LoadingFile *outer;
} LoadingFile;
static const LoadingFile *loading_files;
static void die(const char *what, monad_error_t *error);

typedef struct {
  bool active;
  size_t actual;
  size_t minimum;
  size_t maximum;
} CallArityDiagnostic;

static CallArityDiagnostic call_arity_diagnostic;

void lisp_clear_call_arity_diagnostic(void) {
  call_arity_diagnostic = (CallArityDiagnostic){0};
}

bool lisp_take_call_arity_diagnostic(size_t *actual, size_t *minimum,
                                     size_t *maximum) {
  if (!call_arity_diagnostic.active)
    return false;
  if (actual)
    *actual = call_arity_diagnostic.actual;
  if (minimum)
    *minimum = call_arity_diagnostic.minimum;
  if (maximum)
    *maximum = call_arity_diagnostic.maximum;
  call_arity_diagnostic.active = false;
  return true;
}

/* C-side lookups are substantially more frequent than image edits (the
 * modeline and timer dispatch both use them).  Keep the converted boundary
 * value in a small hash table so the hot path is a string hash plus one
 * pointer retain, rather than a compiler lookup, closure materialization, and
 * RuntimeValue conversion on every frame.  This cache is intentionally
 * invalidated at every image mutation boundary below; converted values are
 * snapshots and must never outlive the image state that produced them. */
#define IMAGE_LOOKUP_CACHE_BUCKETS 256
typedef struct ImageLookupCacheEntry {
  char *name;
  Lisp value; /* retained converted value, NIL for a miss */
  bool found;
  const void *cell; // Where compiled code assigns the variable, if known
  size_t cell_size;
  uint64_t cell_contents;
  uint64_t generation;
  struct ImageLookupCacheEntry *next;
} ImageLookupCacheEntry;
static ImageLookupCacheEntry *image_lookup_cache[IMAGE_LOOKUP_CACHE_BUCKETS];
static uint64_t image_lookup_cache_generation = 1;

static size_t image_lookup_cache_bucket(const char *name) {
  size_t hash = 5381;
  for (const unsigned char *p = (const unsigned char *)name; *p; ++p)
    hash = hash * 33u ^ *p;
  return hash % IMAGE_LOOKUP_CACHE_BUCKETS;
}

void lisp_image_lookup_cache_clear(void) {
  for (size_t i = 0; i < IMAGE_LOOKUP_CACHE_BUCKETS; ++i) {
    ImageLookupCacheEntry *entry = image_lookup_cache[i];
    image_lookup_cache[i] = NULL;
    while (entry) {
      ImageLookupCacheEntry *next = entry->next;
      free(entry->name);
      lisp_unref(&entry->value);
      free(entry);
      entry = next;
    }
  }
  if (++image_lookup_cache_generation == 0)
    image_lookup_cache_generation = 1;
}

void lisp_image_lookup_cache_invalidate(void) {
  if (++image_lookup_cache_generation == 0)
    image_lookup_cache_generation = 1;
}

static ImageLookupCacheEntry *image_lookup_cache_find(const char *name) {
  ImageLookupCacheEntry **link =
      &image_lookup_cache[image_lookup_cache_bucket(name)];
  while (*link) {
    ImageLookupCacheEntry *entry = *link;
    if (entry->generation != image_lookup_cache_generation ||
        (entry->cell &&
         memcmp(entry->cell, &entry->cell_contents, entry->cell_size) != 0)) {
      *link = entry->next;
      free(entry->name);
      lisp_unref(&entry->value);
      free(entry);
      continue;
    }
    if (strcmp(entry->name, name) == 0)
      return entry;
    link = &entry->next;
  }
  return NULL;
}

static ImageLookupCacheEntry *
image_lookup_cache_insert(const char *name, Lisp value, bool found) {
  ImageLookupCacheEntry *entry = calloc(1, sizeof(*entry));
  if (!entry)
    die("image lookup cache allocation failed", NULL);
  entry->name = strdup(name);
  if (!entry->name)
    die("image lookup cache name allocation failed", NULL);
  lisp_ref(&entry->value, value);
  entry->found = found;
  entry->generation = image_lookup_cache_generation;
  int kind = 0;
  if (found && glemax_monad_image_binding_scalar(editor_monad_image, name,
                                                 &entry->cell,
                                                 &entry->cell_size, &kind) &&
      entry->cell_size <= sizeof(entry->cell_contents))
    memcpy(&entry->cell_contents, entry->cell, entry->cell_size);
  else
    entry->cell = NULL;
  size_t bucket = image_lookup_cache_bucket(name);
  entry->next = image_lookup_cache[bucket];
  image_lookup_cache[bucket] = entry;
  return entry;
}

typedef struct LoadedMonadFile {
  char *path;
  struct LoadedMonadFile *next;
} LoadedMonadFile;
static LoadedMonadFile *loaded_monad_files;

Lisp LISP_NIL;
Lisp LISP_T;

monad_t *lisp_runtime(void) { return editor_monad_host.runtime; }
LispSpace *lisp_space(void) { return editor_monad_host.space; }
bool lisp_batch_mode(void) { return batch_mode; }
GlemaxMonadImage *lisp_monad_image(void) { return editor_monad_image; }
bool lisp_core_is_booted(void) {
  return editor_monad_image != NULL && editor_monad_host.space != NULL;
}
bool lisp_monad_core_disabled(void) { return monad_core_disabled; }
void lisp_set_monad_core_disabled(bool disabled) {
  monad_core_disabled = disabled;
}

static void die(const char *what, monad_error_t *error) {
  fprintf(stderr, "glemax: %s: %s\n", what,
          error && error->message ? error->message : "unknown error");
  exit(1);
}

static double core_boot_monotonic_seconds(void) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (double)now.tv_sec + (double)now.tv_nsec / 1000000000.0;
}

Lisp lisp_list1(Lisp a) { return lisp_cons(a, LISP_NIL); }

/* ── Singletons ────────────────────────────────────────────────────────── */

Lisp lisp_bool(int truth) { return monad_value_bool(lisp_space(), truth); }

/* ── Constructors ──────────────────────────────────────────────────────── */

Lisp lisp_int(int64_t n) {
  Lisp value = NULL;
  monad_error_t error = {0};
  if (monad_value_make_i64(lisp_space(), n, &value, &error) != MONAD_OK)
    die("could not create integer", &error);
  return value;
}

Lisp lisp_float(double x) {
  Lisp value = NULL;
  monad_error_t error = {0};
  if (monad_value_make_f64(lisp_space(), x, &value, &error) != MONAD_OK)
    die("could not create float", &error);
  return value;
}

Lisp lisp_string_n(const char *bytes, size_t n) {
  if (!bytes) {
    bytes = "";
    n = 0;
  }
  char *hidden = NULL;
  if (n && memchr(bytes, 0, n)) {
    hidden = malloc(n + 1);
    if (!hidden)
      abort();
    memcpy(hidden, bytes, n);
    n = hide_zeros(&hidden, n);
    bytes = hidden;
  }
  Lisp value = NULL;
  monad_error_t error = {0};
  if (monad_value_make_string(lisp_space(), bytes, n, &value, &error) !=
      MONAD_OK)
    die("could not create string", &error);
  free(hidden);
  return value;
}

Lisp lisp_string(const char *utf8) {
  return lisp_string_n(utf8, utf8 ? strlen(utf8) : 0);
}

Lisp lisp_symbol(const char *name) {
  Lisp value = NULL;
  monad_error_t error = {0};
  if (!name || !*name) /* Emacs has such a symbol, `##' */
    lisp_errorf("intern", "A symbol without a name");
  if (monad_value_intern_symbol(lisp_space(), name, &value, &error) != MONAD_OK)
    die("could not intern symbol", &error);
  return value;
}

Lisp lisp_keyword(const char *name) {
  char buffer[256];
  snprintf(buffer, sizeof(buffer), ":%s", name);
  return lisp_symbol(buffer);
}

Lisp lisp_cons(Lisp car, Lisp cdr) {
  Lisp value = NULL;
  monad_error_t error = {0};
  if (monad_value_cons(lisp_space(), car, cdr, &value, &error) != MONAD_OK)
    die("could not create cons", &error);
  return value;
}

Lisp lisp_list2(Lisp a, Lisp b) {
  Lisp tail = lisp_cons(b, LISP_NIL);
  Lisp cell = lisp_cons(a, tail);
  lisp_drop(&tail);
  return cell;
}

Lisp lisp_list3(Lisp a, Lisp b, Lisp c) {
  Lisp rest = lisp_list2(b, c);
  Lisp cell = lisp_cons(a, rest);
  lisp_drop(&rest);
  return cell;
}

Lisp lisp_intern_host_ref(const char *type_name, void *pointer,
                          uint64_t generation) {
  Lisp value = NULL;
  monad_error_t error = {0};
  if (monad_value_intern_host_ref(lisp_space(), type_name, pointer, generation,
                                  &value, &error) != MONAD_OK)
    die("could not create host reference", &error);
  return value;
}

/* ── Predicates and accessors ──────────────────────────────────────────── */

bool lisp_true_p(Lisp v) {
  /* Monad keeps the language booleans as the canonical True/False values,
   * while the low-level embedding predicate is intentionally permissive
   * (every non-nil value is truthy).  Normalize a named false literal at
   * this boundary instead of leaking its symbol representation into editor
   * commands and optional arguments. */
  if (!v || monad_value_kind(v) == MONAD_VALUE_NIL)
    return false;
  if (monad_value_kind(v) == MONAD_VALUE_SYMBOL) {
    const char *name = lisp_symbol_name(v);
    if (name && (!strcmp(name, "False") || !strcmp(name, "false")))
      return false;
  }
  /* Numbers are true, even 0. */
  return lisp_is_number(v) || monad_value_is_true(v);
}
/* False is another name for nil, which Monad code returns as a boolean. */
bool lisp_nil_p(Lisp v) {
  return !v || monad_value_kind(v) == MONAD_VALUE_NIL ||
         (monad_value_kind(v) == MONAD_VALUE_BOOL && !monad_value_is_true(v));
}
bool lisp_is_int(Lisp v) { return v && monad_value_kind(v) == MONAD_VALUE_I64; }
bool lisp_is_float(Lisp v) {
  return v && monad_value_kind(v) == MONAD_VALUE_F64;
}
bool lisp_is_number(Lisp v) { return lisp_is_int(v) || lisp_is_float(v); }
bool lisp_is_string(Lisp v) {
  return v && monad_value_kind(v) == MONAD_VALUE_STRING;
}
bool lisp_is_symbol(Lisp v) {
  return v && monad_value_kind(v) == MONAD_VALUE_SYMBOL;
}
bool lisp_is_cons(Lisp v) {
  return v && monad_value_kind(v) == MONAD_VALUE_CONS;
}
bool lisp_is_procedure(Lisp v) {
  return v && monad_value_kind(v) == MONAD_VALUE_PROCEDURE;
}

bool lisp_is_host_ref(Lisp v, const char *type_name) {
  if (!v || monad_value_kind(v) != MONAD_VALUE_HOST_REF)
    return false;
  if (!type_name)
    return true;
  void *pointer = NULL;
  uint64_t generation = 0;
  monad_error_t error = {0};
  return monad_value_host_ref(v, type_name, &pointer, &generation, &error) ==
         MONAD_OK;
}

Lisp lisp_car(Lisp v) {
  Lisp car = NULL;
  monad_error_t error = {0};
  if (monad_value_car(v, &car, &error) != MONAD_OK) {
    char *printed = lisp_write_to_string(v);
    lisp_throw("wrong-type-arg",
               lisp_list2(lisp_string("car"), lisp_string(printed)));
    free(printed);
  }
  return car;
}

Lisp lisp_cdr(Lisp v) {
  Lisp cdr = NULL;
  monad_error_t error = {0};
  if (monad_value_cdr(v, &cdr, &error) != MONAD_OK) {
    char *printed = lisp_write_to_string(v);
    lisp_throw("wrong-type-arg",
               lisp_list2(lisp_string("cdr"), lisp_string(printed)));
    free(printed);
  }
  return cdr;
}

Lisp lisp_car_borrowed(Lisp v) { return (Lisp)monad_value_car_borrowed(v); }

Lisp lisp_cdr_borrowed(Lisp v) { return (Lisp)monad_value_cdr_borrowed(v); }

Lisp lisp_list_nth(Lisp list, size_t index) {
  Lisp cursor = lisp_own(list);
  size_t i = 0;
  while (lisp_is_cons(cursor)) {
    if (i == index) {
      Lisp item = lisp_car(cursor);
      lisp_drop(&cursor);
      return item;
    }
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
    i++;
  }
  lisp_drop(&cursor);
  return lisp_bool(0);
}

int64_t lisp_c_int(Lisp v) {
  int64_t number = 0;
  if (lisp_is_int(v)) {
    monad_error_t error = {0};
    if (monad_value_as_i64(v, &number, &error) == MONAD_OK)
      return number;
  }
  if (lisp_is_float(v))
    return (int64_t)lisp_c_double(v);
  char *printed = lisp_write_to_string(v);
  lisp_throw("wrong-type-arg",
             lisp_list2(lisp_string("integer"), lisp_string(printed)));
  free(printed);
  return 0;
}

double lisp_c_double(Lisp v) {
  double number = 0;
  monad_error_t error = {0};
  if (lisp_is_float(v) && monad_value_as_f64(v, &number, &error) == MONAD_OK)
    return number;
  if (lisp_is_int(v))
    return (double)lisp_c_int(v);
  char *printed = lisp_write_to_string(v);
  lisp_throw("wrong-type-arg",
             lisp_list2(lisp_string("number"), lisp_string(printed)));
  free(printed);
  return 0;
}

const char *lisp_c_string(Lisp v) {
  const char *bytes = NULL;
  size_t byte_count = 0;
  monad_error_t error = {0};
  monad_status_t status = monad_value_bytes(v, &bytes, &byte_count, &error);
  if (status == MONAD_OK)
    return bytes;
  char *printed = lisp_write_to_string(v);
  lisp_throw("wrong-type-arg",
             lisp_list2(lisp_string("string"), lisp_string(printed)));
  free(printed);
  return "";
}

const char *lisp_symbol_name(Lisp v) {
  if (!lisp_is_symbol(v)) {
    char *printed = lisp_write_to_string(v);
    lisp_throw("wrong-type-arg",
               lisp_list2(lisp_string("symbol"), lisp_string(printed)));
    free(printed);
  }
  return lisp_c_string(v);
}

size_t lisp_string_length(Lisp v) {
  const char *bytes = NULL;
  size_t byte_count = 0;
  monad_error_t error = {0};
  if (monad_value_bytes(v, &bytes, &byte_count, &error) == MONAD_OK)
    return byte_count;
  return 0;
}

static bool named_symbol(Lisp value, const char *name) {
  return lisp_is_symbol(value) && strcmp(lisp_symbol_name(value), name) == 0;
}

/* nil and t are the same objects whether they come from an evaluated
 * expression, a predicate or quoted data. */
static bool is_nil_object(Lisp value) {
  return lisp_nil_p(value) || named_symbol(value, "nil");
}

static bool is_true_object(Lisp value) {
  return (monad_value_kind(value) == MONAD_VALUE_BOOL &&
          monad_value_is_true(value)) ||
         named_symbol(value, "t");
}

bool lisp_eq(Lisp a, Lisp b) {
  if (a == b)
    return true;
  bool left_nil = is_nil_object(a), right_nil = is_nil_object(b);
  if (left_nil || right_nil)
    return left_nil && right_nil;
  bool left_true = is_true_object(a), right_true = is_true_object(b);
  if (left_true || right_true)
    return left_true && right_true;
  /* Monad values do not currently intern symbols by pointer identity.  The
   * Scheme `eq?`/`memq` surface nevertheless has symbol identity semantics:
   * two symbols with the same name denote the same interned symbol.  Keep
   * that invariant at the compatibility boundary instead of requiring every
   * host producer (faces, properties, readers, and the evaluator) to share a
   * particular allocation. */
  if (a && b && lisp_is_symbol(a) && lisp_is_symbol(b))
    return strcmp(lisp_symbol_name(a), lisp_symbol_name(b)) == 0;
  if (lisp_is_procedure(a) && lisp_is_procedure(b))
    return monad_image_same_procedure(a, b);
  /* Fixnum-style semantics: distinct integer/float allocations with the
   * same payload compare as the same object, which scripts that memq over
   * number lists expect. */
  if (a && b && monad_value_kind(a) == monad_value_kind(b) &&
      (monad_value_kind(a) == MONAD_VALUE_I64 ||
       monad_value_kind(a) == MONAD_VALUE_F64)) {
    monad_error_t error = {0};
    if (monad_value_kind(a) == MONAD_VALUE_I64) {
      int64_t left = 0, right = 0;
      monad_value_as_i64(a, &left, &error);
      monad_value_as_i64(b, &right, &error);
      return left == right;
    }
    double left = 0, right = 0;
    monad_value_as_f64(a, &left, &error);
    monad_value_as_f64(b, &right, &error);
    return left == right;
  }
  return false;
}

bool lisp_equal(Lisp a, Lisp b) {
  while (lisp_is_cons(a) && lisp_is_cons(b)) {
    if (!lisp_equal(lisp_car_borrowed(a), lisp_car_borrowed(b)))
      return false;
    a = lisp_cdr_borrowed(a);
    b = lisp_cdr_borrowed(b);
  }
  if (lisp_eq(a, b) || vector_equal(a, b))
    return true;
  Marker *marker = marker_of(a), *other = marker ? marker_of(b) : NULL;
  if (other)
    return marker->buffer == other->buffer &&
           marker->position == other->position;
  int equal = 0;
  monad_error_t error = {0};
  if (monad_value_equal(a, b, &equal, &error) != MONAD_OK)
    return false;
  return equal;
}

/* ── Reference management ──────────────────────────────────────────────── */

void lisp_ref(Lisp *slot, Lisp v) {
  if (v)
    monad_value_retain(v);
  if (slot && *slot)
    monad_value_release(*slot);
  if (slot)
    *slot = v;
}

void lisp_unref(Lisp *slot) {
  if (slot && *slot) {
    monad_value_release(*slot);
    *slot = NULL;
  }
}

Lisp lisp_own(Lisp v) {
  if (v)
    monad_value_retain(v);
  return v;
}

void lisp_drop(Lisp *v) {
  if (v && *v) {
    monad_value_release(*v);
    *v = NULL;
  }
}

/* ── Error protocol ────────────────────────────────────────────────────── */

ProtectedFrame *lisp_protected_top;
const char *lisp_throw_key;
char *lisp_throw_message;
Lisp lisp_throw_data;

static bool signaling_again;

void lisp_throw_again(const char *key, Lisp data, char *message) {
  signaling_again = true;
  lisp_throw_with_message(key, data, message);
}

static void throw_impl(const char *key, Lisp data, char *message_owned) {
  /* message_owned (may be NULL) replaces any previous preformatted
   * message; passing NULL clears it. */
  free(lisp_throw_message);
  lisp_throw_message = message_owned;
  lisp_drop(&lisp_throw_data);
  lisp_throw_key = key;
  lisp_throw_data = data;
  if (!lisp_protected_top) {
    char *rendered = lisp_error_message();
    fprintf(stderr, "\nMonad diagnostic\n");
    fprintf(stderr, "  phase: host bridge\n");
    fprintf(stderr, "  severity: error\n");
    fprintf(stderr, "  kind: %s\n", key ? key : "error");
    fprintf(stderr, "  message: %s\n", rendered ? rendered : "unhandled error");
    fprintf(stderr, "  hint: correct the reported form and retry\n");
    free(rendered);
    exit(255);
  }
  if (!signaling_again && !(key && key[0] == ' ')) /* `throw' is none */
    glemax_note_error();
  signaling_again = false;
  glemax_profile_leave(lisp_protected_top->calls);
  longjmp(lisp_protected_top->target, 1);
}

void lisp_throw(const char *key, Lisp data) { throw_impl(key, data, NULL); }

void lisp_throw_with_message(const char *key, Lisp data, char *message) {
  throw_impl(key, data, message);
}

void lisp_errorf(const char *subr, const char *fmt, ...) {
  char formatted[1024];
  va_list args;
  va_start(args, fmt);
  vsnprintf(formatted, sizeof(formatted), fmt, args);
  va_end(args);
  char *message = malloc(strlen(formatted) + 1);
  if (message)
    strcpy(message, formatted);
  throw_impl("misc-error",
             subr ? lisp_list2(lisp_symbol(subr), LISP_NIL) : LISP_NIL,
             message);
}

char *lisp_error_message(void) {
  if (lisp_throw_message) {
    char *copy = malloc(strlen(lisp_throw_message) + 1);
    if (copy)
      strcpy(copy, lisp_throw_message);
    return copy;
  }
  if (lisp_throw_key && strcmp(lisp_throw_key, "misc-error") == 0 &&
      lisp_is_cons(lisp_throw_data)) {
    Lisp rest = lisp_cdr(lisp_throw_data);
    Lisp msg = lisp_car(lisp_is_cons(rest) ? rest : lisp_throw_data);
    char *rendered = lisp_is_string(msg)
                         ? lisp_display_to_string(msg)
                         : lisp_write_to_string(lisp_throw_data);
    lisp_drop(&rest);
    lisp_drop(&msg);
    return rendered;
  }
  const char *key = lisp_throw_key ? lisp_throw_key : "error";
  char buffer[256];
  if (lisp_nil_p(lisp_throw_data) || !lisp_throw_data) {
    snprintf(buffer, sizeof(buffer), "%s", key);
  } else {
    char *printed = lisp_write_to_string(lisp_throw_data);
    snprintf(buffer, sizeof(buffer), "%s: %s", key, printed ? printed : "");
    free(printed);
  }
  char *copy = malloc(strlen(buffer) + 1);
  if (copy)
    strcpy(copy, buffer);
  return copy;
}

char *lisp_take_error(void) {
  char *message = lisp_error_message();
  free(lisp_throw_message);
  lisp_throw_message = NULL;
  lisp_drop(&lisp_throw_data);
  lisp_throw_key = NULL;
  return message;
}

char *lisp_eval_string_protected(const char *script, Lisp *result) {
  ProtectedFrame frame;
  frame.previous = lisp_protected_top;
  frame.calls = glemax_profile_depth();
  lisp_protected_top = &frame;
  if (setjmp(frame.target)) {
    lisp_protected_top = frame.previous;
    if (result)
      *result = LISP_NIL;
    return lisp_take_error();
  }
  /* As when the image was baked, which is to recognize this. */
  if (!lisp_monad_eval_quiet(script))
    lisp_misc_error("eval", "Monad evaluation failed", LISP_NIL);
  Lisp value = lisp_own(LISP_NIL);
  lisp_protected_top = frame.previous;
  if (result)
    *result = value;
  else
    lisp_drop(&value);
  return NULL;
}

char *lisp_call_protected(Lisp proc, size_t argc, const Lisp *argv,
                          Lisp *result) {
  ProtectedFrame frame;
  frame.previous = lisp_protected_top;
  frame.calls = glemax_profile_depth();
  lisp_protected_top = &frame;
  if (setjmp(frame.target)) {
    lisp_protected_top = frame.previous;
    if (result)
      *result = LISP_NIL;
    return lisp_take_error();
  }
  Lisp value = lisp_call(proc, argc, argv);
  lisp_protected_top = frame.previous;
  if (result)
    *result = value;
  else
    lisp_drop(&value);
  return NULL;
}

/* ── Definition index ──────────────────────────────────────────────────── */

typedef struct DefEntry {
  char *name;
  Lisp procedure; /* retained when it is a procedure */
  monad_dynamic_binding_t *binding;
  bool is_command;
  bool forgotten; /* The binding stays, but nothing looks at it */
  struct DefEntry *next;
} DefEntry;

#define DEF_BUCKETS 512
static DefEntry *def_buckets[DEF_BUCKETS];
static DefEntry **def_index;
static size_t def_count_total;
static uint64_t def_generation;

static size_t def_bucket(const char *name) {
  size_t hash = 5381;
  for (const unsigned char *p = (const unsigned char *)name; *p; p++)
    hash = hash * 33 + *p;
  return hash % DEF_BUCKETS;
}

static DefEntry *def_find(const char *name) {
  for (DefEntry *e = def_buckets[def_bucket(name)]; e; e = e->next)
    if (strcmp(e->name, name) == 0)
      return e;
  return NULL;
}

bool lisp_is_host_primitive(const char *name) {
  DefEntry *entry = def_find(name);
  return entry && entry->procedure;
}

Lisp lisp_host_primitive(const char *name) {
  DefEntry *entry = def_find(name);
  return entry && entry->procedure ? lisp_own(entry->procedure) : NULL;
}

static DefEntry *def_intern(const char *name) {
  DefEntry *existing = def_find(name);
  if (existing)
    return existing;
  DefEntry *entry = calloc(1, sizeof(*entry));
  if (!entry)
    die("definition index allocation failed", NULL);
  entry->name = strdup(name);
  DefEntry **grown = realloc(def_index, (def_count_total + 1) * sizeof(*grown));
  if (!grown)
    die("definition index allocation failed", NULL);
  def_index = grown;
  def_index[def_count_total] = entry;
  entry->next = def_buckets[def_bucket(name)];
  def_buckets[def_bucket(name)] = entry;
  def_count_total++;
  return entry;
}

void lisp_record_definition(const char *name, monad_dynamic_binding_t *binding,
                            Lisp procedure) {
  DefEntry *entry = def_intern(name);
  entry->binding = binding;
  entry->forgotten = false;
  if (procedure && lisp_is_procedure(procedure)) {
    lisp_ref(&entry->procedure, procedure);
  } else {
    lisp_unref(&entry->procedure);
    entry->is_command = false;
  }
  def_generation++;
}

static void def_mark_command(Lisp proc) {
  for (size_t i = 0; i < DEF_BUCKETS; i++)
    for (DefEntry *e = def_buckets[i]; e; e = e->next)
      if (e->procedure == proc && !e->is_command) {
        e->is_command = true;
        def_generation++;
      }
}

void lisp_mark_interactive_procedure(Lisp procedure, const char *name) {
  if (!procedure || !lisp_is_procedure(procedure) || !name || !*name)
    return;
  Lisp property = lisp_from_locale_symbol("interactive-spec");
  Lisp current = lisp_procedure_property(procedure, property);
  if (!lisp_is_string(current) && !lisp_is_procedure(current)) {
    Lisp empty = lisp_from_locale_string("");
    lisp_set_procedure_property_x(procedure, property, empty);
    lisp_drop(&empty);
  }
  lisp_drop(&current);
  lisp_drop(&property);
  /* Keymap loading and property initialization can discover the same
   * command several times.  Avoid retaining the procedure repeatedly in
   * the definition index: that both wastes image memory and makes repeated
   * startup/module loads look like a leak. */
  DefEntry *entry = def_find(name);
  /* A primitive comes back from the image without its optional arguments:
   * keep the one that has them, unless Monad code redefined the name. */
  bool primitive = false;
  if (entry && entry->procedure && entry->binding) {
    GlemaxMonadDefinitionInfo info = {0};
    primitive = !glemax_monad_image_definition_info(lisp_monad_image(), name,
                                                    &info) ||
                !info.has_source;
  }
  if (!primitive && (!entry || entry->procedure != procedure))
    lisp_record_definition(name, NULL, procedure);
  entry = def_find(name);
  if (entry && !entry->is_command) {
    entry->is_command = true;
    def_generation++;
  }
}

size_t lisp_definition_count(void) { return def_count_total; }
uint64_t lisp_definition_generation(void) { return def_generation; }
bool lisp_definition_is_function_name(const char *name) {
  DefEntry *entry = name ? def_find(name) : NULL;
  return entry && entry->procedure && lisp_is_procedure(entry->procedure);
}

static const DefEntry *def_at(size_t index) {
  return index < def_count_total ? def_index[index] : NULL;
}

const char *lisp_definition_name(size_t index) {
  const DefEntry *entry = def_at(index);
  return entry ? entry->name : NULL;
}

bool lisp_definition_is_command(size_t index) {
  const DefEntry *entry = def_at(index);
  return entry && entry->is_command;
}

bool lisp_lookup_definition_is_command(const char *name) {
  DefEntry *entry = def_find(name);
  return entry && entry->is_command;
}

Lisp lisp_lookup_canonical_command(const char *name, bool *found) {
  if (found)
    *found = false;
  DefEntry *entry = name ? def_find(name) : NULL;
  if (!entry || !entry->is_command || !entry->procedure ||
      !lisp_is_procedure(entry->procedure))
    return lisp_own(LISP_NIL);
  if (found)
    *found = true;
  return lisp_own(entry->procedure);
}

Lisp lisp_command_names(void) {
  Lisp result = lisp_own(LISP_NIL);
  for (size_t index = lisp_definition_count(); index > 0; index--) {
    size_t current = index - 1;
    if (!lisp_definition_is_command(current))
      continue;
    const char *name = lisp_definition_name(current);
    if (!name)
      continue;
    Lisp symbol = lisp_symbol(name);
    Lisp next = lisp_cons(symbol, result);
    lisp_drop(&symbol);
    lisp_drop(&result);
    result = next;
  }
  /* Image procedures enter this index when their interactive-spec is set
   * (or when a keymap binds them).  Do not reflect over every image
   * documentation record here: M-x is a hot interactive path and a full
   * image scan made the editor visibly stall before the prompt appeared. */
  return result;
}

/* ── Property registry ─────────────────────────────────────────────────── */

typedef struct PropEntry {
  Lisp object; /* retained */
  struct PropItem *items;
  struct PropEntry *next;
} PropEntry;

typedef struct PropItem {
  char *key;
  Lisp value; /* retained */
  struct PropItem *next;
} PropItem;

/* The objects that have properties, by address. */
enum { PROP_BUCKETS = 4096 };
static PropEntry *prop_entries[PROP_BUCKETS];

static PropEntry **prop_bucket(Lisp object) {
  uint64_t address = (uint64_t)(uintptr_t)object;
  return &prop_entries[(address * 0x9E3779B97F4A7C15u) >> 52];
}

static PropEntry *prop_find(Lisp object, bool create) {
  PropEntry **bucket = prop_bucket(object);
  for (PropEntry *e = *bucket; e; e = e->next)
    if (e->object == object)
      return e;
  if (!create)
    return NULL;
  PropEntry *entry = calloc(1, sizeof(*entry));
  if (!entry)
    die("property registry allocation failed", NULL);
  lisp_ref(&entry->object, object);
  entry->next = *bucket;
  *bucket = entry;
  return entry;
}

void lisp_set_property(Lisp obj, const char *key, Lisp value) {
  PropEntry *entry = prop_find(obj, true);
  if (!key)
    return;
  for (PropItem *item = entry->items; item; item = item->next) {
    if (strcmp(item->key, key) == 0) {
      lisp_ref(&item->value, value);
      if (strcmp(key, "interactive-spec") == 0)
        def_mark_command(obj);
      return;
    }
  }
  PropItem *item = calloc(1, sizeof(*item));
  if (!item)
    die("property allocation failed", NULL);
  item->key = strdup(key);
  if (!item->key)
    die("property key allocation failed", NULL);
  lisp_ref(&item->value, value);
  item->next = entry->items;
  entry->items = item;
  if (strcmp(key, "interactive-spec") == 0)
    def_mark_command(obj);
}

Lisp lisp_property(Lisp obj, const char *key, bool *found) {
  PropEntry *entry = prop_find(obj, false);
  if (found)
    *found = false;
  if (!entry)
    return lisp_bool(0);
  for (PropItem *item = entry->items; item; item = item->next) {
    if (strcmp(item->key, key ? key : "") == 0) {
      if (found)
        *found = true;
      return lisp_own(item->value);
    }
  }
  return lisp_bool(0);
}

void lisp_forget_properties(Lisp obj) {
  PropEntry **link = prop_bucket(obj);
  while (*link) {
    if ((*link)->object == obj) {
      PropEntry *dead = *link;
      *link = dead->next;
      lisp_unref(&dead->object);
      while (dead->items) {
        PropItem *item = dead->items;
        dead->items = item->next;
        free(item->key);
        lisp_unref(&item->value);
        free(item);
      }
      free(dead);
      return;
    }
    link = &(*link)->next;
  }
}

/* ── Global environment ────────────────────────────────────────────────── */

static monad_dynamic_binding_t *global_find(const char *name) {
  DefEntry *entry = def_find(name);
  if (entry && entry->forgotten)
    return NULL;
  monad_dynamic_binding_t *binding = NULL;
  monad_error_t error = {0};
  monad_status_t status =
      monad_dynamic_find(lisp_space(), name, &binding, &error);
  return status == MONAD_OK ? binding : NULL;
}

void lisp_define_procedure(const char *name, size_t min_arity, size_t max_arity,
                           LispPrimitive fn, void *context, const char *doc) {
  monad_dynamic_procedure_descriptor_t descriptor;
  monad_dynamic_procedure_descriptor_init(&descriptor);
  descriptor.name = name;
  descriptor.docstring = doc ? doc : "";
  descriptor.minimum_arity = min_arity;
  descriptor.maximum_arity = max_arity;
  descriptor.function = fn;
  descriptor.context = context;
  monad_error_t error = {0};
  monad_dynamic_binding_t *binding = NULL;
  if (monad_dynamic_define_procedure(lisp_space(), &descriptor, &binding,
                                     &error) != MONAD_OK)
    die("procedure registration failed", &error);
  def_intern(name)->binding = binding;
  def_intern(name)->forgotten = false;
  if (binding) {
    Lisp proc = NULL;
    if (monad_dynamic_binding_get_function(binding, &proc, &error) ==
        MONAD_OK) {
      lisp_record_definition(name, binding, proc);
      lisp_drop(&proc);
    }
  }
}

Lisp lisp_make_function(const char *name, size_t min_arity, size_t max_arity,
                        LispPrimitive fn, void *context) {
  monad_dynamic_procedure_descriptor_t descriptor;
  monad_dynamic_procedure_descriptor_init(&descriptor);
  descriptor.name = name ? name : "lambda";
  descriptor.docstring = "";
  descriptor.minimum_arity = min_arity;
  descriptor.maximum_arity = max_arity;
  descriptor.function = fn;
  descriptor.context = context;
  monad_error_t error = {0};
  Lisp function = NULL;
  if (monad_value_make_procedure(lisp_space(), &descriptor, &function,
                                 &error) != MONAD_OK)
    die("procedure creation failed", &error);
  return function;
}

void lisp_forget_definition(const char *name) {
  DefEntry *entry = def_find(name);
  if (!entry)
    return;
  lisp_unref(&entry->procedure);
  entry->binding = NULL;
  entry->is_command = false;
  entry->forgotten = true;
  def_generation++;
  lisp_image_lookup_cache_clear();
}

char *lisp_proc_name(Lisp proc) {
  if (proc && lisp_is_symbol(proc) && !lisp_nil_p(proc))
    return strdup(lisp_symbol_name(proc));
  if (lisp_is_procedure(proc)) {
    const char *name = NULL;
    size_t minimum = 0, maximum = 0;
    monad_error_t error = {0};
    if (monad_value_procedure_info(proc, &name, &minimum, &maximum, &error) ==
            MONAD_OK &&
        name && *name)
      return strdup(name);
  }
  for (size_t i = 0; i < DEF_BUCKETS; i++)
    for (DefEntry *e = def_buckets[i]; e; e = e->next)
      if (e->procedure == proc && e->name) {
        char *copy = malloc(strlen(e->name) + 1);
        if (copy)
          strcpy(copy, e->name);
        return copy;
      }
  return NULL;
}

/* This releases VALUE. */
void lisp_define_variable_cached(LispBindingCache *cache, const char *name,
                                 Lisp value, const char *doc) {
  monad_error_t error = {0};
  lisp_hot_scalar_update(name, value);
  /* Image-owned variables must never fall through to a C-space dynamic
   * binding.  Values produced by the live evaluator belong to the image
   * space; passing them to monad_dynamic_binding_set is the source of the
   * "binding and same-space value are required" failures seen from C-s. */
  if (glemax_monad_image_binding_is_bound_fast(lisp_monad_image(), name) &&
      glemax_monad_image_binding_set(lisp_monad_image(), name, value)) {
    lisp_image_lookup_cache_invalidate();
    lisp_drop(&value);
    return;
  }
  monad_dynamic_binding_t *binding =
      cache && cache->binding ? cache->binding : global_find(name);
  if (binding) {
    if (monad_dynamic_binding_set(binding, value, &error) != MONAD_OK)
      die("variable set failed", &error);
    lisp_drop(&value);
  } else {
    if (monad_dynamic_define(lisp_space(), name, value, doc ? doc : "",
                             &binding, &error) != MONAD_OK)
      die("variable definition failed", &error);
    lisp_drop(&value);
  }
  if (binding) {
    def_intern(name)->binding = binding;
    def_intern(name)->forgotten = false;
    if (cache) {
      cache->name = name;
      cache->binding = binding;
    }
  }
}

void lisp_define_variable(const char *name, Lisp value, const char *doc) {
  lisp_define_variable_cached(NULL, name, value, doc);
}

/* Bind a procedure in both the value cell (Lisp-1 eval) and the function
 * cell (C-side named dispatch via monad_dynamic_call_named), and record the
 * definition for M-x and describe-*. */
void lisp_define_global_procedure_value(const char *name, Lisp proc) {
  monad_error_t error = {0};
  monad_dynamic_binding_t *binding = global_find(name);
  if (binding) {
    monad_dynamic_binding_set(binding, proc, &error);
  } else if (monad_dynamic_define(lisp_space(), name, proc, "", &binding,
                                  &error) != MONAD_OK) {
    die("procedure definition failed", &error);
  }
  if (binding)
    monad_dynamic_binding_set_function(binding, proc, &error);
  def_intern(name)->binding = binding;
  def_intern(name)->forgotten = false;
  lisp_record_definition(name, binding, proc);
}

Lisp lisp_lookup(const char *name, bool *found) {
  if (found)
    *found = false;

  /* Native commands are also imported into the persistent Monad image as
   * callable values.  That imported value is a fresh object-space
   * procedure and cannot carry the C-side interactive-spec property
   * attached to the canonical command object.  Keep command lookup on the
   * canonical procedure so interactive dispatch and ordinary Lisp calls
   * observe one identity and one metadata set. */
  DefEntry *definition = def_find(name);
  if (definition && definition->is_command && definition->procedure) {
    Lisp canonical = lisp_lookup_canonical_command(name, found);
    if (found && *found)
      return canonical;
    lisp_drop(&canonical);
  }

  monad_dynamic_binding_t *binding = global_find(name);
  /* Once the image has a variable of this name, that is the variable: C also
   * assigns to it there. */
  if (!binding || !(definition && definition->procedure)) {
    buffer_locals_enter();
    ImageLookupCacheEntry *cached = image_lookup_cache_find(name);
    if (!cached) {
      Lisp image_value = NULL;
      bool image_found = glemax_monad_image_binding_value(editor_monad_image,
                                                          name, &image_value);
      if (!image_found)
        image_value = lisp_own(LISP_NIL);
      if (binding)
        image_found = image_found && !lisp_is_procedure(image_value);
      else if (!image_found)
        image_found =
            glemax_monad_image_binding_exists(editor_monad_image, name);
      cached = image_lookup_cache_insert(name, image_value, image_found);
      lisp_drop(&image_value);
    }
    if (!binding || cached->found) {
      if (found)
        *found = cached->found;
      return cached->found ? lisp_own(cached->value) : lisp_bool(0);
    }
  }
  Lisp value = NULL;
  monad_error_t error = {0};
  if (monad_dynamic_binding_is_bound(binding) &&
      monad_dynamic_binding_get(binding, &value, &error) == MONAD_OK) {
    if (found)
      *found = true;
    return value;
  }
  /* Lisp-1 view of function cells: a name bound only to a procedure
   * (the C primitives) evaluates to that procedure. */
  if (monad_dynamic_binding_is_function_bound(binding) &&
      monad_dynamic_binding_get_function(binding, &value, &error) == MONAD_OK) {
    if (found)
      *found = true;
    return value;
  }
  return lisp_bool(0);
}

Lisp lisp_symbol_value(Lisp sym, bool *found) {
  if (!lisp_is_symbol(sym)) {
    if (found)
      *found = false;
    return lisp_own(LISP_NIL);
  }
  return lisp_lookup(lisp_symbol_name(sym), found);
}

void lisp_set_value(Lisp sym, Lisp value) {
  const char *name = lisp_symbol_name(sym);
  lisp_image_lookup_cache_invalidate();
  /* Variables defined by the live Monad image do not necessarily have a
   * legacy dynamic binding in the C object space.  Route their mutation
   * back through the image first; otherwise transient-mark-mode and other
   * editor options can reach `monad_dynamic_binding_set' with a value from
   * the wrong object space ("binding and same-space value are required"). */
  if (glemax_monad_image_binding_is_bound_fast(lisp_monad_image(), name) &&
      glemax_monad_image_binding_set(lisp_monad_image(), name, value)) {
    lisp_drop(&value);
    return;
  }
  monad_error_t error = {0};
  monad_dynamic_binding_t *binding = global_find(name);
  if (binding) {
    if (monad_dynamic_binding_set(binding, value, &error) != MONAD_OK) {
      const char *message = error.message ? error.message : "set failed";
      lisp_throw("misc-error", lisp_list2(lisp_string(message), LISP_NIL));
    }
    lisp_drop(&value);
  } else {
    lisp_define_variable(name, value, "");
  }
}

Lisp lisp_call(Lisp proc, size_t argc, const Lisp *argv) {
  Lisp result = NULL;
  monad_error_t error = {0};
  int depth = glemax_profile_enter_procedure(proc);
  monad_status_t status =
      monad_value_call(lisp_space(), proc, argc, argv, &result, &error);
  glemax_profile_leave(depth);
  if (status != MONAD_OK) {
    const char *message =
        error.message ? error.message : monad_status_name(status);
    if (strstr(message, "arity")) {
      Lisp data = LISP_NIL;
      const char *name = NULL;
      char described[256];
      size_t minimum = 0, maximum = 0;
      monad_error_t info_error = {0};
      if (monad_value_procedure_info(proc, &name, &minimum, &maximum,
                                     &info_error) == MONAD_OK &&
          (argc < minimum || argc > maximum)) {
        call_arity_diagnostic = (CallArityDiagnostic){.active = true,
                                                      .actual = argc,
                                                      .minimum = minimum,
                                                      .maximum = maximum};
        snprintf(described, sizeof(described), "%s called with %zu argument%s",
                 name && *name ? name : "A function", argc,
                 argc == 1 ? "" : "s");
        message = described;
        Lisp function = lisp_symbol(name && *name ? name : "lambda");
        Lisp number = lisp_int((int64_t)argc);
        data = lisp_list2(function, number);
        /* It has not begun, but as in Emacs it is the innermost call. */
        (void)glemax_profile_enter(lisp_symbol_name(function));
        lisp_drop(&function);
        lisp_drop(&number);
      }
      lisp_throw_with_message("wrong-number-of-args", data, strdup(message));
    }
    if (status == MONAD_ERROR_TYPE_MISMATCH)
      lisp_throw("wrong-type-arg", lisp_list2(lisp_string(message), LISP_NIL));
    condition_signal_message(message);
  }
  return result;
}

Lisp lisp_call_named(const char *name, size_t argc, const Lisp *argv) {
  monad_dynamic_binding_t *binding = global_find(name);
  Lisp proc = NULL;
  if (binding && monad_dynamic_binding_is_function_bound(binding)) {
    monad_error_t error = {0};
    monad_dynamic_binding_get_function(binding, &proc, &error);
  } else
    proc = lisp_lookup(name, NULL); /* Defined in Lisp */
  if (!lisp_is_procedure(proc))
    lisp_throw("void-function", lisp_list1(lisp_symbol(name)));
  Lisp result = lisp_call(proc, argc, argv);
  lisp_drop(&proc);
  return result;
}

void lisp_call_if_defined(const char *name, size_t argc, const Lisp *argv) {
  Lisp function = lisp_lookup(name, NULL);
  bool defined = lisp_is_procedure(function);
  lisp_drop(&function);
  if (!defined)
    return;
  Lisp ignored = lisp_call_named(name, argc, argv);
  lisp_drop(&ignored);
}

/* ── Printing ──────────────────────────────────────────────────────────── */

void lisp_sb_init(StrBuf *sb) {
  sb->capacity = 64;
  sb->length = 0;
  sb->data = malloc(sb->capacity);
  if (!sb->data)
    die("print buffer allocation failed", NULL);
  sb->data[0] = '\0';
}

void lisp_sb_free(StrBuf *sb) {
  free(sb->data);
  sb->data = NULL;
  sb->length = sb->capacity = 0;
}

static void lisp_sb_grow(StrBuf *sb, size_t extra) {
  if (sb->length + extra + 1 <= sb->capacity)
    return;
  while (sb->length + extra + 1 > sb->capacity)
    sb->capacity *= 2;
  sb->data = realloc(sb->data, sb->capacity);
  if (!sb->data)
    die("print buffer allocation failed", NULL);
}

void lisp_sb_append_n(StrBuf *sb, const char *bytes, size_t n) {
  lisp_sb_grow(sb, n);
  memcpy(sb->data + sb->length, bytes, n);
  sb->length += n;
  sb->data[sb->length] = '\0';
}

void lisp_sb_append(StrBuf *sb, const char *text) {
  lisp_sb_append_n(sb, text, strlen(text));
}

void lisp_sb_printf(StrBuf *sb, const char *fmt, ...) {
  char stack_buffer[256];
  va_list args;
  va_start(args, fmt);
  int written = vsnprintf(stack_buffer, sizeof(stack_buffer), fmt, args);
  va_end(args);
  if (written < 0)
    return;
  if ((size_t)written < sizeof(stack_buffer)) {
    lisp_sb_append_n(sb, stack_buffer, (size_t)written);
    return;
  }
  char *big = malloc((size_t)written + 1);
  if (!big)
    return;
  va_start(args, fmt);
  vsnprintf(big, (size_t)written + 1, fmt, args);
  va_end(args);
  lisp_sb_append_n(sb, big, (size_t)written);
  free(big);
}

/* The shortest text that reads as the float VALUE again. */
void lisp_format_float(double value, char text[40]) {
  if (isnan(value) || isinf(value)) {
    strcpy(text, isnan(value) ? "0.0e+NaN" : value < 0 ? "-1.0e+INF"
                                                       : "1.0e+INF");
    return;
  }
  for (int precision = 1; precision <= 17; precision++) {
    snprintf(text, 32, "%.*g", precision, value);
    if (strtod(text, NULL) == value)
      break;
  }
  /* 1000.0 rather than 1e+03, as far as Emacs does. */
  if (strchr(text, 'e') && fabs(value) >= 1 && fabs(value) < 1e16)
    snprintf(text, 32, "%.0f", value);
  if (!strpbrk(text, ".e"))
    strcat(text, ".0");
}


void lisp_write_repr(Lisp v, StrBuf *sb, bool display, int depth) {
  if (!v || monad_value_kind(v) == MONAD_VALUE_NIL) {
    lisp_sb_append(sb, "nil");
    return;
  }
  if (depth > 200) {
    lisp_sb_append(sb, "...");
    return;
  }
  monad_error_t error = {0};
  switch (monad_value_kind(v)) {
  case MONAD_VALUE_BOOL:
    lisp_sb_append(sb, monad_value_is_true(v) ? "t" : "nil");
    return;
  case MONAD_VALUE_I64: {
    int64_t number = 0;
    monad_value_as_i64(v, &number, &error);
    lisp_sb_printf(sb, "%lld", (long long)number);
    return;
  }
  case MONAD_VALUE_F64: {
    double number = 0;
    monad_value_as_f64(v, &number, &error);
    char text[40];
    lisp_format_float(number, text);
    lisp_sb_append(sb, text);
    return;
  }
  case MONAD_VALUE_STRING: {
    const char *bytes = NULL;
    size_t byte_count = 0;
    monad_value_bytes(v, &bytes, &byte_count, &error);
    if (display) {
      lisp_sb_append_n(sb, bytes, byte_count);
    } else {
      bool properties = string_props_any(v);
      lisp_sb_append(sb, properties ? "#(\"" : "\"");
      for (size_t i = 0; i < byte_count; i++) {
        char c = bytes[i];
        if (c == '"' || c == '\\')
          lisp_sb_printf(sb, "\\%c", c);
        else if (c == '\n')
          lisp_sb_append(sb, "\\n");
        else if (c == '\t')
          lisp_sb_append(sb, "\\t");
        else
          lisp_sb_append_n(sb, &c, 1);
      }
      lisp_sb_append(sb, "\"");
      if (properties) { // #("text" START END PLIST ...)
        size_t length = lisp_string_characters(bytes, byte_count);
        for (size_t at = 0, next; at < length; at = next) {
          Buffer *opened = string_props_open(v, false);
          Lisp list = textprop_list_at(opened, at);
          next = textprop_next_change(opened, at);
          string_props_close();
          if (lisp_is_pair(list)) {
            lisp_sb_printf(sb, " %zu %zu ", at, next);
            lisp_write_repr(list, sb, display, depth + 1);
          }
          lisp_drop(&list);
        }
        lisp_sb_append(sb, ")");
      }
    }
    return;
  }
  case MONAD_VALUE_SYMBOL: {
    const char *bytes = NULL;
    size_t byte_count = 0;
    monad_value_bytes(v, &bytes, &byte_count, &error);
    lisp_sb_append_n(sb, bytes, byte_count);
    return;
  }
  case MONAD_VALUE_HOST_REF:
    if (lisp_describe_host_ref) {
      char *text = lisp_describe_host_ref(v, display);
      if (text) {
        lisp_sb_append(sb, text);
        free(text);
        return;
      }
    }
    lisp_sb_printf(sb, "#<host-ref %p>", (void *)v);
    return;
  case MONAD_VALUE_PROCEDURE: {
    char *name = lisp_proc_name(v);
    if (name) {
      lisp_sb_printf(sb, "#<procedure %s>", name);
      free(name);
    } else {
      lisp_sb_append(sb, "#<procedure>");
    }
    return;
  }
  case MONAD_VALUE_CONS: {
    lisp_sb_append(sb, "(");
    Lisp cursor = lisp_own(v);
    bool first = true;
    while (lisp_is_cons(cursor)) {
      if (!first)
        lisp_sb_append(sb, " ");
      Lisp item = lisp_car(cursor);
      lisp_write_repr(item, sb, display, depth + 1);
      lisp_drop(&item);
      Lisp rest = lisp_cdr(cursor);
      lisp_drop(&cursor);
      cursor = rest;
      first = false;
    }
    if (!lisp_nil_p(cursor)) {
      lisp_sb_append(sb, " . ");
      lisp_write_repr(cursor, sb, display, depth + 1);
    }
    lisp_drop(&cursor);
    lisp_sb_append(sb, ")");
    return;
  }
  default:
    lisp_sb_append(sb, "#<unknown>");
    return;
  }
}

char *lisp_write_to_string(Lisp v) {
  StrBuf sb;
  lisp_sb_init(&sb);
  lisp_write_repr(v, &sb, false, 0);
  return sb.data;
}

char *lisp_display_to_string(Lisp v) {
  StrBuf sb;
  lisp_sb_init(&sb);
  lisp_write_repr(v, &sb, true, 0);
  return sb.data;
}

/* ── C vector of owned references ──────────────────────────────────────── */

void lisp_vec_push(LispVec *vec, Lisp owned_item) {
  if (vec->count == vec->capacity) {
    vec->capacity = vec->capacity ? vec->capacity * 2 : 8;
    vec->items = realloc(vec->items, vec->capacity * sizeof(Lisp));
    if (!vec->items)
      die("vector allocation failed", NULL);
  }
  vec->items[vec->count++] = owned_item;
}

void lisp_vec_free(LispVec *vec) {
  for (size_t i = 0; i < vec->count; i++)
    if (vec->items[i])
      monad_value_release(vec->items[i]);
  free(vec->items);
  vec->items = NULL;
  vec->count = vec->capacity = 0;
}

Lisp lisp_vec_to_list_tail(LispVec *vec, Lisp tail) {
  Lisp result = tail ? lisp_own(tail) : lisp_own(LISP_NIL);
  for (size_t i = vec->count; i > 0; i--) {
    Lisp cell = lisp_cons(vec->items[i - 1], result);
    lisp_drop(&result);
    result = cell;
  }
  return result;
}

Lisp lisp_vec_to_list(LispVec *vec) {
  return lisp_vec_to_list_tail(vec, LISP_NIL);
}

void lisp_list_to_vec(Lisp list, LispVec *out) {
  memset(out, 0, sizeof(*out));
  Lisp cursor = lisp_own(list);
  while (lisp_is_cons(cursor)) {
    Lisp item = lisp_car(cursor);
    lisp_vec_push(out, item);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  lisp_drop(&cursor);
}

/* ── Ports ─────────────────────────────────────────────────────────────── */

static LispPort *open_ports;
static LispPort *current_output_port;
static LispPort *current_input_port;
static LispPort standard_input_port;
static LispPort standard_output_port;

void lisp_ports_bootstrap(void) {
  memset(&standard_input_port, 0, sizeof(standard_input_port));
  standard_input_port.kind = PORT_FILE;
  standard_input_port.input = true;
  standard_input_port.file = stdin;
  current_input_port = &standard_input_port;
  memset(&standard_output_port, 0, sizeof(standard_output_port));
  standard_output_port.kind = PORT_FILE;
  standard_output_port.file = stdout;
  current_output_port = &standard_output_port;
}

Lisp lisp_wrap_port(LispPort *port) {
  return lisp_intern_host_ref("port", port, (uint64_t)(uintptr_t)port);
}

LispPort *lisp_port_from_lisp(Lisp v) {
  if (!lisp_is_host_ref(v, "port")) {
    char *printed = lisp_write_to_string(v);
    lisp_throw("wrong-type-arg",
               lisp_list2(lisp_string("port"), lisp_string(printed)));
    free(printed);
  }
  void *pointer = NULL;
  uint64_t generation = 0;
  monad_error_t error = {0};
  monad_value_host_ref(v, "port", &pointer, &generation, &error);
  return pointer;
}

LispPort *lisp_current_output_port(void) { return current_output_port; }
bool lisp_output_redirected(void) {
  return current_output_port && current_output_port != &standard_output_port;
}
void lisp_set_current_output_port(LispPort *port) {
  current_output_port = port;
}
LispPort *lisp_current_input_port(void) { return current_input_port; }
void lisp_set_current_input_port(LispPort *port) { current_input_port = port; }

void lisp_port_write(LispPort *port, const char *bytes, size_t n) {
  if (!port || port->closed || port->input)
    lisp_errorf("write", "expected an open output port");
  if (port->kind == PORT_FILE) {
    if (fwrite(bytes, 1, n, port->file) != n)
      lisp_errorf("write", "file output failed");
    return;
  }
  if (n > SIZE_MAX - port->length - 1)
    lisp_errorf("write", "output is too large");
  size_t needed = port->length + n + 1;
  if (needed > port->capacity) {
    size_t capacity = port->capacity ? port->capacity : 128;
    while (capacity < needed) {
      if (capacity > SIZE_MAX / 2) {
        capacity = needed;
        break;
      }
      capacity *= 2;
    }
    char *grown = realloc(port->buffer, capacity);
    if (!grown)
      lisp_errorf("write", "out of memory");
    port->buffer = grown;
    port->capacity = capacity;
  }
  memcpy(port->buffer + port->length, bytes, n);
  port->length += n;
  port->buffer[port->length] = '\0';
}

static Lisp port_register(LispPort *port) {
  if (!port)
    return NULL;
  port->next = open_ports;
  open_ports = port;
  return lisp_wrap_port(port);
}

Lisp lisp_open_output_string_port(void) {
  LispPort *port = calloc(1, sizeof(*port));
  if (!port)
    lisp_errorf("open-output-string", "out of memory");
  port->kind = PORT_STRING_OUT;
  return port_register(port);
}

Lisp lisp_open_output_file_port(const char *path) {
  FILE *file = fopen(path, "wb");
  if (!file)
    lisp_errorf("open-output-file", "cannot open %s", path);
  LispPort *port = calloc(1, sizeof(*port));
  if (!port) {
    fclose(file);
    lisp_errorf("open-output-file", "out of memory");
  }
  port->kind = PORT_FILE;
  port->file = file;
  port->owns_file = true;
  return port_register(port);
}

Lisp lisp_open_input_string_port(Lisp source) {
  if (!lisp_is_string(source))
    lisp_wrong_type_arg("open-input-string", 1, source);
  LispPort *port = calloc(1, sizeof(*port));
  if (!port)
    lisp_errorf("open-input-string", "out of memory");
  size_t length = lisp_string_length(source);
  port->kind = PORT_STRING_IN;
  port->input = true;
  port->capacity = length + 1;
  port->buffer = malloc(port->capacity);
  if (!port->buffer) {
    free(port);
    lisp_errorf("open-input-string", "out of memory");
  }
  memcpy(port->buffer, lisp_c_string(source), length + 1);
  port->length = length;
  return port_register(port);
}

Lisp lisp_open_input_file_port(const char *path) {
  if (!path)
    return NULL;
  FILE *file = fopen(path, "rb");
  if (!file)
    return NULL;
  LispPort *port = calloc(1, sizeof(*port));
  if (!port) {
    fclose(file);
    return NULL;
  }
  port->kind = PORT_FILE;
  port->input = true;
  port->file = file;
  port->owns_file = true;
  return port_register(port);
}

Lisp lisp_open_input_pipe_port(const char *command) {
  if (!command)
    return NULL;
  FILE *file = popen(command, "r");
  if (!file)
    return NULL;
  LispPort *port = calloc(1, sizeof(*port));
  if (!port) {
    pclose(file);
    return NULL;
  }
  port->kind = PORT_FILE;
  port->input = true;
  port->file = file;
  port->owns_file = true;
  port->pipe_process = true;
  return port_register(port);
}

bool lisp_input_port_p(Lisp value) {
  if (!lisp_is_host_ref(value, "port"))
    return false;
  LispPort *port = lisp_port_from_lisp(value);
  return port && port->input && !port->closed;
}

static int port_getc(LispPort *port) {
  if (!port || port->closed || !port->input)
    return EOF;
  if (port->kind == PORT_FILE)
    return fgetc(port->file);
  if (port->position >= port->length)
    return EOF;
  return (unsigned char)port->buffer[port->position++];
}

Lisp lisp_read_char_from_port(Lisp value, bool *eof) {
  LispPort *port = lisp_port_from_lisp(value);
  int character = port_getc(port);
  if (character == EOF) {
    if (eof)
      *eof = true;
    return lisp_own(LISP_NIL);
  }
  if (eof)
    *eof = false;
  return lisp_from_uint32((uint32_t)(unsigned char)character);
}

static Lisp read_datum(Reader *r);
static void skip_atmosphere(Reader *r);
static int reader_getc(Reader *r);
static void reader_ungetc(Reader *r, int c);

Lisp reader_read(Reader *reader, bool *eof) {
  skip_atmosphere(reader);
  int next = reader_getc(reader);
  *eof = next == EOF;
  if (next == EOF)
    return lisp_own(LISP_NIL);
  reader_ungetc(reader, next);
  Lisp datum = read_datum(reader);
  return datum ? datum : lisp_own(LISP_NIL);
}

Lisp lisp_read_datum_from_port(Lisp value, bool *eof) {
  LispPort *port = lisp_port_from_lisp(value);
  if (!port || port->closed || !port->input) {
    if (eof)
      *eof = true;
    return lisp_own(LISP_NIL);
  }
  Reader reader;
  reader_init_port(&reader, port);
  bool end = false;
  Lisp result = reader_read(&reader, &end);
  if (eof)
    *eof = end;
  return result;
}

Lisp lisp_read_line_from_port(Lisp value, bool *eof) {
  LispPort *port = lisp_port_from_lisp(value);
  if (!port || port->closed || !port->input) {
    if (eof)
      *eof = true;
    return lisp_own(LISP_NIL);
  }
  StrBuf line;
  lisp_sb_init(&line);
  int character;
  while ((character = port_getc(port)) != EOF && character != '\n') {
    char byte = (char)character;
    lisp_sb_append_n(&line, &byte, 1);
  }
  if (eof)
    *eof = character == EOF && line.length == 0;
  Lisp result = lisp_string_n(line.data, line.length);
  lisp_sb_free(&line);
  return result;
}

static void ports_shutdown(void) {
  LispPort *port = open_ports;
  while (port) {
    LispPort *next = port->next;
    if (port->owns_file && port->file) {
      if (port->pipe_process)
        pclose(port->file);
      else
        fclose(port->file);
    }
    free(port->buffer);
    free(port);
    port = next;
  }
  open_ports = NULL;
  current_output_port = NULL;
  current_input_port = NULL;
}

/* ── Reader ────────────────────────────────────────────────────────────── */

char *(*lisp_describe_host_ref)(Lisp value, bool display);

void reader_init_string(Reader *r, const char *text) {
  r->text = text;
  r->position = 0;
  r->port = NULL;
  r->unget_count = 0;
  r->vectors = false;
}

void reader_init_port(Reader *r, LispPort *port) {
  r->text = NULL;
  r->position = 0;
  r->port = port;
  r->unget_count = 0;
  r->vectors = false;
}

static int reader_getc(Reader *r) {
  if (r->unget_count > 0) {
    r->unget_count--;
    return r->unget[r->unget_count];
  }
  if (r->port) {
    if (r->port->closed || r->port->kind == PORT_STRING_OUT)
      return EOF;
    if (r->port->kind == PORT_FILE)
      return fgetc(r->port->file);
    if (r->port->position >= r->port->length)
      return EOF;
    return (unsigned char)r->port->buffer[r->port->position++];
  }
  if (!r->text || r->text[r->position] == '\0')
    return EOF;
  return (unsigned char)r->text[r->position++];
}

static void reader_ungetc(Reader *r, int c) {
  if (r->unget_count < 8)
    r->unget[r->unget_count++] = c;
}

static void skip_atmosphere(Reader *r) {
  for (;;) {
    int c = reader_getc(r);
    if (c == EOF)
      return;
    if (c == ';') {
      while ((c = reader_getc(r)) != EOF && c != '\n') {
      }
      continue;
    }
    if (c == '#') {
      int next = reader_getc(r);
      if (next == '|') {
        int depth = 1;
        int previous = 0;
        while (depth > 0) {
          c = reader_getc(r);
          if (c == EOF)
            break;
          if (previous == '#' && c == '|')
            depth++;
          if (previous == '|' && c == '#')
            depth--;
          previous = c;
        }
        continue;
      }
      reader_ungetc(r, next);
      reader_ungetc(r, c);
      return;
    }
    if (c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' ||
        c == '\v')
      continue;
    reader_ungetc(r, c);
    return;
  }
}

static bool delimiter(int c) {
  return c == EOF || c == '(' || c == ')' || c == '[' || c == ']' || c == '"' ||
         c == ';' || c == ' ' || c == '\t' || c == '\n' || c == '\r' ||
         c == '\f' || c == '\v';
}

static Lisp read_datum(Reader *r);

static Lisp read_string_literal(Reader *r) {
  StrBuf sb;
  lisp_sb_init(&sb);
  for (;;) {
    int c = reader_getc(r);
    if (c == EOF) {
      lisp_sb_free(&sb);
      lisp_errorf("read", "unterminated string literal");
    }
    if (c == '"')
      break;
    if (c == '\\') {
      int escape = reader_getc(r);
      switch (escape) {
      case 'n':
        lisp_sb_append_n(&sb, "\n", 1);
        break;
      case 't':
        lisp_sb_append_n(&sb, "\t", 1);
        break;
      case 'r':
        lisp_sb_append_n(&sb, "\r", 1);
        break;
      case 'f':
        lisp_sb_append_n(&sb, "\f", 1);
        break;
      case 'v':
        lisp_sb_append_n(&sb, "\v", 1);
        break;
      case 'a':
        lisp_sb_append_n(&sb, "\a", 1);
        break;
      case 'b':
        lisp_sb_append_n(&sb, "\b", 1);
        break;
      case 'e':
        lisp_sb_append_n(&sb, "\033", 1);
        break;
      case EOF:
        lisp_sb_free(&sb);
        lisp_errorf("read", "unterminated string literal");
        break;
      default: {
        char ch = (char)escape;
        lisp_sb_append_n(&sb, &ch, 1);
        break;
      }
      }
      continue;
    }
    char ch = (char)c;
    lisp_sb_append_n(&sb, &ch, 1);
  }
  Lisp result = lisp_string_n(sb.data, sb.length);
  lisp_sb_free(&sb);
  return result;
}

static Lisp read_symbol_token(Reader *r, int first) {
  StrBuf sb;
  lisp_sb_init(&sb);
  lisp_sb_append_n(&sb, (char[]){(char)first}, 1);
  for (;;) {
    int c = reader_getc(r);
    if (delimiter(c)) {
      reader_ungetc(r, c);
      break;
    }
    lisp_sb_append_n(&sb, (char[]){(char)c}, 1);
  }
  Lisp result = strcmp(sb.data, "nil") == 0 ? lisp_own(LISP_NIL)
                                            : lisp_symbol(sb.data);
  lisp_sb_free(&sb);
  return result;
}

static Lisp read_number_or_symbol(Reader *r, int first) {
  StrBuf sb;
  lisp_sb_init(&sb);
  lisp_sb_append_n(&sb, (char[]){(char)first}, 1);
  for (;;) {
    int c = reader_getc(r);
    if (delimiter(c)) {
      reader_ungetc(r, c);
      break;
    }
    lisp_sb_append_n(&sb, (char[]){(char)c}, 1);
  }
  const char *text = sb.data;
  char *end = NULL;
  if ((text[0] == '+' || text[0] == '-') && text[1] == '\0') {
    Lisp result = lisp_symbol(sb.data);
    lisp_sb_free(&sb);
    return result;
  }
  long long integer = strtoll(text, &end, 10);
  if (end && *end == '\0' && end != text) {
    Lisp result = lisp_int((int64_t)integer);
    lisp_sb_free(&sb);
    return result;
  }
  double real = strtod(text, &end);
  if (end && *end == '\0' && end != text &&
      strpbrk(text, "0123456789")) { // Not the names inf and nan
    Lisp result = lisp_float(real);
    lisp_sb_free(&sb);
    return result;
  }
  Lisp result = lisp_symbol(sb.data);
  lisp_sb_free(&sb);
  return result;
}

static Lisp read_hash(Reader *r) {
  int c = reader_getc(r);
  if (c == 't')
    return lisp_bool(1);
  if (c == 'f')
    return lisp_bool(0);
  if (c == '\\') {
    int value = reader_getc(r);
    if (value == EOF)
      lisp_errorf("read", "dangling character literal");
    char name[16];
    size_t n = 0;
    name[n++] = (char)value;
    if (!delimiter(value)) {
      while (n < sizeof(name) - 1) {
        int next = reader_getc(r);
        if (delimiter(next)) {
          reader_ungetc(r, next);
          break;
        }
        name[n++] = (char)next;
      }
    }
    name[n] = '\0';
    if (n == 1)
      return lisp_int((int64_t)(unsigned char)name[0]);
    if (strcmp(name, "newline") == 0)
      return lisp_int('\n');
    if (strcmp(name, "space") == 0)
      return lisp_int(' ');
    if (strcmp(name, "tab") == 0)
      return lisp_int('\t');
    if (strcmp(name, "nul") == 0)
      return lisp_int(0);
    lisp_errorf("read", "unknown character literal #\\%s", name);
  }
  if (c == ':') {
    int first = reader_getc(r);
    if (first == EOF)
      lisp_errorf("read", "dangling keyword");
    return read_symbol_token(r, first);
  }
  if (c == 'x' || c == 'X') {
    StrBuf sb;
    lisp_sb_init(&sb);
    for (;;) {
      int next = reader_getc(r);
      if (delimiter(next)) {
        reader_ungetc(r, next);
        break;
      }
      lisp_sb_append_n(&sb, (char[]){(char)next}, 1);
    }
    long long value = strtoll(sb.data, NULL, 16);
    lisp_sb_free(&sb);
    return lisp_int((int64_t)value);
  }
  if (c == '(') {
    Lisp list = read_datum(r);
    skip_atmosphere(r);
    int close = reader_getc(r);
    if (close != ')')
      lisp_errorf("read", "expected ) after vector");
    return list;
  }
  lisp_errorf("read", "unexpected character after #");
  return LISP_NIL;
}

static Lisp read_list(Reader *r, int closer) {
  LispVec items = {0};
  Lisp tail = NULL; /* owned when a dotted tail was read */
  for (;;) {
    skip_atmosphere(r);
    int c = reader_getc(r);
    if (c == EOF) {
      lisp_vec_free(&items);
      lisp_drop(&tail);
      lisp_errorf("read", "unterminated list");
    }
    if (c == closer)
      break;
    if (c == '.') {
      int next = reader_getc(r);
      if (delimiter(next)) {
        lisp_drop(&tail);
        tail = read_datum(r);
        skip_atmosphere(r);
        int end = reader_getc(r);
        if (end != closer) {
          lisp_vec_free(&items);
          lisp_drop(&tail);
          lisp_errorf("read", "bad dotted list");
        }
        break;
      }
      reader_ungetc(r, next);
    }
    reader_ungetc(r, c);
    Lisp item = read_datum(r);
    lisp_vec_push(&items, item);
  }
  Lisp result = lisp_vec_to_list_tail(&items, tail);
  lisp_drop(&tail);
  lisp_vec_free(&items);
  return result;
}

/* ?a, ?\n, ?\C-a and so on; or a symbol that starts with a question mark. */
static Lisp read_character(Reader *r) {
  char text[5];
  size_t size = 0;
  int c = reader_getc(r);
  if (c == '\\') {
    static const char names[] = "ntrbfves", codes[] = "\n\t\r\b\f\v\033 ";
    int escape = reader_getc(r), next = reader_getc(r);
    if (escape == 'C' && next == '-')
      return lisp_int(reader_getc(r) & 0x1F);
    if (escape == '^' && next != EOF)
      return lisp_int(next == '?' ? 127 : next & 0x1F);
    reader_ungetc(r, next);
    const char *name = escape > 0 ? strchr(names, escape) : NULL;
    return lisp_int(name && *name ? codes[name - names] : escape);
  }
  if (c == EOF || (delimiter(c) && c != '(' && c != ')')) {
    reader_ungetc(r, c);
    return lisp_symbol("?");
  }
  text[size++] = (char)c;
  int next = reader_getc(r);
  while (size < 4 && next != EOF && (next & 0xC0) == 0x80) {
    text[size++] = (char)next;
    next = reader_getc(r);
  }
  reader_ungetc(r, next);
  if (!delimiter(next) && next != '\'') {
    char name[256] = "?";
    memcpy(name + 1, text, size++);
    while (size < sizeof(name) - 1 && !delimiter(next = reader_getc(r)))
      name[size++] = (char)next;
    reader_ungetc(r, next);
    return lisp_symbol(name);
  }
  int64_t code = size > 1 ? (unsigned char)text[0] & (0x7F >> size)
                          : (unsigned char)text[0];
  for (size_t i = 1; i < size; i++)
    code = code << 6 | (text[i] & 0x3F);
  return lisp_int(code);
}

static Lisp read_datum(Reader *r) {
  skip_atmosphere(r);
  int c = reader_getc(r);
  if (c == EOF)
    lisp_errorf("read", "unexpected end of input");
  switch (c) {
  case '(':
    return read_list(r, ')');
  case '[': {
    Lisp items = read_list(r, ']');
    if (!r->vectors)
      return items;
    LispVec all = {0};
    for (Lisp at = items; lisp_is_cons(at); at = lisp_cdr_borrowed(at))
      lisp_vec_push(&all, lisp_own(lisp_car_borrowed(at)));
    Lisp vector = vector_create(all.count, all.items);
    free(all.items);
    lisp_drop(&items);
    return vector;
  }
  case ')':
  case ']':
    lisp_errorf("read", "unexpected closing parenthesis");
    return LISP_NIL;
  case '\'': {
    Lisp quoted = read_datum(r);
    Lisp inner = lisp_cons(quoted, LISP_NIL);
    Lisp form = lisp_cons(lisp_symbol("quote"), inner);
    lisp_drop(&quoted);
    lisp_drop(&inner);
    return form;
  }
  case '`': {
    Lisp quoted = read_datum(r);
    Lisp inner = lisp_cons(quoted, LISP_NIL);
    Lisp form = lisp_cons(lisp_symbol("quasiquote"), inner);
    lisp_drop(&quoted);
    lisp_drop(&inner);
    return form;
  }
  case ',': {
    int next = reader_getc(r);
    const char *head = (next == '@') ? "unquote-splicing" : "unquote";
    if (next != '@')
      reader_ungetc(r, next);
    Lisp quoted = read_datum(r);
    Lisp inner = lisp_cons(quoted, LISP_NIL);
    Lisp form = lisp_cons(lisp_symbol(head), inner);
    lisp_drop(&quoted);
    lisp_drop(&inner);
    return form;
  }
  case '"':
    return read_string_literal(r);
  case '#':
    return read_hash(r);
  case '?':
    return read_character(r);
  default:
    if ((c >= '0' && c <= '9') || c == '-' || c == '+' || c == '.')
      return read_number_or_symbol(r, c);
    return read_symbol_token(r, c);
  }
}

/* The first datum in TEXT, and in *END the byte after it. */
Lisp lisp_read_first(const char *text, size_t *end) {
  Reader reader;
  reader_init_string(&reader, text);
  reader.vectors = true;
  bool eof = false;
  Lisp result = reader_read(&reader, &eof);
  if (eof)
    lisp_throw("end-of-file", LISP_NIL);
  *end = reader.position;
  for (int i = 0; i < reader.unget_count; i++)
    *end -= reader.unget[i] != EOF;
  return result;
}

Lisp lisp_read_all(const char *text) {
  Reader r;
  reader_init_string(&r, text);
  LispVec items = {0};
  for (;;) {
    skip_atmosphere(&r);
    int c = reader_getc(&r);
    if (c == EOF)
      break;
    reader_ungetc(&r, c);
    Lisp datum = read_datum(&r);
    lisp_vec_push(&items, datum);
  }
  Lisp result = lisp_vec_to_list(&items);
  lisp_vec_free(&items);
  return result;
}

bool lisp_reader_at_eof(Reader *r) {
  skip_atmosphere(r);
  int c = reader_getc(r);
  if (c == EOF)
    return true;
  reader_ungetc(r, c);
  return false;
}

/* ── Runtime boot and shutdown ─────────────────────────────────────────── */

static bool recording_image;

void lisp_core_record_image(void) { recording_image = true; }
bool lisp_core_recording_image(void) { return recording_image; }

void lisp_core_boot(bool batch) {
  bool profile = getenv("GLEMAX_PROFILE_STARTUP") != NULL;
  double phase_start = profile ? core_boot_monotonic_seconds() : 0.0;
  batch_mode = batch;
  const char *disable_core = getenv("GLEMAX_DISABLE_MONAD_CORE");
  monad_core_disabled = disable_core && strcmp(disable_core, "1") == 0;
  monad_error_t error = {0};
  if (!glemax_monad_open(&editor_monad_host, &error))
    die("could not open the Monad runtime", &error);
  if (profile) {
    double now = core_boot_monotonic_seconds();
    fprintf(stderr, "[startup] monad-runtime-open=%.3fms\n",
            (now - phase_start) * 1000.0);
    phase_start = now;
  }
  const char *no_image = getenv("GLEMAX_NO_IMAGE");
  GlemaxMonadImageMode mode = recording_image ? GLEMAX_MONAD_IMAGE_RECORD
                              : no_image && *no_image && *no_image != '0'
                                  ? GLEMAX_MONAD_IMAGE_COMPILE
                                  : GLEMAX_MONAD_IMAGE_USE;
  editor_monad_image = glemax_monad_image_open(mode, NULL);
  if (!editor_monad_image)
    die("could not create the embedded Monad image", NULL);
  if (profile) {
    double now = core_boot_monotonic_seconds();
    fprintf(stderr, "[startup] monad-image-open=%.3fms\n",
            (now - phase_start) * 1000.0);
    phase_start = now;
  }
  LISP_NIL = monad_value_nil(lisp_space());
  LISP_T = lisp_bool(1);
  lisp_ref(&LISP_NIL, LISP_NIL);
  lisp_ref(&LISP_T, LISP_T);
  lisp_ref(&LISP_NIL, LISP_NIL); /* keep permanent references alive */
  lisp_ports_bootstrap();
  if (profile)
    fprintf(stderr, "[startup] core-values-and-ports=%.3fms\n",
            (core_boot_monotonic_seconds() - phase_start) * 1000.0);
}

void lisp_core_shutdown(void) {
  lisp_image_lookup_cache_clear();
  glemax_monad_image_close(editor_monad_image);
  editor_monad_image = NULL;
  while (loaded_monad_files) {
    LoadedMonadFile *dead = loaded_monad_files;
    loaded_monad_files = dead->next;
    free(dead->path);
    free(dead);
  }
  ports_shutdown();
  for (size_t bucket = 0; bucket < PROP_BUCKETS;) {
    PropEntry *dead = prop_entries[bucket];
    if (!dead) {
      bucket++;
      continue;
    }
    prop_entries[bucket] = dead->next;
    lisp_unref(&dead->object);
    while (dead->items) {
      PropItem *item = dead->items;
      dead->items = item->next;
      free(item->key);
      lisp_unref(&item->value);
      free(item);
    }
    free(dead);
  }
  for (size_t i = 0; i < DEF_BUCKETS; i++) {
    DefEntry *entry = def_buckets[i];
    while (entry) {
      DefEntry *next = entry->next;
      lisp_unref(&entry->procedure);
      free(entry->name);
      free(entry);
      entry = next;
    }
    def_buckets[i] = NULL;
  }
  lisp_unref(&LISP_T);
  lisp_unref(&LISP_NIL);
  monad_error_t error = {0};
  glemax_monad_close(&editor_monad_host, &error);
}

bool lisp_monad_eval(const char *source) {
  bool ok =
      editor_monad_image && glemax_monad_image_eval(editor_monad_image, source);
  if (ok) {
    lisp_image_lookup_cache_clear();
    lisp_forget_hot_scalars();
  }
  return ok;
}

bool lisp_monad_eval_quiet(const char *source) {
  bool ok = editor_monad_image &&
            glemax_monad_image_eval_quiet(editor_monad_image, source);
  if (ok) {
    lisp_image_lookup_cache_clear();
    lisp_forget_hot_scalars();
  }
  return ok;
}

static bool load_monad_file(const char *path, bool reload) {
  if (!editor_monad_image || !path)
    return false;
  /* init.mon names the editor's own files from its directory. */
  char own[4096];
  const char *root = getenv("GLEMAX_PROJECT_ROOT");
  if (root && *path != '/' && access(path, R_OK) != 0 &&
      (size_t)snprintf(own, sizeof(own), "%s/%s", root, path) < sizeof(own) &&
      access(own, R_OK) == 0)
    path = own;
  char *canonical = realpath(path, NULL);
  const char *key = canonical ? canonical : path;
  for (LoadedMonadFile *entry = loaded_monad_files; entry; entry = entry->next)
    if (!reload && strcmp(entry->path, key) == 0) {
      free(canonical);
      return true;
    }
  for (const LoadingFile *file = loading_files; file; file = file->outer)
    if (strcmp(file->path, key) == 0) {
      free(canonical);
      return true;
    }
  struct timespec started = {0};
  bool profile = getenv("GLEMAX_MODULE_TIMINGS") != NULL;
  if (profile) {
    timespec_get(&started, TIME_UTC);
    fprintf(stderr, "[glemax-module] begin %s\n", path);
  }
  const char *previous_loading_source = current_loading_source;
  current_loading_source = key;
  loading_files = &(LoadingFile){key, loading_files};
  bool loaded = glemax_monad_image_load_file(editor_monad_image, path);
  loading_files = loading_files->outer;
  current_loading_source = previous_loading_source;
  if (profile) {
    struct timespec ended;
    timespec_get(&ended, TIME_UTC);
    double elapsed = (double)(ended.tv_sec - started.tv_sec) +
                     (double)(ended.tv_nsec - started.tv_nsec) / 1e9;
    fprintf(stderr, "[glemax-module] %s %.3fs %s\n", path, elapsed,
            loaded ? "ok" : "failed");
  }
  if (!loaded) {
    free(canonical);
    return false;
  }
  lisp_image_lookup_cache_clear();
  lisp_forget_hot_scalars();
  for (LoadedMonadFile *existing = loaded_monad_files; existing;
       existing = existing->next)
    if (strcmp(existing->path, key) == 0) {
      free(canonical);
      return true;
    }
  LoadedMonadFile *entry = calloc(1, sizeof(*entry));
  if (!entry) {
    free(canonical);
    return true;
  }
  entry->path = strdup(key);
  entry->next = loaded_monad_files;
  loaded_monad_files = entry;
  free(canonical);
  return true;
}

bool lisp_load_monad_file(const char *path) {
  return load_monad_file(path, false);
}

const char *lisp_current_loading_source(void) { return current_loading_source; }

const char *lisp_loaded_module_source(const char *library) {
  if (!library || !*library)
    return NULL;
  size_t library_length = strlen(library);
  bool has_suffix =
      library_length >= 4 && strcmp(library + library_length - 4, ".mon") == 0;
  for (LoadedMonadFile *entry = loaded_monad_files; entry;
       entry = entry->next) {
    const char *base = strrchr(entry->path, '/');
    base = base ? base + 1 : entry->path;
    size_t base_length = strlen(base);
    if (has_suffix) {
      if (base_length == library_length && strcmp(base, library) == 0)
        return entry->path;
    } else if (base_length == library_length + 4 &&
               strncmp(base, library, library_length) == 0 &&
               strcmp(base + library_length, ".mon") == 0) {
      return entry->path;
    }
  }
  return NULL;
}

bool lisp_reload_monad_file(const char *path) {
  return load_monad_file(path, true);
}
