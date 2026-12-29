#include "condition.h"
#include "buffer.h"
#include "lisp_internal.h"
#include "marker.h"
#include "minibuf.h"
#include "narrow.h"
#include "monad_image.h"
#include "search.h"

#include <stdlib.h>
#include <string.h>

typedef struct Condition {
  char *symbol;
  Lisp data; // A list
  char *message;
} Condition;

/* The last error that left a host primitive. */
static Condition last_error;

static void condition_clear(Condition *condition) {
  free(condition->symbol);
  free(condition->message);
  if (condition->data)
    lisp_drop(&condition->data);
  *condition = (Condition){0};
}

/// Names

typedef struct ConditionType {
  const char *name, *parent, *message;
} ConditionType;

static const ConditionType standard_types[] = {
    {"error", NULL, "error"},
    {"quit", NULL, "Quit"},
    {"user-error", "error", ""},
    {"wrong-type-argument", "error", "Wrong type argument"},
    {"wrong-number-of-arguments", "error", "Wrong number of arguments"},
    {"args-out-of-range", "error", "Args out of range"},
    {"void-variable", "error", "Symbol\u2019s value as variable is void"},
    {"void-function", "error", "Symbol\u2019s function definition is void"},
    {"arith-error", "error", "Arithmetic error"},
    {"overflow-error", "arith-error", "Arithmetic overflow error"},
    {"file-error", "error", "File error"},
    {"file-missing", "file-error", "File is missing"},
    {"file-already-exists", "file-error", "File already exists"},
    {"end-of-file", "error", "End of file during parsing"},
    {"beginning-of-buffer", "error", "Beginning of buffer"},
    {"end-of-buffer", "error", "End of buffer"},
    {"buffer-read-only", "error", "Buffer is read-only"},
    {"text-read-only", "buffer-read-only", "Text is read-only"},
    {"search-failed", "error", "Search failed"},
    {"invalid-regexp", "error", "Invalid regexp"},
    {"scan-error", "error", "Scan error"},
    {"setting-constant", "error", "Attempt to set a constant symbol"},
    {"no-catch", "error", "No catch for tag"},
};

/* Those that Lisp has defined with `define-error'. */
static ConditionType *defined_types;
static size_t defined_type_count;

static const ConditionType *condition_type(const char *name) {
  for (size_t i = defined_type_count; i-- > 0;)
    if (strcmp(defined_types[i].name, name) == 0)
      return &defined_types[i];
  for (size_t i = 0; i < sizeof(standard_types) / sizeof(*standard_types); i++)
    if (strcmp(standard_types[i].name, name) == 0)
      return &standard_types[i];
  return NULL;
}

static const char *lisp_name_of_host_key(const char *key) {
  static const char *const names[][2] = {
      {"misc-error", "error"},
      {"wrong-type-arg", "wrong-type-argument"},
      {"wrong-number-of-args", "wrong-number-of-arguments"},
      {"out-of-range", "args-out-of-range"},
      {"unbound-variable", "void-variable"},
      {"numerical-overflow", "arith-error"},
      {"system-error", "file-error"},
  };
  if (!key)
    return "error";
  for (size_t i = 0; i < sizeof(names) / sizeof(*names); i++)
    if (strcmp(names[i][0], key) == 0)
      return names[i][1];
  return key;
}

/* Is an error of SYMBOL one of those that CLAUSE names? */
static bool condition_is(const char *symbol, const char *clause) {
  if (strcmp(clause, "t") == 0)
    return true;
  while (symbol) {
    if (strcmp(symbol, clause) == 0)
      return true;
    const ConditionType *type = condition_type(symbol);
    symbol = type ? type->parent : "error";
  }
  return false;
}

/* The symbol of a `throw' on its way to its `catch'; not an error that a
 * handler may take. */
static const char throwing[] = " throw";

static bool clause_matches(Lisp clause, const char *symbol) {
  if (strcmp(symbol, throwing) == 0)
    return false;
  if (lisp_is_symbol(clause))
    return condition_is(symbol, lisp_symbol_name(clause));
  if (!lisp_is_cons(clause))
    return lisp_is_true(clause); // t
  for (; lisp_is_cons(clause); clause = lisp_cdr_borrowed(clause))
    if (clause_matches(lisp_car_borrowed(clause), symbol))
      return true;
  return false;
}

/// Errors in transit

/* MESSAGE without the "FILE:LINE:COLUMN: error[CODE]: " in front and the hints
 * that follow. */
static char *plain_message(const char *message) {
  const char *start = message;
  for (const char *tag; (tag = strstr(start, "error[")) != NULL;) {
    const char *end = strstr(tag, "]: ");
    if (!end)
      break;
    start = end + 3;
  }
  size_t length = start == message ? strlen(start) : strcspn(start, "\n");
  while (length && start[length - 1] == '\n')
    length--;
  return strndup(start, length);
}

static Lisp message_data(const char *message) {
  Lisp text = lisp_string(message);
  Lisp data = lisp_cons(text, LISP_NIL);
  lisp_drop(&text);
  return data;
}

char *condition_take_host_error(void) {
  const char *symbol = lisp_name_of_host_key(lisp_throw_key);
  /* Primitives throw (PRIMITIVE MESSAGE), `signal' the data itself. */
  bool plain =
      strcmp(symbol, "error") == 0 &&
      !(strcmp(lisp_throw_key ? lisp_throw_key : "", "error") == 0 &&
        lisp_is_cons(lisp_throw_data) &&
        lisp_is_string(lisp_car_borrowed(lisp_throw_data)));
  Lisp data = !plain && lisp_throw_data ? lisp_own(lisp_throw_data) : NULL;
  char *name = strdup(symbol);
  char *message = lisp_take_error();
  if (plain && last_error.symbol && message &&
      strstr(message, last_error.message)) {
    /* An error of a closure that the primitive has called. */
    free(last_error.message);
    last_error.message = strdup(message);
    free(name);
    return message;
  }
  condition_clear(&last_error);
  last_error.symbol = name;
  last_error.message = strdup(message ? message : "error");
  char *text = plain_message(last_error.message);
  last_error.data = data ? data : message_data(text);
  free(text);
  return message;
}

/* The error that has ended a closure. */
static Condition take_condition(void) {
  const monad_compiler_diagnostic_t *diagnostic =
      glemax_monad_image_diagnostic(lisp_monad_image());
  const char *message =
      diagnostic && diagnostic->message ? diagnostic->message : "error";
  Condition condition = {0};
  if (last_error.symbol && strcmp(last_error.message, message) == 0) {
    condition = last_error;
    last_error = (Condition){0};
    return condition;
  }
  condition_clear(&last_error);
  condition.message = plain_message(message);
  condition.symbol = strdup("error");
  condition.data = message_data(condition.message);
  return condition;
}

bool condition_last(Lisp *symbol, Lisp *data) {
  if (!last_error.symbol)
    return false;
  *symbol = lisp_symbol(last_error.symbol);
  *data = lisp_own(last_error.data);
  return true;
}

bool condition_from_message(const char *message, Lisp *symbol, Lisp *data) {
  char *text = plain_message(message);
  bool found = false;
  if (strcmp(text, "division by zero") == 0) { /* From compiled code */
    *symbol = lisp_symbol("arith-error");
    *data = lisp_own(LISP_NIL);
    found = true;
  }
  for (size_t i = 0; !found && i < sizeof(standard_types) / sizeof(*standard_types); i++) {
    const char *title = standard_types[i].message;
    size_t length = strlen(title);
    if (strncmp(standard_types[i].name, "void-", 5) != 0 ||
        strncmp(text, title, length) != 0 || strncmp(text + length, ": ", 2))
      continue;
    Lisp name = lisp_symbol(text + length + 2);
    *symbol = lisp_symbol(standard_types[i].name);
    *data = lisp_cons(name, LISP_NIL);
    lisp_drop(&name);
    found = true;
  }
  free(text);
  return found;
}

/* Signal CONDITION, which is released. */
static void signal_condition_with(
    void (*signal)(const char *, Lisp, char *), Condition *condition) {
  static char symbol[128];
  snprintf(symbol, sizeof(symbol), "%s", condition->symbol);
  Lisp data = lisp_own(condition->data);
  char *message = strdup(condition->message);
  condition_clear(condition);
  signal(symbol, data, message);
}

/* The same for one that was signaled before. */
static void signal_condition(Condition *condition) {
  signal_condition_with(lisp_throw_again, condition);
}

void condition_signal_message(const char *message) {
  Condition condition = {0};
  if (last_error.symbol && last_error.message &&
      strstr(message, last_error.message)) {
    condition = last_error;
    last_error = (Condition){0};
  } else {
    condition.message = plain_message(message);
    if (strcmp(condition.message, "division by zero") == 0) {
      free(condition.message);
      condition.message = strdup("Arithmetic error");
      condition.symbol = strdup("arith-error");
      condition.data = lisp_own(LISP_NIL);
    } else {
      condition.symbol = strdup("error");
      condition.data = message_data(condition.message);
    }
  }
  signal_condition(&condition);
}

/// Control structures

/* The same for PROCEDURE, of the host. */
static bool run_procedure(Lisp procedure, int argc, RuntimeValue **argv,
                          RuntimeValue **result, Condition *condition) {
  Lisp arguments[2];
  for (int i = 0; i < argc; i++)
    arguments[i] = image_value_to_lisp(argv[i]);
  Lisp volatile value = NULL;
  char *volatile failure = NULL;
  LISP_PROTECT(
      frame, { value = lisp_call(procedure, (size_t)argc, arguments); },
      { failure = condition_take_host_error(); });
  for (int i = 0; i < argc; i++)
    lisp_drop(&arguments[i]);
  if (failure) {
    free(failure);
    *condition = last_error;
    last_error = (Condition){0};
    return false;
  }
  Lisp owned = value;
  *result = image_value_from_lisp(owned);
  lisp_drop(&owned);
  return true;
}

/* Call CLOSURE.  On an error, false and *CONDITION. */
static bool run(RuntimeValue *closure, int argc, RuntimeValue **argv,
                RuntimeValue **result, Condition *condition) {
  Lisp procedure = image_value_procedure(closure);
  if (procedure)
    return run_procedure(procedure, argc, argv, result, condition);
  GlemaxMonadPrimitiveArityError arity;
  glemax_monad_image_take_primitive_arity_error(&arity);
  buffer_locals_enter();
  if (!image_call(closure, argc, argv, result)) {
    *condition = take_condition();
    return false;
  }
  if (glemax_monad_image_take_primitive_arity_error(&arity)) {
    char message[256];
    snprintf(message, sizeof(message), "Wrong number of arguments: %s, %zu",
             arity.name, arity.actual);
    condition->symbol = strdup("wrong-number-of-arguments");
    condition->message = strdup(message);
    Lisp name = lisp_symbol(arity.name);
    Lisp count = lisp_from_size_t(arity.actual);
    condition->data = lisp_list2(name, count);
    lisp_drop(&name);
    lisp_drop(&count);
    return false;
  }
  return true;
}

/* (condition-case-call BODY CLAUSES HANDLER) */
static RuntimeValue *condition_case_call(int argc, RuntimeValue **argv) {
  (void)argc;
  Condition condition = {0};
  RuntimeValue *result = NULL;
  bool success = run(argv[0], 0, NULL, &result, &condition);
  Lisp clauses = image_value_to_lisp(argv[1]);
  int index = 0, chosen = -1;
  for (Lisp at = clauses; chosen < 0 && lisp_is_cons(at);
       at = lisp_cdr_borrowed(at), index++) {
    Lisp clause = lisp_car_borrowed(at);
    if (lisp_is_keyword(clause)
            ? success
            : !success && clause_matches(clause, condition.symbol))
      chosen = index;
  }
  lisp_drop(&clauses);
  if (chosen < 0) {
    if (!success)
      signal_condition(&condition);
    return result;
  }
  if (!success) {
    Lisp symbol = lisp_symbol(condition.symbol);
    Lisp error = lisp_cons(symbol, condition.data);
    result = image_value_from_lisp(error);
    lisp_drop(&symbol);
    lisp_drop(&error);
    condition_clear(&condition);
  }
  Lisp clause = lisp_from_int(chosen);
  RuntimeValue *arguments[] = {image_value_from_lisp(clause), result};
  lisp_drop(&clause);
  if (!run(argv[2], 2, arguments, &result, &condition))
    signal_condition(&condition);
  return result;
}

typedef struct Catch {
  Lisp tag;
  struct Catch *outer;
} Catch;

static Catch *catches;

/* (catch-call TAG BODY) */
static RuntimeValue *catch_call(int argc, RuntimeValue **argv) {
  (void)argc;
  Catch here = {image_value_to_lisp(argv[0]), catches};
  Condition condition = {0};
  RuntimeValue *result = NULL;
  catches = &here;
  bool success = run(argv[1], 0, NULL, &result, &condition);
  catches = here.outer;
  if (!success) {
    bool mine = strcmp(condition.symbol, throwing) == 0 &&
                lisp_equal(lisp_car_borrowed(condition.data), here.tag);
    lisp_drop(&here.tag);
    if (!mine)
      signal_condition(&condition);
    Lisp value = lisp_car_borrowed(lisp_cdr_borrowed(condition.data));
    result = image_value_from_lisp(value);
    condition_clear(&condition);
    return result;
  }
  lisp_drop(&here.tag);
  return result;
}

static Lisp lisp_throw_to_catch(Lisp tag, Lisp value) {
  Condition condition = {.symbol = strdup("no-catch"),
                         .data = lisp_list2(tag, value),
                         .message = strdup("No catch for tag")};
  for (Catch *at = catches; at; at = at->outer)
    if (lisp_equal(at->tag, tag)) {
      free(condition.symbol);
      condition.symbol = strdup(throwing);
      break;
    }
  signal_condition_with(lisp_throw_with_message, &condition);
  return LISP_NIL;
}

/* (unwind-protect-call BODY CLEANUP) */
static RuntimeValue *unwind_protect_call(int argc, RuntimeValue **argv) {
  (void)argc;
  Condition condition = {0}, cleanup_condition = {0};
  RuntimeValue *result = NULL, *ignored = NULL;
  bool success = run(argv[0], 0, NULL, &result, &condition);
  if (!run(argv[1], 0, NULL, &ignored, &cleanup_condition)) {
    condition_clear(&condition);
    signal_condition(&cleanup_condition);
  }
  if (!success)
    signal_condition(&condition);
  return result;
}

/* Run BODY in BUFFER, or here if NULL, and return to the current buffer, and
 * to its point if POINT.  False if it failed with CONDITION. */
static bool run_in_buffer(RuntimeValue *body, Lisp buffer, bool point,
                          RuntimeValue **result, Condition *condition) {
  Marker *saved = marker_create();
  if (current_buffer)
    marker_set(saved, current_buffer, current_buffer->pt);
  char *failure = NULL;
  if (buffer) {
    LISP_PROTECT(
        frame,
        {
          Lisp ignored = lisp_set_buffer(buffer);
          lisp_drop(&ignored);
        },
        { failure = condition_take_host_error(); });
    if (failure) {
      free(failure);
      *condition = last_error;
      last_error = (Condition){0};
    }
  }
  bool success = !failure && run(body, 0, NULL, result, condition);
  if (saved->buffer) { // It may have been killed
    if (current_buffer != saved->buffer)
      set_buffer(saved->buffer);
    if (point)
      set_point(saved->position);
  }
  marker_destroy(saved);
  return success;
}

static RuntimeValue *run_saving_buffer(RuntimeValue *body, Lisp buffer,
                                       bool point) {
  Condition condition = {0};
  RuntimeValue *result = NULL;
  if (!run_in_buffer(body, buffer, point, &result, &condition))
    signal_condition(&condition);
  return result;
}

/* (with-current-buffer-call BUFFER BODY) */
static RuntimeValue *with_current_buffer_call(int argc, RuntimeValue **argv) {
  (void)argc;
  Lisp buffer = image_value_to_lisp(argv[0]);
  if (lisp_nil_p(buffer))
    lisp_drop(&buffer);
  return run_saving_buffer(argv[1], buffer, false);
}

/* (save-excursion-call BODY) */
static RuntimeValue *save_excursion_call(int argc, RuntimeValue **argv) {
  (void)argc;
  return run_saving_buffer(argv[0], NULL, true);
}

/* (with-temp-buffer-call BODY) */
static RuntimeValue *with_temp_buffer_call(int argc, RuntimeValue **argv) {
  (void)argc;
  static unsigned number;
  char name[48];
  snprintf(name, sizeof(name), " *temp*-%u", ++number);
  Buffer *buffer = buffer_create(name);
  Condition condition = {0};
  RuntimeValue *result = NULL;
  bool success = run_in_buffer(argv[0], get_or_make_buffer_object(buffer),
                               false, &result, &condition);
  if (get_buffer(name))
    do_kill_buffer(buffer);
  if (!success)
    signal_condition(&condition);
  return result;
}

/* (save-restriction-call BODY) */
static RuntimeValue *save_restriction_call(int argc, RuntimeValue **argv) {
  (void)argc;
  Condition condition = {0};
  RuntimeValue *result = NULL;
  SavedRestriction *saved = restriction_save(current_buffer);
  bool success = run(argv[0], 0, NULL, &result, &condition);
  restriction_restore(saved);
  if (!success)
    signal_condition(&condition);
  return result;
}

/* (save-match-data-call BODY) */
static RuntimeValue *save_match_data_call(int argc, RuntimeValue **argv) {
  (void)argc;
  Condition condition = {0};
  RuntimeValue *result = NULL;
  void *saved = match_data_save();
  bool success = run(argv[0], 0, NULL, &result, &condition);
  match_data_restore(saved);
  if (!success)
    signal_condition(&condition);
  return result;
}

/* A global variable bound by `let', to be restored. */
typedef struct DynamicBinding {
  Lisp symbol, value; /* NULL if it was unbound */
  Buffer *buffer;     /* Where VALUE is local */
  uint64_t generation;
} DynamicBinding;

static void bind_dynamically(DynamicBinding *binding, Lisp symbol,
                             Lisp value) {
  bool found = false;
  bool local = current_buffer && local_variable_p(symbol, current_buffer);
  Lisp old = local ? buffer_local_value(symbol, current_buffer)
             : is_automatically_buffer_local(symbol)
                 ? (found = true, default_value(symbol))
                 : lisp_lookup(lisp_symbol_name(symbol), &found);
  *binding = (DynamicBinding){.symbol = lisp_own(symbol)};
  if (local || found)
    binding->value = lisp_own(old);
  if (local) {
    binding->buffer = current_buffer;
    binding->generation = current_buffer->foreign_generation;
    buffer_set(symbol, value, current_buffer);
  } else if (is_automatically_buffer_local(symbol)) {
    set_default(symbol, value);
  } else {
    lisp_setq_impl(symbol, value);
  }
}

static void unbind_dynamically(DynamicBinding *binding) {
  Lisp value = binding->value ? binding->value : LISP_NIL;
  if (!binding->buffer) {
    set_default(binding->symbol, value);
  } else if (foreign_lifetime_is_live(binding->buffer, binding->generation) &&
             local_variable_p(binding->symbol, binding->buffer)) {
    buffer_set(binding->symbol, value, binding->buffer);
  }
  lisp_drop(&binding->symbol);
  if (binding->value)
    lisp_drop(&binding->value);
}

/* (dynamic-let-call VARIABLES VALUES BODY) */
static RuntimeValue *dynamic_let_call(int argc, RuntimeValue **argv) {
  (void)argc;
  enum { MOST = 32 };
  DynamicBinding bindings[MOST];
  int count = 0;
  Lisp names = image_value_to_lisp(argv[0]);
  Lisp values = image_value_to_lisp(argv[1]);
  for (Lisp name = names, value = values;
       lisp_is_cons(name) && lisp_is_cons(value) && count < MOST;
       name = lisp_cdr_borrowed(name), value = lisp_cdr_borrowed(value))
    bind_dynamically(&bindings[count++], lisp_car_borrowed(name),
                     lisp_car_borrowed(value));
  lisp_drop(&names);
  lisp_drop(&values);
  Condition condition = {0};
  RuntimeValue *result = NULL;
  bool success = run(argv[2], 0, NULL, &result, &condition);
  while (count)
    unbind_dynamically(&bindings[--count]);
  if (!success)
    signal_condition(&condition);
  return result;
}

ImagePrimitive condition_primitive(const char *name) {
  static const struct {
    const char *name;
    ImagePrimitive function;
  } primitives[] = {
      {"condition-case-call", condition_case_call},
      {"catch-call", catch_call},
      {"unwind-protect-call", unwind_protect_call},
      {"with-current-buffer-call", with_current_buffer_call},
      {"save-excursion-call", save_excursion_call},
      {"with-temp-buffer-call", with_temp_buffer_call},
      {"save-match-data-call", save_match_data_call},
      {"save-restriction-call", save_restriction_call},
      {"dynamic-let-call", dynamic_let_call},
  };
  for (size_t i = 0; i < sizeof(primitives) / sizeof(*primitives); i++)
    if (strcmp(primitives[i].name, name) == 0)
      return primitives[i].function;
  return NULL;
}

/// Primitives

/* "TITLE: a, b" for the list DATA; strings are quoted unless PLAIN. */
static char *titled_data(const char *title, Lisp data, bool plain) {
  char *text = strdup(title);
  for (const char *separator = ": "; lisp_is_cons(data);
       data = lisp_cdr_borrowed(data), separator = ", ") {
    Lisp item = lisp_car_borrowed(data);
    char *printed =
        plain ? lisp_display_to_string(item) : lisp_write_to_string(item);
    size_t length = strlen(text);
    size_t size = length + strlen(separator) + strlen(printed) + 1;
    char *longer = realloc(text, size);
    if (!longer)
      abort();
    text = longer;
    snprintf(text + length, size - length, "%s%s", separator, printed);
    free(printed);
  }
  return text;
}

static char *error_message(const char *symbol, Lisp data) {
  const ConditionType *type = condition_type(symbol);
  bool file_error = condition_is(symbol, "file-error");
  if ((file_error || strcmp(symbol, "error") == 0 ||
       strcmp(symbol, "user-error") == 0) &&
      lisp_is_cons(data) && lisp_is_string(lisp_car_borrowed(data)))
    return titled_data(lisp_c_string(lisp_car_borrowed(data)),
                       lisp_cdr_borrowed(data), file_error);
  return titled_data(type ? type->message : "peculiar error", data, false);
}

/* Is the last error one that doesn't deserve the debugger? */
static bool debugger_ignores(void) {
  Lisp debug = lisp_lookup("debug-on-error", NULL);
  bool enabled = lisp_is_true(debug);
  bool ignored = !enabled || (lisp_is_cons(debug) &&
                              !clause_matches(debug, last_error.symbol));
  lisp_drop(&debug);
  Lisp errors = lisp_lookup("debug-ignored-errors", NULL);
  if (!ignored && lisp_is_cons(errors))
    ignored = clause_matches(errors, last_error.symbol);
  lisp_drop(&errors);
  return ignored;
}

bool condition_message(void) {
  if (!last_error.symbol || !debugger_ignores())
    return false;
  char *text = strcmp(last_error.symbol, "quit") == 0
                   ? strdup("Quit")
                   : error_message(last_error.symbol, last_error.data);
  message("%s", text);
  free(text);
  return true;
}

/* What Emacs calls the type that argument number ARGUMENT of PRIMITIVE has. */
static const char *expected_type(const char *primitive, int argument) {
  static const char *const types[][2] = {
      {"listp", "car cdr elisp--car elisp--cdr nth reverse apply cadr cddr "
                "caar cdar last butlast assq assoc member memq delq mapc"},
      {"consp", "setcar setcdr"},
      {"number-or-marker-p", "+ - * / % < > <= >= = max min mod abs 1+ 1-"},
      {"integer-or-marker-p",
       "goto-char char-after char-before set-mark forward-char backward-char "
       "narrow-to-region get-text-property text-properties-at "
       "next-single-property-change buffer-substring delete-region"},
      {"char-or-string-p", "insert string-upcase string-downcase capitalize"},
      {"sequencep", "length concat mapcar mapconcat elt copy-sequence "
                    "elisp--concat elisp--length seq-length"},
      {"arrayp", "aref aset"},
      {"symbolp", "symbol->string symbol-value symbol-function symbol-name "
                  "signal set boundp fboundp fset get put set-default "
                  "make-local-variable make-variable-buffer-local "
                  "kill-local-variable local-variable-p"},
      {"numberp", "number-to-string"},
      {"hash-table-p", "gethash puthash remhash maphash hash-table-count"},
      {"wholenump", "make-string make-vector make-list"},
      {"window-live-p", "set-window-point set-window-buffer select-window "
                        "window-buffer window-point"},
      {"stringp",
       "string-match string-match-p string-to-number string->number intern "
       "string->symbol expand-file-name string-lessp string-equal looking-at "
       "looking-at-p re-search-forward re-search-backward search-forward "
       "search-backward set-buffer get-buffer load kill-new kill-append "
       "split-string regexp-quote replace-regexp-in-string replace-match "
       "substring string-trim file-exists-p find-file file-name-directory "
       "file-name-nondirectory insert-file-contents string-width "
       "string-prefix-p string-suffix-p format message string-ref "
       "string-length string-split string-join write-region"},
  };
  size_t length = strlen(primitive);
  if (strcmp(primitive, "nthcdr") == 0)
    return argument == 2 ? "listp" : "integerp";
  for (size_t i = 0; i < sizeof(types) / sizeof(*types); i++)
    for (const char *at = types[i][1]; (at = strstr(at, primitive));
         at += length)
      if ((at == types[i][1] || at[-1] == ' ') &&
          (at[length] == ' ' || !at[length]))
        return types[i][0];
  return primitive;
}

void lisp_wrong_type_arg(const char *subr, int argno, Lisp value) {
  Lisp symbol = lisp_symbol(expected_type(subr ? subr : "argument", argno));
  Lisp data = lisp_list2(symbol, value);
  lisp_drop(&symbol);
  lisp_throw_with_message("wrong-type-argument", data,
                          error_message("wrong-type-argument", data));
}

static Lisp lisp_signal(Lisp symbol, Lisp data) {
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("signal", 1, symbol);
  Condition condition = {0};
  if (condition_type(lisp_symbol_name(symbol))) {
    condition.symbol = strdup(lisp_symbol_name(symbol));
    condition.data = lisp_is_cons(data) || lisp_nil_p(data)
                         ? lisp_own(data)
                         : lisp_cons(data, LISP_NIL);
  } else {
    Lisp text = lisp_string("Invalid error symbol");
    condition.symbol = strdup("error");
    condition.data = lisp_list2(text, symbol);
    lisp_drop(&text);
  }
  condition.message = error_message(condition.symbol, condition.data);
  signal_condition_with(lisp_throw_with_message, &condition);
  return LISP_NIL;
}

/* (define-error NAME MESSAGE &optional PARENT) */
static Lisp lisp_define_error(Lisp name, Lisp message, Lisp parent) {
  if (!lisp_is_symbol(name))
    lisp_wrong_type_arg("define-error", 1, name);
  if (!lisp_is_string(message))
    lisp_wrong_type_arg("define-error", 2, message);
  if (lisp_is_cons(parent))
    parent = lisp_car_borrowed(parent);
  ConditionType *types =
      realloc(defined_types, (defined_type_count + 1) * sizeof(*types));
  if (!types)
    abort();
  defined_types = types;
  types[defined_type_count++] = (ConditionType){
      .name = strdup(lisp_symbol_name(name)),
      .parent = strdup(!LISP_UNBOUND_P(parent) && lisp_is_symbol(parent)
                           ? lisp_symbol_name(parent)
                           : "error"),
      .message = strdup(lisp_c_string(message))};
  return lisp_own(name);
}

static Lisp lisp_error_message_string(Lisp error) {
  if (!lisp_is_cons(error) || !lisp_is_symbol(lisp_car_borrowed(error)))
    return lisp_string("peculiar error");
  char *text = error_message(lisp_symbol_name(lisp_car_borrowed(error)),
                             lisp_cdr_borrowed(error));
  Lisp result = lisp_string(text);
  free(text);
  return result;
}

static Lisp only_from_lisp(Lisp arguments) {
  (void)arguments;
  lisp_errorf("control", "This procedure can only be called by Lisp code");
  return LISP_NIL;
}

void init_condition_bindings(void) {
  lisp_c_define_gsubr("signal", 2, 0, 0, lisp_signal);
  lisp_c_define_gsubr("define-error", 2, 1, 0, lisp_define_error);
  lisp_c_define_gsubr("error-message-string", 1, 0, 0,
                      lisp_error_message_string);
  lisp_c_define_gsubr("condition-case-call", 3, 0, 0, only_from_lisp);
  lisp_c_define_gsubr("throw", 2, 0, 0, lisp_throw_to_catch);
  lisp_c_define_gsubr("catch-call", 2, 0, 0, only_from_lisp);
  lisp_c_define_gsubr("unwind-protect-call", 2, 0, 0, only_from_lisp);
  lisp_c_define_gsubr("with-current-buffer-call", 2, 0, 0, only_from_lisp);
  lisp_c_define_gsubr("save-excursion-call", 1, 0, 0, only_from_lisp);
  lisp_c_define_gsubr("with-temp-buffer-call", 1, 0, 0, only_from_lisp);
  lisp_c_define_gsubr("save-match-data-call", 1, 0, 0, only_from_lisp);
  lisp_c_define_gsubr("save-restriction-call", 1, 0, 0, only_from_lisp);
  lisp_c_define_gsubr("dynamic-let-call", 3, 0, 0, only_from_lisp);
}
