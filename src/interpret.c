#include "interpret.h"
#include "lisp.h"
#include "lisp_internal.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef enum SpecialForm {
  FORM_CALL,
  FORM_QUOTE,
  FORM_SETQ,
  FORM_IF,
  FORM_WHEN,
  FORM_UNLESS,
  FORM_SEQUENCE,
  FORM_AND,
  FORM_OR,
} SpecialForm;

static SpecialForm special_form(const char *name) {
  static const struct {
    const char *name;
    SpecialForm form;
  } forms[] = {
      {"quote", FORM_QUOTE},   {"setq", FORM_SETQ},      {"if", FORM_IF},
      {"when", FORM_WHEN},     {"unless", FORM_UNLESS},  {"progn", FORM_SEQUENCE},
      {"begin", FORM_SEQUENCE}, {"and", FORM_AND},       {"or", FORM_OR},
  };
  for (size_t i = 0; i < sizeof(forms) / sizeof(forms[0]); i++)
    if (strcmp(name, forms[i].name) == 0)
      return forms[i].form;
  return FORM_CALL;
}

/* The compiler's reader knows more syntax than the host's.  Accept only text
 * that both read alike. */
static bool plain_syntax(const char *source) {
  bool in_string = false, in_comment = false;
  for (const char *c = source; *c; c++) {
    if (in_comment)
      in_comment = *c != '\n';
    else if (in_string) {
      if (*c == '\\' && c[1])
        c++;
      else
        in_string = *c != '"';
    } else if (*c == '"')
      in_string = true;
    else if (*c == ';')
      in_comment = true;
    else if (strchr("[]{}|\\`,#", *c))
      return false;
    else if (*c == '\'' && c[1] && c[2] == '\'') // A character literal
      return false;
  }
  return !in_string;
}

/* The value of a name that is not looked up, borrowed, or NULL. */
static Lisp constant_symbol(const char *name) {
  if (strcmp(name, "t") == 0 || strcmp(name, "True") == 0)
    return LISP_T;
  if (strcmp(name, "nil") == 0 || strcmp(name, "f") == 0 ||
      strcmp(name, "False") == 0)
    return LISP_NIL;
  return NULL;
}

static bool variable_bound(const char *name) {
  bool found = false;
  Lisp value = lisp_lookup(name, &found);
  bool variable = found && !lisp_is_procedure(value);
  lisp_drop(&value);
  return variable;
}

static bool defined_in_monad(GlemaxMonadImage *image, const char *name,
                             GlemaxMonadDefinitionInfo *info) {
  *info = (GlemaxMonadDefinitionInfo){0};
  return glemax_monad_image_definition_info(image, name, info) &&
         info->has_source;
}

/* The host's version of a function that the compiler expands in place, or
 * NULL. */
static Lisp builtin_function(GlemaxMonadImage *image, const char *name) {
  char builtin[32];
  GlemaxMonadDefinitionInfo info;
  if (snprintf(builtin, sizeof(builtin), "builtin-%s", name) >=
      (int)sizeof(builtin))
    return NULL;
  Lisp function = lisp_host_primitive(builtin);
  if (function && defined_in_monad(image, name, &info))
    lisp_drop(&function);
  return function;
}

/* Functions written in Monad take arguments in representations that only the
 * compiler can choose, except when there are none. */
static bool callable(GlemaxMonadImage *image, const char *name, int64_t count) {
  Lisp builtin = builtin_function(image, name);
  if (builtin) {
    lisp_drop(&builtin);
    return true;
  }
  bool found = false;
  Lisp function = lisp_lookup(name, &found);
  bool procedure = found && lisp_is_procedure(function);
  lisp_drop(&function);
  if (!procedure)
    return false;
  GlemaxMonadDefinitionInfo info;
  if (defined_in_monad(image, name, &info)) {
    char nullary[sizeof(info.signature)];
    snprintf(nullary, sizeof(nullary), "(%s)", name);
    return count == 0 && info.has_signature &&
           strcmp(info.signature, nullary) == 0;
  }
  return lisp_is_host_primitive(name);
}

static bool supported(GlemaxMonadImage *image, Lisp form) {
  if (lisp_is_symbol(form)) {
    const char *name = lisp_symbol_name(form);
    return name[0] == ':' || constant_symbol(name) || variable_bound(name);
  }
  if (!lisp_is_pair(form))
    return lisp_nil_p(form) || lisp_is_eq(form, LISP_T) ||
           lisp_is_integer(form) || lisp_is_number(form) ||
           lisp_is_string(form);
  if (!lisp_is_true(lisp_list_p(form)) ||
      !lisp_is_symbol(lisp_car_borrowed(form)))
    return false;
  const char *name = lisp_symbol_name(lisp_car_borrowed(form));
  Lisp arguments = lisp_cdr_borrowed(form);
  int64_t count = lisp_length(arguments);
  switch (special_form(name)) {
  case FORM_QUOTE:
    return count == 1;
  case FORM_SETQ: {
    if (count != 2 || !lisp_is_symbol(lisp_car_borrowed(arguments)))
      return false;
    const char *variable = lisp_symbol_name(lisp_car_borrowed(arguments));
    if (constant_symbol(variable) || !variable_bound(variable))
      return false;
    arguments = lisp_cdr_borrowed(arguments);
    break;
  }
  case FORM_IF:
    if (count < 2 || count > 3)
      return false;
    break;
  case FORM_WHEN:
  case FORM_UNLESS:
    if (count < 2)
      return false;
    break;
  case FORM_SEQUENCE:
  case FORM_AND:
  case FORM_OR:
    if (!count)
      return false;
    break;
  case FORM_CALL:
    if (!callable(image, name, count))
      return false;
    break;
  }
  for (; lisp_is_pair(arguments); arguments = lisp_cdr_borrowed(arguments))
    if (!supported(image, lisp_car_borrowed(arguments)))
      return false;
  return true;
}

static Lisp evaluate(Lisp form);

/* Value of the last of FORMS, stopping early at a value equal in truth to
 * STOP when it is 0 or 1. */
static Lisp evaluate_sequence(Lisp forms, int stop) {
  Lisp value = lisp_own(LISP_NIL);
  for (; lisp_is_pair(forms); forms = lisp_cdr_borrowed(forms)) {
    lisp_drop(&value);
    value = evaluate(lisp_car_borrowed(forms));
    if (stop >= 0 && lisp_is_true(value) == (stop == 1))
      break;
  }
  return value;
}

static Lisp evaluate_call(const char *name, Lisp arguments) {
  enum { MAX_ARGUMENTS = 64 };
  Lisp values[MAX_ARGUMENTS];
  size_t count = 0;
  for (; lisp_is_pair(arguments) && count < MAX_ARGUMENTS;
       arguments = lisp_cdr_borrowed(arguments))
    values[count++] = evaluate(lisp_car_borrowed(arguments));
  Lisp function = builtin_function(lisp_monad_image(), name);
  if (!function)
    function = lisp_lookup(name, NULL);
  Lisp result = lisp_call(function, count, values);
  lisp_drop(&function);
  for (size_t i = 0; i < count; i++)
    lisp_drop(&values[i]);
  return result;
}

static Lisp evaluate(Lisp form) {
  if (lisp_is_symbol(form)) {
    const char *name = lisp_symbol_name(form);
    Lisp constant = constant_symbol(name);
    return name[0] == ':' ? lisp_own(form)
           : constant     ? lisp_own(constant)
                          : lisp_lookup(name, NULL);
  }
  if (!lisp_is_pair(form))
    return lisp_own(form);

  const char *name = lisp_symbol_name(lisp_car_borrowed(form));
  Lisp arguments = lisp_cdr_borrowed(form);
  SpecialForm kind = special_form(name);
  Lisp first = lisp_is_pair(arguments) ? lisp_car_borrowed(arguments) : NULL;
  switch (kind) {
  case FORM_QUOTE:
    return lisp_own(first);
  case FORM_SETQ: {
    Lisp value = evaluate(lisp_car_borrowed(lisp_cdr_borrowed(arguments)));
    Lisp assignment[] = {first, value};
    Lisp result = lisp_call_named("setq-impl", 2, assignment);
    lisp_drop(&value);
    return result;
  }
  case FORM_IF:
  case FORM_WHEN:
  case FORM_UNLESS: {
    Lisp test = evaluate(first);
    bool chosen = lisp_is_true(test) == (kind != FORM_UNLESS);
    lisp_drop(&test);
    Lisp body = lisp_cdr_borrowed(arguments);
    if (kind != FORM_IF)
      return chosen ? evaluate_sequence(body, -1) : lisp_own(LISP_NIL);
    if (chosen)
      return evaluate(lisp_car_borrowed(body));
    return evaluate_sequence(lisp_cdr_borrowed(body), -1);
  }
  case FORM_SEQUENCE:
    return evaluate_sequence(arguments, -1);
  case FORM_AND:
    return evaluate_sequence(arguments, 0);
  case FORM_OR:
    return evaluate_sequence(arguments, 1);
  case FORM_CALL:
    break;
  }
  return evaluate_call(name, arguments);
}

/* The forms in SOURCE as a list, or NULL if they cannot be read. */
static Lisp read_forms(const char *source) {
  Lisp volatile forms = lisp_own(LISP_NIL);
  bool volatile ok = true;
  LISP_PROTECT(
      frame,
      {
        Reader reader;
        reader_init_string(&reader, source);
        for (;;) {
          bool eof = false;
          Lisp form = reader_read(&reader, &eof);
          if (eof)
            break;
          Lisp list = lisp_cons(form, forms);
          lisp_drop(&form);
          Lisp previous = forms;
          forms = list;
          lisp_drop(&previous);
        }
      },
      {
        free(lisp_take_error());
        ok = false;
      });
  Lisp reversed = ok ? lisp_reverse(forms) : NULL;
  Lisp list = forms;
  lisp_drop(&list);
  return reversed;
}

InterpretStatus interpret_source(GlemaxMonadImage *image, const char *source,
                                 bool print, char **error) {
  *error = NULL;
  if (!plain_syntax(source))
    return INTERPRET_UNSUPPORTED;
  Lisp forms = read_forms(source);
  if (!forms)
    return INTERPRET_UNSUPPORTED;
  bool ok = lisp_is_pair(forms);
  for (Lisp tail = forms; ok && lisp_is_pair(tail);
       tail = lisp_cdr_borrowed(tail))
    ok = supported(image, lisp_car_borrowed(tail));
  if (!ok) {
    lisp_drop(&forms);
    return INTERPRET_UNSUPPORTED;
  }

  char *volatile failure = NULL;
  LISP_PROTECT(
      frame,
      {
        Lisp value = evaluate_sequence(forms, -1);
        if (print) {
          char *text = lisp_write_to_string(value);
          printf("%s\n", text ? text : "");
          free(text);
        }
        lisp_drop(&value);
      },
      {
        failure = lisp_take_error();
        if (!failure)
          failure = strdup("evaluation failed");
      });
  lisp_drop(&forms);
  *error = failure;
  return failure ? INTERPRET_FAILED : INTERPRET_OK;
}

/* A form met in a mode line.  Redisplay repeats it many times. */
typedef struct RepeatedForm {
  Lisp form;
  Lisp function; // Compiled from FORM if it cannot be interpreted
  bool interpreted;
  bool failed;
} RepeatedForm;

/* Define a function of no arguments with FORM as its body. */
static Lisp compile_form(Lisp form) {
  static unsigned count;
  char name[48];
  snprintf(name, sizeof(name), "mode-line--form-%u", count++);
  char *body = lisp_write_to_string(form);
  if (!body)
    return NULL;
  size_t size = strlen(body) + strlen(name) + sizeof("(define () )");
  char *source = malloc(size);
  Lisp function = NULL;
  if (source) {
    snprintf(source, size, "(define (%s) %s)", name, body);
    if (lisp_monad_eval_quiet(source))
      function = lisp_lookup(name, NULL);
  }
  free(source);
  free(body);
  return function;
}

static RepeatedForm *repeated_form(Lisp form) {
  enum { CAPACITY = 64 };
  static RepeatedForm forms[CAPACITY];
  static size_t count, next;
  for (size_t i = 0; i < count; i++)
    if (forms[i].form == form)
      return &forms[i];
  RepeatedForm *entry = &forms[next];
  next = (next + 1) % CAPACITY;
  if (count < CAPACITY)
    count++;
  lisp_drop(&entry->form);
  lisp_drop(&entry->function);
  *entry = (RepeatedForm){.form = lisp_own(form)};
  entry->interpreted = supported(lisp_monad_image(), form);
  if (!entry->interpreted) {
    entry->function = compile_form(form);
    entry->failed = !entry->function;
  }
  return entry;
}

Lisp interpret_mode_line_form(Lisp form) {
  RepeatedForm *entry = repeated_form(form);
  if (!entry->interpreted && !entry->function)
    return lisp_own(LISP_NIL);
  Lisp volatile value = NULL;
  LISP_PROTECT(
      frame,
      {
        value = entry->interpreted ? evaluate(form)
                                   : lisp_call(entry->function, 0, NULL);
      },
      {
        char *error = lisp_take_error();
        if (!entry->failed)
          fprintf(stderr, "Error during redisplay: %s\n", error ? error : "");
        entry->failed = true;
        free(error);
      });
  return value ? value : lisp_own(LISP_NIL);
}
