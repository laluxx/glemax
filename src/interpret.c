#define _GNU_SOURCE
#include "host_vars.h"
#include "interpret.h"
#include "condition.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "monad_image_internal.h"
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Local variables, innermost first.  Closures share them. */
typedef struct Local {
  Lisp symbol, value;
  int references;
  struct Local *outer;
} Local;

typedef struct Closure {
  Lisp parameters, body; /* The list as written, with &optional and &rest */
  Local *locals;
} Closure;

typedef enum SpecialForm {
  FORM_CALL,
  FORM_QUOTE,
  FORM_SETQ,
  FORM_IF,
  FORM_WHEN,
  FORM_UNLESS,
  FORM_SEQUENCE,
  FORM_PROG1,
  FORM_AND,
  FORM_OR,
  FORM_COND,
  FORM_WHILE,
  FORM_LET,
  FORM_LET_STAR,
  FORM_LETREC,
  FORM_LAMBDA,
  FORM_DOLIST,
  FORM_DOTIMES,
  FORM_CONDITION_CASE,
  FORM_IGNORE_ERRORS,
  FORM_UNWIND_PROTECT,
  FORM_CATCH,
  FORM_WITH_BUFFER,
  FORM_THUNK, /* A primitive NAME-call takes the body as a function */
  FORM_DEFINE,
  FORM_DEFUN,
  FORM_DEFVAR,
  FORM_NOTHING,
} SpecialForm;

static SpecialForm special_form(Lisp symbol) {
  static const struct {
    const char *name;
    SpecialForm form;
  } forms[] = {
      {"quote", FORM_QUOTE},
      {"if", FORM_IF},
      {"let", FORM_LET},
      {"let*", FORM_LET_STAR},
      {"letrec", FORM_LETREC},
      {"setq", FORM_SETQ},
      {"set!", FORM_SETQ},
      {"when", FORM_WHEN},
      {"unless", FORM_UNLESS},
      {"cond", FORM_COND},
      {"and", FORM_AND},
      {"or", FORM_OR},
      {"progn", FORM_SEQUENCE},
      {"begin", FORM_SEQUENCE},
      {"while", FORM_WHILE},
      {"dolist", FORM_DOLIST},
      {"dotimes", FORM_DOTIMES},
      {"lambda", FORM_LAMBDA},
      {"prog1", FORM_PROG1},
      {"condition-case", FORM_CONDITION_CASE},
      {"ignore-errors", FORM_IGNORE_ERRORS},
      {"unwind-protect", FORM_UNWIND_PROTECT},
      {"catch", FORM_CATCH},
      {"with-current-buffer", FORM_WITH_BUFFER},
      {"save-excursion", FORM_THUNK},
      {"save-restriction", FORM_THUNK},
      {"save-match-data", FORM_THUNK},
      {"save-window-excursion", FORM_THUNK},
      {"with-temp-buffer", FORM_THUNK},
      {"define", FORM_DEFINE},
      {"defun", FORM_DEFUN},
      {"defvar", FORM_DEFVAR},
      {"defconst", FORM_DEFINE},
      {"defcustom", FORM_DEFVAR},
      {"defgroup", FORM_NOTHING},
  };
  enum { COUNT = sizeof(forms) / sizeof(forms[0]) };
  static Lisp symbols[COUNT];
  if (!symbols[0])
    for (size_t i = 0; i < COUNT; i++)
      symbols[i] = lisp_symbol(forms[i].name);
  for (size_t i = 0; i < COUNT; i++)
    if (symbols[i] == symbol)
      return forms[i].form;
  return FORM_CALL;
}

/// Lists

static Lisp first(Lisp list) {
  return lisp_is_pair(list) ? lisp_car_borrowed(list) : LISP_NIL;
}
static Lisp rest(Lisp list) {
  return lisp_is_pair(list) ? lisp_cdr_borrowed(list) : LISP_NIL;
}
static Lisp second(Lisp list) { return first(rest(list)); }

static bool named(Lisp symbol, const char *name) {
  return lisp_is_symbol(symbol) && strcmp(lisp_symbol_name(symbol), name) == 0;
}

/// Local variables

static Local *bind(Lisp symbol, Lisp owned_value, Local *owned_outer) {
  Local *local = malloc(sizeof(*local));
  if (!local)
    abort();
  *local = (Local){lisp_own(symbol), owned_value, 1, owned_outer};
  return local;
}

static Local *share(Local *local) {
  if (local)
    local->references++;
  return local;
}

static void release(Local *local) {
  while (local && --local->references == 0) {
    Local *outer = local->outer;
    lisp_drop(&local->symbol);
    lisp_drop(&local->value);
    free(local);
    local = outer;
  }
}

static Local *find_local(Local *local, Lisp symbol) {
  while (local && local->symbol != symbol)
    local = local->outer;
  return local;
}

/// What was defined here

/* The compiler does not know these.  Once there is one, it gets the source of
 * the functions, and variables with the values they have then. */
static struct Definition {
  char *name;
  char *source; /* NULL for a variable */
  char *file;   /* NULL when typed in */
  int line;
} *definitions;
static size_t definition_count;

/* The file being loaded, NULL for typed in expressions, and its text. */
static const char *loading_file, *loading_text;

static struct Definition *definition_of(const char *name) {
  for (size_t i = 0; i < definition_count; i++)
    if (strcmp(definitions[i].name, name) == 0)
      return &definitions[i];
  return NULL;
}

static bool defined_here(const char *name) { return definition_of(name); }

bool interpreted_variable(const char *name) {
  const struct Definition *definition = definition_of(name);
  return definition && !definition->source;
}

/* The line of the file being loaded that defines NAME. */
static int definition_line(const char *name) {
  size_t length = strlen(name);
  int line = 1;
  for (const char *at = loading_text; at && *at; at++) {
    line += *at == '\n';
    if (strncmp(at, "(def", 4) != 0)
      continue;
    const char *word = at + strcspn(at, " \t\n");
    word += strspn(word, " \t(");
    if (strncmp(word, name, length) == 0 &&
        strchr(" \t\n)", word[length]))
      return line;
  }
  return 1;
}

/* TEXT, a definition as the printer writes it, the way the compiler wants it:
 * with () for an empty parameter list, and 'x for (quote x).  Frees TEXT. */
static char *for_compiler(char *text) {
  size_t length = strlen(text), depth = 0;
  char *result = malloc(length + 1), *to = result;
  bool *quotes = calloc(length + 1, 1); /* Which open lists are (quote x) */
  if (!result || !quotes)
    abort();
  for (const char *at = text; *at;) {
    const char *start = at;
    if (*at == '"') {
      for (at++; *at && *at != '"';)
        at += *at == '\\' && at[1] ? 2 : 1;
      at += *at == '"';
    } else if (*at == '\\' && at[1]) {
      at += 2;
    } else if (strncmp(at, "(quote ", 7) == 0) {
      quotes[depth++] = true;
      *to++ = '\'';
      at += 7;
      continue;
    } else if (*at == ')' && depth && quotes[--depth]) {
      quotes[depth] = false;
      at++;
      continue;
    } else if (*at == '(') {
      depth++;
      size_t head = strncmp(at, "(lambda ", 8) == 0  ? 8
                    : strncmp(at, "(defun ", 7) == 0 ? 7
                                                     : 0;
      at += head == 7 ? 7 + strcspn(at + 7, " ()") + 1 : head ? head : 1;
      if (head && strncmp(at, "nil", 3) == 0 && strchr(" )", at[3])) {
        memcpy(to, start, (size_t)(at - start));
        to += at - start;
        memcpy(to, "()", 2);
        to += 2;
        at += 3;
        continue;
      }
    } else {
      at++;
    }
    memcpy(to, start, (size_t)(at - start));
    to += at - start;
  }
  *to = '\0';
  free(quotes);
  free(text);
  return result;
}

/* FORM is the source of a function, NULL for a variable. */
static void remember_definition(const char *name, Lisp form) {
  struct Definition *definition = definition_of(name);
  if (!definition) {
    definitions =
        realloc(definitions, ++definition_count * sizeof(*definitions));
    if (!definitions)
      abort();
    definition = &definitions[definition_count - 1];
    *definition = (struct Definition){.name = strdup(name)};
  }
  free(definition->source);
  free(definition->file);
  definition->source =
      form ? for_compiler(lisp_write_to_string(form)) : NULL;
  definition->file = loading_file ? strdup(loading_file) : NULL;
  definition->line = loading_file ? definition_line(name) : 0;
  glemax_monad_image_defined(lisp_monad_image());
}

void interpret_hand_over(GlemaxMonadImage *image,
                         InterpretCompile compile) {
  size_t count = definition_count;
  definition_count = 0;
  /* All variables first: a function refers to them. */
  for (size_t i = 0; i < count; i++) {
    const char *name = definitions[i].name;
    if (definitions[i].source) {
      lisp_forget_definition(name);
      continue;
    }
    Lisp value = lisp_lookup(name, NULL);
    lisp_forget_definition(name);
    char form[512];
    snprintf(form, sizeof(form), "(define %s nil)", name);
    if (compile(image, form, NULL, 0))
      glemax_monad_image_binding_set(image, name, value);
    lisp_drop(&value);
  }
  for (size_t i = 0; i < count; i++) {
    if (definitions[i].source)
      compile(image, definitions[i].source, definitions[i].file,
              definitions[i].line);
    free(definitions[i].file);
    free(definitions[i].name);
    free(definitions[i].source);
  }
}

/// What can be interpreted

static int compare_names(const void *a, const void *b) {
  return strcmp(*(const char *const *)a, *(const char *const *)b);
}

static bool unbound(GlemaxMonadImage *image, const char *name) {
  bool bound = false;
  Lisp value = lisp_lookup(name, &bound);
  lisp_drop(&value);
  return !bound && !glemax_monad_image_binding_exists(image, name);
}

static bool compiler_knows(const char *name) {
  static const char *const compiler_names[] = {
#include "compiler_names.h"
  };
  return bsearch(&name, compiler_names,
                 sizeof(compiler_names) / sizeof(*compiler_names),
                 sizeof(*compiler_names), compare_names);
}

/* Nothing has the name NAME, not even in the compiler. */
static bool nameless(GlemaxMonadImage *image, const char *name) {
  return unbound(image, name) &&
         !dlsym(RTLD_DEFAULT, name) && /* C functions are callable, too */
         !compiler_knows(name);
}

/* Using NAME is an error, which needs no compiler to find out.  A file with
 * such errors goes to the compiler nevertheless: it reports them at once. */
static bool unknown(GlemaxMonadImage *image, const char *name) {
  return !loading_file && nameless(image, name);
}

/* What encloses a place in the source. */
typedef struct Enclosing {
  char head[8]; /* The first word, if it is short */
  int elements;
  bool bindings; /* The variables of a `let' */
  char closer;
} Enclosing;

static bool takes_bindings(const Enclosing *list) {
  return list->elements == 1 && (strcmp(list->head, "let") == 0 ||
                                 strcmp(list->head, "let*") == 0 ||
                                 strcmp(list->head, "letrec") == 0);
}

typedef enum Syntax { SYNTAX_PLAIN, SYNTAX_OTHER, SYNTAX_OPEN } Syntax;

/* The compiler's reader knows more syntax than the host's.  Accept only text
 * that both read alike, after making [VARIABLE VALUE], [TEST BODY...] in `cond'
 * and #'FUNCTION in TEXT into what they stand for.  SYNTAX_OPEN is text that
 * ends too early. */
static Syntax plain_syntax(char *text) {
  enum { MAX_DEPTH = 256 };
  Enclosing lists[MAX_DEPTH] = {{.elements = 2}};
  int depth_here = 0;
  for (char *c = text; *c; c++) {
    if (strchr(" \t\n\r\f", *c))
      continue;
    Enclosing *list = &lists[depth_here];
    if (*c == ';') {
      c += strcspn(c, "\n");
      c -= !*c;
    } else if (*c == '"') {
      for (c++; *c && *c != '"'; c++)
        if (*c == '\\' && c[1])
          c++;
      if (!*c)
        return SYNTAX_OPEN;
      list->elements++;
    } else if (*c == '(' || *c == '[') {
      if (depth_here + 1 == MAX_DEPTH)
        return SYNTAX_OTHER;
      if (*c == '[' && !list->bindings && strcmp(list->head, "cond") != 0)
        return SYNTAX_OTHER;
      lists[++depth_here] = (Enclosing){
          .bindings = *c == '(' && takes_bindings(list),
          .closer = *c == '(' ? ')' : ']'};
      list->elements++;
      *c = '(';
    } else if (*c == ')' || *c == ']') {
      if (!depth_here || *c != list->closer)
        return SYNTAX_OTHER;
      *c = ')';
      depth_here--;
    } else if (*c == '\'') {
      if (c[1] && c[2] == '\'') // A character literal
        return SYNTAX_OTHER;
    } else if (*c == '#' && c[1] == '\'' && c[2] && !strchr(" \t\n)", c[2])) {
      *c++ = ' ';
      *c = ' ';
    } else {
      size_t length = strcspn(c, " \t\n\r\f()[]\";'");
      for (size_t i = 0; i < length; i++)
        if (strchr("{}|\\`,#", c[i]))
          return SYNTAX_OTHER;
      if (!list->elements && length < sizeof(list->head))
        memcpy(list->head, c, length);
      list->elements++;
      c += length - 1;
    }
  }
  return depth_here ? SYNTAX_OPEN : SYNTAX_PLAIN;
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

static bool variable_bound(const char *name);

bool interpret_variable_bound(const char *name) { return variable_bound(name); }

static bool variable_bound(const char *name) {
  bool found = false;
  Lisp value = lisp_lookup(name, &found);
  bool variable = found && value && !lisp_is_procedure(value);
  lisp_drop(&value);
  if (is_host_variable(name))
    return variable;
  /* The value of `+' is a function, which the compiler finds. */
  char builtin[64];
  snprintf(builtin, sizeof(builtin), "builtin-%s", name);
  Lisp function = variable ? lisp_host_primitive(builtin) : NULL;
  if (function) {
    lisp_drop(&function);
    return false;
  }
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
  /* Monad's core has some of these too, for its own types. */
  if (function && defined_in_monad(image, name, &info) &&
      !strstr(info.source_name, "/core/")) {
    /* A variable can have the same name, such as `buffer-file-name'. */
    Lisp value = lisp_lookup(name, NULL);
    if (lisp_is_procedure(value))
      lisp_drop(&function);
    lisp_drop(&value);
  }
  return function;
}

/* The function NAME, owned, or NULL. */
static Lisp named_function(GlemaxMonadImage *image, const char *name) {
  Lisp function = builtin_function(image, name);
  if (!function) {
    bool found = false;
    function = lisp_lookup(name, &found);
    if (!found || !lisp_is_procedure(function))
      lisp_drop(&function);
  }
  return function;
}

static bool function_takes(Lisp function, size_t count) {
  const char *name;
  size_t minimum = 0, maximum = 0;
  monad_error_t error = {0};
  return monad_value_procedure_info(function, &name, &minimum, &maximum,
                                    &error) == MONAD_OK &&
         count >= minimum && count <= maximum;
}

bool interpret_name_free(const char *name) {
  return nameless(lisp_monad_image(), name);
}

bool interpret_function(const char *name) {
  Lisp function = named_function(lisp_monad_image(), name);
  bool found = function != NULL;
  lisp_drop(&function);
  return found;
}

int interpret_function_named(const char *name) {
  GlemaxMonadDefinitionInfo info;
  if (!defined_in_monad(lisp_monad_image(), name, &info) ||
      !info.has_signature)
    return 0;
  int count = 0;
  char *rest = NULL;
  strtok_r(info.signature, " ()", &rest);
  for (char *word; (word = strtok_r(NULL, " ()", &rest));) {
    if (strcmp(word, "&rest") == 0)
      break;
    count += word[0] != '&';
  }
  return count;
}

bool interpret_function_takes(const char *name, int count) {
  Lisp function = named_function(lisp_monad_image(), name);
  if (!function)
    return compiler_knows(name) ||
           glemax_monad_image_binding_exists(lisp_monad_image(), name);
  bool takes = function_takes(function, (size_t)count);
  lisp_drop(&function);
  return takes;
}

/* The names visible where a form is: only the symbols count. */
static bool supported(GlemaxMonadImage *image, Lisp form, Local *scope);

/* (catch True BODY HANDLER), two functions, as Monad has it */
static bool catches_with_handler(Lisp arguments, size_t count) {
  Lisp tag = count == 3 ? first(arguments) : NULL;
  return tag && (named(tag, "True") || tag == LISP_T || lisp_true_p(tag)) &&
         !lisp_is_cons(tag);
}

static bool all_supported(GlemaxMonadImage *image, Lisp forms, Local *scope) {
  for (; lisp_is_pair(forms); forms = lisp_cdr_borrowed(forms))
    if (!supported(image, lisp_car_borrowed(forms), scope))
      return false;
  return true;
}

static Local *add_name(Lisp symbol, Local *scope) {
  return bind(symbol, lisp_own(LISP_NIL), share(scope));
}

static bool is_name(Lisp form) {
  return lisp_is_symbol(form) && lisp_symbol_name(form)[0] != ':' &&
         !constant_symbol(lisp_symbol_name(form));
}

/* Can a function with PARAMETERS and BODY be interpreted? */
static bool function_supported(GlemaxMonadImage *image, Lisp parameters,
                               Lisp body, Local *scope) {
  if (!lisp_is_true(lisp_list_p(parameters)) || !lisp_is_pair(body))
    return false;
  scope = share(scope);
  bool ok = true;
  for (; ok && lisp_is_pair(parameters); parameters = rest(parameters)) {
    Local *outer = scope;
    ok = is_name(first(parameters));
    scope = add_name(first(parameters), outer);
    release(outer);
  }
  for (; ok && lisp_is_pair(body); body = rest(body))
    if (named(first(first(body)), "interactive"))
      ok = lisp_is_string(second(first(body))) ||
           all_supported(image, rest(first(body)), scope);
    else
      ok = named(first(first(body)), "declare") ||
           supported(image, first(body), scope);
  release(scope);
  return ok;
}

/* The variables of BINDINGS, all nil. */
static Local *bind_names(Lisp bindings, Local *outer) {
  Local *scope = share(outer);
  for (; lisp_is_pair(bindings); bindings = rest(bindings)) {
    Lisp binding = first(bindings);
    scope = bind(lisp_is_pair(binding) ? first(binding) : binding,
                 lisp_own(LISP_NIL), scope);
  }
  return scope;
}

/* (let (VARIABLE (VARIABLE VALUE)...) BODY...) */
static bool let_supported(GlemaxMonadImage *image, Lisp arguments,
                          SpecialForm kind, Local *outer) {
  if (!lisp_is_true(lisp_list_p(first(arguments))) ||
      !lisp_is_pair(rest(arguments)))
    return false;
  Local *scope =
      kind == FORM_LETREC ? bind_names(first(arguments), outer) : share(outer);
  bool ok = true;
  for (Lisp at = first(arguments); ok && lisp_is_pair(at); at = rest(at)) {
    Lisp binding = first(at);
    Lisp symbol = lisp_is_pair(binding) ? first(binding) : binding;
    ok = is_name(symbol) && lisp_nil_p(rest(rest(binding))) &&
         supported(image, second(binding), kind == FORM_LET ? outer : scope);
    Local *before = scope;
    scope = add_name(symbol, before);
    release(before);
  }
  ok = ok && all_supported(image, rest(arguments), scope);
  release(scope);
  return ok;
}

static bool form_supported(GlemaxMonadImage *image, Lisp form, Local *scope) {
  if (lisp_is_symbol(form)) {
    const char *name = lisp_symbol_name(form);
    if (name[0] == ':' || constant_symbol(name) || find_local(scope, form) ||
        variable_bound(name))
      return true;
    Lisp function = named_function(image, name);
    bool found = function != NULL;
    lisp_drop(&function);
    return found || unknown(image, name);
  }
  if (!lisp_is_pair(form))
    return lisp_nil_p(form) || lisp_is_eq(form, LISP_T) ||
           lisp_is_integer(form) || lisp_is_number(form) ||
           lisp_is_string(form);
  if (!lisp_is_true(lisp_list_p(form)))
    return false;
  Lisp head = first(form), arguments = rest(form);
  if (lisp_is_pair(head))
    return named(first(head), "lambda") && supported(image, head, scope) &&
           all_supported(image, arguments, scope);
  if (!lisp_is_symbol(head))
    return false;
  int64_t count = lisp_length(arguments);
  if (find_local(scope, head))
    return all_supported(image, arguments, scope);

  switch (special_form(head)) {
  case FORM_NOTHING:
  case FORM_QUOTE:
    return count == 1;
  case FORM_SETQ:
    if (!count || count % 2)
      return false;
    for (; lisp_is_pair(arguments); arguments = rest(rest(arguments)))
      if (!is_name(first(arguments)) ||
          !(find_local(scope, first(arguments)) ||
            variable_bound(lisp_symbol_name(first(arguments))) ||
            unbound(image, lisp_symbol_name(first(arguments)))) ||
          !supported(image, second(arguments), scope))
        return false;
    return true;
  case FORM_IF:
  case FORM_WHEN:
  case FORM_UNLESS:
    return count >= 2 && all_supported(image, arguments, scope);
  case FORM_AND:
  case FORM_OR:
  case FORM_SEQUENCE:
  case FORM_PROG1:
  case FORM_WHILE:
  case FORM_UNWIND_PROTECT:
    return count >= 1 && all_supported(image, arguments, scope);
  case FORM_WITH_BUFFER:
  case FORM_CATCH:
    if (catches_with_handler(arguments, count))
      return all_supported(image, rest(arguments), scope);
    return count >= 2 && all_supported(image, arguments, scope) &&
           (special_form(head) == FORM_WITH_BUFFER ||
            named(first(first(arguments)), "quote"));
  case FORM_THUNK:
  case FORM_IGNORE_ERRORS:
    return all_supported(image, arguments, scope);
  case FORM_COND:
    for (; lisp_is_pair(arguments); arguments = rest(arguments)) {
      Lisp clause = first(arguments);
      if (!lisp_is_pair(clause) || !lisp_is_true(lisp_list_p(clause)) ||
          !(named(first(clause), "else")
                ? all_supported(image, rest(clause), scope)
                : all_supported(image, clause, scope)))
        return false;
    }
    return true;
  case FORM_LET:
  case FORM_LET_STAR:
  case FORM_LETREC:
    return let_supported(image, arguments, special_form(head), scope);
  case FORM_LAMBDA:
    return count >= 2 &&
           function_supported(image, first(arguments), rest(arguments), scope);
  case FORM_DOLIST:
  case FORM_DOTIMES: {
    Lisp spec = first(arguments);
    if (!lisp_is_pair(spec) || !is_name(first(spec)) ||
        !supported(image, second(spec), scope))
      return false;
    Local *inner = add_name(first(spec), scope);
    bool ok = all_supported(image, rest(rest(spec)), inner) &&
              all_supported(image, rest(arguments), inner);
    release(inner);
    return ok;
  }
  case FORM_CONDITION_CASE: {
    Lisp variable = first(arguments);
    if (count < 2 || !(lisp_nil_p(variable) || is_name(variable)) ||
        !supported(image, second(arguments), scope))
      return false;
    Local *inner = lisp_nil_p(variable) ? share(scope)
                                        : add_name(variable, scope);
    bool ok = true;
    for (Lisp at = rest(rest(arguments)); ok && lisp_is_pair(at); at = rest(at))
      ok = lisp_is_pair(first(at)) &&
           all_supported(image, rest(first(at)), inner);
    release(inner);
    return ok;
  }
  case FORM_DEFINE:
  case FORM_DEFUN:
  case FORM_DEFVAR:
    return false; /* Only at the top level */
  case FORM_CALL:
    break;
  }
  Lisp function = named_function(image, lisp_symbol_name(head));
  if (!function)
    return unknown(image, lisp_symbol_name(head)) &&
           all_supported(image, arguments, scope);
  bool fits = function_takes(function, (size_t)count);
  lisp_drop(&function);
  return fits && all_supported(image, arguments, scope);
}

/* The innermost form that needs the compiler, as text; for its first report. */
static char *needs_compiler;

char *interpret_take_reason(void) {
  char *reason = needs_compiler;
  needs_compiler = NULL;
  return reason;
}

static bool supported(GlemaxMonadImage *image, Lisp form, Local *scope) {
  bool ok = form_supported(image, form, scope);
  if (!ok && !needs_compiler)
    needs_compiler = lisp_write_to_string(form);
  return ok;
}

/* A definition at top level, whose name is visible to the forms after it. */
static Lisp defined_name(Lisp form) {
  if (!lisp_is_pair(form) || !lisp_is_symbol(first(form)))
    return NULL;
  SpecialForm kind = special_form(first(form));
  if (kind != FORM_DEFINE && kind != FORM_DEFUN && kind != FORM_DEFVAR)
    return NULL;
  Lisp name = second(form);
  if (kind == FORM_DEFINE && lisp_is_pair(name))
    name = first(name);
  return is_name(name) ? name : NULL;
}

static bool defines_function(Lisp form) {
  return special_form(first(form)) == FORM_DEFUN ||
         lisp_is_pair(second(form)) ||
         named(first(second(rest(form))), "lambda");
}

/* The parameters and body of the function that FORM defines. */
static Lisp function_part(Lisp form, bool body) {
  if (special_form(first(form)) == FORM_DEFUN)
    form = rest(form); /* (NAME (PARAMETER...) BODY...) */
  else if (lisp_is_pair(second(form)))
    return body ? rest(rest(form)) : rest(second(form));
  else
    form = second(rest(form)); /* (lambda (PARAMETER...) BODY...) */
  return body ? rest(rest(form)) : second(form);
}

/* Add the names that FORMS, all of a file, define to SCOPE, which is
 * consumed: a function may use a later one. */
static Local *add_definitions(Lisp forms, Local *scope) {
  for (; lisp_is_pair(forms); forms = rest(forms)) {
    Lisp form = first(forms);
    Lisp name = defined_name(form);
    if (!name && lisp_is_pair(form) && named(first(form), "setq"))
      name = second(form);
    if (!name || !is_name(name))
      continue;
    Local *outer = scope;
    scope = add_name(name, outer);
    release(outer);
  }
  return scope;
}

static bool top_level_supported(GlemaxMonadImage *image, Lisp form,
                                Local *scope) {
  if (!lisp_is_true(lisp_list_p(form)))
    return supported(image, form, scope);
  Lisp name = defined_name(form);
  if (!name) {
    if (lisp_is_symbol(first(form)) &&
        special_form(first(form)) == FORM_SEQUENCE) {
      Local *inner = share(scope);
      bool ok = lisp_is_pair(rest(form));
      for (Lisp at = rest(form); ok && lisp_is_pair(at); at = rest(at)) {
        ok = top_level_supported(image, first(at), inner);
        Lisp added = ok ? defined_name(first(at)) : NULL;
        if (added) {
          Local *outer = inner;
          inner = add_name(added, outer);
          release(outer);
        }
      }
      release(inner);
      return ok;
    }
    return supported(image, form, scope);
  }

  /* Compiled code reaches its functions and variables directly, so only the
   * compiler can replace those. */
  const char *text = lisp_symbol_name(name);
  GlemaxMonadDefinitionInfo info;
  if (!defined_here(text) &&
      (lisp_is_host_primitive(text) || defined_in_monad(image, text, &info) ||
       glemax_monad_image_binding_exists(image, text) || variable_bound(text)))
    return false;
  if (defines_function(form)) {
    Local *inner = add_name(name, scope);
    bool ok = function_supported(image, function_part(form, false),
                                 function_part(form, true), inner);
    release(inner);
    return ok;
  }
  return lisp_is_pair(rest(rest(form))) &&
         supported(image, second(rest(form)), scope);
}

/// Evaluation

static int depth;

static Lisp evaluate(Lisp form, Local *locals);

/* Value of the last of FORMS, stopping early at a value equal in truth to
 * STOP when it is 0 or 1. */
static Lisp evaluate_sequence(Lisp forms, Local *locals, int stop) {
  Lisp value = lisp_own(LISP_NIL);
  for (; lisp_is_pair(forms); forms = lisp_cdr_borrowed(forms)) {
    lisp_drop(&value);
    value = evaluate(lisp_car_borrowed(forms), locals);
    if (stop >= 0 && lisp_is_true(value) == (stop == 1))
      break;
  }
  return value;
}

/* A signal leaves LOCALS and the like behind; that memory is lost. */
static monad_status_t call_closure(LispSpace *space, size_t count,
                                   Lisp const *arguments, Lisp *result,
                                   void *context, monad_error_t *error) {
  (void)space;
  (void)error;
  const Closure *closure = context;
  if (depth > 1600) {
    depth = 0;
    lisp_throw_with_message(
        "excessive-lisp-nesting", lisp_own(LISP_NIL),
        strdup("Lisp nesting exceeds ‘max-lisp-eval-depth’"));
  }
  Local *locals = share(closure->locals);
  size_t used = 0;
  bool takes_rest = false;
  for (Lisp at = closure->parameters; lisp_is_pair(at);
       at = lisp_cdr_borrowed(at)) {
    Lisp parameter = lisp_car_borrowed(at);
    if (named(parameter, "&optional"))
      continue;
    if (named(parameter, "&rest")) {
      takes_rest = true;
      continue;
    }
    Lisp value = lisp_own(LISP_NIL);
    if (takes_rest) {
      for (size_t i = count; i > used; i--) {
        Lisp list = lisp_cons(arguments[i - 1], value);
        lisp_drop(&value);
        value = list;
      }
      used = count;
    } else if (used < count) {
      value = lisp_own(arguments[used++]);
    }
    locals = bind(parameter, value, locals);
  }
  int outer_depth = depth++;
  *result = evaluate_sequence(closure->body, locals, -1);
  depth = outer_depth;
  release(locals);
  return MONAD_OK;
}

static void set_property(Lisp function, const char *property, Lisp value) {
  Lisp symbol = lisp_symbol(property);
  lisp_set_procedure_property_x(function, symbol, value);
  lisp_drop(&symbol);
}

static Lisp thunk(Lisp body, Local *locals);

/* A function named NAME, or an anonymous one if NULL. */
static Lisp make_function(const char *name, Lisp parameters, Lisp body,
                          Local *locals) {
  Lisp documentation = NULL, interactive = NULL;
  for (; lisp_is_pair(body); body = rest(body)) {
    if (lisp_is_string(first(body)) && !documentation && lisp_is_pair(rest(body)))
      documentation = first(body);
    else if (named(first(first(body)), "interactive"))
      interactive = first(body);
    else if (!named(first(first(body)), "declare"))
      break;
  }
  char anonymous[32];
  if (!name) { /* Properties go by name, too */
    static unsigned count;
    snprintf(anonymous, sizeof(anonymous), "__lambda_%u", count++);
    name = anonymous;
  }
  Closure *closure = malloc(sizeof(*closure));
  if (!closure)
    abort();
  *closure = (Closure){lisp_own(parameters), lisp_own(body), share(locals)};
  size_t minimum = 0, maximum = 0;
  bool optional = false;
  for (Lisp at = parameters; lisp_is_pair(at); at = rest(at)) {
    if (named(first(at), "&rest")) {
      maximum = SIZE_MAX;
      break;
    }
    if (named(first(at), "&optional")) {
      optional = true;
      continue;
    }
    maximum++;
    minimum += !optional;
  }
  Lisp function =
      lisp_make_function(name, minimum, maximum, call_closure, closure);
  if (documentation)
    set_property(function, "documentation", documentation);
  if (interactive) {
    Lisp spec = lisp_nil_p(rest(interactive)) ? lisp_string("")
                : lisp_is_string(second(interactive))
                    ? lisp_own(second(interactive))
                    : thunk(rest(interactive), locals);
    set_property(function, "interactive-spec", spec);
    lisp_drop(&spec);
  }
  return function;
}

bool interpreted_procedure(Lisp procedure) {
  monad_error_t error = {0};
  monad_dynamic_native_fn function;
  void *context;
  return monad_value_procedure_target(procedure, &function, &context, &error) ==
             MONAD_OK &&
         function == call_closure;
}

static Lisp thunk(Lisp body, Local *locals) {
  return make_function(NULL, LISP_NIL, body, locals);
}

/* Call the primitive NAME, dropping the arguments. */
static Lisp call_with(const char *name, Lisp owned_a, Lisp owned_b,
                      Lisp owned_c) {
  Lisp values[] = {owned_a, owned_b, owned_c};
  int count = owned_c ? 3 : owned_b ? 2 : 1;
  ImagePrimitive control = condition_primitive(name);
  Lisp result;
  if (control) { /* It calls functions of the image. */
    RuntimeValue *arguments[3];
    for (int i = 0; i < count; i++)
      arguments[i] = image_value_from_lisp(values[i]);
    int outer_depth = depth;
    result = image_value_to_lisp(control(count, arguments));
    depth = outer_depth;
  } else {
    result = lisp_call_named(name, (size_t)count, values);
  }
  for (int i = 0; i < count; i++)
    lisp_drop(&values[i]);
  return result;
}

/* Compiled calls pass nil for the optional arguments they leave out. */
static size_t pad_arguments(Lisp function, size_t count, Lisp *values) {
  const char *name;
  size_t minimum = 0, maximum = 0;
  monad_error_t error = {0};
  if (monad_value_procedure_info(function, &name, &minimum, &maximum,
                                 &error) == MONAD_OK &&
      count >= minimum && maximum <= 16 && strcmp(name, "set-marker") != 0)
    while (count < maximum)
      values[count++] = lisp_own(LISP_NIL);
  return count;
}

static Lisp evaluate_call(Lisp function, Lisp arguments, Local *locals) {
  enum { MAX_ARGUMENTS = 64 };
  Lisp values[MAX_ARGUMENTS];
  size_t count = 0;
  for (; lisp_is_pair(arguments) && count < MAX_ARGUMENTS;
       arguments = lisp_cdr_borrowed(arguments))
    values[count++] = evaluate(lisp_car_borrowed(arguments), locals);
  count = pad_arguments(function, count, values);
  Lisp result = lisp_call(function, count, values);
  for (size_t i = 0; i < count; i++)
    lisp_drop(&values[i]);
  return result;
}

static Lisp evaluate_symbol(Lisp symbol, Local *locals) {
  const char *name = lisp_symbol_name(symbol);
  Lisp constant = constant_symbol(name);
  if (constant)
    return lisp_own(constant);
  if (name[0] == ':')
    return lisp_own(symbol);
  Local *local = find_local(locals, symbol);
  if (local)
    return lisp_own(local->value);
  Lisp function = builtin_function(lisp_monad_image(), name);
  if (function && !variable_bound(name))
    return function;
  lisp_drop(&function);
  bool found = false;
  Lisp value = lisp_lookup(name, &found);
  if (!found) {
    char message[256];
    snprintf(message, sizeof(message), "Symbol’s value as variable is void: %s",
             name);
    lisp_throw_with_message("void-variable", lisp_cons(symbol, LISP_NIL),
                            strdup(message));
  }
  return value;
}

static void define_variable(Lisp name, Lisp value) {
  lisp_c_define(lisp_symbol_name(name), lisp_own(value));
  remember_definition(lisp_symbol_name(name), NULL);
}

bool interpret_define_variable(const char *name, Lisp value) {
  if (!glemax_monad_image_interprets(lisp_monad_image()))
    return false;
  lisp_c_define(name, lisp_own(value));
  remember_definition(name, NULL);
  return true;
}

static Lisp assign(Lisp arguments, Local *locals) {
  Lisp value = lisp_own(LISP_NIL);
  for (; lisp_is_pair(arguments); arguments = rest(rest(arguments))) {
    lisp_drop(&value);
    value = evaluate(second(arguments), locals);
    Local *local = find_local(locals, first(arguments));
    if (local) {
      lisp_drop(&local->value);
      local->value = lisp_own(value);
    } else if (!variable_bound(lisp_symbol_name(first(arguments)))) {
      define_variable(first(arguments), value);
    } else {
      Lisp ignored =
          call_with("setq-impl", lisp_own(first(arguments)), lisp_own(value),
                    NULL);
      lisp_drop(&ignored);
    }
  }
  return value;
}

static Lisp evaluate_letrec(Lisp arguments, Local *outer) {
  Local *locals = bind_names(first(arguments), outer);
  for (Lisp at = first(arguments); lisp_is_pair(at); at = rest(at)) {
    Lisp binding = first(at);
    if (!lisp_is_pair(binding))
      continue;
    Lisp value = evaluate(second(binding), locals);
    Local *local = find_local(locals, first(binding));
    lisp_drop(&local->value);
    local->value = value;
  }
  Lisp value = evaluate_sequence(rest(arguments), locals, -1);
  release(locals);
  return value;
}

static Lisp evaluate_let(Lisp arguments, bool sequential, Local *outer) {
  Local *locals = share(outer);
  for (Lisp at = first(arguments); lisp_is_pair(at); at = rest(at)) {
    Lisp binding = first(at);
    Lisp value = evaluate(second(binding), sequential ? locals : outer);
    locals = bind(lisp_is_pair(binding) ? first(binding) : binding, value,
                  locals);
  }
  Lisp value = evaluate_sequence(rest(arguments), locals, -1);
  release(locals);
  return value;
}

/* (dolist (VARIABLE LIST RESULT) BODY...), or dotimes with a count. */
static Lisp evaluate_loop(Lisp arguments, bool over_list, Local *outer) {
  Lisp spec = first(arguments);
  Lisp over = evaluate(second(spec), outer);
  int64_t count = over_list ? 0 : lisp_to_int(over), index = 0;
  for (Lisp at = over; over_list ? lisp_is_pair(at) : index < count; index++) {
    Local *locals =
        bind(first(spec),
             over_list ? lisp_own(lisp_car_borrowed(at)) : lisp_from_int(index),
             share(outer));
    Lisp ignored = evaluate_sequence(rest(arguments), locals, -1);
    lisp_drop(&ignored);
    release(locals);
    if (over_list)
      at = lisp_cdr_borrowed(at);
  }
  Local *locals =
      bind(first(spec), over_list ? lisp_own(LISP_NIL) : lisp_from_int(index),
           share(outer));
  Lisp value = evaluate_sequence(rest(rest(spec)), locals, -1);
  release(locals);
  lisp_drop(&over);
  return value;
}

static Lisp list_of(Lisp owned_a, Lisp owned_b, Lisp owned_tail) {
  Lisp inner = lisp_cons(owned_b, owned_tail);
  Lisp list = lisp_cons(owned_a, inner);
  lisp_drop(&owned_a);
  lisp_drop(&owned_b);
  lisp_drop(&owned_tail);
  lisp_drop(&inner);
  return list;
}

/* (condition-case VARIABLE FORM (CONDITION BODY...)...): the primitive wants
 * the form as a function, the conditions, and a function of the number of the
 * chosen clause and the error. */
static Lisp evaluate_condition_case(Lisp variable, Lisp form, Lisp clauses,
                                    Local *locals) {
  Lisp number = lisp_symbol("--clause");
  Lisp conditions = lisp_own(LISP_NIL), cond = lisp_own(LISP_NIL);
  int64_t index = lisp_length(clauses);
  Lisp reversed = lisp_reverse(clauses);
  for (Lisp at = reversed; lisp_is_pair(at); at = rest(at)) {
    Lisp test = list_of(lisp_symbol("="), lisp_own(number),
                        lisp_list1(lisp_from_int(--index)));
    Lisp nothing = lisp_cons(LISP_NIL, LISP_NIL);
    Lisp body = rest(first(at));
    Lisp clause = lisp_cons(test, lisp_is_pair(body) ? body : nothing);
    lisp_drop(&nothing);
    Lisp more = lisp_cons(clause, cond);
    lisp_drop(&test);
    lisp_drop(&clause);
    lisp_drop(&cond);
    cond = more;
    more = lisp_cons(first(first(at)), conditions);
    lisp_drop(&conditions);
    conditions = more;
  }
  lisp_drop(&reversed);
  Lisp choose = lisp_cons(lisp_symbol("cond"), cond);
  Lisp handler_body = lisp_cons(choose, LISP_NIL);
  Lisp parameters =
      list_of(lisp_own(number),
              lisp_nil_p(variable) ? lisp_symbol("--error") : lisp_own(variable),
              lisp_own(LISP_NIL));
  Lisp handler = make_function(NULL, parameters, handler_body, locals);
  Lisp body = lisp_cons(form, LISP_NIL);
  Lisp protected = thunk(body, locals);
  lisp_drop(&cond);
  lisp_drop(&choose);
  lisp_drop(&handler_body);
  lisp_drop(&parameters);
  lisp_drop(&body);
  lisp_drop(&number);
  return call_with("condition-case-call", protected, conditions, handler);
}

static Lisp evaluate(Lisp form, Local *locals) {
  if (lisp_is_symbol(form))
    return evaluate_symbol(form, locals);
  if (!lisp_is_pair(form))
    return lisp_own(form);

  Lisp head = lisp_car_borrowed(form), arguments = lisp_cdr_borrowed(form);
  Local *local = lisp_is_symbol(head) ? find_local(locals, head) : NULL;
  if (local || lisp_is_pair(head)) {
    Lisp function = local ? lisp_own(local->value) : evaluate(head, locals);
    Lisp value = evaluate_call(function, arguments, locals);
    lisp_drop(&function);
    return value;
  }
  SpecialForm kind = special_form(head);
  switch (kind) {
  case FORM_NOTHING:
    return lisp_own(LISP_NIL);
  case FORM_QUOTE:
    return lisp_own(first(arguments));
  case FORM_SETQ:
    return assign(arguments, locals);
  case FORM_IF:
  case FORM_WHEN:
  case FORM_UNLESS: {
    Lisp test = evaluate(first(arguments), locals);
    bool chosen = lisp_is_true(test) == (kind != FORM_UNLESS);
    lisp_drop(&test);
    Lisp body = rest(arguments);
    if (kind != FORM_IF)
      return chosen ? evaluate_sequence(body, locals, -1) : lisp_own(LISP_NIL);
    return chosen ? evaluate(first(body), locals)
                  : evaluate_sequence(rest(body), locals, -1);
  }
  case FORM_SEQUENCE:
    return evaluate_sequence(arguments, locals, -1);
  case FORM_PROG1: {
    Lisp value = evaluate(first(arguments), locals);
    Lisp ignored = evaluate_sequence(rest(arguments), locals, -1);
    lisp_drop(&ignored);
    return value;
  }
  case FORM_AND:
    return evaluate_sequence(arguments, locals, 0);
  case FORM_OR:
    return evaluate_sequence(arguments, locals, 1);
  case FORM_COND:
    for (; lisp_is_pair(arguments); arguments = lisp_cdr_borrowed(arguments)) {
      Lisp clause = lisp_car_borrowed(arguments);
      if (named(first(clause), "else"))
        return evaluate_sequence(rest(clause), locals, -1);
      Lisp test = evaluate(first(clause), locals);
      if (lisp_is_true(test)) {
        if (!lisp_is_pair(rest(clause)))
          return test;
        lisp_drop(&test);
        return evaluate_sequence(rest(clause), locals, -1);
      }
      lisp_drop(&test);
    }
    return lisp_own(LISP_NIL);
  case FORM_WHILE:
    for (;;) {
      Lisp test = evaluate(first(arguments), locals);
      bool more = lisp_is_true(test);
      lisp_drop(&test);
      if (!more)
        return lisp_own(LISP_NIL);
      Lisp ignored = evaluate_sequence(rest(arguments), locals, -1);
      lisp_drop(&ignored);
    }
  case FORM_LET:
  case FORM_LET_STAR:
    return evaluate_let(arguments, kind == FORM_LET_STAR, locals);
  case FORM_LETREC:
    return evaluate_letrec(arguments, locals);
  case FORM_LAMBDA:
    return make_function(NULL, first(arguments), rest(arguments), locals);
  case FORM_DOLIST:
  case FORM_DOTIMES:
    return evaluate_loop(arguments, kind == FORM_DOLIST, locals);
  case FORM_CONDITION_CASE:
    return evaluate_condition_case(first(arguments), second(arguments),
                                   rest(rest(arguments)), locals);
  case FORM_IGNORE_ERRORS: {
    Lisp body = lisp_cons(lisp_symbol("progn"), arguments);
    Lisp clause = lisp_cons(lisp_symbol("error"), LISP_NIL);
    Lisp clauses = lisp_cons(clause, LISP_NIL);
    Lisp value = evaluate_condition_case(LISP_NIL, body, clauses, locals);
    lisp_drop(&body);
    lisp_drop(&clause);
    lisp_drop(&clauses);
    return value;
  }
  case FORM_UNWIND_PROTECT: {
    Lisp body = lisp_cons(first(arguments), LISP_NIL);
    Lisp protected = thunk(body, locals);
    lisp_drop(&body);
    return call_with("unwind-protect-call", protected,
                     thunk(rest(arguments), locals), NULL);
  }
  case FORM_CATCH:
    if (catches_with_handler(arguments, (size_t)lisp_length(arguments))) {
      Lisp body = evaluate(first(rest(arguments)), locals);
      return call_with("catch", lisp_bool(true), body,
                       evaluate(first(rest(rest(arguments))), locals));
    }
    return call_with("catch-call", evaluate(first(arguments), locals),
                     thunk(rest(arguments), locals), NULL);
  case FORM_WITH_BUFFER:
    return call_with("with-current-buffer-call",
                     evaluate(first(arguments), locals),
                     thunk(rest(arguments), locals), NULL);
  case FORM_THUNK: {
    char primitive[48];
    snprintf(primitive, sizeof(primitive), "%s-call", lisp_symbol_name(head));
    return call_with(primitive, thunk(arguments, locals), NULL, NULL);
  }
  case FORM_DEFINE:
  case FORM_DEFUN:
  case FORM_DEFVAR:
  case FORM_CALL:
    break;
  }
  const char *called = lisp_symbol_name(head);
  size_t length = strlen(called);
  if (length > 5 && memcmp(called + length - 5, "-call", 5) == 0 &&
      condition_primitive(called)) {
    Lisp values[3] = {NULL};
    for (int i = 0; i < 3 && lisp_is_pair(arguments);
         i++, arguments = rest(arguments))
      values[i] = evaluate(first(arguments), locals);
    return call_with(called, values[0], values[1], values[2]);
  }
  Lisp function = named_function(lisp_monad_image(), called);
  if (!function) {
    char message[256];
    snprintf(message, sizeof(message),
             "Symbol’s function definition is void: %s", lisp_symbol_name(head));
    lisp_throw_with_message("void-function", lisp_cons(head, LISP_NIL),
                            strdup(message));
  }
  Lisp value = evaluate_call(function, arguments, locals);
  lisp_drop(&function);
  return value;
}

/// Definitions

static void define_function(Lisp form, Lisp name) {
  const char *text = lisp_symbol_name(name);
  Lisp function = make_function(text, function_part(form, false),
                                function_part(form, true), NULL);
  lisp_c_define(text, lisp_own(function));
  remember_definition(text, form);
  lisp_drop(&function);
}

/* How many forms of the file have been started. */
static int forms_begun;

static bool redefining;

void interpret_redefine(bool again) { redefining = again; }

static Lisp evaluate_top_level(Lisp form) {
  Lisp name = defined_name(form);
  if (!name) {
    if (!lisp_is_pair(form) || !lisp_is_symbol(first(form)) ||
        special_form(first(form)) != FORM_SEQUENCE)
      return evaluate(form, NULL);
    Lisp value = lisp_own(LISP_NIL);
    for (Lisp at = rest(form); lisp_is_pair(at); at = rest(at)) {
      lisp_drop(&value);
      value = evaluate_top_level(first(at));
    }
    return value;
  }
  if (defines_function(form)) {
    define_function(form, name);
  } else {
    /* `defvar' leaves a variable that has a value alone. */
    if (special_form(first(form)) != FORM_DEFVAR ||
        redefining || !variable_bound(lisp_symbol_name(name))) {
      Lisp value = evaluate(second(rest(form)), NULL);
      define_variable(name, value);
      lisp_drop(&value);
    }
    Lisp documentation = first(rest(rest(rest(form))));
    if (lisp_is_string(documentation))
      lisp_set_property(name, "documentation", documentation);
  }
  return lisp_own(name);
}

static Lisp evaluate_file_forms(Lisp forms) {
  Lisp value = lisp_own(LISP_NIL);
  for (; lisp_is_pair(forms); forms = rest(forms)) {
    forms_begun++;
    lisp_drop(&value);
    value = evaluate_top_level(first(forms));
  }
  return value;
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

bool interpreted_definition_info(const char *name,
                                 GlemaxMonadDefinitionInfo *info) {
  const struct Definition *definition = definition_of(name);
  if (!definition)
    return false;
  info->found = true;
  if (definition->file) {
    info->has_source = true;
    snprintf(info->source_name, sizeof(info->source_name), "%s",
             definition->file);
    info->line = (uint32_t)definition->line;
  }
  if (!definition->source)
    return true;
  Lisp forms = read_forms(definition->source);
  Lisp words = lisp_cons(lisp_symbol(name), function_part(first(forms), false));
  char *signature = lisp_write_to_string(words);
  snprintf(info->signature, sizeof(info->signature), "%s", signature);
  info->has_signature = true;
  free(signature);
  lisp_drop(&words);
  lisp_drop(&forms);
  return true;
}

bool interpret_value(const char *source, Lisp *value) {
  GlemaxMonadImage *image = lisp_monad_image();
  if (!glemax_monad_image_interprets(image))
    return false;
  char *plain = strdup(source);
  Lisp forms = plain && plain_syntax(plain) == SYNTAX_PLAIN ? read_forms(plain)
                                                            : NULL;
  free(plain);
  if (!forms)
    return false;
  Lisp sequence = lisp_cons(lisp_symbol("progn"), forms);
  lisp_drop(&forms);
  bool ok = top_level_supported(image, sequence, NULL);
  free(interpret_take_reason());
  if (ok) /* An error passes through; SEQUENCE is lost then. */
    *value = evaluate_top_level(sequence);
  lisp_drop(&sequence);
  return ok;
}

/* The line where the form NUMBER of SOURCE starts. */
static int line_of_form(const char *source, int number) {
  Reader reader;
  reader_init_string(&reader, source);
  size_t start = 0;
  for (bool eof = false; number > 0 && !eof; number--) {
    if (lisp_reader_at_eof(&reader))
      break;
    start = reader.position - (size_t)reader.unget_count;
    Lisp form = reader_read(&reader, &eof);
    lisp_drop(&form);
  }
  int line = 1;
  for (size_t i = 0; i < start && source[i]; i++)
    line += source[i] == '\n';
  return line;
}

InterpretStatus interpret_source(GlemaxMonadImage *image, const char *file,
                                 const char *source, bool print,
                                 char **error) {
  *error = NULL;
  char *plain = strdup(source);
  Syntax syntax = plain ? plain_syntax(plain) : SYNTAX_OTHER;
  if (syntax == SYNTAX_OPEN && !file) {
    free(plain);
    *error = strdup("End of file during parsing");
    return INTERPRET_FAILED;
  }
  Lisp forms = syntax == SYNTAX_PLAIN ? read_forms(plain) : NULL;
  free(plain);
  if (!forms)
    return INTERPRET_UNSUPPORTED;
  if (!lisp_is_pair(forms)) {
    lisp_drop(&forms);
    return INTERPRET_OK;
  }
  Lisp sequence = lisp_cons(lisp_symbol("progn"), forms);
  const char *outer_file = loading_file, *outer_text = loading_text;
  loading_file = file;
  loading_text = source;
  Local *names = file ? add_definitions(forms, NULL) : NULL;
  bool ok = top_level_supported(image, sequence, names);
  release(names);
  loading_file = outer_file;
  loading_text = outer_text;
  if (!ok) {
    lisp_drop(&sequence);
    lisp_drop(&forms);
    return INTERPRET_UNSUPPORTED;
  }

  char *volatile failure = NULL;
  int outer_depth = depth, outer_begun = forms_begun;
  forms_begun = 0;
  loading_file = file;
  loading_text = source;
  LISP_PROTECT(
      frame,
      {
        Lisp value = evaluate_file_forms(forms);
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
  if (failure && file) {
    char *located = NULL;
    if (asprintf(&located, "%s:%d: %s", file, line_of_form(source, forms_begun),
                 failure) > 0) {
      free(failure);
      failure = located;
    }
  }
  forms_begun = outer_begun;
  depth = outer_depth;
  loading_file = outer_file;
  loading_text = outer_text;
  lisp_drop(&sequence);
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
  entry->interpreted = supported(lisp_monad_image(), form, NULL);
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
        value = entry->interpreted ? evaluate(form, NULL)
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
