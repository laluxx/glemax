#define _GNU_SOURCE
#include "elisp_host.h"
#include "elisp_internal.h"
#include "interpret.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "monad_image.h"
#include "monad_image_internal.h"
#include <ctype.h>
#include <setjmp.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct Block {
  struct Block *next;
  _Alignas(16) char bytes[];
} Block;

/* What the file defines. */
typedef struct Name {
  const char *text;
  int minimum, maximum; /* Of the arguments of a function */
  int named;            /* Without those of &rest */
  bool function, variable, mode, called;
  bool generic; /* A function that this file declares with its text */
  bool defined; /* A variable, by its own definition */
  int defined_at; /* The line of that */
  bool function_done, variable_done; /* Defined above this place */
  struct Name *next;
} Name;

typedef struct Expander {
  Block *blocks;
  size_t used, size;
  Name *names[256];
  int unique, line;
  bool final; /* The names are known */
  char *error;
  char *ran; /* What was evaluated, each after its kind and before a \1 */
  size_t ran_size;
  jmp_buf failed;
  const char *source;
  struct Expander *outer;
} Expander;

static Expander *here;

bool elisp_expanding(void) { return here != NULL; }

/// Evaluation while expanding

typedef enum { RUN_DEFINITION = 'd', RUN_REQUIRE = 'r', RUN_MACRO = 'm' } RunKind;

/* Evaluate TEXT; the value of a macro is stored in *VALUE.  An error is
 * returned as an owned message. */
static char *run_text(RunKind kind, const char *text, Lisp *value) {
  if (kind == RUN_MACRO)
    return elisp_evaluate_protected(text, value);
  if (kind == RUN_REQUIRE) { // Not through the compiler, which starts slowly
    const Lisp arguments[] = {lisp_symbol(text), LISP_NIL, LISP_T};
    Lisp require = lisp_lookup("require", NULL);
    char *error =
        lisp_is_procedure(require)
            ? lisp_call_protected(require, 3, arguments, value)
            : NULL;
    lisp_drop(&require);
    lisp_drop(&(Lisp){arguments[0]});
    return error;
  }
  if (glemax_monad_image_eval_quiet(lisp_monad_image(), text))
    return NULL;
  const char *error = glemax_monad_image_last_diagnostic(lisp_monad_image());
  return strdup(error ? error : "error in a macro");
}

static void record_run(RunKind kind, const char *text) {
  Expander *outer = here;
  size_t length = strlen(text);
  char *grown = realloc(outer->ran, outer->ran_size + length + 3);
  if (!grown)
    abort();
  outer->ran = grown;
  grown += outer->ran_size;
  *grown = (char)kind;
  memcpy(grown + 1, text, length);
  memcpy(grown + 1 + length, "\1", 2);
  outer->ran_size += length + 2;
}

static char *run_now(RunKind kind, const char *text, Lisp *value) {
  record_run(kind, text);
  Expander *outer = here;
  char *error = run_text(kind, text, value);
  here = outer;
  return error;
}

void elisp_run_again(const char *ran) {
  while (*ran) {
    size_t length = strcspn(ran + 1, "\1");
    char *text = strndup(ran + 1, length);
    Lisp value = NULL;
    free(run_text((RunKind)*ran, text, &value));
    if (value)
      lisp_drop(&value);
    free(text);
    ran += length + 2;
  }
}

void *elisp_allocate(size_t size) {
  size = (size + 15) & ~(size_t)15;
  if (!here->blocks || here->used + size > here->size) {
    size_t length = size > 65536 ? size : 65536;
    Block *block = malloc(sizeof(*block) + length);
    if (!block)
      abort();
    block->next = here->blocks;
    here->blocks = block;
    here->used = 0;
    here->size = length;
  }
  void *memory = here->blocks->bytes + here->used;
  here->used += size;
  return memset(memory, 0, size);
}

static const char *keep(const char *text, size_t length) {
  char *copy = elisp_allocate(length + 1);
  return memcpy(copy, text, length);
}

void elisp_fail(const char *format, ...) {
  va_list arguments;
  va_start(arguments, format);
  char *message = NULL;
  if (vasprintf(&message, format, arguments) < 0)
    message = NULL;
  va_end(arguments);
  if (asprintf(&here->error, "line %d: %s", here->line,
               message ? message : "error") < 0)
    here->error = NULL;
  free(message);
  longjmp(here->failed, 1);
}

/// Nodes

static Node *node(NodeKind kind, const char *text) {
  Node *new = elisp_allocate(sizeof(*new));
  *new = (Node){.kind = kind, .text = text};
  return new;
}

Node *node_symbol(const char *name) {
  return node(NODE_SYMBOL, keep(name, strlen(name)));
}

Node *node_number(long number) { return node_format("%ld", number); }

Node *node_format(const char *format, ...) {
  char text[512];
  va_list arguments;
  va_start(arguments, format);
  int length = vsnprintf(text, sizeof(text), format, arguments);
  va_end(arguments);
  if (length >= (int)sizeof(text))
    elisp_fail("A name is too long");
  char *end;
  strtol(text, &end, 10);
  bool number = !*end && isdigit((unsigned char)text[length - 1]);
  Node *new = node_symbol(text);
  new->kind = number ? NODE_NUMBER : NODE_SYMBOL;
  return new;
}

Node *node_nil(void) { return node(NODE_SYMBOL, "nil"); }

Node *node_list(int count, Node *const *items) {
  if (!count)
    return node_nil();
  Node *list = node(NODE_LIST, NULL);
  list->count = count;
  list->items = elisp_allocate((size_t)count * sizeof(*items));
  memcpy(list->items, items, (size_t)count * sizeof(*items));
  list->line = items[0]->line;
  return list;
}

Node *node_append(Node *list, Node *item) {
  if (list->kind != NODE_LIST)
    return node_list(1, &item);
  Node **items = elisp_allocate((size_t)(list->count + 1) * sizeof(*items));
  memcpy(items, list->items, (size_t)list->count * sizeof(*items));
  items[list->count++] = item;
  list->items = items;
  return list;
}

Node *node_rest(const Node *list, int from) {
  if (list->kind != NODE_LIST || from >= list->count)
    return node_nil();
  return node_list(list->count - from, list->items + from);
}

Node *node_quote(Node *quoted) {
  return node_list(2, (Node *[]){node_symbol("quote"), quoted});
}

Node *node_unique(const char *name) {
  return node_format("%s--%d", name, ++here->unique);
}

bool node_is(const Node *node, const char *symbol) {
  return node->kind == NODE_SYMBOL && strcmp(node->text, symbol) == 0;
}
bool node_is_nil(const Node *node) { return node_is(node, "nil"); }
bool node_is_symbol(const Node *node) {
  return node->kind == NODE_SYMBOL && node->text[0] != ':' &&
         !node_is_nil(node) && !node_is(node, "t");
}
bool node_is_list(const Node *node) {
  return node->kind == NODE_LIST || node_is_nil(node);
}
bool node_is_call(const Node *node, const char *function) {
  return node->kind == NODE_LIST && node_is(node->items[0], function);
}

bool node_mentions(const Node *node, const char *symbol) {
  if (node_is(node, symbol))
    return true;
  for (int i = 0; i < node->count; i++)
    if (node_mentions(node->items[i], symbol))
      return true;
  return node->tail && node_mentions(node->tail, symbol);
}

Node *node_progn(Node *forms) {
  if (forms->kind != NODE_LIST)
    return node_nil();
  if (forms->count == 1)
    return forms->items[0];
  Node *form = node_list(1, (Node *[]){node_symbol("progn")});
  form->count += forms->count;
  form->items = elisp_allocate((size_t)form->count * sizeof(*form->items));
  form->items[0] = node_symbol("progn");
  memcpy(form->items + 1, forms->items,
         (size_t)forms->count * sizeof(*form->items));
  form->line = forms->line;
  return form;
}

static Node *cons(const char *head, Node *arguments) {
  Node *symbol = node_symbol(head);
  Node *form = node_list(1, &symbol);
  for (int i = 0; i < arguments->count; i++)
    node_append(form, arguments->items[i]);
  return form;
}

/// Reading

typedef struct Source {
  const char *at;
  int line;
  const char *start; // Of printed data, or NULL
} Source;

static void skip_blank(Source *source) {
  for (;; source->at++) {
    if (*source->at == ';')
      source->at += strcspn(source->at, "\n");
    if (*source->at == '\n')
      source->line++;
    else if (!*source->at || !isspace((unsigned char)*source->at))
      return;
  }
}

static size_t put_character(char *to, long character) {
  if (character && character < 0x80) // 0 takes two bytes: see `hide_zeros'
    return (*to = (char)character), 1;
  int more = character < 0x800 ? 1 : character < 0x10000 ? 2 : 3;
  static const unsigned char first[] = {0, 0xc0, 0xe0, 0xf0};
  *to++ = (char)(first[more] | (character >> (6 * more)));
  for (int i = more; i-- > 0;)
    *to++ = (char)(0x80 | ((character >> (6 * i)) & 0x3f));
  return (size_t)more + 1;
}

/* The character after a backslash in a string. */
static size_t read_escape(Source *source, char *to) {
  const char *at = source->at;
  if (*at == '\n') {
    source->line++;
    source->at++;
    return 0;
  }
  if (*at == ' ') {
    source->at++;
    return 0;
  }
  if (*at == 's') {
    source->at++;
    return (*to = ' '), 1;
  }
  long character;
  const char *after =
      read_elisp_character(at - 1, at + strlen(at), &character);
  if (!after)
    elisp_fail("Invalid escape in a string");
  source->at = after;
  size_t length = 0;
  if (character & (1L << 27)) { /* Meta is a prefix */
    to[length++] = '\033';
    character &= ~(1L << 27);
  }
  return length + put_character(to + length, character & 0x1fffff);
}

static Node *read_string(Source *source) {
  size_t length = 0;
  int line = source->line;
  char *text = elisp_allocate(strlen(source->at) < 512
                                  ? strlen(source->at) * 2 + 8
                                  : 1024);
  size_t size = strlen(source->at) < 512 ? strlen(source->at) * 2 + 8 : 1024;
  for (source->at++; *source->at != '"';) {
    if (!*source->at)
      elisp_fail("End of file during parsing");
    if (length + 16 > size) {
      char *larger = elisp_allocate(size * 2);
      memcpy(larger, text, length);
      text = larger;
      size *= 2;
    }
    if (*source->at == '\\') {
      source->at++;
      length += read_escape(source, text + length);
    } else {
      source->line += *source->at == '\n';
      text[length++] = *source->at++;
    }
  }
  source->at++;
  text[length] = '\0';
  Node *string = node(NODE_STRING, text);
  string->line = line;
  return string;
}

static Node *read_node(Source *source);

static Node *read_sequence(Source *source, char closer) {
  Node *list = node(NODE_LIST, NULL);
  int capacity = 0;
  list->line = source->line;
  source->at++;
  for (;;) {
    skip_blank(source);
    if (!*source->at)
      elisp_fail("End of file during parsing");
    if (*source->at == closer)
      break;
    if (*source->at == ')' || *source->at == ']')
      elisp_fail("Mismatched %c", *source->at);
    if (closer == ')' && list->count && *source->at == '.' &&
        strchr(" \t\n\r(\"',`[;", source->at[1])) {
      source->at++;
      Node *tail = read_node(source);
      if (tail->kind == NODE_LIST) { /* (a . (b c)) */
        for (int i = 0; i < tail->count; i++)
          node_append(list, tail->items[i]);
        list->tail = tail->tail;
        capacity = list->count;
      } else if (!node_is_nil(tail)) {
        list->tail = tail;
      }
      continue;
    }
    Node *item = read_node(source);
    if (list->count == capacity) {
      capacity = capacity ? capacity * 2 : 4;
      Node **items = elisp_allocate((size_t)capacity * sizeof(*items));
      if (list->count)
        memcpy(items, list->items, (size_t)list->count * sizeof(*items));
      list->items = items;
    }
    list->items[list->count++] = item;
  }
  source->at++;
  if (closer == ']')
    list->kind = NODE_VECTOR;
  return list->count || closer == ']' ? list : node_nil();
}

static Node *read_prefixed(Source *source, size_t length, const char *head) {
  int line = source->line;
  source->at += length;
  Node *item = read_node(source);
  Node *list = node_list(2, (Node *[]){node_symbol(head), item});
  list->line = line;
  return list;
}

static Node *read_atom(Source *source) {
  char text[1024];
  size_t length = 0;
  bool escaped = false;
  for (const char **at = &source->at;
       **at && !strchr(" \t\n\r\f()[]\"';`,", **at); (*at)++) {
    if (**at == '\\' && (*at)[1]) {
      escaped = true;
      (*at)++;
    }
    if (length + 1 == sizeof(text))
      elisp_fail("A name is too long");
    text[length++] = **at;
  }
  text[length] = '\0';
  if (!length)
    elisp_fail("Invalid read syntax: %c", *source->at);
  bool digits = strpbrk(text, "0123456789") != NULL &&
                strspn(text, "+-.0123456789eE") == length && !escaped &&
                !strchr("eE", text[0]);
  if (digits) {
    char *end;
    long integer = strtol(text, &end, 10);
    if (!*end || strcmp(end, ".") == 0)
      return node_number(integer);
    double real = strtod(text, &end);
    if (!*end) {
      Node *number = node_format("%.17g", real);
      number->kind = NODE_NUMBER;
      if (!strpbrk(number->text, ".eE"))
        number->text = keep(text, length);
      return number;
    }
  }
  return node(NODE_SYMBOL, keep(text, length));
}

static Node *read_hash(Source *source) {
  const char *at = source->at + 1;
  char *end;
  switch (*at) {
  case '\'':
    return read_prefixed(source, 2, "function");
  case 'x':
  case 'o':
  case 'b': {
    long number = strtol(at + 1, &end, *at == 'x' ? 16 : *at == 'o' ? 8 : 2);
    source->at = end;
    return node_number(number);
  }
  case ':':
  case '_':
    source->at = at + 1;
    return read_atom(source);
  case '$':
    source->at = at + 1;
    return node_nil();
  case '(': /* A string with properties: the string */
    source->at = at;
    return read_sequence(source, ')')->items[0];
  case '&': { /* A vector of truth values: #&LENGTH"BITS" */
    long length = strtol(at + 1, &end, 10);
    source->at = end;
    if (*end != '"')
      break;
    const char *bits = read_string(source)->text;
    Node *vector = node(NODE_VECTOR, NULL);
    for (long i = 0; i < length; i++)
      node_append(vector, node_symbol(bits[i / 8] >> i % 8 & 1 ? "t" : "nil"));
    return vector;
  }
  case '!':
    source->at += strcspn(source->at, "\n");
    return read_node(source);
  }
  elisp_fail("Invalid read syntax: #%c", *at);
}

/* Printed lists have (` DATA) for `DATA: is AT the name in one? */
static bool written_head(const Source *source, const char *at, size_t length) {
  return source->start && at > source->start && at[-1] == '(' &&
         at[length] == ' ';
}

static Node *read_node(Source *source) {
  skip_blank(source);
  const char *at = source->at;
  int line = here->line = source->line;
  Node *result;
  switch (*at) {
  case '\0':
    elisp_fail("End of file during parsing");
  case '(':
    return read_sequence(source, ')');
  case '[':
    return read_sequence(source, ']');
  case ')':
  case ']':
    elisp_fail("Unmatched %c", *at);
  case '"':
    return read_string(source);
  case '\'':
    return read_prefixed(source, 1, "quote");
  case '`':
  case ',': {
    size_t length = *at == ',' && at[1] == '@' ? 2 : 1;
    const char *name = *at == '`' ? "`" : length == 2 ? ",@" : ",";
    if (!written_head(source, at, length))
      return read_prefixed(source, length, name);
    source->at += length;
    result = node_symbol(name);
    break;
  }
  case '#':
    result = read_hash(source);
    break;
  case '?': {
    long character;
    const char *after =
        read_elisp_character(at + 1, at + strlen(at), &character);
    if (after) {
      source->at = after;
      result = node_number(character);
      break;
    }
  } /* Fall through */
  default:
    result = read_atom(source);
  }
  result->line = line;
  return result;
}

/// Templates

static Node *fill(Node *form, Node *const *nodes, int unique) {
  if (form->kind == NODE_SYMBOL) {
    size_t length = strlen(form->text);
    if (form->text[0] == '$')
      return nodes[atoi(form->text + 1) - 1];
    if (length > 1 && form->text[length - 1] == '#')
      return node_format("%.*s--%d", (int)length - 1, form->text, unique);
  }
  if (form->kind != NODE_LIST && form->kind != NODE_VECTOR)
    return form;
  Node *result = node(NODE_LIST, NULL);
  for (int i = 0; i < form->count; i++) {
    Node *item = form->items[i];
    if (item->kind == NODE_SYMBOL && strncmp(item->text, "$@", 2) == 0) {
      Node *spliced = nodes[atoi(item->text + 2) - 1];
      for (int j = 0; j < spliced->count; j++)
        result = node_append(result->count ? result : node_nil(),
                             spliced->items[j]);
    } else {
      result = node_append(result->count ? result : node_nil(),
                           fill(item, nodes, unique));
    }
  }
  return result->count ? result : node_nil();
}

Node *node_template(const char *text, Node *const *nodes) {
  char plain[4096];
  if (strlen(text) >= sizeof(plain))
    elisp_fail("A template is too long");
  /* The reader takes `$@1' for `$' and `,@'-like syntax only after a comma. */
  strcpy(plain, text);
  Source source = {plain, 0, plain};
  int line = here->line;
  Node *form = read_node(&source);
  here->line = line;
  return fill(form, nodes, ++here->unique);
}

/// What names mean

static Name *find_name(const char *text, bool add) {
  unsigned hash = 0;
  for (const char *at = text; *at; at++)
    hash = hash * 31 + (unsigned char)*at;
  Name **bucket = &here->names[hash % 256];
  for (Name *name = *bucket; name; name = name->next)
    if (strcmp(name->text, text) == 0)
      return name;
  if (!add)
    return NULL;
  Name *name = elisp_allocate(sizeof(*name));
  *name = (Name){.text = keep(text, strlen(text)), .next = *bucket};
  return *bucket = name;
}

void elisp_note_function(const char *text, int minimum, int maximum,
                         int named) {
  Name *name = find_name(text, true);
  name->function = true;
  name->function_done = here->final;
  name->minimum = minimum;
  name->maximum = maximum;
  name->named = named;
}
void elisp_note_variable(const char *text) {
  Name *name = find_name(text, true);
  name->variable = true;
  name->variable_done = here->final;
}

static bool bound_variable(const char *name) {
  bool found = false;
  Lisp value = lisp_lookup(name, &found);
  bool variable = found && !lisp_is_procedure(value);
  lisp_drop(&value);
  return variable;
}

static bool ends_with(const char *text, const char *end) {
  size_t length = strlen(text), end_length = strlen(end);
  return length > end_length &&
         strcmp(text + length - end_length, end) == 0;
}

/* The global variable that is called NAME in the source, or NULL if there is
 * none: functions and variables share their names here, so where Emacs has
 * both, the variable is NAME--variable. */
static const char *global_variable(const char *text) {
  Name *name = find_name(text, false);
  char other[512];
  snprintf(other, sizeof(other), "%s--variable", text);
  if (name && name->variable) {
    bool function = name->function ||
                    (!bound_variable(text) && interpret_function(text));
    return function ? keep(other, strlen(other)) : text;
  }
  if (name && name->function)
    return NULL;
  if (bound_variable(text))
    return text;
  return bound_variable(other) ? keep(other, strlen(other)) : NULL;
}

/* The compiler cannot refer to what the file defines only later: such a thing
 * is looked up when it is needed. */
static bool variable_there(const char *text) {
  const Name *name = find_name(text, false);
  return !name || !name->variable || name->variable_done ||
         bound_variable(global_variable(text));
}

/* Is NAME a minor mode, whose variable is not one here? */
static bool names_mode(const char *text) {
  const Name *name = find_name(text, false);
  if (name && name->mode)
    return true;
  return ends_with(text, "-mode") && !global_variable(text) &&
         interpret_function(text);
}

/* `let' binds NAME dynamically. */
static bool is_special(const char *text) {
  const Name *name = find_name(text, false);
  return (name && name->variable) ||
         (strchr(text, '-') && global_variable(text));
}

static const Scope *find_scope(const Scope *scope, const char *name,
                               bool function) {
  for (; scope; scope = scope->outer)
    if (scope->function == function && strcmp(scope->name, name) == 0)
      return scope;
  return NULL;
}

/* Add the local variable NAME to SCOPE.  It gets another name if a function
 * has this one, since both would be the same here. */
static const Scope *bind(Node **name, const Scope *scope) {
  if (!node_is_symbol(*name))
    elisp_fail("Not a variable: %s", (*name)->text ? (*name)->text : "(...)");
  const char *text = (*name)->text;
  const Name *known = find_name(text, false);
  bool taken = (known && (known->function || known->called ||
                          known->variable)) ||
               strcmp(text, "f") == 0 || strcmp(text, "else") == 0 ||
               text[0] == '.' || (text[0] >= '0' && text[0] <= '9') ||
               strpbrk(text, "{}|\\`,#") ||
               !interpret_name_free(text);
  Scope *new = elisp_allocate(sizeof(*new));
  *new = (Scope){.name = text, .as = text, .outer = scope};
  if (taken) {
    char other[512];
    /* What starts with a digit would be read as a number. */
    int length = snprintf(other, sizeof(other), "%s%s",
                          text[0] >= '0' && text[0] <= '9' ? "n" : "", text);
    for (int i = 0; i < length; i++)
      if (strchr("{}|\\`,#.", other[i])) // `.a' of `let-alist' too
        other[i] = '-';
    snprintf(other + length, sizeof(other) - (size_t)length, "_");
    new->as = keep(other, strlen(other));
  }
  Node *renamed = node_symbol(new->as);
  renamed->line = (*name)->line;
  *name = renamed;
  return new;
}

/// Expansion

static Node *expand(Node *form, const Scope *scope);

static Node *expand_from(Node *form, int from, const Scope *scope) {
  Node *result = node_list(form->count, form->items);
  result->line = form->line;
  for (int i = from; i < form->count; i++)
    result->items[i] = expand(form->items[i], scope);
  return result;
}

/* The forms of FORM after the first FROM, expanded, as a list with at least
 * one element. */
static Node *expand_body(Node *form, int from, const Scope *scope) {
  Node *body = node_rest(form, from);
  if (body->kind != NODE_LIST)
    return node_list(1, (Node *[]){node_nil()});
  return expand_from(body, 0, scope);
}

static Node *expand_quoted(Node *data) {
  /* Data that the readers know is written as it is. */
  bool special = data->kind == NODE_VECTOR;
  if (data->kind == NODE_SYMBOL &&
      (strpbrk(data->text, "{}|\\`,#\";'()[] ") ||
       strcmp(data->text, "...") == 0 || strcmp(data->text, ":") == 0 ||
       strstr(data->text, "->") || isdigit((unsigned char)*data->text) ||
       /* The compiler takes -name for minus and a name, at times, and &name
        * for an operator. */
       ((data->text[0] == '-' || strchr(data->text, '&')) && data->text[1] &&
        strcmp(data->text, "&rest") != 0 &&
        strcmp(data->text, "&optional") != 0)))
    return TEMPLATE("(intern $1)", node(NODE_STRING, data->text));
  if (data->kind == NODE_SYMBOL && !*data->text)
    return TEMPLATE("(intern \"\")", NULL);
  if (data->kind != NODE_LIST && !special)
    return data->kind == NODE_SYMBOL && data->text[0] != ':' &&
                   !node_is(data, "t") && !node_is_nil(data)
               ? node_quote(data)
               : data;
  Node *items = node_nil();
  bool plain = !special;
  for (int i = 0; i < data->count; i++) {
    Node *item = expand_quoted(data->items[i]);
    if (item->kind == NODE_LIST && !node_is(item->items[0], "quote"))
      plain = false;
    items = node_append(items, item);
  }
  if (data->tail) {
    Node *tail = expand_quoted(data->tail);
    if (tail->kind == NODE_LIST && !node_is(tail->items[0], "quote"))
      plain = false;
    items = node_append(items, tail);
  }
  if (plain)
    return node_quote(data);
  return cons(special ? "vector" : data->tail ? "cons*" : "list", items);
}

static Node *backquote(Node *data, int depth) {
  if (node_is_call(data, ",")) {
    if (depth == 1)
      return data->items[1];
    return TEMPLATE("(list '\\, $1)", backquote(data->items[1], depth - 1));
  }
  if (node_is_call(data, "`"))
    return TEMPLATE("(list '\\` $1)", backquote(data->items[1], depth + 1));
  if (data->kind != NODE_LIST && data->kind != NODE_VECTOR)
    return node_quote(data);
  if (!node_mentions(data, ",") && !node_mentions(data, ",@"))
    return node_quote(data);
  /* (append (list A B) SPLICED (list C) TAIL) */
  Node *parts = node_nil(), *run = node_nil();
  for (int i = 0; i < data->count; i++) {
    if (i && node_is(data->items[i], ",") && i + 2 == data->count &&
        !data->tail) { /* (a . ,b), which reads as (a , b) */
      if (run->count)
        parts = node_append(parts, cons("list", run));
      parts = node_append(parts, data->items[i + 1]);
      run = node_nil();
      break;
    }
    if (node_is_call(data->items[i], ",@") && depth == 1) {
      if (run->count)
        parts = node_append(parts, cons("list", run));
      parts = node_append(parts, data->items[i]->items[1]);
      run = node_nil();
    } else {
      run = node_append(run, backquote(data->items[i], depth));
    }
  }
  if (run->count)
    parts = node_append(parts, cons("list", run));
  if (data->tail)
    parts = node_append(parts, backquote(data->tail, depth));
  Node *list = parts->count == 1 && !node_is_nil(parts)
                   ? parts->items[0]
                   : cons("append", parts);
  return data->kind == NODE_VECTOR ? TEMPLATE("(vconcat $1)", list) : list;
}

static Node *expand_symbol(Node *symbol, const Scope *scope) {
  const char *name = symbol->text;
  if (name[0] == ':' || node_is(symbol, "nil") || node_is(symbol, "t"))
    return symbol;
  if (isdigit((unsigned char)*name) || name[0] == '-') {
    char *end;
    double number = strtod(name, &end);
    if (strcmp(end, "e+INF") == 0)
      return TEMPLATE("(elisp--infinity $1)",
                      node_symbol(number < 0 ? "-1" : "1"));
    if (strcmp(end, "e+NaN") == 0)
      return TEMPLATE("(elisp--infinity $1)", node_symbol("0"));
  }
  const Scope *local = find_scope(scope, name, false);
  const char *global = local ? local->as : global_variable(name);
  if (global && !local && !variable_there(name))
    return TEMPLATE("(symbol-value $1)", expand_quoted(node_symbol(global)));
  if (global) {
    Node *result = node_symbol(global);
    result->line = symbol->line;
    return result;
  }
  Node *quoted = expand_quoted(symbol);
  return names_mode(name) ? TEMPLATE("(minor-mode--value $1)", quoted)
                          : TEMPLATE("(symbol-value $1)", quoted);
}

/* (PARAMETER...), whose variables are added to *SCOPE. */
static Node *expand_parameters(Node *parameters, const Scope **scope) {
  if (!node_is_list(parameters) || parameters->tail)
    elisp_fail("Invalid parameters");
  Node *result = node_list(parameters->count, parameters->items);
  for (int i = 0; i < result->count; i++)
    if (result->items[i]->kind != NODE_SYMBOL)
      elisp_fail("Invalid parameters");
    else {
      /* All in one line: the reader sees another one as the end. */
      result->items[i] = node_symbol(result->items[i]->text);
      if (result->items[i]->text[0] != '&')
        *scope = bind(&result->items[i], *scope);
    }
  return result;
}

static void count_parameters(const Node *parameters, int *minimum,
                             int *maximum, int *named) {
  bool optional = false;
  *minimum = *maximum = *named = 0;
  for (int i = 0; i < parameters->count; i++) {
    if (node_is(parameters->items[i], "&optional")) {
      optional = true;
    } else if (node_is(parameters->items[i], "&rest")) {
      *maximum = -1;
      return;
    } else {
      *minimum += !optional;
      ++*maximum;
      ++*named;
    }
  }
}

static Node *expand_interactive(Node *form, const Scope *scope) {
  Node *head = node_symbol("interactive");
  Node *result = node_list(1, &head);
  if (form->count > 1 && !node_is_nil(form->items[1]))
    node_append(result, expand(form->items[1], scope));
  result->line = form->line;
  return result;
}

/* (defun NAME PARAMETERS [DOC] [DECLARE] [INTERACTIVE] BODY...) */
/* The compiler has a use of its own for `&' in the name of a definition. */
static bool nameable(const Node *name) {
  return name->kind != NODE_SYMBOL || !strchr(name->text, '&');
}

static Node *expand_defun(Node *form, const Scope *scope) {
  if (form->count < 3 || !node_is_symbol(form->items[1]))
    elisp_fail("Invalid function definition");
  if (!nameable(form->items[1])) {
    Node *lambda = cons("lambda", node_rest(form, 2));
    Node *result = expand(TEMPLATE("(defalias '$1 $2)", form->items[1], lambda),
                          scope);
    result->line = form->line;
    return result;
  }
  const char *name = form->items[1]->text;
  int minimum, maximum, named;
  count_parameters(form->items[2], &minimum, &maximum, &named);
  elisp_note_function(name, minimum, maximum, named);
  Node *result = node_list(3, form->items);
  result->line = form->line;
  result->items[0] = node_symbol("defun");
  result->items[2] = expand_parameters(form->items[2], &scope);
  int at = 3;
  bool body = false;
  if (at + 1 < form->count && form->items[at]->kind == NODE_STRING)
    node_append(result, form->items[at++]);
  for (; at < form->count; at++) {
    Node *item = form->items[at];
    if (node_is_call(item, "declare"))
      continue;
    if (!body && node_is_call(item, "interactive")) {
      node_append(result, expand_interactive(item, scope));
      continue;
    }
    node_append(result, expand(item, scope));
    body = true;
  }
  return body ? result : node_append(result, node_nil());
}

static Node *expand_lambda(Node *form, const Scope *scope) {
  if (form->count < 2)
    elisp_fail("Invalid function");
  Node *result = node_list(2, form->items);
  result->line = form->line;
  result->items[1] = expand_parameters(form->items[1], &scope);
  Node *spec = NULL;
  int at = 2;
  if (at + 1 < form->count && form->items[at]->kind == NODE_STRING)
    at++;
  for (; at < form->count; at++)
    if (node_is_call(form->items[at], "interactive"))
      spec = form->items[at];
    else if (!node_is_call(form->items[at], "declare"))
      node_append(result, expand(form->items[at], scope));
  if (result->count == 2)
    node_append(result, node_nil());
  if (!spec)
    return result;
  Node *value = spec->count > 1 ? spec->items[1] : node_nil();
  if (value->kind != NODE_STRING)
    value = node_is_nil(value)
                ? node(NODE_STRING, "")
                : TEMPLATE("(lambda () $1)", expand(value, scope));
  return TEMPLATE("(elisp--command $1 $2)", result, value);
}

/* (let ((VARIABLE VALUE)...) BODY...): lexical variables, and those that Emacs
 * binds dynamically with a function that restores them. */
static Node *expand_let(Node *form, const Scope *scope) {
  if (form->count < 2 || !node_is_list(form->items[1]))
    elisp_fail("Invalid `let'");
  Node *bindings = form->items[1];
  bool sequential = node_is(form->items[0], "let*");
  const Scope *inner = scope;
  Node *lexical = node_nil(), *names = node_nil(), *values = node_nil();
  for (int i = 0; i < bindings->count; i++) {
    Node *binding = bindings->items[i];
    Node *name = binding->kind == NODE_LIST ? binding->items[0] : binding;
    Node *value = binding->kind == NODE_LIST && binding->count > 1
                      ? binding->items[1]
                      : node_nil();
    value = expand(value, sequential ? inner : scope);
    if (node_is_symbol(name) && !find_scope(inner, name->text, false) &&
        is_special(name->text)) {
      Node *variable = node_symbol(global_variable(name->text)
                                       ? global_variable(name->text)
                                       : name->text);
      if (sequential) { /* The rest is in its scope */
        Node *rest = node_list(2, (Node *[]){node_symbol("let*"),
                                             node_rest(bindings, i + 1)});
        for (int j = 2; j < form->count; j++)
          node_append(rest, form->items[j]);
        Node *call = TEMPLATE("(dynamic-let-call '($1) (list $2) "
                              "(lambda () $3))",
                              variable, value, expand(rest, inner));
        call->line = form->line;
        return lexical->count ? TEMPLATE("(let* $1 $2)", lexical, call) : call;
      }
      names = node_append(names, variable);
      values = node_append(values, value);
      continue;
    }
    Node *renamed = name;
    inner = bind(&renamed, inner);
    lexical = node_append(lexical, node_list(2, (Node *[]){renamed, value}));
  }
  Node *body = expand_body(form, 2, inner);
  if (names->count) {
    /* The values may not see the lexical variables beside them. */
    if (!lexical->count) {
      Node *call =
          TEMPLATE("(dynamic-let-call '$1 (list $@2) (lambda () $@3))", names,
                   values, body);
      call->line = form->line;
      return call;
    }
    Node *all = node_unique("values");
    lexical = node_append(
        lexical, TEMPLATE("($1 (list $@2))", all, values));
    body = TEMPLATE("((dynamic-let-call '$1 $2 (lambda () $@3)))", names, all,
                    body);
  }
  if (!lexical->count)
    return node_progn(body);
  Node *head = node_symbol(form->items[0]->text);
  Node *result = node_list(2, (Node *[]){head, lexical});
  for (int i = 0; i < body->count; i++)
    node_append(result, body->items[i]);
  result->line = form->line;
  return result;
}

static Node *expand_letrec(Node *form, const Scope *scope) {
  /* All of them nil first */
  Node *names = node_nil(), *body = node_nil();
  for (int i = 0; i < form->items[1]->count; i++) {
    Node *binding = form->items[1]->items[i];
    names = node_append(names, binding->items[0]);
    body = node_append(body, TEMPLATE("(setq $1 $2)", binding->items[0],
                                      binding->items[1]));
  }
  return expand(TEMPLATE("(let $1 $@2 $@3)", names, body, node_rest(form, 2)),
                scope);
}

static Node *expand_setq(Node *form, const Scope *scope) {
  Node *result = node_nil();
  if (form->count % 2 == 0)
    elisp_fail("Wrong number of arguments: setq");
  for (int i = 1; i < form->count; i += 2) {
    Node *name = form->items[i];
    if (!node_is_symbol(name))
      elisp_fail("Not a variable in `setq'");
    Node *value = expand(form->items[i + 1], scope);
    const Scope *local = find_scope(scope, name->text, false);
    const char *variable = local ? local->as : global_variable(name->text);
    bool there = local || (variable && variable_there(name->text));
    if (variable && !there)
      name = node_symbol(variable);
    Node *set =
        there ? TEMPLATE("(setq $1 $2)", node_symbol(variable), value)
                 : TEMPLATE("(set $1 $2)", expand_quoted(name), value);
    set->line = name->line;
    result = node_append(result, set);
  }
  return node_progn(result);
}

/* The name of a variable for functions such as `boundp'. */
static Node *expand_variable_name(Node *form, const Scope *scope) {
  Node *result = expand_from(form, 1, scope);
  if (form->count > 1 && node_is_call(form->items[1], "quote") &&
      node_is_symbol(form->items[1]->items[1])) {
    const char *name = form->items[1]->items[1]->text;
    const char *variable = global_variable(name);
    if (variable)
      result->items[1] = expand_quoted(node_symbol(variable));
    else if (names_mode(name) && node_is(form->items[0], "boundp"))
      return node_symbol("t");
    else if (names_mode(name) && node_is(form->items[0], "symbol-value"))
      return TEMPLATE("(minor-mode--value '$1)", node_symbol(name));
  }
  return result;
}

static Node *expand_cond(Node *form, const Scope *scope) {
  Node *result = node_list(1, form->items);
  result->line = form->line;
  for (int i = 1; i < form->count; i++) {
    Node *clause = form->items[i];
    if (clause->kind != NODE_LIST)
      elisp_fail("Invalid clause in `cond'");
    if (clause->count == 1) { /* The value of the test */
      Node *rest = node_list(1, form->items);
      for (int j = i + 1; j < form->count; j++)
        node_append(rest, form->items[j]);
      Node *value = clause->items[0];
      if (rest->count > 1)
        value = TEMPLATE("(or $1 $2)", value, rest);
      node_append(result, node_list(2, (Node *[]){node_symbol("t"),
                                                  expand(value, scope)}));
      return result;
    }
    node_append(result, expand_from(clause, 0, scope));
  }
  return result->count == 1 ? node_nil() : result;
}

static Node *expand_if(Node *form, const Scope *scope) {
  if (form->count < 3)
    elisp_fail("Wrong number of arguments: if");
  Node *result = node_list(4, (Node *[]){
      form->items[0], expand(form->items[1], scope),
      expand(form->items[2], scope),
      expand(node_progn(node_rest(form, 3)), scope)});
  result->line = form->line;
  return result;
}

static Node *expand_logic(Node *form, const Scope *scope) {
  if (form->count == 1)
    return node_symbol(node_is(form->items[0], "and") ? "t" : "nil");
  return form->count == 2 ? expand(form->items[1], scope)
                          : expand_from(form, 1, scope);
}

/* Forms such as `while' and `save-excursion'. */
static Node *expand_sequence(Node *form, const Scope *scope) {
  if (node_is(form->items[0], "progn"))
    return form->count < 3 ? expand(node_progn(node_rest(form, 1)), scope)
                           : expand_from(form, 1, scope);
  Node *result = expand_from(form, 1, scope);
  if (form->count == 1 ||
      (form->count == 2 && (node_is(form->items[0], "when") ||
                            node_is(form->items[0], "unless") ||
                            node_is(form->items[0], "while") ||
                            node_is(form->items[0], "catch") ||
                            node_is(form->items[0], "with-current-buffer"))))
    node_append(result, node_nil());
  return result;
}

static Node *expand_unwind(Node *form, const Scope *scope) {
  Node *result = node_list(1, form->items);
  node_append(result, expand(form->items[1], scope));
  Node *cleanup = expand_body(form, 2, scope);
  for (int i = 0; i < cleanup->count; i++)
    node_append(result, cleanup->items[i]);
  result->line = form->line;
  return result;
}

static Node *expand_loop(Node *form, const Scope *scope) {
  if (form->count < 2 || form->items[1]->kind != NODE_LIST ||
      form->items[1]->count < 2)
    elisp_fail("Invalid loop");
  Node *spec = node_list(form->items[1]->count, form->items[1]->items);
  spec->items[1] = expand(spec->items[1], scope);
  const Scope *inner = bind(&spec->items[0], scope);
  if (spec->count > 2)
    spec->items[2] = expand(spec->items[2], inner);
  Node *result = node_list(2, (Node *[]){form->items[0], spec});
  Node *body = expand_body(form, 2, inner);
  for (int i = 0; i < body->count; i++)
    node_append(result, body->items[i]);
  result->line = form->line;
  return result;
}

static Node *expand_condition_case(Node *form, const Scope *scope) {
  if (form->count < 3)
    elisp_fail("Invalid `condition-case'");
  Node *result = node_list(3, form->items);
  result->items[2] = expand(form->items[2], scope);
  if (!node_is_nil(form->items[1]))
    scope = bind(&result->items[1], scope);
  for (int i = 3; i < form->count; i++) {
    Node *clause = form->items[i];
    if (clause->kind != NODE_LIST)
      continue;
    Node *new = node_list(1, clause->items);
    Node *body = expand_body(clause, 1, scope);
    for (int j = 0; j < body->count; j++)
      node_append(new, body->items[j]);
    node_append(result, new);
  }
  result->line = form->line;
  return result;
}

/* (cl-flet ((NAME PARAMETERS BODY...) | (NAME FUNCTION)...) BODY...) */
static Node *expand_flet(Node *form, const Scope *scope) {
  bool recursive = node_is(form->items[0], "cl-labels") ||
                   node_is(form->items[0], "named-let");
  Node *names = node_nil(), *set = node_nil();
  const Scope *inner = scope;
  for (int i = 0; i < form->items[1]->count; i++) {
    Node *variable = node_unique(form->items[1]->items[i]->items[0]->text);
    Scope *new = elisp_allocate(sizeof(*new));
    *new = (Scope){.name = form->items[1]->items[i]->items[0]->text,
                   .as = variable->text,
                   .function = true,
                   .outer = inner};
    inner = new;
    names = node_append(names, variable);
  }
  for (int i = 0; i < form->items[1]->count; i++) {
    Node *binding = form->items[1]->items[i];
    Node *function = binding->count == 2 && !node_is_list(binding->items[1])
                         ? binding->items[1]
                         : NULL;
    if (binding->count == 2 && binding->items[1]->kind == NODE_LIST &&
        (node_is_call(binding->items[1], "lambda") ||
         node_is_call(binding->items[1], "function") ||
         node_is_call(binding->items[1], "quote")))
      function = binding->items[1];
    if (!function)
      function = cons("cl-function",
                      node_list(1, (Node *[]){cons("lambda",
                                                   node_rest(binding, 1))}));
    function = expand(function, recursive ? inner : scope);
    set = node_append(set, recursive ? TEMPLATE("(setq $1 $2)",
                                                names->items[i], function)
                                     : TEMPLATE("($1 $2)", names->items[i],
                                                function));
  }
  Node *body = expand_body(form, 2, inner);
  return recursive ? TEMPLATE("(let $1 $@2 $@3)", names, set, body)
                   : TEMPLATE("(let $1 $@2)", set, body);
}

/* (dlet BINDINGS BODY...): all of them dynamic. */
static Node *expand_dlet(Node *form, const Scope *scope) {
  Node *names = node_nil(), *values = node_nil();
  for (int i = 0; i < form->items[1]->count; i++) {
    Node *binding = form->items[1]->items[i];
    Node *name = binding->kind == NODE_LIST ? binding->items[0] : binding;
    /* A function may have the name, and the variable another one. */
    const char *variable = global_variable(name->text);
    names = node_append(names, variable ? node_symbol(variable) : name);
    values = node_append(values,
                         binding->count > 1 ? expand(binding->items[1], scope)
                                            : node_nil());
  }
  return TEMPLATE("(dynamic-let-call '$1 (list $@2) (lambda () $@3))", names,
                  values, expand_body(form, 2, scope));
}

/* Does this file define NAME as a minor mode?  That has its variable. */
static bool minor_mode_here(const char *name) {
  if (!ends_with(name, "-mode"))
    return false;
  char start[512];
  int length = snprintf(start, sizeof(start), "(define-minor-mode %s", name);
  const char *at = here->source;
  while ((at = strstr(at, start)) && !strchr(" \t\n)", at[length]))
    at += length;
  return at != NULL;
}

/* (defvar NAME [VALUE [DOC]]), and `defconst' and `defcustom'. */
static Node *expand_defvar(Node *form, const Scope *scope) {
  if (form->count < 2 || !node_is_symbol(form->items[1]))
    elisp_fail("Invalid variable definition");
  const char *name = form->items[1]->text;
  if (minor_mode_here(name)) {
    find_name(name, true)->mode = true;
    return node_nil();
  }
  if (form->count == 2) { /* It says only that there is one. */
    find_name(name, true)->variable = true;
    return node_nil();
  }
  elisp_note_variable(name);
  Name *known = find_name(name, false);
  Node *variable = node_symbol(global_variable(name));
  /* A variable that has a value keeps it, except with `defconst'.  While the
   * image is made, that is only one that this file has given a value. */
  bool again = known->defined && known->defined_at != form->line;
  if (!known->defined)
    known->defined_at = form->line;
  known->defined = true;
  if (!node_is(form->items[0], "defconst") &&
      (again || (!lisp_core_recording_image() &&
                 interpret_variable_bound(variable->text)))) {
    if (form->count <= 3 || form->items[3]->kind != NODE_STRING)
      return node_nil();
    return TEMPLATE("(put '$1 'documentation $2)", variable, form->items[3]);
  }
  Node *value = expand(form->items[2], scope);
  /* A lambda by itself would define a function, which `setq' cannot change. */
  if (node_is_call(value, "lambda"))
    value = TEMPLATE("(elisp--value $1)", value);
  Node *head = node_symbol(node_is(form->items[0], "defconst") ? "defconst"
                                                               : "defvar");
  Node *result = node_list(3, (Node *[]){head, variable, value});
  if (form->count > 3 && form->items[3]->kind == NODE_STRING)
    node_append(result, form->items[3]);
  result->line = form->line;
  if (!node_is(form->items[0], "defcustom"))
    return result;
  Node *setter = NULL;
  bool sets = true;
  for (int i = 4; i + 1 < form->count; i += 2) {
    if (node_is(form->items[i], ":set"))
      setter = expand(form->items[i + 1], scope);
    else if (node_is(form->items[i], ":initialize"))
      sets = false; /* All those but the usual one only assign the value */
  }
  if (setter) {
    result = TEMPLATE("(progn $1 (elisp--custom '$2 $3 $4 $2))", result,
                      variable, setter, node_symbol(sets ? "t" : "nil"));
    result->line = form->line;
  }
  return result;
}

static const char *own_function(const char *name);
static const char *macro_function(const char *name);
static void evaluate_now(Node *form);

static Node *expand_function(Node *form, const Scope *scope) {
  Node *function = form->items[1];
  if (function->kind != NODE_SYMBOL)
    return expand(function, scope);
  const Scope *local = find_scope(scope, function->text, true);
  return local ? node_symbol(local->as)
               : expand_quoted(node_symbol(own_function(function->text)));
}

/* A top-level `defalias' is a function, so that code can be compiled that
 * calls it. */
static Node *expand_defalias(Node *form, const Scope *scope) {
  Node *name = form->count > 2 ? form->items[1] : node_nil();
  Node *function = form->count > 2 ? form->items[2] : node_nil();
  if (scope || !node_is_call(name, "quote") || !nameable(name->items[1]) ||
      !(node_is_call(function, "quote") ||
        node_is_call(function, "function")))
    return expand_from(form, 1, scope);
  name = name->items[1];
  function = function->items[1];
  if (node_is_call(function, "lambda"))
    return expand(cons("defun", node_append(node_list(1, &name),
                                            function->items[1])),
                  scope);
  const char *macro = function->kind == NODE_SYMBOL
                          ? macro_function(function->text)
                          : NULL;
  if (macro) { /* Another name of a macro is a macro. */
    Node *result = TEMPLATE(
        "(defun $1 (&rest arguments) (apply '$2 arguments))",
        node_format("macro--%s", name->text), node_symbol(macro));
    result->line = form->line;
    if (!here->final)
      evaluate_now(result);
    return result;
  }
  elisp_note_function(name->text, 0, -1, 0);
  Node *result = TEMPLATE(
      "(progn (defun $1 (&rest arguments) (apply '$2 arguments)) "
      "(elisp--alias '$1 '$2))",
      name, function);
  result->line = form->line;
  return result;
}

static char *node_text(const Node *node);

/* (ert-deftest NAME () BODY...) is a macro of ert.mon. */
static Node *expand_deftest(Node *form, const Scope *scope) {
  if (form->count < 3)
    return expand_from(form, 1, scope);
  Node *result = expand_from(form, 3, scope);
  result->items[1] = form->items[1];
  result->items[2] = form->items[2];
  return result;
}

static Node *expand_require(Node *form, const Scope *scope) {
  Node *result = expand_from(form, 1, scope);
  if (!here->final && form->count > 1 &&
      node_is_call(form->items[1], "quote")) {
    /* Its macros are needed from here on. */
    Lisp value = NULL;
    free(run_now(RUN_REQUIRE, form->items[1]->items[1]->text, &value));
    if (value)
      lisp_drop(&value);
  }
  return result;
}

/// Macros of the file

static void write_node(FILE *out, const Node *node, bool quoted, int *line);

static char *node_text(const Node *node) {
  char *text = NULL;
  size_t size = 0;
  FILE *out = open_memstream(&text, &size);
  if (!out)
    abort();
  int line = 1 << 30;
  write_node(out, node, false, &line);
  fclose(out);
  return text;
}

static const char *macro_function(const char *name) {
  char function[512];
  snprintf(function, sizeof(function), "macro--%s", name);
  const Name *known = find_name(function, false);
  return (known && known->function) || interpret_function(function)
             ? keep(function, strlen(function))
             : NULL;
}

/// Generic functions

void elisp_note_generic(const char *name) {
  find_name(name, true)->generic = true;
}

bool elisp_has_generic(const char *name) {
  const Name *known = find_name(name, false);
  if (known && known->generic)
    return true;
  Lisp value = lisp_lookup(name, NULL);
  bool function = lisp_is_procedure(value);
  lisp_drop(&value);
  return function;
}

/// Structures

static struct Structure {
  char *name, *slots;
} *structures;
static size_t structure_count;

void elisp_note_structure(const char *name, const Node *slots) {
  size_t i = 0;
  while (i < structure_count && strcmp(structures[i].name, name) != 0)
    i++;
  if (i == structure_count) {
    structures = realloc(structures, (i + 1) * sizeof(*structures));
    if (!structures)
      abort();
    structures[structure_count++] = (struct Structure){strdup(name), NULL};
  }
  free(structures[i].slots);
  structures[i].slots = node_text(slots);
}

static Node *read_text(const char *text) {
  text = keep(text, strlen(text));
  Source source = {text, 0, text};
  int line = here->line;
  Node *result = read_node(&source);
  here->line = line;
  return result;
}

Node *elisp_structure_slots(const char *name) {
  for (size_t i = 0; i < structure_count; i++)
    if (strcmp(structures[i].name, name) == 0)
      return read_text(structures[i].slots);
  /* One of a library that is in the image */
  Lisp function = lisp_lookup("elisp--structure-slots", NULL);
  Lisp symbol = lisp_symbol(name), value = NULL;
  Expander *outer = here;
  char *error = lisp_is_procedure(function)
                    ? lisp_call_protected(function, 1, &symbol, &value)
                    : strdup("");
  here = outer;
  lisp_drop(&symbol);
  lisp_drop(&function);
  if (error || !lisp_is_true(value)) {
    free(error);
    elisp_fail("Unknown structure: %s", name);
  }
  char *written = lisp_write_to_string(value);
  lisp_drop(&value);
  Node *result = read_text(written);
  free(written);
  return result;
}

/* Run FORM, which has been expanded, while the file is. */
static void evaluate_now(Node *form) {
  char *text = node_text(form);
  char *error = run_now(RUN_DEFINITION, text, NULL);
  free(text);
  if (error) {
    char message[512];
    snprintf(message, sizeof(message), "%s", error);
    free(error);
    elisp_fail("%s", message);
  }
}

static Node *expand_defmacro(Node *form, const Scope *scope) {
  Node *function = node_list(form->count, form->items);
  function->line = form->line;
  function->items[0] = node_symbol("cl-defun");
  function->items[1] = node_format("macro--%s", form->items[1]->text);
  for (int i = 0; i < form->items[2]->count; i++)
    if (node_is(form->items[2]->items[i], "&body"))
      form->items[2]->items[i] = node_symbol("&rest");
  Node *result = expand(function, scope);
  if (!here->final)
    evaluate_now(result);
  return result;
}

/* The name that ERROR says has no definition, or NULL. */
static const char *undefined_name(const char *error) {
  static const char *const before[] = {
      "definition is void: ", "as variable is void: ",
      "missing host binding: ", "unbound variable: ",
      "void-variable: (", "void-function: ("};
  for (size_t i = 0; i < sizeof(before) / sizeof(*before); i++) {
    const char *at = strstr(error, before[i]);
    if (at) {
      at += strlen(before[i]);
      return keep(at, strcspn(at, " )\n"));
    }
  }
  return NULL;
}

/* A macro may use what comes before it in the file, which is not evaluated
 * yet: do that with the definition of NAME, if there is one. */
static bool define_now(const char *name) {
  static const char *const definers[] = {"defun", "defsubst", "cl-defun",
                                         "defalias", "defvar", "defconst",
                                         "defcustom"};
  Source at = {here->source, 1};
  int line = here->line;
  Node *found = NULL;
  for (skip_blank(&at); *at.at && !found; skip_blank(&at)) {
    Node *form = read_node(&at);
    if (form->kind != NODE_LIST || form->count < 3)
      continue;
    Node *defined = form->items[1];
    if (node_is_call(defined, "quote"))
      defined = defined->items[1];
    for (size_t i = 0; i < sizeof(definers) / sizeof(*definers); i++)
      if (node_is(form->items[0], definers[i]) && node_is(defined, name))
        found = form;
  }
  if (found)
    evaluate_now(expand(found, NULL));
  here->line = line;
  return found != NULL;
}

/* DATA as Lisp sees it, owned. */
static Lisp node_value(const Node *data) {
  switch (data->kind) {
  case NODE_STRING:
    return lisp_string(data->text);
  case NODE_NUMBER: {
    char *end;
    long long integer = strtoll(data->text, &end, 10);
    return *end ? lisp_float(strtod(data->text, NULL)) : lisp_int(integer);
  }
  case NODE_SYMBOL:
    return node_is_nil(data)     ? lisp_own(LISP_NIL)
           : node_is(data, "t") ? lisp_own(LISP_T)
                                 : lisp_symbol(data->text);
  case NODE_LIST:
  case NODE_VECTOR:
    break;
  }
  Lisp list = data->tail ? node_value(data->tail) : lisp_own(LISP_NIL);
  for (int i = data->count - 1; i >= 0; i--) {
    Lisp item = node_value(data->items[i]), rest = list;
    list = lisp_cons(item, rest);
    lisp_drop(&item);
    lisp_drop(&rest);
  }
  if (data->kind == NODE_VECTOR) {
    Lisp vector = lisp_call_named("vconcat", 1, &list);
    lisp_drop(&list);
    list = vector;
  }
  return list;
}

/* Call the macro FUNCTION for FORM: CALL is that as text.  The compiler would
 * expand macros of its own in quoted arguments, so they are given as data. */
static char *call_macro(const char *function, Node *form, const char *call,
                        Lisp *value) {
  bool found = false;
  Lisp procedure = lisp_lookup(function, &found);
  if (!found || !lisp_is_procedure(procedure)) {
    if (found)
      lisp_drop(&procedure);
    return run_now(RUN_MACRO, call, value);
  }
  /* This is not for `elisp_run_again': the image has the expansion. */
  Expander *outer = here;
  int count = form->count - 1;
  Lisp *arguments = calloc((size_t)count + 1, sizeof(*arguments));
  if (!arguments)
    abort();
  for (int i = 0; i < count; i++)
    arguments[i] = node_value(form->items[i + 1]);
  char *error =
      lisp_call_protected(procedure, (size_t)count, arguments, value);
  for (int i = 0; i < count; i++)
    lisp_drop(&arguments[i]);
  free(arguments);
  lisp_drop(&procedure);
  here = outer;
  return error;
}

static Node *expand_macro_call(const char *function, Node *form) {
  Node *call = node_symbol(function);
  call = node_list(1, &call);
  for (int i = 1; i < form->count; i++)
    node_append(call, expand_quoted(form->items[i]));
  char *text = node_text(call);
  Lisp value = NULL;
  char *error = call_macro(function, form, text, &value);
  for (const char *last = NULL; error;) {
    const char *name = undefined_name(error);
    if (!name || (last && strcmp(name, last) == 0) || !define_now(name))
      break;
    last = name;
    free(error);
    error = call_macro(function, form, text, &value);
  }
  free(text);
  if (error) {
    char message[512];
    snprintf(message, sizeof(message), "%s", error);
    free(error);
    elisp_fail("In the macro %s: %s", form->items[0]->text, message);
  }
  char *written = lisp_write_to_string(value);
  lisp_drop(&value);
  Node *result = read_text(written);
  free(written);
  return result;
}

/* (static-if CONDITION THEN ELSE...): only one is even looked at. */
static Node *expand_static_if(Node *form, const Scope *scope) {
  if (form->count < 3)
    elisp_fail("Wrong number of arguments: static-if");
  char *text = node_text(expand(form->items[1], NULL));
  Lisp value = NULL;
  char *error = run_now(RUN_MACRO, text, &value);
  free(text);
  if (error) {
    char message[512];
    snprintf(message, sizeof(message), "%s", error);
    free(error);
    elisp_fail("%s", message);
  }
  bool yes = !lisp_nil_p(value);
  lisp_drop(&value);
  return expand(yes ? form->items[2] : node_progn(node_rest(form, 3)), scope);
}

/* Definitions that macros use are needed at once. */
static Node *expand_now(Node *form, const Scope *scope) {
  bool also_later = !node_is(form->items[0], "eval-when-compile");
  Node *forms = node_nil();
  for (int i = 1; i < form->count; i++)
    if (also_later || !node_is_call(form->items[i], "require"))
      forms = node_append(forms, form->items[i]);
    else /* Only its macros are wanted, if it can be found. */
      expand_require(form->items[i], scope);
  Node *body = node_progn(forms);
  Node *result = expand(body, scope);
  if (!here->final && also_later && !scope)
    evaluate_now(result);
  return result;
}

/// Calls

typedef Node *(*Expansion)(Node *form, const Scope *scope);

static Node *expand_quote(Node *form, const Scope *scope) {
  (void)scope;
  return expand_quoted(form->items[1]);
}
static Node *expand_backquote(Node *form, const Scope *scope) {
  return expand(backquote(form->items[1], 1), scope);
}
static Node *expand_nothing(Node *form, const Scope *scope) {
  (void)form, (void)scope;
  return node_nil();
}
static Node *expand_stray_interactive(Node *form, const Scope *scope) {
  return expand_nothing(form, scope);
}

/* (define-minor-mode MODE DOC [KEYWORD VALUE]... BODY...), which .mon files
 * have as well: only the parts are expanded. */
static Node *expand_minor_mode(Node *form, const Scope *scope) {
  Node *result = node_list(1, form->items);
  char name[512];
  const char *mode = form->items[1]->text;
  Name *known = find_name(mode, true);
  known->mode = true;
  elisp_note_function(mode, 0, 1, 1);
  snprintf(name, sizeof(name), "%s-hook", mode);
  elisp_note_variable(name);
  snprintf(name, sizeof(name), "%s-map", mode);
  node_append(result, form->items[1]);
  int at = 2;
  if (at < form->count && form->items[at]->kind == NODE_STRING)
    node_append(result, form->items[at++]);
  else
    node_append(result, node(NODE_STRING, "Toggle this mode."));
  for (; at + 1 < form->count && form->items[at]->kind == NODE_SYMBOL &&
         form->items[at]->text[0] == ':';
       at += 2) {
    Node *key = form->items[at], *value = form->items[at + 1];
    if (!node_is(key, ":lighter") && !node_is(key, ":keymap") &&
        !node_is(key, ":global") && !node_is(key, ":after-hook"))
      continue;
    if (node_is(key, ":keymap"))
      elisp_note_variable(name);
    if (node_is(key, ":lighter") && value->kind == NODE_LIST &&
        !node_is_call(value, "quote"))
      value = node_quote(TEMPLATE("(:eval $1)", expand(value, scope)));
    else
      value = expand(value, scope);
    node_append(result, key);
    node_append(result, value);
  }
  /* The body sees the mode's own variable and `arg'. */
  Scope inner = {.name = mode, .as = mode, .outer = scope};
  Scope argument = {.name = "arg", .as = "arg", .outer = &inner};
  Node *body = expand_body(form, at, &argument);
  for (int i = 0; i < body->count; i++)
    node_append(result, body->items[i]);
  result->line = form->line;
  return result;
}

/* (define-globalized-minor-mode MODE LOCAL TURN-ON [KEYWORD VALUE]...) */
static Node *expand_global_mode(Node *form, const Scope *scope) {
  (void)scope;
  if (form->count < 4)
    elisp_fail("Wrong number of arguments: define-globalized-minor-mode");
  const char *mode = form->items[1]->text;
  char hook[512];
  snprintf(hook, sizeof(hook), "%s-hook", mode);
  find_name(mode, true)->mode = true;
  elisp_note_function(mode, 0, 1, 1);
  elisp_note_variable(hook);
  Node *result = node_list(4, form->items);
  result->line = form->line;
  return result;
}

/* (define-derived-mode MODE PARENT NAME DOC [KEYWORD VALUE]... BODY...) */
static Node *expand_derived_mode(Node *form, const Scope *scope) {
  if (form->count < 4)
    elisp_fail("Invalid `define-derived-mode'");
  const char *mode = form->items[1]->text;
  char name[512];
  elisp_note_function(mode, 0, 0, 0);
  Node *before = node_nil();
  static const char *const suffixes[] = {"map", "hook"};
  for (int i = 0; i < 2; i++) {
    snprintf(name, sizeof(name), "%s-%s", mode, suffixes[i]);
    elisp_note_variable(name);
    if (!find_name(name, false)->defined && !bound_variable(name))
      before = node_append(before, TEMPLATE(i ? "(defvar $1 nil)"
                                              : "(defvar $1 "
                                                "(make-sparse-keymap))",
                                            node_symbol(name)));
  }
  Node *parent = node_is_nil(form->items[2]) ? node_symbol("fundamental-mode")
                                             : form->items[2];
  int at = 4;
  Node *doc = node(NODE_STRING, "A major mode.");
  if (at < form->count && form->items[at]->kind == NODE_STRING)
    doc = form->items[at++];
  Node *after = node_nil();
  for (; at + 1 < form->count && form->items[at]->kind == NODE_SYMBOL &&
         form->items[at]->text[0] == ':';
       at += 2)
    if (node_is(form->items[at], ":after-hook"))
      after = node_append(after, expand(form->items[at + 1], scope));
  snprintf(name, sizeof(name), "%s-map", mode);
  Node *result =
      TEMPLATE("(progn $@1 (defun $2 () $5 (interactive) "
               "(derived-mode--begin) (kill-all-local-variables) $9 "
               "(setq major-mode '$2) (setq mode-name $4) "
               "(elisp--use-mode-map $6) $@7 $@8 (derived-mode--end '$2)) "
               "(elisp--derived-mode '$2 '$3 $5))",
               before, form->items[1], parent, expand(form->items[3], scope),
               doc, node_symbol(name), expand_body(form, at, scope), after,
               expand(node_list(1, &parent), scope));
  result->line = form->line;
  return result;
}

static const struct {
  const char *name;
  Expansion expand;
} expansions[] = {
    {"quote", expand_quote},
    {"function", expand_function},
    {"`", expand_backquote},
    {"lambda", expand_lambda},
    {"let", expand_let},
    {"let*", expand_let},
    {"letrec", expand_letrec},
    {"dlet", expand_dlet},
    {"setq", expand_setq},
    {"if", expand_if},
    {"cond", expand_cond},
    {"and", expand_logic},
    {"or", expand_logic},
    {"progn", expand_sequence},
    {"when", expand_sequence},
    {"unless", expand_sequence},
    {"while", expand_sequence},
    {"prog1", expand_sequence},
    {"catch", expand_sequence},
    {"ignore-errors", expand_sequence},
    {"with-current-buffer", expand_sequence},
    {"save-excursion", expand_sequence},
    {"save-restriction", expand_sequence},
    {"save-match-data", expand_sequence},
    {"save-window-excursion", expand_sequence},
    {"with-temp-buffer", expand_sequence},
    {"unwind-protect", expand_unwind},
    {"condition-case", expand_condition_case},
    {"dolist", expand_loop},
    {"dotimes", expand_loop},
    {"cl-flet", expand_flet},
    {"cl-flet*", expand_flet},
    {"cl-labels", expand_flet},
    {"defun", expand_defun},
    {"defvar", expand_defvar},
    {"defconst", expand_defvar},
    {"defcustom", expand_defvar},
    {"defalias", expand_defalias},
    {"defmacro", expand_defmacro},
    {"define-minor-mode", expand_minor_mode},
    {"define-globalized-minor-mode", expand_global_mode},
    {"define-derived-mode", expand_derived_mode},
    {"require", expand_require},
    {"ert-deftest", expand_deftest},
    {"static-if", expand_static_if},
    {"eval-when-compile", expand_now},
    {"eval-and-compile", expand_now},
    {"interactive", expand_stray_interactive},
    {"declare", expand_nothing},
    {"defgroup", expand_nothing},
    {"declare-function", expand_nothing},
    {"boundp", expand_variable_name},
    {"symbol-value", expand_variable_name},
    {"set", expand_variable_name},
    {"default-value", expand_variable_name},
    {"set-default", expand_variable_name},
    {"make-local-variable", expand_variable_name},
    {"make-variable-buffer-local", expand_variable_name},
    {"kill-local-variable", expand_variable_name},
    {"local-variable-p", expand_variable_name},
    {"local-variable-if-set-p", expand_variable_name},
    {"buffer-local-value", expand_variable_name},
};

static Expansion find_expansion(const char *name) {
  for (size_t i = 0; i < sizeof(expansions) / sizeof(*expansions); i++)
    if (strcmp(expansions[i].name, name) == 0)
      return expansions[i].expand;
  return NULL;
}

bool elisp_knows_macro(const char *name) {
  if (find_expansion(name) || elisp_macro(name, NULL))
    return true;
  char function[512];
  snprintf(function, sizeof(function), "macro--%s", name);
  return interpret_function(function);
}

/* A function that is not there, or not with so many arguments, is an error
 * only when it is called. */
static bool late_calls;

void elisp_call_late(bool late) { late_calls = late; }

static bool can_call(const char *name, int count) {
  const Name *known = find_name(name, false);
  if (known && known->function && late_calls)
    return false;
  if (known && known->function)
    return (known->function_done || interpret_function(name)) &&
           count >= known->minimum &&
           (known->maximum < 0 || count <= known->maximum);
  return interpret_function_takes(name, count);
}

/* Functions of Monad's core that take less than those of Emacs. */
static const char *own_function(const char *name) {
  static const char *const names[][2] = {{"length", "elisp--length"},
                                         {"read", "elisp--read"},
                                         {"read-from-minibuffer",
                                          "elisp--read-from-minibuffer"},
                                         {"sort", "elisp--sort"},
                                         {"substring", "elisp--substring"},
                                         {"kill-buffer", "elisp--kill-buffer"},
                                         {"string-split", "split-string"},
                                         {"delete", "elisp--delete"},
                                         {"remove", "elisp--delete"},
                                         {"concat", "elisp--concat"},
                                         {"propertize", "elisp--propertize"},
                                         {"buffer-substring", "elisp--buffer-substring"},
                                         {"buffer-string", "elisp--buffer-string"},
                                         {"append", "elisp--append"},
                                         {"equal", "elisp--equal"},
                                         {"/=", "builtin-/="},
                                         {"symbolp", "elisp--symbolp"},
                                         {"always", "elisp--always"},
                                         {"mark", "elisp--mark"},
                                         {"forward-word", "elisp--forward-word"},
                                         {"backward-word", "elisp--backward-word"},
                                         {"car", "elisp--car"},
                                         {"cdr", "elisp--cdr"},
                                         /* The compiler would guess the types,
                                          * but these take floats and markers. */
                                         {"+", "builtin-+"},
                                         {"-", "builtin--"},
                                         {"*", "builtin-*"},
                                         {"/", "builtin-/"},
                                         {"%", "builtin-%"},
                                         {"1+", "builtin-1+"},
                                         {"1-", "builtin-1-"},
                                         {"<", "builtin-<"},
                                         {"<=", "builtin-<="},
                                         {">", "builtin->"},
                                         {">=", "builtin->="},
                                         {"=", "builtin-="}};
  for (size_t i = 0; i < sizeof(names) / sizeof(*names); i++)
    if (strcmp(names[i][0], name) == 0)
      return names[i][1];
  return name;
}

static Node *expand_call(Node *form, const Scope *scope) {
  const char *name = own_function(form->items[0]->text);
  find_name(form->items[0]->text, true)->called = true;
  Node *result = expand_from(form, 1, scope);
  if (name != form->items[0]->text) {
    result->items[0] = node_symbol(name);
    result->items[0]->line = form->items[0]->line;
  }
  if (can_call(name, form->count - 1)) {
    /* The compiler wants to see what is optional. */
    const Name *known = find_name(name, false);
    int named = known && known->function ? known->named
                                         : interpret_function_named(name);
    for (int i = form->count - 1; i < named; i++)
      node_append(result, node_nil());
    return result;
  }
  Node *call = node_list(2, (Node *[]){node_symbol("funcall"),
                                       expand_quoted(form->items[0])});
  for (int i = 1; i < result->count; i++)
    node_append(call, result->items[i]);
  call->line = form->line;
  return call;
}

static Node *expand(Node *form, const Scope *scope) {
  if (form->line)
    here->line = form->line;
  if (form->kind == NODE_SYMBOL)
    return expand_symbol(form, scope);
  if (form->kind == NODE_VECTOR)
    return expand_quoted(form);
  if (form->kind != NODE_LIST)
    return form;
  Node *head = form->items[0];
  if (form->tail)
    elisp_fail("A call ends in a dot");
  if (head->kind == NODE_LIST) {
    Node *call = expand_from(form, 0, scope);
    return cons("funcall", call);
  }
  if (head->kind != NODE_SYMBOL)
    elisp_fail("Invalid function: %s", head->text ? head->text : "[...]");
  const Scope *local = find_scope(scope, head->text, true);
  if (local) {
    Node *call = expand_from(form, 1, scope);
    call->items[0] = node_symbol(local->as);
    return cons("funcall", call);
  }
  Expansion expansion = find_expansion(head->text);
  if (expansion)
    return expansion(form, scope);
  Macro macro = elisp_macro(head->text, form);
  const char *function = macro ? NULL : macro_function(head->text);
  if (!macro && !function)
    return expand_call(form, scope);
  Node *result = macro ? macro(form) : expand_macro_call(function, form);
  if (!result->line && result->kind == NODE_LIST)
    result->line = form->line;
  return expand(result, scope);
}

/// Writing

static void write_text(FILE *out, const char *text, int *line) {
  fputc('"', out);
  for (; *text; text++)
    switch (*text) {
    case '"':
    case '\\':
      fputc('\\', out);
      fputc(*text, out);
      break;
    case '\n':
      fputs("\\n", out);
      break;
    case '\t':
      fputs("\\t", out);
      break;
    default:
      fputc(*text, out);
    }
  fputc('"', out);
  (void)line;
}

static void write_items(FILE *out, const Node *list, bool quoted, int *line) {
  bool parameters = false;
  for (int i = 0; i < list->count; i++) {
    const Node *item = list->items[i];
    /* A form where a line starts would look like a new definition, and a name
     * with a `-' there like the difference of something. */
    bool minus = item->kind == NODE_SYMBOL &&
                 (item->text[0] == '-' ||
                  (i == 1 && !quoted && node_is_call(list, "defun")));
    for (; !minus && *line < item->line; ++*line)
      fputs(*line + 1 < item->line ? "\n" : "\n ", out);
    if (i)
      fputc(' ', out);
    /* No parameters are (), not nil */
    parameters = !quoted && ((i == 1 && node_is_call(list, "lambda")) ||
                             (i == 2 && (node_is_call(list, "defun") ||
                                         node_is_call(list, "ert-deftest"))));
    if (parameters && node_is_nil(item))
      fputs("()", out);
    else
      write_node(out, item, quoted, line);
  }
}

static void write_node(FILE *out, const Node *node, bool quoted, int *line) {
  switch (node->kind) {
  case NODE_SYMBOL:
    /* In a quoted list nil would be a symbol like any other. */
    fputs(quoted && node_is_nil(node) ? "()" : node->text, out);
    return;
  case NODE_NUMBER:
    fputs(node->text, out);
    return;
  case NODE_STRING:
    write_text(out, node->text, line);
    return;
  case NODE_VECTOR:
    fputc('[', out);
    write_items(out, node, true, line);
    fputc(']', out);
    return;
  case NODE_LIST:
    break;
  }
  if (!quoted && node_is_call(node, "quote") && node->count == 2) {
    fputc('\'', out);
    write_node(out, node->items[1], true, line);
    return;
  }
  fputc('(', out);
  write_items(out, node, quoted, line);
  if (node->tail) {
    fputs(" . ", out);
    write_node(out, node->tail, quoted, line);
  }
  fputc(')', out);
}

static void write_top_level(FILE *out, const Node *form, int *line) {
  if (node_is_nil(form))
    return;
  if (node_is_call(form, "progn")) {
    /* Of those without effect only the last is wanted, as the value. */
    for (int i = 1; i < form->count; i++)
      if (i == form->count - 1 || (form->items[i]->kind == NODE_LIST &&
                                   !node_is_call(form->items[i], "quote")))
        write_top_level(out, form->items[i], line);
    return;
  }
  int start = form->line;
  if (*line < start)
    for (; *line < start; ++*line)
      fputc('\n', out);
  else { /* All in this line: what is further to the left would end it. */
    int never = 1 << 30;
    fputc(' ', out);
    write_node(out, form, false, &never);
    return;
  }
  write_node(out, form, false, line);
}

/// Files

bool path_is_elisp(const char *path) { return path && ends_with(path, ".el"); }

char *elisp_expand(const char *source, char **error) {
  char *ran = NULL;
  char *text = elisp_expand_recording(source, error, &ran);
  free(ran);
  return text;
}

char *elisp_expand_recording(const char *source, char **error, char **ran) {
  Expander expander = {.outer = here, .line = 1, .source = source};
  char *volatile text = NULL;
  size_t size = 0;
  FILE *volatile out = NULL;
  *error = NULL;
  here = &expander;
  if (!setjmp(expander.failed)) {
    /* Twice: a function may use what the file defines later. */
    for (int pass = 0; pass < 2; pass++) {
      Source at = {source, 1};
      int line = 1;
      expander.final = pass == 1;
      expander.unique = 0;
      if (expander.final) {
        out = open_memstream((char **)&text, &size);
        if (!out)
          abort();
      }
      for (skip_blank(&at); *at.at; skip_blank(&at)) {
        Node *form = expand(read_node(&at), NULL);
        if (expander.final)
          write_top_level(out, form, &line);
      }
    }
    fputc('\n', out);
  }
  if (out)
    fclose(out);
  here = expander.outer;
  *error = expander.error;
  *ran = expander.ran;
  if (*error) {
    free(text);
    text = NULL;
  }
  while (expander.blocks) {
    Block *next = expander.blocks->next;
    free(expander.blocks);
    expander.blocks = next;
  }
  return text;
}

/* Only what no .mon file has: these are macros of Emacs or syntax. */
bool elisp_only(const char *source) {
  bool in_string = false;
  for (const char *at = source; *at; at++) {
    if (*at == '\\' && at[1]) {
      at++;
    } else if (*at == '"') {
      in_string = !in_string;
    } else if (in_string) {
      continue;
    } else if (*at == '`' || (*at == '#' && at[1] == '\'') ||
               (*at == '?' && (at == source || strchr(" (", at[-1])) &&
                at[1] && !isspace((unsigned char)at[1]))) {
      return true;
    } else if (*at == '(') {
      char name[64];
      size_t length = strcspn(at + 1, " \t\n()[]\"';");
      if (!length || length >= sizeof(name))
        continue;
      memcpy(name, at + 1, length);
      name[length] = '\0';
      if (elisp_macro(name, NULL) || strcmp(name, "defmacro") == 0 ||
          strncmp(name, "cl-", 3) == 0 || strcmp(name, "setq") == 0)
        return true;
    }
  }
  return false;
}
