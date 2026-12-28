/* lisp_compat.c — small editor-facing adapters over the Monad object space.
 *
 * These helpers keep the C editor modules readable while they move from the
 * former runtime API to the single embedded Monad image.  They deliberately
 * contain no second evaluator and no external language runtime. */

#include "lisp_internal.h"
#include "monad_image.h"

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

extern int pclose(FILE *stream);

typedef struct HashEntry {
  Lisp key;
  Lisp value;
  struct HashEntry *next;
} HashEntry;

typedef struct HashTable {
  HashEntry *entries;
} HashTable;

Lisp lisp_open_output_string(void) { return lisp_open_output_string_port(); }

Lisp lisp_get_output_string(Lisp port_value) {
  LispPort *port = lisp_port_from_lisp(port_value);
  if (!port || port->kind != PORT_STRING_OUT)
    lisp_wrong_type_arg("get-output-string", 1, port_value);
  return lisp_string_n(port->buffer ? port->buffer : "", port->length);
}

void lisp_close_port(Lisp port_value) {
  LispPort *port = lisp_port_from_lisp(port_value);
  if (!port || port->closed)
    return;
  port->closed = true;
  if (port->owns_file && port->file) {
    int status = port->pipe_process ? pclose(port->file) : fclose(port->file);
    port->file = NULL;
    if (status < 0)
      lisp_errorf("close-port", "file close failed");
  }
}

void lisp_display(Lisp value, Lisp port_value) {
  LispPort *port = lisp_port_from_lisp(port_value);
  if (!port || port->closed || port->input)
    lisp_errorf("display", "expected an open output port");
  char *text = lisp_display_to_string(value);
  if (text) {
    lisp_port_write(port, text, strlen(text));
    free(text);
  }
}

void lisp_write(Lisp value, Lisp port_value) {
  LispPort *port = lisp_port_from_lisp(port_value);
  if (!port || port->closed || port->input)
    lisp_errorf("write", "expected an open output port");
  char *text = lisp_write_to_string(value);
  if (text) {
    lisp_port_write(port, text, strlen(text));
    free(text);
  }
}

Lisp lisp_simple_format(Lisp port_value, Lisp format_value, Lisp args) {
  const char *format = lisp_c_string(format_value);
  LispPort *port = lisp_port_from_lisp(port_value);
  if (!format || !port || port->closed || port->input)
    lisp_errorf("format", "expected a template and open output port");
  Lisp remaining = lisp_own(args);
  for (size_t i = 0; format[i]; i++) {
    if (format[i] == '~' && format[i + 1]) {
      char directive = format[++i];
      if (directive == '%') {
        lisp_port_write(port, "\n", 1);
        continue;
      }
      if (directive == 'a' || directive == 'A' || directive == 's' ||
          directive == 'S') {
        if (lisp_is_pair(remaining)) {
          Lisp argument = lisp_car(remaining);
          char *text = (directive == 'a' || directive == 'A')
                           ? lisp_display_to_string(argument)
                           : lisp_write_to_string(argument);
          if (text) {
            lisp_port_write(port, text, strlen(text));
            free(text);
          }
          lisp_drop(&argument);
          Lisp next = lisp_cdr(remaining);
          lisp_drop(&remaining);
          remaining = next;
        }
        continue;
      }
      if (directive != '~')
        lisp_port_write(port, "~", 1);
      lisp_port_write(port, &directive, 1);
      continue;
    }
    lisp_port_write(port, format + i, 1);
  }
  lisp_drop(&remaining);
  return lisp_own(LISP_NIL);
}

#include <stdarg.h>
#include <stdlib.h>
#include <string.h>

static Lisp list_from_array(const Lisp *items, size_t count) {
  Lisp result = lisp_own(LISP_NIL);
  for (size_t i = count; i-- > 0;) {
    Lisp cell = lisp_cons(items[i], result);
    lisp_drop(&result);
    result = cell;
  }
  return result;
}

Lisp lisp_list4(Lisp a, Lisp b, Lisp c, Lisp d) {
  Lisp items[] = {a, b, c, d};
  return list_from_array(items, 4);
}

Lisp lisp_list5(Lisp a, Lisp b, Lisp c, Lisp d, Lisp e) {
  Lisp items[] = {a, b, c, d, e};
  return list_from_array(items, 5);
}

Lisp lisp_list_n(Lisp first, ...) {
  Lisp items[32];
  size_t count = 0;
  if (first != LISP_UNDEFINED && first != NULL)
    items[count++] = first;
  va_list ap;
  va_start(ap, first);
  while (count < sizeof(items) / sizeof(items[0])) {
    Lisp value = va_arg(ap, Lisp);
    if (value == LISP_UNDEFINED || value == NULL)
      break;
    items[count++] = value;
  }
  va_end(ap);
  return list_from_array(items, count);
}

Lisp lisp_equal_p(Lisp a, Lisp b) { return lisp_bool(lisp_equal(a, b)); }
Lisp lisp_procedure_p(Lisp v) { return lisp_bool(lisp_is_procedure(v)); }
Lisp lisp_integer_p(Lisp v) { return lisp_bool(lisp_is_int(v)); }
Lisp lisp_real_p(Lisp v) { return lisp_bool(lisp_is_float(v)); }
Lisp lisp_list_p(Lisp v) { return lisp_bool(lisp_nil_p(v) || lisp_is_cons(v)); }
bool lisp_is_keyword(Lisp v) {
  return lisp_is_symbol(v) && lisp_symbol_name(v)[0] == ':';
}
bool lisp_is_vector(Lisp v) {
  (void)v;
  return false;
}
bool lisp_is_unsigned_integer(Lisp v, uint64_t minimum, uint64_t maximum) {
  if (!lisp_is_int(v))
    return false;
  int64_t value = lisp_c_int(v);
  return value >= 0 && (uint64_t)value >= minimum && (uint64_t)value <= maximum;
}
size_t lisp_c_string_length(Lisp v) { return lisp_string_length(v); }
Lisp lisp_c_string_ref(Lisp v, size_t index) {
  const char *text = lisp_c_string(v);
  if (index >= lisp_string_length(v))
    return lisp_own(LISP_NIL);
  return lisp_int((unsigned char)text[index]);
}
size_t lisp_c_vector_length(Lisp v) {
  (void)v;
  return 0;
}
Lisp lisp_c_vector_ref(Lisp v, size_t index) {
  (void)v;
  (void)index;
  return lisp_own(LISP_NIL);
}

Lisp lisp_symbol_to_string(Lisp symbol) {
  return lisp_string(lisp_symbol_name(symbol));
}

Lisp lisp_keyword_to_symbol(Lisp keyword) {
  const char *name = lisp_symbol_name(keyword);
  return (*name == ':') ? lisp_symbol(name + 1) : lisp_own(keyword);
}

Lisp lisp_caar(Lisp v) {
  Lisp x = lisp_car(v);
  Lisp r = lisp_car(x);
  lisp_drop(&x);
  return r;
}
Lisp lisp_cadr(Lisp v) {
  Lisp x = lisp_cdr(v);
  Lisp r = lisp_car(x);
  lisp_drop(&x);
  return r;
}
Lisp lisp_caddr(Lisp v) {
  Lisp x = lisp_cdr(v);
  Lisp y = lisp_cdr(x);
  Lisp r = lisp_car(y);
  lisp_drop(&x);
  lisp_drop(&y);
  return r;
}
Lisp lisp_cddr(Lisp v) {
  Lisp x = lisp_cdr(v);
  Lisp r = lisp_cdr(x);
  lisp_drop(&x);
  return r;
}

size_t lisp_length(Lisp list) {
  size_t count = 0;
  Lisp cursor = lisp_own(list);
  while (lisp_is_cons(cursor)) {
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
    count++;
  }
  lisp_drop(&cursor);
  return count;
}

Lisp lisp_list_copy(Lisp list) {
  LispVec values = {0};
  for (Lisp cursor = lisp_own(list); lisp_is_cons(cursor);) {
    Lisp item = lisp_car(cursor);
    lisp_vec_push(&values, item);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  /* lisp_vec_to_list consumes the vector and returns an owned list. */
  return lisp_vec_to_list(&values);
}

Lisp lisp_reverse(Lisp list) {
  Lisp result = lisp_own(LISP_NIL);
  for (Lisp cursor = lisp_own(list); lisp_is_cons(cursor);) {
    Lisp item = lisp_car(cursor);
    Lisp next = lisp_cdr(cursor);
    Lisp cell = lisp_cons(item, result);
    lisp_drop(&item);
    lisp_drop(&result);
    lisp_drop(&cursor);
    result = cell;
    cursor = next;
  }
  return result;
}

Lisp lisp_append(Lisp lists) {
  Lisp result = lisp_own(LISP_NIL);
  LispVec values = {0};
  for (Lisp outer = lisp_own(lists); lisp_is_cons(outer);) {
    Lisp inner = lisp_car(outer);
    for (Lisp cursor = lisp_own(inner); lisp_is_cons(cursor);) {
      lisp_vec_push(&values, lisp_car(cursor));
      Lisp next = lisp_cdr(cursor);
      lisp_drop(&cursor);
      cursor = next;
    }
    lisp_drop(&inner);
    Lisp next = lisp_cdr(outer);
    lisp_drop(&outer);
    outer = next;
  }
  lisp_drop(&result);
  return lisp_vec_to_list(&values);
}

Lisp lisp_memq(Lisp item, Lisp list) {
  for (Lisp cursor = lisp_own(list); lisp_is_cons(cursor);) {
    Lisp head = lisp_car(cursor);
    if (lisp_eq(item, head)) {
      lisp_drop(&head);
      return cursor;
    }
    lisp_drop(&head);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  return lisp_bool(0);
}

Lisp lisp_member(Lisp item, Lisp list) {
  for (Lisp cursor = lisp_own(list); lisp_is_cons(cursor);) {
    Lisp head = lisp_car(cursor);
    if (lisp_equal(item, head)) {
      lisp_drop(&head);
      return cursor;
    }
    lisp_drop(&head);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  return lisp_bool(0);
}

Lisp lisp_assq(Lisp key, Lisp alist) {
  for (Lisp cursor = lisp_own(alist); lisp_is_cons(cursor);) {
    Lisp pair = lisp_car(cursor);
    if (lisp_is_cons(pair)) {
      Lisp car = lisp_car(pair);
      bool match = lisp_eq(key, car);
      lisp_drop(&car);
      if (match) {
        lisp_drop(&cursor);
        return pair;
      }
    }
    lisp_drop(&pair);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  return lisp_bool(0);
}

Lisp lisp_acons(Lisp key, Lisp value, Lisp alist) {
  Lisp pair = lisp_cons(key, value);
  Lisp result = lisp_cons(pair, alist);
  lisp_drop(&pair);
  return result;
}

Lisp lisp_assq_remove_x(Lisp alist, Lisp key) {
  LispVec kept = {0};
  for (Lisp cursor = lisp_own(alist); lisp_is_cons(cursor);) {
    Lisp pair = lisp_car(cursor);
    bool remove = false;
    if (lisp_is_cons(pair)) {
      Lisp car = lisp_car(pair);
      remove = lisp_eq(key, car);
      lisp_drop(&car);
    }
    if (!remove)
      lisp_vec_push(&kept, pair);
    else
      lisp_drop(&pair);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  return lisp_vec_to_list(&kept);
}

Lisp lisp_delq(Lisp item, Lisp list) {
  LispVec kept = {0};
  for (Lisp cursor = lisp_own(list); lisp_is_cons(cursor);) {
    Lisp value = lisp_car(cursor);
    if (!lisp_eq(item, value))
      lisp_vec_push(&kept, value);
    else
      lisp_drop(&value);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  return lisp_vec_to_list(&kept);
}

Lisp lisp_delete(Lisp item, Lisp list) { return lisp_delq(item, list); }
void lisp_set_cdr_x(Lisp pair, Lisp cdr) {
  (void)pair;
  (void)cdr;
}

Lisp lisp_from_bool(bool value) { return lisp_bool(value); }
Lisp lisp_from_int(int value) { return lisp_int(value); }
Lisp lisp_from_long(long value) { return lisp_int(value); }
Lisp lisp_from_size_t(size_t value) { return lisp_int((int64_t)value); }
Lisp lisp_from_ssize_t(int64_t value) { return lisp_int(value); }
Lisp lisp_from_uint32(uint32_t value) { return lisp_int((int64_t)value); }
Lisp lisp_from_uint64(uint64_t value) { return lisp_int((int64_t)value); }
Lisp lisp_from_double(double value) { return lisp_float(value); }
Lisp lisp_from_char(int value) { return lisp_int(value); }
Lisp lisp_from_locale_string(const char *value) { return lisp_string(value); }
Lisp lisp_from_utf8_string(const char *value) { return lisp_string(value); }
Lisp lisp_from_locale_symbol(const char *value) { return lisp_symbol(value); }
Lisp lisp_from_utf8_symbol(const char *value) { return lisp_symbol(value); }
Lisp lisp_from_symbol(const char *value) { return lisp_symbol(value); }
int lisp_to_int(Lisp value) { return (int)lisp_c_int(value); }
long lisp_to_long(Lisp value) { return (long)lisp_c_int(value); }
size_t lisp_to_size_t(Lisp value) { return (size_t)lisp_c_int(value); }
int64_t lisp_to_ssize_t(Lisp value) { return lisp_c_int(value); }
uint32_t lisp_to_uint32(Lisp value) { return (uint32_t)lisp_c_int(value); }
uint64_t lisp_to_uint64(Lisp value) { return (uint64_t)lisp_c_int(value); }
double lisp_to_double(Lisp value) { return lisp_c_double(value); }
bool lisp_to_bool(Lisp value) { return lisp_true_p(value); }

char *lisp_to_locale_string(Lisp value) {
  const char *text =
      lisp_is_symbol(value) ? lisp_symbol_name(value) : lisp_c_string(value);
  return text ? strdup(text) : NULL;
}

char *lisp_to_utf8_string(Lisp value) { return lisp_to_locale_string(value); }

/* Strings are UTF-8 inside; Lisp sees characters. */
static bool starts_character(char byte) {
  return ((unsigned char)byte & 0xC0) != 0x80;
}

size_t lisp_string_characters(const char *text, size_t bytes) {
  size_t count = 0;
  for (size_t i = 0; i < bytes; i++)
    count += starts_character(text[i]);
  return count;
}

size_t lisp_string_byte_offset(const char *text, size_t bytes,
                               size_t character) {
  size_t at = 0;
  for (; at < bytes; at++)
    if (starts_character(text[at]) && character-- == 0)
      break;
  return at;
}

/* The characters of VALUE from START up to END.  Negative positions count
 * from the end; too large ones mean the end. */
Lisp lisp_substring(Lisp value, Lisp start, Lisp end) {
  const char *text = lisp_c_string(value);
  size_t length = lisp_string_length(value);
  int64_t from = lisp_c_int(start), to = lisp_c_int(end);
  if (from < 0 || to < 0) {
    int64_t count = (int64_t)lisp_string_characters(text, length);
    from = from >= 0 ? from : from + count < 0 ? 0 : from + count;
    to = to >= 0 ? to : to + count < 0 ? 0 : to + count;
  }
  size_t begin = lisp_string_byte_offset(text, length, (size_t)from);
  size_t size = to <= from ? 0
                           : lisp_string_byte_offset(text + begin,
                                                     length - begin,
                                                     (size_t)(to - from));
  return lisp_string_n(text + begin, size);
}

void lisp_wrong_type_arg(const char *subr, int argno, Lisp value) {
  char *shown = lisp_write_to_string(value);
  const char *name = subr ? subr : "argument";
  const char *text = shown ? shown : "value";
  size_t size = strlen(name) + strlen(text) + 32;
  char *message = malloc(size);
  if (message)
    snprintf(message, size, "%s: wrong argument type: %s", name, text);
  (void)argno;
  free(shown);
  Lisp symbol = lisp_symbol(name);
  Lisp data = lisp_list2(symbol, value);
  lisp_drop(&symbol);
  lisp_throw_with_message("wrong-type-argument", data, message);
}

/* Each ~A or ~S in MESSAGE stands for the next of IRRITANTS. */
void lisp_misc_error(const char *subr, const char *message, Lisp irritants) {
  char text[1024];
  size_t used = 0;
  for (const char *at = message ? message : "error";
       *at && used + 1 < sizeof(text); at++) {
    if (at[0] == '~' && (at[1] == 'A' || at[1] == 'S') &&
        lisp_is_cons(irritants)) {
      char *item = lisp_display_to_string(lisp_car_borrowed(irritants));
      int length = snprintf(text + used, sizeof(text) - used, "%s", item);
      free(item);
      used += (size_t)length;
      if (used >= sizeof(text))
        used = sizeof(text) - 1;
      irritants = lisp_cdr_borrowed(irritants);
      at++;
    } else {
      text[used++] = *at;
    }
  }
  text[used] = '\0';
  lisp_errorf(subr, "%s", text);
}

void lisp_error(Lisp key, const char *subr, const char *message, Lisp irritants,
                ...) {
  const char *name = lisp_is_symbol(key) ? lisp_symbol_name(key) : "error";
  (void)irritants;
  lisp_throw(name, lisp_list2(lisp_symbol(subr ? subr : "error"),
                              lisp_string(message ? message : "error")));
}

void lisp_throw_value(Lisp key, Lisp data) {
  const char *name = lisp_is_symbol(key) ? lisp_symbol_name(key) : "error";
  lisp_throw(name, data);
}

void lisp_out_of_range(const char *subr, Lisp value) {
  lisp_wrong_type_arg(subr, 0, value);
}

void lisp_c_define(const char *name, Lisp value) {
  lisp_define_variable(name, value, "");
}

void lisp_c_define_cached(LispBindingCache *cache, const char *name,
                          Lisp value) {
  lisp_define_variable_cached(cache, name, value, "");
}

Lisp lisp_c_lookup(const char *name) { return lisp_symbol(name); }

Lisp lisp_variable_ref(Lisp variable) {
  if (!lisp_is_symbol(variable))
    return lisp_own(LISP_NIL);
  bool found = false;
  Lisp value = lisp_symbol_value(variable, &found);
  if (!found) {
    lisp_drop(&value);
    return lisp_own(LISP_NIL);
  }
  return value;
}

Lisp lisp_variable_bound_p(Lisp variable) {
  if (!lisp_is_symbol(variable))
    return lisp_bool(0);
  bool found = false;
  Lisp value = lisp_symbol_value(variable, &found);
  lisp_drop(&value);
  if (!found && glemax_monad_image_documentation(lisp_monad_image(),
                                                 lisp_symbol_name(variable)))
    found = true;
  return lisp_bool(found);
}

void lisp_variable_set_x(Lisp variable, Lisp value) {
  if (!lisp_is_symbol(variable)) {
    lisp_wrong_type_arg("set", 1, variable);
    return;
  }
  lisp_set_value(variable, value);
}

Lisp lisp_call_0(Lisp proc) { return lisp_call(proc, 0, NULL); }
Lisp lisp_call_1(Lisp proc, Lisp a) {
  Lisp args[] = {a};
  return lisp_call(proc, 1, args);
}
Lisp lisp_call_3(Lisp proc, Lisp a, Lisp b, Lisp c) {
  Lisp args[] = {a, b, c};
  return lisp_call(proc, 3, args);
}
Lisp lisp_apply_0(Lisp proc, Lisp args) {
  size_t count = lisp_length(args);
  Lisp *argv = count ? calloc(count, sizeof(*argv)) : NULL;
  Lisp cursor = lisp_own(args);
  for (size_t i = 0; i < count; i++) {
    argv[i] = lisp_car(cursor);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  Lisp result = lisp_call(proc, count, (const Lisp *)argv);
  for (size_t i = 0; i < count; i++)
    lisp_drop(&argv[i]);
  free(argv);
  lisp_drop(&cursor);
  return result;
}

Lisp lisp_current_module(void) { return lisp_own(LISP_NIL); }
Lisp lisp_module_variable(Lisp module, Lisp symbol) {
  (void)module;
  return lisp_own(symbol);
}
void lisp_c_module_define(Lisp module, const char *name, Lisp value) {
  (void)module;
  lisp_c_define(name, value);
}

static const char *property_name(Lisp property) {
  return lisp_is_symbol(property) ? lisp_symbol_name(property)
                                  : lisp_c_string(property);
}

typedef struct NamedProcedureProperty {
  char *procedure_name;
  char *property_name;
  Lisp value;
  struct NamedProcedureProperty *next;
} NamedProcedureProperty;

static NamedProcedureProperty *named_procedure_properties;

static char *procedure_name_copy(Lisp procedure) {
  char *known = lisp_proc_name(procedure);
  if (known)
    return known;

  const char *name = NULL;
  size_t minimum = 0;
  size_t maximum = 0;
  monad_error_t error = {0};
  if (monad_value_procedure_info(procedure, &name, &minimum, &maximum,
                                 &error) != MONAD_OK ||
      !name || !*name)
    return NULL;
  return strdup(name);
}

static Lisp named_procedure_property(Lisp procedure, const char *key,
                                     bool *found) {
  if (found)
    *found = false;
  char *name = procedure_name_copy(procedure);
  if (!name)
    return lisp_bool(0);
  for (NamedProcedureProperty *entry = named_procedure_properties; entry;
       entry = entry->next) {
    if (strcmp(entry->procedure_name, name) == 0 &&
        strcmp(entry->property_name, key ? key : "") == 0) {
      if (found)
        *found = true;
      free(name);
      return lisp_own(entry->value);
    }
  }
  free(name);
  return lisp_bool(0);
}

static void remember_named_procedure_property(Lisp procedure, const char *key,
                                              Lisp value) {
  char *name = procedure_name_copy(procedure);
  if (!name || !key) {
    free(name);
    return;
  }
  for (NamedProcedureProperty *entry = named_procedure_properties; entry;
       entry = entry->next) {
    if (strcmp(entry->procedure_name, name) == 0 &&
        strcmp(entry->property_name, key) == 0) {
      lisp_ref(&entry->value, value);
      free(name);
      return;
    }
  }
  NamedProcedureProperty *entry = calloc(1, sizeof(*entry));
  if (!entry) {
    free(name);
    return;
  }
  entry->procedure_name = name;
  entry->property_name = strdup(key);
  entry->value = lisp_own(value);
  entry->next = named_procedure_properties;
  named_procedure_properties = entry;
}

Lisp lisp_object_property(Lisp object, Lisp property) {
  bool found = false;
  const char *key = property_name(property);
  Lisp result = lisp_property(object, key, &found);
  if (found)
    return result;
  if (lisp_is_procedure(object)) {
    result = named_procedure_property(object, key, &found);
    if (found)
      return result;
  }
  if (lisp_is_symbol(object) && strcmp(key, "documentation") == 0) {
    const char *doc = glemax_monad_image_documentation(
        lisp_monad_image(), lisp_symbol_name(object));
    if (doc)
      return lisp_string(doc);
  }
  return lisp_bool(0);
}

Lisp lisp_procedure_property(Lisp procedure, Lisp property) {
  return lisp_object_property(procedure, property);
}

Lisp lisp_procedure_name(Lisp procedure) {
  char *name = lisp_proc_name(procedure);
  if (!name)
    name = procedure_name_copy(procedure);
  Lisp result = name ? lisp_symbol(name) : lisp_bool(0);
  free(name);
  return result;
}

Lisp lisp_eval_value(Lisp expression) {
  /* The persistent Monad evaluator is source-oriented.  Preserve the form
   * until the object-to-source bridge is available instead of passing an
   * editor module object as the old tree-walker's environment. */
  return lisp_own(expression);
}
Lisp lisp_c_eval_string(const char *source) {
  bool ok = lisp_batch_mode() ? lisp_monad_eval_quiet(source)
                              : lisp_monad_eval(source);
  if (!ok)
    lisp_misc_error("eval", "Monad evaluation failed", LISP_NIL);
  return lisp_own(LISP_NIL);
}
Lisp lisp_c_primitive_load(Lisp path) {
  if (!lisp_is_string(path))
    lisp_wrong_type_arg("primitive-load", 1, path);
  char *filename = lisp_to_locale_string(path);
  bool loaded = filename && lisp_load_monad_file(filename);
  if (!loaded && filename)
    fprintf(stderr,
            "glemax: skipped failed Monad module %s; continuing startup\n",
            filename);
  free(filename);
  /* Emacs-style loading is resilient: the loader already emitted the
   * source/form diagnostic and the command returns nil so callers can
   * inspect it without tearing down the editor image. */
  if (!loaded)
    return lisp_own(LISP_NIL);
  return lisp_own(LISP_NIL);
}
Lisp lisp_object_to_string(Lisp value, Lisp ignored) {
  (void)ignored;
  if (lisp_is_string(value))
    return lisp_own(value);
  char *text = lisp_write_to_string(value);
  Lisp result = lisp_string(text ? text : "");
  free(text);
  return result;
}
Lisp lisp_c_public_ref(const char *module, const char *name) {
  (void)module;
  return lisp_lookup(name, NULL);
}
Lisp lisp_procedure_documentation(Lisp procedure) {
  return lisp_object_property(procedure, lisp_symbol("documentation"));
}
void lisp_set_procedure_property_x(Lisp procedure, Lisp property, Lisp value) {
  const char *name = lisp_is_symbol(property) ? lisp_symbol_name(property)
                                              : lisp_c_string(property);
  lisp_set_property(procedure, name, value);
  remember_named_procedure_property(procedure, name, value);
}
Lisp lisp_make_hash_table(Lisp size) {
  (void)size;
  HashTable *table = calloc(1, sizeof(*table));
  if (!table)
    lisp_errorf("make-hash-table", "out of memory");
  return lisp_intern_host_ref("hash-table", table, 1);
}
Lisp lisp_hashq_ref(Lisp table, Lisp key, Lisp fallback) {
  HashTable *hash = lisp_foreign_object_ref(table, 0);
  if (!hash)
    return lisp_own(fallback);
  for (HashEntry *entry = hash->entries; entry; entry = entry->next)
    if (lisp_eq(entry->key, key))
      return lisp_own(entry->value);
  return lisp_own(fallback);
}
void lisp_hashq_set_x(Lisp table, Lisp key, Lisp value) {
  HashTable *hash = lisp_foreign_object_ref(table, 0);
  if (!hash)
    lisp_wrong_type_arg("hash-set!", 1, table);
  for (HashEntry *entry = hash->entries; entry; entry = entry->next) {
    if (lisp_eq(entry->key, key)) {
      lisp_ref(&entry->value, value);
      return;
    }
  }
  HashEntry *entry = calloc(1, sizeof(*entry));
  if (!entry)
    lisp_errorf("hash-set!", "out of memory");
  entry->key = lisp_own(key);
  entry->value = lisp_own(value);
  entry->next = hash->entries;
  hash->entries = entry;
}
Lisp lisp_hash_map_to_list(Lisp procedure, Lisp table) {
  if (!lisp_is_procedure(procedure))
    lisp_wrong_type_arg("hash-map->list", 1, procedure);
  HashTable *hash = lisp_foreign_object_ref(table, 0);
  if (!hash)
    lisp_wrong_type_arg("hash-map->list", 2, table);

  Lisp result = lisp_own(LISP_NIL);
  for (HashEntry *entry = hash->entries; entry; entry = entry->next) {
    Lisp args[] = {entry->key, entry->value};
    Lisp mapped = lisp_call(procedure, 2, args);
    Lisp next = lisp_cons(mapped, result);
    lisp_drop(&mapped);
    lisp_drop(&result);
    result = next;
  }
  return result;
}
Lisp lisp_from_uintptr_t(uintptr_t value) { return lisp_int((int64_t)value); }
Lisp lisp_gc_stats(void) { return lisp_own(LISP_NIL); }
void lisp_gc(void) {}
void lisp_c_hook_add(void *hook, void *body, void *data, int flags) {
  (void)hook;
  (void)body;
  (void)data;
  (void)flags;
}
Lisp lisp_c_catch(Lisp tag, Lisp (*body)(void *), void *data, ...) {
  (void)tag;
  va_list args;
  va_start(args, data);
  Lisp (*handler)(void *, Lisp, Lisp) =
      va_arg(args, Lisp (*)(void *, Lisp, Lisp));
  void *handler_data = va_arg(args, void *);
  va_end(args);

  ProtectedFrame frame;
  frame.previous = lisp_protected_top;
  lisp_protected_top = &frame;
  if (setjmp(frame.target) == 0) {
    Lisp result = body ? body(data) : lisp_own(LISP_NIL);
    lisp_protected_top = frame.previous;
    return result;
  }

  lisp_protected_top = frame.previous;
  Lisp key = lisp_symbol(lisp_throw_key ? lisp_throw_key : "error");
  Lisp thrown = lisp_own(lisp_throw_data);
  Lisp result =
      handler ? handler(handler_data, key, thrown) : lisp_own(LISP_NIL);
  lisp_drop(&key);
  lisp_drop(&thrown);
  lisp_take_error();
  return result;
}
Lisp lisp_internal_catch(Lisp tag, Lisp (*body)(void *), void *data, ...) {
  (void)tag;
  return body ? body(data) : lisp_own(LISP_NIL);
}
Lisp lisp_load(Lisp filename) {
  char *path = lisp_to_locale_string(filename);
  if (!lisp_load_monad_file(path))
    lisp_misc_error("load", "Monad could not load the .mon file", LISP_NIL);
  free(path);
  return lisp_own(LISP_NIL);
}

typedef struct KeepValue {
  Lisp value;
  struct KeepValue *next;
} KeepValue;
static KeepValue *kept_values;

void lisp_gc_protect_object(Lisp object) {
  if (!object)
    return;
  KeepValue *keep = calloc(1, sizeof(*keep));
  if (!keep)
    return;
  keep->value = lisp_own(object);
  keep->next = kept_values;
  kept_values = keep;
}

void lisp_gc_unprotect_object(Lisp object) {
  KeepValue **link = &kept_values;
  while (*link) {
    if ((*link)->value == object) {
      KeepValue *dead = *link;
      *link = dead->next;
      lisp_drop(&dead->value);
      free(dead);
      return;
    }
    link = &(*link)->next;
  }
}

Lisp lisp_make_foreign_object_type(Lisp name, Lisp slots,
                                   void (*finalizer)(Lisp)) {
  (void)slots;
  (void)finalizer;
  return lisp_own(name);
}

static const char *foreign_type_name(Lisp type) {
  return lisp_is_symbol(type) ? lisp_symbol_name(type) : "foreign";
}

Lisp lisp_make_foreign_object_1(Lisp type, void *slot0) {
  return lisp_intern_host_ref(foreign_type_name(type), slot0, 1);
}

Lisp lisp_make_foreign_object_2(Lisp type, void *slot0, void *slot1) {
  uint64_t generation = (uint64_t)(uintptr_t)slot1;
  if (!generation)
    generation = 1;
  return lisp_intern_host_ref(foreign_type_name(type), slot0, generation);
}

void *lisp_foreign_object_ref(Lisp object, size_t slot) {
  void *pointer = NULL;
  uint64_t generation = 0;
  const char *type_name = NULL;
  monad_error_t error = {0};
  if (monad_value_host_ref_info(object, &type_name, &pointer, &generation,
                                &error) != MONAD_OK)
    return NULL;
  return slot == 0 ? pointer : (void *)(uintptr_t)generation;
}

bool lisp_foreign_object_is_type(Lisp object, Lisp type) {
  if (!lisp_is_symbol(type) || !object ||
      monad_value_kind(object) != MONAD_VALUE_HOST_REF)
    return false;
  return lisp_is_host_ref(object, lisp_symbol_name(type));
}

void lisp_assert_foreign_object_type(Lisp type, Lisp object) {
  if (!lisp_foreign_object_is_type(object, type))
    lisp_wrong_type_arg("foreign-object", 1, object);
}

/* The dynamic object-space procedure is the only registration path.  A
 * legacy C callback is adapted at this boundary while its call sites are
 * migrated to LispPrimitive signatures. */
typedef struct LegacyContext {
  void *procedure;
  int required;
  int optional;
  int rest;
} LegacyContext;

static Lisp legacy_call(LegacyContext *ctx, size_t argc, const Lisp *argv) {
  Lisp fn_result = NULL;
  Lisp undefined = LISP_UNDEFINED;
  Lisp args[8];
  for (size_t i = 0; i < sizeof(args) / sizeof(args[0]); i++)
    args[i] = undefined;
  for (size_t i = 0; i < argc && i < sizeof(args) / sizeof(args[0]); i++)
    args[i] = argv[i];

  if (ctx->rest) {
    Lisp rest = list_from_array(
        argc > (size_t)ctx->required ? argv + ctx->required : NULL,
        argc > (size_t)ctx->required ? argc - (size_t)ctx->required : 0);
    switch (ctx->required) {
    case 0:
      fn_result = ((Lisp (*)(Lisp))ctx->procedure)(rest);
      break;
    case 1:
      fn_result = ((Lisp (*)(Lisp, Lisp))ctx->procedure)(args[0], rest);
      break;
    case 2:
      fn_result =
          ((Lisp (*)(Lisp, Lisp, Lisp))ctx->procedure)(args[0], args[1], rest);
      break;
    default:
      fn_result = lisp_own(LISP_NIL);
      break;
    }
    lisp_drop(&rest);
    return fn_result ? fn_result : lisp_own(LISP_NIL);
  }

  size_t arity = (size_t)(ctx->required + ctx->optional);
  switch (arity) {
  case 0:
    fn_result = ((Lisp (*)(void))ctx->procedure)();
    break;
  case 1:
    fn_result = ((Lisp (*)(Lisp))ctx->procedure)(args[0]);
    break;
  case 2:
    fn_result = ((Lisp (*)(Lisp, Lisp))ctx->procedure)(args[0], args[1]);
    break;
  case 3:
    fn_result =
        ((Lisp (*)(Lisp, Lisp, Lisp))ctx->procedure)(args[0], args[1], args[2]);
    break;
  case 4:
    fn_result = ((Lisp (*)(Lisp, Lisp, Lisp, Lisp))ctx->procedure)(
        args[0], args[1], args[2], args[3]);
    break;
  case 5:
    fn_result = ((Lisp (*)(Lisp, Lisp, Lisp, Lisp, Lisp))ctx->procedure)(
        args[0], args[1], args[2], args[3], args[4]);
    break;
  case 6:
    fn_result = ((Lisp (*)(Lisp, Lisp, Lisp, Lisp, Lisp, Lisp))ctx->procedure)(
        args[0], args[1], args[2], args[3], args[4], args[5]);
    break;
  case 7:
    fn_result =
        ((Lisp (*)(Lisp, Lisp, Lisp, Lisp, Lisp, Lisp, Lisp))ctx->procedure)(
            args[0], args[1], args[2], args[3], args[4], args[5], args[6]);
    break;
  case 8:
    fn_result = ((Lisp (*)(Lisp, Lisp, Lisp, Lisp, Lisp, Lisp, Lisp,
                           Lisp))ctx->procedure)(
        args[0], args[1], args[2], args[3], args[4], args[5], args[6], args[7]);
    break;
  default:
    fn_result = lisp_own(LISP_NIL);
    break;
  }
  return fn_result ? fn_result : lisp_own(LISP_NIL);
}

Lisp lisp_call_c_primitive(void *procedure, int required, int optional,
                           int rest, size_t argc, const Lisp *argv) {
  LegacyContext context = {
      .procedure = procedure,
      .required = required,
      .optional = optional,
      .rest = rest,
  };
  return legacy_call(&context, argc, argv);
}

static monad_status_t legacy_dispatch(LispSpace *space, size_t argc,
                                      Lisp const *argv, Lisp *result,
                                      void *context, monad_error_t *error) {
  (void)space;
  (void)error;
  *result = legacy_call(context, argc, argv);
  return MONAD_OK;
}

void lisp_c_define_gsubr_raw(const char *name, int required, int optional,
                             int rest, void *procedure) {
  LegacyContext *context = calloc(1, sizeof(*context));
  if (!context)
    lisp_errorf("define", "out of memory");
  context->procedure = procedure;
  context->required = required;
  context->optional = optional;
  context->rest = rest;
  size_t maximum = rest ? SIZE_MAX : (size_t)(required + optional);
  lisp_define_procedure(name, (size_t)required, maximum, legacy_dispatch,
                        context, "");
  if (!glemax_monad_image_publish_primitive(lisp_monad_image(), name, required,
                                            optional, rest, procedure))
    lisp_errorf("define", "could not publish primitive to Monad image: %s",
                name);
}

void lisp_c_define_gsubr_with_source(const char *name, int required,
                                     int optional, int rest, void *procedure,
                                     const char *procedure_name,
                                     const char *source_file, int source_line) {
  lisp_c_define_gsubr_raw(name, required, optional, rest, procedure);
  Lisp symbol = lisp_c_lookup(name);
  bool bound = false;
  Lisp value = lisp_symbol_value(symbol, &bound);
  if (bound && lisp_is_procedure(value)) {
    Lisp file_key = lisp_from_locale_symbol("find-function-source-file");
    Lisp line_key = lisp_from_locale_symbol("find-function-source-line");
    Lisp function_key =
        lisp_from_locale_symbol("find-function-native-function-name");
    Lisp file = lisp_from_locale_string(source_file);
    Lisp line = lisp_from_int(source_line);
    Lisp function = lisp_from_locale_string(procedure_name);
    lisp_set_procedure_property_x(value, file_key, file);
    lisp_set_procedure_property_x(value, line_key, line);
    lisp_set_procedure_property_x(value, function_key, function);
    lisp_drop(&file_key);
    lisp_drop(&line_key);
    lisp_drop(&function_key);
    lisp_drop(&file);
    lisp_drop(&line);
    lisp_drop(&function);
  }
  lisp_drop(&value);
  lisp_drop(&symbol);
}

bool lisp_is_proc_named(Lisp proc, const char *name) {
  char *actual = lisp_proc_name(proc);
  bool match = actual && name && strcmp(actual, name) == 0;
  free(actual);
  return match;
}

monad_value_t *monad_value_for_scheme_proc(Lisp proc) {
  return proc && lisp_is_procedure(proc) ? lisp_own(proc) : NULL;
}

Lisp scheme_proc_for_monad_value(monad_value_t *value) {
  return value && lisp_is_procedure(value) ? lisp_own(value)
                                           : lisp_own(LISP_NIL);
}

void lisp_init(void) {
  if (!lisp_core_is_booted())
    lisp_core_boot(lisp_batch_mode());
  lisp_init_bindings();
}
