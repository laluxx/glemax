#include "format.h"
#include "rope.h"

#include <ctype.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct Output {
  char *text;
  size_t length, capacity;
} Output;

static void put(Output *out, const char *text, size_t length) {
  if (out->length + length + 1 > out->capacity) {
    out->capacity = (out->length + length + 1) * 2;
    out->text = realloc(out->text, out->capacity);
    if (!out->text)
      abort();
  }
  memcpy(out->text + out->length, text, length);
  out->text[out->length += length] = '\0';
}

static void put_repeated(Output *out, char character, int count) {
  while (count-- > 0)
    put(out, &character, 1);
}

/* %[N$][FLAGS][WIDTH][.PRECISION]CONVERSION */
typedef struct Directive {
  int field; // 0 when the next argument is meant
  bool minus, zero, plus, space, alternate;
  int width, precision; // Precision is -1 when absent
  char conversion;
} Directive;

static int read_number(const char **at) {
  int number = 0;
  for (; isdigit((unsigned char)**at); (*at)++)
    if (number < 100000)
      number = number * 10 + (**at - '0');
  return number;
}

/* AT follows the percent sign.  Returns what follows the directive. */
static const char *read_directive(const char *at, Directive *directive) {
  *directive = (Directive){.precision = -1};
  const char *start = at;
  int field = read_number(&at);
  if (at != start && *at == '$') {
    directive->field = field;
    at++;
  } else {
    at = start;
  }
  for (;; at++) {
    if (*at == '-')
      directive->minus = true;
    else if (*at == '0')
      directive->zero = true;
    else if (*at == '+')
      directive->plus = true;
    else if (*at == ' ')
      directive->space = true;
    else if (*at == '#')
      directive->alternate = true;
    else
      break;
  }
  directive->width = read_number(&at);
  if (*at == '.') {
    at++;
    directive->precision = read_number(&at);
  }
  directive->conversion = *at;
  return *at ? at + 1 : at;
}

/* Bytes of the first LIMIT characters of TEXT, all when LIMIT is negative. */
static size_t character_prefix(const char *text, int limit, int *characters) {
  size_t bytes = 0;
  int count = 0;
  while (text[bytes] && (limit < 0 || count < limit)) {
    bytes++;
    while (((unsigned char)text[bytes] & 0xC0) == 0x80)
      bytes++;
    count++;
  }
  *characters = count;
  return bytes;
}

static void put_text(Output *out, const Directive *directive,
                     const char *text) {
  int characters;
  size_t bytes = character_prefix(text, directive->precision, &characters);
  int padding = directive->width - characters;
  if (!directive->minus)
    put_repeated(out, ' ', padding);
  put(out, text, bytes);
  if (directive->minus)
    put_repeated(out, ' ', padding);
}

static void put_number(Output *out, const Directive *directive,
                       const char *who, Lisp value) {
  if (!lisp_is_int(value) && !lisp_is_float(value))
    lisp_errorf(who, "Format specifier doesn't match argument type");
  char specification[24], *at = specification;
  *at++ = '%';
  if (directive->minus)
    *at++ = '-';
  if (directive->zero)
    *at++ = '0';
  if (directive->plus)
    *at++ = '+';
  if (directive->space)
    *at++ = ' ';
  if (directive->alternate)
    *at++ = '#';
  strcpy(at, "*.*");
  at += 3;

  bool real = strchr("eEfFgG", directive->conversion) != NULL;
  char digits[512];
  int width = directive->width < 400 ? directive->width : 400;
  int precision = directive->precision < 100 ? directive->precision : 100;
  if (real) {
    *at++ = directive->conversion;
    *at = '\0';
    snprintf(digits, sizeof(digits), specification, width, precision,
             lisp_c_double(value));
  } else {
    long long integer = lisp_is_int(value) ? lisp_c_int(value)
                                           : (long long)lisp_c_double(value);
    /* Lisp integers have a sign in every base. */
    bool negative = integer < 0 && directive->conversion != 'd';
    if (negative)
      integer = -integer;
    strcpy(at, "ll");
    at[2] = directive->conversion;
    at[3] = '\0';
    size_t sign = negative ? 1 : 0;
    digits[0] = '-';
    snprintf(digits + sign, sizeof(digits) - sign, specification,
             negative && width > 0 ? width - 1 : width, precision, integer);
  }
  put(out, digits, strlen(digits));
}

static Lisp nth_argument(Lisp args, int index) {
  for (; index > 0 && lisp_is_cons(args); index--)
    args = lisp_cdr_borrowed(args);
  return lisp_is_cons(args) ? lisp_car_borrowed(args) : NULL;
}

static void put_directive(Output *out, const Directive *directive,
                          const char *who, Lisp value) {
  switch (directive->conversion) {
  case 's':
  case 'S': {
    char *text = directive->conversion == 'S' ? lisp_write_to_string(value)
                                              : lisp_display_to_string(value);
    put_text(out, directive, text ? text : "");
    free(text);
    return;
  }
  case 'c': {
    if (!lisp_is_int(value))
      lisp_errorf(who, "Format specifier doesn't match argument type");
    char text[5] = {0};
    text[utf8_encode((uint32_t)lisp_c_int(value), text)] = '\0';
    Directive character = *directive;
    character.precision = -1;
    put_text(out, &character, text);
    return;
  }
  default:
    put_number(out, directive, who, value);
  }
}

char *lisp_format_arguments(const char *who, Lisp format, Lisp args) {
  Output out = {0};
  put(&out, "", 0);
  int next = 0;
  for (const char *at = lisp_c_string(format); *at;) {
    size_t plain = strcspn(at, "%");
    put(&out, at, plain);
    at += plain;
    if (!*at)
      break;
    Directive directive;
    at = read_directive(at + 1, &directive);
    if (directive.conversion == '%') {
      put(&out, "%", 1);
      continue;
    }
    if (!directive.conversion || !strchr("sSdoxXceEfFgG", directive.conversion)) {
      free(out.text);
      lisp_errorf(who, "Invalid format operation %%%c", directive.conversion);
    }
    if (directive.field)
      next = directive.field - 1;
    Lisp value = nth_argument(args, next++);
    if (!value) {
      free(out.text);
      lisp_errorf(who, "Not enough arguments for format string");
    }
    put_directive(&out, &directive, who, value);
  }
  return out.text;
}
