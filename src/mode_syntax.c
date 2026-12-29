#define _GNU_SOURCE
#include "mode_syntax.h"
#include <ctype.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/// Reading

static const char *skip_string(const char *at) {
  for (at++; *at && *at != '"'; at++)
    if (*at == '\\' && at[1])
      at++;
  return *at ? at + 1 : at;
}

static const char *skip_blank(const char *at) {
  for (;;) {
    at += strspn(at, " \t\r\n\f");
    if (*at != ';')
      return at;
    at += strcspn(at, "\n");
  }
}

/* The end of the expression at AT. */
static const char *skip_expression(const char *at) {
  while (strchr("'`,#", *at) && *at)
    at++;
  if (*at == '"')
    return skip_string(at);
  if (*at != '(' && *at != '[') {
    if (*at == '?' && at[1]) /* A character, which may be a delimiter */
      at += at[1] == '\\' && at[2] ? 3 : 2;
    else if (*at == '\\' && at[1])
      at += 2;
    return at + strcspn(at, " \t\r\n\f()[]\";");
  }
  for (at = skip_blank(at + 1); *at && *at != ')' && *at != ']';
       at = skip_blank(at)) {
    const char *end = skip_expression(at);
    if (end == at)
      return at + strlen(at);
    at = end;
  }
  return *at ? at + 1 : at;
}

typedef struct Text {
  const char *start;
  int length;
} Text;

static Text next_expression(const char **at) {
  const char *start = skip_blank(*at);
  if (!*start || *start == ')')
    return (Text){0};
  *at = skip_expression(start);
  return (Text){start, (int)(*at - start)};
}

static bool is(Text text, const char *word) {
  return text.start && (int)strlen(word) == text.length &&
         memcmp(text.start, word, (size_t)text.length) == 0;
}

/// Writing

#define SPLICE(text) (text).length, (text).start

/* The number of lines in SOURCE before END, so that they can be kept. */
static void write_lines(FILE *out, const char *start, const char *end) {
  for (; start < end; start++)
    if (*start == '\n')
      fputc('\n', out);
}

/* (define-minor-mode MODE DOC [KEYWORD VALUE]... BODY...), AT being after the
 * first word and END after the form. */
static void write_minor_mode(FILE *out, const char *at, const char *end) {
  const char *start = at;
  Text none = {"nil", 3};
  Text mode = next_expression(&at), doc = next_expression(&at);
  if (!doc.start || *doc.start != '"') {
    at = doc.start ? doc.start : at;
    doc = (Text){"\"Toggle this mode.\"", 19};
  }
  Text lighter = none, map = none, global = none, after = none;
  for (;;) {
    const char *here = at;
    Text key = next_expression(&at);
    if (!key.start || *key.start != ':') {
      at = here;
      break;
    }
    Text value = next_expression(&at);
    if (is(key, ":lighter"))
      lighter = value;
    else if (is(key, ":keymap"))
      map = value;
    else if (is(key, ":global"))
      global = value;
    else if (is(key, ":after-hook"))
      after = value;
  }
  char own_map[256];
  snprintf(own_map, sizeof(own_map), "%.*s-map", SPLICE(mode));
  fprintf(out, "(progn (defvar %.*s-hook nil \"Hook run after entering or "
               "leaving the mode.\") ",
          SPLICE(mode));
  if (!is(map, "nil") && !is(map, own_map))
    fprintf(out, "(defvar %s (minor-mode--keymap %.*s)) ", own_map,
            SPLICE(map));
  fprintf(out, "(minor-mode--register '%.*s %.*s %.*s) ", SPLICE(mode),
          SPLICE(lighter), SPLICE(global));
  fprintf(out,
          "(defun %.*s (&optional arg) %.*s "
          "(interactive (list (or current-prefix-arg 'toggle))) "
          "(let ((%.*s (minor-mode--switch '%.*s arg %.*s))) ",
          SPLICE(mode), SPLICE(doc), SPLICE(mode), SPLICE(mode),
          SPLICE(global));
  bool doc_lines = memchr(doc.start, '\n', (size_t)doc.length);
  if (!doc_lines)
    write_lines(out, start, at);
  fwrite(at, 1, (size_t)(end - 1 - at), out);
  fprintf(out, " (run-hooks '%.*s-hook) %.*s (minor-mode--report '%.*s "
               "arg %.*s) %.*s)))",
          SPLICE(mode), SPLICE(after), SPLICE(mode), SPLICE(mode),
          SPLICE(mode));
}

/* (define-globalized-minor-mode MODE LOCAL TURN-ON [KEYWORD VALUE]...) */
static void write_global_mode(FILE *out, const char *at, const char *end) {
  const char *start = at;
  Text mode = next_expression(&at), local = next_expression(&at);
  Text turn_on = next_expression(&at);
  if (!turn_on.start)
    turn_on = local;
  fprintf(out,
          "(progn (defvar %.*s-hook nil \"Hook run after entering or leaving "
          "the mode.\") (minor-mode--register '%.*s nil t) "
          "(defun %.*s (&optional arg) \"Toggle `%.*s' in all buffers.\" "
          "(interactive (list (or current-prefix-arg 'toggle))) "
          "(let ((on (minor-mode--switch '%.*s arg t))) "
          "(minor-mode--globalize '%.*s '%.*s on) (run-hooks '%.*s-hook) "
          "(minor-mode--report '%.*s arg on) on)))",
          SPLICE(mode), SPLICE(mode), SPLICE(mode), SPLICE(local),
          SPLICE(mode), SPLICE(local), SPLICE(turn_on), SPLICE(mode),
          SPLICE(mode));
  write_lines(out, start, end);
}

/// Finding them

static const char *const minor = "(define-minor-mode";
static const char *const globalized = "(define-globalized-minor-mode";

static bool starts_with(const char *at, const char *word) {
  size_t length = strlen(word);
  return strncmp(at, word, length) == 0 && isspace((unsigned char)at[length]);
}

char *expand_mode_definitions(const char *source) {
  if (!strstr(source, minor) && !strstr(source, globalized))
    return NULL;
  char *result = NULL;
  size_t size = 0;
  FILE *out = open_memstream(&result, &size);
  if (!out)
    return NULL;
  for (const char *at = source; *at;) {
    const char *end = at + 1;
    if (*at == '"')
      end = skip_string(at);
    else if (*at == ';')
      end = at + strcspn(at, "\n");
    else if (*at == '?' && at[1])
      end = skip_expression(at);
    else if (starts_with(at, minor))
      write_minor_mode(out, at + strlen(minor), end = skip_expression(at));
    else if (starts_with(at, globalized))
      write_global_mode(out, at + strlen(globalized),
                        end = skip_expression(at));
    if (!starts_with(at, minor) && !starts_with(at, globalized))
      fwrite(at, 1, (size_t)(end - at), out);
    at = end;
  }
  fclose(out);
  return result;
}
