/* Indentation of source code: Lisp as in Emacs's lisp-mode.el, languages with
 * braces much as in CC Mode, and Python. */
#define _GNU_SOURCE
#include "indent.h"
#include "marker.h"
#include "buffer.h"
#include "buffer_edit.h"
#include "edit.h"
#include "indent_forms.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "rope.h"
#include "syntax.h"
#include "undo.h"
#include <stdlib.h>
#include <string.h>
#include <wchar.h>

enum { UNCHANGED = -1 };
#define NOWHERE SIZE_MAX

typedef enum { RELATIVE, LISP, BRACES, PYTHON } Style;

/// Parsing

/* An open delimiter.  Its complete sexps are starts[first] and on. */
typedef struct {
  size_t open, first;
} Level;

typedef struct {
  Syntax syntax;
  Style style;
  bool c; /* Not merely like C */
  int offset;
  size_t at;              /* Parsed up to here */
  size_t string, comment; /* The one that AT is in */
  Level *levels;          /* The first is the top level */
  size_t depth, level_capacity;
  size_t *starts;
  size_t count, capacity;
} Parse;

static uint32_t at(const Parse *p, size_t position) {
  return syntax_at(&p->syntax, position);
}

static size_t line_of(const Parse *p, size_t position) {
  while (position > p->syntax.start && at(p, position - 1) != '\n')
    position--;
  return position;
}

static size_t blanks_after(const Parse *p, size_t position) {
  while (at(p, position) == ' ' || at(p, position) == '\t')
    position++;
  return position;
}

static size_t first_on_line(const Parse *p, size_t position) {
  return blanks_after(p, line_of(p, position));
}

static int column_of(const Parse *p, size_t position) {
  int column = 0, tab = buffer_tab_width();
  for (size_t i = line_of(p, position); i < position; i++) {
    uint32_t c = at(p, i);
    int width = c < 128 ? 1 : wcwidth((wchar_t)c);
    column = c == '\t' ? column + tab - column % tab
                       : column + (width > 0 ? width : 0);
  }
  return column;
}

static int indentation_of(const Parse *p, size_t position) {
  return column_of(p, first_on_line(p, position));
}

static bool same_line(const Parse *p, size_t a, size_t b) {
  for (size_t i = a; i < b; i++)
    if (at(p, i) == '\n')
      return false;
  return true;
}

static void add_start(Parse *p, size_t start) {
  if (p->count == p->capacity) {
    p->capacity = p->capacity ? p->capacity * 2 : 64;
    p->starts = realloc(p->starts, p->capacity * sizeof(*p->starts));
    if (!p->starts)
      abort();
  }
  p->starts[p->count++] = start;
}

static void open_level(Parse *p, size_t open) {
  if (p->depth == p->level_capacity) {
    p->level_capacity = p->level_capacity ? p->level_capacity * 2 : 16;
    p->levels = realloc(p->levels, p->level_capacity * sizeof(*p->levels));
    if (!p->levels)
      abort();
  }
  p->levels[p->depth++] = (Level){open, p->count};
}

static bool directive_at(const Parse *p, size_t position) {
  return p->c && at(p, position) == '#' &&
         first_on_line(p, position) == position;
}

static size_t directive_end(const Parse *p, size_t position) {
  while (position < p->syntax.end &&
         (at(p, position) != '\n' || at(p, position - 1) == '\\'))
    position++;
  return position;
}

static size_t string_end(const Parse *p, size_t start) {
  uint32_t quote = at(p, start);
  if (p->style != PYTHON || at(p, start + 1) != quote ||
      at(p, start + 2) != quote)
    return syntax_string_end(&p->syntax, start);
  for (size_t i = start + 3; i < p->syntax.end; i++) {
    if (at(p, i) == '\\')
      i++;
    else if (at(p, i) == quote && at(p, i + 1) == quote &&
             at(p, i + 2) == quote)
      return i + 3;
  }
  return 0;
}

static void parse_to(Parse *p, size_t target) {
  const Syntax *s = &p->syntax;
  p->string = p->comment = NOWHERE;
  while (p->at < target) {
    size_t here = p->at, end;
    bool block = syntax_block_comment_at(s, here);
    if (block || syntax_line_comment_at(s, here)) {
      end = syntax_comment_end(s, here, block);
      if (!end || end > target) {
        p->comment = here;
        return;
      }
      p->at = end;
      continue;
    }
    if (directive_at(p, here)) {
      p->at = directive_end(p, here);
      continue;
    }
    if ((end = syntax_character_at(s, here))) {
      add_start(p, here);
      p->at += end;
      continue;
    }
    switch (syntax_class(s, at(p, here))) {
    case OPEN:
      open_level(p, here);
      p->at++;
      break;
    case CLOSE:
      if (p->depth > 1) {
        Level closed = p->levels[--p->depth];
        p->count = closed.first;
        add_start(p, closed.open);
      }
      p->at++;
      break;
    case STRING:
      end = string_end(p, here);
      if (!end || end > target) {
        p->string = here;
        return;
      }
      add_start(p, here);
      p->at = end;
      break;
    case WORD:
    case ESCAPE:
      add_start(p, here);
      while (p->at < target) {
        Class class = syntax_class(s, at(p, p->at));
        if (class == ESCAPE)
          p->at++;
        else if (class != WORD && !(class == PREFIX && s->language == LISP_LIKE))
          break;
        p->at++;
      }
      break;
    default:
      p->at++;
      break;
    }
  }
}

static bool word_is(const Parse *p, size_t start, const char *word) {
  size_t length = strlen(word);
  for (size_t i = 0; i < length; i++)
    if (at(p, start + i) != (unsigned char)word[i])
      return false;
  Class after = syntax_class(&p->syntax, at(p, start + length));
  return after != WORD;
}

static bool word_among(const Parse *p, size_t start, const char *const *words) {
  for (; *words; words++)
    if (word_is(p, start, *words))
      return true;
  return false;
}
#define AMONG(p, start, ...)                                                   \
  word_among(p, start, (const char *const[]){__VA_ARGS__, NULL})

/* The start of a definition before LINE, or of the text: nothing is open
 * there, by the convention that what starts at the margin is not nested. */
static size_t outermost_start(const Parse *p, size_t line) {
  bool json = p->style == BRACES && !p->c && p->offset == 2;
  while (!json && line > p->syntax.start) {
    line = line_of(p, line - 1);
    uint32_t c = at(p, line);
    bool found = false;
    if (p->style == LISP)
      found = c == '(';
    else if (p->style == PYTHON)
      found = AMONG(p, line, "def", "class", "async");
    else if (syntax_class(&p->syntax, c) == WORD) {
      found = true;
      for (size_t i = line; found; i++) {
        uint32_t next = at(p, i);
        if (next == '\n' || !next)
          break;
        if (next == ':' && at(p, i + 1) != ':') /* A label */
          found = false;
      }
    }
    if (found)
      return line;
  }
  return p->syntax.start;
}

static int offset_option(const char *name, int otherwise) {
  Lisp value = lisp_lookup(name, NULL);
  int offset = value && lisp_is_int(value) ? lisp_c_int(value) : otherwise;
  if (value)
    lisp_drop(&value);
  return offset;
}

static bool parse_begin(Parse *p, size_t line) {
  *p = (Parse){.syntax = syntax_of(current_buffer)};
  Lisp symbol = lisp_symbol("major-mode");
  Lisp mode = buffer_local_value(symbol, current_buffer);
  const char *name = lisp_is_symbol(mode) ? lisp_symbol_name(mode) : "";
  if (p->syntax.language == LISP_LIKE) {
    p->style = LISP;
  } else if (strncmp(name, "python", 6) == 0) {
    p->style = PYTHON;
    p->offset = offset_option("python-indent-offset", 4);
  } else if (strncmp(name, "json", 4) == 0) {
    p->style = BRACES;
    p->offset = 2;
  } else if (p->syntax.language == C_LIKE) {
    p->style = BRACES;
    p->c = p->syntax.quotes;
    p->offset = p->c ? offset_option("c-basic-offset", 2) : 4;
  }
  lisp_drop(&mode);
  lisp_drop(&symbol);
  if (p->style == RELATIVE)
    return false;
  p->at = outermost_start(p, line);
  open_level(p, NOWHERE);
  return true;
}

static void parse_end(Parse *p) {
  free(p->levels);
  free(p->starts);
}

/// Lisp

static size_t with_prefixes(const Parse *p, size_t start) {
  while (start > p->syntax.start && at(p, start - 1) &&
         strchr("'`,#@", (int)(at(p, start - 1) & 0x7f)) &&
         at(p, start - 1) < 0x80 && !syntax_quoted(&p->syntax, start - 1))
    start--;
  return start;
}

/* The first sexp that starts on the line of LAST, at any depth. */
static size_t first_sexp_on_line(const Parse *p, size_t last) {
  for (size_t i = line_of(p, last); i < last; i++)
    switch (syntax_class(&p->syntax, at(p, i))) {
    case WORD:
    case OPEN:
    case STRING:
    case ESCAPE:
      return i;
    default:
      break;
    }
  return last;
}

/* How the form whose name is at START is indented, or INT_MIN. */
static int form_body(const Parse *p, size_t start, size_t limit) {
  char name[128];
  size_t length = 0;
  for (size_t i = start; i < limit && length < sizeof(name) - 1; i++) {
    uint32_t c = at(p, i);
    if (syntax_class(&p->syntax, c) != WORD || c >= 0x80)
      break;
    name[length++] = (char)c;
  }
  name[length] = '\0';
  int body = INT_MIN;
  Lisp symbol = lisp_symbol(name), key = lisp_symbol("lisp-indent-function");
  Lisp own = lisp_object_property(symbol, key);
  if (own && lisp_is_int(own))
    body = lisp_c_int(own);
  else if (own && lisp_is_symbol(own) &&
           strcmp(lisp_symbol_name(own), "defun") == 0)
    body = DEFUN;
  if (own)
    lisp_drop(&own);
  lisp_drop(&key);
  lisp_drop(&symbol);
  if (body != INT_MIN)
    return body;
  size_t low = 0, high = sizeof(indented_forms) / sizeof(*indented_forms);
  while (low < high) {
    size_t middle = (low + high) / 2;
    int order = strcmp(name, indented_forms[middle].name);
    if (!order)
      return indented_forms[middle].body;
    if (order < 0)
      high = middle;
    else
      low = middle + 1;
  }
  return INT_MIN;
}

/* Whether the innermost list is a definition of cl-flet and the like. */
static bool local_definition(const Parse *p) {
  if (p->depth < 4)
    return false;
  const Level *outer = &p->levels[p->depth - 3];
  return outer[1].first == outer->first + 1 &&
         AMONG(p, p->starts[outer->first], "cl-flet", "cl-flet*", "cl-labels",
               "cl-macrolet", "cl-symbol-macrolet");
}

/* calculate-lisp-indent and lisp-indent-function */
static int lisp_column(const Parse *p, size_t line) {
  const Level *level = &p->levels[p->depth - 1];
  if (p->string != NOWHERE)
    return UNCHANGED;
  if (p->depth == 1)
    return 0;
  const size_t *starts = p->starts + level->first;
  size_t count = p->count - level->first, open = level->open;
  if (!count)
    return column_of(p, open) + 1;
  size_t first = starts[0], last = starts[count - 1], under;
  bool one_line = same_line(p, first, last);
  if (syntax_class(&p->syntax, at(p, first)) == OPEN) {
    under = first;
  } else if (one_line) {
    uint32_t after = at(p, open + 1);
    bool blank = after == ' ' || after == '\t' || after == '\n';
    under = with_prefixes(p, count == 1 || blank ? first : starts[1]);
  } else {
    under = with_prefixes(p, first_sexp_on_line(p, last));
  }
  int normal = column_of(p, under), containing = column_of(p, open);
  if (local_definition(p))
    return same_line(p, open, last) ? containing + 2 : normal;
  Class class = syntax_class(&p->syntax, at(p, first));
  if ((class != WORD && class != ESCAPE) ||
      syntax_character_at(&p->syntax, first)) {
    size_t from = one_line ? first : first_sexp_on_line(p, last);
    return column_of(p, with_prefixes(p, from));
  }
  int body = form_body(p, first, line);
  if (body == DEFUN) {
    if (same_line(p, open, last))
      return containing + 2;
  } else if (body != INT_MIN) {
    int left = body - (int)(count - 1);
    if (left > 0)
      return body - left <= 1 ? containing + 4 : normal;
    return left == 0 && (body == 0 || containing + 2 <= normal)
               ? containing + 2
               : normal;
  }
  /* A keyword goes under the last one. */
  if (at(p, blanks_after(p, line)) == ':') {
    size_t i = count - 1;
    while (i > 0 && first_on_line(p, starts[i]) != with_prefixes(p, starts[i]) &&
           with_prefixes(p, starts[i]) != open + 1)
      i--;
    size_t keyword = with_prefixes(p, starts[i]);
    if (keyword > first && at(p, keyword) == ':')
      return column_of(p, keyword);
  }
  return normal;
}

/// Braces

/* The last character before POSITION that is code, or NOWHERE. */
static size_t code_before(const Parse *p, size_t position) {
  const Syntax *s = &p->syntax;
  while (position > s->start) {
    size_t here = position - 1;
    uint32_t c = at(p, here);
    if (c == '\n') {
      size_t comment = syntax_line_comment_start(s, here);
      position = comment != NOWHERE ? comment : here;
      size_t first = first_on_line(p, here);
      if (first < position && directive_at(p, first))
        position = first;
      continue;
    }
    if (s->language == C_LIKE && c == '/' && at(p, here - 1) == '*') {
      size_t start = syntax_block_comment_start(s, position);
      if (start != NOWHERE) {
        position = start;
        continue;
      }
    }
    if (c != ' ' && c != '\t' && c != '\f' && c != '\r')
      return here;
    position = here;
  }
  return NOWHERE;
}

/* Whether the colon at POSITION ends `case X' or a label. */
static bool label_colon(const Parse *p, size_t position) {
  size_t first = first_on_line(p, position);
  if (AMONG(p, first, "case", "default"))
    return true;
  size_t end = first;
  while (syntax_class(&p->syntax, at(p, end)) == WORD)
    end++;
  return end > first && blanks_after(p, end) == position;
}

static bool header_word(const Parse *p, size_t start) {
  return AMONG(p, start, "if", "for", "while", "switch");
}

/* Whether a statement can start after the code that ends before the sexp
 * starts[INDEX] of LEVEL, which is at POSITION. */
static bool statement_starts(const Parse *p, const Level *level, size_t index,
                             size_t position, bool commas) {
  if (index == level->first && level->open == NOWHERE)
    return true;
  size_t before = code_before(p, position);
  if (before == NOWHERE || before == level->open)
    return true;
  uint32_t c = at(p, before);
  if (c == ';' || c == '}' || c == '{' || (commas && c == ','))
    return true;
  if (c == ':')
    return p->c && label_colon(p, before);
  if (!p->c || index == level->first)
    return false;
  size_t last = p->starts[index - 1];
  if (c == ')')
    return index >= level->first + 2 && header_word(p, p->starts[index - 2]);
  return AMONG(p, last, "else", "do");
}

/* Where the statement that goes on before starts[INDEX] starts. */
static size_t statement_start(const Parse *p, const Level *level, size_t index,
                              bool commas) {
  while (index > level->first &&
         !statement_starts(p, level, index, p->starts[index], commas))
    index--;
  return index;
}

/* The indentation of the statement that the brace of LEVEL belongs to */
static int brace_indentation(const Parse *p, const Level *level) {
  size_t open = level->open;
  if (first_on_line(p, open) == open)
    return column_of(p, open);
  const Level *outer = level - 1;
  size_t index = level->first;
  size_t before = code_before(p, open);
  uint32_t c = before == NOWHERE ? 0 : at(p, before);
  if (index == outer->first || (c != ')' && syntax_class(&p->syntax, c) != WORD &&
                                statement_starts(p, outer, index, open, true)))
    return indentation_of(p, open);
  return indentation_of(
      p, p->starts[statement_start(p, outer, index - 1, true)]);
}

/* Whether the brace of LEVEL holds items, rather than statements. */
static bool initializer(const Parse *p, const Level *level) {
  if (!p->c)
    return true;
  size_t before = code_before(p, level->open);
  if (before == NOWHERE)
    return false;
  uint32_t c = at(p, before);
  if (c && c < 0x80 && strchr("=,([{", (int)c))
    return true;
  const Level *outer = level - 1;
  if (level->first == outer->first)
    return false;
  size_t last = level->first - 1;
  if (c == ')') { /* A compound literal */
    size_t cast = code_before(p, p->starts[last]);
    uint32_t b = cast == NOWHERE ? 0 : at(p, cast);
    return b && b < 0x80 && strchr("=,(&", (int)b);
  }
  for (size_t i = statement_start(p, outer, last, false); i <= last; i++)
    if (word_is(p, p->starts[i], "enum"))
      return true;
  return false;
}

static size_t text_after_open(const Parse *p, size_t open) {
  size_t text = blanks_after(p, open + 1);
  uint32_t c = at(p, text);
  return c == '\n' || !c || syntax_line_comment_at(&p->syntax, text) ||
                 syntax_block_comment_at(&p->syntax, text)
             ? NOWHERE
             : text;
}

static int comment_column(const Parse *p, size_t line) {
  if (at(p, blanks_after(p, line)) == '*')
    return column_of(p, p->comment) + 1;
  size_t above = line;
  while (above > p->comment) {
    above = line_of(p, above - 1);
    size_t text = blanks_after(p, above);
    if (at(p, text) == '\n')
      continue;
    return above <= p->comment ? column_of(p, p->comment) + 3
                               : column_of(p, text);
  }
  return UNCHANGED;
}

static int matching_if(const Parse *p, const Level *level) {
  int nested = 0;
  for (size_t i = p->count; i > level->first; i--) {
    size_t start = p->starts[i - 1];
    if (word_is(p, start, "else"))
      nested++;
    else if (word_is(p, start, "if") && nested-- == 0)
      return indentation_of(p, start);
  }
  return UNCHANGED;
}

static int braces_column(const Parse *p, size_t line) {
  if (p->comment != NOWHERE)
    return comment_column(p, line);
  if (p->string != NOWHERE)
    return UNCHANGED;
  size_t text = blanks_after(p, line);
  uint32_t c = at(p, text);
  if (directive_at(p, text))
    return 0;
  if (p->c && line >= p->syntax.start + 2 && at(p, line - 2) == '\\')
    return UNCHANGED; /* The body of a macro */
  const Level *level = &p->levels[p->depth - 1];
  size_t open = level->open, before = code_before(p, line);
  uint32_t last = before == NOWHERE ? 0 : at(p, before);
  if (open == NOWHERE) {
    bool goes_on = last && last < 0x80 && strchr("=,+-/|&?<", (int)last);
    return goes_on && c != '{' ? p->offset : 0;
  }
  size_t inside = text_after_open(p, open);
  if (at(p, open) != '{') {
    if (inside != NOWHERE)
      return column_of(p, inside);
    return indentation_of(p, open) +
           (syntax_class(&p->syntax, c) == CLOSE ? 0 : p->offset);
  }
  int outer = brace_indentation(p, level), inner = outer + p->offset;
  if (c == '}')
    return outer;
  bool items = initializer(p, level);
  if (items && inside != NOWHERE)
    return column_of(p, inside);
  if (p->c && !items) {
    if (AMONG(p, text, "case", "default"))
      return outer;
    size_t end = text;
    while (syntax_class(&p->syntax, at(p, end)) == WORD)
      end++;
    if (end > text && at(p, end) == ':' && at(p, end + 1) != ':')
      return outer;
    if (word_is(p, text, "else")) {
      int column = matching_if(p, level);
      if (column != UNCHANGED)
        return column;
    }
  }
  if (!p->c && c == '.' && last != ',' && last != '{' && p->count > level->first)
    return indentation_of(p, p->starts[statement_start(p, level, p->count - 1,
                                                       items)]) +
           p->offset;
  if (p->count == level->first || !last)
    return inner;
  if (!statement_starts(p, level, p->count, line, items)) {
    size_t start = p->starts[statement_start(p, level, p->count - 1, items)];
    return indentation_of(p, start) + p->offset;
  }
  /* The statement of an `if' and the like */
  if (p->c && (last == ')' || syntax_class(&p->syntax, last) == WORD)) {
    size_t head = p->starts[p->count - (last == ')' ? 2 : 1)];
    return indentation_of(p, head) + (c == '{' ? 0 : p->offset);
  }
  return inner;
}

/// Python

static bool starts_line(const Parse *p, size_t start) {
  for (size_t i = first_on_line(p, start); i < start; i++) {
    Class class = syntax_class(&p->syntax, at(p, i));
    if (class == CLOSE || class == WORD || class == STRING || class == OPEN)
      return false;
  }
  size_t line = line_of(p, start);
  return line == p->syntax.start || at(p, line - 2) != '\\';
}

static int python_column(const Parse *p, size_t line) {
  static const char *const blocks[] = {"def",   "class", "if",   "elif",
                                       "else",  "for",   "while", "try",
                                       "except", "with",  "async", NULL};
  if (p->string != NOWHERE)
    return UNCHANGED;
  size_t text = blanks_after(p, line);
  const Level *level = &p->levels[p->depth - 1];
  if (level->open != NOWHERE) {
    size_t inside = text_after_open(p, level->open);
    for (size_t i = p->count; i > level->first; i--)
      if (first_on_line(p, p->starts[i - 1]) == p->starts[i - 1] &&
          (inside != NOWHERE ||
           syntax_class(&p->syntax, at(p, text)) != CLOSE))
        return column_of(p, p->starts[i - 1]);
    if (inside != NOWHERE)
      return column_of(p, inside);
    int outer = indentation_of(p, level->open);
    if (syntax_class(&p->syntax, at(p, text)) == CLOSE)
      return outer;
    bool block = word_among(p, first_on_line(p, level->open), blocks);
    return outer + p->offset * (block ? 2 : 1);
  }
  for (size_t above = line; above > p->syntax.start;) {
    above = line_of(p, above - 1);
    size_t first = blanks_after(p, above);
    if (at(p, first) == '#')
      return column_of(p, first);
    if (at(p, first) != '\n')
      break;
  }
  size_t before = code_before(p, line), index = p->count;
  if (before == NOWHERE || !index)
    return 0;
  while (index > 1 && !starts_line(p, p->starts[index - 1]))
    index--;
  int column = indentation_of(p, p->starts[index - 1]);
  const char *const *openers =
      word_is(p, text, "elif")
          ? (const char *const[]){"if", "elif", NULL}
      : word_is(p, text, "else")
          ? (const char *const[]){"if",  "elif",   "for", "while",
                                  "try", "except", NULL}
      : word_is(p, text, "except")
          ? (const char *const[]){"try", "except", NULL}
      : word_is(p, text, "finally")
          ? (const char *const[]){"try", "except", "else", NULL}
          : NULL;
  int least = INT_MAX;
  for (size_t i = index; openers && i > 0; i--) {
    size_t start = p->starts[i - 1];
    if (!starts_line(p, start) || indentation_of(p, start) >= least)
      continue;
    least = indentation_of(p, start);
    if (word_among(p, first_on_line(p, start), openers))
      return least;
  }
  if (at(p, before) == '\\' || at(p, before) == ':')
    return column + p->offset;
  if (AMONG(p, first_on_line(p, p->starts[index - 1]), "return", "raise",
            "break", "continue", "pass"))
    return column > p->offset ? column - p->offset : 0;
  return column;
}

/// Lines

/* Make COLUMN the indentation of LINE.  Return the change in length. */
static ptrdiff_t set_indentation(size_t line, int column) {
  const rope_t *rope = current_buffer->rope;
  size_t end = buffer_end(current_buffer), old = line;
  while (old < end &&
         (rope_char_at(rope, old) == ' ' || rope_char_at(rope, old) == '\t'))
    old++;
  char text[1024];
  size_t length = 0;
  int left = column;
  if (lisp_get_bool("indent-tabs-mode", false))
    for (int tab = buffer_tab_width(); left >= tab && length < sizeof text;
         left -= tab)
      text[length++] = '\t';
  for (; left > 0 && length < sizeof text; left--)
    text[length++] = ' ';
  size_t same = 0;
  while (same < length && line + same < old &&
         rope_char_at(rope, line + same) == (uint32_t)text[same])
    same++;
  size_t start = line + same;
  size_t point = current_buffer->pt;
  if (old > start)
    buffer_edit_delete(current_buffer, start, old - start, USER_EDIT_FLAGS);
  if (length > same)
    buffer_edit_insert(current_buffer, start, text + same, length - same,
                       USER_EDIT_FLAGS, NULL);
  if (point >= old)
    set_point(point - (old - line) + length);
  else if (point >= line)
    set_point(line + length);
  return (ptrdiff_t)(line + length) - (ptrdiff_t)old;
}

static bool comment_stays(const Parse *p, size_t line) {
  size_t text = blanks_after(p, line);
  return p->style == LISP && at(p, text) == ';' && at(p, text + 1) == ';' &&
         at(p, text + 2) == ';';
}

static int column_for(const Parse *p, size_t line) {
  if (comment_stays(p, line))
    return UNCHANGED;
  if (p->style == LISP) {
    int column = lisp_column(p, line);
    size_t text = blanks_after(p, line);
    /* A comment with one semicolon goes at comment-column. */
    return column != UNCHANGED && !p->syntax.monad && at(p, text) == ';' &&
                   at(p, text + 1) != ';'
               ? 40
               : column;
  }
  return p->style == PYTHON ? python_column(p, line) : braces_column(p, line);
}

/* That of the line above, as indent-according-to-mode does in text */
static int relative_column(size_t line) {
  if (line <= buffer_begin(current_buffer))
    return 0;
  size_t start = line - 1;
  const rope_t *rope = current_buffer->rope;
  while (start > buffer_begin(current_buffer) &&
         rope_char_at(rope, start - 1) != '\n')
    start--;
  int column = 0, tab = buffer_tab_width();
  for (; start < line; start++) {
    uint32_t c = rope_char_at(rope, start);
    if (c == '\n')
      return 0;
    if (c != ' ' && c != '\t')
      return column;
    column = c == '\t' ? column + tab - column % tab : column + 1;
  }
  return 0;
}

static size_t line_at(size_t position) {
  while (position > buffer_begin(current_buffer) &&
         rope_char_at(current_buffer->rope, position - 1) != '\n')
    position--;
  return position;
}

static int calculated_column(size_t line) {
  Parse parse;
  if (!parse_begin(&parse, line))
    return relative_column(line);
  parse_to(&parse, line);
  int column = column_for(&parse, line);
  parse_end(&parse);
  return column;
}

static void indent_line_at(size_t position) {
  size_t line = line_at(position);
  int column = calculated_column(line);
  if (column != UNCHANGED)
    set_indentation(line, column);
}

static void indent_line_natively(void) { indent_line_at(current_buffer->pt); }

/* As indent-according-to-mode does, which asks the mode's own function. */
void indent_line_for_mode(void) {
  static Lisp variable;
  lisp_cached_symbol(&variable, "indent-line-function");
  Lisp function = lisp_variable_ref(variable);
  const char *name =
      lisp_is_symbol(function) ? lisp_symbol_name(function) : "prog-indent-line";
  if (strcmp(name, "prog-indent-line") == 0 ||
      strncmp(name, "indent-relative", 15) == 0)
    indent_line_natively();
  else
    lisp_drop(&(Lisp){lisp_call_named("indent-according-to-mode", 0, NULL)});
  lisp_drop(&function);
}

/// Electric indentation

static bool electric(void) { return lisp_get_bool("electric-indent-mode", true); }

static Style style_here(void) {
  Parse parse;
  if (!parse_begin(&parse, line_at(current_buffer->pt)))
    return RELATIVE;
  Style style = parse.style;
  parse_end(&parse);
  return style;
}

void indent_after_newline(void) {
  if (!electric() || current_buffer->read_only || !current_buffer->pt)
    return;
  Style style = style_here();
  size_t above = current_buffer->pt - 1;
  if (style == LISP || style == BRACES) {
    size_t length = buffer_end(current_buffer);
    indent_line_at(above);
    above += buffer_end(current_buffer) - length;
  }
  size_t blank = above;
  while (blank > buffer_begin(current_buffer)) {
    uint32_t c = rope_char_at(current_buffer->rope, blank - 1);
    if (c != ' ' && c != '\t')
      break;
    blank--;
  }
  if (blank < above) {
    size_t point = current_buffer->pt;
    buffer_edit_delete(current_buffer, blank, above - blank, USER_EDIT_FLAGS);
    set_point(point - (above - blank));
  }
  indent_line_for_mode();
}

void indent_after_typing(uint32_t c) {
  if (c >= 0x80 || !strchr("{}:#)]", (int)c) || !electric() ||
      current_buffer->pt == 0)
    return;
  Style style = style_here();
  if (style != BRACES && !(style == PYTHON && c == ':'))
    return;
  Parse parse;
  size_t typed = current_buffer->pt - 1, line = line_at(typed);
  parse_begin(&parse, line);
  size_t first = blanks_after(&parse, line);
  bool useful = c == ':' ? style == PYTHON
                               ? AMONG(&parse, first, "else", "elif", "except",
                                       "finally")
                               : parse.c && label_colon(&parse, typed)
                         : first == typed && (c != '#' || parse.c);
  parse_end(&parse);
  if (useful)
    indent_line_for_mode();
}

/// Lisp

static Lisp calculate_indentation(void) {
  int column = calculated_column(line_at(current_buffer->pt));
  return column == UNCHANGED ? LISP_NIL : lisp_from_int(column);
}

static Lisp indent_natively(void) {
  indent_line_natively();
  return LISP_NIL;
}

static size_t position(const char *who, int argument, Lisp value) {
  int64_t at = integer_or_marker(who, argument, value);
  return at < 0 ? 0 : (size_t)at;
}

/* Parse the text once: only white space before what is parsed changes. */
static Lisp indent_lines(Lisp start_value, Lisp end_value) {
  size_t start = position("indent-region", 1, start_value);
  size_t end = position("indent-region", 2, end_value);
  if (end > buffer_end(current_buffer))
    end = buffer_end(current_buffer);
  size_t line = line_at(start);
  Parse parse;
  bool parsed = parse_begin(&parse, line);
  while (line < end) {
    size_t after = line;
    while (after < buffer_end(current_buffer) &&
           rope_char_at(current_buffer->rope, after) != '\n')
      after++;
    int column = UNCHANGED;
    if (parsed) {
      parse.syntax.text = current_buffer->rope;
      parse.syntax.end = buffer_end(current_buffer);
      parse_to(&parse, line);
      if (blanks_after(&parse, line) < after)
        column = column_for(&parse, line);
    } else {
      column = relative_column(line);
    }
    if (column != UNCHANGED) {
      ptrdiff_t change = set_indentation(line, column);
      after = (size_t)((ptrdiff_t)after + change);
      end = (size_t)((ptrdiff_t)end + change);
    }
    line = after + 1;
  }
  if (parsed)
    parse_end(&parse);
  return LISP_NIL;
}

static Lisp electric_newline(void) {
  newline();
  indent_after_newline();
  return LISP_NIL;
}

void init_indent_bindings(void) {
  lisp_c_define_gsubr("calculate-indentation", 0, 0, 0, calculate_indentation);
  lisp_c_define_gsubr("indent-line-natively", 0, 0, 0, indent_natively);
  lisp_c_define_gsubr("indent-region--lines", 2, 0, 0, indent_lines);
  lisp_c_define_gsubr("electric-newline-and-maybe-indent", 0, 0, 0,
                      electric_newline);
  finish_command("electric-newline-and-maybe-indent", "",
                 "Insert a newline, and indent as `electric-indent-mode' says.");
}
