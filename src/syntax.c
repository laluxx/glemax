#include "syntax.h"
#include "lisp.h"
#include "minibuf.h"
#include "lisp_internal.h"
#include "narrow.h"
#include "rope.h"
#include <string.h>
#include <wctype.h>

static Lisp local(const char *name, Buffer *buffer) {
  Lisp symbol = lisp_symbol(name);
  Lisp value = buffer_local_value(symbol, buffer);
  lisp_drop(&symbol);
  return value;
}

Syntax syntax_of(Buffer *buffer) {
  Syntax syntax = {.text = buffer->rope,
                   .start = buffer_begin(buffer),
                   .end = buffer_end(buffer)};
  Lisp comment = local("comment-start", buffer);
  if (lisp_is_string(comment)) {
    const char *start = lisp_c_string(comment);
    syntax.language = start[0] == ';'   ? LISP_LIKE
                      : start[0] == '/' ? C_LIKE
                      : start[0] == '#' ? HASH_LIKE
                                        : STANDARD;
  }
  if (minibuffer_reads_expression(buffer))
    syntax.language = LISP_LIKE;
  lisp_drop(&comment);
  Lisp mode = local("major-mode", buffer);
  const char *name = lisp_is_symbol(mode) ? lisp_symbol_name(mode) : "";
  syntax.monad = syntax.language == LISP_LIKE && strcmp(name, "scheme-mode") &&
                 strcmp(name, "emacs-lisp-mode");
  syntax.quotes =
      syntax.language == HASH_LIKE ||
      (syntax.language == C_LIKE && strncmp(name, "rust", 4) &&
       strncmp(name, "zig", 3));
  lisp_drop(&mode);
  return syntax;
}

uint32_t syntax_at(const Syntax *syntax, size_t position) {
  return position >= syntax->start && position < syntax->end
             ? rope_char_at(syntax->text, position)
             : 0;
}

Class syntax_class(const Syntax *syntax, uint32_t c) {
  if (c >= 0x80)
    return iswalnum((wint_t)c) ? WORD : PUNCTUATION;
  if ((c >= '0' && c <= '9') || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z'))
    return WORD;
  bool lisp = syntax->language == LISP_LIKE;
  switch (c) {
  case '\n':
    return LINE_END;
  case ' ':
  case '\t':
  case '\r':
  case '\f':
  case 0:
    return PUNCTUATION;
  case '(':
  case '[':
    return OPEN;
  case ')':
  case ']':
    return CLOSE;
  case '{':
    return lisp && !syntax->monad ? WORD : OPEN;
  case '}':
    return lisp && !syntax->monad ? WORD : CLOSE;
  case '"':
    return STRING;
  case '\\':
    return ESCAPE;
  case '\'':
    return lisp ? PREFIX : syntax->quotes ? STRING : PUNCTUATION;
  case ';':
    return lisp ? COMMENT : PUNCTUATION;
  case '#':
    return lisp                            ? PREFIX
           : syntax->language == HASH_LIKE ? COMMENT
                                           : PUNCTUATION;
  case '`':
  case ',':
    return lisp ? PREFIX : PUNCTUATION;
  case '@':
  case '?':
    /* Prefixes only where a sexp starts, so they don't end a symbol. */
    return lisp ? WORD : PUNCTUATION;
  case '_':
  case '$':
    return WORD;
  case '%':
    return syntax->language == STANDARD || lisp ? WORD : PUNCTUATION;
  case '&':
  case '*':
  case '+':
  case '-':
  case '/':
  case '<':
  case '=':
  case '>':
  case '|':
    return syntax->language == STANDARD || lisp ? WORD : PUNCTUATION;
  default:
    return lisp ? WORD : PUNCTUATION;
  }
}

/* Whether an odd number of escapes precedes POSITION. */
bool syntax_quoted(const Syntax *syntax, size_t position) {
  bool odd = false;
  while (position > syntax->start &&
         syntax_class(syntax, syntax_at(syntax, position - 1)) == ESCAPE) {
    odd = !odd;
    position--;
  }
  return odd;
}

bool syntax_line_comment_at(const Syntax *syntax, size_t position) {
  return syntax_class(syntax, syntax_at(syntax, position)) == COMMENT ||
         (syntax->language == C_LIKE && syntax_at(syntax, position) == '/' &&
          syntax_at(syntax, position + 1) == '/');
}

bool syntax_block_comment_at(const Syntax *syntax, size_t position) {
  return syntax->language == C_LIKE && syntax_at(syntax, position) == '/' &&
         syntax_at(syntax, position + 1) == '*';
}

/* 'x', a Monad character, which may be a delimiter.  Its length, or 0. */
size_t syntax_character_at(const Syntax *syntax, size_t position) {
  if (!syntax->monad || syntax_at(syntax, position) != '\'')
    return 0;
  uint32_t c = syntax_at(syntax, position + 1);
  if (c && c != '\\' && c != '\'' && syntax_at(syntax, position + 2) == '\'')
    return 3;
  return c == '\\' && syntax_at(syntax, position + 3) == '\'' ? 4 : 0;
}

/* The end of the string that starts at POSITION, or 0. */
size_t syntax_string_end(const Syntax *syntax, size_t position) {
  uint32_t delimiter = syntax_at(syntax, position);
  for (size_t p = position + 1; p < syntax->end; p++) {
    uint32_t c = syntax_at(syntax, p);
    if (c == delimiter)
      return p + 1;
    if (c == '\\')
      p++;
  }
  return 0;
}

size_t syntax_comment_end(const Syntax *syntax, size_t position, bool block) {
  for (size_t p = position + (block ? 2 : 1); p < syntax->end; p++)
    if (block ? syntax_at(syntax, p) == '*' && syntax_at(syntax, p + 1) == '/'
              : syntax_at(syntax, p) == '\n')
      return p + (block ? 2 : 1);
  return 0;
}

/* Where the comment that the newline at POSITION ends starts, or SIZE_MAX. */
size_t syntax_line_comment_start(const Syntax *syntax, size_t position) {
  if (syntax->language == STANDARD)
    return SIZE_MAX;
  size_t line = position;
  while (line > syntax->start && syntax_at(syntax, line - 1) != '\n')
    line--;
  for (size_t p = line; p < position; p++) {
    if (syntax_line_comment_at(syntax, p))
      return p;
    size_t end = 0;
    Class class = syntax_class(syntax, syntax_at(syntax, p));
    if (syntax_block_comment_at(syntax, p))
      end = syntax_comment_end(syntax, p, true);
    else if (class == STRING)
      end = syntax_string_end(syntax, p);
    else if (class == ESCAPE)
      end = p + 2;
    else if (syntax_character_at(syntax, p))
      end = p + syntax_character_at(syntax, p);
    if (end && end <= position)
      p = end - 1;
  }
  return SIZE_MAX;
}

size_t syntax_block_comment_start(const Syntax *syntax, size_t end) {
  for (size_t p = end - 2; p > syntax->start; p--)
    if (syntax_block_comment_at(syntax, p - 1))
      return p - 1;
  return SIZE_MAX;
}
