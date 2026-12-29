#pragma once
#include "buffer.h"
#include <stdint.h>

/* The syntax of the text of a buffer, by the language of its comments. */

typedef enum { STANDARD, LISP_LIKE, C_LIKE, HASH_LIKE } Language;

typedef enum {
  PUNCTUATION,
  WORD, /* Also the constituents of symbols */
  PREFIX,
  OPEN,
  CLOSE,
  STRING,
  ESCAPE,
  COMMENT,     /* Starts one that ends with the line */
  LINE_END,    /* May end such a comment */
} Class;

typedef struct {
  const rope_t *text;
  size_t start, end;
  Language language;
  bool monad; /* Lisp-like with braces, and characters as 'x' */
  bool quotes; /* ' delimits strings */
} Syntax;

Syntax syntax_of(Buffer *buffer);
uint32_t syntax_at(const Syntax *syntax, size_t position);
Class syntax_class(const Syntax *syntax, uint32_t c);
bool syntax_quoted(const Syntax *syntax, size_t position);
bool syntax_line_comment_at(const Syntax *syntax, size_t position);
bool syntax_block_comment_at(const Syntax *syntax, size_t position);
size_t syntax_character_at(const Syntax *syntax, size_t position);
size_t syntax_string_end(const Syntax *syntax, size_t position);
size_t syntax_comment_end(const Syntax *syntax, size_t position, bool block);
size_t syntax_line_comment_start(const Syntax *syntax, size_t position);
size_t syntax_block_comment_start(const Syntax *syntax, size_t end);
