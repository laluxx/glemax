#pragma once
#include <stdbool.h>
#include <stddef.h>

/* Regular expressions in the syntax of Emacs, over UTF-8 text. */

enum { REGEXP_GROUPS = 32 };

typedef struct Regexp Regexp;

typedef struct {
  const char *text;
  size_t length;
  size_t point; /* What \= matches at */
} RegexpText;

/* The bytes [start, end) that a group matched; REGEXP_UNSET for none. */
typedef struct {
  size_t start[REGEXP_GROUPS], end[REGEXP_GROUPS];
  int count;
} RegexpMatch;
#define REGEXP_UNSET ((size_t)-1)

typedef enum { REGEXP_FAIL, REGEXP_FOUND, REGEXP_TOO_COMPLEX } RegexpResult;

/* Use TABLE, the designator of the syntax of each ASCII character, for what
 * is compiled and matched from now on. */
void regexp_set_syntax(const char table[128]);

/* PATTERN compiled, or NULL and why in *ERROR.  A LITERAL one has no special
 * characters.  Recently used ones are kept, so nobody frees the result. */
const Regexp *regexp_compile(const char *pattern, size_t length, bool fold,
                             bool literal, const char **error);

/* Match at byte AT exactly, without using text from byte STOP on. */
RegexpResult regexp_match(const Regexp *regexp, const RegexpText *text,
                          size_t at, size_t stop, RegexpMatch *match);

/* The first match that begins in [from, stop], or going backward from FROM
 * down to STOP, the first that also ends by FROM. */
RegexpResult regexp_search(const Regexp *regexp, const RegexpText *text,
                           size_t from, size_t stop, bool backward,
                           RegexpMatch *match);
