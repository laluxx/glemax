#pragma once
#include "buffer.h"

/* Is a position in a comment or a string, and how deep in parentheses. */
typedef struct SyntaxState {
  long depth;
  long open;          /* The innermost open parenthesis, or -1 */
  uint32_t string;    /* What ends the string it is in, or 0 */
  bool comment, block; /* In a comment, one that does not end with its line */
  long start;         /* Of that string or comment, or -1 */
} SyntaxState;

SyntaxState syntax_state_at(Buffer *buffer, size_t position);

void init_syntax_state_bindings(void);
