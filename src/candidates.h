#pragma once
#include <stdbool.h>

/* Every word of PATTERN occurs in NAME, in any order.  A word without
 * capitals ignores case. */
bool candidate_has_words(const char *name, const char *pattern);

void init_candidates_bindings(void);
