#pragma once
#include "buffer.h"

typedef enum { SCAN_FOUND, SCAN_NOTHING, SCAN_UNBALANCED, SCAN_ENDS } ScanStatus;

typedef struct {
  ScanStatus status;
  size_t position;   /* If found */
  size_t start, end; /* Else what is wrong, for `scan-error' */
} Scan;

/* From FROM, scan over COUNT lists, or sexps if SEXPS, until DEPTH levels
 * further out; backward if COUNT is negative.  As scan_lists in Emacs. */
Scan scan_lists(Buffer *buffer, size_t from, int64_t count, int64_t depth,
                bool sexps);

/* What \s in a regexp calls the syntax of each ASCII character in BUFFER. */
void syntax_designators(Buffer *buffer, char table[128]);

void init_sexp_bindings(void);
