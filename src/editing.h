#pragma once
#include "textprop.h"
#include <stdbool.h>
#include <stddef.h>

/* A piece of killed text, with its properties. */
typedef struct {
  char *text;
  size_t char_count;
  TextPropSpan *spans;
  size_t span_count;
} Kill;

/* The Nth most recent kill, counted from the one yanked last, which is where
 * the next count begins if MOVE.  Text that another program put into the
 * clipboard since the last kill counts as one.  NULL if there is none. */
const Kill *current_kill(int n, bool move);
/* Take over KILL as the newest one, or in place of that if REPLACE. */
void kill_ring_add(Kill kill, bool replace);

void yank(void);

void init_editing_bindings(void);
