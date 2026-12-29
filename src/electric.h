#pragma once

#include <stdbool.h>
#include <stdint.h>

/* What `electric-pair-mode' does.  The syntax of the buffer says what a pair
 * is, and as in Emacs a delimiter that helps the balance stays alone. */

/* Insert TEXT, the character C, TIMES times with its pair, around the active
 * region or skipping what is there already.  False if C is nothing special. */
bool electric_pair_insert(uint32_t c, const char *text, int times);

/* Is point between a pair that DEL deletes as one? */
bool electric_pair_around_point(void);

/* After RET between two delimiters, put the second one on its own line. */
void electric_pair_open_line(void);
