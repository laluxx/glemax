#pragma once
#include "buffer.h"
#include <stdbool.h>
#include <stddef.h>

/* The popup of lisp/which-key.mon: the keys that can follow a prefix. */
bool which_key_visible(void);
void which_key_hide(void);

/* The help key after an unfinished sequence: page through the popup if it is
 * there, else describe the keys that can follow. */
void which_key_help(void);

/* Ask what to do with the popup; the next key is the answer. */
void which_key_ask(void);
bool which_key_reads_key(void);
void which_key_read_key(const char *notation);

/* A popup the user asked for, not one that belongs to an unfinished key
 * sequence: the help key pages through it at top level. */
bool which_key_pages_by_hand(void);

/* Run the command shown at POSITION of BUFFER, if it is the popup. */
bool which_key_run_command_at(Buffer *buffer, size_t position);

void init_which_key(void);
