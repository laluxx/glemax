#pragma once
#include "buffer.h"

/* Highlighting by Lisp functions, of text as it comes into view.
 *
 * Buffer->fontified has the functions of `jit-lock-register' and what text they
 * have seen.  An edit makes its lines unseen again. */

/* Before the windows are drawn */
void fontify_visible_text(void);
/* Text has changed at POSITION. */
void fontify_note_edit(Buffer *buffer, size_t position, size_t deleted,
                       size_t inserted);
void fontify_forget(Buffer *buffer);

void init_fontify_bindings(void);
