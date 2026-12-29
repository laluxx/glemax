#pragma once

#include <stdbool.h>
#include <stddef.h>

typedef struct Buffer Buffer;

/* The life of a buffer that visits a file. */

/* The buffer has now what its file has. */
void visit_note_file_time(Buffer *buffer);
/* Has something else changed the file since then? */
bool visit_file_changed(const Buffer *buffer);

/* Save BUFFER as `save-buffer' does: with hooks, a backup and a final newline
 * if they are wanted.  False when that fails: ERROR says why. */
bool visit_save(Buffer *buffer, char *error, size_t size);

/* Ask everyone who may object to the end of BUFFER, whose hook then runs. */
bool visit_may_kill(Buffer *buffer);

void save_buffer(void);
