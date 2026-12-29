#pragma once

#include <stdbool.h>
#include <stddef.h>

typedef struct Buffer Buffer;

/* Create the directories in PATH, up to its last slash, that are missing. */
void fileio_make_parents(const char *path);

/* Persist BUF to its visited file.  On failure, returns false and writes a
 * human-readable diagnostic to ERR (when provided).  The write is atomic
 * with respect to readers: data is written to a sibling temporary file and
 * renamed into place only after a successful fsync. */
bool fileio_save_buffer(Buffer *buf, char *err, size_t err_cap);

void init_fileio_bindings(void);
