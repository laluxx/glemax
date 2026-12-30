/* util.h - small dependency-free helpers shared across the editor.
 *
 * Deliberately tiny: only put something here when at least two unrelated
 * subsystems need it and neither owns the concept. */

#pragma once

#include <stddef.h>

/* Read an entire file into a NUL-terminated malloc'd buffer.  The returned
 * length excludes the terminator; *out_len may be NULL.  Returns NULL (and
 * does not touch *out_len) when the file cannot be opened, sized or read.
 * The caller frees the buffer. */
char *read_entire_file(const char *path, size_t *out_len);

/* A character 0 would end a C string.  In buffers and strings it is written
 * "\xC0\x80" instead, which decodes to 0 but has no zero byte.  These convert
 * what comes from files and processes, and what goes there.  The first may
 * move *TEXT, which is allocated; the second works in place. */
size_t hide_zeros(char **text, size_t length);
size_t show_zeros(char *text, size_t length);
