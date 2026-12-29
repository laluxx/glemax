#pragma once
#include <stdbool.h>

/* The expansions of the Emacs Lisp files in the baked image, in a file next to
 * it, so that starting the editor does not expand them again.  HOST names the
 * executable that made them. */

/* Remember that SOURCE, the text of the file NAME, expands to PLAIN, for which
 * RAN was evaluated. */
void elisp_cache_add(const char *name, const char *source, const char *plain,
                     const char *ran);
/* Write what was remembered for the image at PATH. */
bool elisp_cache_write(const char *path, const char *host);

/* Use the expansions for the image at PATH. */
void elisp_cache_open(const char *path, const char *host);
/* The expansion of SOURCE, or NULL, and what was evaluated for it in *RAN.  Both
 * live as long as the editor. */
const char *elisp_cache_find(const char *name, const char *source,
                             const char **ran);
