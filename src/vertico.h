#pragma once
#include "lisp.h"
#include <stdbool.h>
#include <stddef.h>

/* Vertical interactive completion: the state behind lisp/vertico.mon.
 *
 * This side computes the candidates for the minibuffer input and tracks the
 * selection; the renderer, a Lisp function, draws them under the input. */

/* What the current minibuffer read completes. */
typedef struct MinibufferCompletion {
  Lisp collection;       // Borrowed; NULL or nil when there is no completion
  Lisp history;          // Borrowed history symbol
  const char *directory; // Base directory while reading a file name, or NULL
  const char *initial;   // Default value, offered first, or NULL
  bool requires_match;
} MinibufferCompletion;

const MinibufferCompletion *minibuffer_completion(void);
/* Owned list of the candidates matching INPUT as a prefix. */
Lisp minibuffer_completion_matches(const char *input);
bool minibuffer_completion_test(const char *input);

bool vertico_active(void);
/* Forget everything at the start and end of a minibuffer read. */
void vertico_reset(void);
/* Remove the candidates from the minibuffer text, or put them back. */
void vertico_clear(void);
void vertico_render(void);
/* Number of characters before the candidate list. */
size_t vertico_input_end(size_t buffer_length);

/* Index -1 selects the input itself. */
int vertico_index(void);
int vertico_total(void);
void vertico_goto(int index);
void vertico_next(int count);
/* Owned input that the selection stands for, or NULL for the input itself. */
char *vertico_candidate(void);
/* The same, taking the first candidate when the input is selected. */
char *vertico_insertion(void);

/* Install the Lisp renderer; nil turns Vertico off. */
bool vertico_set_renderer(Lisp function);
