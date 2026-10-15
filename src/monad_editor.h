#ifndef GLEMAX_MONAD_EDITOR_H
#define GLEMAX_MONAD_EDITOR_H

#include <stdbool.h>

typedef struct MonadEditorState {
    bool should_quit;
    int batch_exit_code;
} MonadEditorState;

/* Register the first editor-owned command slice in the Monad object space.
 * The bindings are ordinary dynamic procedures, so the same values can be
 * called by the evaluator, by named dispatch, or by Obsidian keychords. */
void init_glemax_monad_bindings(MonadEditorState *state);

#endif
