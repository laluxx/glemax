#pragma once
#include <monad/embed.h>
#include <stdbool.h>

typedef enum {
    GLEMAX_COMPLETION_TRY,
    GLEMAX_COMPLETION_ALL,
    GLEMAX_COMPLETION_TEST
} GlemaxCompletionAction;

/* Borrowed inputs, owned result. Pure object-space API: no editor, compiler,
 * renderer, or name lookup in candidate scans. ASCII case folding only. */
monad_status_t glemax_completion(
    monad_object_space_t *space, GlemaxCompletionAction action,
    monad_value_t *string, monad_value_t *collection, monad_value_t *predicate,
    bool ignore_case, monad_value_t **result, monad_error_t *error);
