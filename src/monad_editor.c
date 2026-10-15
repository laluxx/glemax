#include "monad_editor.h"

#include "lisp.h"

#include <limits.h>

static monad_status_t command_kill_glemax(
    LispSpace *space, size_t argc, Lisp const *argv, Lisp *result,
    void *context, monad_error_t *error) {
    (void)space;
    (void)argv;
    (void)error;
    MonadEditorState *state = context;
    if (argc != 0 || !state || !result) return MONAD_ERROR_INVALID_ARGUMENT;
    state->should_quit = true;
    *result = lisp_own(LISP_T);
    return MONAD_OK;
}

static monad_status_t command_kill_emacs(
    LispSpace *space, size_t argc, Lisp const *argv, Lisp *result,
    void *context, monad_error_t *error) {
    (void)space;
    (void)error;
    MonadEditorState *state = context;
    if ((argc != 0 && argc != 1) || !state || !result)
        return MONAD_ERROR_INVALID_ARGUMENT;
    if (argc == 1) {
        int64_t code = lisp_c_int(argv[0]);
        if (code < INT_MIN || code > INT_MAX)
            return MONAD_ERROR_INVALID_ARGUMENT;
        state->batch_exit_code = (int)code;
    }
    state->should_quit = true;
    *result = lisp_own(LISP_NIL);
    return MONAD_OK;
}

void init_glemax_monad_bindings(MonadEditorState *state) {
    lisp_define_procedure(
        "kill-glemax", 0, 0, command_kill_glemax, state,
        "Stop the Glemax command loop.");
    lisp_define_procedure(
        "kill-emacs", 0, 1, command_kill_emacs, state,
        "Stop Glemax, optionally setting the batch exit code.");
}
