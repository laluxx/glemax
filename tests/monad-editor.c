#include "lisp_internal.h"
#include "monad_editor.h"

#include <assert.h>

int main(void) {
    lisp_core_boot(true);

    MonadEditorState state = {0};
    init_glemax_monad_bindings(&state);

    bool found = false;
    Lisp command = lisp_lookup("kill-glemax", &found);
    assert(found);
    Lisp interactive = lisp_string("");
    lisp_set_property(command, "interactive-spec", interactive);
    lisp_drop(&interactive);
    Lisp command_names = lisp_command_names();
    assert(lisp_is_pair(command_names));
    lisp_drop(&command_names);
    lisp_drop(&command);

    Lisp result = lisp_call_named("kill-glemax", 0, NULL);
    assert(lisp_true_p(result));
    lisp_drop(&result);
    assert(state.should_quit);

    state.should_quit = false;
    Lisp code = lisp_int(17);
    const Lisp argv[] = {code};
    result = lisp_call_named("kill-emacs", 1, argv);
    assert(lisp_nil_p(result));
    lisp_drop(&result);
    lisp_drop(&code);
    assert(state.should_quit);
    assert(state.batch_exit_code == 17);

    assert(lisp_monad_eval(
        "(define (image-command-add x y) (+ x y))"));
    assert(lisp_monad_eval("(image-command-add 20 22)"));
    assert(lisp_monad_eval("(image-command-add 20 22)"));

    lisp_core_shutdown();
    return 0;
}
