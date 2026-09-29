#include "glemax.h"
#include <libguile.h>

bool should_quit = false;
bool batch_mode = false;
int  batch_exit_code = 0;

static SCM scm_kill_glemax(void) {
    should_quit = true;
    return SCM_BOOL_T;
}

// Emacs semantic: (kill-emacs &optional EXIT-CODE) — in batch the pipeline
// stops processing and the process exits with EXIT-CODE (default 0).
static SCM scm_kill_emacs(SCM code) {
    if (!SCM_UNBNDP(code) && scm_is_true(scm_integer_p(code)))
        batch_exit_code = scm_to_int(code);
    should_quit = true;
    return SCM_UNSPECIFIED;
}

void init_glemax_bindings(void) {
    scm_c_define_gsubr("kill-glemax", 0, 0, 0, scm_kill_glemax);
    scm_c_define_gsubr("kill-emacs", 0, 1, 0, scm_kill_emacs);
}
