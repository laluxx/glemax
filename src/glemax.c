#include "glemax.h"
#include "lisp.h"

volatile sig_atomic_t should_quit = false;
bool batch_mode = false;
int batch_exit_code = 0;

static Lisp lisp_kill_glemax(void) {
  should_quit = true;
  return LISP_T;
}

// Emacs semantic: (kill-emacs &optional EXIT-CODE) — in batch the pipeline
// stops processing and the process exits with EXIT-CODE (default 0).
static Lisp lisp_kill_emacs(Lisp code) {
  if (!LISP_UNBOUND_P(code) && lisp_is_true(lisp_integer_p(code)))
    batch_exit_code = lisp_to_int(code);
  should_quit = true;
  return LISP_UNSPECIFIED;
}

void init_glemax_bindings(void) {
  lisp_c_define_gsubr("kill-glemax", 0, 0, 0, lisp_kill_glemax);
  lisp_c_define_gsubr("kill-emacs", 0, 1, 0, lisp_kill_emacs);
}
