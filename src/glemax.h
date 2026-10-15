#pragma once

#include <signal.h>
#include <stdbool.h>

extern volatile sig_atomic_t should_quit;

// --batch / --script: no display, no GPU, no init file; stdout belongs to the
// running script.  Checked by every subsystem that owns a GPU or display
// dependency so the batch path can skip or reroute it.
extern bool batch_mode;

// Exit status requested through (kill-emacs CODE); 0 unless given.
extern int batch_exit_code;

void init_glemax_bindings(void);

/* Render every live native frame once.  The minibuffer uses this in its
 * nested recursive edit so M-x does not starve the other frames. */
bool glemax_render_frames_once(void);
