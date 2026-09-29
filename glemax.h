#pragma once

#include <stdbool.h>

extern bool should_quit;

// --batch / --script: no display, no GPU, no init file; stdout belongs to the
// running script.  Checked by every subsystem that owns a GPU or display
// dependency so the batch path can skip or reroute it.
extern bool batch_mode;

// Exit status requested through (kill-emacs CODE); 0 unless given.
extern int batch_exit_code;

void init_glemax_bindings(void);
