#pragma once
#include "buffer.h"
#include "keychords.h"
#include "lisp.h"

/* The command a key binding's DEFINITION means: itself, or the function a
 * symbol names.  Owned.  Signals an error for a symbol without one. */
Lisp keymap_definition_command(Lisp definition);

/* The binding NOTATION has in the keymaps now in effect, or NULL. */
KeyChordBinding *lisp_active_key_binding(const char *notation);

Lisp keymap_to_lisp(KeyChordMap *map); // Borrowed
KeyChordMap *lisp_to_keymap(Lisp obj);

void init_keymaps(void);
