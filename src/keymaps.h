#pragma once
#include "buffer.h"
#include "function_keys.h"
#include "lisp.h"

/* The command a key binding's DEFINITION means: itself, or the function a
 * symbol names, which may be defined later.  Owned. */
Lisp keymap_definition_command(Lisp definition);

/* The binding NOTATION has in the keymaps now in effect, or NULL. */
KeyChordBinding *lisp_active_key_binding(const char *notation);

/* The name of the command BINDING runs, or NULL; malloc'd. */
char *binding_command_text(KeyChordBinding *binding);

Lisp keymap_to_lisp(KeyChordMap *map); // Borrowed
KeyChordMap *lisp_to_keymap(Lisp obj);
bool lisp_is_keymap(Lisp object);

/* COMMAND only stands for one that was not defined when a key was bound. */
bool keymap_command_is_later(Lisp command);

/* KEY, a string or vector of Emacs, as `kbd' reads it, or NULL if it cannot be
 * pressed here; owned. */
Lisp keymap_key_notation(Lisp key);

/* MAP goes away. */
void keymap_forget_remaps(const KeyChordMap *map);

void init_keymaps(void);
