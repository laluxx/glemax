#pragma once
#include "function_keys.h"
#include <stdbool.h>
#include <stddef.h>

/* An unfinished key sequence, such as C-x: the keys typed so far are the
 * `current_chord' of the keymap that takes the next one. */
KeyChordMap *pending_keymap(void); /* NULL without one */
void forget_pending_keys(void);

bool keychord_has_prefix(const KeyChord *chord, const KeyChord *prefix);
char *keychord_notation(const KeyChord *chord); /* malloc'd */

/* "C-u 5 C-x-": the prefix argument and KEYS; malloc'd. */
char *key_sequence_description(const char *keys, bool dash);

/* Show the unfinished sequence if the user paused, else ask to be called again
 * when that is due.  True if something was shown. */
bool echo_keystrokes_tick(void);

void init_keystrokes(void);
void init_keystroke_bindings(void);

/* Run what a key is bound to, first in the `keymap' property at point. */
/* Have the `keymap' property at point count until the next key. */
void use_keymap_at_point(void);
bool dispatch_key(int key, int action, int modifiers);
