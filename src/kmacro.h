#pragma once
#include <stdbool.h>

/* Keyboard macros: keys are recorded where they arrive and played back through
 * the same path, so commands, the minibuffer and `read-key' all get them. */

bool kmacro_recording(void);
bool kmacro_executing(void);
void kmacro_record(int key, int modifiers, bool starts_sequence);
/* Give the editor the next key of the macro being executed, if any. */
bool kmacro_feed(void);
void kmacro_abort(void); /* A command failed */
/* The key typed after a command that said it repeats on that key. */
bool kmacro_repeat_key(int key, int modifiers);

void init_kmacro_bindings(void);
