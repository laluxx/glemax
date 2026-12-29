#pragma once
#include <stdbool.h>
#include <stdint.h>

/* What the keyboard types beyond the ASCII characters of a US keyboard: other
 * layouts, compose and dead keys, input methods.
 *
 * Obsidian's keymaps know keys by their place on a US keyboard.  A character
 * they have no key for goes through them as TYPED_KEY, which is bound to
 * `self-insert-command' and the like; its notation is the character. */

enum { TYPED_KEY = 21, TEXT_KEYS = 0x1000000 };

#define TYPED_KEY_NAME "<text>"

/* KEY as macros and `view-lossage' record it: a TYPED_KEY becomes TEXT_KEYS
 * plus the character. */
int recorded_key(int key);
/* The text of a TYPED_KEY or a recorded one, or NULL for another key. */
const char *text_of_key(int key);
/* The character being typed. */
const char *typed_text(void);

/* Run what is bound to a key, whatever layout there is.  Unlike `dispatch_key',
 * which leaves a printing key to the character that the window reports next,
 * these take the key as it is: use them for keys that nobody pressed. */
bool send_key(int key, int action, int modifiers);
void process_key(int key, int modifiers);
void type_character(uint32_t character, int modifiers);

struct GLFWwindow;
void text_input_attach(struct GLFWwindow *window);
void init_text_input(void);
