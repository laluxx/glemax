#include "keystrokes.h"
#include "text_input.h"
#include "input.h"
#include "obsidian.h"
#include "rope.h"
#include <GLFW/glfw3.h>
#include <string.h>
#include "function_keys.h"

static uint32_t typed; /* The character that TYPED_KEY stands for */
static bool attached;  /* A window delivers what is typed */
static bool ready;     /* The next key is one that this file gives */
static int last_action = PRESS;

static const char *encoded(uint32_t character) {
  static char text[5];
  text[utf8_encode(character, text)] = '\0';
  return text;
}

const char *typed_text(void) { return typed ? encoded(typed) : TYPED_KEY_NAME; }

int recorded_key(int key) {
  return key == TYPED_KEY ? TEXT_KEYS + (int)typed : key;
}

const char *text_of_key(int key) {
  return key == TYPED_KEY   ? typed_text()
         : key >= TEXT_KEYS ? encoded((uint32_t)(key - TEXT_KEYS))
                            : NULL;
}

static bool key_for(uint32_t character, KeyChord *chord) {
  char name[] = {(char)character, '\0'};
  return character < 128 &&
         parse_keychord_notation(character == ' ' ? "SPC" : name, chord) &&
         chord->length == 1;
}

bool send_key(int key, int action, int modifiers) {
  ready = true;
  bool handled = dispatch_key(key, action, modifiers);
  ready = false;
  return handled;
}

void process_key(int key, int modifiers) {
  send_key(key, last_action, modifiers);
}

void type_character(uint32_t character, int modifiers) {
  modifiers &= MOD_CONTROL | MOD_ALT | MOD_SUPER;
  KeyChord chord;
  if (key_for(character, &chord)) {
    process_key(chord.keys[0], chord.mods[0] | modifiers);
  } else if (character >= 160 && !modifiers) {
    uint32_t outer = typed;
    typed = character;
    process_key(TYPED_KEY, 0);
    typed = outer;
  }
}

static bool prints(int key) {
  return (key >= GLFW_KEY_SPACE && key <= GLFW_KEY_GRAVE_ACCENT) ||
         key == GLFW_KEY_WORLD_1 || key == GLFW_KEY_WORLD_2;
}

/* Leave a printing key to the character it types, which follows at once: only
 * that knows about the layout, Caps Lock, AltGr and dead keys.  Control may
 * leave none, so find the key by its name then. */
static bool intercept(int key, int action, int modifiers) {
  if (ready) {
    ready = false; /* A command may read more keys. */
    return false;
  }
  if (!attached || action == RELEASE || !prints(key))
    return false;
  last_action = action;
  if (!(modifiers & MOD_CONTROL))
    return key != GLFW_KEY_SPACE || !(modifiers & MOD_ALT);
  const char *name = glfwGetKeyName(key, 0);
  KeyChord chord;
  if (!name || !name[0] || name[1] || !key_for((unsigned char)*name, &chord))
    return false;
  process_key(chord.keys[0], chord.mods[0] | modifiers);
  return true;
}

static void typed_in(GLFWwindow *window, unsigned int character,
                     int modifiers) {
  extern ObsWindow *s_event_window; /* Obsidian's; set while keys run */
  if ((modifiers & MOD_CONTROL) || (character == ' ' && modifiers & MOD_ALT))
    return; /* The key ran already. */
  s_event_window = obs_window_from_glfw(window);
  type_character(character, modifiers);
  s_event_window = NULL;
}

void text_input_attach(GLFWwindow *window) {
  if (!window)
    return;
  glfwSetCharModsCallback(window, typed_in);
  attached = true;
}

void init_text_input(void) { register_raw_key_interceptor(intercept); }
