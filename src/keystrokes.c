#define _GNU_SOURCE
/* Unfinished key sequences: echoing them, help about them and their end.
 * See read_key_sequence and echo_now in keyboard.c of Emacs. */
#include "event_loop.h"
#include "keystrokes.h"
#include "keymaps.h"
#include "kmacro.h"
#include "frame.h"
#include "input.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "minibuf.h"
#include "overlay.h"
#include "obsidian.h"
#include "prefix_arg.h"
#include "text_input.h"
#include "which_key.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* The sequence is in the echo area, so further keys appear there at once. */
static bool echoing;

KeyChordMap *pending_keymap(void) {
  KeyChordMap *map = keymap_get_overriding();
  if (map && map->current_chord.length)
    return map;
  for (size_t i = keymap_stack_count; i > 0; i--)
    if (keymap_stack[i - 1] && keymap_stack[i - 1]->current_chord.length)
      return keymap_stack[i - 1];
  map = keychord_get_frame_local_map();
  if (map && map->current_chord.length)
    return map;
  return keymap.current_chord.length ? &keymap : NULL;
}

static bool option(const char *name) {
  Lisp value = lisp_lookup(name, NULL);
  bool on = value && !LISP_UNBOUND_P(value) && lisp_true_p(value);
  lisp_drop(&value);
  return on;
}

/// Keymaps that depend on point and on variables

/* These have the first word, the last one before the others, in this order:
 * minor-mode-map-alist, minor-mode-overriding-map-alist,
 * emulation-mode-map-alists, the `keymap' property of the text at point,
 * overriding-local-map, overriding-terminal-local-map.  They stay in the stack
 * only while a key is handled or more keys are awaited. */
static Lisp passing_maps[MAX_KEYMAP_STACK];
static size_t passing_map_count;

static void take_from_stack(KeyChordMap *map) {
  for (size_t i = keymap_stack_count; i > 0; i--)
    if (keymap_stack[i - 1] == map) {
      memmove(keymap_stack + i - 1, keymap_stack + i,
              (keymap_stack_count - i) * sizeof(*keymap_stack));
      keymap_stack[keymap_stack_count - 1] = map; /* The top one goes */
      keymap_stack_pop();
      return;
    }
}

static void remove_passing_maps(void) {
  while (passing_map_count) {
    Lisp *map = &passing_maps[--passing_map_count];
    take_from_stack(lisp_to_keymap(*map));
    lisp_drop(map);
  }
}

static void add_passing_map(Lisp value) {
  if (!lisp_is_keymap(value) || keymap_stack_count == MAX_KEYMAP_STACK ||
      passing_map_count == MAX_KEYMAP_STACK)
    return;
  KeyChordMap *map = lisp_to_keymap(value);
  for (size_t i = 0; i < keymap_stack_count; i++)
    if (keymap_stack[i] == map)
      return;
  passing_maps[passing_map_count++] = lisp_own(value);
  keymap_stack_push(map);
}

/* The keymaps of an alist (VARIABLE . KEYMAP), the first one last */
static void add_maps_of_alist(Lisp alist) {
  if (!lisp_is_cons(alist))
    return;
  add_maps_of_alist(lisp_cdr_borrowed(alist));
  Lisp entry = lisp_car_borrowed(alist);
  if (!lisp_is_cons(entry) || !lisp_is_keymap(lisp_cdr_borrowed(entry)))
    return;
  char *name = lisp_to_locale_string(lisp_car_borrowed(entry));
  if (name && option(name))
    add_passing_map(lisp_cdr_borrowed(entry));
  free(name);
}

static void add_maps_of_variable(const char *name) {
  Lisp value = lisp_lookup(name, NULL);
  if (value && !LISP_UNBOUND_P(value))
    add_maps_of_alist(value);
  lisp_drop(&value);
}

/* Each element is an alist, or a variable with one. */
static void add_maps_of_emulation(Lisp alists) {
  if (!lisp_is_cons(alists))
    return;
  add_maps_of_emulation(lisp_cdr_borrowed(alists));
  Lisp alist = lisp_car_borrowed(alists);
  if (lisp_is_cons(alist)) {
    add_maps_of_alist(alist);
  } else if (lisp_is_symbol(alist)) {
    char *name = lisp_to_locale_string(alist);
    if (name)
      add_maps_of_variable(name);
    free(name);
  }
}

/* A keymap, or a list of them of which the first has the first word */
static void add_overriding(Lisp value) {
  if (lisp_is_cons(value)) {
    add_overriding(lisp_cdr_borrowed(value));
    add_passing_map(lisp_car_borrowed(value));
  } else {
    add_passing_map(value);
  }
}

static void add_overriding_variable(const char *name) {
  Lisp value = lisp_lookup(name, NULL);
  if (value && !LISP_UNBOUND_P(value))
    add_overriding(value);
  lisp_drop(&value);
}

static void add_passing_maps(void) {
  static Lisp name;
  if (!current_buffer)
    return;
  add_maps_of_variable("minor-mode-map-alist");
  add_maps_of_variable("minor-mode-overriding-map-alist");
  Lisp emulation = lisp_lookup("emulation-mode-map-alists", NULL);
  if (emulation && !LISP_UNBOUND_P(emulation))
    add_maps_of_emulation(emulation);
  lisp_drop(&emulation);
  add_passing_map(char_property_at(current_buffer, current_buffer->pt,
                                   lisp_cached_symbol(&name, "keymap")));
  if (selected_frame && selected_frame->wm.minibuffer_window &&
      current_buffer == selected_frame->wm.minibuffer_window->buffer) {
    Lisp maps = lisp_call_named("minibuffer--keymaps", 0, NULL);
    add_overriding(maps);
    lisp_drop(&maps);
  }
  add_overriding_variable("overriding-local-map");
  add_overriding_variable("overriding-terminal-local-map");
}

void use_keymap_at_point(void) {
  if (pending_keymap())
    return;
  remove_passing_maps();
  add_passing_maps();
}

bool dispatch_key(int key, int action, int modifiers) {
  bool handled = keychord_process_key_with_stack(key, action, modifiers);
  if (!pending_keymap())
    remove_passing_maps();
  return handled;
}

void forget_pending_keys(void) {
  for (KeyChordMap *map; (map = pending_keymap());)
    keychord_reset_state(map);
  echoing = false;
}

bool keychord_has_prefix(const KeyChord *chord, const KeyChord *prefix) {
  if (chord->length <= prefix->length)
    return false;
  for (size_t i = 0; i < prefix->length; i++)
    if (chord->keys[i] != prefix->keys[i] || chord->mods[i] != prefix->mods[i])
      return false;
  return true;
}

char *keychord_notation(const KeyChord *chord) {
  char text[512] = "";
  size_t used = 0;
  for (size_t i = 0; i < chord->length && used < sizeof(text); i++)
    used += (size_t)snprintf(text + used, sizeof(text) - used, "%s%s",
                             i ? " " : "",
                             key_to_notation(chord->keys[i], chord->mods[i]));
  return strdup(text);
}

char *key_sequence_description(const char *keys, bool dash) {
  PrefixArg argument = prefix_arg_prepared();
  char text[640] = "";
  size_t used = 0;
  if (argument.kind == PREFIX_REPEAT)
    for (int left = argument.value; left >= 4 && used < 60; left /= 4)
      used += (size_t)sprintf(text + used, "%sC-u", used ? " " : "");
  else if (argument.kind == PREFIX_MINUS)
    used += (size_t)sprintf(text, "C-u -");
  else if (argument.kind == PREFIX_NUMBER)
    used += (size_t)sprintf(text, "C-u %d", argument.value);
  snprintf(text + used, sizeof(text) - used, "%s%s%s", used ? " " : "", keys,
           dash && *keys ? "-" : "");
  return strdup(text);
}


static bool is_help_key(const KeyChord *chord, size_t at) {
  return chord->keys[at] == KEY_H && chord->mods[at] == MOD_CONTROL;
}

typedef enum { UNBOUND, RUNS_COMMAND, STARTS_LONGER } Meaning;

static Meaning meaning(const KeyChordMap *map, const KeyChord *chord) {
  Meaning found = UNBOUND;
  for (size_t i = 0; i < map->count; i++) {
    const KeyChord *bound = &map->bindings[i].chord;
    if (keychord_has_prefix(bound, chord)) {
      found = STARTS_LONGER;
    } else if (bound->length == chord->length) {
      KeyChord start = *chord;
      start.length--;
      if (keychord_has_prefix(bound, &start) &&
          bound->keys[start.length] == chord->keys[start.length] &&
          bound->mods[start.length] == chord->mods[start.length])
        return RUNS_COMMAND;
    }
  }
  return found;
}

/* A sequence that starts in one keymap may go on in one below it, when CHORD
 * is nothing in MAP: `C-c' in that of a minor mode and in the global one. */
static KeyChordMap *continue_below(KeyChordMap *map, const KeyChord *chord) {
  KeyChordMap *maps[MAX_KEYMAP_STACK + 3];
  size_t count = 0;
  maps[count++] = keymap_get_overriding();
  for (size_t i = keymap_stack_count; i > 0; i--)
    maps[count++] = keymap_stack[i - 1];
  maps[count++] = keychord_get_frame_local_map();
  maps[count++] = &keymap;
  size_t at = 0;
  while (at < count && maps[at] != map)
    at++;
  for (at++; at < count; at++)
    if (maps[at] && meaning(maps[at], chord) != UNBOUND) {
      KeyChord typed = map->current_chord;
      double when = map->last_key_time;
      keychord_reset_state(map);
      maps[at]->current_chord = typed;
      maps[at]->last_key_time = when;
      return maps[at];
    }
  return NULL;
}

static KeyChord with_help_key(KeyChord chord) {
  if (chord.length == sizeof(chord.keys) / sizeof(*chord.keys))
    return (KeyChord){0};
  chord.keys[chord.length] = KEY_H;
  chord.mods[chord.length++] = MOD_CONTROL;
  return chord;
}

static void echo_keys(const KeyChordMap *map, const KeyChord *chord) {
  char *keys = keychord_notation(chord), *text = NULL;
  if (chord->length == 1 && is_help_key(chord, 0)) {
    char *so_far = key_sequence_description(keys, false);
    if (asprintf(&text, "%s (Type ? for further options)", so_far) >= 0) {
      size_t start = strlen(so_far) + 7;
      echo_message(text);
      echo_message_face(start, start + 1, "help-key-binding");
    }
    free(so_far);
  } else {
    char *so_far = key_sequence_description(keys, true);
    KeyChord help = with_help_key(*chord);
    bool offer = option("echo-keystrokes-help") && help.length &&
                 meaning(map, &help) == UNBOUND;
    if (asprintf(&text, "%s%s", so_far, offer ? " (C-h for help)" : "") >= 0) {
      size_t start = strlen(so_far) + 2;
      echo_message(text);
      if (offer)
        echo_message_face(start, start + 3, "help-key-binding");
    }
    free(so_far);
  }
  free(text);
  free(keys);
  echoing = true;
}

bool echo_keystrokes_tick(void) {
  KeyChordMap *map = pending_keymap();
  if (!map) {
    echoing = false;
    return false;
  }
  if (echoing || which_key_visible())
    return false;
  Lisp value = lisp_lookup("echo-keystrokes", NULL);
  double delay = value && lisp_is_number(value) ? lisp_to_double(value) : 0.0;
  lisp_drop(&value);
  if (delay <= 0.0)
    return false;
  double left = delay - lisp_idle_seconds();
  if (left > 0.0) {
    timers_due_at(getTime() + left);
    return false;
  }
  echo_keys(map, &map->current_chord);
  return true;
}

static void undefined_key(const KeyChord *chord) {
  char *keys = keychord_notation(chord);
  forget_pending_keys();
  which_key_hide();
  prefix_arg_prepare((PrefixArg){0});
  message("%s is undefined", keys);
  free(keys);
}

static bool handle_key(int key, int action, int modifiers) {
  if (action == RELEASE || (key >= KEY_LEFT_SHIFT && key <= KEY_RIGHT_SUPER))
    return false;
  /* What RET opened must not get the repeats of that RET: in Dired they would
   * visit a file, and in a file add lines. */
  static const Buffer *pressed_in;
  if (action == PRESS)
    pressed_in = current_buffer;
  else if ((key == KEY_ENTER || key == KEY_KP_ENTER) &&
           pressed_in != current_buffer)
    return true;
  const KeyChord typed = {.keys = {key}, .mods = {modifiers}, .length = 1};
  if (which_key_reads_key()) {
    if (action == PRESS)
      which_key_read_key(key_to_notation(key, modifiers));
    return true;
  }
  KeyChordMap *map = pending_keymap();
  if (!map) {
    if (action == PRESS && is_help_key(&typed, 0) && which_key_pages_by_hand()) {
      which_key_ask();
      return true;
    }
    /* A key sequence may start here, and it is activity like any command. */
    lisp_note_activity();
    echoing = false;
    return false;
  }
  if (action != PRESS)
    return true;
  lisp_note_activity();
  map->last_key_time = getTime(); /* Emacs waits forever for the next key */

  KeyChord chord = map->current_chord;
  const size_t longest = sizeof(chord.keys) / sizeof(*chord.keys);
  if (chord.length < longest) {
    chord.keys[chord.length] = key;
    chord.mods[chord.length++] = modifiers;
    Meaning means = meaning(map, &chord);
    KeyChordMap *below = means == UNBOUND ? continue_below(map, &chord) : NULL;
    if (below)
      means = meaning(map = below, &chord);
    if (means == STARTS_LONGER && echoing)
      echo_keys(map, &chord);
    if (means != UNBOUND)
      return false;
  }
  if (is_help_key(&typed, 0))
    which_key_help();
  else
    undefined_key(&chord);
  return true;
}

/* The command loop isn't running: a Lisp error has nowhere else to go. */
enum { RECENT_KEYS = 300 };
static struct {
  int key, modifiers;
} recent_keys[RECENT_KEYS];
static size_t recent_key_count;

static void note_recent_key(int key, int modifiers) {
  size_t slot = recent_key_count++ % RECENT_KEYS;
  recent_keys[slot].key = key;
  recent_keys[slot].modifiers = modifiers;
}

/* (recent-keys): descriptions of the last keys, the oldest first */
static Lisp lisp_recent_keys(void) {
  Lisp keys = LISP_NIL;
  size_t oldest =
      recent_key_count > RECENT_KEYS ? recent_key_count - RECENT_KEYS : 0;
  for (size_t i = recent_key_count; i-- > oldest;)
    keys = lisp_cons(
        lisp_string(key_to_notation(recent_keys[i % RECENT_KEYS].key,
                                    recent_keys[i % RECENT_KEYS].modifiers)),
        keys);
  return keys;
}

static bool intercept_key(int key, int action, int modifiers) {
  /* Every key comes here first; not every one through `dispatch_key'. */
  if (!pending_keymap()) {
    remove_passing_maps();
    if (action != RELEASE)
      add_passing_maps();
  }
  if (action != RELEASE && !(key >= KEY_LEFT_SHIFT && key <= KEY_RIGHT_SUPER)) {
    if (kmacro_repeat_key(key, modifiers))
      return true;
    note_recent_key(recorded_key(key), modifiers);
    kmacro_record(recorded_key(key), modifiers, !pending_keymap());
  }
  volatile bool taken = true;
  LISP_PROTECT(
      frame, { taken = handle_key(key, action, modifiers); },
      {
        forget_pending_keys();
        char *error = lisp_take_error();
        message("%s", error ? error : "Error");
        free(error);
      });
  return taken;
}

void init_keystroke_bindings(void) {
  lisp_c_define_gsubr("recent-keys", 0, 0, 0, lisp_recent_keys);
}

void init_keystrokes(void) { register_raw_key_interceptor(intercept_key); }
