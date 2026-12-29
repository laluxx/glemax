#pragma once
/* Home, End, Page Up, F1 and the like, which Obsidian's notation of keys has no
 * names for.  Its keymaps get them as characters below 32 instead; include this
 * header last, so that notations are translated on their way in and out. */
#include "keychords.h"

/* NOTATION with the names of those keys replaced.  Good for a few more calls. */
const char *function_keys_encode(const char *notation);
/* The reverse, likewise. */
const char *function_keys_decode(const char *notation);
/* Like key_to_notation, for every key. */
const char *key_name(int key, int modifiers);
void init_function_keys(void);

#ifndef FUNCTION_KEYS_IMPLEMENTATION
#define parse_keychord_notation(notation, chord)                               \
  parse_keychord_notation(function_keys_encode(notation), chord)
#define keychord_find_binding(map, notation)                                   \
  keychord_find_binding(map, function_keys_encode(notation))
#define keychord_unbind(map, notation)                                         \
  keychord_unbind(map, function_keys_encode(notation))
#define keychord_bind_monad(map, notation, ...)                                \
  keychord_bind_monad(map, function_keys_encode(notation), __VA_ARGS__)
#define keychord_bind_monad_named(map, notation, ...)                          \
  keychord_bind_monad_named(map, function_keys_encode(notation), __VA_ARGS__)
#define keychord_bind_native(map, notation, ...)                               \
  keychord_bind_native(map, function_keys_encode(notation), __VA_ARGS__)
#define keychord_bind_native_named(map, notation, ...)                         \
  keychord_bind_native_named(map, function_keys_encode(notation), __VA_ARGS__)
#define key_to_notation(key, modifiers) key_name(key, modifiers)
#endif
