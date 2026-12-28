/* The keymap functions of Emacs Lisp, over the engine's key bindings. */
#include "keymaps.h"
#include "lisp_internal.h"
#include <stdlib.h>
#include <string.h>

Lisp keymap_definition_command(Lisp definition) {
  if (!definition || !lisp_is_symbol(definition))
    return definition ? lisp_own(definition) : NULL;
  Lisp command = lisp_lookup(lisp_symbol_name(definition), NULL);
  if (lisp_is_procedure(command))
    return command;
  lisp_drop(&command);
  lisp_errorf("define-key", "Symbol’s function definition is void: %s",
              lisp_symbol_name(definition));
  return NULL;
}

/* Bind KEY in MAP to DEFINITION, or remove its binding if that is nil. */
static Lisp set_key(KeyChordMap *map, Lisp key, Lisp definition) {
  if (!lisp_is_string(key))
    lisp_wrong_type_arg("define-key", 2, key);
  if (!definition || LISP_UNBOUND_P(definition) || lisp_is_false(definition)) {
    keychord_unbind(map, lisp_c_string(key));
    return LISP_NIL;
  }
  Lisp done = map == current_global_map()
                  ? lisp_keymap_global_set(key, definition)
                  : lisp_define_key(keymap_to_lisp(map), key, definition);
  lisp_drop(&done);
  return lisp_own(definition);
}

static KeyChordMap *local_map(void) {
  KeyChordMap *map = current_local_map(current_buffer);
  if (map)
    return map;
  Lisp made = lisp_make_sparse_keymap(), used = lisp_use_local_map(made);
  map = lisp_to_keymap(made);
  lisp_drop(&used);
  lisp_drop(&made);
  return map;
}

static KeyChordMap *keymap_argument(const char *who, Lisp value) {
  if (!lisp_is_true(keymap_p(value)))
    lisp_wrong_type_arg(who, 1, value);
  return lisp_to_keymap(value);
}

static Lisp keymap_set(Lisp map, Lisp key, Lisp definition) {
  return set_key(keymap_argument("keymap-set", map), key, definition);
}

static Lisp keymap_unset(Lisp map, Lisp key, Lisp remove) {
  (void)remove;
  return set_key(keymap_argument("keymap-unset", map), key, NULL);
}

static Lisp global_set_key(Lisp key, Lisp definition) {
  return set_key(current_global_map(), key, definition);
}

static Lisp global_unset_key(Lisp key) {
  return set_key(current_global_map(), key, NULL);
}

static Lisp local_set_key(Lisp key, Lisp definition) {
  return set_key(local_map(), key, definition);
}

static Lisp local_unset_key(Lisp key) {
  return set_key(local_map(), key, NULL);
}

/* The command as Emacs would show it: its name when it has one. */
static Lisp command_symbol(KeyChordBinding *binding) {
  if (!binding)
    return LISP_NIL;
  if (binding->command_name && *binding->command_name)
    return lisp_from_locale_symbol(binding->command_name);
  Lisp command = keychord_binding_command(binding);
  char *name = lisp_proc_name(command);
  Lisp shown = name && *name ? lisp_from_locale_symbol(name)
                             : lisp_own(command);
  free(name);
  return shown;
}

static Lisp lookup_key(Lisp map, Lisp key, Lisp accept_default) {
  (void)accept_default;
  if (!lisp_is_string(key))
    lisp_wrong_type_arg("lookup-key", 2, key);
  return command_symbol(keychord_find_binding(
      keymap_argument("lookup-key", map), lisp_c_string(key)));
}

static Lisp key_binding(Lisp key, Lisp accept_default) {
  (void)accept_default;
  if (!lisp_is_string(key))
    lisp_wrong_type_arg("key-binding", 1, key);
  return command_symbol(lisp_active_key_binding(lisp_c_string(key)));
}

/* Keys are written the way `kbd' reads them everywhere. */
static Lisp kbd(Lisp keys) {
  if (!lisp_is_string(keys))
    lisp_wrong_type_arg("kbd", 1, keys);
  return lisp_own(keys);
}

void init_keymaps(void) {
  lisp_c_define_gsubr("kbd", 1, 0, 0, kbd);
  lisp_c_define_gsubr("key-parse", 1, 0, 0, kbd);
  lisp_c_define_gsubr("keymap-set", 3, 0, 0, keymap_set);
  lisp_c_define_gsubr("keymap-unset", 2, 1, 0, keymap_unset);
  lisp_c_define_gsubr("keymap-local-set", 2, 0, 0, local_set_key);
  lisp_c_define_gsubr("keymap-local-unset", 1, 0, 0, local_unset_key);
  lisp_c_define_gsubr("global-set-key", 2, 0, 0, global_set_key);
  lisp_c_define_gsubr("global-unset-key", 1, 0, 0, global_unset_key);
  lisp_c_define_gsubr("local-set-key", 2, 0, 0, local_set_key);
  lisp_c_define_gsubr("local-unset-key", 1, 0, 0, local_unset_key);
  lisp_c_define_gsubr("lookup-key", 2, 1, 0, lookup_key);
  lisp_c_define_gsubr("key-binding", 1, 1, 0, key_binding);
}
