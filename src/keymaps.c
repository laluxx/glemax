/* The keymap functions of Emacs Lisp, over the engine's key bindings. */
#include "keymaps.h"
#include "keystrokes.h"
#include "lisp_internal.h"
#include "function_keys.h"
#include "tables.h"
#include "util.h"
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* A command that is not defined yet, NAME: it is looked up when it is run. */
static monad_status_t run_later_command(LispSpace *space, size_t count,
                                        Lisp const *arguments, Lisp *result,
                                        void *name, monad_error_t *error) {
  (void)space, (void)count, (void)arguments, (void)error;
  Lisp command = lisp_lookup(name, NULL);
  if (!lisp_is_procedure(command)) {
    lisp_drop(&command);
    lisp_throw("void-function", lisp_list1(lisp_symbol(name)));
  }
  *result = call_interactively(command);
  lisp_drop(&command);
  return MONAD_OK;
}

bool keymap_command_is_later(Lisp command) {
  monad_dynamic_native_fn function = NULL;
  void *context;
  monad_error_t error = {0};
  return monad_value_procedure_target(command, &function, &context, &error) ==
             MONAD_OK &&
         function == run_later_command;
}

static Lisp later_command(const char *name) {
  Lisp command =
      lisp_make_function(name, 0, 0, run_later_command, strdup(name));
  lisp_set_property(command, "interactive-spec", lisp_string(""));
  return command;
}

Lisp keymap_definition_command(Lisp definition) {
  if (!definition || !lisp_is_symbol(definition))
    return definition ? lisp_own(definition) : NULL;
  Lisp command = lisp_lookup(lisp_symbol_name(definition), NULL);
  if (lisp_is_procedure(command))
    return command;
  lisp_drop(&command);
  return later_command(lisp_symbol_name(definition));
}

/// Keys

typedef struct Notation {
  char text[256];
  size_t length;
} Notation;

static void add_key(Notation *keys, const char *format, ...) {
  if (keys->length && keys->length + 1 < sizeof(keys->text))
    keys->text[keys->length++] = ' ';
  va_list arguments;
  va_start(arguments, format);
  int length = vsnprintf(keys->text + keys->length,
                         sizeof(keys->text) - keys->length, format, arguments);
  va_end(arguments);
  keys->length += (size_t)length;
  if (keys->length >= sizeof(keys->text))
    keys->length = sizeof(keys->text) - 1;
}

/* The character CODE of Emacs, with its modifier bits.  META is for one that
 * follows an escape in a string. */
static void add_character(Notation *keys, int64_t code, bool meta) {
  char modifiers[32] = "", name[16];
  int64_t character = code & 0x3fffff;
  if ((code & 1 << 26) || (character < 32 && character != 9 &&
                           character != 13 && character != 27))
    strcat(modifiers, "C-");
  if (meta || (code & 1 << 27))
    strcat(modifiers, "M-");
  if (code & 1 << 25)
    strcat(modifiers, "S-");
  if (code & 1 << 23)
    strcat(modifiers, "s-");
  if (character == 9 || character == 13 || character == 27 ||
      character == 32 || character == 127)
    strcpy(name, character == 9    ? "TAB"
                 : character == 13 ? "RET"
                 : character == 27 ? "ESC"
                 : character == 32 ? "SPC"
                                   : "DEL");
  else if (character < 32)
    snprintf(name, sizeof(name), "%c",
             (char)(character == 0    ? '@'
                    : character <= 26 ? character + 96
                                      : character + 64));
  else
    name[utf8_encode((uint32_t)character, name)] = '\0';
  add_key(keys, "%s%s", modifiers, name);
}

/* KEY, a string of characters or of notation, or a vector, as notation; false
 * if no such key can be pressed here, such as a menu. */
static bool notation_of(Lisp key, Notation *keys) {
  *keys = (Notation){0};
  if (lisp_is_vector(key)) {
    for (size_t i = 0; i < lisp_c_vector_length(key); i++) {
      Lisp event = lisp_c_vector_ref(key, i);
      if (lisp_is_int(event)) {
        add_character(keys, lisp_c_int(event), false);
      } else if (lisp_is_symbol(event)) {
        /* C-left is written C-<left>. */
        const char *name = lisp_symbol_name(event), *base = name;
        while (base[0] && base[1] == '-' && base[2] && strchr("CMSsAH", *base))
          base += 2;
        if (strstr(name, "mouse") || strstr(name, "menu") ||
            strstr(name, "margin") || strcmp(name, "remap") == 0)
          return false;
        if (strcmp(base, "tab") == 0 || strcmp(base, "return") == 0)
          add_key(keys, "%.*s%s", (int)(base - name), name,
                  *base == 't' ? "TAB" : "RET");
        else
          add_key(keys, "%.*s<%s>", (int)(base - name), name, base);
      } else {
        return false;
      }
    }
    return keys->length > 0;
  }
  if (!lisp_is_string(key))
    lisp_wrong_type_arg("define-key", 2, key);
  const char *text = lisp_c_string(key);
  bool characters = false;
  for (const char *at = text; *at; at++)
    characters |= (unsigned char)*at < 32 || *at == 127;
  if (!characters) {
    snprintf(keys->text, sizeof(keys->text), "%s", text);
    return true;
  }
  bool meta = false;
  size_t length = strlen(text);
  for (size_t at = 0; at < length;) {
    size_t width = 0;
    uint32_t code = utf8_decode(text + at, length - at, &width);
    at += width ? width : 1;
    if (code == 27 && !meta && at < length) {
      meta = true;
      continue;
    }
    add_character(keys, code, meta);
    meta = false;
  }
  return true;
}

/* The command whose keys KEY, [remap COMMAND] or "<remap> <COMMAND>", stands
 * for, or NULL. */
static Lisp remapped_command(Lisp key) {
  static const char written[] = "<remap> <";
  if (lisp_is_string(key)) {
    const char *text = lisp_c_string(key);
    size_t length = strlen(text), start = sizeof(written) - 1;
    if (strncmp(text, written, start) != 0 || length < start + 2)
      return NULL;
    char *name = strndup(text + start, length - start - 1);
    Lisp command = lisp_symbol(name);
    free(name);
    return command;
  }
  if (!lisp_is_vector(key) || lisp_c_vector_length(key) != 2)
    return NULL;
  Lisp first = lisp_c_vector_ref(key, 0);
  bool remap =
      lisp_is_symbol(first) && strcmp(lisp_symbol_name(first), "remap") == 0;
  lisp_drop(&first);
  return remap ? lisp_c_vector_ref(key, 1) : NULL;
}

Lisp keymap_key_notation(Lisp key) {
  Notation keys;
  return notation_of(key, &keys) ? lisp_string(keys.text) : NULL;
}

static KeyChordMap *keymap_argument(const char *who, Lisp value) {
  if (!lisp_is_true(keymap_p(value)))
    lisp_wrong_type_arg(who, 1, value);
  return lisp_to_keymap(value);
}

/// Parents

/* A keymap has a copy of the bindings of its parent; what is bound there later
 * comes here as well. */
typedef struct Inheritance {
  KeyChordMap *map, *parent;
  Lisp map_object, parent_object; /* Kept, as the pointers are */
  struct Inheritance *next;
} Inheritance;

static Inheritance *inheritances;

static Inheritance *inheritance_of(KeyChordMap *map) {
  for (Inheritance *at = inheritances; at; at = at->next)
    if (at->map == map)
      return at;
  return NULL;
}

static bool same_command(const KeyChordBinding *a, const KeyChordBinding *b) {
  return a->command_name && b->command_name &&
         strcmp(a->command_name, b->command_name) == 0;
}

static void copy_binding(KeyChordMap *map, const KeyChordBinding *binding) {
  Lisp keys = lisp_string(function_keys_decode(binding->notation));
  Lisp command = scheme_proc_for_monad_value(
      keychord_binding_command((KeyChordBinding *)binding));
  if (lisp_is_procedure(command)) {
    Lisp done = lisp_define_key(keymap_to_lisp(map), keys, command);
    lisp_drop(&done);
  }
  lisp_drop(&command);
  lisp_drop(&keys);
}

/* The keys of a map and its parent may not differ only in length: C-c and
 * C-c a cannot both be bound. */
static bool conflicts(KeyChordMap *map, const char *notation) {
  size_t length = strlen(notation);
  for (size_t i = 0; i < map->count; i++) {
    const char *other = map->bindings[i].notation;
    size_t other_length = strlen(other);
    size_t shorter = length < other_length ? length : other_length;
    if (strncmp(other, notation, shorter) == 0 &&
        (length == other_length ||
         (length > shorter ? notation : other)[shorter] == ' '))
      return true;
  }
  return false;
}

static Lisp set_keymap_parent(Lisp map_object, Lisp parent_object) {
  KeyChordMap *map = keymap_argument("set-keymap-parent", map_object);
  Inheritance *old = inheritance_of(map);
  if (old) {
    for (size_t i = 0; i < old->parent->count; i++) {
      KeyChordBinding *mine =
          keychord_find_binding(map, old->parent->bindings[i].notation);
      if (mine && same_command(mine, &old->parent->bindings[i]))
        keychord_unbind(map, old->parent->bindings[i].notation);
    }
    for (Inheritance **at = &inheritances; *at; at = &(*at)->next)
      if (*at == old) {
        *at = old->next;
        break;
      }
    lisp_drop(&old->map_object);
    lisp_drop(&old->parent_object);
    free(old);
  }
  if (lisp_nil_p(parent_object))
    return lisp_own(LISP_NIL);
  KeyChordMap *parent = keymap_argument("set-keymap-parent", parent_object);
  for (Inheritance *at = inheritance_of(parent); at;
       at = inheritance_of(at->parent))
    if (at->parent == map)
      lisp_errorf("set-keymap-parent", "Cyclic keymap inheritance");
  Inheritance *new = malloc(sizeof(*new));
  if (!new)
    abort();
  *new = (Inheritance){map, parent, lisp_own(map_object),
                       lisp_own(parent_object), inheritances};
  inheritances = new;
  size_t own = map->count;
  for (size_t i = 0; i < parent->count; i++) {
    size_t all = map->count;
    map->count = own; /* Only its own keys hide those of the parent */
    bool hidden = conflicts(map, parent->bindings[i].notation);
    map->count = all;
    if (!hidden)
      copy_binding(map, &parent->bindings[i]);
  }
  return lisp_own(parent_object);
}

static Lisp keymap_parent(Lisp map) {
  Inheritance *found = inheritance_of(keymap_argument("keymap-parent", map));
  return lisp_own(found ? found->parent_object : LISP_NIL);
}

/* KEYS of PARENT, which had the command OLD or none, have changed. */
static void tell_children(KeyChordMap *parent, const char *keys,
                          const char *old) {
  KeyChordBinding *now = keychord_find_binding(parent, keys);
  for (Inheritance *at = inheritances; at; at = at->next) {
    if (at->parent != parent)
      continue;
    KeyChordBinding *mine = keychord_find_binding(at->map, keys);
    if (mine && (!old || !mine->command_name || strcmp(mine->command_name, old)))
      continue;
    char *had = mine ? strdup(mine->command_name) : NULL;
    if (now)
      copy_binding(at->map, now);
    else if (mine)
      keychord_unbind(at->map, keys);
    tell_children(at->map, keys, had);
    free(had);
  }
}

/* Bind KEYS in MAP to DEFINITION, or remove its binding if that is nil.  What
 * is in a keymap is bound to KEYS and its own keys. */
static Lisp set_notation(KeyChordMap *map, Lisp keys, Lisp definition) {
  if (!definition || LISP_UNBOUND_P(definition) || lisp_is_false(definition)) {
    keychord_unbind(map, lisp_c_string(keys));
    return LISP_NIL;
  }
  if (lisp_is_true(keymap_p(definition))) {
    KeyChordMap *inner = lisp_to_keymap(definition);
    for (size_t i = 0; i < inner->count; i++) {
      char text[512];
      snprintf(text, sizeof(text), "%s %s", lisp_c_string(keys),
               function_keys_decode(inner->bindings[i].notation));
      Lisp longer = lisp_string(text);
      Lisp command =
          scheme_proc_for_monad_value(
              keychord_binding_command(&inner->bindings[i]));
      Lisp done = set_notation(map, longer, command);
      lisp_drop(&done);
      lisp_drop(&command);
      lisp_drop(&longer);
    }
    return lisp_own(definition);
  }
  Lisp done = map == current_global_map()
                  ? lisp_keymap_global_set(keys, definition)
                  : lisp_define_key(keymap_to_lisp(map), keys, definition);
  lisp_drop(&done);
  return lisp_own(definition);
}

/// Remapping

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


/* What [remap COMMAND] is bound to: when a key runs COMMAND, that runs. */
typedef struct Remap {
  const KeyChordMap *map;
  char *command;
  Lisp holder; // A keymap with only the binding, for a key that nobody types
  struct Remap *next;
} Remap;

static const char remap_key[] = "C-M-S-<f12>";
static Remap *remaps;

static void set_remap(KeyChordMap *map, const char *command, Lisp definition) {
  Remap **at = &remaps;
  while (*at && ((*at)->map != map || strcmp((*at)->command, command) != 0))
    at = &(*at)->next;
  Remap *old = *at;
  if (old) {
    *at = old->next;
    lisp_drop(&old->holder);
    free(old->command);
    free(old);
  }
  if (!definition || LISP_UNBOUND_P(definition) || lisp_is_false(definition))
    return;
  Remap *new = malloc(sizeof(*new));
  if (!new || !(new->command = strdup(command)))
    abort();
  new->map = map;
  new->holder = lisp_make_sparse_keymap(NULL);
  new->next = remaps;
  remaps = new;
  Lisp notation = lisp_string(remap_key);
  Lisp done = set_notation(lisp_to_keymap(new->holder), notation, definition);
  lisp_drop(&done);
  lisp_drop(&notation);
}

void keymap_forget_remaps(const KeyChordMap *map) {
  for (Remap **at = &remaps; *at;) {
    Remap *remap = *at;
    if (remap->map != map) {
      at = &remap->next;
      continue;
    }
    *at = remap->next;
    lisp_drop(&remap->holder);
    free(remap->command);
    free(remap);
  }
}

static const KeyChordBinding *remap_in(KeyChordMap *map, const char *command) {
  while (map) {
    for (const Remap *remap = remaps; remap; remap = remap->next)
      if (remap->map == map && strcmp(remap->command, command) == 0)
        return keychord_find_binding(lisp_to_keymap(remap->holder), remap_key);
    const Inheritance *parent = inheritance_of(map);
    map = parent ? parent->parent : NULL;
  }
  return NULL;
}

/* What runs instead of COMMAND now, or NULL. */
static const KeyChordBinding *remap_of(const char *command) {
  if (!remaps || !command || !*command)
    return NULL;
  const KeyChordBinding *found = remap_in(keymap_get_overriding(), command);
  for (size_t i = keymap_stack_count; !found && i > 0; i--)
    found = remap_in(keymap_stack[i - 1], command);
  if (!found && current_buffer)
    found = remap_in(current_local_map(current_buffer), command);
  return found ? found : remap_in(&keymap, command);
}

static char *name_of_command(const KeyChordBinding *binding) {
  return binding->command_name && *binding->command_name
             ? strdup(binding->command_name)
             : lisp_proc_name(keychord_binding_command(binding));
}

/* The keys stay those that were typed. */
static void remap_binding(KeyChordBinding *binding) {
  if (!remaps)
    return;
  char *name = name_of_command(binding);
  const KeyChordBinding *other = remap_of(name);
  free(name);
  if (!other)
    return;
  KeyChordBinding changed = *other;
  changed.notation = binding->notation;
  changed.chord = binding->chord;
  *binding = changed;
}

static Lisp command_remapping(Lisp command, Lisp position, Lisp maps) {
  (void)position;
  const KeyChordBinding *found = NULL;
  use_keymap_at_point();
  if (lisp_is_symbol(command) && !lisp_nil_p(command))
    found = maps && lisp_is_true(keymap_p(maps))
                ? remap_in(lisp_to_keymap(maps), lisp_symbol_name(command))
                : remap_of(lisp_symbol_name(command));
  return found ? command_symbol((KeyChordBinding *)found) : lisp_own(LISP_NIL);
}

/* Bind KEY in MAP to DEFINITION, or remove its binding if that is nil. */
static Lisp set_key(KeyChordMap *map, Lisp key, Lisp definition) {
  Lisp remapped = remapped_command(key);
  if (remapped) {
    if (lisp_is_symbol(remapped))
      set_remap(map, lisp_symbol_name(remapped), definition);
    lisp_drop(&remapped);
    return lisp_own(definition);
  }
  Notation keys;
  if (!notation_of(key, &keys))
    return lisp_own(LISP_NIL);
  Lisp notation = lisp_string(keys.text);
  KeyChordBinding *before =
      inheritances ? keychord_find_binding(map, keys.text) : NULL;
  char *old = before && before->command_name ? strdup(before->command_name)
                                             : NULL;
  Lisp done = set_notation(map, notation, definition);
  if (inheritances)
    tell_children(map, keys.text, old);
  free(old);
  lisp_drop(&notation);
  return done;
}

static Lisp define_key(Lisp map, Lisp key, Lisp definition, Lisp remove) {
  (void)remove;
  return set_key(keymap_argument("define-key", map), key, definition);
}

static KeyChordMap *local_map(void) {
  KeyChordMap *map = current_local_map(current_buffer);
  if (map)
    return map;
  Lisp made = lisp_make_sparse_keymap(NULL), used = lisp_use_local_map(made);
  map = lisp_to_keymap(made);
  lisp_drop(&used);
  lisp_drop(&made);
  return map;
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

/* The keys that begin others have a name in Emacs, the usual ones do here. */
static Lisp command_or_prefix(KeyChordBinding *binding, const char *keys) {
  static const char *const prefixes[][2] = {
      {"C-x", "Control-X-prefix"},
      {"C-c", "mode-specific-command-prefix"},
      {"ESC", "ESC-prefix"},
      {"C-h", "help-command"},
  };
  if (!binding)
    for (size_t i = 0; i < sizeof(prefixes) / sizeof(*prefixes); i++)
      if (strcmp(prefixes[i][0], keys) == 0)
        return lisp_symbol(prefixes[i][1]);
  return command_symbol(binding);
}

static Lisp lookup_key(Lisp map, Lisp key, Lisp accept_default) {
  (void)accept_default;
  Notation keys;
  KeyChordMap *in = keymap_argument("lookup-key", map);
  Lisp remapped = remapped_command(key);
  if (remapped) {
    Lisp found = command_remapping(remapped, NULL, map);
    lisp_drop(&remapped);
    return found;
  }
  return notation_of(key, &keys)
             ? (in == current_global_map()
                    ? command_or_prefix(keychord_find_binding(in, keys.text),
                                        keys.text)
                    : command_symbol(keychord_find_binding(in, keys.text)))
             : lisp_own(LISP_NIL);
}

static Lisp key_binding(Lisp key, Lisp accept_default, Lisp no_remap) {
  (void)accept_default;
  Notation keys;
  use_keymap_at_point();
  if (!notation_of(key, &keys))
    return lisp_own(LISP_NIL);
  KeyChordBinding *found = lisp_active_key_binding(keys.text);
  if (!found)
    return command_or_prefix(NULL, keys.text);
  KeyChordBinding binding = *found;
  if (!lisp_is_true(no_remap))
    remap_binding(&binding);
  return command_or_prefix(&binding, keys.text);
}

/* Keys are written the way `kbd' reads them everywhere. */
static Lisp kbd(Lisp keys) {
  Lisp notation = keymap_key_notation(keys);
  return notation ? notation : lisp_own(keys);
}

void init_keymaps(void) {
  lisp_c_define_gsubr("kbd", 1, 0, 0, kbd);
  lisp_c_define_gsubr("key-parse", 1, 0, 0, kbd);
  lisp_c_define_gsubr("key-description", 1, 0, 0, kbd);
  lisp_c_define_gsubr("define-key", 3, 1, 0, define_key);
  lisp_c_define_gsubr("set-keymap-parent", 2, 0, 0, set_keymap_parent);
  lisp_c_define_gsubr("keymap-parent", 1, 0, 0, keymap_parent);
  lisp_c_define_gsubr("keymap-set", 3, 0, 0, keymap_set);
  lisp_c_define_gsubr("keymap-unset", 2, 1, 0, keymap_unset);
  lisp_c_define_gsubr("keymap-local-set", 2, 0, 0, local_set_key);
  lisp_c_define_gsubr("keymap-local-unset", 1, 0, 0, local_unset_key);
  lisp_c_define_gsubr("global-set-key", 2, 0, 0, global_set_key);
  lisp_c_define_gsubr("global-unset-key", 1, 0, 0, global_unset_key);
  lisp_c_define_gsubr("local-set-key", 2, 0, 0, local_set_key);
  lisp_c_define_gsubr("local-unset-key", 1, 0, 0, local_unset_key);
  lisp_c_define_gsubr("lookup-key", 2, 1, 0, lookup_key);
  lisp_c_define_gsubr("key-binding", 1, 3, 0, key_binding);
  lisp_c_define_gsubr("command-remapping", 1, 2, 0, command_remapping);
  keychord_set_binding_filter(remap_binding);
}
