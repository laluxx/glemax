/* Showing the keys that can follow a prefix: which-key.el of Emacs.
 *
 * Bindings become cells (key, separator, description), sorted and cut into
 * columns as high as the popup may get; pages take as many columns as fit. If
 * one page is enough, the popup gets as low as still keeps it one page. */
#define _GNU_SOURCE
#include "hooks.h"
#include "which_key.h"
#include "buffer_edit.h"
#include "faces.h"
#include "frame.h"
#include "function_keys.h"
#include "keymaps.h"
#include "keystrokes.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "minibuf.h"
#include "prefix_arg.h"
#include "regexp.h"
#include "rope.h"
#include "textprop.h"
#include "wm.h"
#include <limits.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>

/// Options

static Lisp option(const char *name) {
  Lisp value = lisp_lookup(name, NULL);
  if (value && !LISP_UNBOUND_P(value) && !lisp_is_false(value))
    return value;
  lisp_drop(&value);
  return lisp_own(LISP_NIL);
}

static bool flag(const char *name) {
  Lisp value = option(name);
  bool on = !lisp_nil_p(value);
  lisp_drop(&value);
  return on;
}

static char *text_option(const char *name, const char *otherwise) {
  Lisp value = option(name);
  char *text = strdup(lisp_is_string(value)   ? lisp_c_string(value)
                      : lisp_is_symbol(value) ? lisp_symbol_name(value)
                                              : otherwise);
  lisp_drop(&value);
  return text;
}

static int integer_option(const char *name, int otherwise) {
  Lisp value = option(name);
  int number = lisp_is_number(value) ? (int)lisp_to_double(value) : otherwise;
  lisp_drop(&value);
  return number;
}

/* A size that is a whole number, or a fraction of TOTAL. */
static int size_option(const char *name, double otherwise, int total) {
  Lisp value = option(name);
  int size = lisp_is_int(value)
                 ? (int)lisp_c_int(value)
                 : (int)nearbyint((lisp_is_number(value) ? lisp_to_double(value)
                                                         : otherwise) *
                                  total);
  lisp_drop(&value);
  return size;
}

static bool named(Lisp value, const char *name) {
  return lisp_is_symbol(value) && strcmp(lisp_symbol_name(value), name) == 0;
}

/* Call the function NAME of lisp/which-key.mon or lisp/help.mon. */
static void call(const char *name, size_t count, const Lisp *arguments) {
  Lisp function = lisp_lookup(name, NULL);
  if (lisp_is_procedure(function)) {
    Lisp result = lisp_call(function, count, arguments);
    lisp_drop(&result);
  }
  lisp_drop(&function);
}

typedef enum { AT_BOTTOM, AT_TOP, AT_LEFT, AT_RIGHT } Side;

static Side side(void) {
  static const char *const names[] = {"bottom", "top", "left", "right"};
  Lisp value = option("which-key-side-window-location");
  Side found = AT_BOTTOM;
  for (int i = AT_BOTTOM; i <= AT_RIGHT; i++)
    if (named(value, names[i]))
      found = (Side)i;
  lisp_drop(&value);
  return found;
}

typedef enum {
  PREFIX_HIDDEN,
  PREFIX_ECHO,
  PREFIX_LEFT,
  PREFIX_TOP,
  PREFIX_BOTTOM,
  PREFIX_MODE_LINE
} PrefixPlace;

static PrefixPlace prefix_place(void) {
  static const char *const names[] = {"nil", "echo",   "left",
                                      "top", "bottom", "mode-line"};
  Lisp value = option("which-key-show-prefix");
  PrefixPlace found = PREFIX_HIDDEN;
  for (int i = PREFIX_ECHO; i <= PREFIX_MODE_LINE; i++)
    if (named(value, names[i]))
      found = (PrefixPlace)i;
  lisp_drop(&value);
  return found;
}

/// Text with faces

#define KEY_FACE "which-key-key-face"
#define SPECIAL_KEY_FACE "which-key-special-key-face"
#define SEPARATOR_FACE "which-key-separator-face"
#define NOTE_FACE "which-key-note-face"
#define COMMAND_FACE "which-key-command-description-face"
#define LOCAL_FACE "which-key-local-map-description-face"
#define GROUP_FACE "which-key-group-description-face"
#define HIGHLIGHT_FACE "which-key-highlighted-command-face"
#define DOCSTRING_FACE "which-key-docstring-face"

typedef struct {
  size_t start, end; /* In characters */
  const char *face;
  const char *command; /* What a click on it runs */
} Span;

typedef struct {
  StrBuf bytes;
  size_t characters;
  Span *spans;
  size_t span_count, span_capacity;
} Styled;

static size_t character_count(const char *text, size_t length) {
  size_t count = 0;
  for (size_t i = 0; i < length; i++)
    count += ((unsigned char)text[i] & 0xC0) != 0x80;
  return count;
}

static size_t character_offset(const char *text, size_t characters) {
  size_t at = 0;
  while (text[at] && characters--)
    do
      at++;
    while (((unsigned char)text[at] & 0xC0) == 0x80);
  return at;
}

/* How many columns TEXT takes. */
static int width(const char *text) {
  int columns = 0;
  for (mbstate_t state = {0}; *text;) {
    wchar_t character;
    size_t length = mbrtowc(&character, text, MB_LEN_MAX, &state);
    if (length == (size_t)-1 || length == (size_t)-2) { /* Not our locale */
      state = (mbstate_t){0};
      length = character_offset(text, 1);
      columns++;
    } else {
      int wide = wcwidth(character);
      columns += wide < 0 ? 1 : wide;
    }
    text += length;
  }
  return columns;
}

static void put(Styled *styled, const char *text, size_t length,
                const char *face, const char *command) {
  size_t characters = character_count(text, length);
  if (!styled->bytes.data)
    lisp_sb_init(&styled->bytes);
  lisp_sb_append_n(&styled->bytes, text, length);
  if (characters && face) {
    if (styled->span_count == styled->span_capacity) {
      styled->span_capacity = styled->span_capacity * 2 + 32;
      styled->spans = realloc(styled->spans,
                              styled->span_capacity * sizeof(*styled->spans));
      if (!styled->spans)
        abort();
    }
    styled->spans[styled->span_count++] =
        (Span){styled->characters, styled->characters + characters, face,
               command};
  }
  styled->characters += characters;
}

static void put_text(Styled *styled, const char *text, const char *face) {
  put(styled, text, strlen(text), face, NULL);
}

static void put_spaces(Styled *styled, int count) {
  for (; count > 0; count--)
    put(styled, " ", 1, NULL, NULL);
}

static void styled_free(Styled *styled) {
  if (styled->bytes.data)
    lisp_sb_free(&styled->bytes);
  free(styled->spans);
  *styled = (Styled){0};
}

static const char *styled_text(const Styled *styled) {
  return styled->bytes.data ? styled->bytes.data : "";
}

/// The bindings

typedef struct {
  char *keys;        /* The whole sequence */
  char *key;         /* What to show of it */
  char *name;        /* The command */
  char *description; /* What to show of that */
  char *docstring;   /* To show after it, or NULL */
  char *face;
  bool group, local;
} Entry;

typedef struct {
  Entry *items;
  size_t count, capacity;
} Entries;

static void entry_free(Entry *entry) {
  free(entry->keys);
  free(entry->key);
  free(entry->name);
  free(entry->description);
  free(entry->docstring);
  free(entry->face);
}

static void entries_free(Entries *entries) {
  for (size_t i = 0; i < entries->count; i++)
    entry_free(&entries->items[i]);
  free(entries->items);
  *entries = (Entries){0};
}

static void add_entry(Entries *entries, Entry entry) {
  if (entries->count == entries->capacity) {
    entries->capacity = entries->capacity * 2 + 32;
    entries->items =
        realloc(entries->items, entries->capacity * sizeof(*entries->items));
    if (!entries->items)
      abort();
  }
  entries->items[entries->count++] = entry;
}

static bool matches(const char *regexp_text, const char *text) {
  const char *error = NULL;
  const Regexp *regexp =
      regexp_compile(regexp_text, strlen(regexp_text), false, false, &error);
  RegexpText subject = {text, strlen(text), REGEXP_UNSET};
  RegexpMatch match;
  return regexp && regexp_search(regexp, &subject, 0, subject.length, false,
                                 &match) == REGEXP_FOUND;
}

/* Keys that say nothing, as in `which-key--ignore-keys-regexp'. */
static bool is_ignored(const char *keys, const char *command) {
  static const char *const events[] = {
      "mouse-",        "wheel-",       "remap",     "drag-", "scroll-bar",
      "select-window", "switch-frame", "which-key", NULL};
  static const char *const commands[] = {"self-insert-command", "ignore",
                                         "ignore-event", "company-ignore",
                                         NULL};
  for (size_t i = 0; events[i]; i++)
    if (strstr(keys, events[i]))
      return true;
  for (size_t i = 0; commands[i]; i++)
    if (strcmp(command, commands[i]) == 0)
      return true;
  return false;
}

/* The name Emacs has for the keymap at KEYS, or NULL. */
static char *keymap_name(const char *keys) {
  Lisp names = option("which-key--keymap-names");
  char *name = NULL;
  for (Lisp at = names; !name && lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp pair = lisp_car_borrowed(at);
    if (lisp_is_cons(pair) && lisp_is_string(lisp_car_borrowed(pair)) &&
        lisp_is_string(lisp_cdr_borrowed(pair)) &&
        strcmp(lisp_c_string(lisp_car_borrowed(pair)), keys) == 0)
      name = strdup(lisp_c_string(lisp_cdr_borrowed(pair)));
  }
  lisp_drop(&names);
  return name;
}

/* Add what MAP has after PREFIX and earlier maps don't. */
static void collect(Entries *entries, KeyChordMap *map, const KeyChord *prefix,
                    bool local) {
  size_t from_other_maps = entries->count;
  for (size_t i = 0; map && i < map->count; i++) {
    KeyChordBinding *binding = &map->bindings[i];
    if (!keychord_has_prefix(&binding->chord, prefix))
      continue;
    KeyChord chord = binding->chord;
    chord.length = prefix->length + 1;
    char *keys = keychord_notation(&chord);
    bool group = binding->chord.length > chord.length;
    size_t known = 0;
    while (known < entries->count &&
           strcmp(entries->items[known].keys, keys) != 0)
      known++;
    /* A command wins over longer sequences that start like it. */
    if (known < from_other_maps ||
        (known < entries->count && (group || !entries->items[known].group))) {
      free(keys);
      continue;
    }
    char *name = group ? keymap_name(keys) : binding_command_text(binding);
    if (!name)
      name = strdup(group ? "prefix" : "function");
    if (!group && is_ignored(keys, name)) {
      free(keys);
      free(name);
      continue;
    }
    Entry entry = {.keys = keys, .name = name, .group = group, .local = local};
    if (known < entries->count) {
      entry_free(&entries->items[known]);
      entries->items[known] = entry;
    } else {
      add_entry(entries, entry);
    }
  }
}

/* What every keymap in effect has after PREFIX. */
static void collect_all(Entries *entries, const KeyChord *prefix) {
  collect(entries, keymap_get_overriding(), prefix, false);
  for (size_t i = keymap_stack_count; i > 0; i--)
    collect(entries, keymap_stack[i - 1], prefix, true);
  collect(entries, keychord_get_frame_local_map(), prefix, true);
  collect(entries, &keymap, prefix, false);
}

/// Sorting

static bool sort_uppercase_first;

static bool string_less(const char *a, const char *b, bool alphabetically) {
  bool a_upper = false, b_upper = false;
  int folded = 0;
  for (size_t i = 0;; i++) {
    unsigned char x = (unsigned char)a[i], y = (unsigned char)b[i];
    unsigned char fx = x >= 'A' && x <= 'Z' ? x | 32 : x;
    unsigned char fy = y >= 'A' && y <= 'Z' ? y | 32 : y;
    if (!folded)
      folded = (int)fx - (int)fy;
    if (!x || !y)
      break;
  }
  for (size_t i = 0; a[i]; i++)
    a_upper |= a[i] >= 'A' && a[i] <= 'Z';
  for (size_t i = 0; b[i]; i++)
    b_upper |= b[i] >= 'A' && b[i] <= 'Z';
  if (alphabetically && folded)
    return folded < 0;
  if (alphabetically)
    return sort_uppercase_first ? strcmp(a, b) < 0 : strcmp(a, b) >= 0;
  if (!sort_uppercase_first && a_upper != b_upper)
    return b_upper;
  return strcmp(a, b) < 0;
}

static bool is_special(const char *key) {
  static const char names[][4] = {"RET", "SPC", "TAB", "DEL",
                                  "LFD", "ESC", "NUL"};
  for (size_t i = 0; i < sizeof(names) / sizeof(*names); i++)
    if (strncmp(key, names[i], 3) == 0)
      return true;
  return false;
}

static int function_key(const char *key) {
  for (const char *at = key; (at = strstr(at, "<f")); at++) {
    char *end;
    long number = strtol(at + 2, &end, 10);
    if (end > at + 2 && *end == '>')
      return (int)number;
  }
  return -1;
}

static bool is_modified(const char *key) {
  return *key && strchr("MCSAHs", *key) && key[1] == '-';
}

/* `which-key--key-description<': special keys, single characters, function
 * keys, keys with modifiers, then the rest. */
static bool key_less(const char *a, const char *b, bool alphabetically) {
  if (!*a || !*b)
    return !*a && *b;
  bool a_is = is_special(a), b_is = is_special(b);
  if (a_is && b_is)
    return strncmp(a, b, 3) == 0 ? key_less(a + 3, b + 3, alphabetically)
                                 : string_less(a, b, alphabetically);
  if (a_is || b_is)
    return a_is;
  a_is = character_count(a, strlen(a)) == 1;
  b_is = character_count(b, strlen(b)) == 1;
  if (a_is && b_is)
    return string_less(a, b, alphabetically);
  if (a_is || b_is)
    return a_is;
  int a_number = function_key(a), b_number = function_key(b);
  if (a_number >= 0 && b_number >= 0)
    return a_number < b_number;
  if (a_number >= 0 || b_number >= 0)
    return a_number >= 0;
  a_is = is_modified(a);
  b_is = is_modified(b);
  if (a_is && b_is)
    return *a == *b ? key_less(a + 2, b + 2, alphabetically)
                    : string_less(a, b, alphabetically);
  if (a_is || b_is)
    return a_is;
  return string_less(a, b, alphabetically);
}

static const char *last_key(const char *keys) {
  const char *space = strrchr(keys, ' ');
  return space ? space + 1 : keys;
}

static bool entry_less(const Entry *a, const Entry *b, const char *order) {
  if (strcmp(order, "which-key-description-order") == 0) {
    sort_uppercase_first = true;
    char *x = strdup(a->name), *y = strdup(b->name);
    for (char *at = x; *at; at++)
      *at |= *at >= 'A' && *at <= 'Z' ? 32 : 0;
    for (char *at = y; *at; at++)
      *at |= *at >= 'A' && *at <= 'Z' ? 32 : 0;
    bool less = strcmp(x, y) < 0;
    free(x);
    free(y);
    return less;
  }
  if (strcmp(order, "which-key-prefix-then-key-order") == 0 &&
      a->group != b->group)
    return b->group; /* Sic: this is what Emacs does */
  if (strcmp(order, "which-key-prefix-then-key-order-reverse") == 0 &&
      a->group != b->group)
    return a->group;
  if (strcmp(order, "which-key-local-then-key-order") == 0 &&
      a->local != b->local)
    return a->local;
  return key_less(last_key(a->keys), last_key(b->keys),
                  strcmp(order, "which-key-key-order-alpha") == 0);
}

static void sort_entries(Entries *entries) {
  char *order = text_option("which-key-sort-order", "");
  sort_uppercase_first = flag("which-key-sort-uppercase-first");
  for (size_t i = 1; *order && i < entries->count; i++) {
    Entry entry = entries->items[i];
    size_t at = i;
    for (; at && entry_less(&entry, &entries->items[at - 1], order); at--)
      entries->items[at] = entries->items[at - 1];
    entries->items[at] = entry;
  }
  free(order);
}

/// Descriptions

static Lisp car_or_nil(Lisp value) {
  return lisp_is_cons(value) ? lisp_car_borrowed(value) : LISP_NIL;
}

static Lisp cdr_or_nil(Lisp value) {
  return lisp_is_cons(value) ? lisp_cdr_borrowed(value) : LISP_NIL;
}

static void replace_text(char **text, Lisp regexp, Lisp replacement) {
  if (!lisp_is_string(replacement))
    return;
  char *made = NULL;
  if (lisp_is_string(regexp)) {
    Lisp subject = lisp_string(*text);
    const Lisp arguments[] = {regexp, replacement, subject, LISP_T};
    Lisp result = lisp_call_named("replace-regexp-in-string", 4, arguments);
    if (lisp_is_string(result))
      made = strdup(lisp_c_string(result));
    lisp_drop(&result);
    lisp_drop(&subject);
  } else {
    made = strdup(lisp_c_string(replacement));
  }
  if (made) {
    free(*text);
    *text = made;
  }
}

/* Change KEYS and DESCRIPTION by the first element of ALIST that matches, or
 * by each. */
static bool replace_by(Lisp alist, char **keys, char **description,
                       bool *hidden) {
  bool all = flag("which-key-allow-multiple-replacements"), replaced = false;
  for (; lisp_is_cons(alist); alist = lisp_cdr_borrowed(alist)) {
    Lisp element = lisp_car_borrowed(alist);
    Lisp match = car_or_nil(element), new = cdr_or_nil(element);
    if (!lisp_is_cons(match))
      continue; /* For a major mode */
    Lisp key_regexp = car_or_nil(match), regexp = cdr_or_nil(match);
    if ((lisp_is_string(key_regexp) &&
         !matches(lisp_c_string(key_regexp), *keys)) ||
        (lisp_is_string(regexp) &&
         !matches(lisp_c_string(regexp), *description)))
      continue;
    replaced = true;
    if (lisp_is_procedure(new)) {
      Lisp old_keys = lisp_string(*keys), old = lisp_string(*description);
      Lisp pair = lisp_cons(old_keys, old), made = lisp_call_1(new, pair);
      *hidden = !lisp_is_cons(made);
      replace_text(keys, LISP_NIL, car_or_nil(made));
      replace_text(description, LISP_NIL, cdr_or_nil(made));
      lisp_drop(&made);
      lisp_drop(&pair);
      lisp_drop(&old);
      lisp_drop(&old_keys);
    } else if (lisp_is_cons(new)) {
      replace_text(keys, key_regexp, car_or_nil(new));
      replace_text(description, regexp, cdr_or_nil(new));
    } else if (!lisp_nil_p(new)) {
      *hidden = true;
    }
    if (!all)
      break;
  }
  return replaced;
}

/* `which-key--maybe-replace' */
static void replace(char **keys, char **description, bool *hidden) {
  *hidden = false;
  Lisp alist = option("which-key-replacement-alist");
  Lisp mode = option("major-mode"), for_mode = LISP_NIL;
  for (Lisp at = alist; lisp_is_symbol(mode) && lisp_is_cons(at);
       at = lisp_cdr_borrowed(at)) {
    Lisp element = lisp_car_borrowed(at);
    if (lisp_is_symbol(car_or_nil(element)) &&
        lisp_is_eq(car_or_nil(element), mode)) {
      for_mode = cdr_or_nil(element);
      break;
    }
  }
  if (!replace_by(for_mode, keys, description, hidden) ||
      flag("which-key-allow-multiple-replacements"))
    replace_by(alist, keys, description, hidden);
  lisp_drop(&mode);
  lisp_drop(&alist);
}

static char *highlight_face(const char *command) {
  Lisp list = option("which-key-highlighted-command-list");
  char *face = NULL;
  for (Lisp at = list; !face && lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp element = lisp_car_borrowed(at), chosen = cdr_or_nil(element);
    Lisp regexp = lisp_is_cons(element) ? car_or_nil(element) : element;
    if (lisp_is_string(regexp) && matches(lisp_c_string(regexp), command))
      face = strdup(lisp_is_symbol(chosen) && !lisp_nil_p(chosen)
                        ? lisp_symbol_name(chosen)
                        : HIGHLIGHT_FACE);
  }
  lisp_drop(&list);
  return face;
}

/* The first line of what COMMAND says about itself, or NULL. */
static char *docstring(const char *command) {
  bool found = false;
  Lisp function = lisp_lookup(command, &found);
  char *text = NULL;
  if (found && lisp_is_procedure(function)) {
    Lisp documentation = lisp_procedure_documentation(function);
    if (lisp_is_string(documentation))
      text = strndup(lisp_c_string(documentation),
                     strcspn(lisp_c_string(documentation), "\n"));
    lisp_drop(&documentation);
  }
  lisp_drop(&function);
  return text;
}

static void truncate_to(char **text, size_t length) {
  (*text)[character_offset(*text, length)] = '\0';
}

/* Cut the description and docstring of ENTRY to the maximum length. */
static void limit_length(Entry *entry, int available) {
  Lisp value = option("which-key-max-description-length");
  int most = lisp_is_int(value)      ? (int)lisp_c_int(value)
             : lisp_is_number(value) ? (int)(lisp_to_double(value) * available)
                                     : -1;
  lisp_drop(&value);
  size_t length = character_count(entry->description,
                                  strlen(entry->description));
  size_t doc_length =
      entry->docstring
          ? character_count(entry->docstring, strlen(entry->docstring))
          : 0;
  if (most < 0 || length + doc_length <= (size_t)most)
    return;
  char *dots = text_option("which-key-ellipsis", "");
  size_t dots_length = character_count(dots, strlen(dots));
  size_t kept = (size_t)most > dots_length ? (size_t)most - dots_length : 0;
  char **last = entry->docstring && kept > length ? &entry->docstring
                                                  : &entry->description;
  truncate_to(last, last == &entry->docstring ? kept - length : kept);
  char *cut = malloc(strlen(*last) + strlen(dots) + 1);
  if (cut) {
    strcat(strcpy(cut, *last), dots);
    free(*last);
    *last = cut;
  }
  if (last == &entry->description) {
    free(entry->docstring);
    entry->docstring = NULL;
  }
  free(dots);
}

/* Turn commands into what to show: `which-key--format-and-replace'. */
static void describe(Entries *entries, int available) {
  char *group_prefix = text_option("which-key-prefix-prefix", "");
  Lisp docstrings = option("which-key-show-docstrings");
  size_t kept = 0;
  for (size_t i = 0; i < entries->count; i++) {
    Entry *entry = &entries->items[i];
    char *keys = strdup(entry->keys);
    entry->description = strdup(entry->name);
    entry->face = highlight_face(entry->name);
    bool hidden = false;
    replace(&keys, &entry->description, &hidden);
    if (hidden) {
      free(keys);
      entry_free(entry);
      continue;
    }
    entry->key = strdup(last_key(keys));
    free(keys);
    if (strncmp(entry->description, "group:", 6) == 0)
      memmove(entry->description, entry->description + 6,
              strlen(entry->description + 6) + 1);
    if (entry->group) {
      char *text = NULL;
      if (asprintf(&text, "%s%s", group_prefix, entry->description) >= 0) {
        free(entry->description);
        entry->description = text;
      }
    } else if (!lisp_nil_p(docstrings)) {
      char *doc = docstring(entry->name);
      if (doc && named(docstrings, "docstring-only")) {
        free(entry->description);
        entry->description = doc;
        free(entry->face);
        entry->face = strdup(DOCSTRING_FACE);
      } else if (doc) {
        char *text = NULL;
        if (asprintf(&text, " %s", doc) >= 0)
          entry->docstring = text;
        free(doc);
      }
    }
    if (!entry->face)
      entry->face = strdup(entry->group   ? GROUP_FACE
                           : entry->local ? LOCAL_FACE
                                          : COMMAND_FACE);
    limit_length(entry, available);
    entries->items[kept++] = *entry;
  }
  entries->count = kept;
  lisp_drop(&docstrings);
  free(group_prefix);
}

/// Pages

typedef struct {
  int key, text, total; /* Widths; without the padding between columns */
} Column;

typedef struct {
  int first, count; /* Columns */
  int width;
} Page;

typedef struct {
  int lines; /* In each column but the last */
  int column_count, page_count;
  int height;
  Column *columns;
  Page *pages;
} Layout;

static void layout_free(Layout *layout) {
  free(layout->columns);
  free(layout->pages);
  *layout = (Layout){0};
}

/* `which-key--list-to-pages'; no pages if a column doesn't fit. */
static Layout lay_out(const Entries *entries, int lines, int available) {
  int separator_width, padding, narrowest, most_columns;
  char *separator = text_option("which-key-separator", " : ");
  separator_width = width(separator);
  free(separator);
  padding = integer_option("which-key-add-column-padding", 0);
  narrowest = integer_option("which-key-min-column-description-width", 0);
  most_columns = integer_option("which-key-max-display-columns", 0);

  int count = (int)entries->count;
  Layout layout = {.lines = lines, .column_count = (count + lines - 1) / lines};
  layout.columns = calloc((size_t)layout.column_count, sizeof(Column));
  layout.pages = calloc((size_t)layout.column_count, sizeof(Page));
  if (!layout.columns || !layout.pages)
    abort();
  for (int c = 0; c < layout.column_count; c++) {
    Column *column = &layout.columns[c];
    column->text = narrowest;
    for (int i = c * lines; i < count && i < (c + 1) * lines; i++) {
      const Entry *entry = &entries->items[i];
      int key = width(entry->key);
      int text = width(entry->description) +
                 (entry->docstring ? width(entry->docstring) : 0);
      column->key = key > column->key ? key : column->key;
      column->text = text > column->text ? text : column->text;
    }
    column->key += padding;
    int room = available - column->key - separator_width;
    column->text = column->text < room ? column->text : room;
    column->total = column->key + separator_width + column->text;
    if (column->total > available) {
      layout.page_count = 0;
      return layout;
    }
    Page *page = &layout.pages[layout.page_count ? layout.page_count - 1 : 0];
    if (!layout.page_count || (most_columns && page->count >= most_columns) ||
        page->width + 1 + column->total > available) {
      page = &layout.pages[layout.page_count++];
      *page = (Page){.first = c, .count = 1, .width = column->total};
    } else {
      page->count++;
      page->width += 1 + column->total;
    }
  }
  layout.height = layout.page_count > 1 || count > lines ? lines : count;
  return layout;
}

/* `which-key--create-pages-1' */
static Layout best_layout(const Entries *entries, int lines, int available,
                          int fewest_lines, bool vertical) {
  Layout layout = lay_out(entries, lines, available);
  while (!vertical && layout.page_count == 1 && lines > fewest_lines &&
         lines > 1) {
    Layout lower = lay_out(entries, --lines, available);
    if (lower.page_count != 1) {
      layout_free(&lower);
      break;
    }
    layout_free(&layout);
    layout = lower;
  }
  return layout;
}

/// What is shown

static struct {
  bool visible;
  bool automatic; /* It goes when the key sequence ends */
  bool asking;    /* The next key says what to do with it */
  KeyChord prefix;
  KeyChordMap *map; /* That PREFIX is for; NULL for every keymap */
  char *title;
  Entries entries;
  Layout layout;
  int page;
  Buffer *buffer;
  uint64_t buffer_generation;
  Window *window;
  uint64_t window_generation;
  Window *source; /* Selected when the popup came */
  uint64_t source_generation;
} popup;

static Buffer *popup_buffer(void) {
  return foreign_lifetime_is_live(popup.buffer, popup.buffer_generation)
             ? popup.buffer
             : NULL;
}

static Window *popup_window(void) {
  return foreign_lifetime_is_live(popup.window, popup.window_generation) &&
                 popup.window->buffer == popup_buffer()
             ? popup.window
             : NULL;
}

typedef struct {
  int lines, columns;
} Size;

static Size test_limits; /* Instead of what the frame has room for */

/* `which-key--side-window-max-dimensions' */
static Size popup_limits(Side where) {
  if (test_limits.lines)
    return test_limits;
  int lines = 24, columns = 80;
  const Window *root = selected_frame ? selected_frame->wm.root : NULL;
  if (root && selected_frame->line_height > 0 &&
      selected_frame->column_width > 0) {
    lines = (int)(root->height / selected_frame->line_height + 0.01f);
    columns = (int)(root->width / selected_frame->column_width);
    columns -= (int)((selected_frame->left_fringe_width +
                      selected_frame->right_fringe_width) /
                     selected_frame->column_width);
  }
  bool beside = where == AT_LEFT || where == AT_RIGHT;
  Size size = {
      .lines = beside ? lines - 1
                      : size_option("which-key-side-window-max-height", 0.25,
                                    lines),
      .columns = beside ? size_option("which-key-side-window-max-width", 0.333,
                                      columns)
                        : columns,
  };
  /* Emacs leaves room for characters that turn out wider than they claim. */
  size.columns -= 3 + integer_option("which-key-unicode-correction", 3);
  if (size.columns < 0)
    size.columns = 0;
  return size;
}

static char *prefix_text(void) {
  char *keys = keychord_notation(&popup.prefix);
  char *text = key_sequence_description(keys, prefix_place() != PREFIX_LEFT);
  free(keys);
  return text;
}

/* `which-key--maybe-get-prefix-title' */
static char *prefix_title(const char *keys) {
  if (!*keys)
    return strdup("");
  Lisp titles = option("which-key--prefix-title-alist");
  char *title = NULL;
  for (Lisp at = titles; !title && lisp_is_cons(at);
       at = lisp_cdr_borrowed(at)) {
    Lisp pair = lisp_car_borrowed(at);
    if (lisp_is_string(car_or_nil(pair)) && lisp_is_string(cdr_or_nil(pair)) &&
        strcmp(lisp_c_string(lisp_car_borrowed(pair)), keys) == 0)
      title = strdup(lisp_c_string(lisp_cdr_borrowed(pair)));
  }
  lisp_drop(&titles);
  if (title)
    return title;
  char *key_text = strdup(keys), *text = strdup("");
  bool hidden;
  replace(&key_text, &text, &hidden);
  free(key_text);
  if (*text)
    return text;
  PrefixPlace place = prefix_place();
  char *name = keymap_name(keys);
  bool framed = (place == PREFIX_TOP || place == PREFIX_BOTTOM ||
                 place == PREFIX_MODE_LINE) &&
                side() == AT_BOTTOM && flag("echo-keystrokes");
  if (name && (place == PREFIX_ECHO || framed)) {
    free(text);
    return name;
  }
  free(name);
  if (framed) {
    free(text);
    if (asprintf(&text, "Following %s", keys) < 0)
      text = strdup("");
  }
  return text;
}

/* "Control-X-prefix (1 of 6) [C-h paging/help]" */
static void put_status(Styled *out) {
  char note[64];
  put_text(out, popup.title, NOTE_FACE);
  if (popup.layout.page_count > 1) {
    snprintf(note, sizeof(note), " (%d of %d)", popup.page + 1,
             popup.layout.page_count);
    put_text(out, note, NOTE_FACE);
  }
  put_text(out, " ", NULL);
  bool help_prefix = popup.prefix.length == 1 && popup.prefix.keys[0] == KEY_H &&
                     popup.prefix.mods[0] == MOD_CONTROL;
  if (flag("which-key-use-C-h-commands") && !help_prefix)
    put_text(out, "[C-h paging/help]", NOTE_FACE);
}

static void put_key(Styled *out, const char *key) {
  Lisp special = option("which-key-special-keys");
  const char *found = NULL;
  size_t length = 0;
  for (Lisp at = special; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp name = lisp_car_borrowed(at);
    const char *here =
        lisp_is_string(name) ? strstr(key, lisp_c_string(name)) : NULL;
    if (here && (!found || here < found)) {
      found = here;
      length = lisp_string_length(name);
    }
  }
  if (found) { /* Only its first letter, inverted */
    put(out, key, (size_t)(found - key), KEY_FACE, NULL);
    put(out, found, character_offset(found, 1), SPECIAL_KEY_FACE, NULL);
    put_text(out, found + length, KEY_FACE);
  } else {
    put_text(out, key, KEY_FACE);
  }
  lisp_drop(&special);
}

static void put_row(Styled *out, const Page *page, int row,
                    const char *separator) {
  const Layout *layout = &popup.layout;
  for (int c = page->first; c < page->first + page->count; c++) {
    if (c > page->first)
      put_text(out, " ", NULL);
    size_t i = (size_t)(c * layout->lines + row);
    if (row >= layout->lines || i >= popup.entries.count)
      continue;
    const Entry *entry = &popup.entries.items[i];
    const Column *column = &layout->columns[c];
    put_spaces(out, column->key - width(entry->key));
    put_key(out, entry->key);
    put_text(out, separator, SEPARATOR_FACE);
    put(out, entry->description, strlen(entry->description), entry->face,
        entry->group ? NULL : entry->name);
    int text = width(entry->description);
    if (entry->docstring) {
      put_text(out, entry->docstring, DOCSTRING_FACE);
      text += width(entry->docstring);
    }
    put_spaces(out, column->text - text);
  }
}

/* What the buffer shows: `which-key--process-page'. */
static void compose(Styled *out) {
  const Page *page = &popup.layout.pages[popup.page];
  PrefixPlace place = prefix_place();
  char *separator = text_option("which-key-separator", " : ");
  char *prefix = prefix_text(), count[32] = "";
  /* The echo area can't show the prefix if Emacs isn't echoing. */
  bool repeats_prefix = !flag("echo-keystrokes") || side() != AT_BOTTOM;
  Lisp echo = option("echo-keystrokes");
  if (lisp_is_number(echo) && lisp_to_double(echo) == 0.0)
    repeats_prefix = true;
  lisp_drop(&echo);

  int rows = popup.layout.lines;
  int cells = (int)popup.entries.count - page->first * popup.layout.lines;
  rows = cells < rows ? cells : rows;
  int first_width = 0;
  if (place == PREFIX_LEFT) {
    if (popup.layout.page_count > 1)
      snprintf(count, sizeof(count), "%d/%d", popup.page + 1,
               popup.layout.page_count);
    int counted = popup.layout.page_count > 1 ? width(count) : 3;
    first_width = 2 + (width(prefix) > counted ? width(prefix) : counted);
  }
  if (place == PREFIX_TOP) {
    if (repeats_prefix) {
      put_text(out, prefix, KEY_FACE);
      put_text(out, " ", NULL);
    }
    put_status(out);
    put_text(out, "\n", NULL);
  }
  int total = place == PREFIX_LEFT && popup.layout.height > 1 && rows < 2 ? 2
                                                                         : rows;
  for (int row = 0; row < total; row++) {
    if (row)
      put_text(out, "\n", NULL);
    if (place == PREFIX_LEFT) {
      const char *text = row == 0 ? prefix : row == 1 ? count : "";
      put_text(out, text, row ? SEPARATOR_FACE : KEY_FACE);
      put_spaces(out, first_width - width(text));
    }
    if (row < rows)
      put_row(out, page, row, separator);
  }
  if (place == PREFIX_BOTTOM) {
    put_text(out, "\n", NULL);
    if (repeats_prefix) {
      put_text(out, prefix, KEY_FACE);
      put_text(out, " ", NULL);
    }
    put_status(out);
  }
  free(prefix);
  free(separator);
}

static void echo(const Styled *styled) {
  echo_message(styled_text(styled));
  for (size_t i = 0; i < styled->span_count; i++)
    echo_message_face(styled->spans[i].start, styled->spans[i].end,
                      styled->spans[i].face);
}

static Buffer *prepare_buffer(void) {
  Buffer *buffer = popup_buffer();
  if (buffer)
    return buffer;
  char *name = text_option("which-key-buffer-name", " *which-key*");
  buffer = get_buffer_create(name);
  free(name);
  popup.buffer = buffer;
  popup.buffer_generation = buffer->foreign_generation;
  static const struct {
    const char *name;
    bool on;
  } settings[] = {{"truncate-lines", true},
                  {"mode-line-format", false},
                  {"cursor-in-non-selected-windows", false}};
  for (size_t i = 0; i < sizeof(settings) / sizeof(*settings); i++) {
    Lisp symbol = lisp_symbol(settings[i].name);
    buffer_set(symbol, settings[i].on ? LISP_T : LISP_NIL, buffer);
    lisp_drop(&symbol);
  }
  Buffer *saved = current_buffer;
  current_buffer = buffer;
  run_hook("which-key-init-buffer-hook");
  current_buffer = saved;
  return buffer;
}

static void fill_buffer(Buffer *buffer, const Styled *styled) {
  clear_text_properties(buffer);
  buffer_edit_replace(buffer, 0, rope_char_length(buffer->rope),
                      styled_text(styled), styled->bytes.length, 0, NULL, NULL);
  buffer->pt = 0;
  Lisp face = lisp_symbol("face"), command = lisp_symbol("which-key-command");
  for (size_t i = 0; i < styled->span_count; i++) {
    const Span *span = &styled->spans[i];
    Lisp value = lisp_symbol(span->face);
    put_text_property(buffer, span->start, span->end, face, value);
    lisp_drop(&value);
    if (span->command) {
      value = lisp_symbol(span->command);
      put_text_property(buffer, span->start, span->end, command, value);
      lisp_drop(&value);
    }
  }
  lisp_drop(&command);
  lisp_drop(&face);
}

static void show_page(void) {
  if (!popup.layout.page_count) {
    char *keys = keychord_notation(&popup.prefix);
    message("%s- which-key can't show keys: There is not enough space based on "
            "your settings and frame size.",
            keys);
    free(keys);
    return;
  }
  PrefixPlace place = prefix_place();
  Side where = side();
  Buffer *buffer = prepare_buffer();
  Styled page = {0};
  compose(&page);
  fill_buffer(buffer, &page);
  int lines = 1;
  for (const char *at = styled_text(&page); *at; at++)
    lines += *at == '\n';
  styled_free(&page);

  if (place == PREFIX_ECHO || place == PREFIX_MODE_LINE) {
    Styled line = {0};
    char *prefix = prefix_text();
    if (place == PREFIX_MODE_LINE)
      put_text(&line, " ", NULL);
    put_text(&line, prefix, place == PREFIX_ECHO ? NULL : KEY_FACE);
    put_text(&line, " ", NULL);
    put_status(&line);
    free(prefix);
    if (place == PREFIX_ECHO) {
      echo(&line);
    } else {
      Lisp symbol = lisp_symbol("mode-line-format");
      Lisp text = lisp_string(styled_text(&line));
      buffer_set(symbol, text, buffer);
      lisp_drop(&text);
      lisp_drop(&symbol);
    }
    styled_free(&line);
  }

  Window *window = popup_window();
  if (!window) {
    static const WindowSide sides[] = {WINDOW_BELOW, WINDOW_ABOVE, WINDOW_LEFT,
                                       WINDOW_RIGHT};
    window = split_frame(sides[where], buffer);
    if (!window)
      return;
    popup.window = window;
    popup.window_generation = window->foreign_generation;
    popup.source = selected_frame->wm.selected;
    popup.source_generation = popup.source->foreign_generation;
  }
  if (where == AT_BOTTOM || where == AT_TOP)
    window_fix_lines(window, lines + (place == PREFIX_MODE_LINE ? 1 : 0));
  else
    window_fix_columns(window, popup.layout.pages[popup.page].width);
  window->point = 0;
  window->scrollx = window->scrolly = 0;
  popup.visible = true;
}

/* `which-key--create-pages' for the bindings collected. */
static void create_pages(void) {
  Side where = side();
  PrefixPlace place = prefix_place();
  Size most = popup_limits(where);
  bool framed = place == PREFIX_TOP || place == PREFIX_BOTTOM;
  int lines = most.lines - (framed ? 1 : 0), columns = most.columns;
  if (place == PREFIX_LEFT) {
    char *prefix = prefix_text();
    columns -= 2 + width(prefix);
    free(prefix);
  }
  int fewest = integer_option("which-key-min-display-lines", 1);
  sort_entries(&popup.entries);
  describe(&popup.entries, most.columns);
  layout_free(&popup.layout);
  if (lines > 0 && columns > 0 && popup.entries.count)
    popup.layout =
        best_layout(&popup.entries, lines, columns,
                    fewest < lines ? fewest : lines,
                    where == AT_LEFT || where == AT_RIGHT ||
                        integer_option("which-key-max-display-columns", 0) == 1);
  popup.page = 0;
}

static void forget_contents(void) {
  entries_free(&popup.entries);
  layout_free(&popup.layout);
  free(popup.title);
  popup.title = NULL;
  popup.page = 0;
}

/* Show what MAP, or every map, has after PREFIX. */
static void create_and_show(KeyChordMap *map, const KeyChord *prefix,
                            const char *title) {
  forget_contents();
  popup.prefix = *prefix;
  popup.map = map;
  char *keys = keychord_notation(prefix);
  popup.title = title ? strdup(title) : prefix_title(keys);
  /* Keys being typed can go on with those of any keymap. */
  if (map && map != pending_keymap())
    collect(&popup.entries, map, prefix, map != &keymap);
  else
    collect_all(&popup.entries, prefix);
  if (popup.entries.count) {
    create_pages();
    show_page();
  } else {
    message("%s-  which-key: There are no keys to show", keys);
  }
  free(keys);
}

static void show_again(void) {
  KeyChord prefix = popup.prefix;
  char *title = strdup(popup.title ? popup.title : "");
  create_and_show(popup.map, &prefix, title);
  free(title);
}

bool which_key_visible(void) { return popup.visible; }
bool which_key_reads_key(void) { return popup.asking; }
bool which_key_pages_by_hand(void) {
  return popup.visible && !popup.automatic && flag("which-key-use-C-h-commands");
}

/* Clicking the popup selected it: go back. */
static void select_source_window(void) {
  WindowManager *wm = &selected_frame->wm;
  if (!foreign_lifetime_is_live(popup.source, popup.source_generation))
    return;
  if (wm->selected != popup.source) {
    wm->selected->is_selected = false;
    popup.source->is_selected = true;
    wm->selected = popup.source;
  }
  if (current_buffer != popup.source->buffer) {
    current_buffer = popup.source->buffer;
    current_buffer->pt = popup.source->point;
  }
}

void which_key_hide(void) {
  if (!popup.visible)
    return;
  popup.visible = popup.automatic = popup.asking = false;
  forget_contents();
  popup.prefix = (KeyChord){0};
  Window *window = popup_window();
  popup.window = NULL;
  if (window) {
    if (selected_frame->wm.selected == window)
      select_source_window();
    remove_window(window);
  }
  if (flag("which-key--secondary-timer-active")) {
    call("which-key--start-timer", 0, NULL);
  }
}

/// Keys for the popup

static void turn_page(int by) {
  int count = popup.layout.page_count;
  if (count)
    popup.page = ((popup.page + by) % count + count) % count;
  show_page();
}

void which_key_ask(void) {
  if (!popup.visible)
    return;
  Styled prompt = {0};
  char *prefix = prefix_text(), *separator = text_option("which-key-separator",
                                                         " : ");
  if (!popup.prefix.length) {
    put_text(&prompt, " ", NOTE_FACE);
    put_text(&prompt, popup.title, NOTE_FACE);
  }
  put_text(&prompt, prefix, NULL);
  static const char *const choices[][2] = {
      {"  n", "next-page,"}, {" p", "previous-page,"},
      {" u", "undo-key,"},   {" d", "toggle-docstrings,"},
      {" h", "help,"},       {" a", "abort"},
      {" 1..9", "digit-arg"}};
  for (size_t i = 0; i < sizeof(choices) / sizeof(*choices); i++) {
    put_text(&prompt, choices[i][0], NOTE_FACE);
    put_text(&prompt, separator, NOTE_FACE);
    put_text(&prompt, choices[i][1], NOTE_FACE);
  }
  echo(&prompt);
  styled_free(&prompt);
  free(separator);
  free(prefix);
  popup.asking = true;
}

static void describe_keys(void) {
  KeyChordMap *map = pending_keymap();
  char *keys = keychord_notation(map ? &map->current_chord : &popup.prefix);
  which_key_hide();
  forget_pending_keys();
  clear_minibuffer_message();
  Lisp prefix = lisp_string(keys);
  call("describe-prefix-bindings", 1, &prefix);
  lisp_drop(&prefix);
  free(keys);
}

/* `which-key-undo-key' */
static void undo_key(void) {
  KeyChordMap *map = pending_keymap();
  if (map && --map->current_chord.length) {
    create_and_show(map, &map->current_chord, NULL);
    return;
  }
  forget_pending_keys();
  popup.automatic = false;
  create_and_show(NULL, &(KeyChord){0}, "Top-level bindings");
}

static void toggle_docstrings(void) {
  Lisp shown = option("which-key-show-docstrings");
  if (!named(shown, "docstring-only")) {
    Lisp symbol = lisp_symbol("which-key-show-docstrings");
    Lisp set = lisp_setq_impl(symbol, lisp_nil_p(shown) ? LISP_T : LISP_NIL);
    lisp_drop(&set);
    lisp_drop(&symbol);
  }
  lisp_drop(&shown);
  show_again();
}

/* `which-key-C-h-map' */
void which_key_read_key(const char *notation) {
  popup.asking = false;
  char key = notation[0];
  if (strncmp(notation, "C-", 2) == 0 && notation[2] && !notation[3])
    key = notation[2] == 'g' ? 'a' : notation[2];
  else if (notation[1])
    key = '\0';
  switch (key) {
  case 'a':
    which_key_hide();
    forget_pending_keys();
    prefix_arg_prepare((PrefixArg){0});
    message("Quit");
    return;
  case 'd':
    toggle_docstrings();
    return;
  case 'h':
    describe_keys();
    return;
  case 'n':
    turn_page(1);
    return;
  case 'p':
    turn_page(-1);
    return;
  case 'u':
    undo_key();
    return;
  default:
    if (key >= '1' && key <= '9')
      prefix_arg_prepare((PrefixArg){PREFIX_NUMBER, key - '0'});
    turn_page(0);
  }
}

void which_key_help(void) {
  KeyChordMap *map = pending_keymap();
  if (popup.visible && flag("which-key-use-C-h-commands"))
    which_key_ask();
  else if (map && flag("which-key-mode--enabled") && flag("which-key-show-early-on-C-h"))
    popup.automatic = true, create_and_show(map, &map->current_chord, NULL);
  else
    describe_keys();
}

bool which_key_run_command_at(Buffer *buffer, size_t position) {
  if (!popup.visible || !buffer || buffer != popup_buffer())
    return false;
  Lisp property = lisp_symbol("which-key-command");
  Lisp name = get_text_property(buffer, position, property);
  Lisp command = lisp_is_symbol(name) && !lisp_nil_p(name)
                     ? lisp_lookup(lisp_symbol_name(name), NULL)
                     : lisp_own(LISP_NIL);
  lisp_drop(&name);
  lisp_drop(&property);
  bool runs = lisp_is_procedure(command) && lisp_true_p(lisp_commandp(command));
  if (runs) {
    /* As if its keys had been typed. */
    select_source_window();
    which_key_hide();
    forget_pending_keys();
    clear_minibuffer_message();
    Lisp result = call_interactively(command);
    lisp_drop(&result);
  }
  lisp_drop(&command);
  return runs;
}

/// Lisp

static bool any_matches(const char *name, const char *text) {
  Lisp list = option(name);
  bool found = false;
  for (Lisp at = list; !found && lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp regexp = lisp_car_borrowed(at);
    found = lisp_is_string(regexp) && matches(lisp_c_string(regexp), text);
  }
  lisp_drop(&list);
  return found;
}

/* `which-key--update': what the idle timer runs. */
static Lisp update(void) {
  KeyChordMap *map = pending_keymap();
  if (popup.asking)
    return LISP_NIL;
  if (!map) {
    if (popup.automatic)
      which_key_hide();
    return LISP_NIL;
  }
  char *keys = keychord_notation(&map->current_chord);
  bool wanted = !flag("which-key-inhibit") &&
                (!flag("which-key-allow-regexps") ||
                 any_matches("which-key-allow-regexps", keys)) &&
                !any_matches("which-key-inhibit-regexps", keys);
  free(keys);
  Size limits = popup_limits(side());
  bool same = popup.visible && popup.map == map &&
              popup.prefix.length == map->current_chord.length &&
              memcmp(popup.prefix.keys, map->current_chord.keys,
                     popup.prefix.length * sizeof(int)) == 0 &&
              memcmp(popup.prefix.mods, map->current_chord.mods,
                     popup.prefix.length * sizeof(int)) == 0;
  if (!wanted || limits.lines <= 0 || limits.columns <= 0 || same)
    return LISP_NIL;
  popup.automatic = true;
  create_and_show(map, &map->current_chord, NULL);
  Lisp delay = option("which-key-idle-secondary-delay");
  if (lisp_is_number(delay) && !flag("which-key--secondary-timer-active")) {
    const Lisp arguments[] = {delay, LISP_T};
    call("which-key--start-timer", 2, arguments);
  }
  lisp_drop(&delay);
  return LISP_NIL;
}

static Lisp hide(void) {
  which_key_hide();
  return LISP_NIL;
}

static Lisp show_top_level(void) {
  popup.automatic = false;
  create_and_show(NULL, &(KeyChord){0}, "Top-level bindings");
  return LISP_NIL;
}

static Lisp show_major_mode(void) {
  KeyChordMap *map = current_local_map(current_buffer);
  if (!map || !map->count) {
    message("which-key: No map named %s", "for this major mode");
    return LISP_NIL;
  }
  popup.automatic = false;
  create_and_show(map, &(KeyChord){0}, "Major-mode bindings");
  return LISP_NIL;
}

/* Show the keys after KEYS, as if they had been typed. */
static Lisp create_buffer_and_show(Lisp keys) {
  if (!lisp_is_string(keys))
    lisp_wrong_type_arg("which-key--create-buffer-and-show", 1, keys);
  KeyChord prefix = {0};
  if (!parse_keychord_notation(lisp_c_string(keys), &prefix))
    lisp_errorf("which-key--create-buffer-and-show", "%s is not a key",
                lisp_c_string(keys));
  KeyChordMap *map = &keymap;
  for (size_t i = keymap_stack_count; i > 0 && map == &keymap; i--)
    for (size_t j = 0; keymap_stack[i - 1] && j < keymap_stack[i - 1]->count;
         j++)
      if (keychord_has_prefix(&keymap_stack[i - 1]->bindings[j].chord, &prefix))
        map = keymap_stack[i - 1];
  popup.automatic = false;
  create_and_show(map, &prefix, NULL);
  return get_or_make_buffer_object(popup_buffer());
}

static Lisp turn_page_lisp(Lisp by) {
  if (popup.visible)
    turn_page(lisp_is_int(by) ? (int)lisp_c_int(by) : 1);
  return LISP_NIL;
}

static Lisp command_at_point(void) {
  return lisp_from_bool(which_key_run_command_at(current_buffer,
                                                 current_buffer->pt));
}

static Lisp popup_window_lisp(void) {
  return popup.visible && popup_window()
             ? get_or_make_window_object(popup_window())
             : LISP_NIL;
}

/* For the tests: the text of each page showing BINDINGS, a list of
 * (KEYS . COMMAND), after PREFIX in LINES by COLUMNS. */
static Lisp page_texts(Lisp bindings, Lisp prefix, Lisp lines, Lisp columns) {
  forget_contents();
  popup.prefix = (KeyChord){0};
  parse_keychord_notation(lisp_c_string(prefix), &popup.prefix);
  popup.title = prefix_title(lisp_c_string(prefix));
  for (Lisp at = bindings; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp pair = lisp_car_borrowed(at);
    const char *name = lisp_c_string(cdr_or_nil(pair));
    add_entry(&popup.entries,
              (Entry){.keys = strdup(lisp_c_string(car_or_nil(pair))),
                      .name = strdup(name),
                      .group = strcmp(name, "prefix") == 0 ||
                               strncmp(name, "group:", 6) == 0});
  }
  test_limits = (Size){(int)lisp_c_int(lines), (int)lisp_c_int(columns)};
  create_pages();
  test_limits = (Size){0};
  LispVec texts = {0};
  for (popup.page = 0; popup.page < popup.layout.page_count; popup.page++) {
    Styled page = {0};
    compose(&page);
    lisp_vec_push(&texts, lisp_string(styled_text(&page)));
    styled_free(&page);
  }
  forget_contents();
  return lisp_vec_to_list(&texts);
}

void init_which_key(void) {
  lisp_c_define_gsubr("which-key--update-popup", 0, 0, 0, (Lisp(*)())update);
  lisp_c_define_gsubr("which-key--hide-popup", 0, 0, 0, (Lisp(*)())hide);
  lisp_c_define_gsubr("which-key--create-buffer-and-show", 1, 0, 0,
                      (Lisp(*)())create_buffer_and_show);
  lisp_c_define_gsubr("which-key--popup-window", 0, 0, 0,
                      (Lisp(*)())popup_window_lisp);
  lisp_c_define_gsubr("which-key-turn-page", 1, 0, 0,
                      (Lisp(*)())turn_page_lisp);
  lisp_c_define_gsubr("which-key--page-texts", 4, 0, 0,
                      (Lisp(*)())page_texts);
  lisp_c_define_gsubr("which-key-call-command-at-point", 0, 0, 0,
                      (Lisp(*)())command_at_point);
  lisp_c_define_gsubr("which-key-show-top-level", 0, 0, 0,
                      (Lisp(*)())show_top_level);
  finish_command("which-key-show-top-level", "", "Show top-level bindings.");
  lisp_c_define_gsubr("which-key-show-major-mode", 0, 0, 0,
                      (Lisp(*)())show_major_mode);
  finish_command("which-key-show-major-mode", "",
                 "Show top-level bindings in the map of the current major "
                 "mode.");
}
