#include "kmacro.h"
#include "function_keys.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "obsidian.h"
#include "minibuf.h"
#include "rope.h"
#include "search.h"
#include "text_input.h"
#include <stdlib.h>
#include <string.h>

typedef struct {
  int key, modifiers;
} Key;

typedef struct {
  Key *keys;
  size_t count, capacity;
} Keys;

static void append(Keys *keys, Key key) {
  if (keys->count == keys->capacity) {
    keys->capacity = keys->capacity * 2 + 32;
    keys->keys = realloc(keys->keys, keys->capacity * sizeof(*keys->keys));
    if (!keys->keys)
      abort();
  }
  keys->keys[keys->count++] = key;
}

/// Recording

static Keys recorded;
static bool recording;
static size_t sequence_start; /* Of the command being typed */

bool kmacro_recording(void) { return recording; }

void kmacro_record(int key, int modifiers, bool starts_sequence) {
  if (!recording || kmacro_executing())
    return;
  if (starts_sequence)
    sequence_start = recorded.count;
  append(&recorded, (Key){key, modifiers});
}

/// Execution

typedef struct Execution {
  Keys keys;
  size_t next;
  bool failed;
  struct Execution *outer;
} Execution;

static Execution *execution;

bool kmacro_executing(void) {
  return execution && !execution->failed;
}

bool kmacro_feed(void) {
  Execution *e = execution;
  if (!e || e->failed || e->next >= e->keys.count)
    return false;
  Key key = e->keys.keys[e->next++];
  if (key.key >= TEXT_KEYS)
    type_character((uint32_t)(key.key - TEXT_KEYS), 0);
  else
    process_key(key.key, key.modifiers);
  return true;
}

void kmacro_abort(void) {
  for (Execution *e = execution; e; e = e->outer)
    e->failed = true;
}

/// Lisp

/* Name every modifier of the arrow keys, too. */
static const char *recorded_name(Key key) {
  if (key.key < 256)
    return key_name(key.key, key.modifiers);
  static char name[64];
  snprintf(name, sizeof(name), "%s%s%s%s",
           key.modifiers & MOD_CONTROL ? "C-" : "",
           key.modifiers & MOD_ALT ? "M-" : "",
           key.modifiers & MOD_SHIFT ? "S-" : "", key_name(key.key, 0));
  return name;
}

static Lisp description(const Keys *keys) {
  char *text = NULL;
  size_t length = 0, capacity = 0;
  for (size_t i = 0; i < keys->count; i++) {
    const char *name = recorded_name(keys->keys[i]);
    size_t size = strlen(name);
    if (length + size + 2 > capacity) {
      capacity = (length + size + 2) * 2;
      text = realloc(text, capacity);
      if (!text)
        abort();
    }
    if (length)
      text[length++] = ' ';
    memcpy(text + length, name, size);
    length += size;
  }
  Lisp string = lisp_string_n(text ? text : "", length);
  free(text);
  return string;
}

/* Add the keys that WORD names.  As in `kbd', "abc" is three, but "C-a", "RET"
 * and "<f1>" are one. */
static bool append_word(Keys *keys, const char *word) {
  KeyChord chord = {0};
  if (parse_keychord_notation(word, &chord) && chord.length == 1) {
    append(keys, (Key){chord.keys[0], chord.mods[0]});
    return true;
  }
  size_t width;
  uint32_t character = utf8_decode(word, strlen(word), &width);
  if (!word[width]) {
    if (character < 160)
      return false;
    append(keys, (Key){TEXT_KEYS + (int)character, 0});
    return true;
  }
  if (word[1] == '-' || word[0] == '<')
    return false;
  for (; *word; word += width) {
    char one[8] = "";
    utf8_decode(word, strlen(word), &width);
    memcpy(one, word, width);
    if (!append_word(keys, one))
      return false;
  }
  return true;
}

static Keys parse_keys(const char *who, Lisp string) {
  if (!lisp_is_string(string))
    lisp_wrong_type_arg(who, 1, string);
  Keys keys = {0};
  char *copy = strdup(lisp_c_string(string)), *rest = copy;
  for (char *word; (word = strsep(&rest, " \n"));) {
    if (!*word)
      continue;
    if (!append_word(&keys, word)) {
      free(keys.keys);
      free(copy);
      lisp_errorf(who, "Invalid key sequence in a keyboard macro");
    }
  }
  free(copy);
  return keys;
}

/* (kmacro--start KEYS): record what is typed from now on, after KEYS if it is
 * not nil. */
static Lisp start_recording(Lisp initial) {
  if (recording)
    lisp_errorf("start-kbd-macro", "Already defining kbd macro");
  Keys first = {0};
  if (!lisp_nil_p(initial))
    first = parse_keys("start-kbd-macro", initial);
  free(recorded.keys);
  recorded = first;
  sequence_start = recorded.count;
  recording = true;
  return LISP_NIL;
}

/* (kmacro--end): stop, and return the keys before those of this command. */
static Lisp end_recording(void) {
  if (!recording)
    lisp_errorf("end-kbd-macro", "Not defining kbd macro");
  recording = false;
  recorded.count = sequence_start;
  return description(&recorded);
}

/* (kmacro--cancel) */
static Lisp cancel(void) {
  recording = false;
  return LISP_NIL;
}

/* (execute-kbd-macro KEYS &optional COUNT): true unless a command failed.
 * With COUNT zero, repeat until one does. */
static Lisp execute(Lisp macro, Lisp count_value) {
  Execution e = {.keys = parse_keys("execute-kbd-macro", macro), .outer = execution};
  int64_t count = count_value && !LISP_UNBOUND_P(count_value) &&
                          lisp_is_int(count_value)
                      ? lisp_c_int(count_value)
                      : 1;
  bool forever = count == 0;
  execution = &e;
  if (e.keys.count)
    for (; !e.failed && (forever || count > 0); count--) {
      e.next = 0;
      while (kmacro_feed())
        ;
    }
  execution = e.outer;
  free(e.keys.keys);
  return lisp_from_bool(!e.failed);
}

static Lisp executing(void) { return lisp_from_bool(kmacro_executing()); }

/* (kmacro--read-key PROMPT): a key from the keyboard, not from the macro. */
static Lisp read_live_key(Lisp prompt) {
  Execution *running = execution;
  execution = NULL;
  message("%s", lisp_c_string(prompt));
  Lisp key = lisp_string(read_key());
  execution = running;
  return key;
}

/* (kmacro--skip): leave out the rest of this repetition. */
static Lisp skip(void) {
  if (execution)
    execution->next = execution->keys.count;
  return LISP_NIL;
}

/// Repeating

static Key repeat_key;
static Lisp repeat_function;

/* (repeat-on-key KEY FUNCTION): if KEY is typed next, call FUNCTION. */
static Lisp repeat_on_key(Lisp key, Lisp function) {
  Keys keys = parse_keys("repeat-on-key", key);
  if (keys.count != 1 || !lisp_is_procedure(function)) {
    free(keys.keys);
    lisp_wrong_type_arg("repeat-on-key", 2, function);
  }
  repeat_key = keys.keys[0];
  free(keys.keys);
  if (repeat_function)
    lisp_drop(&repeat_function);
  repeat_function = lisp_own(function);
  return LISP_NIL;
}

bool kmacro_repeat_key(int key, int modifiers) {
  if (!repeat_function)
    return false;
  Lisp function = repeat_function;
  repeat_function = NULL;
  bool same = key == repeat_key.key && modifiers == repeat_key.modifiers;
  if (same) {
    Lisp result = lisp_call(function, 0, NULL);
    lisp_drop(&result);
  }
  lisp_drop(&function);
  return same;
}

void init_kmacro_bindings(void) {
  lisp_c_define_gsubr("kmacro--start", 1, 0, 0, start_recording);
  lisp_c_define_gsubr("kmacro--end", 0, 0, 0, end_recording);
  lisp_c_define_gsubr("kmacro--cancel", 0, 0, 0, cancel);
  lisp_c_define_gsubr("execute-kbd-macro", 1, 1, 0, execute);
  lisp_c_define_gsubr("executing-kbd-macro-p", 0, 0, 0, executing);
  lisp_c_define_gsubr("kmacro--read-key", 1, 0, 0, read_live_key);
  lisp_c_define_gsubr("kmacro--skip", 0, 0, 0, skip);
  lisp_c_define_gsubr("repeat-on-key", 2, 0, 0, repeat_on_key);
}
